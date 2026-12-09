defmodule OrcasiteWeb.Graphql.Types.Accounts do
  @moduledoc false
  alias Orcasite.Accounts.User
  use Absinthe.Schema.Notation

  require Logger

  input_object :sign_in_with_password_input do
    field :email, non_null(:string)
    field :password, non_null(:string)
  end

  object :sign_in_with_password_result do
    field :user, :user
    field :errors, list_of(:mutation_error)
  end

  input_object :request_sign_in_link_input do
    field :email, non_null(:string)
  end

  input_object :sign_in_with_link_input do
    field :token, non_null(:string)
  end

  object :sign_in_with_link_result do
    field :user, :user
    field :errors, list_of(:mutation_error)
  end

  input_object :request_password_reset_input do
    field :email, non_null(:string)
  end

  input_object :password_reset_input do
    field :reset_token, non_null(:string)
    field :password, non_null(:string)
    field :password_confirmation, non_null(:string)
  end

  object :password_reset_result do
    field :user, :user
    field :errors, list_of(:mutation_error)
  end

  object :accounts_user_mutations do
    field :sign_in_with_password, type: :sign_in_with_password_result do
      arg(:input, non_null(:sign_in_with_password_input))

      resolve(fn _, %{input: args}, _ ->
        with {:ok, user} <- User.sign_in_with_password(args) do
          Logger.info("User #{user.id} signed in with a password")
          {:ok, %{user: user}}
        else
          {:error, _} ->
            {:ok, %{errors: [%{code: "invalid_credentials"}]}}
        end
      end)

      middleware(&set_current_user/2)
    end

    # Returns true whether or not the address has an account, so that this
    # can't be used to find out who has one. When a limit is reached it
    # returns a rate_limited error, again whether or not the account exists.
    field :request_sign_in_link, type: :boolean do
      arg(:input, non_null(:request_sign_in_link_input))

      resolve(fn _, %{input: %{email: email}}, resolution ->
        case sign_in_link_allowed?(email, resolution.context) do
          :ok ->
            # Look the address up and send the email after replying, so the
            # reply takes the same time whether or not the account exists.
            Task.Supervisor.start_child(Orcasite.TaskSupervisor, fn ->
              User
              |> AshAuthentication.Info.strategy!(:magic_link)
              |> AshAuthentication.Strategy.action(:request, %{"email" => email})
            end)

            {:ok, true}

          :rate_limited ->
            {:error,
             message: "Too many sign-in links were asked for. Try again later.",
             code: "rate_limited"}
        end
      end)
    end

    field :sign_in_with_link, type: :sign_in_with_link_result do
      arg(:input, non_null(:sign_in_with_link_input))

      resolve(fn _, %{input: %{token: token}}, _ ->
        User
        |> AshAuthentication.Info.strategy!(:magic_link)
        |> AshAuthentication.Strategy.action(:sign_in, %{"token" => token})
        |> case do
          {:ok, user} ->
            Logger.info("User #{user.id} signed in with an emailed link")
            {:ok, %{user: user}}

          {:error, _} ->
            {:ok, %{errors: [%{code: "invalid_link"}]}}
        end
      end)

      middleware(&set_current_user/2)
    end

    field :request_password_reset, type: :boolean do
      arg(:input, non_null(:request_password_reset_input))

      resolve(fn _, %{input: args}, _ ->
        User.request_password_reset_with_password(args)

        {:ok, true}
      end)
    end

    field :reset_password, type: :password_reset_result do
      arg(:input, non_null(:password_reset_input))

      resolve(fn _,
                 %{
                   input: %{
                     password: password,
                     password_confirmation: password_confirmation,
                     reset_token: reset_token
                   }
                 },
                 _ ->
        strategy = AshAuthentication.Info.strategy!(Orcasite.Accounts.User, :password)

        with {:ok, user} <-
               AshAuthentication.Strategy.Password.Actions.reset(
                 strategy,
                 %{
                   "password" => password,
                   "password_confirmation" => password_confirmation,
                   "reset_token" => reset_token
                 },
                 []
               ) do
          {:ok, %{user: user}}
        else
          {:error, err} ->
            {:ok, %{errors: Enum.map(err.errors, &AshGraphql.Error.to_error/1)}}
        end
      end)

      middleware(&set_current_user/2)
    end

    field :sign_out, type: :boolean do
      resolve(fn _, _, _ ->
        {:ok, true}
      end)

      middleware(&clear_session/2)
    end
  end

  defp set_current_user(resolution, _) do
    with %{value: %{user: user}} <- resolution do
      Map.update!(resolution, :context, fn ctx ->
        Map.put(ctx, :current_user, user)
      end)
    end
  end

  @doc """
  How many sign-in links may be asked for: for one address, an hour and a
  minute; and from one IP address, an hour. Set `:sign_in_link_limits` to
  change them.
  """
  def sign_in_link_limits do
    Map.merge(
      %{per_address_hour: 5, per_address_minute: 1, per_ip_hour: 20},
      Map.new(Application.get_env(:orcasite, :sign_in_link_limits, []))
    )
  end

  # Keyed on the address as typed rather than on the account, so the answer
  # is the same whether or not an account exists. The per-minute limit stops
  # someone flooding a moderator's inbox; the per-IP limit stops someone
  # mailing many people.
  #
  # The IP check comes first, and the checks stop at the first refusal, so a
  # refused request creates no counter for its address. Addresses longer than
  # any email address can be are counted as one, so nobody can fill memory
  # with counters for made-up addresses.
  @max_email_length 254

  defp sign_in_link_allowed?(email, context) do
    address = email |> String.trim() |> String.downcase()
    address = if String.length(address) > @max_email_length, do: "too-long", else: address
    ip = get_in(context, [:context, :actor_ip]) || "unknown"
    limits = sign_in_link_limits()

    checks = [
      {"sign_in_link:ip:#{ip}:hour", :timer.hours(1), limits.per_ip_hour},
      {"sign_in_link:address:#{address}:minute", :timer.minutes(1), limits.per_address_minute},
      {"sign_in_link:address:#{address}:hour", :timer.hours(1), limits.per_address_hour}
    ]

    if Enum.all?(checks, fn {key, scale, limit} -> under_limit?(key, scale, limit) end) do
      :ok
    else
      Logger.info("Sign-in link refused: too many asked for from #{ip}")
      :rate_limited
    end
  end

  defp under_limit?(key, scale, limit) do
    case Hammer.check_rate(key, scale, limit) do
      {:allow, _count} ->
        true

      {:deny, _limit} ->
        false

      # If the limiter itself fails, let the request through rather than
      # stop everyone signing in.
      {:error, reason} ->
        Logger.error("Rate limiter failed for #{key}: #{inspect(reason)}")
        true
    end
  end

  defp clear_session(resolution, _) do
    Map.update!(resolution, :context, fn ctx ->
      ctx
      |> Map.put(:current_user, nil)
      |> Map.put(:clear_session, true)
    end)
  end
end
