defmodule Orcasite.Accounts.SignInLinkSender do
  @moduledoc """
  Emails a sign-in link. AshAuthentication calls this only for an address that
  has an account, and the caller is told the same thing either way.

  The email goes out in the background so that the time a request takes doesn't
  reveal whether the address has an account. The token stays in memory and is
  never written to the job queue. If the server restarts before the email is
  sent, the person asks for another link.

  Each account gets at most a few links an hour, so that the form can't be used
  to flood someone's inbox or spend our sending reputation.
  """
  use AshAuthentication.Sender

  require Logger

  alias Orcasite.Accounts.Email

  @impl true
  def send(user, token, _opts) do
    %{per_account: limit} = limits()

    case Hammer.check_rate("sign_in_link:user:#{user.id}", :timer.hours(1), limit) do
      {:allow, _count} ->
        Task.Supervisor.start_child(Orcasite.TaskSupervisor, fn ->
          user |> Email.sign_in_link(token) |> Orcasite.Mailer.deliver!()
        end)

        :ok

      {:deny, _limit} ->
        Logger.info("Sign-in link not sent: too many requested for user #{user.id}")
        :ok
    end
  end

  @doc """
  How many links may be requested in an hour: for one account, and from one IP
  address. Set `:sign_in_link_limits` to change them.
  """
  def limits do
    Map.merge(
      %{per_account: 5, per_ip: 20},
      Map.new(Application.get_env(:orcasite, :sign_in_link_limits, []))
    )
  end
end
