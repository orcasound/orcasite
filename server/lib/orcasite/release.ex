defmodule Orcasite.Release do
  @moduledoc """
  Tasks run from the release, where Mix is not available:

      bin/orcasite eval "Orcasite.Release.migrate()"
      bin/orcasite eval 'Orcasite.Release.sign_in_link("moderator@example.com")'
  """
  @app :orcasite

  def migrate do
    load_app()

    for repo <- repos() do
      {:ok, _, _} = Ecto.Migrator.with_repo(repo, &Ecto.Migrator.run(&1, :up, all: true))
    end
  end

  def rollback(repo, version) do
    load_app()
    {:ok, _, _} = Ecto.Migrator.with_repo(repo, &Ecto.Migrator.run(&1, :down, to: version))
  end

  @doc """
  Prints a link that signs in the account with this email address, for when
  email can't be used: on dev and staging, which send real mail, or if mail
  isn't being delivered. Anyone who can run this already controls the app.
  It starts only the database, so it doesn't take work from the web dyno.
  """
  def sign_in_link(email) do
    load_app()
    {:ok, _} = Application.ensure_all_started(:ash_authentication)

    {:ok, link, _} =
      Ecto.Migrator.with_repo(Orcasite.Repo, fn _repo ->
        require Ash.Query

        Orcasite.Accounts.User
        |> Ash.Query.filter(email == ^email)
        |> Ash.read_one!(authorize?: false)
        |> case do
          nil ->
            "No account has the email address #{email}."

          user ->
            strategy = AshAuthentication.Info.strategy!(Orcasite.Accounts.User, :magic_link)
            {:ok, token} = AshAuthentication.Strategy.MagicLink.request_token_for(strategy, user)
            base_url() <> Orcasite.Accounts.Email.sign_in_path(token)
        end
      end)

    IO.puts(link)
  end

  # The endpoint isn't running here, so build the URL from its config.
  defp base_url do
    url = Application.get_env(@app, OrcasiteWeb.Endpoint, [])[:url] || []
    scheme = Keyword.get(url, :scheme, "https")
    port = Keyword.get(url, :port)
    default_port? = port == nil or {scheme, port} in [{"https", 443}, {"http", 80}]

    "#{scheme}://#{Keyword.get(url, :host, "localhost")}" <>
      if(default_port?, do: "", else: ":#{port}")
  end

  defp repos, do: Application.fetch_env!(@app, :ecto_repos)

  defp load_app do
    # Migrations open their own connections; Ecto needs SSL started for them.
    Application.ensure_all_started(:ssl)
    Application.load(@app)
  end
end
