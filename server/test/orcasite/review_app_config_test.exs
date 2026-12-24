defmodule Orcasite.ReviewAppConfigTest do
  # Sets environment variables, which every test shares.
  use ExUnit.Case, async: false

  @vars ~w[IS_REVIEW_APP HEROKU_APP_NAME HOST_URL DATABASE_URL SECRET_KEY_BASE]

  setup do
    original = Map.new(@vars, &{&1, System.get_env(&1)})

    on_exit(fn ->
      Enum.each(original, fn
        {name, nil} -> System.delete_env(name)
        {name, value} -> System.put_env(name, value)
      end)
    end)

    System.put_env("DATABASE_URL", "ecto://user:pass@localhost/db")
    System.put_env("SECRET_KEY_BASE", String.duplicate("x", 64))
    System.put_env("HOST_URL", "dev.example.org")
    System.delete_env("IS_REVIEW_APP")
    System.delete_env("HEROKU_APP_NAME")
    :ok
  end

  defp production_config(vars) do
    Enum.each(vars, fn {name, value} -> System.put_env(name, value) end)
    Config.Reader.read!("config/runtime.exs", env: :prod)
  end

  defp mail_adapter(config), do: config[:orcasite][Orcasite.Mailer][:adapter]
  defp host(config), do: config[:orcasite][OrcasiteWeb.Endpoint][:url][:host]

  test "a review app keeps its mail and uses its own host" do
    config =
      production_config(%{"IS_REVIEW_APP" => "true", "HEROKU_APP_NAME" => "orcasite-pr-12"})

    assert mail_adapter(config) == Swoosh.Adapters.Local
    assert host(config) == "orcasite-pr-12.herokuapp.com"
  end

  test "an app that only claims to be a review app still sends mail" do
    config = production_config(%{"IS_REVIEW_APP" => "true", "HEROKU_APP_NAME" => "orcasite"})

    assert mail_adapter(config) == nil
    assert host(config) == "dev.example.org"
  end

  test "an app named like a review app but not flagged as one still sends mail" do
    config = production_config(%{"HEROKU_APP_NAME" => "orcasite-pr-12"})

    assert mail_adapter(config) == nil
  end
end
