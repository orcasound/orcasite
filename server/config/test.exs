import Config

# We don't run a server during test. If one is required,
# you can enable the server option below.
config :orcasite, OrcasiteWeb.Endpoint,
  http: [port: 4001],
  server: false,
  secret_key_base: "W6Mk5RQWbSDaeBuP6qeNZa+e/dA+Qu6te63CstikXctm1m7QrV4XwOM7oUdo/1z7",
  check_origin: false

# Print only warnings and errors during test
config :logger, level: :warning

# Configure your database
config :orcasite, Orcasite.Repo,
  adapter: Ecto.Adapters.Postgres,
  username: System.get_env("POSTGRES_USER") || "postgres",
  password: System.get_env("POSTGRES_PASSWORD") || "postgres",
  database:
    System.get_env("POSTGRES_DATABASE") || "orcasite_test#{System.get_env("MIX_TEST_PARTITION")}",
  port: System.get_env("POSTGRES_PORT") || 5432,
  hostname: System.get_env("POSTGRES_HOST") || "localhost",
  pool: Ecto.Adapters.SQL.Sandbox,
  types: Orcasite.PostgresTypes,
  pool_size: 10

config :orcasite, Orcasite.Mailer, adapter: Swoosh.Adapters.Test
config :orcasite, Oban, testing: :inline

# Messages for Zulip go to the test process instead (see Orcasite.Zulip.TestClient).
config :orcasite, Orcasite.Zulip,
  client: Orcasite.Zulip.TestClient,
  site: "https://zulip.example.com",
  bot_email: "orcasite-bot@zulip.example.com",
  api_key: "test-key",
  channel: "moderators"

# Where new spectrograms would be stored; set for production in runtime.exs.
# Nothing is written to it from the test suite, but creating an image records it.
config :orcasite,
  audio_image_bucket: "test-audio-deriv-orcasound-net",
  audio_image_bucket_region: "us-west-2"

# Initialize plugs at runtime for faster test compilation
config :phoenix, :plug_init_mode, :runtime

config :ash_graphql, :policies, show_policy_breakdowns?: true
config :ash, :pub_sub, debug?: true
# Production derives its own; see runtime.exs.
config :ash, keyset_signing_secret: "only-for-tests"
config :orcasite, Orcasite.Radio, graphql: [show_raised_errors?: true]
config :orcasite, Orcasite.Accounts, graphql: [show_raised_errors?: true]

config :ash, :disable_async?, true
config :ash, :missed_notifications, :ignore

config :ex_aws,
  access_key_id: [{:system, "AWS_ACCESS_KEY_ID"}, {:awscli, "orcasound", 1000}, :instance_role],
  secret_access_key: [
    {:system, "AWS_SECRET_ACCESS_KEY"},
    {:awscli, "orcasound", 1000},
    :instance_role
  ],
  region: "us-west-2"

config :bcrypt_elixir, log_rounds: 1
config :orcasite, :env, :test

# Import locally defined secrets & overrides. This must remain at the bottom of
# this file so it overrides the configuration defined above.
if __DIR__ |> Path.join("test.secret.exs") |> File.exists?() do
  import_config("test.secret.exs")
end
