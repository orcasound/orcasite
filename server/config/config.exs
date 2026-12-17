# This file is responsible for configuring your application
# and its dependencies with the aid of the Mix.Config module.
#
# This configuration file is loaded before any dependency and
# is restricted to this project.
import Config

config :phoenix, :json_library, Jason
config :geo_postgis, json_library: Jason

# General application configuration
config :orcasite,
  ecto_repos: [Orcasite.Repo]

# Plan every query with its real parameter values. Postgres normally switches a prepared
# statement to a generic plan after five executions on a connection. For the feed list's
# `online` check (does this feed have a segment from the last five minutes?) the generic
# plan guesses that over a million segments match and reads the whole table, which takes
# longer than the pool's 15-second timeout. See
# https://github.com/orcasound/orcasite/issues/1081.
config :orcasite, Orcasite.Repo, parameters: [plan_cache_mode: "force_custom_plan"]

# Configures the endpoint
config :orcasite, OrcasiteWeb.Endpoint,
  render_errors: [
    formats: [html: OrcasiteWeb.ErrorHTML, json: OrcasiteWeb.ErrorJSON],
    layout: false
  ],
  pubsub_server: Orcasite.PubSub,
  live_view: [signing_salt: "pOIfxPskzkrWLv1xBPoT7Ot5S7h6Sz5f"]

# Configures the mailer
#
# By default it uses the "Local" adapter which stores the emails
# locally. You can see the emails in your browser, at "/dev/mailbox".
#
# For production it's recommended to configure a different adapter
# at the `config/runtime.exs`.
config :orcasite, Orcasite.Mailer, adapter: Swoosh.Adapters.Local

# Swoosh API client is needed for adapters other than SMTP.
config :swoosh, :api_client, false

# Configure esbuild (the version is required)
config :esbuild,
  version: "0.25.9",
  default: [
    args:
      ~w(js/app.js --bundle --target=es2022 --outdir=../priv/static/assets --external:/fonts/* --external:/images/*),
    cd: Path.expand("../assets", __DIR__),
    env: %{"NODE_PATH" => Path.expand("../deps", __DIR__)}
  ],
  orcasite: [
    args:
      ~w(js/app.js --bundle --target=es2022 --outdir=../priv/static/assets/js --external:/fonts/* --external:/images/* --alias:@=.),
    env: %{"NODE_PATH" => [Path.expand("../deps", __DIR__), Mix.Project.build_path()]}
  ]

config :tailwind,
  version: "3.2.7",
  default: [
    args: ~w(
      --config=tailwind.config.js
      --input=css/app.css
      --output=../priv/static/assets/app.css
    ),
    cd: Path.expand("../assets", __DIR__)
  ]

# Configure reverse proxy to use HTTPoison as http client
config :reverse_proxy_plug, :http_client, ReverseProxyPlug.HTTPClient.Adapters.HTTPoison

# Configures Elixir's Logger
config :logger, :console,
  format: "$time $metadata[$level] $message\n",
  metadata: [:request_id]

config :orcasite, env: config_env()

config :orcasite, :ecto_repos, [Orcasite.Repo]
config :orcasite, :ash_domains, [Orcasite.Notifications, Orcasite.Accounts, Orcasite.Radio]
config :orcasite, :ash_uuid, migration_default?: true
config :ash, :custom_types, geometry: Orcasite.Types.Geometry
# Count string length in codepoints, matching Postgres. Required since Ash 3.33, see
# https://hexdocs.pm/ash/backwards-compatibility-config.html#default_string_length_count
config :ash, default_string_length_count: :codepoints
config :ash_graphql, :default_managed_relationship_type_name_template, :action_name
config :ash_graphql, :json_type, :json

config :mime, :types, %{
  "application/vnd.api+json" => ["json"]
}

config :mime, :extensions, %{
  "json" => "application/json"
}

config :orcasite, Oban,
  repo: Orcasite.Repo,
  # 7 day job retention
  plugins: [
    Oban.Plugins.Lifeline,
    Oban.Plugins.Cron,
    {Oban.Plugins.Pruner, max_age: 7 * 24 * 60 * 60}
  ],
  queues: [
    default: 10,
    seed: 2,
    email: 10,
    feeds: 10,
    audio_images: 20,
    announcements: 5,
    # One at a time, to stay well inside Zulip's rate limit.
    zulip: 1
  ]

# Posting announcements to moderators on Zulip. The site, bot and channel come from
# ZULIP_* variables in runtime.exs; without them, nothing is posted.
config :orcasite, Orcasite.Zulip, client: Orcasite.Zulip.HTTP

config :spark, :formatter,
  remove_parens?: true,
  "Ash.Resource": [
    type: Ash.Resource,
    section_order: [
      :resource,
      :postgres,
      :identities,
      :attributes,
      :calculations,
      :aggregates,
      :relationships,
      :authentication,
      :token,
      :policies,
      :field_policies,
      :validations,
      :changes,
      :actions,
      :oban,
      :admin,
      :json_api,
      :graphql
    ]
  ]

config :ex_aws,
  region: "us-west-2"

config :hammer,
  backend: {Hammer.Backend.ETS, [expiry_ms: 60_000 * 60 * 4, cleanup_interval_ms: 60_000 * 10]}

# Import environment specific config. This must remain at the bottom
# of this file so it overrides the configuration defined above.
import_config "#{config_env()}.exs"
