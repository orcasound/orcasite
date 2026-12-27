import Config

# config/runtime.exs is executed for all environments, including
# during releases. It is executed after compilation and before the
# system starts, so it is typically used to load production configuration
# and secrets from environment variables or elsewhere. Do not define
# any compile-time configuration in here, as it won't be applied.
# The block below contains prod specific runtime configuration.

# ## Using releases
#
# If you use `mix release`, you need to explicitly enable the server
# by passing the PHX_SERVER=true when you start it:
#
#     PHX_SERVER=true bin/orcasite start
#
# Alternatively, you can use `mix phx.gen.release` to generate a `bin/server`
# script that automatically sets the env var above.

if System.get_env("PHX_SERVER") do
  config :orcasite, OrcasiteWeb.Endpoint, server: true
end

config :orcasite, :prod_host, System.get_env("PROD_HOST_URL", "live.orcasound.net")

# Seeding from prod. These differ between apps that run the same build, so they
# are read here at boot and never at compile time (see Orcasite.Config).
# On by default in dev; set any of them to "false" in your env to turn it off.
seed_default = if config_env() == :dev, do: "true", else: "false"

config :orcasite,
  # Allows copying records from the prod server
  enable_seed_from_prod: System.get_env("ENABLE_SEED_FROM_PROD", seed_default) == "true",
  # Pulls new records from prod every minute; needs ENABLE_SEED_FROM_PROD
  auto_update_seeded_records:
    System.get_env("AUTO_UPDATE_SEEDED_RECORDS", seed_default) == "true",
  # Hourly, deletes seeded records (other than feeds) older than 7 days; needs both of the above
  auto_delete_seeded_records: System.get_env("AUTO_DELETE_SEEDED_RECORDS", seed_default) == "true"

# Where announcements for moderators are posted (Orcasite.Zulip). Set only on
# production; an app without all four posts nothing and logs what it would have
# posted. The tests use their own settings from test.exs.
if config_env() != :test do
  config :orcasite, Orcasite.Zulip,
    # For example https://orcasound.zulipchat.com
    site: System.get_env("ZULIP_SITE"),
    bot_email: System.get_env("ZULIP_BOT_EMAIL"),
    api_key: System.get_env("ZULIP_API_KEY"),
    channel: System.get_env("ZULIP_CHANNEL")
end

if config_env() == :prod do
  database_url =
    System.get_env("DATABASE_URL") ||
      raise """
      environment variable DATABASE_URL is missing.
      For example: ecto://USER:PASS@HOST/DATABASE
      """

  maybe_ipv6 = if System.get_env("ECTO_IPV6") in ~w(true 1), do: [:inet6], else: []

  config :orcasite, Orcasite.Repo,
    # ssl: true,
    url: database_url,
    pool_size: String.to_integer(System.get_env("POOL_SIZE") || "10"),
    socket_options: maybe_ipv6

  # The secret key base is used to sign/encrypt cookies and other secrets.
  # A default value is used in config/dev.exs and config/test.exs but you
  # want to use a different value for prod and you most likely don't want
  # to check this value into version control, so we use an environment
  # variable instead.
  secret_key_base =
    System.get_env("SECRET_KEY_BASE") ||
      raise """
      environment variable SECRET_KEY_BASE is missing.
      You can generate one by calling: mix phx.gen.secret
      """

  # Encrypts the cursors of keyset pages (links.next on /api/json/detections/changes),
  # so that a reader can't make one up. Without it, Ash can't page by our ids at all.
  # A new SECRET_KEY_BASE makes cursors already handed out invalid.
  config :ash,
    keyset_signing_secret: :crypto.mac(:hmac, :sha256, secret_key_base, "ash keyset signing")

  # A review app is one of the apps Heroku makes for each pull request. Both
  # checks must pass, so a single stray setting can't make production act
  # like one.
  review_app? =
    System.get_env("IS_REVIEW_APP", "") != "" and
      Regex.match?(~r/\Aorcasite-pr-\d+\z/, System.get_env("HEROKU_APP_NAME", ""))

  # A review app's host comes from its name. load_env.sh sets HOST_URL to the
  # same thing for the web dyno, but not for `heroku run`, where links printed
  # by Orcasite.Release would otherwise point at production.
  host =
    if review_app?,
      do: System.fetch_env!("HEROKU_APP_NAME") <> ".herokuapp.com",
      else: System.get_env("HOST_URL") || "live.orcasound.net"

  port = String.to_integer(System.get_env("PORT") || "4000")

  if System.get_env("FEED_STREAM_QUEUE_URL", "") != "" do
    config :orcasite, :feed_stream_queue_url, System.get_env("FEED_STREAM_QUEUE_URL")
  end

  config :orcasite, OrcasiteWeb.Endpoint,
    url: [host: host, port: 443, scheme: "https"],
    http: [
      # Enable IPv6 and bind on all interfaces.
      # Set it to  {0, 0, 0, 0, 0, 0, 0, 1} for local network only access.
      # See the documentation on https://hexdocs.pm/plug_cowboy/Plug.Cowboy.html
      # for details about using IPv6 vs IPv4 and loopback vs public addresses.
      ip: {0, 0, 0, 0, 0, 0, 0, 0},
      port: port
    ],
    secret_key_base: secret_key_base,
    check_origin: (System.get_env("URLS") || "") |> String.split(" "),
    # Runs the Next.js server alongside Phoenix, which proxies to it. The slug
    # keeps the UI in ui/ under the directory the dyno starts in. Next is
    # started directly rather than through `npm run start`, which would leave
    # an npm process idling in front of it for the dyno's life (about 67 MB
    # on a dyno that was already over its quota, see #1069). The port matches
    # what the router forwards to.
    #
    # The MALLOC_ variables make glibc give large blocks back to the system as
    # soon as they are freed. By default it keeps them, and drawing link-preview
    # images frees enough of them to grow Next by hundreds of megabytes (#1028).
    # 131072 bytes is glibc's own starting value; setting it stops glibc from
    # raising it as the process runs.
    watchers: [
      node: [
        Path.expand("ui/node_modules/next/dist/bin/next"),
        "start",
        "-p",
        System.get_env("UI_PORT") || "3000",
        cd: Path.expand("ui"),
        env: [
          {"MALLOC_MMAP_THRESHOLD_", "131072"},
          {"MALLOC_TRIM_THRESHOLD_", "131072"}
        ]
      ]
    ]

  config :orcasite, :orcasite_s3_url, System.get_env("ORCASITE_S3_URL")

  config :orcasite, Orcasite.Mailer,
    access_key: System.get_env("AWS_ACCESS_KEY_ID"),
    secret: System.get_env("AWS_SECRET_ACCESS_KEY")

  # Review apps keep their mail on the server, where /dev/mailbox shows it,
  # instead of sending it. Their only account is the seeded admin, whose
  # password is in seeds.exs, so if they sent mail anyone could use one to
  # send email from Orcasound's address.
  if review_app? do
    config :orcasite, Orcasite.Mailer, adapter: Swoosh.Adapters.Local
  end

  config :swoosh, :api_client, Swoosh.ApiClient.Finch

  config :orcasite,
    audio_image_bucket:
      System.get_env("ORCASITE_AUDIO_IMAGE_BUCKET", "audio-deriv-orcasound-net"),
    audio_image_bucket_region: System.get_env("ORCASITE_AUDIO_IMAGE_BUCKET_REGION", "us-west-2"),
    # The Lambda from https://github.com/orcasound/spectrogram-renderer
    spectrogram_function_name: System.get_env("SPECTROGRAM_FUNCTION_NAME")
end
