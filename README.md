# Orcasite

[![Website](https://img.shields.io/website?url=https%3A%2F%2Flive.orcasound.net)](https://live.orcasound.net)
[![License](https://img.shields.io/github/license/orcasound/orcasite)](https://github.com/orcasound/orcasite/blob/master/LICENSE)

[![Zulip](https://img.shields.io/badge/zulip-join_chat-blue.svg)](https://orcasound.zulipchat.com/#narrow/channel/437031-orcasite)
[![PRs Welcome](https://img.shields.io/badge/PRs-welcome-green.svg)](https://github.com/orcasound/orcasite/blob/master/CONTRIBUTING.md)
[![OpenSSF Scorecard](https://api.scorecard.dev/projects/github.com/orcasound/orcasite/badge)](https://scorecard.dev/viewer/?uri=github.com/orcasound/orcasite)

This repo specifies the web backend and frontend for the [Orcasound app](http://live.orcasound.net) that plays a live audio stream through the user's browser of choice. The backend is an [Elixir](https://elixir-lang.org/) app using the [Phoenix framework](https://phoenixframework.org/). The frontend is built in [Next.js](https://nextjs.org/).

## Contributing

Please read [CONTRIBUTING](CONTRIBUTING.md) before you open a pull request. It covers what we expect, how we use AI tools, and how changes get reviewed and merged, and it has learning resources if you're new to the stack.

## Quick Start

1. Load the Docker Configuration: `docker compose up`
2. Wait for containers to start up
3. Navigate to [localhost:3000](http://localhost:3000) to view the website
4. Navigate to [localhost:4000](http://localhost:4000) to access the API server

> **Note**
> This assumes you have installed [docker](https://docs.docker.com/engine/install/). If you're running Windows,
> ensure [Docker Desktop](https://docs.docker.com/desktop/setup/install/windows-install/) is installed and running.

### Running in Docker

Docker is the quickest way to get the project up and running, especially if you haven't already set up Erlang/Elixir/Node. The only requirement is that you have [docker](https://docs.docker.com/engine/install/) installed on your machine.

Once you clone the repository, you can just run `docker compose` in the root directory:

```shell
docker compose up
```

This will build an image locally with all the dependencies you need. It will also pull a pre-built image from [Docker Hub](https://hub.docker.com/r/orcasound/orcasite) for the database, automatically configure everything, and both the Phoenix and Next.js servers. The orcasite page will be accessible at [`http://localhost:3000`](http://localhost:3000) as soon as the `web` container finishes starting up.

## Developing

The [quick start](#quick-start) setup is great for getting the project up and running, but if you want to do development, you'll want to be able to modify the source code without re-building an entire Docker image.

### Setup

This project comes with a [devcontainer.json configuration](https://code.visualstudio.com/docs/devcontainers/containers) which can be used with VS Code. This takes care of all the `docker compose` stuff in the background so you don't have to worry about it. When you open the project in VS Code, it should prompt you to start it in a dev container (assuming [you've installed docker and the dev containers extension](https://code.visualstudio.com/docs/devcontainers/containers#_installation)). Once the dev container starts, you can open a new terminal window in VS Code to run commands. See [the commands below](#getting-everything-running) for how to get everything started.

> **Tip**
> For a better VS Code experience, copy the example settings file:
>
> ```shell
> cp .vscode/settings.example.json .vscode/settings.json
> ```
>
> This provides recommended editor settings for this project. You can also see & install recommended extensions by opening the command palette (Cmd+Shift+P) and selecting "Extensions: Show Recommended Extensions".

### Getting everything running

Once you have your environment setup via one of the options above, you can start the project. You'll need to run both the Phoenix server and the Next.js server.

#### Server

In a new terminal session, from the root directory:

```shell
> cd server/
> mix deps.get
> mix ecto.setup
> iex -S mix phx.server
```

> **Note**
> For future runs, you can skip running the `mix` commands and just start the server with `iex -S mix phx.server`

The server should soon be available at [`http://localhost:4000`](http://localhost:4000).

#### UI

Open another terminal session and run these commands to start Next.js:

```shell
> cd ui/
> npm i
> npm run dev
```

Once everything finishes starting up, you'll be able to access the UI at [`http://localhost:3000`](http://localhost:3000).

## Database Seeding

The development environment automatically seeds the database with real data from the production server, including detections, audio images, and other records. This happens via background jobs that sync data every 1 minute.

> **Note:**
> Seeded resources will only work with feeds that match production (i.e., with the same `id` and `slug`). Clear your data with `mix ecto.drop` and re-initialize it with `mix ecto.setup` to get the latest data from the production servers.

### Seeding on setup

Running `mix run priv/repo/seeds.exs` will seed all production data from the last hour, and the last 100 bouts, audio images, and detections. This script is included when `mix ecto.setup` is run.

### Configuration

Three environment variables control this behavior:

- `ENABLE_SEED_FROM_PROD` - Enables the seeding feature (default: `true` in dev)
- `AUTO_UPDATE_SEEDED_RECORDS` - Automatically syncs new data every 1 minute (default: `true` in dev)
- `AUTO_DELETE_SEEDED_RECORDS` - Automatically removes all data hourly if the data is older than 7 days, excluding feeds (default: `true` in dev).

> **Note**
> If you pull data older than 7 days and the auto-delete setting is turned on, that data will be deleted on the hour. Turn this setting off if you'd like to work with data older than 7 days.

To disable automatic seeding, set these to `false` in your environment (e.g. in `docker-compose.dev.yml`) or in `server/config/dev.secret.exs`:

```elixir
config :orcasite, enable_seed_from_prod: false
```

### Manual seeding

You can also manually trigger seeding from the [`/seed` page](http://localhost:3000/seed) in the UI. This lets you choose whatever resources you want to pull and within a time range of your choosing.

## Tests

### UI

[Vitest](https://vitest.dev) with [React Testing Library](https://testing-library.com/docs/react-testing-library/intro/), from `ui/`:

```shell
npm run verify      # typecheck, then tests, then lint
npm test            # tests only, once
npm run test:watch  # tests only, re-running on change
npm run typecheck   # tsc --noEmit
```

Tests live next to the code they cover, as `*.test.ts` / `*.test.tsx`, except for anything under `src/pages/`, which Next treats as a route regardless of the filename. Page and API tests go in `ui/test/` instead.

### Server

From `server/`:

```shell
mix test                        # everything
mix test test/path/to_test.exs:42  # one test, by line
```

Tests never call outside services. To test a client of one, such as the Zulip client, start a local server for the test with [`Orcasite.HTTPStub`](server/test/support/http_stub.ex) and point the client at it.

## Deployment

For the moment, this app is running on Heroku. The server runs as an OTP release, built alongside the UI at the end of the slug build ([`server/compile`](server/compile)) and started by [`server/Procfile`](server/Procfile). A single prebuilt artifact is promoted through the pipeline — dev to staging to production — rather than each environment building its own.

### Spectrograms

Spectrogram images are rendered by a Lambda function that lives in its own repository, [orcasound/spectrogram-renderer](https://github.com/orcasound/spectrogram-renderer), and is deployed from there, not with this app. `SPECTROGRAM_FUNCTION_NAME` names the function; [`Orcasite.Radio.AwsClient`](server/lib/orcasite/radio/aws_client.ex) presigns a URL to read the segment and one to write the image and passes the render parameters, so the renderer knows nothing about where audio and images are kept. Those parameters, including the image format, are decided in that module and recorded on each `AudioImage`; the file extension of a new image's object path follows the format.

### Configuration is resolved at runtime, not at build time

Because one artifact serves every environment, anything captured while it is built describes the environment it was built in rather than the one serving the request. Environment-specific values must therefore be read at runtime:

- **Server.** Only [`config/runtime.exs`](server/config/runtime.exs) is evaluated at boot, so it is the only config that sees each app's own config vars; `config.exs` and `prod.exs` are frozen into the release when it is built. Anything that differs between environments belongs in `runtime.exs`, and must not be read at compile time: not through `Application.compile_env/2` (the release refuses to boot when the value has changed) and not inside a resource definition (Ash evaluates its DSL when the code is compiled).
- **UI.** Next inlines `NEXT_PUBLIC_*` into the client bundle at build time, so [`ui/.env.production`](ui/.env.production) deliberately defines none. The GraphQL and socket endpoints resolve same-origin in the browser ([`client.ts`](ui/src/graphql/client.ts), [`useSocket.tsx`](ui/src/hooks/useSocket.tsx)); remaining per-environment values are injected per request by [`runtime-config.ts`](ui/src/pages/api/runtime-config.ts) and read through [`runtimeConfig.ts`](ui/src/utils/runtimeConfig.ts).
- **Pages.** `getStaticProps` and `getStaticPaths` run during the build, so pages showing environment-specific data must not rely on them. [`listen/index.tsx`](ui/src/pages/listen/index.tsx) uses `getServerSideProps` and renders on every request; [`listen/[feed].tsx`](ui/src/pages/listen/[feed].tsx) prerenders no paths, generating each page on first request and revalidating it after 60 seconds. The report and bout pages work the same way. Link previews need absolute URLs, so pages build them from the serving app's `HOST_URL`, read on the server when the page renders ([`sharePreview.ts`](ui/src/utils/sharePreview.ts)).

Local development builds and runs in a single environment, where inlining is harmless, so [`ui/.env.development`](ui/.env.development) sets `NEXT_PUBLIC_*` normally.

### Smoke checks

Run [`bin/smoke`](bin/smoke) against an app after promoting to it:

```shell
bin/smoke https://live.orcasound.net
```

It exits non-zero if anything fails. Most checks are self-configuring: they ask
the app's own API what it should be showing and confirm the pages agree, so the
same command works against any environment. An app serving another environment's
data disagrees with its own API, which is the failure this deployment model
invites and the reason these exist. The feed comparison runs in both directions,
because the failure that prompted this showed up as a page listing _extra_
feeds — production serving a page built from development's list.

Two checks carry knowledge the app cannot supply, and both take an override:

- `EXPECT_SEED_PAGE=1` where seeding is deliberately enabled; elsewhere `/seed`
  is expected to be absent.
- `ABSENT_SLUGS` lists feeds that exist only in development, so elsewhere they
  must not resolve. A nonsense slug cannot cover this: a slug that never existed
  anywhere was never prerendered either.

Nothing runs these automatically. The `health-check` job in
[`heroku.yaml`](.github/workflows/heroku.yaml) fires on GitHub deployment
events, which slug promotions no longer produce.

### Console

```shell
heroku run -a <app_name> --env "POOL_SIZE=1;FEED_STREAM_QUEUE_URL=" -- _build/prod/rel/orcasite/bin/orcasite start_iex
```

The `POOL_SIZE` config var is necessary due to the current Postgres db having 20 connections. You can read more [about it here](https://hexdocs.pm/phoenix/heroku.html#creating-environment-variables-in-heroku).

### Logs

Application logs are collected by [Mezmo](https://www.mezmo.com/).

## Signing in

Moderators sign in with a password or with a link emailed to them. A link works once, for 15 minutes. Where mail is kept on the server instead of being sent (local development, and Heroku review apps), the emails, sign-in links included, are at `/dev/mailbox`. Everywhere else that page returns 404.

On an app that sends real mail, such as dev or staging, anyone with Heroku access can print a sign-in link for an account instead:

```shell
heroku run -a <app_name> -- _build/prod/rel/orcasite/bin/orcasite eval 'Orcasite.Release.sign_in_link("moderator@example.com")'
```

## Alerts for moderators on Zulip

Orcasite posts to a private moderators' channel on Orcasound's Zulip when something new happens on a hydrophone, so that moderators know there is something to look at, and when a moderator opens a bout, so that the others know someone has picked it up. OrcaHello's detections, listeners' reports and new bouts each have their own topic. What counts as new is decided in one place, [`Orcasite.Notifications.Novelty`](server/lib/orcasite/notifications/novelty.ex), so that other kinds of alert can reuse it: in short, the first detection from OrcaHello, or the first report from a listener, on a hydrophone after a quiet hour, unless a bout already covers it. Each decision is kept in the `announcements` table, which also records when Zulip accepted the message.

A bot posts the messages. Its settings are the `ZULIP_SITE`, `ZULIP_BOT_EMAIL`, `ZULIP_API_KEY` and `ZULIP_CHANNEL` config vars, set only on production; an app without them posts nothing and logs what it would have posted.

## Emails

Orcasite uses MJML for email templating. There are a few online MJML renderers, including: [mjml.io](https://mjml.io/try-it-live) and [grapes.js](https://grapesjs.com/demo-mjml.html)

## API

An API is available using the [JSON API spec](https://jsonapi.org/format/). For access to available endpoints, navigate to the server's `/api/json/swaggerui` or `/api/json/redoc` path for documentation and examples. As an example, you may access the full list of feeds with:

```shell
curl -s https://beta.orcasound.net/api/json/feeds \
-H "Content-Type: application/vnd.api+json" \
-H "Accept: application/vnd.api+json"
```

To keep a copy of the detections up to date, read `/api/json/detections/changes`. It returns detections in the order they last changed (`updated_at`, then `id`), and each page's `links.next` holds a cursor for the next page, so a read skips no detection even when others are added or removed while it runs. On later runs, filter with `filter[updated_at][greater_than_or_equal]=` set a few minutes before the latest `updated_at` you have. The margin is needed because a change can be committed slightly after the time recorded in its `updated_at`. Reading a detection twice is harmless if you replace your copy of it. The feed doesn't report detections that were deleted, which only an admin can do; a moderator hides a detection instead, and a hidden one comes back with `visible` false.
