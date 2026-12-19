defmodule Orcasite.Zulip do
  @moduledoc """
  Posts messages to one channel on Orcasound's Zulip, as a bot.

  Settings come from `config :orcasite, Orcasite.Zulip` (see runtime.exs): `site`,
  `bot_email`, `api_key` and `channel`. Without all four, or with a site that isn't
  `https://`, `post/2` returns `{:error, :not_configured}` and sends nothing: the
  bot's key goes with every request, so it must never travel unencrypted. `client`
  names the module that sends the request, so tests can replace it.
  """

  @callback post_message(settings :: map(), topic :: String.t(), content :: String.t()) ::
              :ok | {:error, term()}

  @settings [:site, :bot_email, :api_key, :channel]

  @doc """
  Posts `content` to `topic` in the configured channel. Returns `:ok`,
  `{:error, :not_configured}`, `{:error, :rate_limited}`,
  `{:error, {:rejected, status, body}}` for a request Zulip refused (retrying won't
  help), or `{:error, reason}` for anything that may succeed on a retry.
  """
  def post(topic, content) do
    config = Application.get_env(:orcasite, __MODULE__, [])

    case settings(config) do
      {:ok, settings} -> Keyword.fetch!(config, :client).post_message(settings, topic, content)
      :error -> {:error, :not_configured}
    end
  end

  defp settings(config) do
    settings = Map.new(@settings, &{&1, Keyword.get(config, &1)})

    if Enum.all?(Map.values(settings), &(is_binary(&1) and &1 != "")) and
         URI.parse(settings.site).scheme == "https",
       do: {:ok, settings},
       else: :error
  end
end
