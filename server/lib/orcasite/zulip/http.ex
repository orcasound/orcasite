defmodule Orcasite.Zulip.HTTP do
  @moduledoc """
  Sends a message through Zulip's API: https://zulip.com/api/send-message
  """
  @behaviour Orcasite.Zulip

  @impl Orcasite.Zulip
  def post_message(settings, topic, content) do
    body =
      URI.encode_query(
        %{"type" => "stream", "to" => settings.channel, "topic" => topic, "content" => content},
        :www_form
      )

    headers = [
      {"authorization", "Basic " <> Base.encode64("#{settings.bot_email}:#{settings.api_key}")},
      {"content-type", "application/x-www-form-urlencoded"}
    ]

    :post
    |> Finch.build(String.trim_trailing(settings.site, "/") <> "/api/v1/messages", headers, body)
    |> Finch.request(Orcasite.Finch, receive_timeout: :timer.seconds(15))
    |> case do
      {:ok, %Finch.Response{status: status}} when status in 200..299 ->
        :ok

      {:ok, %Finch.Response{status: 429}} ->
        {:error, :rate_limited}

      # A request timeout may succeed if repeated; other 4xx responses won't.
      {:ok, %Finch.Response{status: 408}} ->
        {:error, {:http_status, 408}}

      {:ok, %Finch.Response{status: status, body: body}} when status in 400..499 ->
        {:error, {:rejected, status, body}}

      {:ok, %Finch.Response{status: status}} ->
        {:error, {:http_status, status}}

      {:error, reason} ->
        {:error, reason}
    end
  end
end
