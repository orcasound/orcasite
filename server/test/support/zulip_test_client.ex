defmodule Orcasite.Zulip.TestClient do
  @moduledoc """
  Stands in for Zulip in tests: each message is sent to the calling process as
  `{:zulip_message, topic, content}`. Oban runs jobs inline in tests, so that is the
  test process. Put a result in the process dictionary under `:zulip_result` to make
  the next post return it instead of `:ok`.
  """
  @behaviour Orcasite.Zulip

  @impl Orcasite.Zulip
  def post_message(_settings, topic, content) do
    send(self(), {:zulip_message, topic, content})
    Process.get(:zulip_result, :ok)
  end
end
