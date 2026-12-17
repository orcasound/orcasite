defmodule Orcasite.Notifications.Workers.PostAnnouncement do
  @moduledoc """
  Posts one `Orcasite.Notifications.Announcement` to Zulip and records when Zulip
  accepted it. A job that dies between those two steps posts the message again when
  it is retried; that should be rare.
  """
  use Oban.Worker, queue: :zulip, max_attempts: 5

  require Logger

  alias Orcasite.Notifications.{Announcement, AnnouncementMessage}

  @impl Oban.Worker
  def perform(%Oban.Job{args: %{"announcement_id" => id}}) do
    case Ash.get(Announcement, id, authorize?: false) do
      {:ok, %Announcement{posted_at: nil} = announcement} -> post(announcement)
      {:ok, _already_posted} -> :ok
      {:error, _} -> {:cancel, :announcement_not_found}
    end
  end

  defp post(announcement) do
    {topic, content} = AnnouncementMessage.build(announcement)

    case Orcasite.Zulip.post(topic, content) do
      :ok ->
        announcement
        |> Ash.Changeset.for_update(:mark_posted, %{})
        |> Ash.update!(authorize?: false)

        :ok

      {:error, :not_configured} ->
        Logger.info("Zulip isn't configured, so not posting to #{topic}: #{content}")
        :ok

      # Zulip refused the request itself, for example a wrong channel or key.
      # Retrying won't change that.
      {:error, {:rejected, status, body}} ->
        Logger.error("Zulip refused an announcement (#{status}): #{body}")
        {:cancel, {:rejected, status}}

      {:error, reason} ->
        {:error, reason}
    end
  end
end
