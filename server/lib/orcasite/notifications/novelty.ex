defmodule Orcasite.Notifications.Novelty do
  @moduledoc """
  Decides whether a detection is something new for moderators to look at, and if so
  records an `Orcasite.Notifications.Announcement` for it.

  Listener reports and OrcaHello detections are separate signals, and each hydrophone
  is watched on its own, so every rule below compares a detection only with others
  from the same feed and the same source. A detection is novel unless:

    * its timestamp is more than an hour before now (OrcaHello sometimes sends late),
      or more than a few minutes after now (a listener's client computes the
      timestamp, so it could claim any time);
    * it has already been announced (OrcaHello sends a detection again when its
      reviewers change the description, and jobs are retried);
    * another detection from the same feed and source has a timestamp in the hour
      before it (equal timestamps are ordered by id). A detection too old to be
      announced itself doesn't count, or an episode whose first detection arrived
      late would never be announced;
    * something from the same feed and source was announced within an hour either
      side of it. A listener report's timestamp is the stream position where the
      listener pressed the button, and listeners hear the stream with different
      delays, so reports arrive out of order; this stops a report stamped a little
      before an announced one from being announced too;
    * a bout on the feed covers its timestamp. A bout with no end time is still open.

  The decision runs under a transaction-scoped advisory lock for the feed and source,
  so two detections arriving together can't both see the other as missing.
  """

  require Ash.Query

  alias Orcasite.Notifications.Announcement
  alias Orcasite.Radio.{Bout, Detection}

  @window_seconds 60 * 60
  # How far ahead of the server's clock a timestamp may be.
  @future_tolerance_seconds 5 * 60

  @doc """
  Announces the detection if it is novel. Returns `{:ok, {:announced, announcement}}`,
  `{:ok, {:skipped, reason}}`, or `{:error, :not_found}`.
  """
  def announce_if_novel(detection_id, now \\ DateTime.utc_now()) do
    Orcasite.Repo.transaction(fn ->
      case Ash.get!(Detection, detection_id, authorize?: false, not_found_error?: false) do
        nil ->
          Orcasite.Repo.rollback(:not_found)

        detection ->
          lock!(detection)

          # OrcaHello can change a detection's timestamp when it sends it again, so
          # read it once more now that no other check for this feed and source can
          # run. Its feed and source never change, so the lock still applies.
          detection = Ash.get!(Detection, detection.id, authorize?: false)

          case reason_to_skip(detection, now) do
            nil -> {:announced, announce!(detection)}
            reason -> {:skipped, reason}
          end
      end
    end)
  end

  defp lock!(detection) do
    Orcasite.Repo.query!("SELECT pg_advisory_xact_lock(hashtext($1))", [
      "novelty:#{detection.feed_id}:#{detection.source}"
    ])
  end

  defp reason_to_skip(detection, now) do
    cond do
      DateTime.diff(now, detection.timestamp) > @window_seconds -> :too_old
      DateTime.diff(detection.timestamp, now) > @future_tolerance_seconds -> :in_future
      already_announced?(detection) -> :already_announced
      earlier_detection?(detection, now) -> :earlier_detection
      announced_nearby?(detection) -> :announced_nearby
      bout_covers?(detection) -> :bout_covers
      true -> nil
    end
  end

  defp already_announced?(detection) do
    Announcement
    |> Ash.Query.filter(detection_id == ^detection.id)
    |> Ash.exists?(authorize?: false)
  end

  defp earlier_detection?(%{id: id, feed_id: feed_id, source: source, timestamp: t}, now) do
    # Detections older than an hour before now are too old to announce, so they
    # don't hold back the ones after them.
    window_start =
      Enum.max(
        [
          DateTime.add(t, -@window_seconds, :second),
          DateTime.add(now, -@window_seconds, :second)
        ],
        DateTime
      )

    Detection
    |> Ash.Query.filter(
      feed_id == ^feed_id and source == ^source and id != ^id and
        timestamp >= ^window_start and
        (timestamp < ^t or (timestamp == ^t and id < ^id))
    )
    |> Ash.exists?(authorize?: false)
  end

  defp announced_nearby?(%{feed_id: feed_id, source: source, timestamp: t}) do
    from = DateTime.add(t, -@window_seconds, :second)
    to = DateTime.add(t, @window_seconds, :second)

    Announcement
    |> Ash.Query.filter(
      feed_id == ^feed_id and source == ^source and occurred_at >= ^from and
        occurred_at <= ^to
    )
    |> Ash.exists?(authorize?: false)
  end

  defp bout_covers?(%{feed_id: feed_id, timestamp: t}) do
    Bout
    |> Ash.Query.filter(
      feed_id == ^feed_id and start_time <= ^t and (is_nil(end_time) or end_time >= ^t)
    )
    |> Ash.exists?(authorize?: false)
  end

  defp announce!(detection) do
    Announcement.announce!(%{
      kind: :novel_detection,
      source: detection.source,
      occurred_at: detection.timestamp,
      detection_id: detection.id,
      feed_id: detection.feed_id
    })
  end
end
