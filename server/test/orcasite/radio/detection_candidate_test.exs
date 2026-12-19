defmodule Orcasite.Radio.DetectionCandidateTest do
  # A new detection joins a candidate for its feed and category whose time range
  # comes within 3 minutes of it, and otherwise starts a candidate of its own.
  use Orcasite.DataCase, async: true

  alias Orcasite.Radio.{Candidate, Detection}

  @start ~U[2026-12-19 06:00:00Z]

  setup do
    feed = Orcasite.Generators.Radio.create_feed!()
    Orcasite.Generators.Radio.create_feed_stream!(feed_id: feed.id)
    [feed: feed]
  end

  defp submit(feed, seconds_after_start) do
    Detection.submit_detection!(%{
      category: :whale,
      feed_id: feed.id,
      playlist_timestamp: DateTime.to_unix(@start),
      player_offset: seconds_after_start,
      description: "orca calls",
      listener_count: 1,
      send_notifications: false
    })
  end

  defp candidate(detection), do: Ash.get!(Candidate, detection.candidate_id, authorize?: false)

  test "a detection within 3 minutes of two candidates joins the closer one", %{feed: feed} do
    # Four minutes apart, so each starts its own candidate.
    early = submit(feed, 0)
    late = submit(feed, 240)
    refute early.candidate_id == late.candidate_id

    # Within 3 minutes of both, as happens when detections arrive out of order,
    # and closer to the early one.
    between = submit(feed, 100)

    assert between.candidate_id == early.candidate_id
    joined = candidate(between)
    assert joined.detection_count == 2
    assert DateTime.compare(joined.min_time, DateTime.add(@start, 0)) == :eq
    assert DateTime.compare(joined.max_time, DateTime.add(@start, 100)) == :eq
    assert candidate(late).detection_count == 1

    # 100 seconds after the early candidate's range, 40 before the late one.
    nearer_late = submit(feed, 200)
    assert nearer_late.candidate_id == late.candidate_id
    assert candidate(late).detection_count == 2
  end
end
