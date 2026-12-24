defmodule Orcasite.Notifications.NoveltyTest do
  # The rule is tested directly, on rows inserted beforehand. Oban runs jobs inline in
  # tests, inside the transaction that submits a detection, so submitting can't show
  # what happens when two detections arrive together or out of order.
  use Orcasite.DataCase, async: true

  alias Orcasite.Notifications.{Announcement, Novelty}
  alias Orcasite.Radio.{Bout, Detection}

  setup do
    [feed: Orcasite.Generators.Radio.create_feed!(), now: DateTime.utc_now()]
  end

  # Seeding runs none of the hooks that submitting does.
  defp detection(feed, source, timestamp) do
    Detection
    |> Ash.Changeset.for_create(:seed, %{
      source: source,
      timestamp: timestamp,
      playlist_timestamp: DateTime.to_unix(timestamp),
      player_offset: 0,
      category: :whale,
      feed: %{id: feed.id}
    })
    |> Ash.create!(authorize?: false)
  end

  defp bout(feed, start_time, end_time) do
    Bout
    |> Ash.Changeset.for_create(:seed, %{
      category: :biophony,
      start_time: start_time,
      end_time: end_time,
      feed_id: feed.id
    })
    |> Ash.create!(authorize?: false)
  end

  defp minutes(datetime, n), do: DateTime.add(datetime, n * 60, :second)

  defp check(detection, now), do: Novelty.announce_if_novel(detection.id, now)

  defp announcements, do: Ash.read!(Announcement, authorize?: false)

  test "the first detection on a feed is announced", %{feed: feed, now: now} do
    d = detection(feed, :human, minutes(now, -1))

    assert {:ok, {:announced, announcement}} = check(d, now)
    assert announcement.detection_id == d.id
    assert announcement.kind == :novel_detection
    assert announcement.source == :human
    assert announcement.feed_id == feed.id
  end

  test "another detection from the same source within the hour is not", %{feed: feed, now: now} do
    first = detection(feed, :machine, minutes(now, -50))
    second = detection(feed, :machine, minutes(now, -1))

    assert {:ok, {:announced, _}} = check(first, now)
    assert {:ok, {:skipped, :earlier_detection}} = check(second, now)
  end

  test "a detection after a quiet hour is announced", %{feed: feed, now: now} do
    # Too old to announce itself, but it's more than an hour before the next one.
    detection(feed, :machine, minutes(now, -70))
    later = detection(feed, :machine, minutes(now, -5))

    assert {:ok, {:announced, _}} = check(later, now)
  end

  test "listener reports and OrcaHello detections have separate windows", %{
    feed: feed,
    now: now
  } do
    report = detection(feed, :human, minutes(now, -3))
    machine = detection(feed, :machine, minutes(now, -2))

    assert {:ok, {:announced, _}} = check(report, now)
    assert {:ok, {:announced, _}} = check(machine, now)
  end

  test "each feed has its own window", %{feed: feed, now: now} do
    other_feed = Orcasite.Generators.Radio.create_feed!()

    assert {:ok, {:announced, _}} = check(detection(feed, :human, minutes(now, -3)), now)
    assert {:ok, {:announced, _}} = check(detection(other_feed, :human, minutes(now, -2)), now)
  end

  test "of two detections with the same timestamp, exactly one is announced", %{
    feed: feed,
    now: now
  } do
    t = minutes(now, -1)
    [a, b] = [detection(feed, :human, t), detection(feed, :human, t)]

    # Checked in either order, only one is announced.
    check(b, now)
    check(a, now)

    assert [_] = announcements()
  end

  test "a report that arrives late, stamped just before an announced one, is not announced",
       %{feed: feed, now: now} do
    announced = detection(feed, :human, minutes(now, -2))
    assert {:ok, {:announced, _}} = check(announced, now)

    # Saved afterwards, but the listener's stream was further behind.
    late = detection(feed, :human, DateTime.add(announced.timestamp, -20, :second))
    assert {:ok, {:skipped, :announced_nearby}} = check(late, now)
  end

  test "a detection a bout already covers is not announced", %{feed: feed, now: now} do
    bout(feed, minutes(now, -20), minutes(now, 10))

    assert {:ok, {:skipped, :bout_covers}} = check(detection(feed, :human, minutes(now, -1)), now)
  end

  test "a bout with no end time is still open", %{feed: feed, now: now} do
    bout(feed, minutes(now, -120), nil)

    assert {:ok, {:skipped, :bout_covers}} = check(detection(feed, :human, minutes(now, -1)), now)
  end

  test "a bout that ended before the detection doesn't stop it", %{feed: feed, now: now} do
    bout(feed, minutes(now, -40), minutes(now, -20))

    assert {:ok, {:announced, _}} = check(detection(feed, :human, minutes(now, -1)), now)
  end

  test "a bout on another feed doesn't stop it", %{feed: feed, now: now} do
    bout(Orcasite.Generators.Radio.create_feed!(), minutes(now, -20), nil)

    assert {:ok, {:announced, _}} = check(detection(feed, :human, minutes(now, -1)), now)
  end

  test "a detection more than an hour old is not announced", %{feed: feed, now: now} do
    assert {:ok, {:skipped, :too_old}} = check(detection(feed, :machine, minutes(now, -61)), now)
  end

  test "a detection more than a few minutes in the future is not announced", %{
    feed: feed,
    now: now
  } do
    # A listener's client computes the timestamp, so it could claim any time.
    assert {:ok, {:skipped, :in_future}} = check(detection(feed, :human, minutes(now, 120)), now)
    # A clock a little ahead is fine.
    assert {:ok, {:announced, _}} = check(detection(feed, :machine, minutes(now, 2)), now)
  end

  test "a detection that arrived too late to announce doesn't hold back the next", %{
    feed: feed,
    now: now
  } do
    late = detection(feed, :machine, minutes(now, -61))
    next = detection(feed, :machine, minutes(now, -5))
    after_that = detection(feed, :machine, minutes(now, -3))

    assert {:ok, {:skipped, :too_old}} = check(late, now)
    assert {:ok, {:announced, _}} = check(next, now)
    assert {:ok, {:skipped, :earlier_detection}} = check(after_that, now)
  end

  test "checking a detection twice announces it once", %{feed: feed, now: now} do
    d = detection(feed, :machine, minutes(now, -1))

    assert {:ok, {:announced, _}} = check(d, now)
    assert {:ok, {:skipped, :already_announced}} = check(d, now)
    assert [_] = announcements()
  end

  test "a detection that doesn't exist", %{feed: feed, now: now} do
    d = detection(feed, :human, minutes(now, -1))
    Ash.destroy!(d, authorize?: false)

    assert {:error, :not_found} = check(d, now)
  end
end
