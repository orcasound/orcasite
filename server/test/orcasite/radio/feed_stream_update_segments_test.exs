defmodule Orcasite.Radio.FeedStreamUpdateSegmentsTest do
  @moduledoc """
  Runs the segment ingestion job against the database, with a local server
  standing in for S3 (#1092).
  """

  # The address of S3 is application-wide configuration, so no other test may
  # run at the same time.
  use Orcasite.DataCase, async: false

  import ExUnit.CaptureLog
  import Orcasite.Generators.Radio

  require Ash.Query

  alias Orcasite.HTTPStub
  alias Orcasite.Radio.{FeedSegment, FeedStream}
  alias Orcasite.Radio.Workers.UpdateFeedSegments

  @start_time ~U[2026-09-22 07:00:13.000000Z]

  setup do
    feed = create_feed!()

    feed_stream =
      create_feed_stream!(
        feed_id: feed.id,
        start_time: @start_time,
        bucket: feed.bucket,
        bucket_region: "us-west-2",
        playlist_timestamp: "1790060413",
        playlist_path: "/#{feed.node_name}/hls/1790060413/",
        playlist_m3u8_path: "/#{feed.node_name}/hls/1790060413/live.m3u8"
      )

    %{feed_stream: feed_stream}
  end

  defp playlist(media_sequence, file_names) do
    "#EXTM3U\n#EXT-X-VERSION:3\n#EXT-X-TARGETDURATION:10\n" <>
      "#EXT-X-MEDIA-SEQUENCE:#{media_sequence}\n" <>
      Enum.map_join(file_names, &"#EXTINF:10.000000,\n#{&1}\n")
  end

  defp serve_from_s3!(body) do
    %URI{host: host, port: port} =
      HTTPStub.start!(fn conn, _body -> Plug.Conn.send_resp(conn, 200, body) end)
      |> URI.parse()

    previous = Application.fetch_env(:ex_aws, :s3)

    Application.put_env(:ex_aws, :s3,
      scheme: "http://",
      host: host,
      port: port,
      access_key_id: "test",
      secret_access_key: "test"
    )

    on_exit(fn ->
      case previous do
        {:ok, config} -> Application.put_env(:ex_aws, :s3, config)
        :error -> Application.delete_env(:ex_aws, :s3)
      end
    end)
  end

  defp run_job(feed_stream) do
    UpdateFeedSegments.perform(%Oban.Job{args: %{"feed_stream_id" => feed_stream.id}})
  end

  defp file_names(feed_stream) do
    FeedSegment
    |> Ash.Query.filter(feed_stream_id == ^feed_stream.id)
    |> Ash.Query.sort(start_time: :asc)
    |> Ash.read!(authorize?: false)
    |> Enum.map(& &1.file_name)
  end

  test "records the segments of a playlist that starts at the first one", %{
    feed_stream: feed_stream
  } do
    serve_from_s3!(playlist(0, ~w(live000.ts live001.ts)))

    assert {:ok, _} = run_job(feed_stream)
    assert file_names(feed_stream) == ~w(live000.ts live001.ts)
  end

  test "records nothing from a playlist that lists only recent segments, and logs it once", %{
    feed_stream: feed_stream
  } do
    serve_from_s3!(playlist(6908, ~w(live6908.ts live6909.ts)))

    log = capture_log(fn -> assert {:ok, _} = run_job(feed_stream) end)

    assert log =~ "Not ingesting segments from #{feed_stream.playlist_m3u8_path}"
    assert log =~ "segment 6908"
    assert file_names(feed_stream) == []

    refute capture_log(fn -> assert {:ok, _} = run_job(feed_stream) end) =~ "Not ingesting"
  end

  test "logs a playlist that lists only recent segments again after a day", %{
    feed_stream: feed_stream
  } do
    serve_from_s3!(playlist(6908, ~w(live6908.ts live6909.ts)))

    # The mark left by an earlier log line, now expired.
    Orcasite.Cache.put({:rolling_playlist, feed_stream.id}, true, ttl: 1)
    Process.sleep(10)

    assert capture_log(fn -> run_job(feed_stream) end) =~ "Not ingesting segments"
  end

  test "a timestamp after the next stream started belongs to the next stream", %{
    feed_stream: feed_stream
  } do
    next_stream =
      create_feed_stream!(
        feed_id: feed_stream.feed_id,
        start_time: DateTime.add(@start_time, 1, :hour)
      )

    assert feed_stream.end_time == nil

    stream_at = fn minutes ->
      FeedStream.for_timestamp!(
        %{feed_id: feed_stream.feed_id, timestamp: DateTime.add(@start_time, minutes, :minute)},
        authorize?: false
      )
    end

    assert stream_at.(120).id == next_stream.id
    assert stream_at.(30).id == feed_stream.id
  end
end
