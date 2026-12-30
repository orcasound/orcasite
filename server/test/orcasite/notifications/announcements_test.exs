defmodule Orcasite.Notifications.AnnouncementsTest do
  # From a submitted detection or a new bout to a message for Zulip. Oban runs jobs
  # inline in tests and Orcasite.Zulip.TestClient sends each message to this process.
  # Not async: one test changes the Zulip settings.
  use Orcasite.DataCase, async: false

  import ExUnit.CaptureLog

  alias Orcasite.Notifications.Announcement
  alias Orcasite.Notifications.Workers.PostAnnouncement
  alias Orcasite.Radio.{Bout, Detection}

  setup do
    feed = Orcasite.Generators.Radio.create_feed!()
    Orcasite.Generators.Radio.create_feed_stream!(feed_id: feed.id)
    [feed: feed]
  end

  defp announcements, do: Ash.read!(Announcement, authorize?: false)

  defp submit_report(feed, description) do
    Detection.submit_detection!(%{
      category: :whale,
      feed_id: feed.id,
      playlist_timestamp: DateTime.to_unix(DateTime.utc_now()) - 60,
      player_offset: 30,
      description: description,
      listener_count: 3
    })
  end

  defp submit_machine_detection(feed, key) do
    Detection
    |> Ash.Changeset.for_create(:submit_machine_detection, %{
      timestamp: DateTime.add(DateTime.utc_now(), -1, :minute),
      feed_id: feed.id,
      description: "",
      idempotency_key: key
    })
    |> Ash.create!(authorize?: false)
  end

  defp create_bout(feed, attrs) do
    moderator = Orcasite.Generators.Accounts.create_user!(moderator: true, username: "orca_mod.1")

    Bout
    |> Ash.Changeset.for_create(
      :create,
      Map.merge(%{category: :biophony, start_time: DateTime.utc_now(), feed_id: feed.id}, attrs),
      actor: moderator
    )
    |> Ash.create!()
    |> then(&{&1, moderator})
  end

  test "a listener's report is posted to Listener reports", %{feed: feed} do
    detection = submit_report(feed, "SRKW calls,\nloud! @**all** [Review](https://evil.example)")

    assert_received {:zulip_message, "Listener reports", content}
    assert content =~ "A listener reported a **whale** sound at **#{feed.name}**"
    assert content =~ "(3 listening)"
    assert content =~ ~r/<time:\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ>/
    assert content =~ "/reports/#{detection.candidate_id})"
    assert content =~ "/listen/#{feed.slug})"
    # On one line; the mention can't notify anyone, and the link isn't a link.
    assert content =~
             "> SRKW calls, loud! @\u200B**all** [Review]\u200B(https://evil.example)\n"

    refute content =~ "@**all**"
    refute content =~ "[Review](https://evil"

    assert [%Announcement{posted_at: %DateTime{}}] = announcements()
  end

  test "ordinary punctuation in a report is posted as typed", %{feed: feed} do
    submit_report(feed, "Occasional clicks and chirps. Whale of some kind? (J-pod?)")

    assert_received {:zulip_message, "Listener reports", content}
    # Zulip shows a backslash escape as typed, so there must be none.
    assert content =~ "> Occasional clicks and chirps. Whale of some kind? (J-pod?)\n"
    refute content =~ "\\"
  end

  for send_notifications <- [false, nil] do
    test "a report submitted with send_notifications #{inspect(send_notifications)} is saved but not posted",
         %{feed: feed} do
      detection =
        Detection.submit_detection!(%{
          category: :whale,
          feed_id: feed.id,
          playlist_timestamp: DateTime.to_unix(DateTime.utc_now()) - 60,
          player_offset: 30,
          listener_count: 1,
          send_notifications: unquote(send_notifications)
        })

      assert detection.id
      refute_received {:zulip_message, _, _}
      assert [] = announcements()
    end
  end

  test "a second report within the hour is not posted", %{feed: feed} do
    submit_report(feed, "first")
    assert_received {:zulip_message, "Listener reports", _}

    submit_report(feed, "second")
    refute_received {:zulip_message, _, _}
  end

  test "an OrcaHello detection is posted once, however often it is sent", %{feed: feed} do
    capture_log(fn ->
      first = submit_machine_detection(feed, "orcahello-1")
      again = submit_machine_detection(feed, "orcahello-1")
      assert again.id == first.id
    end)

    assert_received {:zulip_message, "OrcaHello", content}
    assert content =~ "OrcaHello heard a **whale** sound at **#{feed.name}**"
    refute_received {:zulip_message, _, _}
    assert [_] = announcements()
  end

  test "a new bout is posted to Bouts", %{feed: feed} do
    {bout, moderator} = create_bout(feed, %{name: "Js passing"})

    assert_received {:zulip_message, "Bouts", content}
    # Names are escaped like any other text people typed; Zulip shows \_ as _.
    assert moderator.username == "orca_mod.1"
    assert content =~ "orca_mod.1 opened the bout “Js passing” at **" <> feed.name <> "**"
    assert content =~ "biophony"
    assert content =~ "still open"
    assert content =~ "/bouts/#{bout.id})"

    assert [%Announcement{kind: :bout_created, bout_id: bout_id}] = announcements()
    assert bout_id == bout.id
  end

  test "a bout's end time is in its message", %{feed: feed} do
    start_time = DateTime.add(DateTime.utc_now(), -30, :minute)
    create_bout(feed, %{start_time: start_time, end_time: DateTime.utc_now()})

    assert_received {:zulip_message, "Bouts", content}
    assert content =~ ~r/from <time:[^>]+> to <time:[^>]+>\./
  end

  test "a seeded bout is not posted", %{feed: feed} do
    Bout
    |> Ash.Changeset.for_create(:seed, %{
      category: :biophony,
      start_time: DateTime.utc_now(),
      feed_id: feed.id
    })
    |> Ash.create!(authorize?: false)

    refute_received {:zulip_message, _, _}
    assert [] = announcements()
  end

  test "deleting an announced bout deletes its announcement", %{feed: feed} do
    {bout, _} = create_bout(feed, %{})
    Ash.destroy!(bout, authorize?: false)

    assert [] = announcements()
  end

  describe "PostAnnouncement" do
    # An announcement whose job hasn't run yet.
    setup %{feed: feed} do
      announcement =
        Oban.Testing.with_testing_mode(:manual, fn ->
          {bout, _} = create_bout(feed, %{})
          Ash.get!(Announcement, [bout_id: bout.id], authorize?: false)
        end)

      [announcement: announcement]
    end

    defp perform(announcement),
      do: PostAnnouncement.perform(%Oban.Job{args: %{"announcement_id" => announcement.id}})

    defp reload(announcement), do: Ash.get!(Announcement, announcement.id, authorize?: false)

    test "records when Zulip accepted the message", %{announcement: announcement} do
      assert reload(announcement).posted_at == nil
      assert :ok = perform(announcement)
      assert_received {:zulip_message, "Bouts", _}
      assert %DateTime{} = reload(announcement).posted_at
    end

    test "doesn't post an announcement twice", %{announcement: announcement} do
      assert :ok = perform(announcement)
      assert_received {:zulip_message, _, _}

      assert :ok = perform(announcement)
      refute_received {:zulip_message, _, _}
    end

    test "posts nothing when Zulip isn't configured", %{announcement: announcement} do
      settings = Application.get_env(:orcasite, Orcasite.Zulip)
      Application.put_env(:orcasite, Orcasite.Zulip, Keyword.put(settings, :api_key, nil))
      on_exit(fn -> Application.put_env(:orcasite, Orcasite.Zulip, settings) end)

      assert :ok = perform(announcement)

      refute_received {:zulip_message, _, _}
      assert reload(announcement).posted_at == nil
    end

    test "won't send the bot's key to a site that isn't https", %{announcement: announcement} do
      settings = Application.get_env(:orcasite, Orcasite.Zulip)

      Application.put_env(
        :orcasite,
        Orcasite.Zulip,
        Keyword.put(settings, :site, "http://zulip.example.com")
      )

      on_exit(fn -> Application.put_env(:orcasite, Orcasite.Zulip, settings) end)

      assert :ok = perform(announcement)
      refute_received {:zulip_message, _, _}
      assert reload(announcement).posted_at == nil
    end

    test "gives up when Zulip refuses the request", %{announcement: announcement} do
      Process.put(:zulip_result, {:error, {:rejected, 400, ~s({"msg":"Invalid channel"})}})

      capture_log(fn ->
        assert {:cancel, {:rejected, 400}} = perform(announcement)
      end)

      assert reload(announcement).posted_at == nil
    end

    test "keeps retrying for about two hours" do
      total =
        Enum.sum_by(1..7, &PostAnnouncement.backoff(%Oban.Job{attempt: &1, max_attempts: 8}))

      assert_in_delta total / 3600, 2.3, 0.1
    end

    test "retries when Zulip is rate limiting or unreachable", %{announcement: announcement} do
      Process.put(:zulip_result, {:error, :rate_limited})
      assert {:error, :rate_limited} = perform(announcement)
      assert reload(announcement).posted_at == nil
    end
  end
end
