defmodule OrcasiteWeb.HiddenRecordsTest do
  # Moderators hide reports (candidates) and detections by setting visible to false.
  # Only moderators may read a hidden one, except that /api/json/detections/changes
  # shows a hidden detection to everyone as a tombstone, so that readers keeping a copy
  # learn of the hiding.
  use OrcasiteWeb.ConnCase

  import OrcasiteWeb.TestSupport.AuthenticationHelper,
    only: [create_user: 2, sign_in_user: 2]

  alias Orcasite.Radio.{Candidate, Detection}

  @moderator_params %{
    email: "moderator@example.com",
    username: "moderator",
    password: "password",
    password_confirmation: "password"
  }

  @user_params %{
    email: "user@example.com",
    username: "user",
    password: "password",
    password_confirmation: "password"
  }

  setup do
    create_user(@user_params, [])
    create_user(@moderator_params, moderator: true)

    feed = Orcasite.Generators.Radio.create_feed!()
    Orcasite.Generators.Radio.create_feed_stream!(feed_id: feed.id)

    submit = fn offset, description ->
      Detection.submit_detection!(%{
        category: :whale,
        feed_id: feed.id,
        playlist_timestamp: DateTime.to_unix(DateTime.utc_now()),
        player_offset: offset,
        description: description,
        listener_count: 1,
        send_notifications: false
      })
    end

    # Two detections in one report; the second is hidden.
    shown = submit.(1, "orca calls")
    hidden = submit.(2, "something a moderator hid") |> set_visible(false)
    assert shown.candidate_id == hidden.candidate_id

    # A report hidden with its only detection, an hour earlier.
    lone =
      Detection.submit_detection!(%{
        category: :vessel,
        feed_id: feed.id,
        playlist_timestamp: DateTime.to_unix(DateTime.add(DateTime.utc_now(), -1, :hour)),
        player_offset: 1,
        description: "a hidden report",
        listener_count: 1,
        send_notifications: false
      })
      |> set_visible(false)

    hidden_candidate = Ash.get!(Candidate, lone.candidate_id, authorize?: false)
    refute hidden_candidate.visible

    [
      feed: feed,
      shown: shown,
      hidden: hidden,
      candidate_id: shown.candidate_id,
      hidden_candidate_id: lone.candidate_id,
      submit: submit
    ]
  end

  defp set_visible(detection, visible) do
    detection
    |> Ash.Changeset.for_update(:set_visible, %{visible: visible})
    |> Ash.update!(authorize?: false)
  end

  defp graphql(conn, query) do
    conn
    |> post("/graphql", %{"query" => query})
    |> json_response(200)
  end

  defp reports_query(candidate_id, hidden_candidate_id) do
    """
    {
      candidates(limit: 100) { results { id } }
      detections(limit: 100) { results { id description } }
      shown: candidate(id: "#{candidate_id}") { id detections { id description } }
      hidden: candidate(id: "#{hidden_candidate_id}") { id }
    }
    """
  end

  defp ids(results), do: results |> Enum.map(& &1["id"]) |> MapSet.new()

  describe "GraphQL" do
    for who <- [:anonymous, :user] do
      test "#{who} sees no hidden report or detection", ctx do
        conn = if unquote(who) == :user, do: sign_in_user(ctx.conn, @user_params), else: ctx.conn

        %{"data" => data} =
          graphql(conn, reports_query(ctx.candidate_id, ctx.hidden_candidate_id))

        assert ids(data["candidates"]["results"]) == MapSet.new([ctx.candidate_id])
        assert ids(data["detections"]["results"]) == MapSet.new([ctx.shown.id])
        assert ids(data["shown"]["detections"]) == MapSet.new([ctx.shown.id])
        assert data["hidden"] == nil
        refute inspect(data) =~ "a moderator hid"
      end
    end

    test "a moderator sees hidden reports and detections", ctx do
      conn = sign_in_user(ctx.conn, @moderator_params)

      %{"data" => data} = graphql(conn, reports_query(ctx.candidate_id, ctx.hidden_candidate_id))

      assert ids(data["candidates"]["results"]) ==
               MapSet.new([ctx.candidate_id, ctx.hidden_candidate_id])

      assert MapSet.subset?(
               MapSet.new([ctx.shown.id, ctx.hidden.id]),
               ids(data["detections"]["results"])
             )

      assert ids(data["shown"]["detections"]) == MapSet.new([ctx.shown.id, ctx.hidden.id])
      assert data["hidden"]["id"] == ctx.hidden_candidate_id
    end
  end

  describe "JSON API" do
    defp get_json(conn, path) do
      conn
      |> put_req_header("accept", "application/vnd.api+json")
      |> get(path)
      |> json_response(200)
    end

    test "/detections leaves hidden detections out", %{conn: conn, shown: shown, hidden: hidden} do
      %{"data" => data} = get_json(conn, "/api/json/detections")
      returned = ids(data)

      assert shown.id in returned
      refute hidden.id in returned
    end

    test "/detections/changes shows a hidden detection as a tombstone",
         %{conn: conn, shown: shown, hidden: hidden, feed: feed} do
      %{"data" => data} = get_json(conn, "/api/json/detections/changes")
      by_id = Map.new(data, &{&1["id"], &1["attributes"]})

      assert %{"visible" => false, "feed_id" => feed_id} = tombstone = by_id[hidden.id]
      assert feed_id == feed.id

      assert tombstone |> Map.keys() |> Enum.sort() ==
               ~w(feed_id inserted_at timestamp updated_at visible)

      assert %{"description" => "orca calls", "category" => "whale"} = by_id[shown.id]
    end

    test "/detections/changes can't be filtered on a hidden detection's fields",
         %{conn: conn, hidden: hidden} do
      for filter <- ["filter[description][contains]=moderator", "filter[category]=whale"] do
        %{"data" => data} = get_json(conn, "/api/json/detections/changes?" <> filter)
        refute hidden.id in ids(data), filter
      end
    end

    test "/detections/changes doesn't show which report a hidden detection was in",
         %{conn: conn, hidden: hidden} do
      for query <- ["include=candidate", "filter[candidate][category]=whale"] do
        response =
          conn
          |> put_req_header("accept", "application/vnd.api+json")
          |> get("/api/json/detections/changes?" <> query)

        assert response.status == 400, query
        refute response.resp_body =~ hidden.id, query
      end
    end

    test "GraphQL can still filter detections by their report",
         %{conn: conn, shown: shown} do
      %{"data" => %{"detections" => %{"results" => results}}} =
        graphql(conn, """
        { detections(filter: {candidate: {category: {eq: WHALE}}}) { results { id } } }
        """)

      assert ids(results) == MapSet.new([shown.id])
    end
  end

  describe "counts" do
    test "a feed's detection count includes hidden detections only for moderators", ctx do
      query = """
      {
        feedDetectionsCount(
          feedId: "#{ctx.feed.id}",
          fromTime: "#{DateTime.to_iso8601(ctx.hidden.timestamp)}",
          toTime: "#{DateTime.to_iso8601(ctx.hidden.timestamp)}"
        )
      }
      """

      assert %{"data" => %{"feedDetectionsCount" => 0}} = graphql(ctx.conn, query)

      assert %{"data" => %{"feedDetectionsCount" => 1}} =
               graphql(sign_in_user(ctx.conn, @moderator_params), query)
    end
  end

  describe "moderators and jobs" do
    test "a moderator shows a detection again, and its hidden report with it",
         %{conn: conn, shown: shown, hidden: hidden} do
      set_visible(shown, false)
      refute Ash.get!(Candidate, shown.candidate_id, authorize?: false).visible

      mutation = """
      mutation {
        setDetectionVisible(id: "#{hidden.id}", input: {visible: true}) {
          errors { code message }
          result { id visible }
        }
      }
      """

      assert %{"data" => %{"setDetectionVisible" => %{"errors" => [], "result" => result}}} =
               graphql(sign_in_user(conn, @moderator_params), mutation)

      assert result == %{"id" => hidden.id, "visible" => true}
      assert Ash.get!(Candidate, hidden.candidate_id, authorize?: false).visible
    end

    test "a moderator can notify subscribers about a hidden report",
         %{conn: conn, hidden_candidate_id: candidate_id} do
      mutation = """
      mutation {
        notifyConfirmedCandidate(input: {candidateId: "#{candidate_id}", message: "Orcas"}) {
          errors { code message }
          result { id }
        }
      }
      """

      assert %{
               "data" => %{
                 "notifyConfirmedCandidate" => %{"errors" => [], "result" => %{"id" => _}}
               }
             } =
               graphql(sign_in_user(conn, @moderator_params), mutation)
    end

    test "a machine detection submitted again stays hidden once hidden", %{feed: feed} do
      bot = Orcasite.Generators.Accounts.create_user!(detection_bot: true)

      submit = fn ->
        Detection
        |> Ash.Changeset.for_create(
          :submit_machine_detection,
          %{
            timestamp: DateTime.utc_now(),
            feed_id: feed.id,
            description: "Machine detection",
            idempotency_key: "orcahello-hidden"
          },
          actor: bot
        )
        |> Ash.create!()
      end

      capture_log(fn ->
        first = submit.()
        set_visible(first, false)
        again = submit.()

        assert again.id == first.id
        refute Ash.get!(Detection, first.id, authorize?: false).visible
      end)
    end

    test "a new detection that joins a hidden report shows the report again",
         %{submit: submit, shown: shown, hidden: hidden} do
      set_visible(shown, false)
      refute Ash.get!(Candidate, shown.candidate_id, authorize?: false).visible

      joined = submit.(3, "more calls")
      assert joined.candidate_id == hidden.candidate_id
      assert Ash.get!(Candidate, joined.candidate_id, authorize?: false).visible
    end
  end
end
