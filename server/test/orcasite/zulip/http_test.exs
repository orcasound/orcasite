defmodule Orcasite.Zulip.HTTPTest do
  use ExUnit.Case, async: true

  alias Orcasite.HTTPStub
  alias Orcasite.Zulip.HTTP

  defp settings(site) do
    %{
      site: site,
      bot_email: "orcasite-bot@zulip.example.com",
      api_key: "secret",
      channel: "moderators"
    }
  end

  # A Zulip that answers every message with this status and body, and tells the test
  # what it received.
  defp zulip(status, body \\ ~s({"result":"success"})) do
    test = self()

    HTTPStub.start!(fn conn, request_body ->
      send(test, {:request, conn, request_body})
      Plug.Conn.send_resp(conn, status, body)
    end)
  end

  test "sends the message to Zulip's API as the bot" do
    site = zulip(200)

    assert :ok = HTTP.post_message(settings(site), "Listener reports", "Orcas & a ferry")

    assert_received {:request, conn, body}
    assert conn.method == "POST"
    assert conn.request_path == "/api/v1/messages"
    assert Plug.Conn.get_req_header(conn, "content-type") == ["application/x-www-form-urlencoded"]

    assert Plug.Conn.get_req_header(conn, "authorization") ==
             ["Basic " <> Base.encode64("orcasite-bot@zulip.example.com:secret")]

    assert URI.decode_query(body) == %{
             "type" => "stream",
             "to" => "moderators",
             "topic" => "Listener reports",
             "content" => "Orcas & a ferry"
           }
  end

  test "a site written with a trailing slash" do
    site = zulip(200)

    assert :ok = HTTP.post_message(settings(site <> "/"), "Bouts", "x")
    assert_received {:request, %{request_path: "/api/v1/messages"}, _}
  end

  test "any 2xx means Zulip accepted the message" do
    assert :ok = HTTP.post_message(settings(zulip(201)), "Bouts", "x")
  end

  test "rate limiting can be retried" do
    assert {:error, :rate_limited} = HTTP.post_message(settings(zulip(429)), "Bouts", "x")
  end

  test "a request timeout can be retried" do
    assert {:error, {:http_status, 408}} = HTTP.post_message(settings(zulip(408)), "Bouts", "x")
  end

  test "Zulip refusing the request is reported with its reason" do
    reply = ~s({"result":"error","msg":"Channel 'moderators' does not exist"})

    assert {:error, {:rejected, 400, ^reply}} =
             HTTP.post_message(settings(zulip(400, reply)), "Bouts", "x")
  end

  test "a server error can be retried" do
    assert {:error, {:http_status, 502}} = HTTP.post_message(settings(zulip(502)), "Bouts", "x")
  end

  test "a site that can't be reached" do
    # Take a free port and give it back, so that nothing listens on it.
    {:ok, socket} = :gen_tcp.listen(0, [])
    {:ok, port} = :inet.port(socket)
    :ok = :gen_tcp.close(socket)

    assert {:error, _reason} =
             HTTP.post_message(settings("http://localhost:#{port}"), "Bouts", "x")
  end
end
