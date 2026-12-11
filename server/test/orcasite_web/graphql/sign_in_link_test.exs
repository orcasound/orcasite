defmodule OrcasiteWeb.GraphqlTest.SignInLinkTest do
  # Changes the shared rate limit settings in some tests.
  use OrcasiteWeb.ConnCase, async: false

  import OrcasiteWeb.TestSupport.AuthenticationHelper, only: [create_user: 2]
  import OrcasiteWeb.TestSupport.GraphqlHelper, only: [current_user_query: 0]

  @request """
  mutation requestSignInLink($email: String!) {
    requestSignInLink(input: {email: $email})
  }
  """

  @sign_in """
  mutation signInWithLink($token: String!) {
    signInWithLink(input: {token: $token}) {
      user { email }
      errors { code }
    }
  }
  """

  setup do
    email = "moderator-#{System.unique_integer([:positive])}@example.com"

    create_user(
      %{
        email: email,
        username: "mod#{System.unique_integer([:positive])}",
        password: "password",
        password_confirmation: "password"
      },
      moderator: true
    )

    # Each test gets its own IP address, so the rate limits, which are shared
    # by every test, can't carry over from one to the next.
    n = System.unique_integer([:positive])

    conn = %{
      build_conn()
      | remote_ip: {10, rem(div(n, 65_536), 256), rem(div(n, 256), 256), rem(n, 256)}
    }

    [email: email, conn: conn]
  end

  # The lookup and the email happen in the background after the reply. Wait
  # for them, so a test doesn't end while they still use its database
  # connection.
  defp request_link(conn, email) do
    response =
      conn
      |> post("/graphql", %{"query" => @request, "variables" => %{"email" => email}})
      |> json_response(200)

    for pid <- Task.Supervisor.children(Orcasite.TaskSupervisor) do
      ref = Process.monitor(pid)
      assert_receive {:DOWN, ^ref, :process, ^pid, _}, 5000
    end

    response
  end

  # The email is sent in the background, so wait for it a little.
  defp token_from_email(email) do
    assert_receive {:email, sent}, 2000
    assert [{_, ^email}] = sent.to
    [_, token] = Regex.run(~r{/sign-in/link#token=([^"&\s]+)}, sent.html_body)
    URI.decode_www_form(token)
  end

  defp refute_email_sent, do: refute_receive({:email, _}, 300)

  test "emails a link that signs in once", %{conn: conn, email: email} do
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, email)
    token = token_from_email(email)

    signed_in = post(conn, "/graphql", %{"query" => @sign_in, "variables" => %{"token" => token}})

    assert %{"data" => %{"signInWithLink" => %{"user" => %{"email" => ^email}, "errors" => nil}}} =
             json_response(signed_in, 200)

    assert %{"data" => %{"currentUser" => %{"email" => ^email}}} =
             signed_in
             |> post("/graphql", %{"query" => current_user_query()})
             |> json_response(200)

    again =
      post(build_conn(), "/graphql", %{"query" => @sign_in, "variables" => %{"token" => token}})

    assert %{
             "data" => %{
               "signInWithLink" => %{"user" => nil, "errors" => [%{"code" => "invalid_link"}]}
             }
           } =
             json_response(again, 200)
  end

  test "answers the same for an address with no account, and sends nothing", %{conn: conn} do
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, unused_address())
    refute_email_sent()
  end

  test "rejects a token that isn't one", %{conn: conn} do
    conn = post(conn, "/graphql", %{"query" => @sign_in, "variables" => %{"token" => "nope"}})

    assert %{
             "data" => %{
               "signInWithLink" => %{"user" => nil, "errors" => [%{"code" => "invalid_link"}]}
             }
           } =
             json_response(conn, 200)
  end

  defp with_limits(limits) do
    original = Application.get_env(:orcasite, :sign_in_link_limits)
    Application.put_env(:orcasite, :sign_in_link_limits, limits)

    on_exit(fn ->
      if original,
        do: Application.put_env(:orcasite, :sign_in_link_limits, original),
        else: Application.delete_env(:orcasite, :sign_in_link_limits)
    end)
  end

  # An address no other test uses, since the limits are shared by all tests.
  defp unused_address, do: "nobody-#{System.unique_integer([:positive])}@example.com"

  defp rate_limited?(response) do
    match?(%{"errors" => [%{"code" => "rate_limited"} | _]}, response)
  end

  test "refuses a second link for an address within a minute, account or not",
       %{conn: conn, email: email} do
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, email)
    token_from_email(email)
    assert rate_limited?(request_link(conn, email))
    refute_email_sent()

    # The same answer for an address with no account, so the limit doesn't
    # reveal which addresses have one.
    none = unused_address()
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, none)
    assert rate_limited?(request_link(conn, none))
  end

  test "counts an address the same however it is typed", %{conn: conn, email: email} do
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, email)
    assert rate_limited?(request_link(conn, " " <> String.upcase(email)))
  end

  test "refuses more links from one IP address than its hourly limit", %{conn: conn} do
    with_limits(per_ip_hour: 2)

    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, unused_address())
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, unused_address())
    assert rate_limited?(request_link(conn, unused_address()))
  end

  test "a request refused for its IP address leaves no counter for the address", %{conn: conn} do
    with_limits(per_ip_hour: 1)

    fresh = unused_address()

    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, unused_address())
    assert rate_limited?(request_link(conn, fresh))

    for {window, scale} <- [minute: :timer.minutes(1), hour: :timer.hours(1)] do
      assert {:ok, {0, _, _, _, _}} =
               Hammer.inspect_bucket("sign_in_link:address:#{fresh}:#{window}", scale, 5)
    end
  end

  test "closes the sign-in link routes AshAuthentication.Phoenix adds", %{
    conn: conn,
    email: email
  } do
    assert conn
           |> post("/admin/user/magic_link/request", %{"user" => %{"email" => email}})
           |> response(404)

    refute_email_sent()
    assert conn |> get("/admin/user/magic_link", %{"token" => "x"}) |> response(404)
  end

  test "the release command says so when there is no such account" do
    assert ExUnit.CaptureIO.capture_io(fn ->
             Orcasite.Release.sign_in_link("nobody@example.com")
           end) =~ "No account has the email address nobody@example.com"
  end

  test "the release command makes a link that signs in", %{email: email} do
    output = ExUnit.CaptureIO.capture_io(fn -> Orcasite.Release.sign_in_link(email) end)
    [_, token] = Regex.run(~r{/sign-in/link#token=(\S+)}, output)

    conn =
      post(build_conn(), "/graphql", %{
        "query" => @sign_in,
        "variables" => %{"token" => URI.decode_www_form(token)}
      })

    assert %{"data" => %{"signInWithLink" => %{"user" => %{"email" => ^email}}}} =
             json_response(conn, 200)
  end
end
