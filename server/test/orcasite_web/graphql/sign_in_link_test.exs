defmodule OrcasiteWeb.GraphqlTest.SignInLinkTest do
  # Changes the shared rate limit settings in one test.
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

    [email: email]
  end

  defp request_link(conn, email) do
    conn
    |> post("/graphql", %{"query" => @request, "variables" => %{"email" => email}})
    |> json_response(200)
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
    assert %{"data" => %{"requestSignInLink" => true}} = request_link(conn, "nobody@example.com")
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

  test "stops sending after the hourly limit for the account", %{conn: conn, email: email} do
    original = Application.get_env(:orcasite, :sign_in_link_limits)
    Application.put_env(:orcasite, :sign_in_link_limits, per_account: 2, per_ip: 1000)

    on_exit(fn ->
      if original,
        do: Application.put_env(:orcasite, :sign_in_link_limits, original),
        else: Application.delete_env(:orcasite, :sign_in_link_limits)
    end)

    for _ <- 1..3,
        do: assert(%{"data" => %{"requestSignInLink" => true}} = request_link(conn, email))

    token_from_email(email)
    token_from_email(email)
    refute_email_sent()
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
