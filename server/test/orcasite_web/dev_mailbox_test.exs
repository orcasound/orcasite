defmodule OrcasiteWeb.DevMailboxTest do
  # Changes the mailer's config, which every test shares.
  use OrcasiteWeb.ConnCase, async: false

  setup do
    original = Application.get_env(:orcasite, Orcasite.Mailer)
    on_exit(fn -> Application.put_env(:orcasite, Orcasite.Mailer, original) end)
  end

  test "is hidden where mail is sent rather than kept", %{conn: conn} do
    Application.put_env(:orcasite, Orcasite.Mailer, adapter: Swoosh.Adapters.AmazonSES)

    assert conn |> get("/dev/mailbox") |> response(404)
  end

  test "is served where mail is kept on the server", %{conn: conn} do
    Application.put_env(:orcasite, Orcasite.Mailer, adapter: Swoosh.Adapters.Local)

    assert conn |> get("/dev/mailbox") |> html_response(200) =~ "Mailbox"
  end
end
