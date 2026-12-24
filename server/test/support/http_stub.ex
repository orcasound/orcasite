defmodule Orcasite.HTTPStub do
  @moduledoc """
  A local HTTP server for one test, to test a client of an outside service against
  real HTTP: its URLs, headers, bodies, status codes and connection errors.

      url =
        HTTPStub.start!(fn conn, body ->
          send(test_pid, {:request, conn.method, conn.request_path, body})
          Plug.Conn.send_resp(conn, 200, ~s({"result":"success"}))
        end)

  The handler runs in the server's process, not the test's, so an assertion inside
  it doesn't fail the test: send what you need to the test process and assert there.
  The server listens on a free port and stops when the test ends.
  """

  @doc """
  Starts a server that answers every request with `handler.(conn, body)`, where body
  is the request body already read, and returns its base URL.
  """
  def start!(handler) when is_function(handler, 2) do
    ref = {__MODULE__, make_ref()}

    ExUnit.Callbacks.start_supervised!(
      {Plug.Cowboy, scheme: :http, plug: {__MODULE__.Plug, handler}, options: [port: 0, ref: ref]}
    )

    "http://localhost:#{:ranch.get_port(ref)}"
  end

  defmodule Plug do
    @moduledoc false
    @behaviour Elixir.Plug

    @impl Elixir.Plug
    def init(handler), do: handler

    @impl Elixir.Plug
    def call(conn, handler) do
      {:ok, body, conn} = Elixir.Plug.Conn.read_body(conn)
      handler.(conn, body)
    end
  end
end
