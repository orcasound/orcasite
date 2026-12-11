defmodule OrcasiteWeb.NotFound do
  @moduledoc "Answers 404, for routes a library adds that we don't want served."
  @behaviour Plug

  import Plug.Conn

  @impl true
  def init(opts), do: opts

  @impl true
  def call(conn, _opts), do: conn |> send_resp(404, "Not Found") |> halt()
end
