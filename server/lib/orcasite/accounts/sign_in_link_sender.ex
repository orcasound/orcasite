defmodule Orcasite.Accounts.SignInLinkSender do
  @moduledoc """
  Emails a sign-in link. AshAuthentication calls this only for an address that
  has an account, and the caller is told the same thing either way.

  The GraphQL resolver runs the whole request, lookup and all, in the
  background after it has replied, so the time a request takes doesn't reveal
  whether the address has an account. The token stays in memory and is never
  written to the job queue. If the server restarts before the email is sent,
  the person asks for another link.

  Rate limits are applied before this is called, in
  `OrcasiteWeb.Graphql.Types.Accounts`, where they can be keyed on the address
  as typed and so answer the same for addresses with and without accounts.
  """
  use AshAuthentication.Sender

  require Logger

  alias Orcasite.Accounts.Email

  @impl true
  def send(user, token, _opts) do
    user |> Email.sign_in_link(token) |> Orcasite.Mailer.deliver!()
    :ok
  catch
    # Nobody is waiting for the answer, but log the failure. The person can
    # ask again.
    kind, reason ->
      Logger.error("Sign-in link not sent: #{Exception.format(kind, reason)}")
      :ok
  end
end
