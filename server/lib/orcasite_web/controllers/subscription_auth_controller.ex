defmodule OrcasiteWeb.SubscriptionAuthController do
  @moduledoc """
  Handles the unsubscribe link in notification emails. The link's token
  identifies one subscription, which this deactivates. Nothing is saved in the
  session: following the link doesn't sign anyone in.
  """
  use OrcasiteWeb, :controller
  use AshAuthentication.Phoenix.Controller

  def success(conn, _activity, subscription, _token) when not is_nil(subscription) do
    subscription
    |> Ash.Changeset.for_update(:update, %{active: false})
    |> Ash.update!()

    conn
    |> assign(:current_subscription, subscription)
    |> render("success.html")
  end

  def success(conn, activity, nil, _token), do: failure(conn, activity, :no_subscription)

  def failure(conn, _activity, _reason) do
    conn
    |> put_status(401)
    |> render("failure.html")
  end

  # Required by AshAuthentication.Phoenix.Controller, but no route leads here:
  # a subscription is never saved in the session, so there is nothing to clear.
  def sign_out(conn, _params), do: redirect(conn, to: ~p"/")
end
