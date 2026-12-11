defmodule OrcasiteWeb.UnsubscribeTest do
  use OrcasiteWeb.ConnCase

  alias Orcasite.Notifications.Subscription

  setup do
    subscription =
      Subscription
      |> Ash.Changeset.for_create(:create, %{event_type: :confirmed_candidate, active: true})
      |> Ash.create!(authorize?: false)

    [subscription: subscription]
  end

  test "the link from an email deactivates the subscription without signing anyone in",
       %{conn: conn, subscription: subscription} do
    token = Subscription.unsubscribe_token(subscription)

    conn =
      post(conn, "/s/auth/subscription/unsubscribe", %{"subscription" => %{"token" => token}})

    assert html_response(conn, 200)
    refute Ash.get!(Subscription, subscription.id, authorize?: false).active
    assert get_session(conn) |> Map.keys() |> Enum.reject(&(&1 == "_csrf_token")) == []
  end

  test "a bad token leaves the subscription active", %{conn: conn, subscription: subscription} do
    conn =
      post(conn, "/s/auth/subscription/unsubscribe", %{"subscription" => %{"token" => "nope"}})

    assert html_response(conn, 401)
    assert Ash.get!(Subscription, subscription.id, authorize?: false).active
  end
end
