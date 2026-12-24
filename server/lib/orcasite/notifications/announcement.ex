defmodule Orcasite.Notifications.Announcement do
  @moduledoc """
  Something orcasite decided to tell moderators about: a novel detection (see
  `Orcasite.Notifications.Novelty`) or a new bout. One row per detection or bout,
  however often the decision is retried. `Orcasite.Notifications.Workers.PostAnnouncement`
  posts it to Zulip and sets `posted_at`.

  Kept apart from `Notification`, whose rows the moderator pages list for each report
  and bout, and whose create starts the email fan-out.
  """
  use Ash.Resource,
    domain: Orcasite.Notifications,
    extensions: [AshUUID],
    data_layer: AshPostgres.DataLayer,
    authorizers: [Ash.Policy.Authorizer]

  postgres do
    table "announcements"
    repo Orcasite.Repo

    custom_indexes do
      # Novelty asks whether this hydrophone and source were announced near a time.
      index [:feed_id, :source, :occurred_at]
    end

    # An announcement means nothing without what it announced, and mustn't stop a
    # moderator from deleting it.
    references do
      reference :detection, on_delete: :delete
      reference :bout, on_delete: :delete
      reference :feed, on_delete: :delete
    end
  end

  identities do
    identity :detection, [:detection_id]
    identity :bout, [:bout_id]
  end

  attributes do
    uuid_primary_key :id

    attribute :kind, :atom do
      constraints one_of: [:novel_detection, :bout_created]
      allow_nil? false
    end

    attribute :source, Orcasite.Radio.Detection.Types.Source,
      description: "Who made the detection. Nil for a bout."

    attribute :occurred_at, :utc_datetime_usec,
      allow_nil?: false,
      description: "The detection's timestamp, or the bout's start time."

    attribute :posted_at, :utc_datetime_usec,
      description: "When Zulip accepted the message. Nil until then."

    create_timestamp :inserted_at
  end

  relationships do
    belongs_to :detection, Orcasite.Radio.Detection
    belongs_to :bout, Orcasite.Radio.Bout
    belongs_to :feed, Orcasite.Radio.Feed, allow_nil?: false
  end

  # Nothing outside orcasite reads or writes announcements: callers pass
  # authorize?: false.
  policies do
    policy always() do
      forbid_if always()
    end
  end

  @doc """
  Records an announcement and enqueues the job that posts it. Call it inside the
  transaction that decided to announce, so that the record and the job are saved
  together or not at all.
  """
  def announce!(attrs) do
    announcement =
      __MODULE__
      |> Ash.Changeset.for_create(:create, attrs)
      |> Ash.create!(authorize?: false)

    %{announcement_id: announcement.id}
    |> Orcasite.Notifications.Workers.PostAnnouncement.new()
    |> Oban.insert!()

    announcement
  end

  actions do
    defaults [:read]

    create :create do
      primary? true
      accept [:kind, :source, :occurred_at, :detection_id, :bout_id, :feed_id]
    end

    update :mark_posted do
      accept []
      change set_attribute(:posted_at, &DateTime.utc_now/0)
    end
  end
end
