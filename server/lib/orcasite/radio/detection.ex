defmodule Orcasite.Radio.Detection do
  use Ash.Resource,
    domain: Orcasite.Radio,
    extensions: [AshAdmin.Resource, AshUUID, AshGraphql.Resource, AshJsonApi.Resource, AshOban],
    data_layer: AshPostgres.DataLayer,
    authorizers: [Ash.Policy.Authorizer]

  alias Orcasite.Radio.{Feed, Candidate}

  resource do
    description "A single user-submitted report of tagged audio (whale, vessel, other)"
  end

  postgres do
    table "detections"
    repo Orcasite.Repo

    custom_indexes do
      index [:playlist_timestamp]
      index [:player_offset]
      index [:timestamp]
      index [:description]
      index [:inserted_at]
      index [:category]
      # Readers that follow changes sort and page by these two columns.
      index [:updated_at, :id]
    end

    migration_defaults id: "fragment(\"uuid_generate_v7()\")"
  end

  identities do
    identity :id, [:id]
    identity :idempotency_key, [:idempotency_key]
  end

  attributes do
    uuid_attribute :id,
      prefix: "det",
      public?: true

    attribute :source_ip, :string, public?: true
    attribute :playlist_timestamp, :integer, allow_nil?: false, public?: true
    attribute :player_offset, :decimal, allow_nil?: false, public?: true
    attribute :listener_count, :integer, public?: true
    attribute :timestamp, :utc_datetime_usec, allow_nil?: false, public?: true
    attribute :description, :string, public?: true
    attribute :visible, :boolean, default: true, public?: true

    attribute :source, __MODULE__.Types.Source do
      default :human
      allow_nil? false
      public? true
    end

    attribute :category, Orcasite.Types.DetectionCategory do
      # TODO: Figure out what to do with old detections
      # without a category
      # allow_nil? false
      public? true
    end

    attribute :idempotency_key, :string,
      public?: true,
      description: "Optional unique key for this detection"

    create_timestamp :inserted_at

    # Public so that a reader can ask for the detections changed since its last read.
    # Every change bumps it, upserts by submit_machine_detection included. A repair
    # written in SQL must set it too, or readers that follow changes will miss the
    # change.
    update_timestamp :updated_at, public?: true
  end

  calculations do
    calculate :uuid, :string, Orcasite.Radio.Calculations.DecodeUUID
  end

  relationships do
    # Not includable through the JSON API, and :changes refuses filters on it: either
    # would show which report a hidden detection belonged to, and so its category.
    belongs_to :candidate, Candidate, public?: true

    belongs_to :feed, Feed do
      public? true
      writable? true
      allow_nil? false
    end

    belongs_to :user, Orcasite.Accounts.User
  end

  policies do
    bypass always() do
      authorize_if AshOban.Checks.AshObanInteraction
      authorize_if actor_attribute_equals(:admin, true)
      authorize_if action(:seed)
      authorize_if action(:submit_detection)
    end

    bypass action(:submit_machine_detection) do
      authorize_if actor_attribute_equals(:detection_bot, true)
    end

    # Moderators read every detection. Everyone else reads only visible ones, except
    # through :changes, which returns hidden detections too so that readers keeping a
    # copy learn of a hiding; the field policies below cut those down to a tombstone.
    policy action_type(:read) do
      authorize_if actor_attribute_equals(:moderator, true)
      authorize_if action(:changes)
      authorize_if expr(visible == true)
    end

    policy [action_type([:create, :update, :destroy]), changing_attributes([:visible])] do
      authorize_if actor_attribute_equals(:moderator, true)
    end

    policy [action_type([:update, :destroy]), expr(is_nil(visible) or not visible)] do
      authorize_if actor_attribute_equals(:moderator, true)
    end
  end

  # There is no catch-all field policy, so a public field added later won't compile
  # until it is given a policy here: that is the moment to decide whether a tombstone
  # may carry it.
  field_policies do
    # A tombstone: what anyone may read of a detection, hidden or not.
    field_policy [:feed_id, :timestamp, :updated_at, :visible] do
      authorize_if always()
    end

    field_policy [:source_ip] do
      authorize_if actor_attribute_equals(:admin, true)
      authorize_if actor_attribute_equals(:moderator, true)
    end

    # A hidden detection reaches anyone who isn't a moderator only through :changes,
    # and these fields are left out. Filters and sorts on them see nil for a hidden
    # detection, so they can't be used to probe its contents.
    field_policy [
      :playlist_timestamp,
      :player_offset,
      :listener_count,
      :description,
      :source,
      :category,
      :idempotency_key,
      :candidate_id
    ] do
      authorize_if AshOban.Checks.AshObanInteraction
      authorize_if actor_attribute_equals(:admin, true)
      authorize_if actor_attribute_equals(:moderator, true)
      authorize_if expr(visible == true)
    end
  end

  code_interface do
    define :submit_detection
  end

  actions do
    defaults [:read, :destroy]

    read :index do
      pagination do
        offset? true
        countable true
        default_limit 100
        max_page_size 1000
      end

      argument :feed_id, :string

      filter expr(if not is_nil(^arg(:feed_id)), do: feed_id == ^arg(:feed_id), else: true)
      prepare build(load: [:uuid], sort: [inserted_at: :desc])
    end

    read :changes do
      description """
      Every detection, in order of when it last changed, for readers that keep a copy.
      Paged by a cursor: follow each page's links.next, which carries page[after]. A
      cursor never skips a row that exists for the whole read, as an offset can when
      rows are added or removed between pages. Only cursor paging is allowed, because
      with offset paging allowed too, the first page would be an offset page and its
      links.next an offset.
      """

      pagination do
        keyset? true
        countable true
        default_limit 100
        max_page_size 1000
      end

      prepare build(load: [:uuid], sort: [updated_at: :asc, id: :asc])

      # This is the one read that returns hidden detections to everyone, and a filter
      # through the candidate joins on the raw candidate_id, which the field policies
      # can't blank. So only moderators may filter on the candidate here. The check runs
      # just before the query, after the JSON API has added the reader's filter.
      prepare fn query, context ->
        moderator? =
          match?(%{moderator: true}, context.actor) or match?(%{admin: true}, context.actor)

        Ash.Query.before_action(query, fn query ->
          candidate_filter? =
            query.filter
            |> Ash.Filter.relationship_paths(true)
            |> Enum.any?(&match?([:candidate | _], &1))

          if candidate_filter? and not moderator? do
            Ash.Query.add_error(
              query,
              Ash.Error.Query.InvalidFilterReference.exception(field: :candidate)
            )
          else
            query
          end
        end)
      end
    end

    read :by_category do
      pagination do
        offset? true
        countable true
        default_limit 100
        max_page_size 1000
      end

      argument :category, Orcasite.Types.DetectionCategory do
        allow_nil? false
      end

      prepare build(load: [:uuid], sort: [inserted_at: :desc])

      filter expr(category == ^arg(:category))
    end

    update :update do
      primary? true
      argument :candidate, :map
      require_atomic? false
      accept [:description, :visible, :category]

      change manage_relationship(:candidate, type: :append)
    end

    update :update_candidate do
      argument :candidate, :map
      require_atomic? false

      change manage_relationship(:candidate, type: :append)
    end

    update :set_visible do
      accept [:visible]
      require_atomic? false
      argument :visible, :boolean, default: true

      change set_attribute(:visible, arg(:visible))

      change fn changeset, _ ->
        changeset
        |> Ash.Changeset.after_action(fn changeset, detection ->
          # Without authorize?, a hidden candidate would load as nil for a
          # moderator showing one of its detections again, and the update would fail.
          candidate =
            detection
            |> Ash.load!([candidate: [:detections]], authorize?: false)
            |> Map.get(:candidate)

          # If all detections are hidden, make the candidate hidden
          candidate
          |> Ash.Changeset.for_update(:update, %{
            visible: !Enum.all?(candidate.detections, &(!&1.visible))
          })
          |> Ash.update!(authorize?: false)

          {:ok, detection}
        end)
      end
    end

    create :create do
      primary? true
      argument :candidate, :map
      argument :feed, :map

      change manage_relationship(:candidate, type: :append)
      change manage_relationship(:feed, type: :append)
    end

    create :seed do
      upsert? true
      upsert_identity :id

      skip_unknown_inputs :*

      accept [
        :source_ip,
        :source,
        :playlist_timestamp,
        :player_offset,
        :listener_count,
        :timestamp,
        :description,
        :visible,
        :category
      ]

      argument :id, :string
      change Orcasite.Radio.Seed.Changes.KeepProductionId

      upsert_fields [
        :source_ip,
        :source,
        :playlist_timestamp,
        :player_offset,
        :listener_count,
        :timestamp,
        :description,
        :visible,
        :category
      ]

      argument :feed, :map
      argument :candidate, :map

      change manage_relationship(:feed, type: :append)
      change manage_relationship(:candidate, on_lookup: :relate, on_no_match: {:create, :seed})
    end

    create :submit_detection do
      accept [
        :playlist_timestamp,
        :player_offset,
        :listener_count,
        :description,
        :category
      ]

      # The attribute allows nil for old detections, but new ones need a category
      # to find or create their candidate.
      require_attributes [:category]

      argument :feed_id, :string, allow_nil?: false

      argument :send_notifications, :boolean, default: true

      change set_attribute(:source_ip, context(:actor_ip))

      change manage_relationship(:feed_id, :feed, type: :append)

      change __MODULE__.Changes.UpdateCandidate

      change fn
        changeset, %{actor: %Orcasite.Accounts.User{} = actor} ->
          changeset
          |> Ash.Changeset.manage_relationship(:user, actor, type: :append)

        changeset, _ ->
          changeset
      end

      change fn changeset, _context ->
        playlist_timestamp =
          changeset |> Ash.Changeset.get_argument_or_attribute(:playlist_timestamp)

        player_offset = changeset |> Ash.Changeset.get_argument_or_attribute(:player_offset)

        changeset
        |> Ash.Changeset.change_attribute(
          :timestamp,
          calculate_timestamp(%{
            playlist_timestamp: playlist_timestamp,
            player_offset: player_offset
          })
        )
        |> Ash.Changeset.after_action(fn changeset, detection ->
          detection =
            detection
            |> Ash.load!([:feed, :candidate], authorize?: false)

          if Ash.Changeset.get_argument(changeset, :send_notifications) do
            AshOban.run_trigger(detection, :send_notification)
          end

          {:ok, detection}
        end)
      end

      change __MODULE__.Changes.GenerateSpectrograms
      change __MODULE__.Changes.CheckNovelty
    end

    create :submit_machine_detection do
      upsert? true
      upsert_identity :idempotency_key

      accept [:timestamp, :feed_id, :description, :idempotency_key]
      upsert_fields [:timestamp, :description, :playlist_timestamp, :player_offset]

      change set_attribute(:user_id, actor(:id))
      change set_attribute(:source_ip, context(:actor_ip))
      change set_attribute(:category, :whale)
      change set_attribute(:source, :machine)
      change set_attribute(:listener_count, 0)

      change before_action(fn change, _context ->
               feed_stream =
                 Orcasite.Radio.FeedStream.for_timestamp!(
                   %{
                     feed_id: change.attributes.feed_id,
                     timestamp: change.attributes.timestamp
                   },
                   authorize?: false
                 )

               # Get feed stream for detection timestamp, fetch
               # playlist timestamp and calculate player offset
               change
               |> Ash.Changeset.force_change_attributes(%{
                 playlist_timestamp: DateTime.to_unix(feed_stream.start_time),
                 player_offset:
                   DateTime.diff(
                     change.attributes.timestamp,
                     feed_stream.start_time,
                     :millisecond
                   ) /
                     1000
               })
             end)

      change __MODULE__.Changes.UpdateCandidate
      change __MODULE__.Changes.GenerateSpectrograms
      change run_oban_trigger(:send_notification)
      change __MODULE__.Changes.CheckNovelty
    end

    update :send_notification do
      accept []
      require_atomic? false
      change __MODULE__.Changes.SendNotification
    end
  end

  oban do
    triggers do
      trigger :send_notification do
        action :send_notification
        scheduler_cron false
        queue :email
        worker_module_name __MODULE__.AshOban.SendNotification.Worker
      end
    end
  end

  admin do
    table_columns [
      :id,
      :feed_id,
      :playlist_timestamp,
      :player_offset,
      :listener_count,
      :description,
      :candidate_id,
      :inserted_at
    ]
  end

  json_api do
    type "detection"

    default_fields [
      :id,
      :playlist_timestamp,
      :player_offset,
      :listener_count,
      :timestamp,
      :description,
      :source,
      :category,
      :inserted_at,
      :updated_at,
      :visible,
      :feed_id
    ]

    includes [:feed]

    routes do
      base "/detections"

      index :index
      # The order is fixed. A reader's sort would put its field ahead of updated_at, so
      # rows could move behind the cursor, and the cursor in links.next would carry
      # that field's values, source_ip included.
      index :changes, route: "/changes", derive_sort?: false
      post :submit_machine_detection
    end
  end

  graphql do
    type :detection
    attribute_types candidate_id: :id, feed_id: :id

    queries do
      get :detection, :read
      list :detections, :index
    end

    mutations do
      create :submit_detection, :submit_detection
      update :set_detection_visible, :set_visible
    end
  end

  defp calculate_timestamp(%{playlist_timestamp: ts, player_offset: offset})
       when is_nil(ts) or is_nil(offset),
       do: nil

  defp calculate_timestamp(%{
         playlist_timestamp: playlist_timestamp,
         player_offset: player_offset
       }) do
    epoch =
      playlist_timestamp
      |> case do
        ts when is_integer(ts) -> ts
        ts when is_binary(ts) -> String.to_integer(ts)
      end

    offset =
      player_offset
      |> case do
        %Decimal{} = offset -> round(Decimal.to_float(offset))
        offset when is_float(offset) -> round(offset)
      end

    epoch
    |> DateTime.from_unix!()
    |> DateTime.add(offset)
  end
end
