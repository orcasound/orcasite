defmodule Orcasite.Accounts.User do
  use Ash.Resource,
    domain: Orcasite.Accounts,
    data_layer: AshPostgres.DataLayer,
    extensions: [AshAuthentication, AshAdmin.Resource, AshGraphql.Resource],
    authorizers: [Ash.Policy.Authorizer]

  postgres do
    table "users"
    repo Orcasite.Repo
  end

  identities do
    identity :unique_email, [:email]
    identity :unique_username, [:username]
  end

  attributes do
    uuid_primary_key :id
    attribute :email, :ci_string, allow_nil?: false, public?: true
    attribute :hashed_password, :string, allow_nil?: false, sensitive?: true
    attribute :first_name, :string, public?: true
    attribute :last_name, :string, public?: true
    attribute :admin, :boolean, default: false, allow_nil?: false, public?: true
    attribute :moderator, :boolean, default: false, allow_nil?: false, public?: true
    attribute :detection_bot, :boolean, default: false, allow_nil?: false, public?: true

    attribute :username, :string do
      public? true
      allow_nil? true
      constraints allow_empty?: false, trim?: true
    end

    create_timestamp :inserted_at
    update_timestamp :updated_at
  end

  relationships do
    has_many :item_tags, Orcasite.Radio.ItemTag

    has_many :valid_api_keys, Orcasite.Accounts.ApiKey do
      filter expr(valid)
    end
  end

  authentication do
    domain Orcasite.Accounts
    session_identifier :jti

    strategies do
      password :password do
        identity_field :email
        sign_in_tokens_enabled? true

        register_action_accept [:first_name, :last_name, :username]

        resettable do
          sender fn user, token, opts ->
            Orcasite.Accounts.Email.reset_password(user, token, opts)
            |> Orcasite.Mailer.deliver()
          end
        end
      end

      # A link emailed to the account's address, which signs in without a
      # password. Only existing accounts can use it: it never creates one.
      magic_link :magic_link do
        identity_field :email
        registration_enabled? false
        single_use_token? true
        token_lifetime {15, :minutes}
        # The emailed link opens a page with a button, rather than signing in
        # as soon as it loads, so a mail scanner that follows links doesn't use
        # up the token. This also makes the routes AshAuthentication.Phoenix
        # adds for the strategy (under /admin/user/magic_link) take a POST.
        require_interaction? true
        sender Orcasite.Accounts.SignInLinkSender
      end

      api_key :api_key do
        api_key_relationship :valid_api_keys
        api_key_hash_attribute :api_key_hash
      end
    end

    tokens do
      enabled? true
      token_resource Orcasite.Accounts.Token
      signing_secret Orcasite.Accounts.Secrets
      require_token_presence_for_authentication? false
    end

    select_for_senders [:id, :email, :first_name, :last_name]
  end

  policies do
    bypass actor_attribute_equals(:admin, true) do
      authorize_if always()
    end

    bypass AshAuthentication.Checks.AshAuthenticationInteraction do
      authorize_if always()
    end

    policy action(:current_user) do
      authorize_if always()
    end

    bypass action(:register_with_password) do
      authorize_if always()
    end

    bypass action(:sign_in_with_password) do
      authorize_if always()
    end

    bypass action(:sign_in_with_api_key) do
      authorize_if always()
    end

    bypass action(:request_password_reset_with_password) do
      authorize_if always()
    end

    bypass action(:password_reset_with_password) do
      authorize_if always()
    end

    policy action(:read) do
      authorize_if accessing_from(Orcasite.Radio.ItemTag, :user)
      authorize_if expr(id == ^actor(:id))
    end
  end

  code_interface do
    domain Orcasite.Accounts

    define :register_with_password
    define :sign_in_with_password
    define :by_email, args: [:email]
    define :request_password_reset_with_password
    define :password_reset_with_password
  end

  field_policies do
    field_policy_bypass :* do
      authorize_if expr(id == ^actor(:id))
      authorize_if actor_attribute_equals(:admin, true)
      authorize_if actor_attribute_equals(:moderator, true)
      authorize_if AshAuthentication.Checks.AshAuthenticationInteraction
      authorize_if action(:register_with_password)
      authorize_if just_created_with_action(:register_with_password)
      authorize_if action(:sign_in_with_password)
      authorize_if action(:request_password_reset_with_password)
      authorize_if action(:password_reset_with_password)
    end

    field_policy :username do
      authorize_if always()
    end
  end

  actions do
    defaults [:read, :destroy, create: :*, update: :*]

    read :by_email do
      get_by :email
    end

    read :current_user do
      get? true

      metadata :token, :string

      filter expr(id == ^actor(:id))

      prepare after_action(fn
                _query, [user], _context ->
                  {:ok,
                   [
                     user
                     |> Ash.Resource.put_metadata(
                       :token,
                       Phoenix.Token.sign(OrcasiteWeb.Endpoint, "user auth", user.id)
                     )
                   ]}

                _, _, _ ->
                  {:ok, []}
              end)
    end

    read :sign_in_with_api_key do
      argument :api_key, :string, allow_nil?: false
      prepare AshAuthentication.Strategy.ApiKey.SignInPreparation
    end
  end

  admin do
    table_columns [
      :id,
      :username,
      :email,
      :first_name,
      :last_name,
      :admin,
      :moderator,
      :inserted_at
    ]

    actor? true
    read_actions [:read, :current_user]
  end

  graphql do
    type :user

    nullable_fields [:email, :first_name, :last_name, :admin, :moderator]

    queries do
      get :current_user, :current_user do
        type_name :user_with_token
        identity false
      end
    end

    mutations do
      create :register_with_password, :register_with_password
    end
  end
end
