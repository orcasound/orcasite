defmodule Orcasite.Radio.Bout.Changes.AnnounceBout do
  @moduledoc """
  Announces a new bout to moderators, in the transaction that saves it, so the bout,
  its announcement and the job that posts it are saved together or not at all.
  """
  use Ash.Resource.Change

  @impl Ash.Resource.Change
  def change(changeset, _opts, _context) do
    Ash.Changeset.after_action(changeset, fn _changeset, bout ->
      Orcasite.Notifications.Announcement.announce!(%{
        kind: :bout_created,
        bout_id: bout.id,
        feed_id: bout.feed_id,
        occurred_at: bout.start_time
      })

      {:ok, bout}
    end)
  end
end
