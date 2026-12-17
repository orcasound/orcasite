defmodule Orcasite.Radio.Detection.Changes.CheckNovelty do
  @moduledoc """
  Enqueues `Orcasite.Notifications.Workers.CheckNovelty` for the detection, in the
  transaction that saves it. Runs again when OrcaHello sends a detection a second
  time; the check itself ignores a detection already announced. A listener's report
  submitted with `send_notifications: false` is not checked.
  """
  use Ash.Resource.Change

  @impl Ash.Resource.Change
  def change(changeset, _opts, _context) do
    # Only submit_detection has the argument; nil means it isn't there.
    if Ash.Changeset.get_argument(changeset, :send_notifications) == false do
      changeset
    else
      Ash.Changeset.after_action(changeset, fn _changeset, detection ->
        %{detection_id: detection.id}
        |> Orcasite.Notifications.Workers.CheckNovelty.new()
        |> Oban.insert!()

        {:ok, detection}
      end)
    end
  end
end
