defmodule Orcasite.Radio.Detection.Changes.CheckNovelty do
  @moduledoc """
  Enqueues `Orcasite.Notifications.Workers.CheckNovelty` for the detection, in the
  transaction that saves it. Runs again when OrcaHello sends a detection a second
  time; the check itself ignores a detection already announced. A listener's report
  submitted with `send_notifications` false or nil is not checked.
  """
  use Ash.Resource.Change

  @impl Ash.Resource.Change
  def change(changeset, _opts, _context) do
    # Only submit_detection has the argument. Like its email notification, a report
    # is checked only when the argument is true; a nil passed explicitly means no.
    if changeset.action.name == :submit_detection and
         Ash.Changeset.get_argument(changeset, :send_notifications) != true do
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
