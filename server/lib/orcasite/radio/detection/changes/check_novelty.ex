defmodule Orcasite.Radio.Detection.Changes.CheckNovelty do
  @moduledoc """
  Enqueues `Orcasite.Notifications.Workers.CheckNovelty` for the detection, in the
  transaction that saves it. Runs again when OrcaHello sends a detection a second
  time; the check itself ignores a detection already announced.
  """
  use Ash.Resource.Change

  @impl Ash.Resource.Change
  def change(changeset, _opts, _context) do
    Ash.Changeset.after_action(changeset, fn _changeset, detection ->
      %{detection_id: detection.id}
      |> Orcasite.Notifications.Workers.CheckNovelty.new()
      |> Oban.insert!()

      {:ok, detection}
    end)
  end
end
