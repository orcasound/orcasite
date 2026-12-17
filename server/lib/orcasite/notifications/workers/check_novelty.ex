defmodule Orcasite.Notifications.Workers.CheckNovelty do
  @moduledoc """
  Runs `Orcasite.Notifications.Novelty` for one detection. The detection's create
  actions enqueue it in their own transaction, so it runs only once the detection is
  saved.
  """
  use Oban.Worker, queue: :announcements, max_attempts: 3

  @impl Oban.Worker
  def perform(%Oban.Job{args: %{"detection_id" => detection_id}}) do
    case Orcasite.Notifications.Novelty.announce_if_novel(detection_id) do
      {:ok, _decision} -> :ok
      {:error, :not_found} -> {:cancel, :detection_not_found}
    end
  end
end
