defmodule Orcasite.Radio.Detection.Changes.UpdateCandidate do
  use Ash.Resource.Change

  alias Orcasite.Radio.Candidate

  @impl Ash.Resource.Change
  def change(changeset, _opts, _context) do
    changeset
    |> Ash.Changeset.after_action(fn _change, detection ->
      # Find or create candidate, update detection with candidate
      candidate =
        Candidate
        |> Ash.Query.for_read(:find_nearby_candidate, %{
          timestamp: detection.timestamp,
          feed_id: detection.feed_id,
          category: detection.category
        })
        |> Ash.read!(load: :detections, authorize?: false)
        |> case do
          [] ->
            Candidate
            |> Ash.Changeset.for_create(:create, %{
              min_time: detection.timestamp,
              max_time: detection.timestamp,
              detection_count: 1,
              feed: %{id: detection.feed_id},
              category: detection.category
            })
            |> Ash.create!()

          candidates ->
            # Choose candidate that's closest to detection's timestamps
            candidate =
              Enum.min_by(
                candidates,
                fn candidate ->
                  [
                    {candidate.min_time, detection.timestamp},
                    {candidate.max_time, detection.timestamp}
                  ]
                  |> Enum.map(fn {t1, t2} ->
                    Kernel.abs(DateTime.diff(t1, t2, :millisecond))
                  end)
                  |> Enum.min()
                end
              )

            detections =
              candidate.detections
              |> Kernel.++([detection])
              |> Enum.uniq_by(& &1.id)

            detection_count = Enum.count(detections)

            min_time =
              tl(detections)
              |> Enum.reduce(hd(detections).timestamp, &datetime_min(&1.timestamp, &2))

            max_time =
              tl(detections)
              |> Enum.reduce(hd(detections).timestamp, &datetime_max(&1.timestamp, &2))

            # A visible detection makes its candidate visible, the rule set_visible
            # applies too. Otherwise a new report would join a hidden candidate and
            # be seen only by moderators.
            candidate
            |> Ash.Changeset.for_update(:update, %{
              detection_count: detection_count,
              min_time: min_time,
              max_time: max_time,
              visible: candidate.visible == true or detection.visible != false
            })
            |> Ash.update!(authorize?: false)
        end

      detection
      |> Ash.Changeset.for_update(:update_candidate, %{candidate: candidate})
      |> Ash.update(authorize?: false)
    end)
  end

  defp datetime_min(time_1, time_2) do
    case DateTime.compare(time_1, time_2) do
      :lt -> time_1
      _ -> time_2
    end
  end

  defp datetime_max(time_1, time_2) do
    case DateTime.compare(time_1, time_2) do
      :gt -> time_1
      _ -> time_2
    end
  end
end
