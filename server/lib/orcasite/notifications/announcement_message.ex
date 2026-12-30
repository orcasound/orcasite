defmodule Orcasite.Notifications.AnnouncementMessage do
  @moduledoc """
  The Zulip topic and message for an `Orcasite.Notifications.Announcement`. Messages
  are Zulip Markdown. Times use Zulip's `<time:…>` syntax, so each reader sees their
  own time zone.
  """

  alias Orcasite.Notifications.Announcement

  @doc "Returns `{topic, content}`."
  def build(%Announcement{kind: :novel_detection, detection_id: detection_id} = announcement) do
    detection =
      Orcasite.Radio.Detection
      |> Ash.get!(detection_id, authorize?: false)
      |> Ash.load!([:feed], authorize?: false)
      # The time the decision was made on. OrcaHello can change a detection's
      # timestamp when it sends the detection again.
      |> Map.put(:timestamp, announcement.occurred_at)

    {detection_topic(detection.source), detection_content(detection)}
  end

  def build(%Announcement{kind: :bout_created, bout_id: bout_id}) do
    bout =
      Orcasite.Radio.Bout
      |> Ash.get!(bout_id, authorize?: false)
      |> Ash.load!([:feed, :created_by_user], authorize?: false)

    {"Bouts", bout_content(bout)}
  end

  defp detection_topic(:machine), do: "OrcaHello"
  defp detection_topic(:human), do: "Listener reports"

  defp detection_content(%{source: :machine} = detection) do
    """
    OrcaHello heard a **#{category(detection.category)}** sound at **#{detection.feed.name}**, #{time(detection.timestamp)}.
    #{links(detection)}
    """
  end

  defp detection_content(%{source: :human} = detection) do
    listeners =
      case detection.listener_count do
        n when is_integer(n) and n > 0 -> " (#{n} listening)"
        _ -> ""
      end

    description =
      case user_text(detection.description) do
        "" -> ""
        text -> "> #{text}\n"
      end

    """
    A listener reported a **#{category(detection.category)}** sound at **#{detection.feed.name}**, #{time(detection.timestamp)}#{listeners}.
    #{description}#{links(detection)}
    """
  end

  defp links(detection) do
    "[Review](#{url("/reports/#{detection.candidate_id}")}) · " <>
      "[Listen live](#{url("/listen/#{detection.feed.slug}")})"
  end

  defp bout_content(bout) do
    who =
      case bout.created_by_user do
        %{username: name} when is_binary(name) and name != "" -> user_text(name)
        %{first_name: name} when is_binary(name) and name != "" -> user_text(name)
        _ -> "A moderator"
      end

    name =
      case user_text(bout.name) do
        "" -> "a bout"
        text -> "the bout “#{text}”"
      end

    until =
      case bout.end_time do
        nil -> ", still open"
        end_time -> " to #{time(end_time)}"
      end

    """
    #{who} opened #{name} at **#{bout.feed.name}**: #{category(bout.category)}, from #{time(bout.start_time)}#{until}.
    [Open the bout](#{url("/bouts/#{bout.id}")})
    """
  end

  defp category(nil), do: "unclassified"
  defp category(category), do: to_string(category)

  defp time(datetime) do
    "<time:#{datetime |> DateTime.truncate(:second) |> DateTime.to_iso8601()}>"
  end

  defp url(path), do: OrcasiteWeb.Endpoint.url() <> path

  # Text people typed, shown as typed: on one line and shortened. Zulip's Markdown
  # turns off backslash escapes, so a backslash would show in the message. Instead a
  # zero-width space breaks the two things that could mislead: a link,
  # [text](url), that looks like ours, and a mention such as @**all** that would
  # notify everyone. Other formatting, such as bold, is left to render.
  defp user_text(nil), do: ""

  defp user_text(text) do
    text
    |> String.replace(~r/\s+/u, " ")
    |> String.trim()
    |> String.slice(0, 500)
    |> String.replace("](", "]\u200B(")
    |> String.replace("@", "@\u200B")
  end
end
