// A node restarts every night and writes a new HLS playlist each time, so the
// audio around a bout can span several playlists, one per run. The bout player
// plays one playlist that joins them, so that the browser sees one finished
// recording. These functions build that playlist and convert between a
// position in it and the time of day.

type Segment = { duration: number; uri: string };

// How far before the join a time at the end of an earlier run is put
const JOIN_GAP_S = 0.01;

/** One run's place in the joined playlist. */
export type Part = {
  id: string;
  /** Unix seconds: when the run's playlist starts. */
  playlistTimestamp: number;
  /** Where the run starts in the joined playlist, in seconds. */
  start: number;
  /** How much audio the run has, in seconds. */
  length: number;
};

/** The segments of a playlist, with their addresses made absolute. */
export function parsePlaylist(text: string, playlistUrl: string): Segment[] {
  const segments: Segment[] = [];
  let duration: number | undefined;
  for (const raw of text.split("\n")) {
    const line = raw.trim();
    if (line.startsWith("#EXTINF:")) {
      duration = parseFloat(line.slice("#EXTINF:".length));
    } else if (line && !line.startsWith("#") && duration !== undefined) {
      if (Number.isFinite(duration))
        segments.push({ duration, uri: new URL(line, playlistUrl).href });
      duration = undefined;
    }
  }
  return segments;
}

/**
 * One finished playlist holding every run's segments in order, with a
 * discontinuity between runs, since each run's timestamps start again. A run
 * without segments is left out.
 */
export function joinPlaylists(
  runs: readonly {
    id: string;
    playlistTimestamp: number;
    segments: readonly Segment[];
  }[],
): { text: string; parts: Part[] } {
  const sorted = runs
    .filter((run) => run.segments.length > 0)
    // filter() made a copy; toSorted() is too new for Firefox before 115
    .sort((a, b) => a.playlistTimestamp - b.playlistTimestamp);
  const parts: Part[] = [];
  const lines: string[] = [];
  let start = 0;
  let longest = 1;
  for (const [i, run] of sorted.entries()) {
    if (i > 0) lines.push("#EXT-X-DISCONTINUITY");
    let length = 0;
    for (const { duration, uri } of run.segments) {
      lines.push(`#EXTINF:${duration},`, uri);
      length += duration;
      longest = Math.max(longest, duration);
    }
    parts.push({
      id: run.id,
      playlistTimestamp: run.playlistTimestamp,
      start,
      length,
    });
    start += length;
  }
  const text = [
    "#EXTM3U",
    "#EXT-X-VERSION:3",
    "#EXT-X-PLAYLIST-TYPE:VOD",
    `#EXT-X-TARGETDURATION:${Math.ceil(longest)}`,
    "#EXT-X-MEDIA-SEQUENCE:0",
    ...lines,
    "#EXT-X-ENDLIST",
    "",
  ].join("\n");
  return { text, parts };
}

/** How long the joined playlist is, in seconds. */
export const totalLength = (parts: readonly Part[]) => {
  const last = parts.at(-1);
  return last ? last.start + last.length : 0;
};

/**
 * The time of day at a position in the joined playlist. Within a run this is
 * the run's playlist timestamp plus the position within the run, as a
 * detection's `playerOffset` is.
 */
export function positionToTime(parts: readonly Part[], position: number) {
  const p = Math.min(Math.max(position, 0), totalLength(parts));
  const part = parts.findLast(({ start }) => start <= p) ?? parts[0];
  if (!part) return new Date(NaN);
  return new Date((part.playlistTimestamp + p - part.start) * 1000);
}

/**
 * The position in the joined playlist for a time of day, and the time there.
 * A time with no audio, in the gap between runs or outside all of them, goes
 * to the nearest audio; a time exactly halfway goes to the later run.
 */
export function timeToPosition(
  parts: readonly Part[],
  time: Date,
): { position: number; time: Date } {
  const t = time.valueOf() / 1000;
  let best: Part | undefined;
  let bestDistance = Infinity;
  for (const part of parts) {
    const from = part.playlistTimestamp;
    const distance = Math.max(0, from - t, t - (from + part.length));
    if (distance <= bestDistance) {
      best = part;
      bestDistance = distance;
    }
  }
  if (!best || !Number.isFinite(t)) return { position: 0, time: new Date(NaN) };
  // The end of a run that another follows is the next run's start in the
  // joined playlist, so a time past its audio goes to just before its end
  const end =
    best === parts.at(-1) ? best.length : Math.max(0, best.length - JOIN_GAP_S);
  const offset = Math.min(Math.max(t - best.playlistTimestamp, 0), end);
  return {
    position: best.start + offset,
    time: new Date((best.playlistTimestamp + offset) * 1000),
  };
}
