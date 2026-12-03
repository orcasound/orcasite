import _ from "lodash";

// A node writes one HLS playlist per run, in a folder named for the Unix time
// the run started. A position in that playlist (the player's currentTime, or
// a detection's playerOffset) counts seconds from that time.

// The schema allows a stream without one. Every time computed from a missing
// timestamp is then an Invalid Date rather than a wrong time.
type PlaylistTimestamp = string | number | null | undefined;

/** When the playlist's first segment starts. */
const playlistStart = (playlistTimestamp: PlaylistTimestamp) =>
  new Date(
    // Number(null) and Number("") are 0, which would be 1970
    playlistTimestamp === null || playlistTimestamp === ""
      ? NaN
      : Number(playlistTimestamp) * 1000,
  );

/** The time at a position in the playlist. */
export const offsetToTime = (
  playlistTimestamp: PlaylistTimestamp,
  offsetSeconds: number,
) =>
  new Date(playlistStart(playlistTimestamp).valueOf() + offsetSeconds * 1000);

/** The position in the playlist of a time, in seconds with fractions. */
export const timeToOffset = (
  playlistTimestamp: PlaylistTimestamp,
  time: Date,
) => (time.valueOf() - playlistStart(playlistTimestamp).valueOf()) / 1000;

/**
 * One run of a node: its playlist, and when the run started and ended. A run
 * still going has no end. Nodes restart every night, so a bout that crosses
 * local midnight crosses from one run to the next, with a gap of about ten
 * seconds between them.
 */
type Stream = {
  id: string;
  playlistTimestamp?: PlaylistTimestamp;
  startTime?: Date | string | null;
  endTime?: Date | string | null;
};

// The playlist starts when the run does, so it stands in for a missing start
const startOf = (stream: Stream) =>
  (stream.startTime
    ? new Date(stream.startTime)
    : playlistStart(stream.playlistTimestamp)
  ).valueOf();

/** When a run started. */
export const streamStart = (stream: Stream) => new Date(startOf(stream));
const endOf = (stream: Stream) =>
  stream.endTime ? new Date(stream.endTime).valueOf() : Infinity;

/** How far a time is from a run, in milliseconds; 0 if inside it. */
const distance = (stream: Stream, time: Date) => {
  const d = Math.max(
    0,
    startOf(stream) - time.valueOf(),
    time.valueOf() - endOf(stream),
  );
  // A run with neither a start nor a playlist timestamp is nowhere
  return Number.isNaN(d) ? Infinity : d;
};

/**
 * The run to play a time from: the one that contains it, or the nearest when
 * the time falls in a gap between runs or outside all of them. A time exactly
 * halfway goes to the later run.
 */
export function streamForTime<S extends Stream>(
  streams: readonly S[],
  time: Date,
): S | undefined {
  let best: S | undefined;
  for (const stream of streams) {
    const d = distance(stream, time);
    const bestD = best && distance(best, time);
    if (
      best === undefined ||
      bestD === undefined ||
      d < bestD ||
      (d === bestD && startOf(stream) > startOf(best))
    ) {
      best = stream;
    }
  }
  return best;
}

/** The time itself if it is inside the run, otherwise the nearer end. */
export const clampToStream = (stream: Stream, time: Date) =>
  new Date(Math.min(Math.max(time.valueOf(), startOf(stream)), endOf(stream)));

/** The run that starts next after this one. */
export const nextStream = <S extends Stream>(
  streams: readonly S[],
  stream: Stream,
): S | undefined =>
  _.minBy(
    streams.filter((s) => startOf(s) > startOf(stream)),
    startOf,
  );

/** Whether a time is at, or within `slackMs` before, the end of a run. */
export const atEndOf = (stream: Stream, time: Date, slackMs: number) =>
  time.valueOf() >= endOf(stream) - slackMs;

/**
 * The runs, each with an end. The server fills in a run's end in a background
 * job after the next run starts, so a finished run can still have none; it
 * then ends where the next one starts. The latest run keeps no end.
 */
export function withEnds<S extends Stream>(
  streams: readonly S[],
): Array<Omit<S, "endTime"> & { endTime?: S["endTime"] | Date }> {
  return streams.map((stream) => {
    if (stream.endTime) return stream;
    const next = nextStream(streams, stream);
    return next ? { ...stream, endTime: streamStart(next) } : stream;
  });
}
