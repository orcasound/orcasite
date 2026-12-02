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
