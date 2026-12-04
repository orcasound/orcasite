import {
  joinPlaylists,
  parsePlaylist,
  positionToTime,
  timeToPosition,
  totalLength,
} from "./joinedPlaylist";

const base = "https://audio-orcasound-net.s3.amazonaws.com/rpi_north_sjc/hls";
// rpi_north_sjc's runs that started at 2026-12-02T08:00:18Z and
// 2026-12-03T08:00:17Z
const dec2 = 1796198418;
const dec3 = 1796284817;

const playlist = (durations: number[]) =>
  [
    "#EXTM3U",
    "#EXT-X-VERSION:3",
    "#EXT-X-MEDIA-SEQUENCE:0",
    "#EXT-X-ALLOW-CACHE:YES",
    "#EXT-X-TARGETDURATION:11",
    ...durations.flatMap((d, i) => [`#EXTINF:${d},`, `live${i}.ts`]),
    "",
  ].join("\n");

describe("parsePlaylist", () => {
  it("reads each segment's duration and makes its address absolute", () => {
    const url = `${base}/${dec2}/live.m3u8`;
    expect(parsePlaylist(playlist([10.005456, 9.5]), url)).toEqual([
      { duration: 10.005456, uri: `${base}/${dec2}/live0.ts` },
      { duration: 9.5, uri: `${base}/${dec2}/live1.ts` },
    ]);
  });

  it("finds nothing in a playlist without segments", () => {
    expect(parsePlaylist("#EXTM3U\n", `${base}/${dec2}/live.m3u8`)).toEqual([]);
  });

  it("tolerates Windows line endings", () => {
    const text = playlist([10]).replaceAll("\n", "\r\n");
    expect(parsePlaylist(text, `${base}/${dec2}/live.m3u8`)).toHaveLength(1);
  });
});

const seg = (ts: number, n: number, duration = 10) =>
  Array.from({ length: n }, (_, i) => ({
    duration,
    uri: `${base}/${ts}/live${i}.ts`,
  }));

// The last 2 segments of a run that ends 9 s before the next starts, then
// the first 3 of the next
const day1 = {
  id: "day1",
  playlistTimestamp: dec3 - 20 - 9,
  segments: seg(dec3 - 29, 2),
};
const day2 = { id: "day2", playlistTimestamp: dec3, segments: seg(dec3, 3) };

describe("joinPlaylists", () => {
  it("writes one finished playlist with a discontinuity between runs", () => {
    const { text } = joinPlaylists([day2, day1]);
    const lines = text.split("\n");
    expect(lines.slice(0, 5)).toEqual([
      "#EXTM3U",
      "#EXT-X-VERSION:3",
      "#EXT-X-PLAYLIST-TYPE:VOD",
      "#EXT-X-TARGETDURATION:10",
      "#EXT-X-MEDIA-SEQUENCE:0",
    ]);
    expect(lines.filter((l) => l === "#EXT-X-DISCONTINUITY")).toHaveLength(1);
    // in order of start, whatever order they came in
    expect(lines.indexOf("#EXT-X-DISCONTINUITY")).toBe(
      lines.indexOf(day2.segments[0].uri) - 2,
    );
    expect(lines.at(-2)).toBe("#EXT-X-ENDLIST");
  });

  it("rounds the target duration up to the longest segment", () => {
    const { text } = joinPlaylists([
      { ...day1, segments: seg(day1.playlistTimestamp, 1, 10.005) },
    ]);
    expect(text).toContain("#EXT-X-TARGETDURATION:11\n");
  });

  it("records where each run starts and how long it is", () => {
    expect(joinPlaylists([day1, day2]).parts).toEqual([
      {
        id: "day1",
        playlistTimestamp: day1.playlistTimestamp,
        start: 0,
        length: 20,
      },
      { id: "day2", playlistTimestamp: dec3, start: 20, length: 30 },
    ]);
  });

  it("leaves out a run without segments", () => {
    const { text, parts } = joinPlaylists([{ ...day1, segments: [] }, day2]);
    expect(parts.map(({ id }) => id)).toEqual(["day2"]);
    expect(text).not.toContain("#EXT-X-DISCONTINUITY");
  });
});

describe("positions and times", () => {
  const { parts } = joinPlaylists([day1, day2]);
  const at = (secondsFromDec3: number) =>
    new Date((dec3 + secondsFromDec3) * 1000);

  it("is 50 s long", () => expect(totalLength(parts)).toBe(50));

  it.each([
    [0, -29],
    [15, -14],
    [20, 0], // the join is the start of the second run
    [35, 15],
    [50, 30],
  ])("position %d is %d s from the second run's start", (position, s) => {
    expect(positionToTime(parts, position)).toEqual(at(s));
  });

  it("clamps positions outside the playlist", () => {
    expect(positionToTime(parts, -5)).toEqual(at(-29));
    expect(positionToTime(parts, 99)).toEqual(at(30));
  });

  it.each([
    [-14, 15, -14],
    [15, 35, 15],
    [0, 20, 0],
  ])("a time with audio, %d s, is at position %d", (s, position, back) => {
    expect(timeToPosition(parts, at(s))).toEqual({
      position,
      time: at(back),
    });
  });

  it("moves a time in the gap to the nearer run's audio", () => {
    // the first run's audio ends at -9
    // just before the join, so that the position and the time are the same
    // audio
    const first = timeToPosition(parts, at(-7));
    expect(first.position).toBeCloseTo(19.99);
    expect(first.time.valueOf()).toBeCloseTo(at(-9.01).valueOf());
    expect(positionToTime(parts, first.position)).toEqual(first.time);
    expect(timeToPosition(parts, at(-2))).toEqual({
      position: 20,
      time: at(0),
    });
  });

  it("sends a time exactly halfway across the gap to the later run", () => {
    expect(timeToPosition(parts, at(-4.5)).time).toEqual(at(0));
  });

  it("moves times before and after all audio to its ends", () => {
    expect(timeToPosition(parts, at(-100))).toEqual({
      position: 0,
      time: at(-29),
    });
    expect(timeToPosition(parts, at(100))).toEqual({
      position: 50,
      time: at(30),
    });
  });

  it("round-trips every position", () => {
    for (let p = 0; p <= 50; p += 0.5) {
      expect(timeToPosition(parts, positionToTime(parts, p)).position).toBe(p);
    }
  });

  it("has no position without runs", () => {
    expect(positionToTime([], 0).valueOf()).toBeNaN();
    expect(timeToPosition([], at(0)).time.valueOf()).toBeNaN();
  });
});
