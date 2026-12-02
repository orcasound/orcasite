import { offsetToTime, timeToOffset } from "./streamTime";

// rpi_north_sjc's run that started at 2026-12-02T08:00:18Z
const playlistTimestamp = "1796198418";

describe("offsetToTime", () => {
  it("counts seconds from the playlist's folder name", () => {
    expect(offsetToTime(playlistTimestamp, 2.5).toISOString()).toBe(
      "2026-12-02T08:00:20.500Z",
    );
  });

  it("takes a number as well as a string", () => {
    expect(offsetToTime(1796198418, 0).toISOString()).toBe(
      "2026-12-02T08:00:18.000Z",
    );
  });

  it.each([null, undefined, ""])(
    "gives an Invalid Date when the timestamp is %j",
    (missing) => {
      expect(offsetToTime(missing, 0).valueOf()).toBeNaN();
    },
  );
});

describe("timeToOffset", () => {
  it("keeps fractions of a second", () => {
    expect(
      timeToOffset(playlistTimestamp, new Date("2026-12-02T08:00:20.638Z")),
    ).toBeCloseTo(2.638);
  });

  it("is negative before the playlist starts", () => {
    expect(
      timeToOffset(playlistTimestamp, new Date("2026-12-02T07:59:23Z")),
    ).toBe(-55);
  });
});
