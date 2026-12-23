import { openingTimeline } from "./openingTimeline";

const targetTime = new Date("2026-12-23T00:21:13.000Z");
const now = new Date("2026-12-24T00:00:00.000Z");

describe("openingTimeline", () => {
  it("opens on the quarter hours around the target time", () => {
    expect(openingTimeline({ targetTime, now })).toEqual({
      start: new Date("2026-12-23T00:15:00.000Z"),
      end: new Date("2026-12-23T00:30:00.000Z"),
    });
  });

  it("leaves at least five minutes either side", () => {
    expect(
      openingTimeline({
        targetTime: new Date("2026-12-23T00:28:00.000Z"),
        now,
      }).end,
    ).toEqual(new Date("2026-12-23T00:45:00.000Z"));
    expect(
      openingTimeline({
        targetTime: new Date("2026-12-23T00:17:00.000Z"),
        now,
      }).start,
    ).toEqual(new Date("2026-12-23T00:00:00.000Z"));
  });

  it("reaches past the end of a bout", () => {
    expect(
      openingTimeline({
        targetTime,
        boutEndTime: new Date("2026-12-23T01:02:00.000Z"),
        now,
      }).end,
    ).toEqual(new Date("2026-12-23T01:15:00.000Z"));
  });

  it("reaches as far as a link asks, and starts where it would without", () => {
    expect(
      openingTimeline({
        targetTime,
        until: new Date("2026-12-23T02:08:28.000Z"),
        now,
      }),
    ).toEqual({
      start: new Date("2026-12-23T00:15:00.000Z"),
      end: new Date("2026-12-23T02:15:00.000Z"),
    });
  });

  it("ignores an until before the target time", () => {
    expect(
      openingTimeline({
        targetTime,
        until: new Date("2026-12-22T00:00:00.000Z"),
        now,
      }),
    ).toEqual(openingTimeline({ targetTime, now }));
  });

  it("shows at most six hours for a link, but a whole bout", () => {
    const later = new Date("2027-01-23T00:00:00.000Z");
    const muchLater = new Date("2027-02-01T00:00:00.000Z");
    expect(
      openingTimeline({ targetTime, until: later, now: muchLater }).end,
    ).toEqual(new Date("2026-12-23T06:30:00.000Z"));
    expect(
      openingTimeline({
        targetTime,
        boutEndTime: new Date("2026-12-23T08:21:00.000Z"),
        now: muchLater,
      }).end,
    ).toEqual(new Date("2026-12-23T08:30:00.000Z"));
  });

  it("never reaches past now", () => {
    const soon = new Date("2026-12-23T00:40:00.000Z");
    expect(
      openingTimeline({
        targetTime,
        until: new Date("2026-12-23T02:00:00.000Z"),
        now: soon,
      }).end,
    ).toEqual(soon);
  });
});
