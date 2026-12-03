import {
  atEndOf,
  clampToStream,
  nextStream,
  offsetToTime,
  streamForTime,
  timeToOffset,
  withEnds,
} from "./streamTime";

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

// Three nightly runs of rpi_north_sjc, as production has them
const runs = [
  {
    id: "dec1",
    playlistTimestamp: "1796112018",
    startTime: "2026-12-01T08:00:18.000Z",
    endTime: "2026-12-02T08:00:08.011Z",
  },
  {
    id: "nov30",
    playlistTimestamp: "1796025618",
    startTime: "2026-11-30T08:00:18.000Z",
    endTime: "2026-12-01T08:00:08.007Z",
  },
  {
    id: "dec2",
    playlistTimestamp: "1796198418",
    startTime: "2026-12-02T08:00:18.000Z",
    endTime: null,
  },
];
const at = (iso: string) => new Date(iso);

describe("streamForTime", () => {
  it("picks the run that contains the time", () => {
    expect(streamForTime(runs, at("2026-12-02T07:59:23Z"))?.id).toBe("dec1");
    expect(streamForTime(runs, at("2026-12-02T08:00:20Z"))?.id).toBe("dec2");
  });

  it("treats a run with no end as still going", () => {
    expect(streamForTime(runs, at("2026-12-09T00:00:00Z"))?.id).toBe("dec2");
  });

  it("picks the nearer run for a time in the gap between runs", () => {
    expect(streamForTime(runs, at("2026-12-02T08:00:10Z"))?.id).toBe("dec1");
    expect(streamForTime(runs, at("2026-12-02T08:00:16Z"))?.id).toBe("dec2");
  });

  it("picks the earliest run for a time before all of them", () => {
    expect(streamForTime(runs, at("2026-11-01T00:00:00Z"))?.id).toBe("nov30");
  });

  it("gives nothing when there are no runs", () => {
    expect(streamForTime([], at("2026-12-02T08:00:00Z"))).toBeUndefined();
  });
});

describe("clampToStream", () => {
  it("moves a time in the gap to the end of the earlier run", () => {
    expect(
      clampToStream(runs[0], at("2026-12-02T08:00:10Z")).toISOString(),
    ).toBe("2026-12-02T08:00:08.011Z");
  });

  it("moves a time in the gap to the start of the later run", () => {
    expect(
      clampToStream(runs[2], at("2026-12-02T08:00:16Z")).toISOString(),
    ).toBe("2026-12-02T08:00:18.000Z");
  });

  it("leaves a time inside the run alone", () => {
    const time = at("2026-12-02T09:00:00Z");
    expect(clampToStream(runs[2], time)).toEqual(time);
  });
});

describe("nextStream", () => {
  it("finds the run that starts next, whatever the order", () => {
    expect(nextStream(runs, runs[1])?.id).toBe("dec1");
    expect(nextStream(runs, runs[0])?.id).toBe("dec2");
  });

  it("gives nothing after the latest run", () => {
    expect(nextStream(runs, runs[2])).toBeUndefined();
  });
});

describe("atEndOf", () => {
  it("is true within the slack before the end", () => {
    expect(atEndOf(runs[0], at("2026-12-02T08:00:07.5Z"), 1000)).toBe(true);
    expect(atEndOf(runs[0], at("2026-12-02T08:00:06Z"), 1000)).toBe(false);
  });

  it("is never true for a run still going", () => {
    expect(atEndOf(runs[2], at("2030-01-01T00:00:00Z"), 1000)).toBe(false);
  });
});

describe("withEnds", () => {
  it("ends a run with no end where the next run starts", () => {
    const unended = runs.map((run) =>
      run.id === "dec1" ? { ...run, endTime: null } : run,
    );
    const dec1 = withEnds(unended).find(({ id }) => id === "dec1");
    expect(new Date(dec1!.endTime!).toISOString()).toBe(
      "2026-12-02T08:00:18.000Z",
    );
  });

  it("leaves the latest run, and runs that have an end, alone", () => {
    const ended = withEnds(runs);
    expect(ended.find(({ id }) => id === "dec2")?.endTime).toBeNull();
    expect(ended.find(({ id }) => id === "nov30")).toBe(runs[1]);
  });
});

describe("a run with no times at all", () => {
  it("is never chosen over a run that has them", () => {
    const broken = { id: "broken", playlistTimestamp: null, startTime: null };
    expect(
      streamForTime([broken, ...runs], at("2026-12-02T09:00:00Z"))?.id,
    ).toBe("dec2");
  });
});
