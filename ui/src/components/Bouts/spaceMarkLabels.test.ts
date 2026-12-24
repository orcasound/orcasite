import { describe, expect, it } from "vitest";

import { spaceMarkLabels } from "./spaceMarkLabels";

const marks = (values: number[]) =>
  values.map((value, i) => ({ value, label: String(i + 1) }));

describe("spaceMarkLabels", () => {
  it("keeps every label when the marks are far apart", () => {
    const result = spaceMarkLabels(marks([0, 50, 100]), 100, 1000, 30);
    expect(result.map((m) => m.label)).toEqual(["1", "2", "3"]);
  });

  it("drops a label that would overlap the last one kept", () => {
    // 1000 px for 100 s: the marks are at 0, 20, 40 and 60 px
    const result = spaceMarkLabels(marks([0, 2, 4, 6]), 100, 1000, 30);
    expect(result.map((m) => m.label)).toEqual([
      "1",
      undefined,
      "3",
      undefined,
    ]);
  });

  it("keeps a tick for every mark", () => {
    const result = spaceMarkLabels(marks([0, 1, 2, 3]), 100, 1000, 30);
    expect(result.map((m) => m.value)).toEqual([0, 1, 2, 3]);
  });

  it("spaces labels in order of position, whatever their numbers", () => {
    // Numbered by timestamp, but placed where the listener was in the audio
    const input = [
      { value: 2, label: "1" },
      { value: 0, label: "2" },
      { value: 50, label: "3" },
    ];
    const result = spaceMarkLabels(input, 100, 1000, 30);
    expect(result).toEqual([
      { value: 2, label: undefined },
      { value: 0, label: "2" },
      { value: 50, label: "3" },
    ]);
  });

  it("keeps every label before the slider's width is known", () => {
    const result = spaceMarkLabels(marks([0, 1, 2]), 100, 0, 30);
    expect(result.map((m) => m.label)).toEqual(["1", "2", "3"]);
  });
});
