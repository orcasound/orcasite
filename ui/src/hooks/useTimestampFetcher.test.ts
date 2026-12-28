import { act, renderHook } from "@testing-library/react";

import { getHlsURI, useTimestampFetcher } from "./useTimestampFetcher";

class Poll {
  status = 200;
  responseText = "";
  onload?: () => void;
  onloadend?: () => void;
  open = vi.fn();
  abort = vi.fn();
  send() {
    requests.push(this);
  }
  reply(timestamp: number) {
    this.responseText = String(timestamp);
    act(() => this.onload?.());
    this.onloadend?.();
  }
}

const requests: Poll[] = [];

beforeEach(() => {
  requests.length = 0;
  vi.useFakeTimers();
  vi.stubGlobal("XMLHttpRequest", Poll);
});

afterEach(() => {
  vi.useRealTimers();
});

it.each([
  ["ocean", "south"],
  ["other", "north"],
])("waits for the timestamp of %s/%s when switching feeds", (bucket, node) => {
  const { result, rerender } = renderHook(
    ({ bucket, node }) => useTimestampFetcher(bucket, node),
    { initialProps: { bucket: "ocean", node: "north" } },
  );
  requests[0].reply(100);
  expect(result.current.hlsURI).toBe(getHlsURI("ocean", "north", 100));

  rerender({ bucket, node });
  expect(result.current.hlsURI).toBeUndefined();
  expect(result.current.awsConsoleURI).toBeUndefined();
  expect(result.current.timestamp).toBeUndefined();

  requests[1].reply(200);
  expect(result.current.hlsURI).toBe(getHlsURI(bucket, node, 200));
});

it("keeps the new playlist when an older poll returns late", () => {
  const { result } = renderHook(() => useTimestampFetcher("ocean", "north"));
  act(() => vi.advanceTimersByTime(10000));

  requests[1].reply(200);
  requests[0].reply(100);
  expect(result.current.timestamp).toBe(200);
});

it("cancels every outstanding poll when leaving a feed", () => {
  const { unmount } = renderHook(() => useTimestampFetcher("ocean", "north"));
  act(() => vi.advanceTimersByTime(10000));
  unmount();

  expect(requests[0].abort).toHaveBeenCalled();
  expect(requests[1].abort).toHaveBeenCalled();
});
