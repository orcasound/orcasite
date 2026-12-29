import { act, renderHook } from "@testing-library/react";

import { getHlsURI, useTimestampFetcher } from "./useTimestampFetcher";

class Poll {
  status = 200;
  responseText = "";
  onloadend?: () => void;
  open = vi.fn();
  abort = vi.fn();
  send() {
    requests.push(this);
  }
  reply(timestamp: number, status = 200) {
    this.status = status;
    this.responseText = String(timestamp);
    act(() => this.onloadend?.());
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
  const playlists: (string | undefined)[] = [];
  const { result, rerender } = renderHook(
    ({ bucket, node }) => {
      const feed = useTimestampFetcher(bucket, node);
      playlists.push(feed.hlsURI);
      return feed;
    },
    { initialProps: { bucket: "ocean", node: "north" } },
  );
  requests[0].reply(100);
  expect(result.current.hlsURI).toBe(getHlsURI("ocean", "north", 100));

  playlists.length = 0;
  rerender({ bucket, node });
  expect(playlists[0]).toBeUndefined();
  expect(result.current.hlsURI).toBeUndefined();
  expect(result.current.awsConsoleURI).toBeUndefined();
  expect(result.current.timestamp).toBeUndefined();

  requests[1].reply(200);
  expect(result.current.hlsURI).toBe(getHlsURI(bucket, node, 200));
});

it("distinguishes the first pending poll from a failure and recovers on the next poll", () => {
  const { result } = renderHook(() => useTimestampFetcher("ocean", "north"));
  expect(result.current.isLoading).toBe(true);
  requests[0].reply(0, 503);
  expect(result.current.isLoading).toBe(false);
  expect(result.current.hlsURI).toBeUndefined();

  act(() => vi.advanceTimersByTime(10000));
  requests[1].reply(200);
  act(() => vi.advanceTimersByTime(10000));
  requests[2].reply(0, 503);
  expect(result.current.hlsURI).toBe(getHlsURI("ocean", "north", 200));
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
