import { describe, expect, it, vi } from "vitest";

import { CacheTimeoutError, expiringCache } from "./expiringCache";

function setup(maxEntries = 10) {
  let time = 0;
  const cache = expiringCache<string>({
    maxEntries,
    timeoutMs: 60_000,
    now: () => time,
  });
  return {
    cache,
    advance: (ms: number) => {
      time += ms;
    },
  };
}

describe("expiringCache", () => {
  it("makes a value once while it is fresh", async () => {
    const { cache, advance } = setup();
    const make = vi.fn(async () => ({ value: "a", ttlMs: 1000 }));

    expect(await cache.get("k", make)).toBe("a");
    advance(999);
    expect(await cache.get("k", make)).toBe("a");
    expect(make).toHaveBeenCalledTimes(1);
  });

  it("makes the value again once it expires", async () => {
    const { cache, advance } = setup();
    const make = vi.fn(async () => ({ value: "a", ttlMs: 1000 }));

    await cache.get("k", make);
    advance(1000);
    await cache.get("k", make);
    expect(make).toHaveBeenCalledTimes(2);
  });

  it("shares one computation among callers that arrive while it runs", async () => {
    const { cache } = setup();
    let finish!: (made: { value: string; ttlMs: number }) => void;
    const make = vi.fn(
      () => new Promise<{ value: string; ttlMs: number }>((r) => (finish = r)),
    );

    const first = cache.get("k", make);
    const second = cache.get("k", make);
    finish({ value: "a", ttlMs: 1000 });

    expect(await first).toBe("a");
    expect(await second).toBe("a");
    expect(make).toHaveBeenCalledTimes(1);
  });

  it("forgets a computation that fails", async () => {
    const { cache } = setup();

    await expect(
      cache.get("k", async () => {
        throw new Error("boom");
      }),
    ).rejects.toThrow("boom");
    expect(cache.size).toBe(0);
    expect(
      await cache.get("k", async () => ({ value: "b", ttlMs: 1000 })),
    ).toBe("b");
  });

  it("drops the oldest entry when full", async () => {
    const { cache } = setup(2);
    const make = (value: string) => vi.fn(async () => ({ value, ttlMs: 1000 }));

    await cache.get("a", make("a"));
    await cache.get("b", make("b"));
    await cache.get("c", make("c"));
    expect(cache.size).toBe(2);

    const again = make("a2");
    expect(await cache.get("a", again)).toBe("a2");
    expect(again).toHaveBeenCalledTimes(1);
  });

  it("keeps an entry that is still being made when full", async () => {
    const { cache } = setup(1);
    let finish!: (made: { value: string; ttlMs: number }) => void;
    const slow = vi.fn(
      () => new Promise<{ value: string; ttlMs: number }>((r) => (finish = r)),
    );

    const first = cache.get("a", slow);
    await cache.get("b", async () => ({ value: "b", ttlMs: 1000 }));
    const second = cache.get("a", slow);
    finish({ value: "a", ttlMs: 1000 });

    expect(await first).toBe("a");
    expect(await second).toBe("a");
    expect(slow).toHaveBeenCalledTimes(1);
  });

  it("returns to its limit once a burst of computations finishes", async () => {
    const { cache } = setup(2);
    const finishers: (() => void)[] = [];
    const pending = ["a", "b", "c"].map((key) =>
      cache.get(
        key,
        () =>
          new Promise((r) =>
            finishers.push(() => r({ value: key, ttlMs: 1000 })),
          ),
      ),
    );
    expect(cache.size).toBe(3);

    finishers.forEach((finish) => finish());
    await Promise.all(pending);
    expect(cache.size).toBe(2);
  });

  it("gives up on a computation that stalls, so the next caller starts afresh", async () => {
    vi.useFakeTimers();
    try {
      const cache = expiringCache<string>({ maxEntries: 10, timeoutMs: 1000 });
      const stalled = cache.get("k", () => new Promise<never>(() => undefined));
      const waiting = cache.get("k", async () => ({
        value: "unused",
        ttlMs: 1,
      }));

      vi.advanceTimersByTime(1000);
      await expect(stalled).rejects.toThrow(CacheTimeoutError);
      await expect(waiting).rejects.toThrow(CacheTimeoutError);
      expect(cache.size).toBe(0);

      const make = vi.fn(async () => ({ value: "a", ttlMs: 1000 }));
      expect(await cache.get("k", make)).toBe("a");
      expect(make).toHaveBeenCalledTimes(1);
    } finally {
      vi.useRealTimers();
    }
  });
});
