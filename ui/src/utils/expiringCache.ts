// Keeps a few values for a limited time, by key.
//
// `get` stores the promise rather than its result, so callers that ask for
// the same key while the value is still being made wait for that one
// computation instead of starting their own. A computation that fails is
// forgotten, so the next caller tries again.
//
// When the cache is full, the finished entry stored longest ago is dropped.
// Entries still being made are kept, so that callers keep sharing them; while
// many are being made at once the cache can hold more than `maxEntries`.
//
// A computation that hasn't settled after `timeoutMs` counts as failed: its
// callers get an error and the entry is dropped, so a stalled computation
// can't hold up every later caller. The stalled work itself carries on until
// it ends on its own; this only stops the cache waiting for it.

type Entry<T> = {
  value: Promise<{ value: T; ttlMs: number }>;
  expires: number;
};

export class CacheTimeoutError extends Error {}

export function expiringCache<T>({
  maxEntries,
  timeoutMs,
  now = Date.now,
}: {
  maxEntries: number;
  timeoutMs: number;
  now?: () => number;
}) {
  const entries = new Map<string, Entry<T>>();

  function dropOldestFinished() {
    for (const [key, entry] of entries) {
      if (entries.size <= maxEntries) return;
      if (entry.expires !== Infinity) entries.delete(key);
    }
  }

  return {
    // `make` returns the value and how long to keep it. Until it settles, the
    // entry has no expiry, so a slow computation is never started twice.
    get(key: string, make: () => Promise<{ value: T; ttlMs: number }>) {
      const found = entries.get(key);
      if (found && found.expires > now()) {
        return found.value.then((made) => made.value);
      }
      entries.delete(key);

      const value = withTimeout(make(), timeoutMs);
      const entry: Entry<T> = { value, expires: Infinity };
      entries.set(key, entry);
      dropOldestFinished();

      return value.then(
        (made) => {
          entry.expires = now() + made.ttlMs;
          dropOldestFinished();
          return made.value;
        },
        (error) => {
          if (entries.get(key) === entry) entries.delete(key);
          throw error;
        },
      );
    },

    get size() {
      return entries.size;
    },
  };
}

function withTimeout<V>(promise: Promise<V>, ms: number): Promise<V> {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const timeout = new Promise<never>((_, reject) => {
    timer = setTimeout(
      () => reject(new CacheTimeoutError(`Gave up after ${ms} ms`)),
      ms,
    );
  });
  return Promise.race([promise, timeout]).finally(() => clearTimeout(timer));
}
