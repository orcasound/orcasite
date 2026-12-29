import { useEffect, useState } from "react";

// Every function here takes its bucket as an argument -- callers pass
// feed.bucket from the API -- so there is nothing environment-specific to
// assert at module load.

const getBucketBase = (bucket: string) => `https://${bucket}.s3.amazonaws.com`;

const getTimestampURI = (bucket: string, nodeName: string) =>
  `${getBucketBase(bucket)}/${nodeName}/latest.txt`;

export const getHlsURI = (
  bucket: string,
  nodeName: string,
  timestamp: number,
) => `${getBucketBase(bucket)}/${nodeName}/hls/${timestamp}/live.m3u8`;

/**
 * @typedef {Object} TimestampFetcherOptions
 * @property {() => void} onStart Callback when the fetcher starts
 * @property {() => void} onStop Callback when the fetcher stops
 */

/**
 * @typedef {Object} TimestampFetcherResult
 * @property {boolean} isLoading Waiting for the first response for this feed
 * @property {number} timestamp The latest timestamp
 * @property {string} hlsURI The URI to the latest HLS stream
 * @property {string} awsConsoleURI The URI to the AWS console for the latest HLS stream
 */

/**
 * Starts a timer that fetches the latest timestamp from a feed
 * @param {string} bucket The bucket name of the node
 * @param {string} nodeName The name of the feed to fetch from, as defined in the S3 bucket
 * @param {TimestampFetcherOptions} options Callbacks for when the fetcher starts and stops
 * @returns {TimestampFetcherResult} The latest timestamp, HLS URI, and AWS console URI
 */
export function useTimestampFetcher(
  bucket?: string,
  nodeName?: string,
  { onStart, onStop }: { onStart?: () => void; onStop?: () => void } = {},
) {
  const timestampURI =
    nodeName && bucket ? getTimestampURI(bucket, nodeName) : undefined;
  const [latest, setLatest] = useState<{ uri: string; timestamp?: number }>();
  // Even the first render after a feed change must not use the old session.
  const isLoading = !!timestampURI && latest?.uri !== timestampURI;
  const timestamp =
    latest?.uri === timestampURI ? latest?.timestamp : undefined;

  const hlsURI =
    nodeName && bucket && timestamp
      ? getHlsURI(bucket, nodeName, timestamp)
      : undefined;
  const awsConsoleURI =
    nodeName && bucket && timestamp
      ? `https://s3.console.aws.amazon.com/s3/buckets/${bucket}/${nodeName}/hls/${timestamp}/`
      : undefined;

  useEffect(() => {
    if (!timestampURI) return;

    const pending = new Set<XMLHttpRequest>();
    let poll = 0;
    let lastSuccess = 0;
    const fetchTimestamp = () => {
      const id = ++poll;
      const xhr = new XMLHttpRequest();
      pending.add(xhr);
      xhr.open("GET", timestampURI);
      xhr.onloadend = () => {
        pending.delete(xhr);
        // When polls overlap, a slow reply must not replace a newer success.
        if (id <= lastSuccess) return;
        const timestamp = Number(xhr.responseText.trim());
        if (
          xhr.status !== 200 ||
          !Number.isSafeInteger(timestamp) ||
          timestamp <= 0
        ) {
          // A failed first poll ends the wait. Later failures keep a working stream.
          setLatest((previous) =>
            previous?.uri === timestampURI ? previous : { uri: timestampURI },
          );
          return;
        }
        lastSuccess = id;
        if (process.env.NODE_ENV === "development")
          console.log("Latest timestamp: " + timestamp);
        setLatest((previous) =>
          previous?.uri === timestampURI && previous.timestamp === timestamp
            ? previous
            : { uri: timestampURI, timestamp },
        );
      };
      xhr.send();
    };

    onStart?.();
    fetchTimestamp();
    const intervalId = setInterval(fetchTimestamp, 10000);
    return () => {
      clearInterval(intervalId);
      for (const xhr of pending) {
        xhr.onloadend = null;
        xhr.abort();
      }
      onStop?.();
    };
  }, [timestampURI, onStart, onStop]);

  return { timestamp, hlsURI, awsConsoleURI, isLoading };
}
