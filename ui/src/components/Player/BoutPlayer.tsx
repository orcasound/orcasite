import { Box, Typography } from "@mui/material";
import { format } from "date-fns";
import dynamic from "next/dynamic";
import { useCallback, useEffect, useMemo, useRef, useState } from "react";

import { Feed, FeedStream } from "@/graphql/generated";
import { getHlsURI } from "@/hooks/useTimestampFetcher";

import { type PlayerStatus } from "./Player";
import PlayPauseButton from "./PlayPauseButton";
import {
  atEndOf,
  clampToStream,
  nextStream,
  offsetToTime,
  streamForTime,
  streamStart,
  timeToOffset,
  withEnds,
} from "./streamTime";
import { type VideoJSPlayer } from "./VideoJS";

const VideoJS = dynamic(() => import("./VideoJS"));

export type PlayerControls = {
  setPlayerTime: (time: Date) => void;
  play: () => void;
  pause: () => void;
  paused: () => boolean;
};

type BoutFeedStream = Pick<
  FeedStream,
  "id" | "playlistTimestamp" | "startTime" | "endTime"
>;

// A finished run's playlist ends, so the player reports ended at the end of
// its audio. The end time and playlist length are fallbacks, and playback
// may stop a moment short of either.
const END_OF_RUN_SLACK_MS = 100;

type Segments = { duration: number }[];
const lengths = new WeakMap<Segments, number>();

/**
 * How many seconds of audio the player's playlist holds, or undefined before
 * it loads. A finished run's end time can be missing, or later than its last
 * segment, so this says where its audio stops.
 */
type Vhs = { playlists?: { media?: () => { segments?: Segments } } };
// video.js doesn't type its HLS engine
const hlsEngine = (player: VideoJSPlayer) =>
  (player.tech(true) as unknown as { vhs?: Vhs } | undefined)?.vhs;

function playlistLength(player: VideoJSPlayer) {
  const segments = hlsEngine(player)?.playlists?.media?.()?.segments;
  if (!segments?.length) return undefined;
  // A day's playlist has over 8,000 segments, and this runs every 10 ms
  let length = lengths.get(segments);
  if (length === undefined) {
    length = segments.reduce((sum, { duration }) => sum + duration, 0);
    lengths.set(segments, length);
  }
  return length;
}

// How often sync() may call play() again when the player stays paused. A
// play() before the playlist has loaded can do nothing at all.
const PLAY_RETRY_MS = 500;

// Playback that hasn't moved for this long, this close before the next run,
// has reached the end of the run's audio
const STUCK_MS = 2000;
const STUCK_NEAR_NEXT_MS = 15_000;

/**
 * Plays a feed's audio around a bout. A node writes a new playlist each time
 * it restarts, which it does every night, so the player plays the run under
 * the play head and moves to another run when the play head does.
 *
 * Whether audio should be playing is stored in one place, `wantPlaying`,
 * which only the listener's actions and the end of the range change. The
 * players come and go as the play head crosses runs; sync() brings whichever
 * is mounted in line with `wantPlaying` and the play head, and is safe to call
 * at any time.
 */
export function BoutPlayer({
  feed,
  feedStreams: feedStreamsGiven,
  targetTime,
  getStartTime,
  maxTimeNum,
  onPlayerInit,
  onPlayerTimeUpdate,
  setPlayerTimeRef,
}: {
  feed: Pick<Feed, "bucket" | "nodeName">;
  /** Every run of the node in the timeline, in any order. Not empty. */
  feedStreams: BoutFeedStream[];
  targetTime: Date;
  /**
   * Where the play head is now. The page moves it too, when the spectrogram
   * is dragged, so the player reads it from here. Defaults to where the player
   * last put it.
   */
  getStartTime?: () => Date;
  maxTimeNum: number;
  onPlayerInit?: (playerControls: PlayerControls) => void;
  onPlayerTimeUpdate?: (time: Date) => void;
  setPlayerTimeRef?: (time: Date) => void;
}) {
  const feedStreams = useMemo(
    () => withEnds(feedStreamsGiven),
    [feedStreamsGiven],
  );

  // The run being played. Changing it gives the VideoJS component a new key,
  // so React replaces the player with one for the new run's playlist.
  const [streamId, setStreamId] = useState(
    () => streamForTime(feedStreams, getStartTime?.() ?? targetTime)?.id,
  );
  const feedStream =
    feedStreams.find(({ id }) => id === streamId) ??
    streamForTime(feedStreams, getStartTime?.() ?? targetTime) ??
    feedStreams[0];
  const hlsURI = getHlsURI(
    feed.bucket,
    feed.nodeName,
    Number(feedStream.playlistTimestamp),
  );

  // What the button shows comes from these, never from the player's events
  // alone: an outgoing player's pause must not read as the listener's.
  const [wantPlaying, setWantPlayingState] = useState(false);
  const [started, setStarted] = useState(false);
  const [audible, setAudible] = useState(false);
  const [errored, setErrored] = useState(false);
  const [playerTime, setPlayerTime] = useState<Date>(targetTime);

  const wantPlayingRef = useRef(false);
  // Where the play head is, when the page doesn't say
  const headRef = useRef<Date>(targetTime);
  // The run that should be playing, updated at once rather than when React
  // next renders, so that two calls in a row compare against the right run
  const streamIdRef = useRef(feedStream.id);
  // The mounted player, the run it was made for, and whether its playlist has
  // loaded and it has gone to the play head
  const mountedRef = useRef<{
    streamId: string;
    player: VideoJSPlayer;
    loaded: boolean;
  } | null>(null);
  const lastPlayRef = useRef(0);
  // When the play head last moved while playing, to notice playback that
  // has stuck at the end of a run
  const lastTimeRef = useRef(0);
  const lastMovedRef = useRef(0);
  // The page keeps the controls after this component unmounts; they must
  // not start a timer then
  const unmountedRef = useRef(false);
  const intervalRef = useRef<NodeJS.Timeout>(undefined);

  // The handlers read the props through this ref, to see their latest values
  // rather than those of the render that made them.
  const props = useRef({
    feedStreamsGiven,
    feedStreams,
    getStartTime,
    maxTimeNum,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
  });
  props.current = {
    feedStreamsGiven,
    feedStreams,
    getStartTime,
    maxTimeNum,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
  };

  // A run that has ended, or that a later run follows, is over, but its
  // playlist has no end tag, so the HLS engine would treat it as live: it
  // would refuse to seek into the last three segments, about 30 seconds, and
  // fetch the whole day's playlist again every ten seconds. Adding the tag as
  // the playlist is read tells it the run is over.
  const finished =
    !!feedStream.endTime || nextStream(feedStreams, feedStream) !== undefined;
  const playerOptions = useMemo(
    () => ({
      autoplay: false,
      html5: {
        // Use video.js's HLS engine even where the browser plays HLS itself,
        // as Safari does, so the end tag below and the playlist's length
        // work everywhere Media Source does. The engine requires the tracks
        // to be its own.
        nativeAudioTracks: false,
        nativeVideoTracks: false,
        vhs: {
          overrideNative: true,
          customTagMappers: [
            // On first play the engine jumps to the start tag, or without
            // one, to the live edge of a run still going; Safari stuck
            // there. Start where the play head is, read each time the
            // playlist is.
            {
              expression: /^#EXTM3U/,
              map: () => {
                const offset = timeToOffset(
                  feedStream.playlistTimestamp,
                  clampToStream(feedStream, head()),
                );
                return `#EXT-X-START:TIME-OFFSET=${Math.max(0, offset).toFixed(3)}`;
              },
            },
            ...(finished
              ? [{ expression: /^#EXTM3U/, map: () => "#EXT-X-ENDLIST" }]
              : []),
          ],
        },
      },
      sources: [
        {
          src: hlsURI,
          type: "application/x-mpegurl",
        },
      ],
    }),
    // Only when the player is made: changing the options of a mounted player
    // reloads its source, so a run that finishes while it plays stays live
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [hlsURI],
  );

  const head = useCallback(
    () => props.current.getStartTime?.() ?? headRef.current,
    [],
  );

  const moveHead = useCallback((time: Date) => {
    headRef.current = time;
    setPlayerTime(time);
    props.current.setPlayerTimeRef?.(time);
  }, []);

  /** The mounted player, if it is for the run that should be playing. */
  const currentPlayer = useCallback(() => {
    const mounted = mountedRef.current;
    return mounted?.streamId === streamIdRef.current ? mounted : null;
  }, []);

  const sync = useCallback(() => {
    const stream = streamForTime(props.current.feedStreams, head());
    if (stream && stream.id !== streamIdRef.current) {
      streamIdRef.current = stream.id;
      setStreamId(stream.id);
      setAudible(false);
    }
    const mounted = mountedRef.current;
    if (!mounted) return;
    const { player } = mounted;
    if (mounted.streamId !== streamIdRef.current) {
      // The run's player is on its way; silence the one leaving
      player.autoplay(false);
      if (!player.paused()) player.pause();
      return;
    }
    if (!wantPlayingRef.current) {
      player.autoplay(false);
      if (!player.paused()) player.pause();
      return;
    }
    // An ended player would restart from the beginning on play(); the timer
    // moves on from it instead
    if (!player.paused() || player.ended()) return;
    // play() before the playlist has loaded can do nothing, so also have
    // video.js start the player when it can, and try play() again later
    if (!mounted.loaded) player.autoplay(true);
    const now = Date.now();
    if (now - lastPlayRef.current < PLAY_RETRY_MS) return;
    lastPlayRef.current = now;
    try {
      player.play()?.catch((e: unknown) => {
        // The browser refused to play without the listener's gesture
        if (e instanceof DOMException && e.name === "NotAllowedError") {
          setWantPlaying(false);
        }
      });
    } catch (e) {
      console.error(e);
    }
    // setWantPlaying is declared below and stable
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [head]);

  // While audio should be playing: report the time, stop at the end of the
  // range, carry on into the next run, and keep the player in line. This runs
  // whether or not the player is making sound, so it also moves on from a run
  // whose audio has stopped. 'timeupdate' is too slow for the spectrogram
  // (https://github.com/videojs/video.js/issues/4322).
  const tick = useCallback(() => {
    const mounted = currentPlayer();
    if (!mounted?.loaded) {
      sync();
      return;
    }
    const { player } = mounted;
    const stream = props.current.feedStreams.find(
      ({ id }) => id === mounted.streamId,
    );
    if (!stream) return;
    const time = offsetToTime(
      stream.playlistTimestamp,
      player.currentTime() ?? 0,
    );
    const { feedStreams, maxTimeNum, onPlayerTimeUpdate } = props.current;
    if (time.valueOf() > maxTimeNum) {
      setWantPlaying(false);
      return;
    }
    if (!player.paused()) {
      headRef.current = time;
      onPlayerTimeUpdate?.(time);
    }
    const now = Date.now();
    if (time.valueOf() !== lastTimeRef.current) {
      lastTimeRef.current = time.valueOf();
      lastMovedRef.current = now;
    }
    // Move on at the run's end time, where its playlist's audio stops, or
    // where playback has stuck just before the next run: Safari plays HLS
    // itself, so neither the playlist's length nor its end tag is there
    const next = nextStream(feedStreams, stream);
    // A run still going has neither an end time nor a successor; its
    // playlist grows, so wait for more audio
    if (!next && !stream.endTime) {
      sync();
      return;
    }
    const length = playlistLength(player);
    // Handing off may come a moment early; the last run plays to its end
    const slackMs = next ? END_OF_RUN_SLACK_MS : 0;
    // The server records a run's end time at the end of its audio; one that
    // withEnds filled in is the next run's start, about ten seconds later
    const endRecorded = props.current.feedStreamsGiven.some(
      ({ id, endTime }) => id === stream.id && endTime,
    );
    // Only where the browser plays HLS itself, as on an iPhone without Media
    // Source, and the run's end wasn't recorded: then there is no end tag,
    // no playlist length and no end time, and playback that has stopped just
    // before the next run is taken as the end of the audio. A stall in the
    // last few seconds of audio looks the same and skips them.
    const stuck =
      next !== undefined &&
      !endRecorded &&
      !hlsEngine(player) &&
      !player.paused() &&
      now - lastMovedRef.current > STUCK_MS &&
      streamStart(next).valueOf() - time.valueOf() < STUCK_NEAR_NEXT_MS;
    const atEnd =
      player.ended() ||
      stuck ||
      atEndOf(stream, time, slackMs) ||
      (length !== undefined &&
        timeToOffset(stream.playlistTimestamp, time) >=
          length - slackMs / 1000);
    if (!atEnd) {
      sync();
      return;
    }
    if (!next || streamStart(next).valueOf() > maxTimeNum) {
      // The run is over and the timeline holds no next run, or the playable
      // range ends in the gap before it
      setWantPlaying(false);
      return;
    }
    lastMovedRef.current = now;
    moveHead(streamStart(next));
    sync();
    // setWantPlaying is declared below and stable
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [currentPlayer, moveHead, sync]);

  const setWantPlaying = useCallback(
    (want: boolean) => {
      if (unmountedRef.current) return;
      wantPlayingRef.current = want;
      setWantPlayingState(want);
      clearInterval(intervalRef.current);
      if (want) {
        lastMovedRef.current = Date.now();
        setStarted(true);
        setErrored(false);
        intervalRef.current = setInterval(tick, 10);
      }
      sync();
    },
    [sync, tick],
  );

  useEffect(() => {
    unmountedRef.current = false;
    return () => {
      unmountedRef.current = true;
      clearInterval(intervalRef.current);
    };
  }, []);

  // The page keeps these, so they stay the same object across players.
  const controls = useMemo<PlayerControls>(
    () => ({
      play: () => {
        // The page moves the play head without always telling the player, so
        // go to where it is now
        const mounted = currentPlayer();
        const stream = props.current.feedStreams.find(
          ({ id }) => id === mounted?.streamId,
        );
        if (mounted?.loaded && stream) {
          const offset = timeToOffset(
            stream.playlistTimestamp,
            clampToStream(stream, head()),
          );
          if (Math.abs((mounted.player.currentTime() ?? 0) - offset) > 0.05) {
            mounted.player.currentTime(offset);
          }
        }
        setWantPlaying(true);
      },
      pause: () => setWantPlaying(false),
      paused: () => !wantPlayingRef.current,
      setPlayerTime: (requested: Date) => {
        const stream = streamForTime(props.current.feedStreams, requested);
        if (!stream) return;
        // A time in the gap between two runs goes to the nearer run's edge
        const time = clampToStream(stream, requested);
        moveHead(time);
        const mounted = mountedRef.current;
        if (mounted?.streamId === stream.id && mounted.loaded) {
          mounted.player.currentTime(
            timeToOffset(stream.playlistTimestamp, time),
          );
        }
        sync();
      },
    }),
    [currentPlayer, head, moveHead, setWantPlaying, sync],
  );

  useEffect(() => {
    onPlayerInit?.(controls);
  }, [onPlayerInit, controls]);

  // One per run: the run is fixed when the player is made, so the player's
  // handlers never read another run's playlist.
  const handleReady = useCallback(
    (player: VideoJSPlayer) => {
      const stream = feedStream;
      const mounted = { streamId: stream.id, player, loaded: false };
      mountedRef.current = mounted;
      const isMounted = () => mountedRef.current === mounted;
      // A player whose run is no longer wanted keeps its say over nothing,
      // even while it is still mounted
      const isCurrent = () => isMounted() && streamIdRef.current === stream.id;
      const timeNow = () =>
        offsetToTime(stream.playlistTimestamp, player.currentTime() ?? 0);

      player.on("dispose", () => {
        if (isMounted()) mountedRef.current = null;
      });
      player.on("playing", () => isCurrent() && setAudible(true));
      player.on("waiting", () => isCurrent() && setAudible(false));
      player.on("pause", () => isCurrent() && setAudible(false));
      player.on("error", () => {
        if (!isCurrent()) return;
        setErrored(true);
        setWantPlaying(false);
      });
      player.on("timeupdate", () => {
        if (isCurrent() && mounted.loaded) setPlayerTime(timeNow());
      });
      player.on("loadedmetadata", () => {
        if (!isMounted()) return;
        // Go to where the play head is, within the run as it is now known: a
        // refetch may have given it an end since the player was made
        const known =
          props.current.feedStreams.find(({ id }) => id === stream.id) ??
          stream;
        player.currentTime(
          timeToOffset(known.playlistTimestamp, clampToStream(known, head())),
        );
        mounted.loaded = true;
        sync();
      });

      sync();
    },
    // A new run gives the VideoJS component a new key, and a new handler
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [feedStream.id, head, setWantPlaying, sync],
  );

  const playerStatus: PlayerStatus = errored
    ? "error"
    : !wantPlaying
      ? started
        ? "paused"
        : "idle"
      : audible
        ? "playing"
        : "loading";

  const handlePlayPauseClick = () => {
    if (errored) {
      setErrored(false);
      return;
    }
    if (wantPlayingRef.current) controls.pause();
    else controls.play();
  };
  return (
    <div>
      <Box
        sx={{
          display: "none",
        }}
      >
        <VideoJS
          key={feedStream.id}
          options={playerOptions}
          onReady={handleReady}
        />
      </Box>
      <Box
        sx={{
          mx: 2,
          display: "flex",
          justifyContent: "center",
        }}
      >
        <Box
          sx={{
            display: "flex",
            flexDirection: "column",
            justifyContent: "center",
            alignItems: "center",
          }}
        >
          <Box
            sx={{
              mb: 1,
            }}
          >
            <PlayPauseButton
              playerStatus={playerStatus}
              onClick={handlePlayPauseClick}
              disabled={false}
            />
          </Box>
          <Typography
            variant="body1"
            sx={{
              fontWeight: "bold",
            }}
          >
            {format(playerTime, "h:mm:ss a")}
          </Typography>
          <Typography
            variant="subtitle2"
            sx={{
              textAlign: "center",
            }}
          >
            {format(playerTime, "O")}
          </Typography>
          <Typography variant="subtitle1">
            {playerTime.toLocaleDateString()}
          </Typography>
        </Box>
      </Box>
    </div>
  );
}
