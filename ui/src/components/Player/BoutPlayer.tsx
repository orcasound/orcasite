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

// A run's playlist has no end tag, so the player waits for more audio rather
// than ending. Move to the next run once playback is this close to the end.
const END_OF_RUN_SLACK_MS = 1000;

type Segments = { duration: number }[];
const lengths = new WeakMap<Segments, number>();

/**
 * How many seconds of audio the player's playlist holds, or undefined before
 * it loads. A finished run's end time can be missing, or later than its last
 * segment, so this says where its audio stops.
 */
function playlistLength(player: VideoJSPlayer) {
  // video.js doesn't type its HLS engine
  const tech = player.tech(true) as unknown as
    | { vhs?: { playlists?: { media?: () => { segments?: Segments } } } }
    | undefined;
  const segments = tech?.vhs?.playlists?.media?.()?.segments;
  if (!segments?.length) return undefined;
  // A day's playlist has over 8,000 segments, and this runs every 10 ms
  let length = lengths.get(segments);
  if (length === undefined) {
    length = segments.reduce((sum, { duration }) => sum + duration, 0);
    lengths.set(segments, length);
  }
  return length;
}

/**
 * Plays a feed's audio around a bout. A node writes a new playlist each time
 * it restarts, which it does every night, so the player plays the run under
 * the play head and moves to another run when the play head does.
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
   * Where the play head is now. The audio's details load only when play is
   * first pressed, and the player seeks to this time then, so that a play
   * head moved beforehand stays where it was put. Defaults to `targetTime`.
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
  const playlistTimestamp = feedStream.playlistTimestamp;
  const hlsURI = getHlsURI(
    feed.bucket,
    feed.nodeName,
    Number(playlistTimestamp),
  );

  const [playerStatus, setPlayerStatus] = useState<PlayerStatus>("idle");
  // The mounted player and the run it plays. A switch leaves this alone
  // until the new player is ready, so a quick switch away and back, before
  // React renders, finds the player still there.
  const mountedRef = useRef<{ streamId: string; player: VideoJSPlayer } | null>(
    null,
  );
  const [playerTime, setPlayerTime] = useState<Date>(targetTime);
  // Where the play head is, for a player that has not loaded yet
  const headRef = useRef<Date>(targetTime);
  // Whether to start playing once the next player is ready
  const playOnReadyRef = useRef(false);
  // The run being played, updated as soon as a switch starts rather than
  // when React next renders, so that two seeks in a row compare correctly
  const streamIdRef = useRef(feedStream.id);
  // The player for the current run, or null while it is being replaced
  const currentPlayer = useCallback(
    () =>
      mountedRef.current?.streamId === streamIdRef.current
        ? mountedRef.current.player
        : null,
    [],
  );

  // video.js calls handleReady once, when it creates the player, so the
  // handlers it adds read the props through this ref to see their latest
  // values rather than those of the first render.
  const props = useRef({
    feedStream,
    feedStreams,
    targetTime,
    getStartTime,
    maxTimeNum,
    onPlayerInit,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
  });
  props.current = {
    feedStream,
    feedStreams,
    targetTime,
    getStartTime,
    maxTimeNum,
    onPlayerInit,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
  };

  const intervalRef = useRef<NodeJS.Timeout>(undefined);
  useEffect(() => {
    return () => {
      clearInterval(intervalRef.current);
    };
  }, []);

  const playerOptions = useMemo(
    () => ({
      autoplay: false,
      html5: {
        hls: {
          overrideNative: true,
        },
      },
      sources: [
        {
          src: hlsURI,
          type: "application/x-mpegurl",
        },
      ],
    }),
    [hlsURI],
  );

  const moveHead = useCallback((time: Date) => {
    headRef.current = time;
    setPlayerTime(time);
    props.current.setPlayerTimeRef?.(time);
  }, []);

  // Replace the player with one for another run. Until the new player is
  // ready, currentPlayer() is null and the controls answer from
  // playOnReadyRef.
  const switchStream = useCallback(
    (stream: BoutFeedStream, time: Date, play: boolean) => {
      clearInterval(intervalRef.current);
      const mounted = mountedRef.current;
      mounted?.player.pause();
      streamIdRef.current = stream.id;
      moveHead(time);
      setStreamId(stream.id);
      if (mounted?.streamId === stream.id) {
        // Back to the run whose player is still mounted: use it
        playOnReadyRef.current = false;
        mounted.player.currentTime(
          timeToOffset(stream.playlistTimestamp, time),
        );
        if (play) mounted.player.play();
      } else {
        playOnReadyRef.current = play;
      }
    },
    [moveHead],
  );

  // The page keeps these, so they stay the same object across players and
  // act on whichever player is current.
  const controls = useMemo<PlayerControls>(
    () => ({
      play: () => {
        // Dragging the spectrogram moves the play head without always telling
        // the player, so the head may be in another run by now
        const head = props.current.getStartTime?.() ?? headRef.current;
        const stream = streamForTime(props.current.feedStreams, head);
        if (stream && stream.id !== streamIdRef.current) {
          switchStream(stream, clampToStream(stream, head), true);
          return;
        }
        const player = currentPlayer();
        if (!player) {
          playOnReadyRef.current = true;
          return;
        }
        try {
          player.play();
        } catch (e) {
          console.error(e);
        }
      },
      pause: () => {
        playOnReadyRef.current = false;
        try {
          currentPlayer()?.pause();
        } catch (e) {
          console.error(e);
        }
      },
      paused: () => {
        const player = currentPlayer();
        if (!player) return !playOnReadyRef.current;
        try {
          return player.paused();
        } catch (e) {
          console.error(e);
          return true;
        }
      },
      setPlayerTime: (requested: Date) => {
        const { feedStreams } = props.current;
        const stream = streamForTime(feedStreams, requested);
        if (!stream) return;
        // A time in the gap between two runs goes to the nearer run's edge
        const time = clampToStream(stream, requested);
        const player = currentPlayer();
        if (stream.id !== streamIdRef.current) {
          switchStream(stream, time, !controls.paused());
          return;
        }
        player?.currentTime(timeToOffset(stream.playlistTimestamp, time));
        moveHead(time);
      },
    }),
    [currentPlayer, moveHead, switchStream],
  );

  const handleReady = useCallback(
    (player: VideoJSPlayer) => {
      const streamId = props.current.feedStream.id;
      mountedRef.current = { streamId, player };
      player.on("dispose", () => {
        if (mountedRef.current?.player === player) mountedRef.current = null;
      });
      const currentTime = () =>
        offsetToTime(
          props.current.feedStream.playlistTimestamp,
          player.currentTime() ?? 0,
        );

      props.current.onPlayerInit?.(controls);

      player.on("playing", () => {
        setPlayerStatus("playing");
        // 'ontimeupdate' is slow, so we update a ref with a short
        // interval for faster updates
        // https://github.com/videojs/video.js/issues/4322
        clearInterval(intervalRef.current);
        intervalRef.current = setInterval(() => {
          const { feedStream, feedStreams, maxTimeNum, onPlayerTimeUpdate } =
            props.current;
          const time = currentTime();
          onPlayerTimeUpdate?.(time);
          // Pause on hitting max time
          if (time.valueOf() > maxTimeNum) {
            player.pause();
            return;
          }
          // Carry on into the node's next run, at the run's end time or where
          // its playlist's audio stops, whichever comes first
          const following = nextStream(feedStreams, feedStream);
          const length = following && playlistLength(player);
          const next =
            following &&
            (atEndOf(feedStream, time, END_OF_RUN_SLACK_MS) ||
              (length !== undefined &&
                timeToOffset(feedStream.playlistTimestamp, time) >=
                  length - END_OF_RUN_SLACK_MS / 1000))
              ? following
              : undefined;
          if (next && streamStart(next).valueOf() <= maxTimeNum) {
            switchStream(next, streamStart(next), true);
          } else if (next) {
            // The playable range ends in the gap before the next run
            player.pause();
          }
        }, 10);
      });
      player.on("pause", () => {
        setPlayerStatus("paused");
        clearInterval(intervalRef.current);
      });
      player.on("waiting", () => setPlayerStatus("loading"));
      player.on("error", () => setPlayerStatus("error"));

      player.on("timeupdate", () => setPlayerTime(currentTime()));

      player.on("loadedmetadata", () => {
        // On initial load, go to where the play head is
        const { getStartTime, feedStream } = props.current;
        player.currentTime(
          timeToOffset(
            feedStream.playlistTimestamp,
            getStartTime?.() ?? headRef.current,
          ),
        );
      });

      // Calling play() before the playlist has loaded doesn't reliably start
      // playback; autoplay leaves it to video.js to start once it can.
      if (playOnReadyRef.current) {
        playOnReadyRef.current = false;
        player.autoplay(true);
      }
    },
    [controls, switchStream],
  );

  const handlePlayPauseClick = () => {
    if (playerStatus === "error") {
      setPlayerStatus("idle");
      return;
    }

    try {
      if (playerStatus === "loading" || playerStatus === "playing") {
        controls.pause();
      } else {
        controls.play();
      }
    } catch (e) {
      console.error(e);
      // AbortError is thrown if pause() is called while play() is still loading (e.g. if segments are 404ing)
      // It's not important, so don't show this error to the user
      if (e instanceof DOMException && e.name === "AbortError") return;
      setPlayerStatus("error");
    }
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
