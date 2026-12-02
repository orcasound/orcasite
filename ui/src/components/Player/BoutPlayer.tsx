import { Box, Typography } from "@mui/material";
import { format } from "date-fns";
import dynamic from "next/dynamic";
import { useCallback, useEffect, useMemo, useRef, useState } from "react";

import { Feed, FeedStream } from "@/graphql/generated";
import { getHlsURI } from "@/hooks/useTimestampFetcher";

import { type PlayerStatus } from "./Player";
import PlayPauseButton from "./PlayPauseButton";
import { offsetToTime, timeToOffset } from "./streamTime";
import { type VideoJSPlayer } from "./VideoJS";

const VideoJS = dynamic(() => import("./VideoJS"));

export type PlayerControls = {
  setPlayerTime: (time: Date) => void;
  play: () => void;
  pause: () => void;
  paused: () => boolean;
  player: VideoJSPlayer;
};

export function BoutPlayer({
  feed,
  feedStream,
  targetTime,
  getStartTime,
  maxTimeNum,
  onPlayerInit,
  onPlayerTimeUpdate,
  setPlayerTimeRef,
}: {
  feed: Pick<Feed, "bucket" | "nodeName">;
  feedStream: Pick<FeedStream, "bucket" | "playlistTimestamp">;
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
  const playlistTimestamp = feedStream.playlistTimestamp;
  const hlsURI = getHlsURI(
    feed.bucket,
    feed.nodeName,
    Number(playlistTimestamp),
  );

  const [playerStatus, setPlayerStatus] = useState<PlayerStatus>("idle");
  const playerRef = useRef<VideoJSPlayer | null>(null);
  const [playerTime, setPlayerTime] = useState<Date>(targetTime);

  // video.js calls handleReady once, when it creates the player, so the
  // handlers it adds read the props through this ref to see their latest
  // values rather than those of the first render.
  const props = useRef({
    playlistTimestamp,
    targetTime,
    getStartTime,
    maxTimeNum,
    onPlayerInit,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
  });
  props.current = {
    playlistTimestamp,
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

  const handleReady = useCallback((player: VideoJSPlayer) => {
    playerRef.current = player;
    const currentTime = () =>
      offsetToTime(props.current.playlistTimestamp, player.currentTime() ?? 0);

    props.current.onPlayerInit?.({
      player: player,
      play: () => {
        try {
          player.play();
        } catch (e) {
          console.error(e);
        }
      },
      pause: () => {
        try {
          player.pause();
        } catch (e) {
          console.error(e);
        }
      },
      paused: () => {
        try {
          return player.paused();
        } catch (e) {
          console.error(e);
          return true;
        }
      },
      setPlayerTime: (time: Date) => {
        player.currentTime(timeToOffset(props.current.playlistTimestamp, time));
        setPlayerTime(time);
        props.current.setPlayerTimeRef?.(time);
      },
    });

    player.on("playing", () => {
      setPlayerStatus("playing");
      // 'ontimeupdate' is slow, so we update a ref with a short
      // interval for faster updates
      // https://github.com/videojs/video.js/issues/4322
      clearInterval(intervalRef.current);
      intervalRef.current = setInterval(() => {
        const time = currentTime();
        props.current.onPlayerTimeUpdate?.(time);
        // Pause on hitting max time
        if (time.valueOf() > props.current.maxTimeNum) {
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
      const { getStartTime, targetTime, playlistTimestamp } = props.current;
      player.currentTime(
        timeToOffset(playlistTimestamp, getStartTime?.() ?? targetTime),
      );
    });
  }, []);

  const handlePlayPauseClick = () => {
    const player = playerRef.current;

    if (playerStatus === "error") {
      setPlayerStatus("idle");
      return;
    }

    if (!player) {
      setPlayerStatus("error");
      return;
    }

    try {
      if (playerStatus === "loading" || playerStatus === "playing") {
        player.pause();
      } else {
        player.play();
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
        <VideoJS options={playerOptions} onReady={handleReady} />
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
