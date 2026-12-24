import { Box, Typography } from "@mui/material";
import { useQueries } from "@tanstack/react-query";
import { format } from "date-fns";
import dynamic from "next/dynamic";
import { useCallback, useEffect, useMemo, useRef, useState } from "react";

import { Feed, FeedStream } from "@/graphql/generated";
import { getHlsURI } from "@/hooks/useTimestampFetcher";
import fin512 from "@/public/photos/fin-512x512.png";

import {
  joinPlaylists,
  parsePlaylist,
  type Part,
  positionToTime,
  timeToPosition,
  totalLength,
} from "./joinedPlaylist";
import { type PlayerStatus } from "./Player";
import PlayPauseButton from "./PlayPauseButton";
import { type VideoJSPlayer } from "./VideoJS";

const VideoJS = dynamic(() => import("./VideoJS"));

export type PlayerControls = {
  setPlayerTime: (time: Date) => void;
  play: () => void;
  pause: () => void;
  paused: () => boolean;
};

type BoutFeedStream = Pick<FeedStream, "id" | "playlistTimestamp" | "endTime">;

// How far the player may be from the play head before play() seeks to it
const SEEK_TOLERANCE_S = 0.05;
// How often the play head is reported while playing
const REPORT_MS = 10;

const PLAYLIST = "application/x-mpegurl";
// How long fetching one run's playlist may take; a day's is about 265 KB
const PLAYLIST_TIMEOUT_MS = 20_000;

/**
 * Plays a feed's audio around a bout. A node writes a new playlist each time
 * it restarts, which it does every night, so the audio can span several
 * playlists, one per run. The player plays a single finished playlist that
 * joins them (see joinedPlaylist.ts), so the browser sees one recording: one
 * player for the life of the page, whose source changes only when a run is
 * added or a run still recording is fetched again.
 *
 * Whether audio should be playing is stored in one place, `wantPlaying`,
 * which only the listener's actions and the end of the audio change.
 */
export function BoutPlayer({
  feed,
  feedStreams,
  targetTime,
  getStartTime,
  maxTimeNum,
  onPlayerInit,
  onPlayerTimeUpdate,
  setPlayerTimeRef,
  title,
  onSkipBackward,
  onSkipForward,
}: {
  feed: Pick<Feed, "bucket" | "nodeName" | "name" | "thumbUrl">;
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
  /** What the phone's lock screen calls the audio; the feed's name if unset */
  title?: string;
  onSkipBackward?: () => void;
  onSkipForward?: () => void;
}) {
  const runs = useMemo(
    () =>
      feedStreams
        .map((run) => ({
          ...run,
          playlistTimestamp: Number(run.playlistTimestamp),
          url: getHlsURI(
            feed.bucket,
            feed.nodeName,
            Number(run.playlistTimestamp),
          ),
        }))
        .filter(({ playlistTimestamp }) => Number.isFinite(playlistTimestamp))
        // filter() made a copy; toSorted() is too new for Firefox before 115
        .sort((a, b) => a.playlistTimestamp - b.playlistTimestamp),
    [feed.bucket, feed.nodeName, feedStreams],
  );
  // The last run may still be recording, so its playlist may still grow,
  // unless the server has recorded its end or a later run has started
  const lastRun = runs.at(-1);
  const growing = !!lastRun && !lastRun.endTime;

  // Each run's segments. A finished run's playlist never changes. Whether a
  // run has finished (a later run has started, or the server has recorded
  // its end) is in the key, so a run fetched while it was still recording is
  // fetched once more when it finishes.
  const playlists = useQueries({
    queries: runs.map((run, i) => {
      const finished = i < runs.length - 1 || !!run.endTime;
      return {
        queryKey: ["runPlaylist", run.url, finished],
        queryFn: async () => {
          // Every run is joined only once all have loaded or failed, so one
          // that stalls mustn't hold up the rest
          const response = await fetch(run.url, {
            signal: AbortSignal.timeout(PLAYLIST_TIMEOUT_MS),
          });
          if (!response.ok) throw new Error(`${response.status} ${run.url}`);
          return parsePlaylist(await response.text(), run.url);
        },
        // A finished run's playlist is kept for the session. One still
        // recording is fetched again each time a bout page opens, but not
        // while it plays: a new playlist reloads the player.
        staleTime: finished ? Infinity : 0,
        refetchOnWindowFocus: false,
        refetchOnReconnect: false,
        retry: 2,
      };
    }),
  });
  const refetchLast = playlists.at(-1)?.refetch;
  // Runs whose playlist failed or had no segments yet
  const refetchWithoutAudio = () =>
    playlists
      .filter(({ isError, data }) => isError || data?.length === 0)
      .forEach(({ refetch }) => refetch());
  const lastSegmentCount = playlists.at(-1)?.data?.length ?? 0;
  // A run whose playlist can't be fetched is left out rather than failing the
  // whole bout. Nothing is joined while any is still loading, so that each
  // run doesn't reload the player as it arrives.
  const settled = playlists.every(({ isPending }) => !isPending);
  const loadedRuns = runs.flatMap((run, i) => {
    const segments = playlists[i]?.data;
    return segments ? [{ ...run, segments }] : [];
  });
  // The playlist changes only when its runs or their lengths do, not each
  // time the page passes a new array of runs
  const joinKey = settled
    ? loadedRuns.map((run) => `${run.id}:${run.segments.length}`).join(",")
    : undefined;
  const loadedRunsRef = useRef(loadedRuns);
  loadedRunsRef.current = loadedRuns;

  // The joined playlist, as a blob URL, and each run's place in it
  const [source, setSource] = useState<{ url: string; parts: Part[] }>();
  // The first source, which the player is made with; later ones are given
  // with player.src(), so the options never change
  const [initialUrl, setInitialUrl] = useState<string>();
  const initialUrlRef = useRef(initialUrl);
  initialUrlRef.current = initialUrl;

  // What the button shows
  const [wantPlaying, setWantPlayingState] = useState(false);
  const [started, setStarted] = useState(false);
  const [audible, setAudible] = useState(false);
  const [errored, setErrored] = useState(false);
  const [playerTime, setPlayerTime] = useState<Date>(targetTime);

  const wantPlayingRef = useRef(false);
  // Where the play head is, when the page doesn't say
  const headRef = useRef<Date>(targetTime);
  const playerRef = useRef<VideoJSPlayer | null>(null);
  // The source the player was last given, with the run positions that belong
  // to it. Until its metadata has loaded and the player has gone to the play
  // head, the player's position means nothing, so it is neither reported nor
  // used for seeking.
  const loadingRef = useRef<{
    url: string;
    parts: Part[];
    /** Whether the player has begun loading it, so its events are its own */
    started: boolean;
    loaded: boolean;
  }>(undefined);
  const blobUrlsRef = useRef<string[]>([]);
  const partsByUrlRef = useRef(new Map<string, Part[]>());
  const sourceRef = useRef(source);
  sourceRef.current = source;

  // The last playlist built, so that a run added and then dropped (its
  // playlist failed) doesn't reload the player with the same audio
  const builtKeyRef = useRef<string>(undefined);
  useEffect(() => {
    if (joinKey === undefined || joinKey === builtKeyRef.current) return;
    builtKeyRef.current = joinKey;
    const { text, parts } = joinPlaylists(loadedRunsRef.current);
    if (parts.length === 0) {
      // No run has audio that can be fetched
      setErrored(true);
      return;
    }
    const url = URL.createObjectURL(new Blob([text], { type: PLAYLIST }));
    blobUrlsRef.current.push(url);
    partsByUrlRef.current.set(url, parts);
    setSource({ url, parts });
    setInitialUrl((initial) => initial ?? url);
  }, [joinKey]);
  const intervalRef = useRef<NodeJS.Timeout>(undefined);
  // The page keeps the controls after this component unmounts; they must
  // not start a timer then
  const unmountedRef = useRef(false);

  // The handlers read the props through this ref, to see their latest values
  // rather than those of the render that made them.
  const props = useRef({
    getStartTime,
    maxTimeNum,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
    growing,
    refetchLast,
    lastSegmentCount,
  });
  props.current = {
    getStartTime,
    maxTimeNum,
    onPlayerTimeUpdate,
    setPlayerTimeRef,
    growing,
    refetchLast,
    lastSegmentCount,
  };

  const head = useCallback(
    () => props.current.getStartTime?.() ?? headRef.current,
    [],
  );

  const moveHead = useCallback((time: Date) => {
    headRef.current = time;
    setPlayerTime(time);
    props.current.setPlayerTimeRef?.(time);
  }, []);

  /** The player, if its source has loaded and it has gone to the play head. */
  const loadedPlayer = useCallback(() => {
    const player = playerRef.current;
    const loading = loadingRef.current;
    return player && loading?.loaded ? { player, parts: loading.parts } : null;
  }, []);

  const startPlaying = useCallback((player: VideoJSPlayer) => {
    // Start the media element itself. On Safari, video.js's play() calls
    // load() when it thinks the source isn't ready, and it sometimes thinks
    // so because the HLS engine attaches its audio there through <source>
    // elements; load() then detaches the engine's Media Source, and the
    // element falls back to the joined playlist's blob URL, which Safari
    // can't play itself.
    const media = player.tech(true)?.el() as HTMLMediaElement | undefined;
    (media ?? player).play()?.catch((error: unknown) => {
      // The browser refused to start without a click
      if (error instanceof DOMException && error.name === "NotAllowedError")
        setWantPlaying(false);
    });
    // setWantPlaying is declared below and stable
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  /**
   * Fetch the playlist of the run still recording again. Resolves to whether
   * it has more audio; if so, the joined playlist is rebuilt and the player
   * continues from the play head once it loads.
   */
  const refresh = useCallback(async () => {
    const { growing, refetchLast, lastSegmentCount } = props.current;
    if (!growing || !refetchLast) return false;
    const { data } = await refetchLast();
    return (data?.length ?? 0) > lastSegmentCount;
  }, []);

  /**
   * At the end of the audio, fetch the run still recording again, and stop
   * if it has no more. The listener may have moved on while it was fetched.
   */
  const continueOrStop = useCallback(() => {
    const head = headRef.current;
    refresh().then((more) => {
      if (!more && headRef.current === head) setWantPlaying(false);
    });
    // setWantPlaying is declared below and stable
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [refresh]);

  const report = useCallback(() => {
    const loaded = loadedPlayer();
    if (!loaded || loaded.player.seeking() || loaded.player.paused()) return;
    const time = positionToTime(loaded.parts, loaded.player.currentTime() ?? 0);
    if (time.valueOf() > props.current.maxTimeNum) {
      // The end of the playable range
      setWantPlaying(false);
      return;
    }
    headRef.current = time;
    // The label shows whole seconds
    setPlayerTime((shown) =>
      Math.floor(shown.valueOf() / 1000) === Math.floor(time.valueOf() / 1000)
        ? shown
        : time,
    );
    props.current.onPlayerTimeUpdate?.(time);
    // setWantPlaying is declared below and stable
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [loadedPlayer]);

  const setWantPlaying = useCallback(
    (want: boolean) => {
      if (unmountedRef.current) return;
      wantPlayingRef.current = want;
      setWantPlayingState(want);
      clearInterval(intervalRef.current);
      intervalRef.current = want ? setInterval(report, REPORT_MS) : undefined;
      if (want) {
        setStarted(true);
        setErrored(false);
      } else {
        playerRef.current?.pause();
      }
    },
    [report],
  );

  useEffect(() => {
    unmountedRef.current = false;
    const blobUrls = blobUrlsRef;
    return () => {
      unmountedRef.current = true;
      clearInterval(intervalRef.current);
      // In development React unmounts and mounts again at once, and the
      // player would then load a revoked playlist
      setTimeout(() => {
        if (!unmountedRef.current) return;
        blobUrls.current.forEach((url) => URL.revokeObjectURL(url));
        blobUrls.current = [];
      });
    };
  }, []);

  /** Give the player the newest joined playlist, if it hasn't had it. */
  const applySource = useCallback(() => {
    const player = playerRef.current;
    const latest = sourceRef.current;
    if (!player || !latest || loadingRef.current?.url === latest.url) return;
    loadingRef.current = { ...latest, started: false, loaded: false };
    setAudible(false);
    player.src({ src: latest.url, type: PLAYLIST });
  }, []);
  useEffect(applySource, [source, applySource]);

  const controls: PlayerControls = useMemo(
    () => ({
      setPlayerTime: (time: Date) => {
        const loaded = loadedPlayer();
        if (!loaded) {
          // Where the audio is isn't known yet; the player goes to the
          // nearest audio when it loads
          moveHead(time);
          return;
        }
        const target = timeToPosition(loaded.parts, time);
        loaded.player.currentTime(target.position);
        moveHead(target.time);
      },
      play: () => {
        setWantPlaying(true);
        const loaded = loadedPlayer();
        if (!loaded) {
          // Playback starts once the source loads and the player has gone
          // to the play head. An iPhone loads nothing, not even metadata,
          // until a tap starts the media element, so start it now.
          if (playerRef.current) startPlaying(playerRef.current);
          return;
        }
        const { player, parts } = loaded;
        // The page moves the play head without always telling the player
        const target = timeToPosition(parts, head());
        const offHead =
          Math.abs((player.currentTime() ?? 0) - target.position) >
          SEEK_TOLERANCE_S;
        // An ended player is at the end unless the play head has moved
        // since; the declared lengths can differ a little from the audio
        if (
          (player.ended() && !offHead) ||
          target.position >= totalLength(parts) - SEEK_TOLERANCE_S
        ) {
          // At the end of the audio, play() would start again from the
          // beginning of the earliest run
          continueOrStop();
          return;
        }
        if (offHead) player.currentTime(target.position);
        moveHead(target.time);
        startPlaying(player);
      },
      pause: () => setWantPlaying(false),
      paused: () => !wantPlayingRef.current,
    }),
    [
      continueOrStop,
      head,
      loadedPlayer,
      moveHead,
      setWantPlaying,
      startPlaying,
    ],
  );

  useEffect(() => {
    onPlayerInit?.(controls);
  }, [onPlayerInit, controls]);

  // The phone's lock screen and the browser's media controls. Set once
  // playback starts, so that a page that never plays leaves them alone.
  const mediaTitle = title || feed.name;
  const skips = useRef({ onSkipBackward, onSkipForward });
  skips.current = { onSkipBackward, onSkipForward };
  // Set below, once the play button's handler is defined
  const playAction = useRef<() => void>(undefined);
  useEffect(() => {
    if (!started || !("mediaSession" in navigator)) return;
    const session = navigator.mediaSession;
    session.metadata = new MediaMetadata({
      title: mediaTitle,
      artist: "Orcasound",
      artwork: [
        {
          src: feed.thumbUrl || fin512.src,
          sizes: "512x512",
          type: "image/png",
        },
      ],
    });
    // Through the controls, so that what should be playing stays in one
    // place; pausing the media element alone would leave the button wrong.
    // Play goes the way the page's button does, so it recovers from errors.
    session.setActionHandler("play", () => playAction.current?.());
    session.setActionHandler("pause", () => controls.pause());
    session.setActionHandler("seekbackward", () =>
      skips.current.onSkipBackward?.(),
    );
    session.setActionHandler("seekforward", () =>
      skips.current.onSkipForward?.(),
    );
    return () => {
      session.metadata = null;
      for (const action of [
        "play",
        "pause",
        "seekbackward",
        "seekforward",
      ] as const)
        session.setActionHandler(action, null);
    };
  }, [started, mediaTitle, feed.thumbUrl, controls]);
  useEffect(() => {
    if (!started || !("mediaSession" in navigator)) return;
    const session = navigator.mediaSession;
    session.playbackState = wantPlaying ? "playing" : "paused";
    // Left set, it would override what the browser infers after this page
    return () => {
      session.playbackState = "none";
    };
  }, [started, wantPlaying]);

  const playerOptions = useMemo(
    () =>
      initialUrl && {
        autoplay: false,
        html5: {
          // Use video.js's HLS engine even where the browser plays HLS
          // itself, as Safari does, so it plays the same everywhere Media
          // Source does. The engine requires the tracks to be its own.
          nativeAudioTracks: false,
          nativeVideoTracks: false,
          // iPhones have ManagedMediaSource rather than MediaSource (iOS
          // 17.1 and later); without this the engine leaves them to
          // Safari's own player, which can't play a blob playlist
          vhs: { overrideNative: true, experimentalUseMMS: true },
        },
        sources: [{ src: initialUrl, type: PLAYLIST }],
      },
    [initialUrl],
  );

  const handleReady = useCallback(
    (player: VideoJSPlayer) => {
      // In development React mounts twice, so a player can be made and
      // disposed before the one that stays; only the newest one counts
      playerRef.current = player;
      // The player is made with the first playlist
      const url = initialUrlRef.current;
      const parts = url && partsByUrlRef.current.get(url);
      // No other source came before it, so its events are its own
      loadingRef.current =
        url && parts ? { url, parts, started: true, loaded: false } : undefined;
      const isCurrent = () => playerRef.current === player;

      player.on("dispose", () => {
        if (isCurrent()) playerRef.current = null;
      });
      player.on("playing", () => isCurrent() && setAudible(true));
      player.on("waiting", () => isCurrent() && setAudible(false));
      player.on("pause", () => isCurrent() && setAudible(false));
      player.on("error", () => {
        if (!isCurrent()) return;
        setErrored(true);
        setWantPlaying(false);
      });
      player.on("ended", () => {
        if (!isCurrent()) return;
        // The run still recording may have more audio by now
        continueOrStop();
      });
      player.on("loadstart", () => {
        const loading = loadingRef.current;
        if (isCurrent() && loading) loading.started = true;
      });
      const handleLoadedMetadata = () => {
        const loading = loadingRef.current;
        // An event from a playlist the player has since been told to drop
        // comes before the new one's loadstart
        if (!isCurrent() || !loading?.started || loading.loaded) return;
        // Go to the play head, or the nearest audio
        const target = timeToPosition(loading.parts, head());
        player.currentTime(target.position);
        moveHead(target.time);
        loading.loaded = true;
        setErrored(false);
        // Earlier playlists are no longer needed; one built since, and not
        // yet given to the player, is
        const keep = [loading.url, sourceRef.current?.url];
        for (const old of blobUrlsRef.current) {
          if (keep.includes(old)) continue;
          URL.revokeObjectURL(old);
          partsByUrlRef.current.delete(old);
        }
        blobUrlsRef.current = blobUrlsRef.current.filter((u) =>
          keep.includes(u),
        );
        if (wantPlayingRef.current) startPlaying(player);
      };
      player.on("loadedmetadata", handleLoadedMetadata);
      // The first playlist can load before the player says it is ready
      if (player.readyState() >= 1) handleLoadedMetadata();

      // A newer playlist may have been built while the player was made
      applySource();
    },
    [applySource, continueOrStop, head, moveHead, setWantPlaying, startPlaying],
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

  // Play, loading the playlist again first after an error. Both the page's
  // button and the lock screen's Play come here.
  const playOrRecover = () => {
    if (errored) {
      if (!sourceRef.current) {
        // No run had audio; fetch again. The error stays until audio loads,
        // so it still shows if there is none this time either.
        builtKeyRef.current = undefined;
        refetchWithoutAudio();
        return;
      }
      setErrored(false);
      loadingRef.current = undefined;
      applySource();
    }
    controls.play();
  };
  playAction.current = playOrRecover;

  const handlePlayPauseClick = () => {
    if (!errored && wantPlayingRef.current) controls.pause();
    else playOrRecover();
  };
  return (
    <div>
      <Box
        sx={{
          display: "none",
        }}
      >
        {playerOptions && (
          <VideoJS options={playerOptions} onReady={handleReady} />
        )}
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
