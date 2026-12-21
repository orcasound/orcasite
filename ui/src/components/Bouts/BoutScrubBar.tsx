import { Box, Slider } from "@mui/material";
import { addMilliseconds, differenceInMilliseconds, format } from "date-fns";
import {
  MutableRefObject,
  useCallback,
  useEffect,
  useRef,
  useState,
} from "react";

import { Detection } from "@/graphql/generated";

import { PlayerControls } from "../Player/BoutPlayer";
import { offsetToTime } from "../Player/streamTime";
import { spaceMarkLabels } from "./spaceMarkLabels";
import { SpectrogramControls } from "./SpectrogramTimeline";

// The least distance between the middles of two marks' labels: enough for
// two three-digit numbers and a space
const MIN_LABEL_GAP_PX = 32;

const originalError = console.error.bind(console.error);

// Suppress errors about Slider value label needing to be a number.
// The slider label works much better as a formatted date, but the slider
// prints a noisy warning (even though the formatted string works fine)
// https://stackoverflow.com/a/58789421
console.error = (...msg) =>
  !msg[2]
    ?.toString()
    ?.includes(
      "Invalid prop `value` of type `string` supplied to `MuiSliderValueLabel`",
    ) && originalError(...msg);

export default function BoutScrubBar({
  detections,
  playerTimeRef,
  playerControls,
  minTimeNum,
  maxTimeNum,
  spectrogramControls,
}: {
  detections: Array<
    Pick<Detection, "timestamp" | "playlistTimestamp" | "playerOffset">
  >;
  playerTimeRef: MutableRefObject<Date>;
  playerControls?: MutableRefObject<PlayerControls | undefined>;
  minTimeNum: number;
  maxTimeNum: number;
  spectrogramControls: MutableRefObject<SpectrogramControls | undefined>;
}) {
  const minTime = new Date(minTimeNum);
  const maxTime = new Date(maxTimeNum);

  const [playerTime, setPlayerTime] = useState(playerTimeRef.current);

  const sliderMax = differenceInMilliseconds(maxTime, minTime) / 1000;
  const sliderValue = differenceInMilliseconds(playerTime, minTime) / 1000;

  // Numbered in timestamp order, as in the detections table
  const marks = [...detections]
    .sort(({ timestamp: a }, { timestamp: b }) => +new Date(a) - +new Date(b))
    .map((d, index) => ({
      label: (index + 1).toString(),
      // Where in the audio the listener was, from the detection's own playlist
      value:
        differenceInMilliseconds(
          offsetToTime(d.playlistTimestamp, +d.playerOffset),
          minTime,
        ) / 1000,
    }))
    // A detection with no playlist, or heard outside the range, has no place
    .filter(
      ({ value }) => Number.isFinite(value) && value >= 0 && value <= sliderMax,
    )
    .map((mark) => ({
      ...mark,
      value: Math.min(Number(mark.value.toFixed(1)), sliderMax),
    }));

  // A busy bout has a detection every few pixels, and their numbers pile up
  // into an unreadable row, so only labels with room to show are kept
  const sliderRef = useRef<HTMLDivElement>(null);
  const [sliderWidth, setSliderWidth] = useState(0);
  useEffect(() => {
    const el = sliderRef.current;
    if (!el) return;
    const observer = new ResizeObserver(([entry]) =>
      setSliderWidth(entry.contentRect.width),
    );
    observer.observe(el);
    return () => observer.disconnect();
  }, []);
  const spacedMarks = spaceMarkLabels(
    marks,
    sliderMax,
    sliderWidth,
    MIN_LABEL_GAP_PX,
  );

  useEffect(() => {
    const interval = setInterval(() => {
      if (playerTimeRef.current) {
        setPlayerTime(playerTimeRef.current);
      }
    }, 100);

    return () => clearInterval(interval);
  }, [playerTimeRef]);

  // Whether audio was playing when the slider was grabbed. Undefined when
  // the slider is not being dragged.
  const wasPlaying = useRef<boolean | undefined>(undefined);

  const handleSliderChange = useCallback(
    (_e: Event, v: number | number[], _activeThumb: number) => {
      if (wasPlaying.current === undefined) {
        wasPlaying.current = playerControls?.current?.paused() === false;
      }
      playerControls?.current?.pause();
      if (typeof v !== "number") return;
      spectrogramControls.current?.goToTime(
        addMilliseconds(new Date(minTimeNum), 1000 * v),
      );
    },
    [spectrogramControls, minTimeNum, playerControls],
  );

  const handleSliderChangeCommitted = useCallback(
    (
      _e: Event | React.SyntheticEvent<Element, Event>,
      v: number | number[],
    ) => {
      const resume = wasPlaying.current;
      wasPlaying.current = undefined;
      if (typeof v !== "number") return;
      spectrogramControls.current?.goToTime(
        addMilliseconds(new Date(minTimeNum), 1000 * v),
      );
      // Moving the slider doesn't start playback; it only resumes it.
      if (resume) playerControls?.current?.play();
    },
    [spectrogramControls, minTimeNum, playerControls],
  );
  return (
    <Box
      ref={sliderRef}
      sx={{
        zIndex: 10,
      }}
    >
      {minTime && maxTime && (
        <Slider
          valueLabelDisplay="auto"
          valueLabelFormat={(v: number, _index: number) =>
            format(addMilliseconds(minTime, 1000 * v), "h:mm:ss.SS a O")
          }
          step={0.1}
          max={sliderMax}
          value={sliderValue}
          marks={spacedMarks}
          onChange={handleSliderChange}
          onChangeCommitted={handleSliderChangeCommitted}
          // A drag that is cancelled never reaches onChangeCommitted.
          onPointerCancel={() => (wasPlaying.current = undefined)}
          onTouchCancel={() => (wasPlaying.current = undefined)}
        />
      )}
    </Box>
  );
}
