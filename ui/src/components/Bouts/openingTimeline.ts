import { addHours, addMinutes, max, min, subMinutes } from "date-fns";

import { roundToNearest } from "@/utils/time";

/** Shown before the first moment asked for and after the last, before rounding. */
export const TIMELINE_BUFFER_MINUTES = 5;
/** The timeline starts and ends on a quarter hour, and grows by one. */
export const TIMELINE_STEP_MINUTES = 15;
/**
 * The furthest after the start a link's `until` can extend the timeline. The
 * page loads every spectrogram image in the timeline, so a link mustn't be
 * able to ask for a month of them.
 */
const MAX_LINKED_HOURS = 6;

const STEP_MS = TIMELINE_STEP_MINUTES * 60 * 1000;

/**
 * The stretch of a feed's recording that a bout page opens on: from a little
 * before `targetTime` to a little after the last of `targetTime`, the bout's
 * end and `until`, but not past `now`. `until` is how far a link to the
 * new-bout page asks to be shown; one that isn't after `targetTime` changes
 * nothing.
 */
export function openingTimeline({
  targetTime,
  boutEndTime,
  until,
  now,
}: {
  targetTime: Date;
  boutEndTime?: Date;
  until?: Date;
  now: Date;
}): { start: Date; end: Date } {
  const lastMoments = [
    targetTime,
    ...(boutEndTime ? [boutEndTime] : []),
    ...(until ? [min([until, addHours(targetTime, MAX_LINKED_HOURS)])] : []),
  ];
  return {
    start: roundToNearest(
      subMinutes(targetTime, TIMELINE_BUFFER_MINUTES),
      STEP_MS,
      "floor",
    ),
    end: min([
      now,
      roundToNearest(
        addMinutes(max(lastMoments), TIMELINE_BUFFER_MINUTES),
        STEP_MS,
        "ceil",
      ),
    ]),
  };
}
