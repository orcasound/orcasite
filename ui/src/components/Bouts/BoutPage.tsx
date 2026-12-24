import {
  ArrowRight,
  Clear,
  FastForwardOutlined,
  FastRewindOutlined,
  GraphicEq,
  KeyboardDoubleArrowLeft,
  KeyboardDoubleArrowRight,
  Notifications,
  Start,
  Tag,
  ZoomIn,
  ZoomOut,
} from "@mui/icons-material";
import {
  Alert,
  Button,
  CircularProgress,
  Fade,
  FormControl,
  FormHelperText,
  IconButton,
  Input,
  InputLabel,
  Link,
  ListItemIcon,
  MenuItem,
  Select,
  Tab,
  Tabs,
  useMediaQuery,
  useTheme,
} from "@mui/material";
import Box from "@mui/material/Box";
import Typography from "@mui/material/Typography";
import { keepPreviousData } from "@tanstack/react-query";
import { addMinutes, format, min, subDays, subMinutes } from "date-fns";
import _ from "lodash";
import { useRouter } from "next/router";
import {
  SetStateAction,
  useCallback,
  useEffect,
  useMemo,
  useRef,
  useState,
} from "react";

import SpectrogramTimeline, {
  SpectrogramControls,
} from "@/components/Bouts/SpectrogramTimeline";
import { BoutPlayer, PlayerControls } from "@/components/Player/BoutPlayer";
import {
  AudioCategory,
  BoutQuery,
  FeedQuery,
  useCreateBoutMutation,
  useDetectionsQuery,
  useGenerateFeedSpectrogramsMutation,
  useGetCurrentUserQuery,
  useListFeedStreamsQuery,
  useUpdateBoutMutation,
} from "@/graphql/generated";
import { useAllAudioImages } from "@/hooks/useAllAudioImages";
import { useAudioImageUpdatedSubscription } from "@/hooks/useAudioImageUpdatedSubscription";
import { roundToNearest } from "@/utils/time";

import CopyToClipboardButton from "../CopyToClipboard";
import LoadingSpinner from "../LoadingSpinner";
import { BoutDetectionsTable } from "./BoutDetectionsTable";
import BoutExport from "./BoutExport";
import { BoutNotifications } from "./BoutNotifications";
import BoutScrubBar from "./BoutScrubBar";
import { BoutTags } from "./BoutTags";
import CategoryIcon from "./CategoryIcon";
import {
  openingTimeline,
  TIMELINE_BUFFER_MINUTES,
  TIMELINE_STEP_MINUTES,
} from "./openingTimeline";

export default function BoutPage({
  isNew,
  feed,
  targetAudioCategory,
  targetTime,
  until,
  bout,
}: {
  isNew: boolean;
  feed: FeedQuery["feed"];
  targetAudioCategory?: AudioCategory;
  targetTime?: Date;
  /** How far after `targetTime` to open the timeline, if a link says */
  until?: Date;
  bout?: BoutQuery["bout"];
}) {
  const theme = useTheme();
  const isDesktop = useMediaQuery(theme.breakpoints.up("sm"));
  const router = useRouter();
  const [now] = useState(() => new Date());
  targetTime =
    targetTime ?? (bout?.startTime && new Date(bout.startTime)) ?? now;

  const [boutSaved, setBoutSaved] = useState(false);
  const [spectrogramProcessing, setSpectrogramProcessing] = useState(false);

  const { currentUser } = useGetCurrentUserQuery().data ?? {};
  const playerTime = useRef<Date>(targetTime);
  const getPlayerTime = useCallback(() => playerTime.current, []);
  const setPlayerTime = useCallback(
    (time: Date) => (playerTime.current = time),
    [],
  );
  const playerControls = useRef<PlayerControls>(undefined);
  const setPlayerControls = useCallback(
    (controls: PlayerControls) => (playerControls.current = controls),
    [],
  );
  const spectrogramControls = useRef<SpectrogramControls>(undefined);

  const [cachedPlayerTime, setCachedPlayerTime] = useState<Date>(targetTime);
  useEffect(() => {
    const interval = setInterval(() => {
      setCachedPlayerTime(playerTime.current);
    }, 1000);

    return () => {
      clearInterval(interval);
    };
  }, []);

  const [boutName, setBoutName] = useState<string | undefined>(
    bout?.name ?? feed.name,
  );
  const [boutStartTime, setBoutStartTime] = useState<Date | undefined>(
    bout?.startTime && new Date(bout.startTime),
  );
  const [boutEndTime, setBoutEndTime] = useState<Date | undefined>(
    (bout?.endTime && new Date(bout.endTime)) ?? undefined,
  );
  const [currentTab, setCurrentTab] = useState(0);
  const audioCategories = Object.values(AudioCategory);
  const [audioCategory, setAudioCategory] = useState<AudioCategory | undefined>(
    targetAudioCategory ?? bout?.category,
  );

  const [openedOn] = useState(() =>
    openingTimeline({
      targetTime,
      boutEndTime: bout?.endTime ? new Date(bout.endTime) : undefined,
      until,
      now,
    }),
  );
  const [timelineStartTime, setTimelineStartTime] = useState(openedOn.start);
  const [timelineEndTime, setTimelineEndTime] = useState(openedOn.end);

  // With the current implementation of the spectrogram, the play head is
  // fixed at the center of the spectrogram. The timeline start and end are about the full
  // window length, but the playable limit is at the play head's time when the spectrogram
  // is scrolled to the ends.
  const [playableLimits, setPlayableLimits] = useState<{
    min: Date;
    max: Date;
  }>({ min: timelineStartTime, max: timelineEndTime });

  const expandTimelineStart = useCallback(() => {
    setTimelineStartTime((timelineStartTime) =>
      roundToNearest(
        subMinutes(timelineStartTime, TIMELINE_BUFFER_MINUTES),
        TIMELINE_STEP_MINUTES * 60 * 1000,
        "floor",
      ),
    );
  }, []);

  const expandTimelineEnd = useCallback((currentTime: Date) => {
    setTimelineEndTime((timelineEndTime) =>
      min([
        currentTime,
        roundToNearest(
          addMinutes(timelineEndTime, TIMELINE_BUFFER_MINUTES),
          TIMELINE_STEP_MINUTES * 60 * 1000,
          "ceil",
        ),
      ]),
    );
  }, []);

  const timelineStartTimeMinusADay = subDays(timelineStartTime, 1);
  // If feed is present, and there's no pre-set time,
  // get latest stream and last few minutes of segments.
  // Set time to end of last segment
  const feedStreamQueryResult = useListFeedStreamsQuery(
    {
      feedId: feed.id,
      fromDateTime: timelineStartTime,
      toDateTime: timelineEndTime,
      dayBeforeFromDateTime: timelineStartTimeMinusADay,
    },
    // Without this the runs are briefly empty while the timeline expands,
    // which unmounts the player mid-playback. Another feed's runs would pair
    // this feed's node with the wrong playlists, so only for the same feed.
    {
      placeholderData: (previous, previousQuery) =>
        (previousQuery?.queryKey[1] as { feedId?: string } | undefined)
          ?.feedId === feed.id
          ? keepPreviousData(previous)
          : undefined,
    },
  );

  const detectionQueryResult = useDetectionsQuery({
    feedId: feed.id,
    filter: {
      timestamp: {
        greaterThanOrEqual: playableLimits.min,
        lessThanOrEqual: playableLimits.max,
      },
    },
  });

  // A run without a playlist timestamp has no audio to play
  const feedStreams = useMemo(
    () =>
      (feedStreamQueryResult.data?.feedStreams?.results ?? []).filter(
        ({ playlistTimestamp }) => playlistTimestamp,
      ),
    [feedStreamQueryResult],
  );

  const detections = detectionQueryResult.data?.detections?.results ?? [];

  const audioImagesQueryResult = useAllAudioImages({
    feedId: feed.id,
    startTime: timelineStartTime,
    endTime: timelineEndTime,
  });
  // Images that finished while the socket was down were never pushed, so a
  // reconnect refetches the lot.
  const { refetch: refetchAudioImages } = audioImagesQueryResult;
  const updatedAudioImages = useAudioImageUpdatedSubscription(
    feed.id,
    timelineStartTime,
    timelineEndTime,
    refetchAudioImages,
  );
  const initialAudioImages = audioImagesQueryResult.data ?? [];
  const audioImages = _.uniqBy(
    [...updatedAudioImages, ...initialAudioImages].filter(
      (audioImage) => audioImage !== undefined && audioImage !== null,
    ),
    ({ id }) => id,
  );

  const [boutForm, setBoutForm] = useState<{
    errors: Record<string, string>;
    isSaving: boolean;
  }>({
    errors: {},
    isSaving: false,
  });
  const createBoutMutation = useCreateBoutMutation({
    onSuccess: ({ createBout: { errors, result } }) => {
      if (errors && errors.length > 0) {
        console.error(errors);
        setBoutForm((form) => ({
          ...form,
          isSaving: false,
          errors: {
            ...form.errors,
            ...Object.fromEntries(
              errors.map(({ code, message }) => [code, message] as const),
            ),
          },
        }));
      } else if (result) {
        setBoutForm((form) => ({ ...form, isSaving: false }));
        router.push(`/bouts/${result.id}`);
      }
    },
  });

  const updateBoutMutation = useUpdateBoutMutation({
    onSuccess: ({ updateBout: { errors, result } }) => {
      if (errors && errors.length > 0) {
        console.error(errors);
        setBoutForm((form) => ({
          ...form,
          isSaving: false,
          errors: {
            ...form.errors,
            ...Object.fromEntries(
              errors.map(({ code, message }) => [code, message] as const),
            ),
          },
        }));
      } else if (result) {
        setBoutName(result?.name ?? feed.name);
        setBoutForm((form) => ({ ...form, isSaving: false }));
        setBoutSaved(true);
        setTimeout(() => {
          // Remove 'bout saved' message after 5 seconds
          setBoutSaved(false);
        }, 5000);
      }
    },
  });

  const saveBout = () => {
    setBoutForm((form) => ({ ...form, errors: {}, isSaving: true }));
    if (audioCategory && boutStartTime) {
      if (isNew) {
        createBoutMutation.mutate({
          feedId: feed.id,
          startTime: boutStartTime,
          endTime: boutEndTime,
          category: audioCategory,
          name: boutName,
        });
      } else if (bout) {
        updateBoutMutation.mutate({
          id: bout.id,
          startTime: boutStartTime,
          endTime: boutEndTime,
          category: audioCategory,
          name: boutName,
        });
      }
    } else {
      const errors: Record<string, string> = {};
      if (!audioCategory) {
        errors["audioCategory"] = "Audio category required";
      }
      if (!boutStartTime) {
        errors["startTime"] = "Bout start time required";
      }
      setBoutForm((form) => ({ ...form, isSaving: false, errors }));
    }
  };

  const generateFeedSpectrograms = useGenerateFeedSpectrogramsMutation({
    onMutate: () => {
      setSpectrogramProcessing(true);
      setTimeout(() => {
        setSpectrogramProcessing(false);
      }, 30000);
    },
  });

  return (
    <>
      <Box
        sx={{
          display: "flex",
          justifyContent: "space-between",
          alignItems: "center",
          my: 2,
        }}
      >
        <Box>
          <Typography variant="overline" sx={{ fontSize: 18 }}>
            <Link
              sx={{
                color: "black",
                textDecoration: "none",
                display: "flex",
                alignItems: "center",
                "&:hover": { color: (theme) => theme.palette.accent2.main },
                width: "fit-content",
              }}
              href={"/bouts"}
            >
              <KeyboardDoubleArrowLeft />
              Bouts
            </Link>
          </Typography>
          <BoutName
            feedName={feed.name}
            boutName={boutName}
            setBoutName={setBoutName}
          />
        </Box>
        <Box
          sx={{
            display: "flex",
            flexDirection: isDesktop ? "row" : "column",
            marginTop: "auto",
            marginLeft: "auto",
          }}
        >
          <Fade in={boutSaved}>
            <Alert severity="success" sx={{ mr: 2 }}>
              Bout saved
            </Alert>
          </Fade>
          {currentUser?.moderator && (
            <Button
              variant="contained"
              size={isDesktop ? "large" : "small"}
              onClick={saveBout}
              disabled={boutForm.isSaving}
              sx={{ whiteSpace: "nowrap" }}
              {...(boutForm.isSaving ? { startIcon: <LoadingSpinner /> } : {})}
            >
              {isNew ? "Create" : "Update"} bout
            </Button>
          )}
        </Box>
      </Box>
      <Box
        sx={{
          display: "flex",
          flexDirection: "column",
        }}
      >
        {Object.entries(boutForm.errors).map(([key, msg], idx) => (
          <Alert
            key={idx}
            severity="error"
            sx={{ mb: 2 }}
            onClose={() =>
              setBoutForm((form) => ({
                ...form,
                errors: Object.fromEntries(
                  Object.entries(form.errors).filter(
                    ([errorKey, _msg]) => key !== errorKey,
                  ),
                ),
              }))
            }
          >
            {msg}
          </Alert>
        ))}
      </Box>
      <Box
        sx={{
          display: "flex",
          flexDirection: "column",
          gap: 2,
        }}
      >
        <Box
          sx={{
            display: "flex",
            justifyContent: "space-between",
          }}
        >
          <Box>
            <Button
              startIcon={<KeyboardDoubleArrowLeft />}
              variant="outlined"
              onClick={() => expandTimelineStart()}
              color="secondary"
              title="Expand start time"
              size="small"
              sx={{ mr: 1 }}
            >
              -{TIMELINE_STEP_MINUTES} min
            </Button>
            {format(playableLimits.min, "h:mm:ss a")}
          </Box>

          <Box
            sx={{
              flexGrow: 1,
              mx: 2,
            }}
          >
            {feedStreams.length > 0 && (
              <BoutScrubBar
                detections={detections}
                playerTimeRef={playerTime}
                playerControls={playerControls}
                minTimeNum={playableLimits.min.valueOf()}
                maxTimeNum={playableLimits.max.valueOf()}
                spectrogramControls={spectrogramControls}
              />
            )}
          </Box>
          <Box>
            {format(playableLimits.max, "h:mm:ss a")}
            <Button
              endIcon={<KeyboardDoubleArrowRight />}
              variant="outlined"
              onClick={() => expandTimelineEnd(new Date())}
              color="secondary"
              title="Expand end time"
              size="small"
              sx={{ ml: 1 }}
            >
              +{TIMELINE_STEP_MINUTES} min
            </Button>
          </Box>
        </Box>
        <SpectrogramTimeline
          playerTimeRef={playerTime}
          timelineStartTime={timelineStartTime}
          timelineEndTime={timelineEndTime}
          playerControls={playerControls}
          boutStartTime={boutStartTime}
          boutEndTime={boutEndTime}
          spectrogramControls={spectrogramControls}
          audioImages={audioImages}
          setBoutStartTime={setBoutStartTime}
          setBoutEndTime={setBoutEndTime}
          setPlayableLimits={setPlayableLimits}
        />

        <Box
          sx={{
            display: "flex",
            flexWrap: "wrap",
            gap: 2,
            justifyContent: "center",
          }}
        >
          <Box
            sx={{
              minWidth: 130,
            }}
          >
            {feedStreams.length > 0 && (
              <BoutPlayer
                feed={feed}
                targetTime={targetTime}
                getStartTime={getPlayerTime}
                feedStreams={feedStreams}
                maxTimeNum={playableLimits.max.valueOf()}
                onPlayerTimeUpdate={setPlayerTime}
                setPlayerTimeRef={setPlayerTime}
                onPlayerInit={setPlayerControls}
                title={boutName}
                onSkipBackward={() =>
                  spectrogramControls.current?.skipBackward()
                }
                onSkipForward={() => spectrogramControls.current?.skipForward()}
              />
            )}
          </Box>
          <Box
            sx={{
              display: "flex",
              flexDirection: "column",
              alignItems: "center",
            }}
          >
            <Box>
              <Typography variant="overline">Zoom</Typography>
            </Box>
            <Box>
              <IconButton onClick={spectrogramControls.current?.zoomOut}>
                <ZoomOut />
              </IconButton>
              <IconButton onClick={spectrogramControls.current?.zoomIn}>
                <ZoomIn />
              </IconButton>
            </Box>
          </Box>

          <Box
            sx={{
              display: "flex",
              flexDirection: "column",
              alignItems: "center",
              minWidth: 90,
            }}
          >
            <Box>
              <Typography variant="overline">Skip backward</Typography>
            </Box>
            <Box>
              <IconButton
                onClick={() => {
                  spectrogramControls.current?.skipBackward();
                }}
                title="Skip backward"
              >
                <FastRewindOutlined />
              </IconButton>
            </Box>
          </Box>

          <Box
            sx={[
              {
                display: "flex",
                flexDirection: "column",
                alignItems: "center",
                minWidth: 90,
              },
              boutForm.errors.startTime
                ? {
                    border: (theme) => `1px solid ${theme.palette.error.main}`,
                    borderRadius: 1,
                  }
                : {},
            ]}
          >
            <Box>
              <Typography variant="overline">Bout start</Typography>
            </Box>
            <Box>
              {currentUser?.moderator && (
                <IconButton
                  onClick={() =>
                    (!boutEndTime || playerTime.current < boutEndTime) &&
                    setBoutStartTime(playerTime.current)
                  }
                  title="Set bout start"
                >
                  <Start />
                </IconButton>
              )}
            </Box>
            {boutStartTime && (
              <Box>
                <Button
                  startIcon={<ArrowRight />}
                  onClick={() =>
                    spectrogramControls.current?.goToTime(boutStartTime)
                  }
                  color="secondary"
                  title="Go to bout start"
                >
                  {format(boutStartTime, "h:mm:ss")}
                </Button>
                {isNew && (
                  <IconButton
                    onClick={() => setBoutStartTime(undefined)}
                    title="Clear bout start"
                    size="small"
                  >
                    <Clear fontSize="small" />
                  </IconButton>
                )}
              </Box>
            )}
          </Box>
          <Box
            sx={{
              display: "flex",
              flexDirection: "column",
              alignItems: "center",
              minWidth: 90,
            }}
          >
            <Box>
              <Typography variant="overline">Bout end</Typography>
            </Box>
            <Box>
              {currentUser?.moderator && (
                <IconButton
                  onClick={() =>
                    (!boutStartTime || playerTime.current > boutStartTime) &&
                    setBoutEndTime(playerTime.current)
                  }
                  title="Set bout end"
                >
                  <Start sx={{ transform: "rotate(180deg)" }} />
                </IconButton>
              )}
            </Box>
            {boutEndTime && (
              <Box>
                <Button
                  startIcon={<ArrowRight />}
                  onClick={() =>
                    spectrogramControls.current?.goToTime(boutEndTime)
                  }
                  color="secondary"
                  title="Go to bout end"
                >
                  {format(boutEndTime, "h:mm:ss")}
                </Button>
                {currentUser?.moderator && (
                  <IconButton
                    onClick={() => setBoutEndTime(undefined)}
                    title="Clear bout end"
                    size="small"
                  >
                    <Clear fontSize="small" />
                  </IconButton>
                )}
              </Box>
            )}
          </Box>
          <Box
            sx={{
              display: "flex",
              flexDirection: "column",
              alignItems: "center",
              minWidth: 90,
            }}
          >
            <Box>
              <Typography variant="overline">Skip forward</Typography>
            </Box>
            <Box>
              <IconButton
                onClick={() => {
                  spectrogramControls.current?.skipForward();
                }}
                title="Skip forward"
              >
                <FastForwardOutlined />
              </IconButton>
            </Box>
          </Box>
          <Box
            sx={{
              display: "flex",
              flexDirection: "column",
              alignItems: "center",
              minWidth: 90,
            }}
          >
            <Box>
              <Typography variant="overline">Share bout</Typography>
            </Box>
            <Box>
              <CopyToClipboardButton text={shareUrl(cachedPlayerTime)} />
            </Box>
          </Box>
          {currentUser?.moderator && (
            <Box
              sx={{
                display: "flex",
                flexDirection: "column",
                alignItems: "center",
                minWidth: 90,
              }}
            >
              <Box>
                <Typography variant="overline">Create spectrograms</Typography>
              </Box>
              <Box>
                <IconButton
                  disabled={spectrogramProcessing}
                  onClick={() => {
                    generateFeedSpectrograms.mutate({
                      feedId: feed.id,
                      startTime: timelineStartTime,
                      endTime: timelineEndTime,
                    });
                  }}
                  title="Create spectrograms"
                >
                  {spectrogramProcessing ? (
                    <CircularProgress size={16} />
                  ) : (
                    <GraphicEq />
                  )}
                </IconButton>
              </Box>
            </Box>
          )}
          {bout?.startTime && bout.endTime && <BoutExport boutId={bout.id} />}

          {currentUser?.moderator && (
            <Box
              sx={{
                display: "flex",
                alignItems: "center",
                ml: { sm: 0, md: "auto" },
              }}
            >
              <FormControl
                sx={{ width: "100%" }}
                {...(boutForm.errors.audioCategory ? { error: true } : {})}
              >
                <InputLabel
                  sx={{
                    textTransform: "uppercase",
                    fontSize: 14,
                    "&[data-shrink=false]": { top: "-6px" },
                  }}
                >
                  Category
                </InputLabel>
                <Select
                  value={audioCategory ?? ""}
                  onChange={(event) =>
                    setAudioCategory(event.target.value as AudioCategory)
                  }
                  label="Category"
                  sx={{ minWidth: 200 }}
                  size="small"
                >
                  {audioCategories.map((category) => (
                    <MenuItem key={category} value={category}>
                      <ListItemIcon
                        sx={{
                          "&": {
                            minWidth: "auto",
                            marginRight: 1,
                          },
                        }}
                      >
                        <CategoryIcon audioCategory={category} size={15} />
                      </ListItemIcon>
                      {_.startCase(_.toLower(category))}
                    </MenuItem>
                  ))}
                </Select>
                {boutForm.errors.audioCategory && (
                  <FormHelperText>Required</FormHelperText>
                )}
              </FormControl>
            </Box>
          )}
          {!currentUser?.moderator && bout?.category && (
            <Box
              sx={{
                display: "flex",
                ml: { sm: 0, md: "auto" },
                flexDirection: "column",
              }}
            >
              <Typography
                variant="overline"
                sx={{
                  textAlign: "center",
                }}
              >
                Category
              </Typography>
              <Box
                sx={{
                  display: "flex",
                  gap: 1,
                }}
              >
                <CategoryIcon audioCategory={bout.category} size={25} />
                <Typography>{_.startCase(_.toLower(bout.category))}</Typography>
              </Box>
            </Box>
          )}
        </Box>
        <Box>
          <Tabs
            value={currentTab}
            onChange={(_event, value) => setCurrentTab(value)}
          >
            <Tab icon={<GraphicEq />} label="Detections" />
            {bout && <Tab icon={<Tag />} label="Tags" />}
            {currentUser?.moderator && bout && (
              <Tab icon={<Notifications />} label="Notifications" />
            )}
          </Tabs>
          <TabPanel value={currentTab} index={0}>
            <BoutDetectionsTable
              detections={detections}
              minDetectionsTime={playableLimits.min}
              maxDetectionsTime={playableLimits.max}
              playerControls={playerControls}
              spectrogramControls={spectrogramControls}
            />
          </TabPanel>
          {bout && (
            <TabPanel value={currentTab} index={1}>
              <BoutTags bout={bout} />
            </TabPanel>
          )}
          {bout && currentUser?.moderator && (
            <TabPanel value={currentTab} index={2}>
              <BoutNotifications bout={bout} />
            </TabPanel>
          )}
        </Box>
      </Box>
    </>
  );
}

function TabPanel(props: {
  children?: React.ReactNode;
  index: number;
  value: number;
}) {
  const { children, value, index, ...other } = props;

  return (
    <div
      role="tabpanel"
      hidden={value !== index}
      id={`simple-tabpanel-${index}`}
      aria-labelledby={`simple-tab-${index}`}
      {...other}
    >
      {value === index && <Box sx={{ p: 3 }}>{children}</Box>}
    </div>
  );
}

function shareUrl(time: Date) {
  const formattedTime = time.toISOString();

  const currentUrl = new URL(window.location.href);
  currentUrl.searchParams.set("time", formattedTime);
  return currentUrl.toString();
}

// Shows current name and if user is a moderator, allows setting bout name
function BoutName({
  feedName,
  boutName,
  setBoutName,
}: {
  feedName: string;
  boutName?: string;
  setBoutName: (value: SetStateAction<string | undefined>) => void;
}) {
  const theme = useTheme();

  const { moderator } = useGetCurrentUserQuery().data?.currentUser ?? {
    moderator: false,
  };

  return (
    <Box>
      {!moderator && (
        <Typography
          variant="h4"
          sx={{
            my: 1,
          }}
        >
          {boutName ?? feedName}
        </Typography>
      )}

      {moderator && (
        <Input
          sx={{ ...theme.typography.h4 }}
          disableUnderline={true}
          type="text"
          value={boutName ?? feedName}
          onBlur={(event) =>
            setBoutName(
              (event.target.value ?? "").length > 0
                ? event.target.value
                : feedName,
            )
          }
          onChange={(event) => setBoutName(event.target.value ?? feedName)}
        />
      )}
    </Box>
  );
}
