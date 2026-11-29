-- | The deck's whole behaviour, as a state machine with no input or
-- output of its own. "Nixtune.Deck.Run" feeds it events, the clock and
-- the stream's arrivals, and carries out the effects it returns; nothing
-- in here touches a socket, a file, a buffer of samples or a child
-- process, which is what lets the tests drive every path of it with a
-- pretend MPD and a pretend room.
--
-- TWO MODES.
--
-- STREAMING (the default, with services.nixtune.seamless on). MPD's one
-- output is a pipe into the deck, at one fixed format, and the deck
-- writes the card. MPD hands over sound faster than real time, so the
-- deck always holds the next stretch of it: the LOOKAHEAD, as long as
-- the fade out plus a margin. Each stretch of contiguous sound is a
-- SOURCE with its own power envelope.
--
-- A cut (a skip, a pause, a seek, a new queue) happens like this:
--
--   1. The source that is playing becomes a TAIL: it keeps playing from
--      its lookahead and fades out along the fade's curve. Its sound is
--      the track's own sound, so a skip crossfades.
--   2. Everything MPD sends while the cut is with MPD is discarded:
--      it is the old track, past the part the tail is using.
--   3. MPD answers. MPD cancels its outputs before it answers a skip or
--      a seek (Player::SeekDecoder), so what is still in the pipe at the
--      answer is old; the deck drains it.
--   4. A new source takes what MPD sends from then on, and fades in from
--      silence the moment its first sound reaches the card.
--
-- In Kissaten mode the fade out and the fade in are the same length and
-- shape and move power in opposite directions, so the crossfade holds
-- the room's loudness steady.
--
-- LEVELING (seamless off: a bit-perfect path straight from MPD to the
-- card). The deck cannot touch the samples, so it owns the level only,
-- moving the card in decibels, and runs cuts as they are: MPD's own
-- hard cut.
--
-- THE LEVEL in both modes is a weight on a critically damped spring in
-- decibels. Streaming applies it to the samples; leveling writes it to
-- the card.
--
-- EVERY WAIT HAS AN END. MPD gets 'mpdPatience' to answer a cut, and a
-- hold lapses 'holdPatience' after the last word from its page.
module Nixtune.Deck.Engine
  ( -- * The words it speaks
    module Nixtune.Deck.Vocabulary

    -- * The engine
  , Engine
  , new
  , step
  , intake
  , mixBlock
  , nextWake
  , phaseName
  , outputWanted
  , outputOpened
  , cutting
  , lookaheadFrames
  , sourceCount
  , clockFrames
  ) where

import Control.Monad (ap, forM_, unless, when)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import Data.Sequence qualified as Seq
import Nixtune.Deck.MpdText (PlayState (..), Status (..))
import Nixtune.Deck.Requests (Request (..), Settings (..), settingsLine, verbOf)
import Nixtune.Deck.Shape
import Nixtune.Deck.Translate (Heard (..), Translated (..), translate)
import Nixtune.Deck.Vocabulary

-- ---------------------------------------------------------------------
-- State
-- ---------------------------------------------------------------------

data Phase
  = Open
  | Running !JobId !Origin !Int
  | Draining !Int
  deriving stock (Eq, Show)

data Intake = Into !SrcId | Discarding | AwaitingDrain
  deriving stock (Eq, Show)

data Output = Closed | Opened | Closing
  deriving stock (Eq, Show)

data Env
  = -- | No sound yet; it fades in once its first sound is played.
    Poised
  | -- | Held silent by a scrub until release.
    Hushed
  | Ramping !Envelope
  deriving stock (Eq, Show)

-- | Where in a source a song began, from MPD's reported elapsed time
-- against how much of the source had arrived when it reported.
data Mark = Mark
  { mStart :: !Int
  , mSongId :: !Int
  , mPos :: !(Maybe Int)
  , mDuration :: !(Maybe Double)
  }
  deriving stock (Eq, Show)

data Source = Source
  { srcAvail :: !Int
  , srcArrived :: !Int
  , srcPlayed :: !Int
  , srcEnv :: !Env
  , srcEnded :: !Bool
  , -- | Newest first.
    srcMarks :: ![Mark]
  }
  deriving stock (Eq, Show)

data Engine = Engine
  { eCfg :: !Config
  , eSettings :: !Settings
  , eTargetPct :: !Int
  , ePos :: !Double
  , eVel :: !Double
  , eMoving :: !Bool
  , eWritten :: !(Maybe Double)
  , eMpd :: !(Maybe Status)
  , eLink :: !Bool
  , eBooted :: !Bool
  , ePhase :: !Phase
  , eQueue :: !(Seq (Origin, Framing, [B.ByteString]))
  , eHolders :: !(M.Map ConnId Int)
  , eNextJob :: !Int
  , eNextSrc :: !Int
  , eXfadeJob :: !(Maybe JobId)
  , eXfadeSeen :: !(Maybe Int)
  , ePollDue :: !(Maybe Int)
  , ePollOut :: !(Maybe JobId)
  , eSources :: !(M.Map SrcId Source)
  , eIntake :: !Intake
  , eFeedOpen :: !Bool
  , eOutput :: !Output
  , eClock :: !Int
  , eNow :: !Int
  , eRestSince :: !Int
  , eLevelSent :: !(Maybe (Int, Int, Bool))
  , eLevelAt :: !Int
  , eLevelDue :: !(Maybe Int)
  , eSaveDue :: !(Maybe Int)
  , eGrant :: !(Maybe Grant)
  , eWaiters :: ![(ClientId, B.ByteString, Int)]
  , eSongs :: !(M.Map Int B.ByteString)
  , ePublished :: !(Maybe Audible)
  , ePublishedAt :: !Int
  , ePlayerVer :: !Int
  , eMixerVer :: !Int
  }

-- ---------------------------------------------------------------------
-- A small state-and-effects monad
-- ---------------------------------------------------------------------

newtype M a = M {runM :: Engine -> (a, Engine, [Effect] -> [Effect])}

instance Functor M where
  fmap f (M g) = M $ \e -> let (a, e', w) = g e in (f a, e', w)

instance Applicative M where
  pure a = M (\e -> (a, e, id))
  (<*>) = ap

instance Monad M where
  M g >>= k = M $ \e ->
    let (a, e1, w1) = g e
        (b, e2, w2) = runM (k a) e1
     in (b, e2, w1 . w2)

get :: M Engine
get = M (\e -> (e, e, id))

gets :: (Engine -> a) -> M a
gets f = fmap f get

modify :: (Engine -> Engine) -> M ()
modify f = M (\e -> ((), f e, id))

emit :: Effect -> M ()
emit x = M (\e -> ((), e, (x :)))

run :: M () -> Engine -> (Engine, [Effect])
run m e = let ((), e', w) = runM m e in (e', w [])

-- ---------------------------------------------------------------------
-- Construction
-- ---------------------------------------------------------------------

-- | A deck that has just started, with the settings and level it was
-- left with, at the given wall-clock time.
new :: Config -> Settings -> Int -> Int -> (Engine, [Effect])
new cfg settings target now =
  let e0 =
        Engine
          { eCfg = cfg
          , eSettings = settings
          , eTargetPct = target
          , ePos = percentToDb target
          , eVel = 0
          , eMoving = False
          , eWritten = Nothing
          , eMpd = Nothing
          , eLink = False
          , eBooted = False
          , ePhase = Open
          , eQueue = Seq.empty
          , eHolders = M.empty
          , eNextJob = 1
          , eNextSrc = 1
          , eXfadeJob = Nothing
          , eXfadeSeen = Nothing
          , ePollDue = Nothing
          , ePollOut = Nothing
          , eSources = M.empty
          , eIntake = Discarding
          , eFeedOpen = False
          , eOutput = Closed
          , eClock = 0
          , eNow = now
          , eRestSince = now
          , eLevelSent = Nothing
          , eLevelAt = 0
          , eLevelDue = Nothing
          , eSaveDue = Nothing
          , eGrant = Nothing
          , eWaiters = []
          , eSongs = M.empty
          , ePublished = Nothing
          , ePublishedAt = 0
          , ePlayerVer = 0
          , eMixerVer = 0
          }
   in run start e0
  where
    start = do
      streaming <- gets isStreaming
      if streaming
        then freshSource >> housekeep
        else do
          -- The card is put where the deck was left, at once: nothing
          -- is playing yet when the deck starts with the host.
          writeLevel
          housekeep

-- ---------------------------------------------------------------------
-- Reading the state
-- ---------------------------------------------------------------------

isStreaming :: Engine -> Bool
isStreaming e = case cfgMode (eCfg e) of
  Streaming _ -> True
  Leveling _ -> False

phaseName :: Engine -> B.ByteString
phaseName e = case ePhase e of
  Open -> "open"
  Running {} -> "running"
  Draining _ -> "draining"

-- | Whether a change is under way: a cut with MPD, or a track still
-- fading out.
cutting :: Engine -> Bool
cutting e = ePhase e /= Open || any falling (M.elems (eSources e))

falling :: Source -> Bool
falling s = case srcEnv s of
  Ramping env -> envTo env <= 0
  _ -> False

-- | Whether the card should be open: something has sound to play, or
-- MPD is streaming and sound is on its way.
outputWanted :: Engine -> Bool
outputWanted e =
  isStreaming e
    && ( any (\s -> srcAvail s > 0) (M.elems (eSources e))
          || (eFeedOpen e && mpdPlaying e)
       )

-- | Whether the card is open and the mixing loop is to run.
outputOpened :: Engine -> Bool
outputOpened e = eOutput e == Opened

mpdPlaying :: Engine -> Bool
mpdPlaying e = maybe False ((== Playing) . stState) (eMpd e)

sourceCount :: Engine -> Int
sourceCount = M.size . eSources

clockFrames :: Engine -> Int
clockFrames = eClock

rate :: Engine -> Int
rate e = case cfgMode (eCfg e) of
  Streaming st -> streamRate st
  Leveling _ -> 1000

frameBytes :: Engine -> Int
frameBytes e = case cfgMode (eCfg e) of
  Streaming st -> streamFrameBytes st
  Leveling _ -> 1

latency :: Engine -> Int
latency e = case cfgMode (eCfg e) of
  Streaming st -> streamLatency st
  Leveling _ -> 0

msFrames :: Engine -> Int -> Int
msFrames e ms = (ms * rate e) `div` 1000

fadeOutMs, fadeInMs :: Engine -> Int
fadeOutMs e = if kissaten (eSettings e) then fadeMs (eSettings e) else cfgFadeOut (eCfg e)
fadeInMs e = if kissaten (eSettings e) then fadeMs (eSettings e) else cfgFadeIn (eCfg e)

curve :: Engine -> Curve
curve e =
  let s = eSettings e
   in if kissaten s then curveFromSettings (order s) (pivot s) else plainCurve

spring :: Engine -> Spring
spring e = springFor (if kissaten (eSettings e) then damperKissaten else damperPlain)

-- | How much of MPD's stream the deck keeps ahead of the room.
lookaheadFrames :: Engine -> Int
lookaheadFrames e = msFrames e (fadeOutMs e + marginMs)

-- | When the engine next needs the clock if no event arrives. Nothing
-- while it needs nothing; the mixing loop does not ask while the card
-- is open, since every block is a step.
nextWake :: Engine -> Maybe Int
nextWake e =
  let soon =
        [eNow e + tickMs | eMoving e]
          <> [since + mpdPatience | Running _ _ since <- [ePhase e]]
          <> [since + mpdPatience | Draining since <- [ePhase e]]
          <> [t + holdPatience | t <- M.elems (eHolders e)]
          <> maybe [] pure (eSaveDue e)
          <> maybe [] pure (eLevelDue e)
          <> maybe [] pure (ePollDue e)
          <> [since + waiterPatience | (_, _, since) <- eWaiters e]
          <> [ePublishedAt e + publishEvery | isStreaming e && mpdPlaying e]
   in if null soon then Nothing else Just (minimum soon)

-- ---------------------------------------------------------------------
-- Stepping
-- ---------------------------------------------------------------------

-- | Advance the wall clock to now and take one event, if there is one.
step :: Int -> Maybe Event -> Engine -> (Engine, [Effect])
step now ev = run $ do
  advance now
  forM_ ev (take' now)
  housekeep

-- | Sound has arrived from MPD: which source it belongs to, or Nothing
-- when it is to be discarded. Frames, not bytes.
intake :: Int -> Engine -> (Maybe SrcId, Engine)
intake frames e = case eIntake e of
  Into sid | Just s <- M.lookup sid (eSources e) ->
    ( Just sid
    , e {eSources = M.insert sid s {srcAvail = srcAvail s + frames, srcArrived = srcArrived s + frames} (eSources e)}
    )
  _ -> (Nothing, e)

-- | Plan the next block of output: frames from each source and the
-- amplitudes across the block. Advances the output clock and the level.
mixBlock :: Int -> Int -> Engine -> ([PlanEntry], Engine, [Effect])
mixBlock n now e0 =
  let (plan, e1, w) = runM (mix n) e0
      (e2, w2) = run (advance now >> housekeep) e1
   in (plan, e2, w [] <> w2)

mix :: Int -> M [PlanEntry]
mix n = do
  e <- get
  let clock = eClock e
      dt = fromIntegral n / fromIntegral (rate e)
      pos0 = ePos e
      (pos1, vel1, _) = moveLevel e dt
      m0 = dbToAmp pos0
      m1 = dbToAmp pos1
      fi = msFrames e (fadeInMs e)
      cv = curve e
      one (sid, s) =
        let s1 = case srcEnv s of
              Poised | srcAvail s > 0 -> s {srcEnv = Ramping (Envelope 0 1 clock fi cv)}
              _ -> s
            power f = case srcEnv s1 of
              Ramping env -> max 0 (min 1 (powerAt env f))
              _ -> 0
            takeN = min n (srcAvail s1)
            entry = PlanEntry sid takeN (sqrt (power clock) * m0) (sqrt (power (clock + n)) * m1)
            s2 = s1 {srcAvail = srcAvail s1 - takeN, srcPlayed = srcPlayed s1 + takeN}
         in (entry, (sid, s2))
      results = map one (M.toList (eSources e))
      plan = [p | (p, _) <- results, peFrames p > 0]
      clock' = clock + n
      keep (sid, s) = not (spent sid s)
      spent sid s = case srcEnv s of
        Ramping env | envTo env <= 0 && envelopeDone env clock' -> True
        _ ->
          (srcEnded s && srcAvail s == 0)
            || (not (isInto sid) && srcAvail s == 0)
      isInto sid = eIntake e == Into sid
      (kept, gone) = foldr (\x (k, g) -> if keep x then (x : k, g) else (k, fst x : g)) ([], []) (map snd results)
  modify $ \st ->
    st
      { eClock = clock'
      , ePos = pos1
      , eVel = vel1
      , eSources = M.fromList kept
      }
  forM_ gone (emit . Forget)
  pure plan

-- | The level's next position after dt seconds, for streaming.
moveLevel :: Engine -> Double -> (Double, Double, Bool)
moveLevel e dt =
  let goal = percentToDb (eTargetPct e)
      pos = ePos e
   in if pos == goal
        then (goal, 0, True)
        else
          if goal < pos && pos <= floorDb
            then (goal, 0, True)
            else
              let start = if goal > pos && pos < floorDb then min goal floorDb else pos
               in springStep (spring e) start (eVel e) goal dt

-- | The wall clock. Leveling moves the spring here; streaming moves it in
-- 'mix', except while the card is closed, when nothing is heard and the
-- level is simply where it was asked to be.
advance :: Int -> M ()
advance now = do
  e <- get
  let dtMs = min maxDtMs (max 0 (now - eNow e))
  modify $ \st -> st {eNow = now}
  if isStreaming e
    then when (eOutput e /= Opened && ePos e /= percentToDb (eTargetPct e)) $
      modify $ \st -> st {ePos = percentToDb (eTargetPct st), eVel = 0}
    else when (eMoving e) $ do
      let (pos, vel, arrived) = moveLevel e (fromIntegral dtMs / 1000)
      modify $ \st -> st {ePos = pos, eVel = vel, eMoving = not arrived, eRestSince = if arrived then now else eRestSince st}
      writeLevel

-- ---------------------------------------------------------------------
-- Events
-- ---------------------------------------------------------------------

take' :: Int -> Event -> M ()
take' now = \case
  PageOpened c -> do
    e <- get
    emit (Send c (settingsLine (eSettings e)))
    emit (Send c (levelLine e))
  PageClosed c -> do
    modify $ \st -> st {eHolders = M.delete c (eHolders st)}
    maybeRelease
  Refused c why -> emit (Send c ("err " <> why))
  Asked origin req -> do
    case origin of
      FromPage c -> modify $ \st -> st {eHolders = M.adjust (const now) c (eHolders st)}
      FromClient _ -> pure ()
    asked origin req
  ClientCut c framing ls -> cut (FromClient c) framing ls
  ClientGone c -> modify $ \st ->
    st
      { eWaiters = [w | w@(c', _, _) <- eWaiters st, c' /= c]
      , eQueue = Seq.filter (\(o, _, _) -> o /= FromClient c) (eQueue st)
      }
  Link up -> linked up
  Report st block -> report st block
  Finished job result -> finished job result
  Polled job result -> polled job result
  FeedOpened -> feedOpened
  FeedEnded -> feedEnded
  Drained -> drained
  OutputClosed -> modify $ \st -> st {eOutput = Closed}

asked :: Origin -> Request -> M ()
asked origin = \case
  Level p -> setTarget p
  Cut ls -> cut origin (Listed False) ls
  Hold -> case origin of
    FromPage c -> do
      now <- gets eNow
      modify $ \st -> st {eHolders = M.insert c now (eHolders st)}
    FromClient _ -> pure ()
  Release -> do
    case origin of
      FromPage c -> modify $ \st -> st {eHolders = M.delete c (eHolders st)}
      FromClient _ -> pure ()
    maybeRelease
  Kissaten on -> tune $ \s -> s {kissaten = on}
  Fade ms -> tune $ \s -> s {fadeMs = ms}
  Shape o p -> tune $ \s -> s {order = o, pivot = p}

tune :: (Settings -> Settings) -> M ()
tune f = do
  e <- get
  let s = f (eSettings e)
  unless (s == eSettings e) $ do
    modify $ \st -> st {eSettings = s, eSaveDue = Just (eNow st + saveAfter)}
    emit (Broadcast (settingsLine s))
    enforceCrossfade

setTarget :: Int -> M ()
setTarget p = do
  now <- gets eNow
  modify $ \st ->
    st
      { eTargetPct = max 0 (min 100 p)
      , eSaveDue = Just (now + saveAfter)
      , eMoving = not (isStreaming st)
      , eMixerVer = eMixerVer st + 1
      }

linked :: Bool -> M ()
linked up = do
  modify $ \st -> st {eLink = up}
  if up
    then do
      modify $ \st -> st {eXfadeSeen = Nothing}
      enforceCrossfade
    else do
      e <- get
      modify $ \st -> st {eMpd = Nothing, eXfadeJob = Nothing, ePollOut = Nothing, ePollDue = Nothing}
      case ePhase e of
        Running _ origin _ -> refuse origin "MPD went away"
        _ -> pure ()
      abandonQueue "MPD went away"
      when (ePhase e /= Open) $ do
        modify $ \st -> st {ePhase = Open}
        journal "MPD went away mid-cut"
      streaming <- gets isStreaming
      when streaming $ do
        intakeNow <- gets eIntake
        case intakeNow of
          Into _ -> pure ()
          _ -> freshSource

report :: Status -> Maybe B.ByteString -> M ()
report st block = do
  e <- get
  modify $ \x ->
    x
      { eMpd = Just st
      , eSongs = case (stSongId st, block) of
          (Just i, Just b) -> trimSongs (M.insert i b (eSongs x))
          _ -> eSongs x
      }
  forM_ (stXfade st) $ \x -> when (isNothing (eXfadeJob e)) $ do
    modify $ \y -> y {eXfadeSeen = Just x}
    enforceCrossfade
  markFrom st
  unless (eBooted e) $ do
    modify $ \y -> y {eBooted = True}
    writeLevel
  -- Leveling: a level somebody else set on the card (alsamixer, a
  -- knob) is adopted, but only while the deck's own spring is still.
  unless (isStreaming e) $ forM_ (stVolume st) $ \v ->
    when (v >= 0) $ do
      let quiet = not (eMoving e) && eNow e >= eRestSince e + settleMs && ePhase e == Open
          ours = dbToPercent (ePos e)
      when (eBooted e && quiet && abs (v - ours) > 1) $
        modify $ \y ->
          y
            { eTargetPct = v
            , ePos = percentToDb v
            , eWritten = Just (percentToDb v)
            , eSaveDue = Just (eNow y + saveAfter)
            , eMixerVer = eMixerVer y + 1
            }

-- | The current songs MPD reported, kept for the few songs the room can
-- still be hearing after MPD has moved on. MPD numbers songs upwards as
-- they are added, so the oldest go first.
trimSongs :: M.Map Int B.ByteString -> M.Map Int B.ByteString
trimSongs m = if M.size m <= 4 then m else trimSongs (M.deleteMin m)

polled :: JobId -> Either B.ByteString Status -> M ()
polled job result = do
  e <- get
  when (ePollOut e == Just job) $ do
    modify $ \st -> st {ePollOut = Nothing}
    case result of
      Right st -> do
        modify $ \x -> x {eMpd = Just st}
        markFrom st
      Left _ -> pure ()

-- | A mark for the source taking MPD's stream: where its current song
-- began, from MPD's elapsed time and how much of the source had arrived.
markFrom :: Status -> M ()
markFrom st = do
  e <- get
  case (eIntake e, stState st, stSongId st) of
    (Into sid, Playing, Just songId) | Just s <- M.lookup sid (eSources e) -> do
      let el = fromMaybe 0 (stElapsed st)
          start = srcArrived s - round (el * fromIntegral (rate e))
          mk = Mark start songId (stSong st) (stDuration st)
          others = filter ((/= songId) . mSongId) (srcMarks s)
          marks = prune (srcPlayed s) (insertMark mk others)
      modify $ \x -> x {eSources = M.insert sid s {srcMarks = marks} (eSources x)}
    _ -> pure ()
  where
    insertMark m ms = let (later, earlier) = span ((> mStart m) . mStart) ms in later <> (m : earlier)
    -- Keep every mark still ahead, and the newest one already reached.
    prune played ms = let (ahead, reached) = span ((> played) . mStart) ms in ahead <> take 1 reached

-- ---------------------------------------------------------------------
-- Cuts
-- ---------------------------------------------------------------------

cut :: Origin -> Framing -> [B.ByteString] -> M ()
cut origin framing ls = do
  e <- get
  if not (eLink e)
    then refuse origin "MPD is not connected"
    else do
      modify $ \st -> st {eQueue = eQueue st |> (origin, framing, ls)}
      when (ePhase e == Open) runNext

refuse :: Origin -> B.ByteString -> M ()
refuse origin why = case origin of
  FromPage c -> emit (Send c ("err " <> why))
  FromClient c -> emit (Answer c ("ACK [5@0] {} " <> why <> "\n"))

abandonQueue :: B.ByteString -> M ()
abandonQueue why = do
  q <- gets eQueue
  modify $ \st -> st {eQueue = Seq.empty}
  forM_ q $ \(origin, _, _) -> refuse origin why

-- | Send the first waiting cut to MPD. Streaming: what was playing
-- becomes a tail and fades out from its own lookahead, and what MPD
-- sends meanwhile is discarded.
runNext :: M ()
runNext = do
  e <- get
  case viewl (eQueue e) of
    EmptyL -> pure ()
    (origin, framing, ls) :< rest -> do
      -- What the commands mean is decided against what the room hears
      -- now, before the source it hears becomes a tail.
      let tr =
            if isStreaming e && framing /= Listed True
              then translate (heard e) (fromMaybe emptyStatus' (eMpd e)) ls
              else Translated ls Nothing
      modify $ \st -> st {eQueue = rest}
      -- With MPD streaming, what it sends until it has answered is the
      -- old sound. With nothing streaming there is no old sound, and the
      -- source waiting for sound keeps waiting, so a track started from
      -- silence keeps its first frame.
      when (isStreaming e && eFeedOpen e) $ do
        case eIntake e of
          Into sid -> detach sid
          _ -> pure ()
        modify $ \st -> st {eIntake = Discarding}
      e' <- get
      let job = JobId (eNextJob e')
      modify $ \st -> st {eNextJob = eNextJob st + 1, ePhase = Running job origin (eNow st)}
      journal ("cut " <> B.unwords (map verbOf (tLines tr)))
      emit (Run job (DoCut (CutJob (tLines tr) framing (tResume tr))))
  where
    emptyStatus' = Status Stopped Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | Turn a source into a tail: it fades out from where it is, over the
-- fade out or what it has left, whichever is shorter.
detach :: SrcId -> M ()
detach sid = do
  e <- get
  forM_ (M.lookup sid (eSources e)) $ \s -> do
    let clock = eClock e
        p0 = case srcEnv s of
          Ramping env -> max 0 (min 1 (powerAt env clock))
          _ -> 0
        len = min (msFrames e (fadeOutMs e)) (srcAvail s)
    if p0 <= 0 || len <= 0 || eOutput e /= Opened
      then do
        modify $ \st -> st {eSources = M.delete sid (eSources st)}
        emit (Forget sid)
      else
        modify $ \st ->
          st {eSources = M.insert sid s {srcEnv = Ramping (Envelope p0 0 clock len (curve e)), srcEnded = True} (eSources st)}

finished :: JobId -> Either B.ByteString CutResult -> M ()
finished job result = do
  e <- get
  if eXfadeJob e == Just job
    then modify $ \st -> st {eXfadeJob = Nothing}
    else case ePhase e of
      Running j origin _ | j == job -> do
        let failure = either Just crError result
            replyBytes = either (\why -> "ACK [5@0] {} " <> why <> "\n") crReply result
        forM_ (either (const Nothing) crStatus result) $ \st -> modify $ \x -> x {eMpd = Just st}
        case origin of
          FromPage c -> forM_ failure $ \why -> emit (Send c ("err " <> why))
          FromClient c ->
            if isStreaming e
              then modify $ \st -> st {eWaiters = eWaiters st <> [(c, replyBytes, eNow st)]}
              else emit (Answer c replyBytes)
        modify $ \st -> st {ePhase = Open}
        q <- gets eQueue
        intakeNow <- gets eIntake
        if not (Seq.null q)
          then runNext
          else case intakeNow of
            -- Still taking sound in: nothing was streaming when the cut
            -- began, so there is nothing old to drain.
            Into _ -> pure ()
            _
              | isStreaming e -> do
                  modify $ \st -> st {ePhase = Draining (eNow st), eIntake = AwaitingDrain}
                  emit Drain
              | otherwise -> pure ()
      _ -> pure ()

-- | The pipe is empty of the old sound: a new source takes what comes,
-- unless another cut is already waiting.
drained :: M ()
drained = do
  e <- get
  when (eIntake e == AwaitingDrain) $ do
    modify $ \st -> st {ePhase = Open}
    if Seq.null (eQueue e)
      then do
        freshSource
        modify $ \st -> st {ePollDue = Just (eNow st)}
      else runNext

freshSource :: M ()
freshSource = do
  e <- get
  let sid = SrcId (eNextSrc e)
      env = if M.null (eHolders e) then Poised else Hushed
  modify $ \st ->
    st
      { eNextSrc = eNextSrc st + 1
      , eSources = M.insert sid (Source 0 0 0 env False []) (eSources st)
      , eIntake = Into sid
      }

maybeRelease :: M ()
maybeRelease = do
  e <- get
  when (M.null (eHolders e)) $ do
    let clock = eClock e
        fi = msFrames e (fadeInMs e)
        wake s = case srcEnv s of
          Hushed
            | srcAvail s > 0 && eOutput e == Opened -> s {srcEnv = Ramping (Envelope 0 1 clock fi (curve e))}
            | otherwise -> s {srcEnv = Poised}
          _ -> s
    modify $ \st -> st {eSources = M.map wake (eSources st)}

-- | MPD opened its output again. If the source taking the stream already
-- has sound, this is a new stream that nobody cut to (MPD reopened the
-- output itself), so the old one fades out and the new one fades in.
feedOpened :: M ()
feedOpened = do
  modify $ \st -> st {eFeedOpen = True}
  e <- get
  case eIntake e of
    Into sid | Just s <- M.lookup sid (eSources e), srcArrived s > 0 -> do
      journal "MPD opened a new stream"
      detach sid
      freshSource
    _ -> pure ()

-- | MPD closed its output. At the end of the queue the last of the
-- track plays out; anything else (an output turned off, another client
-- pausing MPD directly) fades out from the lookahead.
feedEnded :: M ()
feedEnded = do
  modify $ \st -> st {eFeedOpen = False}
  e <- get
  case eIntake e of
    Into sid | Just s <- M.lookup sid (eSources e), srcArrived s > 0 -> do
      if naturalEnd e s
        then modify $ \st -> st {eSources = M.insert sid s {srcEnded = True} (eSources st)}
        else do
          journal "MPD stopped streaming"
          detach sid
      freshSource
    _ -> pure ()

naturalEnd :: Engine -> Source -> Bool
naturalEnd e s = case listToMaybe [m | m <- srcMarks s, mStart m <= srcArrived s] of
  Just m | Just d <- mDuration m, d > 0 ->
    let endAt = fromIntegral (srcArrived s - mStart m) / fromIntegral (rate e)
     in d - endAt <= naturalEndSlack
  _ -> False

-- ---------------------------------------------------------------------
-- Housekeeping, after every step
-- ---------------------------------------------------------------------

housekeep :: M ()
housekeep = do
  lapseHolds
  patience
  pollIfDue
  e <- get
  forM_ (eSaveDue e) $ \t -> when (eNow e >= t) $ do
    modify $ \st -> st {eSaveDue = Nothing}
    emit (Save (eSettings e) (eTargetPct e))
  when (isStreaming e) $ do
    grant
    output
    settleWaiters
  reportLevel
  publish

lapseHolds :: M ()
lapseHolds = do
  e <- get
  let kept = M.filter (\t -> t + holdPatience > eNow e) (eHolders e)
  when (M.size kept /= M.size (eHolders e)) $ do
    modify $ \st -> st {eHolders = kept}
    maybeRelease

patience :: M ()
patience = do
  e <- get
  case ePhase e of
    Running _ origin since | eNow e >= since + mpdPatience -> do
      refuse origin "MPD did not answer"
      abandonQueue "MPD did not answer"
      journal "MPD did not answer a cut"
      if isStreaming e
        then do
          modify $ \st -> st {ePhase = Draining (eNow st), eIntake = AwaitingDrain}
          emit Drain
        else modify $ \st -> st {ePhase = Open}
    Draining since | eNow e >= since + mpdPatience -> do
      -- The reader never confirmed the drain; take the stream anyway.
      modify $ \st -> st {eIntake = AwaitingDrain}
      drained
    _ -> pure ()

pollIfDue :: M ()
pollIfDue = do
  e <- get
  when (isStreaming e && eLink e && isNothing (ePollOut e)) $
    case ePollDue e of
      Just t | eNow e >= t -> do
        let job = JobId (eNextJob e)
        modify $ \st ->
          st
            { eNextJob = eNextJob st + 1
            , ePollOut = Just job
            , ePollDue = if mpdPlaying st then Just (eNow st + pollEvery) else Nothing
            }
        emit (Run job DoPoll)
      Nothing | mpdPlaying e -> modify $ \st -> st {ePollDue = Just (eNow st + pollEvery)}
      _ -> pure ()

grant :: M ()
grant = do
  e <- get
  let want = case eIntake e of
        Into sid ->
          let avail = maybe 0 srcAvail (M.lookup sid (eSources e))
           in Bytes (max 0 (lookaheadFrames e - avail) * frameBytes e)
        _ -> Paced
      block = msFrames e 10 * frameBytes e
      differs = case (eGrant e, want) of
        (Just (Bytes a), Bytes b) -> abs (a - b) >= block || (a == 0) /= (b == 0)
        (Just a, b) -> a /= b
        (Nothing, _) -> True
  when differs $ do
    modify $ \st -> st {eGrant = Just want}
    emit (SetGrant want)

output :: M ()
output = do
  e <- get
  case (eOutput e, outputWanted e) of
    (Closed, True) -> do
      modify $ \st -> st {eOutput = Opened}
      emit OpenOutput
    (Opened, False) -> do
      modify $ \st -> st {eOutput = Closing}
      emit CloseOutput
    _ -> pure ()

-- | Answer front door clients whose cut has run. A cut that leaves MPD
-- playing is answered as soon as the new sound is being taken in, while
-- the crossfade is still under way. A cut that leaves MPD paused or
-- stopped is answered once the fade out is over and the card released,
-- so a renderer that paused MPD (the AirPlay hook) can open the card the
-- moment it has its answer.
settleWaiters :: M ()
settleWaiters = do
  e <- get
  let quiet = ePhase e == Open && (mpdPlaying e || (not (any falling (M.elems (eSources e))) && eOutput e == Closed))
      (due, waiting) = foldr (\w@(_, _, since) (d, k) -> if quiet || eNow e >= since + waiterPatience then (w : d, k) else (d, w : k)) ([], []) (eWaiters e)
  unless (null due) $ do
    modify $ \st -> st {eWaiters = waiting}
    forM_ due $ \(c, bytes, _) -> emit (Answer c bytes)

levelLine :: Engine -> B.ByteString
levelLine e =
  B.unwords
    [ "level"
    , B.pack (show (eTargetPct e))
    , B.pack (show (dbToPercent (ePos e)))
    , if cutting e then "1" else "0"
    ]

reportLevel :: M ()
reportLevel = do
  e <- get
  let here = (eTargetPct e, dbToPercent (ePos e), cutting e)
  if eLevelSent e == Just here
    then modify $ \st -> st {eLevelDue = Nothing}
    else
      if eNow e >= eLevelAt e + levelEvery
        then do
          modify $ \st -> st {eLevelSent = Just here, eLevelAt = eNow st, eLevelDue = Nothing}
          emit (Broadcast (levelLine e))
        else modify $ \st -> st {eLevelDue = Just (eLevelAt st + levelEvery)}

-- | Leveling: write the card (in its own half-decibel steps) or MPD's
-- volume when the level has moved far enough to change it.
writeLevel :: M ()
writeLevel = do
  e <- get
  case cfgMode (eCfg e) of
    Leveling sink -> do
      let rounded = if isMute (ePos e) then muteDb else fromIntegral (round (ePos e * 2) :: Int) / 2
      when (eWritten e /= Just rounded) $ case sink of
        ToCard -> do
          modify $ \st -> st {eWritten = Just rounded}
          emit (SetCard rounded)
        ToMpd -> when (eLink e) $ do
          let job = JobId (eNextJob e)
          modify $ \st -> st {eWritten = Just rounded, eNextJob = eNextJob st + 1}
          emit (Run job (DoVolume (dbToPercent rounded)))
    Streaming _ -> pure ()

enforceCrossfade :: M ()
enforceCrossfade = do
  e <- get
  let s = eSettings e
      wanted = if kissaten s then Just (max 1 ((fadeMs s + 500) `div` 1000)) else cfgCrossfadeOff (eCfg e)
  forM_ wanted $ \w ->
    when (eLink e && isNothing (eXfadeJob e) && eXfadeSeen e /= Just w) $ do
      let job = JobId (eNextJob e)
      modify $ \st -> st {eNextJob = eNextJob st + 1, eXfadeJob = Just job, eXfadeSeen = Just w}
      emit (Run job (DoCrossfade w))

journal :: B.ByteString -> M ()
journal = emit . Journal

-- ---------------------------------------------------------------------
-- What the room hears
-- ---------------------------------------------------------------------

-- | The song the room is hearing and how far into it, from the marks
-- of the source taking MPD's stream, once its first sound has come out
-- of the card. Nothing otherwise, and the front door reports MPD's own
-- view.
heardSong :: Engine -> Maybe HeardSong
heardSong e = case eIntake e of
  Into sid | Just s <- M.lookup sid (eSources e), srcPlayed s > latency e -> do
    let p = srcPlayed s - latency e
    m <- listToMaybe [m | m <- srcMarks s, mStart m <= p]
    pure
      HeardSong
        { hsId = mSongId m
        , hsPos = mPos m
        , hsElapsed = fromIntegral (p - mStart m) / fromIntegral (rate e)
        , hsDuration = mDuration m
        , hsSong = M.lookup (mSongId m) (eSongs e)
        }
  _ -> Nothing

heard :: Engine -> Maybe Heard
heard e = (\h -> Heard (hsId h) (hsElapsed h)) <$> heardSong e

publish :: M ()
publish = do
  e <- get
  let h = heardSong e
      before = ePublished e
      heardChanged = fmap hsId h /= (before >>= fmap hsId . auHeard)
      playerVer = if heardChanged && isJust before then ePlayerVer e + 1 else ePlayerVer e
      au =
        Audible
          { auStatus = eMpd e
          , auHeard = h
          , auAt = eNow e
          , auTarget = eTargetPct e
          , auStreaming = isStreaming e
          , auPlayerVer = playerVer
          , auMixerVer = eMixerVer e
          }
      discrete a = (auStatus a, fmap hsId (auHeard a), auTarget a, auPlayerVer a, auMixerVer a)
      stale = eNow e >= ePublishedAt e + publishEvery
  when (maybe True (\b -> discrete b /= discrete au) before || stale) $ do
    modify $ \st -> st {ePublished = Just au, ePublishedAt = eNow st, ePlayerVer = playerVer}
    emit (Publish au)
