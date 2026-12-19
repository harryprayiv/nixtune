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
-- the longest fade plus a margin. Each stretch of contiguous sound is a
-- SOURCE with its own gain envelope ("Nixtune.Deck.Fades").
--
-- A cut (a skip, a pause, a seek, a new queue) happens like this:
--
--   1. The source that is playing becomes a TAIL: it keeps playing from
--      its lookahead and fades out. Its sound is the track's own sound,
--      so a skip crossfades.
--   2. Everything MPD sends while the cut is with MPD is discarded:
--      it is the old track, past the part the tail is using.
--   3. MPD answers. MPD cancels its outputs before it answers a skip or
--      a seek (Player::SeekDecoder), so what is still in the pipe at the
--      answer is old; the deck drains it.
--   4. A new source takes what MPD sends from then on, and fades in the
--      moment its first sound reaches the card.
--
-- A TRACK'S NATURAL END is the deck's to crossfade too. MPD's own
-- crossfade weighs the two tracks by sin^2 and cos^2, which leaves each at
-- -6 dB half way and the room 3 dB quieter there, so the deck keeps MPD's
-- at 0 and does it itself: MPD streams the two tracks back to back, the
-- deck learns where the next one begins from MPD's report, and when the
-- room is the crossfade's length from that point it splits the source in
-- two there and plays the end of one under the start of the other.
--
-- THE LAW OF A FADE FOLLOWS ITS CONTEXT ("Nixtune.Deck.Fades"): equal
-- power wherever two sounds overlap, even loudness where one sound goes
-- to or comes from silence. Kissaten mode makes the fade out and the fade
-- in the same length, so a skip in it is a symmetrical crossfade.
--
-- LEVELING (seamless off: a bit-perfect path straight from MPD to the
-- card). The deck cannot touch the samples, so it owns the level only,
-- moving the card in decibels, and runs cuts as they are: MPD's own
-- hard cut.
--
-- THE LEVEL in both modes moves along a motion ("Nixtune.Deck.Level"):
-- the glide chosen on the page in Kissaten mode, promptly otherwise, or
-- over exactly the time a Conductor client gave (nixtune_fade,
-- nixtune_mute, nixtune_unmute). Streaming applies it to the samples;
-- leveling writes it to the card.
--
-- A MUTE keeps the level it left, and an unmute goes back to it, but
-- only while the room is still silent: a level set any other way since
-- (a page, setvol, nixtune_fade) is the level now, and the kept one is
-- forgotten. The kept level is not stored, so a restart while muted
-- forgets it and an unmute then leaves the room silent.
--
-- IN A GROUP OF ROOMS (multiroom) the coordinator says, through the
-- Conductor's nixtune_group, whose the card is and whether the mix goes
-- to the room's stream. MPD's output never changes: it is this deck in
-- every case.
--
--   * The card is the deck's and the stream is off: a room alone, all of
--     the above.
--   * The stream is on: the mix, with every fade and crossfade in it and
--     no level, is written to the room's stream, where the room's
--     Sendspin server reads it, and not to the card. Every room of the
--     group then hears the same fade at the same moment.
--   * The card is the Sendspin player's: the deck leaves it alone, and
--     the room's level, which the player's samples never pass, is moved
--     on the card's control instead, along the same motion.
--   * The card is away: the deck touches neither card nor control.
--
-- A Sendspin player that is let go stops where it is. So before one
-- that is sounding is let go, the coordinator asks for a hush
-- (nixtune_group hush): the control goes down to silence over 'hushMs',
-- and the coordinator is answered when it is there.
--
-- A change is carried out with the output closed. If the card is
-- sounding when it is asked for, the sound is taken down over
-- 'handoverMs' and the card played out and let go first, and the
-- coordinator is answered when the card is free. A card that comes back
-- to the deck starts over the same ramp.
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
  , levelDb
  , moving
  , cardOwner
  , streamOn
  ) where

import Control.Monad (ap, forM_, guard, unless, when)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import Data.Sequence qualified as Seq
import Nixtune.Deck.Curves (sCurve)
import Nixtune.Deck.Fades
import Nixtune.Deck.Level
import Nixtune.Deck.MpdText (PlayState (..), Status (..))
import Nixtune.Deck.Requests (Request (..), Settings (..), settingsLine, verbOf)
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

-- | One sound the room hears, for the pages.
data Voice = Voice
  { vId :: !Int
  , vElapsedMs :: !Int
  , vDurationMs :: !Int
  , vState :: !B.ByteString
  , vFadeMs :: !Int
  , vLeftMs :: !Int
  }

-- | Where the level is applied.
data LevelMode
  = -- | To the samples the deck writes the card.
    InSamples
  | -- | On the card's control: leveling, and streaming while the card is
    -- the Sendspin player's.
    AtControl
  | -- | Nowhere: the deck's mix goes out without a level and the card is
    -- not the room's to set.
    Parked
  deriving stock (Eq, Show)

-- | A straight ramp on everything the deck writes, across a handover of
-- the card: down to nothing before the card is let go, up from nothing
-- when it comes back.
data Ramp = Ramp
  { rampStart :: !Int
  , rampLen :: !Int
  , rampDown :: !Bool
  }
  deriving stock (Eq, Show)

rampGain :: Ramp -> Int -> Double
rampGain r clock =
  let x = max 0 (min 1 (fromIntegral (clock - rampStart r) / fromIntegral (max 1 (rampLen r)))) :: Double
   in if rampDown r then 1 - x else x

rampOver :: Ramp -> Int -> Bool
rampOver r clock = clock >= rampStart r + rampLen r

-- | A cut waiting its turn with MPD: who asked, how it was framed, its
-- commands, and, for a yield's pause, whether MPD was playing and what
-- the room was hearing when the sound was cut, which is where a resume
-- picks up.
data Queued = Queued !Origin !Framing ![B.ByteString] !(Maybe (Bool, Maybe Heard))

qOrigin :: Queued -> Origin
qOrigin (Queued o _ _ _) = o

qYield :: Queued -> Maybe (Bool, Maybe Heard)
qYield (Queued _ _ _ y) = y

-- | The deck's state. Opaque: read it through the functions below.
data Engine = Engine
  { eCfg :: !Config
  , eSettings :: !Settings
  , eTargetPct :: !Int
  , -- | The level the journal was last told of, and who asked for the
    -- level there is now. Every level the room is left at is written
    -- down with who asked for it (see the save in `step`): the owner
    -- came home to a room at 14 of 100, playing so quietly he took it
    -- for silent, and nothing anywhere said when it had got there or
    -- who had put it there (2026-12-18). A plain `level N`, which is
    -- what a page's fader sends, was not journaled at all.
    eLevelSaid :: !Int
  , eLevelBy :: !B.ByteString
  , -- | The level a mute left, to go back to on an unmute.
    eUnmuted :: !(Maybe Int)
  , ePos :: !Double
  , eMotion :: !(Maybe Motion)
  , eWritten :: !(Maybe Double)
  , eMpd :: !(Maybe Status)
  , eLink :: !Bool
  , eBooted :: !Bool
  , ePhase :: !Phase
  , eQueue :: !(Seq Queued)
  , -- | The cut with MPD that is a yield's pause, and whether MPD was
    -- playing when the yield was asked.
    eYield :: !(Maybe (JobId, Bool))
  , -- | The card has been given to something else: the deck does not
    -- open it, whatever MPD is doing, until MPD starts a stream again
    -- or somebody asks for a cut.
    eLent :: !Bool
  , -- | Clients that asked for the card and are answered when it is
    -- free, each with whether MPD was playing.
    eCardWaiters :: ![(ClientId, Bool)]
  , -- | Whose the card is (nixtune_group).
    eCard :: !CardOwner
  , -- | Whether the mix goes to the room's stream and not to the card.
    eStream :: !Bool
  , -- | What the coordinator asked for that is not so yet: it waits for
    -- the output to close.
    eRoutePending :: !(Maybe (CardOwner, Bool))
  , -- | The clients to answer when it is so.
    eRouteWaiters :: ![ClientId]
  , -- | The ramp of a handover under way.
    eRamp :: !(Maybe Ramp)
  , -- | When the coordinator asked for the control to be taken down to
    -- silence ahead of letting the Sendspin player go (nixtune_group
    -- hush), on the wall clock. It lasts until the next nixtune_group.
    eHush :: !(Maybe Int)
  , -- | The clients to answer when the control is silent.
    eHushWaiters :: ![ClientId]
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
  , eVoicesSent :: !(Maybe [(Int, B.ByteString)])
  , eVoicesAt :: !Int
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
          , eLevelSaid = target
          , eLevelBy = "nobody yet: it is the level the deck started with"
          , eUnmuted = Nothing
          , ePos = percentToDb target
          , eMotion = Nothing
          , eWritten = Nothing
          , eMpd = Nothing
          , eLink = False
          , eBooted = False
          , ePhase = Open
          , eQueue = Seq.empty
          , eYield = Nothing
          , eLent = False
          , eCardWaiters = []
          , eCard = CardOurs
          , eStream = False
          , eRoutePending = Nothing
          , eRouteWaiters = []
          , eRamp = Nothing
          , eHush = Nothing
          , eHushWaiters = []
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
          , eVoicesSent = Nothing
          , eVoicesAt = 0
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

-- | The phase of the cut cycle, as the journal names it: open, running
-- (a cut is with MPD) or draining (the pipe is being emptied).
phaseName :: Engine -> B.ByteString
phaseName e = case ePhase e of
  Open -> "open"
  Running {} -> "running"
  Draining _ -> "draining"

-- | Whether a change is under way: a cut with MPD, or a sound still
-- fading out.
cutting :: Engine -> Bool
cutting e = ePhase e /= Open || any falling (M.elems (eSources e))

falling :: Source -> Bool
falling s = case srcEnv s of
  Ramping env -> envelopeFalls env
  _ -> False

-- | Whether the output should be open: something has sound to play, or
-- MPD is streaming and sound is on its way, and there is somewhere for
-- it to go: the card when it is the deck's, or the room's stream. Not
-- while a change of either is waiting for the output to close.
outputWanted :: Engine -> Bool
outputWanted e =
  isStreaming e
    && not (eLent e)
    && isNothing (eRoutePending e)
    && (eStream e || eCard e == CardOurs)
    && ( any (\s -> srcAvail s > 0) (M.elems (eSources e))
          || (eFeedOpen e && mpdPlaying e)
       )

-- | Whose the card is.
cardOwner :: Engine -> CardOwner
cardOwner = eCard

-- | Whether the mix goes to the room's stream.
streamOn :: Engine -> Bool
streamOn = eStream

-- | Where the level is applied now.
levelMode :: Engine -> LevelMode
levelMode e = case cfgMode (eCfg e) of
  Leveling _ -> AtControl
  Streaming _
    | eCard e == CardPlayers -> AtControl
    | eStream e || eCard e == CardAway -> Parked
    | otherwise -> InSamples

-- | Whether the output is open and the mixing loop is to run.
outputOpened :: Engine -> Bool
outputOpened e = eOutput e == Opened

mpdPlaying :: Engine -> Bool
mpdPlaying e = maybe False ((== Playing) . stState) (eMpd e)

-- | How many sources the deck holds.
sourceCount :: Engine -> Int
sourceCount = M.size . eSources

-- | The output clock: frames written to the card since the deck began.
clockFrames :: Engine -> Int
clockFrames = eClock

-- | Where the level is, in dB.
levelDb :: Engine -> Double
levelDb = ePos

-- | Whether the level is on its way somewhere.
moving :: Engine -> Bool
moving = isJust . eMotion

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

framesMs :: Engine -> Int -> Int
framesMs e f = (f * 1000) `div` max 1 (rate e)

fadeOutMs, fadeInMs :: Engine -> Int
fadeOutMs e = if kissaten (eSettings e) then fadeMs (eSettings e) else cfgFadeOut (eCfg e)
fadeInMs e = if kissaten (eSettings e) then fadeMs (eSettings e) else cfgFadeIn (eCfg e)

-- | The crossfade at a track's natural end, in ms; 0 for none.
naturalMs :: Engine -> Int
naturalMs e =
  if kissaten (eSettings e)
    then fadeMs (eSettings e)
    else maybe 0 (* 1000) (cfgCrossfadeOff (eCfg e))

-- | How the level moves: the glide in Kissaten mode, promptly otherwise.
pace :: Engine -> Pace
pace e = if kissaten (eSettings e) then Gliding (glide (eSettings e)) else Promptly

-- | The level's clock, in seconds: the output clock while streaming, so
-- the level moves with what is written to the card; the wall clock while
-- leveling.
levelClock :: Engine -> Double
levelClock e =
  if levelMode e == InSamples
    then fromIntegral (eClock e) / fromIntegral (rate e)
    else fromIntegral (eNow e) / 1000

-- | How much of MPD's stream the deck keeps ahead of the room.
lookaheadFrames :: Engine -> Int
lookaheadFrames e = msFrames e (max (fadeOutMs e) (naturalMs e) + marginMs)

-- | When the engine next needs the clock if no event arrives. Nothing
-- while it needs nothing; the mixing loop does not ask while the card
-- is open, since every block is a step.
nextWake :: Engine -> Maybe Int
nextWake e =
  let soon =
        [eNow e + tickMs | isJust (eMotion e) && levelMode e == AtControl]
          <> [eNow e + tickMs | Just t0 <- [eHush e], eNow e - t0 < hushMs]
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
-- The effects come before the plan is used: a split among them has to be
-- carried out before the plan's frames are taken.
mixBlock :: Int -> Int -> Engine -> ([PlanEntry], Engine, [Effect])
mixBlock n now e0 =
  let (plan, e1, w) = runM (crossfadeAtEnd >> mix n) e0
      (e2, w2) = run (advance now >> housekeep) e1
   in (plan, e2, w [] <> w2)

mix :: Int -> M [PlanEntry]
mix n = do
  e <- get
  let clock = eClock e
      clock' = clock + n
      t1 = fromIntegral clock' / fromIntegral (rate e)
      pos0 = ePos e
      inSamples = levelMode e == InSamples
      -- The level rides the samples only on the deck's own card. On the
      -- room's stream the mix goes out whole, and the level is each
      -- room's own, at its card; it moves on the wall clock then
      -- ('advance').
      (pos1, motion1) = case eMotion e of
        Just m | inSamples -> (levelAt m t1, if motionDone m t1 then Nothing else Just m)
        other -> (pos0, other)
      h0 = maybe 1 (`rampGain` clock) (eRamp e)
      h1 = maybe 1 (`rampGain` clock') (eRamp e)
      m0 = (if inSamples then dbToAmp pos0 else 1) * h0
      m1 = (if inSamples then dbToAmp pos1 else 1) * h1
      fi = msFrames e (fadeInMs e)
      one (sid, s) =
        let s1 = case srcEnv s of
              Poised | srcAvail s > 0 -> s {srcEnv = Ramping (fadeTo (inLaw e sid) 0 1 clock fi)}
              _ -> s
            gain f = case srcEnv s1 of
              Ramping env -> max 0 (min 1 (gainAt env f))
              _ -> 0
            takeN = min n (srcAvail s1)
            entry = PlanEntry sid takeN (gain clock * m0) (gain clock' * m1)
            s2 = s1 {srcAvail = srcAvail s1 - takeN, srcPlayed = srcPlayed s1 + takeN}
         in (entry, (sid, s2))
      results = map one (M.toList (eSources e))
      plan = [p | (p, _) <- results, peFrames p > 0]
      keep (sid, s) = not (spent sid s)
      spent sid s = case srcEnv s of
        Ramping env | envelopeFalls env && envelopeDone env clock' -> True
        _ ->
          (srcEnded s && srcAvail s == 0)
            || (not (isInto sid) && srcAvail s == 0)
      isInto sid = eIntake e == Into sid
      (kept, gone) = foldr (\x (k, g) -> if keep x then (x : k, g) else (k, fst x : g)) ([], []) (map snd results)
  modify $ \st ->
    st
      { eClock = clock'
      , ePos = pos1
      , eMotion = motion1
      , eSources = M.fromList kept
      }
  forM_ gone (emit . Forget)
  -- A handover's ramp that has run out: down, the card is let go once it
  -- has played what it holds, and the change waiting on it is made when
  -- it has closed; up, the sound is whole again.
  forM_ (eRamp e) $ \r -> when (rampOver r clock') $ do
    modify $ \st -> st {eRamp = Nothing}
    when (rampDown r) $ do
      modify $ \st -> st {eOutput = Closing}
      emit CloseOutput
  pure plan

-- | The law a source starting to sound fades in by: a crossfade if
-- another source is sounding, solo if it comes in over silence.
inLaw :: Engine -> SrcId -> Law
inLaw e sid =
  let clock = eClock e
      sounding (sid', s) = sid' /= sid && case srcEnv s of
        Ramping env -> gainAt env clock > 0
        _ -> False
   in if any sounding (M.toList (eSources e)) then Crossfade else Solo

-- | The wall clock. Leveling moves the level here; streaming moves it as
-- each block is mixed, except while the card is closed, when nothing is
-- heard and the level is simply where it was asked to be.
advance :: Int -> M ()
advance now = do
  modify $ \st -> st {eNow = now}
  e <- get
  let snap = when (ePos e /= percentToDb (eTargetPct e) || isJust (eMotion e)) $
        modify $ \st -> st {ePos = percentToDb (eTargetPct st), eMotion = Nothing}
  case levelMode e of
    InSamples -> when (eOutput e /= Opened) snap
    Parked -> snap
    AtControl -> forM_ (eMotion e) $ \m -> do
      let t = levelClock e
          done = motionDone m t
      modify $ \st ->
        st
          { ePos = levelAt m t
          , eMotion = if done then Nothing else Just m
          , eRestSince = if done then now else eRestSince st
          }
      writeLevel
  -- A hush under way moves the control at every tick, and is answered
  -- when the control is silent.
  h <- get
  forM_ (eHush h) $ \t0 -> do
    writeLevel
    when (now - t0 >= hushMs && not (null (eHushWaiters h))) $ do
      modify $ \st -> st {eHushWaiters = []}
      forM_ (eHushWaiters h) $ \c -> emit (Answer c "OK\n")

-- ---------------------------------------------------------------------
-- Events
-- ---------------------------------------------------------------------

take' :: Int -> Event -> M ()
take' now = \case
  PageOpened c -> do
    e <- get
    emit (Send c (settingsLine (eSettings e)))
    emit (Send c (levelLine e))
    when (isStreaming e) $ emit (Send c (voicesLine (voices e)))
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
  ClientYield c -> yield c
  ClientGroup c card stream -> group c card stream
  ClientHush c -> hush c
  ClientGone c -> modify $ \st ->
    st
      { eWaiters = [w | w@(c', _, _) <- eWaiters st, c' /= c]
      , eCardWaiters = [w | w@(c', _) <- eCardWaiters st, c' /= c]
      , eRouteWaiters = filter (/= c) (eRouteWaiters st)
      , eHushWaiters = filter (/= c) (eHushWaiters st)
      , -- A yield's pause stays: MPD must still be paused.
        eQueue = Seq.filter (\q -> qOrigin q /= FromClient c || isJust (qYield q)) (eQueue st)
      }
  Link up -> linked up
  Report st block -> report st block
  Finished job result -> finished job result
  Polled job result -> polled job result
  FeedOpened -> feedOpened
  FeedEnded -> feedEnded
  Drained -> drained
  OutputClosed -> do
    ws <- gets eCardWaiters
    modify $ \st -> st {eOutput = Closed, eCardWaiters = [], eRamp = Nothing}
    unless (null ws) $ journal "yield: the card is free"
    forM_ ws $ \(c, was) -> emit (Answer c (yieldReply was))
    settleRoute

asked :: Origin -> Request -> M ()
asked origin = \case
  Level p -> forgetUnmuted >> levelBy origin >> setTarget Nothing p
  LevelOver p ms -> do
    forgetUnmuted
    levelBy origin
    journal ("level: " <> int p <> " over " <> int ms <> " ms")
    setTarget (Just (timedMs ms)) p
  LevelShaped p ms g -> do
    forgetUnmuted
    levelBy origin
    journal ("level: " <> int p <> " over " <> int ms <> " ms, " <> glideName g)
    setTarget (Just (Shaped g (fromIntegral (max 0 ms) / 1000))) p
  Mute ms -> do
    e <- get
    -- Muting a room that is already silent keeps what an earlier mute
    -- kept, so a second press does not lose the level to come back to.
    when (eTargetPct e > 0) $ modify $ \st -> st {eUnmuted = Just (eTargetPct st)}
    levelBy origin
    journal ("mute: over " <> int ms <> " ms, keeping " <> maybe "nothing" int (if eTargetPct e > 0 then Just (eTargetPct e) else eUnmuted e))
    setTarget (Just (timedMs ms)) 0
  Unmute ms -> do
    e <- get
    forgetUnmuted
    case eUnmuted e of
      Just p | eTargetPct e == 0 -> do
        levelBy origin
        journal ("unmute: to " <> int p <> " over " <> int ms <> " ms")
        setTarget (Just (timedMs ms)) p
      Just _ -> journal "unmute: the level was set since the mute; left as it is"
      Nothing -> journal "unmute: no mute to undo"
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
  SetGlide g -> tune $ \s -> s {glide = g}

tune :: (Settings -> Settings) -> M ()
tune f = do
  e <- get
  let s = f (eSettings e)
  unless (s == eSettings e) $ do
    modify $ \st -> st {eSettings = s, eSaveDue = Just (eNow st + saveAfter)}
    emit (Broadcast (settingsLine s))
    enforceCrossfade

-- | Forget the level a mute kept.
forgetUnmuted :: M ()
forgetUnmuted = modify $ \st -> st {eUnmuted = Nothing}

-- | Remember who asked for the level, for the journal.
levelBy :: Origin -> M ()
levelBy origin = modify $ \st -> st {eLevelBy = who}
  where
    who = case origin of
      FromPage (ConnId n) -> "a page (connection " <> int n <> ")"
      FromClient c -> "an MPD client (" <> B.pack (show c) <> ")"

-- | A pace over so many milliseconds.
timedMs :: Int -> Pace
timedMs ms = Timed (fromIntegral (max 0 ms) / 1000)

int :: Int -> B.ByteString
int = B.pack . show

-- | A new level is asked for: it moves there along the given pace, or
-- the current one, carrying on from any motion it is already in. While
-- streaming with the card closed nothing is heard, and the level is
-- simply put there.
setTarget :: Maybe Pace -> Int -> M ()
setTarget given p = do
  e <- get
  let p' = max 0 (min 100 p)
      goal = percentToDb p'
      silent = case levelMode e of
        InSamples -> eOutput e /= Opened
        Parked -> True
        AtControl -> False
      motion = if silent then Nothing else moveTo (fromMaybe (pace e) given) (eMotion e) (ePos e) (levelClock e) goal
  modify $ \st ->
    st
      { eTargetPct = p'
      , eSaveDue = Just (eNow st + saveAfter)
      , eMixerVer = eMixerVer st + 1
      , eMotion = motion
      , ePos = if silent || isNothing motion then goal else ePos st
      }
  when (levelMode e == AtControl && isNothing motion) writeLevel

-- ---------------------------------------------------------------------
-- A group of rooms
-- ---------------------------------------------------------------------

-- | The coordinator says whose the card is and whether the mix goes to
-- the room's stream. Asking for what is already so is answered at once,
-- which is how the coordinator keeps a deck that restarted in step. A
-- leveling deck carries no sound and has no part in it: MPD's outputs
-- are the coordinator's to switch there, and it is told so.
group :: ClientId -> CardOwner -> Bool -> M ()
group c card stream = do
  e <- get
  let want = (card, stream)
      ok = emit (Answer c "OK\n")
  if not (isStreaming e)
    then refuse (FromClient c) "this deck does not carry the sound"
    else
      if isNothing (eRoutePending e) && want == (eCard e, eStream e)
        then do
          -- Said again, as the coordinator does every few seconds: the
          -- level is written to the control again, so a control that a
          -- restarted player made anew, at full level, is put right.
          -- It also ends a hush that nothing followed: the player was
          -- not let go after all.
          when (card == CardPlayers) $ do
            endHush
            modify $ \st -> st {eWritten = Nothing}
            writeLevel
          ok
        else do
          modify $ \st -> st {eRoutePending = Just want, eRouteWaiters = eRouteWaiters st <> [c]}
          case eOutput e of
            Closed -> settleRoute
            Closing -> pure ()
            Opened
              | eStream e -> do
                  -- The stream has no card to play out: it just stops.
                  modify $ \st -> st {eOutput = Closing}
                  emit CloseOutput
              | isJust (eRamp e) && maybe False rampDown (eRamp e) -> pure ()
              | otherwise -> do
                  journal "group: taking the card's sound down for a handover"
                  modify $ \st -> st {eRamp = Just (Ramp (eClock st) (msFrames st handoverMs) True)}

-- | The coordinator is about to let a sounding Sendspin player go, which
-- stops where it is: the card's control goes down to silence over
-- 'hushMs' first, and the coordinator is answered when it is there. The
-- level the room is set to is kept, and moves as it is asked to
-- meanwhile, unheard. Where the level is not on the control (the card
-- is not the player's, or the deck does not carry the sound) there is
-- nothing to take down and the answer is at once.
hush :: ClientId -> M ()
hush c = do
  e <- get
  let ok = emit (Answer c "OK\n")
      onControl = isStreaming e && levelMode e == AtControl
  case eHush e of
    _ | not onControl || isMute (ePos e) -> do
      when onControl $ modify $ \st -> st {eHush = Just (fromMaybe (eNow st - hushMs) (eHush st))}
      ok
    Just t0 | eNow e - t0 >= hushMs -> ok
    Just _ -> modify $ \st -> st {eHushWaiters = eHushWaiters st <> [c]}
    Nothing -> do
      journal "group: taking the card's control down before the player is let go"
      modify $ \st -> st {eHush = Just (eNow st), eHushWaiters = eHushWaiters st <> [c]}

-- | A hush is over: whoever still waits on it is answered.
endHush :: M ()
endHush = do
  e <- get
  forM_ (eHushWaiters e) $ \c -> emit (Answer c "OK\n")
  modify $ \st -> st {eHush = Nothing, eHushWaiters = []}

-- | The level as the card's control gets it: the room's level, or on
-- its way from there down to silence during a hush, along an S-curve in
-- decibels to the floor and then nothing.
heardDb :: Engine -> Double
heardDb e = case eHush e of
  Nothing -> ePos e
  Just t0
    | isMute (ePos e) || u >= 1 -> muteDb
    | otherwise -> from + (floorDb - from) * sCurve u
    where
      u = fromIntegral (eNow e - t0) / fromIntegral hushMs :: Double
      from = max floorDb (ePos e)

-- | With the output closed, make what the coordinator asked for so, and
-- answer it. The level changes hands with the card: on the player's
-- card it is written to the control before the answer, so the player's
-- first sound is at the room's level; back on the deck's card it is in
-- the samples again and the control is put to 0 dB when the card opens.
settleRoute :: M ()
settleRoute = do
  e <- get
  forM_ (eRoutePending e) $ \(card, stream) -> when (eOutput e == Closed) $ do
    let before = levelMode e
    endHush
    modify $ \st -> st {eCard = card, eStream = stream, eRoutePending = Nothing, eRouteWaiters = []}
    after <- gets levelMode
    when (before /= after) $ do
      -- A motion under way was on the other clock; the level is put
      -- where it was asked to be.
      modify $ \st ->
        st
          { ePos = percentToDb (eTargetPct st)
          , eMotion = Nothing
          , eWritten = Nothing
          , eRestSince = eNow st
          }
      writeLevel
    -- The deck's own card comes back over a short ramp, so sound already
    -- going does not start on a step.
    modify $ \st ->
      st {eRamp = if card == CardOurs && not stream then Just (Ramp (eClock st) (msFrames st handoverMs) False) else Nothing}
    emit (SetOutlet (if stream then ToTheStream else ToTheCard))
    journal ("group: the card is " <> ownerWord card <> ", the stream is " <> (if stream then "on" else "off"))
    forM_ (eRouteWaiters e) $ \c -> emit (Answer c "OK\n")
  where
    ownerWord = \case
      CardOurs -> "the deck's"
      CardPlayers -> "the player's"
      CardAway -> "away"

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
        -- A yield has had its answer already.
        Running job origin _ -> unless (isStreaming e && fmap fst (eYield e) == Just job) $ refuse origin "MPD went away"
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
  -- knob) is adopted, but only while the deck's own level is still.
  unless (isStreaming e) $ forM_ (stVolume st) $ \v ->
    when (v >= 0) $ do
      let quiet = isNothing (eMotion e) && eNow e >= eRestSince e + settleMs && ePhase e == Open
          ours = dbToPercent (ePos e)
      when (eBooted e && quiet && abs (v - ours) > 1) $
        modify $ \y ->
          y
            { eLevelBy = "the card's own control, set from outside the deck"
            , eTargetPct = v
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
      modify $ \st -> st {eQueue = eQueue st |> Queued origin framing ls Nothing}
      when (ePhase e == Open) runNext

-- | Something else wants the card: AirPlay, through its hook or through
-- the multiroom coordinator. A hard cut. Every sound stops where it is,
-- with no fade of any length; the card is dropped, what it still held
-- thrown away; and the client is answered the moment the card is free.
-- None of that waits for MPD. MPD is paused as well. Cuts still waiting
-- their turn are refused, since any of them would start MPD playing
-- again, and the pause puts MPD back to what the room was hearing when
-- the sound stopped, so the resume picks up there.
-- Until MPD starts a stream again or a cut is asked for, the deck leaves
-- the card alone.
--
-- Leveling, the deck has no sound and no card: the yield is MPD's own
-- pause, which is a hard cut and closes the card, and is answered when
-- MPD has.
yield :: ClientId -> M ()
yield c = do
  e <- get
  let was = mpdPlaying e
      -- With a cut already with MPD, what the room hears is about to be
      -- something else, and MPD is paused where that cut leaves it.
      resumeAt = if ePhase e == Open then heard e else Nothing
  abandonQueue "the card was given to something else"
  when (isStreaming e) $ do
    silence
    modify $ \st -> st {eLent = True}
    case eOutput e of
      Closed -> do
        journal "yield: the card was free already"
        emit (Answer c (yieldReply was))
      _ -> do
        journal "yield: hard cut, the card is dropped"
        modify $ \st -> st {eOutput = Closing, eCardWaiters = eCardWaiters st <> [(c, was)]}
        emit DropOutput
  if eLink e
    then do
      modify $ \st -> st {eQueue = Seq.singleton (Queued (FromClient c) Bare ["pause 1"] (Just (was, resumeAt)))}
      when (ePhase e == Open) runNext
    else unless (isStreaming e) $ refuse (FromClient c) "MPD is not connected"

-- | Every sound is gone, now. The source taking MPD's stream goes too if
-- it has taken any, and what MPD sends from here on is discarded until
-- the yield's pause has run and the pipe is drained.
silence :: M ()
silence = do
  e <- get
  let keep sid s = eIntake e == Into sid && srcArrived s == 0
      gone = [sid | (sid, s) <- M.toList (eSources e), not (keep sid s)]
      intakeGone = case eIntake e of
        Into sid -> sid `elem` gone
        _ -> False
  modify $ \st -> st {eSources = foldr M.delete (eSources st) gone}
  forM_ gone (emit . Forget)
  when intakeGone $
    if eLink e
      then modify $ \st -> st {eIntake = Discarding}
      else freshSource

refuse :: Origin -> B.ByteString -> M ()
refuse origin why = case origin of
  FromPage c -> emit (Send c ("err " <> why))
  FromClient c -> emit (Answer c ("ACK [5@0] {} " <> why <> "\n"))

-- | Refuse every cut still waiting. A yield's pause is dropped without
-- a word while streaming: its client was answered when the card came
-- free.
abandonQueue :: B.ByteString -> M ()
abandonQueue why = do
  e <- get
  modify $ \st -> st {eQueue = Seq.empty}
  forM_ (eQueue e) $ \x -> unless (isStreaming e && isJust (qYield x)) $ refuse (qOrigin x) why

-- | Whether MPD is left sounding after commands, or silent: the last of
-- them that decides it wins. A list that decides nothing leaves it as it
-- was, which for a cut is sounding.
leavesSound :: [B.ByteString] -> Bool
leavesSound = foldl after True
  where
    after now l = case B.words l of
      ["pause"] -> False
      ["pause", "1"] -> False
      ["pause", "0"] -> True
      ["stop"] -> False
      ["clear"] -> False
      (v : _)
        | v `elem` ["play", "playid", "next", "previous", "seek", "seekid", "seekcur"] -> True
      _ -> now

-- | Send the first waiting cut to MPD. Streaming: what was playing
-- becomes a tail and fades out from its own lookahead, and what MPD
-- sends meanwhile is discarded.
runNext :: M ()
runNext = do
  e <- get
  case viewl (eQueue e) of
    EmptyL -> pure ()
    Queued origin framing ls yielding :< rest -> do
      -- What the commands mean is decided against what the room hears
      -- now, before the source it hears becomes a tail.
      let tr =
            if isStreaming e && framing /= Listed True
              then translate (maybe (heard e) snd yielding) (fromMaybe emptyStatus' (eMpd e)) ls
              else Translated ls Nothing
          law = if leavesSound (tLines tr) then Crossfade else Solo
          out = msFrames e (fadeOutMs e)
      -- Anything asked for after the card was lent means the deck is
      -- wanted again.
      modify $ \st -> st {eQueue = rest, eLent = eLent st && isJust yielding}
      -- A track playing out after MPD's stream ended (the end of the
      -- queue) is old sound once anything is asked for, and fades too.
      when (isStreaming e) $
        forM_ [sid | (sid, s) <- M.toList (eSources e), srcEnded s, not (falling s), eIntake e /= Into sid] (detach law out)
      -- With MPD streaming, what it sends until it has answered is the
      -- old sound. With nothing streaming there is no old sound, and the
      -- source waiting for sound keeps waiting, so a track started from
      -- silence keeps its first frame.
      when (isStreaming e && eFeedOpen e) $ do
        case eIntake e of
          Into sid -> detach law out sid
          _ -> pure ()
        modify $ \st -> st {eIntake = Discarding}
      e' <- get
      let job = JobId (eNextJob e')
      modify $ \st ->
        st
          { eNextJob = eNextJob st + 1
          , ePhase = Running job origin (eNow st)
          , eYield = maybe (eYield st) (\(was, _) -> Just (job, was)) yielding
          }
      journal ((if isJust yielding then "yield: " else "") <> "cut " <> B.unwords (map verbOf (tLines tr)))
      emit (Run job (DoCut (CutJob (tLines tr) framing (tResume tr))))
  where
    emptyStatus' = Status Stopped Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | Turn a source into a tail: it fades out from where it is, along the
-- law given, over the frames given or what it has left, whichever is
-- shorter.
detach :: Law -> Int -> SrcId -> M ()
detach law out sid = do
  e <- get
  forM_ (M.lookup sid (eSources e)) $ \s -> do
    let clock = eClock e
        g0 = case srcEnv s of
          Ramping env -> max 0 (min 1 (gainAt env clock))
          _ -> 0
        len = min out (srcAvail s)
    if g0 <= 0 || len <= 0 || eOutput e /= Opened
      then do
        modify $ \st -> st {eSources = M.delete sid (eSources st)}
        emit (Forget sid)
      else
        modify $ \st ->
          st {eSources = M.insert sid s {srcEnv = Ramping (fadeTo law g0 0 clock len), srcEnded = True} (eSources st)}

-- | A track's natural end. When the source taking MPD's stream holds the
-- start of the next song and the room is the crossfade's length from it,
-- the source is split there: the end of the one song stays and fades
-- out, and the next song becomes a new source that fades in under it,
-- both along equal power. The crossfade is shortened to half of either
-- song when one is that short, and to what is left when MPD's report of
-- the new song came late; under 'shortestCrossfadeMs' the songs simply
-- join, as MPD streamed them.
crossfadeAtEnd :: M ()
crossfadeAtEnd = do
  e <- get
  let want = msFrames e (naturalMs e)
  when (isStreaming e && want > 0) $ case eIntake e of
    Into sid
      | Just s <- M.lookup sid (eSources e)
      , Ramping env <- srcEnv s
      , not (envelopeFalls env)
      , Just next <- nextMark s
      , Just this <- markAt s (srcPlayed s)
      , mSongId this /= mSongId next -> do
          let b = mStart next
              k = b - srcPlayed s
              half d = round (d * fromIntegral (rate e) / 2)
              room = minimum ([want] <> maybe [] (pure . half) (mDuration this) <> maybe [] (pure . half) (mDuration next))
          when (k <= room && k >= msFrames e shortestCrossfadeMs && b <= srcArrived s) $
            split sid s env b k
    _ -> pure ()
  where
    -- Marks are newest first, so the nearest one ahead is the last of
    -- those ahead.
    nextMark s = listToMaybe (reverse [m | m <- srcMarks s, mStart m > srcPlayed s])
    markAt s p = listToMaybe [m | m <- srcMarks s, mStart m <= p]

split :: SrcId -> Source -> Envelope -> Int -> Int -> M ()
split sid s env b k = do
  e <- get
  let clock = eClock e
      sid' = SrcId (eNextSrc e)
      g0 = max 0 (min 1 (gainAt env clock))
      (marksB, marksA) = span ((>= b) . mStart) (srcMarks s)
      ending = s {srcAvail = k, srcArrived = b, srcEnded = True, srcMarks = marksA, srcEnv = Ramping (fadeTo Crossfade g0 0 clock k)}
      coming =
        Source
          { srcAvail = srcAvail s - k
          , srcArrived = srcArrived s - b
          , srcPlayed = 0
          , srcEnv = Ramping (fadeTo Crossfade 0 1 clock k)
          , srcEnded = False
          , srcMarks = map (\m -> m {mStart = mStart m - b}) marksB
          }
  modify $ \st ->
    st
      { eNextSrc = eNextSrc st + 1
      , eSources = M.insert sid' coming (M.insert sid ending (eSources st))
      , eIntake = Into sid'
      }
  emit (Split sid sid' k)
  journal ("crossfading into the next track over " <> B.pack (show (framesMs e k)) <> " ms")

finished :: JobId -> Either B.ByteString CutResult -> M ()
finished job result = do
  e <- get
  if eXfadeJob e == Just job
    then modify $ \st -> st {eXfadeJob = Nothing}
    else case ePhase e of
      Running j origin _ | j == job -> do
        let failure = either Just crError result
            yielded = case eYield e of
              Just (j', was) | j' == job -> Just was
              _ -> Nothing
            replyBytes = case (result, yielded) of
              (Right r, Just was) | isNothing (crError r) -> yieldReply was
              _ -> either (\why -> "ACK [5@0] {} " <> why <> "\n") crReply result
        when (isJust yielded) $ modify $ \st -> st {eYield = Nothing}
        forM_ (either (const Nothing) crStatus result) $ \st -> modify $ \x -> x {eMpd = Just st}
        case origin of
          FromPage c -> forM_ failure $ \why -> emit (Send c ("err " <> why))
          FromClient c
            -- A yield was answered when the card came free.
            | isStreaming e && isJust yielded -> pure ()
            | isStreaming e -> modify $ \st -> st {eWaiters = eWaiters st <> [(c, replyBytes, eNow st)]}
            | otherwise -> emit (Answer c replyBytes)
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

-- | A scrub is over when no page holds it. The source taking MPD's
-- stream fades in; a held source that no longer takes it (its stream
-- ended while it was held) was never heard and is dropped.
maybeRelease :: M ()
maybeRelease = do
  e <- get
  when (M.null (eHolders e)) $ do
    let clock = eClock e
        fi = msFrames e (fadeInMs e)
        hushed s = srcEnv s == Hushed
        stale = [sid | (sid, s) <- M.toList (eSources e), hushed s, eIntake e /= Into sid]
        wake (sid, s)
          | hushed s && srcAvail s > 0 && eOutput e == Opened = s {srcEnv = Ramping (fadeTo (inLaw e sid) 0 1 clock fi)}
          | hushed s = s {srcEnv = Poised}
          | otherwise = s
    modify $ \st ->
      st {eSources = M.fromList [(sid, wake (sid, s)) | (sid, s) <- M.toList (eSources st), sid `notElem` stale]}
    forM_ stale (emit . Forget)

-- | MPD opened its output again. If the source taking the stream already
-- has sound, this is a new stream that nobody cut to (MPD reopened the
-- output itself), so the old one fades out under the new one.
feedOpened :: M ()
feedOpened = do
  -- MPD starting a stream is somebody playing music again: whatever had
  -- the card is taken to be done with it.
  modify $ \st -> st {eFeedOpen = True, eLent = False}
  e <- get
  case eIntake e of
    Into sid | Just s <- M.lookup sid (eSources e), srcArrived s > 0 -> do
      journal "MPD opened a new stream"
      detach Crossfade (msFrames e (fadeOutMs e)) sid
      freshSource
      -- What the new stream is playing, so the room's song is known.
      modify $ \st -> st {ePollDue = Just (eNow st)}
    _ -> pure ()

-- | MPD closed its output. At the end of the queue the last of the
-- track plays out; anything else (an output turned off, another client
-- pausing MPD directly) fades out from the lookahead, to silence.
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
          detach Solo (msFrames e (fadeOutMs e)) sid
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
    -- The level has stood still long enough to be kept. That is the
    -- moment it is written down: once for a fader dragged through
    -- thirty values, and always with the value the room was left at.
    when (eTargetPct e /= eLevelSaid e) $ do
      journal ("level: now " <> int (eTargetPct e) <> " of 100, was " <> int (eLevelSaid e) <> ", asked by " <> eLevelBy e)
      modify $ \st -> st {eLevelSaid = eTargetPct e}
    emit (Save (eSettings e) (eTargetPct e))
  when (isStreaming e) $ do
    grant
    output
    settleWaiters
    reportVoices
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
    Running job origin since | eNow e >= since + mpdPatience -> do
      -- A yield has had its answer already.
      unless (isStreaming e && fmap fst (eYield e) == Just job) $ refuse origin "MPD did not answer"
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
    -- A handover's ramp down closes the card itself, when it has run out.
    (Opened, False) | not (maybe False rampDown (eRamp e)) -> do
      modify $ \st -> st {eOutput = Closing}
      emit CloseOutput
    _ -> pure ()

-- | Answer Conductor clients whose cut has run. A cut that leaves MPD
-- playing is answered as soon as the new sound is being taken in, while
-- the crossfade is still under way. A cut that leaves MPD paused or
-- stopped is answered once the fade out is over and the card released,
-- so a client that pauses MPD to use the card itself can open it the
-- moment it has its answer. A yield is not answered here but when the
-- card comes free ('OutputClosed').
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

-- | Write the level to the card's control (in its own half-decibel
-- steps) or to MPD's volume when it has moved far enough to change it:
-- leveling, and streaming while the card is the Sendspin player's.
writeLevel :: M ()
writeLevel = do
  e <- get
  let pos = case cfgMode (eCfg e) of
        Streaming _ -> heardDb e
        Leveling _ -> ePos e
      rounded = if isMute pos then muteDb else fromIntegral (round (pos * 2) :: Int) / 2
  case cfgMode (eCfg e) of
    Streaming _ ->
      when (levelMode e == AtControl && eWritten e /= Just rounded) $ do
        modify $ \st -> st {eWritten = Just rounded}
        emit (SetCard rounded)
    Leveling sink ->
      when (eWritten e /= Just rounded) $ case sink of
        ToCard -> do
          modify $ \st -> st {eWritten = Just rounded}
          emit (SetCard rounded)
        ToMpd -> when (eLink e) $ do
          let job = JobId (eNextJob e)
          modify $ \st -> st {eWritten = Just rounded, eNextJob = eNextJob st + 1}
          emit (Run job (DoVolume (dbToPercent rounded)))

-- | MPD's own crossfade. While the deck streams it does every crossfade
-- itself, so MPD's is held at 0. Leveling, MPD crossfades a track's end
-- by its own law: Kissaten mode's fade, or the host's setting.
enforceCrossfade :: M ()
enforceCrossfade = do
  e <- get
  let s = eSettings e
      wanted
        | isStreaming e = Just 0
        | kissaten s = Just (max 1 ((fadeMs s + 500) `div` 1000))
        | otherwise = cfgCrossfadeOff (eCfg e)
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

-- | The song a source is putting in the room and how far into it, once
-- its first sound has come out of the card.
heardIn :: Engine -> Source -> Maybe HeardSong
heardIn e s = do
  guard (srcPlayed s > latency e)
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

-- | The song the room is hearing: the one the source taking MPD's stream
-- is putting out once its first sound has reached the room. Until then,
-- the newest other source still sounding that is not fading out (the
-- last track playing out after MPD's stream ended, perhaps still coming
-- in), and failing that the loudest one fading out, such as a track
-- going under a new one that has not reached the room yet. Nothing when
-- that is not known (the new source has no word from MPD yet of what it
-- is playing), and the Conductor then reports MPD's own view.
heardSong :: Engine -> Maybe HeardSong
heardSong e = case into of
  Just s | srcPlayed s > latency e -> heardIn e s
  _ -> listToMaybe (mapMaybe (heardIn e . snd) (sortOn fst others))
  where
    into = case eIntake e of
      Into sid -> M.lookup sid (eSources e)
      _ -> Nothing
    others = [(rank sid env, s) | (sid, s) <- M.toList (eSources e), eIntake e /= Into sid, Just env <- [sounding s]]
    sounding s = case srcEnv s of
      Ramping env | srcAvail s > 0, gainAt env (eClock e) > 0 -> Just env
      _ -> Nothing
    -- Not fading out comes first, newest first; then fading out, loudest
    -- first, the older of two equally loud.
    rank (SrcId n) env
      | envelopeFalls env = (1 :: Int, Down (gainAt env (eClock e)), n)
      | otherwise = (0, Down 0, negate n)

heard :: Engine -> Maybe Heard
heard e = (\h -> Heard (hsId h) (hsElapsed h)) <$> heardSong e

-- | Every sound the room hears, oldest first: what song, how far in, and
-- whether it is fading in, fading out or steady, with the fade's length
-- and what is left of it as the room will hear it (a card's buffer after
-- the deck writes it).
voices :: Engine -> [Voice]
voices e = mapMaybe one (M.elems (eSources e))
  where
    clock = eClock e
    ms = framesMs e
    one s = do
      env <- case srcEnv s of
        Ramping env -> Just env
        _ -> Nothing
      guard (gainAt env clock > 0 || envelopeRises env clock)
      h <- heardIn e s
      let (state, fade, left)
            | envelopeRises env clock = ("in", envLength env, envelopeEnd env - clock + latency e)
            | envelopeFalls env = ("out", envLength env, max 0 (envelopeEnd env - clock) + latency e)
            | otherwise = ("on", 0, 0)
      pure
        Voice
          { vId = hsId h
          , vElapsedMs = round (hsElapsed h * 1000)
          , vDurationMs = maybe (-1) (\d -> round (d * 1000)) (hsDuration h)
          , vState = state
          , vFadeMs = ms fade
          , vLeftMs = ms left
          }

voicesLine :: [Voice] -> B.ByteString
voicesLine vs = B.unwords ("voices" : concatMap one vs)
  where
    one v = [int (vId v), int (vElapsedMs v), int (vDurationMs v), vState v, int (vFadeMs v), int (vLeftMs v)]

-- | Tell the pages what the room hears when it changes, and every
-- 'publishEvery' while it hears anything, so their clocks stay true.
reportVoices :: M ()
reportVoices = do
  e <- get
  let vs = voices e
      key = map (\v -> (vId v, vState v)) vs
      changed = eVoicesSent e /= Just key
      due = not (null vs) && eNow e >= eVoicesAt e + publishEvery
  when (changed || due) $ do
    modify $ \st -> st {eVoicesSent = Just key, eVoicesAt = eNow st}
    emit (Broadcast (voicesLine vs))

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
      -- The same song heard from somewhere else in it (a seek, or the
      -- tail giving way to the new source), which the Conductor's
      -- extrapolation from the last publish would not know.
      jumped = case (before, h) of
        (Just b, Just now') | Just was <- auHeard b ->
          abs (hsElapsed was + fromIntegral (eNow e - auAt b) / 1000 - hsElapsed now') > 0.05
        _ -> False
  when (maybe True (\b -> discrete b /= discrete au) before || stale || jumped) $ do
    modify $ \st -> st {ePublished = Just au, ePublishedAt = eNow st, ePlayerVer = playerVer}
    emit (Publish au)
