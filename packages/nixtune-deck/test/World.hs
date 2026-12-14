-- | A pretend room for the engine: an MPD that decodes instantly and
-- writes into a pipe of fixed size, a reader, a worker with delays, a
-- card that plays the engine's plan, and a record of every frame the
-- room heard, labelled with the song, the frame within it, and how many
-- times MPD had been made to jump when it wrote that frame.
--
-- The rate is small (4800 frames a second, 48 a block) so a session of
-- minutes runs in moments; nothing in the engine depends on the rate.
module World
  ( World (..)
  , Mpd (..)
  , Span (..)
  , Heard' (..)
  , Block (..)
  , Setup (..)
  , defaultSetup
  , start
  , tick
  , ticks
  , page
  , pageCut
  , client
  , deliver
  , blocks
  , rate
  , latencyFrames
  , pipeCap
  , leftoverMost
  , songFrames
  , truthAt
  ) where

import Data.ByteString.Char8 qualified as B
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import Data.Sequence qualified as Seq
import Nixtune.Deck.Engine
import Nixtune.Deck.Level (dbToAmp)
import Nixtune.Deck.MpdText (PlayState (..), Status (..), readSeconds)
import Nixtune.Deck.Requests (Request (..), Settings (..), defaultSettings, readInt)

rate :: Int
rate = 4800

-- | The card's buffer: 150 ms.
latencyFrames :: Int
latencyFrames = 720

-- | The pipe from MPD, about 21 ms.
pipeCap :: Int
pipeCap = 100

-- | Old sound left in MPD's stdio buffer after a jump, at most.
leftoverMost :: Int
leftoverMost = 25

blockFrames :: Int
blockFrames = 48

-- | A stretch of frames from one song, written in one generation.
data Span = Span
  { spanSong :: !Int
  , spanStart :: !Int
  , spanCount :: !Int
  , spanGen :: !Int
  }
  deriving stock (Eq, Show)

data Mpd = Mpd
  { mState :: PlayState
  , -- | Index in the queue of the song being written.
    mIndex :: Int
  , -- | Frames of it written.
    mPos :: Int
  , mGen :: Int
  , -- | (song id, length in frames)
    mQueue :: [(Int, Int)]
  , mFeedOpen :: Bool
  , mLeftover :: [Span]
  , mExecuted :: [B.ByteString]
  }
  deriving stock (Show)

data Heard' = Heard' Int Double
  deriving stock (Eq, Show)

-- | One block the card played: each source's amplitudes and frames.
data Block = Block
  { bTime :: Int
  , bEntries :: [(SrcId, Double, Double, [Span])]
  , bHeard :: Maybe Audible
  , -- | What the room really hears at the end of this block: the song
    -- and seconds into it, from the source taking MPD's stream.
    bTruth :: Maybe (Int, Double)
  , -- | The level's own factor at the start and end of the block, which
    -- every amplitude in it includes.
    bLevel :: (Double, Double)
  }
  deriving stock (Show)

data Setup = Setup
  { suSettings :: Settings
  , suFadeOut :: Int
  , suFadeIn :: Int
  , -- | Milliseconds MPD takes to answer a cut, cycled through.
    suLatencies :: [Int]
  , -- | Leftover frames after each jump, cycled through.
    suLeftovers :: [Int]
  , -- | Songs as (id, seconds).
    suSongs :: [(Int, Double)]
  , suTarget :: Int
  , -- | MPD answers nothing at all.
    suSilentMpd :: Bool
  , -- | The crossfade at a track's end outside Kissaten mode, seconds.
    suCrossfadeOff :: Maybe Int
  }

defaultSetup :: Setup
defaultSetup =
  Setup
    { suSettings = defaultSettings
    , suFadeOut = 320
    , suFadeIn = 900
    , suLatencies = [12]
    , suLeftovers = [10]
    , suSongs = [(i, 30) | i <- [1 .. 12]]
    , suTarget = 100
    , suSilentMpd = False
    , suCrossfadeOff = Just 0
    }

songFrames :: Double -> Int
songFrames s = round (s * fromIntegral rate)

data World = World
  { wTime :: Int
  , wEngine :: Engine
  , wMpd :: Mpd
  , wPipe :: Seq Span
  , wGrant :: Grant
  , wDrainWanted :: Int
  , wDrainDone :: Int
  , wFeedReported :: Bool
  , wBuffers :: M.Map SrcId (Seq Span)
  , wPlayed :: M.Map SrcId (Seq Span)
  , wJobs :: [(Int, JobId, Work)]
  , wEvents :: [(Int, Event)]
  , wOutput :: Bool
  , -- | How many times the card was dropped.
    wDrops :: Int
  , wBlocks :: [Block]
  , wAudible :: Maybe Audible
  , wSent :: [(ConnId, B.ByteString)]
  , wAnswers :: [(ClientId, B.ByteString)]
  , wCutsRun :: [[B.ByteString]]
  , wLatencies :: [Int]
  , wLeftovers :: [Int]
  , wSilent :: Bool
  , -- | Every split the engine asked for: the source, the new one, and
    -- the frames the first kept.
    wSplits :: [(SrcId, SrcId, Int)]
  , -- | Every crossfade length MPD was asked for.
    wXfades :: [Int]
  , -- | Where the mix is written, and every change of it with its time.
    wOutlet :: Outlet
  , wOutlets :: [(Int, Outlet)]
  , -- | Every level written to the card's control, with its time.
    wCardLevels :: [(Int, Double)]
  }

start :: Setup -> World
start su =
  let cfg = Config (Streaming (StreamFormat rate 8 latencyFrames)) (suFadeOut su) (suFadeIn su) (suCrossfadeOff su)
      (e, fx) = new cfg (suSettings su) (suTarget su) 0
      mpd =
        Mpd
          { mState = Stopped
          , mIndex = 0
          , mPos = 0
          , mGen = 0
          , mQueue = [(i, songFrames s) | (i, s) <- suSongs su]
          , mFeedOpen = False
          , mLeftover = []
          , mExecuted = []
          }
      w0 =
        World
          { wTime = 0
          , wEngine = e
          , wMpd = mpd
          , wPipe = Seq.empty
          , wGrant = Bytes 0
          , wDrainWanted = 0
          , wDrainDone = 0
          , wFeedReported = True
          , wBuffers = M.empty
          , wPlayed = M.empty
          , wJobs = []
          , wEvents = []
          , wOutput = False
          , wDrops = 0
          , wBlocks = []
          , wAudible = Nothing
          , wSent = []
          , wAnswers = []
          , wCutsRun = []
          , wLatencies = cycle (suLatencies su)
          , wLeftovers = cycle (suLeftovers su)
          , wSilent = suSilentMpd su
          , wSplits = []
          , wXfades = []
          , wOutlet = ToTheCard
          , wOutlets = []
          , wCardLevels = []
          }
   in report 1 (deliver (PageOpened (ConnId 1)) (deliver (Link True) (effects fx w0)))

blocks :: World -> [Block]
blocks = reverse . wBlocks

-- ---------------------------------------------------------------------
-- Driving
-- ---------------------------------------------------------------------

-- | A page asks for something.
page :: Request -> World -> World
page r w = deliver (Asked (FromPage (ConnId 1)) r) w

pageCut :: [B.ByteString] -> World -> World
pageCut ls = page (Cut ls)

-- | A Conductor client sends a cut.
client :: Int -> [B.ByteString] -> World -> World
client c ls = deliver (ClientCut (ClientId c) Bare ls)

deliver :: Event -> World -> World
deliver ev w = applyStep (wTime w) (Just ev) w

ticks :: Int -> World -> World
ticks n w = iterate tick w !! max 0 n

-- | Ten milliseconds.
tick :: World -> World
tick w0 =
  let now = wTime w0 + 10
      w1 = w0 {wTime = now}
      (due, later) = span ((<= now) . fst) (sortOn fst (wEvents w1))
      w2 = foldl (\w (_, ev) -> applyStep now (Just ev) w) w1 {wEvents = later} due
      w3 = runJobs now w2
      w4 = reader now w3
      w5 = applyStep now Nothing w4
   in if outputOpened (wEngine w5) then mixOnce now w5 else w5

applyStep :: Int -> Maybe Event -> World -> World
applyStep now ev w =
  let (e', fx) = step now ev (wEngine w)
   in effects fx w {wEngine = e'}

effects :: [Effect] -> World -> World
effects fx w0 = foldl one w0 fx
  where
    one w = \case
      Send c l -> w {wSent = wSent w <> [(c, l)]}
      Broadcast l -> w {wSent = wSent w <> [(ConnId 0, l)]}
      Answer c b -> w {wAnswers = wAnswers w <> [(c, b)]}
      Run j work ->
        let (lat, rest) = case wLatencies w of
              (l : ls) -> (l, ls)
              [] -> (10, [])
            delay = case work of
              DoCut _ -> lat
              _ -> 2
         in if wSilent w then w else w {wJobs = wJobs w <> [(wTime w + delay, j, work)], wLatencies = rest}
      Save _ _ -> w
      SetGrant g -> w {wGrant = g}
      Drain -> w {wDrainWanted = wDrainWanted w + 1}
      Forget sid -> w {wBuffers = M.delete sid (wBuffers w)}
      Split from to k ->
        let (front, back) = takePipe k (M.findWithDefault Seq.empty from (wBuffers w))
         in w {wBuffers = M.insert to back (M.insert from (Seq.fromList front) (wBuffers w)), wSplits = wSplits w <> [(from, to, k)]}
      SetOutlet o -> w {wOutlet = o, wOutlets = wOutlets w <> [(wTime w, o)]}
      OpenOutput -> w {wOutput = True}
      -- A card plays out its buffer first; the room's stream has none.
      CloseOutput ->
        let wait = if wOutlet w == ToTheCard then 150 else 0
         in w {wOutput = False, wEvents = wEvents w <> [(wTime w + wait, OutputClosed)]}
      -- Killed, not played out: free in the time a process takes to die.
      DropOutput -> w {wOutput = False, wDrops = wDrops w + 1, wEvents = wEvents w <> [(wTime w + 10, OutputClosed)]}
      SetCard d -> w {wCardLevels = wCardLevels w <> [(wTime w, d)]}
      Publish au -> w {wAudible = Just au}
      Journal _ -> w

-- ---------------------------------------------------------------------
-- MPD
-- ---------------------------------------------------------------------

status :: Mpd -> Status
status m =
  let cur = drop (mIndex m) (mQueue m)
   in case (mState m, cur) of
        (Stopped, _) -> Status Stopped Nothing Nothing Nothing Nothing Nothing (Just 0) Nothing
        (_, (sid, len) : rest) ->
          Status
            (mState m)
            (Just sid)
            (Just (mIndex m))
            (Just (fromIntegral (mPos m) / fromIntegral rate))
            (Just (fromIntegral len / fromIntegral rate))
            (fst <$> safeHead rest)
            (Just 0)
            Nothing
        _ -> Status Stopped Nothing Nothing Nothing Nothing Nothing (Just 0) Nothing

safeHead :: [a] -> Maybe a
safeHead (x : _) = Just x
safeHead [] = Nothing

-- | The watcher: MPD's status, read and handed over at once, in order
-- with the sound, as the real watcher's reply is queued with the chunks.
report :: Int -> World -> World
report _ w =
  let st = status (wMpd w)
   in deliver (Report st (Just (B.pack ("file: song" <> show (fromMaybe 0 (stSongId st)) <> "\n")))) w

runJobs :: Int -> World -> World
runJobs now w =
  let (due, later) = span (\(t, _, _) -> t <= now) (sortOn (\(t, _, _) -> t) (wJobs w))
   in foldl job w {wJobs = later} due
  where
    job w' (_, j, work) = case work of
      DoCut cj ->
        let before = wMpd w'
            m1 = foldl command before (cjLines cj)
            jumped = mGen m1 /= mGen before
            st1 = status m1
            m2 = case (cjResume cj, mState m1) of
              (Just (sid, at), Paused) -> seekTo sid at m1
              _ -> m1
            wLeft = w' {wMpd = m2 {mExecuted = mExecuted m2 <> cjLines cj}, wCutsRun = wCutsRun w' <> [cjLines cj]}
            -- Only a jump made while MPD's output is open and writing
            -- can leave old sound in its stdio buffer.
            w2 = feedChanges before m2 (if jumped && mState before == Playing then leftover wLeft else wLeft)
         in report 1 (deliver (Finished j (Right (CutResult "OK\n" Nothing (Just st1)))) w2)
      DoPoll -> deliver (Polled j (Right (status (wMpd w')))) w'
      DoCrossfade x -> deliver (Finished j (Right (CutResult "OK\n" Nothing Nothing))) w' {wXfades = wXfades w' <> [x]}
      DoVolume _ -> w'

-- | After a jump, a little of the old stream is still in MPD's stdio
-- buffer and is written before the new sound.
leftover :: World -> World
leftover w = case wLeftovers w of
  (n : rest) -> w {wLeftovers = rest, wMpd = (wMpd w) {mLeftover = takeOld n (wMpd w)}}
  [] -> w
  where
    -- The leftover is old: generation of before the jump.
    takeOld n m = [Span 0 0 n (mGen m - 1) | n > 0]

feedChanges :: Mpd -> Mpd -> World -> World
feedChanges before after w
  | mState before /= Playing && mState after == Playing =
      -- The reader says a feed has started before any of its sound.
      deliver FeedOpened w {wMpd = after {mFeedOpen = True}, wFeedReported = False}
  | mState before == Playing && mState after /= Playing = w {wMpd = after {mFeedOpen = False}}
  | otherwise = w

command :: Mpd -> B.ByteString -> Mpd
command m l = case B.words l of
  ["next"] -> jump (mIndex m + 1) 0
  ["previous"] -> jump (max 0 (mIndex m - 1)) 0
  ["play"] -> if mState m == Stopped then jumpTo (mIndex m) 0 Playing else m {mState = Playing}
  ["play", n] | Just i <- readInt n -> jumpTo i 0 Playing
  ["playid", n] | Just i <- readInt n -> jumpTo (indexOf i) 0 Playing
  ["pause"] -> m {mState = if mState m == Playing then Paused else if mState m == Paused then Playing else Stopped}
  ["pause", "1"] -> if mState m == Playing then m {mState = Paused} else m
  ["pause", "0"] -> if mState m == Paused then m {mState = Playing} else m
  ["stop"] -> m {mState = Stopped, mPos = 0, mGen = mGen m + 1}
  ["seekcur", t] | Just s <- readSeconds t -> jump (mIndex m) (songFrames s)
  ["seekid", i, t] | Just n <- readInt i, Just s <- readSeconds t -> jump (indexOf n) (songFrames s)
  ["clear"] -> m {mState = Stopped, mQueue = [], mIndex = 0, mPos = 0, mGen = mGen m + 1}
  _ -> m
  where
    indexOf i = length (takeWhile ((/= i) . fst) (mQueue m))
    jump i pos = jumpTo i pos (mState m)
    jumpTo i pos st
      | i >= length (mQueue m) = m {mState = Stopped, mIndex = 0, mPos = 0, mGen = mGen m + 1}
      -- A seek past a song's end goes on to the next song, as MPD's
      -- decoder does when it reaches the end at once.
      | pos >= maybe 0 snd (listToMaybe (drop i (mQueue m))) = jumpTo (i + 1) 0 st
      | otherwise = m {mIndex = i, mPos = pos, mGen = mGen m + 1, mState = if st == Stopped then Playing else st}

seekTo :: Int -> Double -> Mpd -> Mpd
seekTo sid at m =
  let i = length (takeWhile ((/= sid) . fst) (mQueue m))
   in if i >= length (mQueue m) then m else m {mIndex = i, mPos = songFrames at, mGen = mGen m + 1}

-- | MPD writes n frames of its stream: the leftover first, then songs.
write :: Int -> Mpd -> ([Span], Mpd)
write n m0
  | n <= 0 = ([], m0)
  | not (null (mLeftover m0)) =
      let (taken, m1) = takeLeft n m0
          (more, m2) = write (n - sum (map spanCount taken)) m1
       in (taken <> more, m2)
  | mState m0 /= Playing = ([], m0)
  | otherwise = case drop (mIndex m0) (mQueue m0) of
      [] -> ([], m0 {mState = Stopped, mFeedOpen = False})
      (sid, len) : _ ->
        let k = min n (len - mPos m0)
         in if k <= 0
              then
                if mIndex m0 + 1 < length (mQueue m0)
                  then write n m0 {mIndex = mIndex m0 + 1, mPos = 0}
                  else ([], m0 {mState = Stopped, mFeedOpen = False, mIndex = 0, mPos = 0})
              else
                let (more, m1) = write (n - k) m0 {mPos = mPos m0 + k}
                 in (Span sid (mPos m0) k (mGen m0) : more, m1)
  where
    takeLeft k m = case mLeftover m of
      (r : rest)
        | spanCount r <= k -> ([r], m {mLeftover = rest})
        | otherwise -> ([r {spanCount = k}], m {mLeftover = r {spanCount = spanCount r - k} : rest})
      [] -> ([], m)

-- ---------------------------------------------------------------------
-- The reader
-- ---------------------------------------------------------------------

pipeFrames :: Seq Span -> Int
pipeFrames = sum . fmap spanCount

-- | MPD keeps the pipe full while it plays.
refill :: World -> World
refill w
  | not (mFeedOpen (wMpd w)) && null (mLeftover (wMpd w)) = w
  | otherwise =
      let room = pipeCap - pipeFrames (wPipe w)
          before = wMpd w
          (runs, m) = write room before
          w' = w {wPipe = foldl (|>) (wPipe w) runs, wMpd = m}
          crossed = mIndex m /= mIndex before && mState m == Playing
       in if crossed then report 1 w' else if mState before == Playing && mState m == Stopped then report 1 w' else w'

takePipe :: Int -> Seq Span -> ([Span], Seq Span)
takePipe n q
  | n <= 0 = ([], q)
  | otherwise = case viewl q of
      EmptyL -> ([], q)
      r :< rest
        | spanCount r <= n -> let (more, q') = takePipe (n - spanCount r) rest in (r : more, q')
        | otherwise -> ([r {spanCount = n}], r {spanStart = spanStart r + n, spanCount = spanCount r - n} Seq.<| rest)

reader :: Int -> World -> World
reader _ w0
  | wDrainWanted w0 > wDrainDone w0 =
      let w1 = (refill w0) {wPipe = Seq.empty, wDrainDone = wDrainWanted w0}
          w2 = applyStep (wTime w1) (Just Drained) w1
       in ended (refill w2)
  | otherwise =
      let w1 = refill w0
          allowed = case wGrant w1 of
            Bytes b -> min (b `div` 8) (20 * blockFrames)
            Paced -> blockFrames
       in ended (pull allowed w1)
  where
    pull 0 w = w
    pull n w =
      let (runs, rest) = takePipe n (wPipe w)
          got = sum (map spanCount runs)
       in if got == 0
            then w
            else
              let w1 = w {wPipe = rest, wGrant = case wGrant w of Bytes b -> Bytes (max 0 (b - got * 8)); Paced -> Paced}
                  (dest, e') = intake got (wEngine w1)
                  w2 = w1 {wEngine = e', wBuffers = maybe (wBuffers w1) (\sid -> M.insertWith (flip (<>)) sid (Seq.fromList runs) (wBuffers w1)) dest}
               in pull (n - got) (refill w2)
    ended w
      | not (mFeedOpen (wMpd w)) && Seq.null (wPipe w) && null (mLeftover (wMpd w)) && not (wFeedReported w) =
          applyStep (wTime w) (Just FeedEnded) w {wFeedReported = True}
      | otherwise = w

-- ---------------------------------------------------------------------
-- The card
-- ---------------------------------------------------------------------

mixOnce :: Int -> World -> World
mixOnce now w =
  let level0 = dbToAmp (levelDb (wEngine w))
      (plan, e', fx) = mixBlock blockFrames now (wEngine w)
      level1 = dbToAmp (levelDb e')
      w1 = effects fx w {wEngine = e'}
      (entries, w2) = foldl takeEntry ([], w1) plan
      truth = truthOf w2 (level0, level1) (reverse entries)
   in w2 {wBlocks = Block now (reverse entries) (wAudible w2) truth (level0, level1) : wBlocks w2}
  where
    takeEntry (acc, w') p =
      let q = M.findWithDefault Seq.empty (peSource p) (wBuffers w')
          (runs, rest) = takePipe (peFrames p) q
          played = M.insertWith (flip (<>)) (peSource p) (Seq.fromList runs) (wPlayed w')
       in ((peSource p, peFrom p, peTo p, runs) : acc, w' {wBuffers = M.insert (peSource p) rest (wBuffers w'), wPlayed = played})

-- | What the room hears at the end of the block, once a card's buffer
-- of it has played: the newest source, when its own gain is not falling
-- (it is the one taking MPD's stream; silent or not, since a scrub's held
-- source is what the room is on), or failing that the loudest one
-- sounding. The song and second are a card's buffer back from the end of
-- what that source has played. Nothing at no level at all, and nothing
-- when the newest source is silent and an older one is not.
truthOf :: World -> (Double, Double) -> [(SrcId, Double, Double, [Span])] -> Maybe (Int, Double)
truthOf w (l0, l1) entries
  -- At no level at all the room hears nothing, and which source is
  -- fading cannot be told from what is played.
  | l1 <= 0 = Nothing
  -- A silent newest source beside an audible older one: a held scrub, or
  -- a held source whose stream has ended, under a track still fading
  -- out. Either can be called what the room is on; neither is judged.
  | silentNewest && not (null loudest) = Nothing
  | otherwise = case taking of
      (t : _) -> Just t
      [] -> listToMaybe [t | (_, t) <- sortOn (Down . fst) loudest]
  where
    silentNewest = case newestFirst of
      ((_, a0, a1, _) : _) -> a0 == 0 && a1 == 0
      [] -> False
    own a l = if l > 0 then a / l else a
    heardOf sid =
      let runs = toList (M.findWithDefault Seq.empty sid (wPlayed w))
       in if sum (map spanCount runs) > latencyFrames then truthAt runs else Nothing
    newestFirst = sortOn (\(sid, _, _, _) -> Down sid) entries
    taking = [t | (sid, a0, a1, _) <- take 1 newestFirst, own a1 l1 >= own a0 l0 - 1.0e-9, Just t <- [heardOf sid]]
    loudest = [(own a1 l1, t) | (sid, _, a1, _) <- entries, a1 > 0, Just t <- [heardOf sid]]

-- | The song and seconds at a card's buffer before the end of what was
-- played.
truthAt :: [Span] -> Maybe (Int, Double)
truthAt runs = go latencyFrames (reverse runs)
  where
    go back (r : rest)
      | spanCount r > back = Just (spanSong r, fromIntegral (spanStart r + spanCount r - back) / fromIntegral rate)
      | otherwise = go (back - spanCount r) rest
    go _ [] = Nothing