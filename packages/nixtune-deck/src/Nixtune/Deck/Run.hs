-- | The deck's process: the command line, the threads, and the loop that
-- steps the engine, carries out its effects and, while the card is open,
-- mixes one block at a time.
--
-- The loop is the engine's only owner. Every other thread (the pages,
-- the Conductor, the MPD worker and watcher, the feed reader) talks to
-- it through one queue. While the card is open, writing each block to
-- aplay is what paces the loop, so the engine's clock is the card's
-- clock; while it is closed, the loop sleeps until the next event or the
-- engine's next deadline.
module Nixtune.Deck.Run
  ( main
  , Options (..)
  , StreamOptions (..)
  , GroupOptions (..)
  , PlaylistOptions (..)
  , parseOptions
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Data.IORef
import Data.List (partition)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word32)
import GHC.Clock (getMonotonicTimeNSec)
import Nixtune.Deck.Card qualified as Card
import Nixtune.Deck.Engine
import Nixtune.Deck.Feed
import Nixtune.Deck.Conductor
import Nixtune.Deck.Mixer
import Nixtune.Deck.MpdLink
import Nixtune.Deck.Pages
import Nixtune.Deck.Lines (closeConn)
import Nixtune.Deck.MpdText (Status (..))
import Nixtune.Deck.Playlists (Ack (..), ResumeMode (..), readAck, readResumeMode)
import Nixtune.Deck.PlaylistsRun (Prepared (..), RoomAsk (..), movePlaylists, needsPreparing, newShared, prepare, spawnBookmarker, startShared)
import Nixtune.Deck.Requests (Request (..), Settings)
import Nixtune.Deck.ScrobbleRun (scrobbleMain)
import Nixtune.Deck.Level (isMute)
import Nixtune.Deck.LyricsRun (lyricsMain)
import Nixtune.Deck.Store qualified as Store
import Nixtune.Deck.StreamOut
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------
-- The command line
-- ---------------------------------------------------------------------

-- | The command line of @nixtune-deck run@.
data Options = Options
  { -- | Where the pages' side door listens.
    optPages :: Addr
  , -- | Where the Conductor listens: the MPD port clients use.
    optConductor :: Addr
  , -- | Where the Conductor's second door listens, for clients that want
    -- what the room is hearing: the room's port. Absent, no such door.
    optRoom :: Maybe Addr
  , -- | Where MPD itself listens.
    optMpd :: Addr
  , -- | Where the settings and the level are kept.
    optStateDir :: FilePath
  , -- | The fade out outside Kissaten mode, in ms.
    optFadeOut :: Int
  , -- | The fade in outside Kissaten mode, in ms.
    optFadeIn :: Int
  , -- | The crossfade at a track's end outside Kissaten mode, in seconds.
    optCrossfadeOff :: Maybe Int
  , -- | Present when the deck carries the samples.
    optStream :: Maybe StreamOptions
  , -- | The card's control, when it has one.
    optControl :: Maybe Card.Control
  , -- | Present on a room that can play in a group (multiroom).
    optGroup :: Maybe GroupOptions
  , -- | Present when saved playlists are kept on the library's index.
    optPlaylists :: Maybe PlaylistOptions
  }

-- | The command line's part for saved playlists kept on the library's
-- index and not on this room's MPD.
data PlaylistOptions = PlaylistOptions
  { -- | The index.
    poIndex :: Addr
  , -- | This room's name, written into the bookmarks it leaves.
    poRoom :: String
  , -- | What a plain play does with a queue just made from a playlist.
    poResume :: ResumeMode
  }

-- | The command line's part for a room in a group of rooms.
data GroupOptions = GroupOptions
  { -- | The room's stream: the named pipe the room's Sendspin server
    -- reads.
    goStream :: FilePath
  , -- | The stream's rate: the deck's own, or a half or a quarter of it.
    goRate :: Int
  , -- | The stream's sample format.
    goSample :: Sample
  , -- | The control the room's level is written to while the card is the
    -- Sendspin player's: the card's own, or the one the player's ALSA
    -- device adds on a card that has none.
    goControl :: Maybe Card.Control
  }

-- | The command line's part for carrying the samples.
data StreamOptions = StreamOptions
  { -- | The socket MPD's pipe output hands its pipe over on.
    soFeed :: FilePath
  , -- | Frames a second.
    soRate :: Int
  , -- | Channels.
    soChannels :: Int
  , -- | The card's sample format.
    soSample :: Sample
  , -- | The ALSA device.
    soDevice :: String
  , -- | aplay.
    soAplay :: FilePath
  , -- | The card's buffer, in ms.
    soBufferMs :: Int
  }

usage :: String
usage =
  unlines
    [ "nixtune-deck run --pages HOST:PORT --conductor HOST:PORT --mpd HOST:PORT --state-dir DIR"
    , "                 --fade-out-ms N --fade-in-ms N [--crossfade-off N]"
    , "                 [--feed PATH --rate N --channels N --sample s32|s16 --device ALSA-DEVICE"
    , "                  --aplay PATH --buffer-ms N]"
    , "                 [--amixer PATH --card ALSA-ID --control NAME]"
    , "                 [--group-stream PATH --group-rate N --group-sample s32|s16"
    , "                  [--group-amixer PATH --group-card ALSA-ID --group-control NAME]]"
    , "                 [--playlists HOST:PORT [--playlists-room NAME]"
    , "                  [--playlists-resume position|track|off]]"
    , ""
    , "  With --feed the deck streams: MPD's pipe output feeds it and it writes the card."
    , "  Without it the deck levels: the card's control (with --amixer) or MPD's volume."
    , "  With --group-stream the room can play in a group: the multiroom coordinator asks"
    , "  for the card and the stream with nixtune_group, the mix goes to the stream while"
    , "  the room feeds a group, and the level goes to the group control while the card"
    , "  is the Sendspin player's. --group-rate is the deck's --rate or a half or a quarter"
    , "  of it; the mix is brought down to it."
    , ""
    , "  With --room HOST:PORT the Conductor listens there too, for clients that want"
    , "  what the room is hearing (Home Assistant, Music Assistant): this machine's MPD,"
    , "  or the Conductor of the room this one follows, which the multiroom coordinator"
    , "  names with nixtune_follow. The level is this room's own at that door always."
    , ""
    , "  With --playlists HOST:PORT saved playlists are kept on the library's index there"
    , "  (services.nixtune-index) and not on this room's MPD, so every room has the same"
    , "  ones. A plain play on a queue just loaded from a playlist starts where that"
    , "  playlist was left, in whichever room: at the moment (position, the default), at"
    , "  the start of the track (track), or always at the top (off)."
    , ""
    , "nixtune-deck playlists-to-index --mpd HOST:PORT --index HOST:PORT --room NAME [--apply]"
    , "  Copy the playlists this room's own MPD keeps to the index. Nothing on the room is"
    , "  changed. Without --apply nothing is written and what would be done is printed."
    , ""
    , "nixtune-deck feed --socket PATH"
    , "  What MPD's pipe output runs: hands its standard input to the deck."
    , ""
    , "nixtune-deck yield --conductor HOST:PORT"
    , "  Ask the deck for the card, for something else that wants it (AirPlay)."
    , "  MPD is paused and the sound cut at once, without a fade. Returns when"
    , "  the card is free and prints playing or silent: whether MPD was playing."
    ]

-- | Read the command line after @run@.
parseOptions :: [String] -> Either String Options
parseOptions ws = do
  kv <- pairsOf ws
  let get k = lookup k kv
      need k = maybe (Left ("missing --" <> k)) Right (get k)
      num k = need k >>= \v -> maybe (Left ("--" <> k <> " is not a number: " <> v)) Right (readMaybe v)
      addr k = need k >>= parseAddr k
  pages <- addr "pages"
  conductor <- addr "conductor"
  room <- maybe (Right Nothing) (fmap Just . parseAddr "room") (get "room")
  mpd <- addr "mpd"
  dir <- need "state-dir"
  fo <- num "fade-out-ms"
  fi <- num "fade-in-ms"
  xf <- maybe (Right Nothing) (\_ -> Just <$> num "crossfade-off") (get "crossfade-off")
  stream <- case get "feed" of
    Nothing -> Right Nothing
    Just feed -> do
      r <- num "rate"
      c <- num "channels"
      smp <- need "sample" >>= \case
        "s32" -> Right S32
        "s16" -> Right S16
        v -> Left ("--sample is s32 or s16, not " <> v)
      dev <- need "device"
      ap <- need "aplay"
      b <- num "buffer-ms"
      Right (Just (StreamOptions feed r c smp dev ap b))
  control <- case get "amixer" of
    Nothing -> Right Nothing
    Just am -> Just <$> (Card.Control am <$> need "card" <*> need "control")
  grp <- case get "group-stream" of
    Nothing -> Right Nothing
    Just path -> do
      gr <- num "group-rate"
      smp <- need "group-sample" >>= \case
        "s32" -> Right S32
        "s16" -> Right S16
        v -> Left ("--group-sample is s32 or s16, not " <> v)
      ctl <- case get "group-amixer" of
        Nothing -> Right Nothing
        Just am -> Just <$> (Card.Control am <$> need "group-card" <*> need "group-control")
      case stream of
        Just so
          | gr > 0 && soRate so `mod` gr == 0 && soRate so `div` gr `elem` [1, 2, 4] -> Right ()
          | otherwise -> Left ("--group-rate must be --rate or a half or a quarter of it, not " <> show gr <> " for " <> show (soRate so))
        Nothing -> Right ()
      Right (Just (GroupOptions path gr smp ctl))
  pl <- case get "playlists" of
    Nothing -> Right Nothing
    Just hp -> do
      index <- parseAddr "playlists" hp
      mode <- case get "playlists-resume" of
        Nothing -> Right ResumePosition
        Just v -> maybe (Left ("--playlists-resume is position, track or off, not " <> v)) Right (readResumeMode v)
      Right (Just (PlaylistOptions index (fromMaybe "room" (get "playlists-room")) mode))
  Right (Options pages conductor room mpd dir fo fi xf stream control grp pl)
  where
    pairsOf (('-' : '-' : k) : v : rest) = ((k, v) :) <$> pairsOf rest
    pairsOf [] = Right []
    pairsOf (w : _) = Left ("unexpected: " <> w)

-- | The command line after @playlists-to-index@: the room's MPD, the
-- index, the room's name, and whether to write.
moveOptions :: [String] -> Either String (Addr, Addr, String, Bool)
moveOptions ws = do
  let apply = "--apply" `elem` ws
  kv <- pairsOf (filter (/= "--apply") ws)
  let need k = maybe (Left ("missing --" <> k)) Right (lookup k kv)
  mpd <- need "mpd" >>= parseAddr "mpd"
  index <- need "index" >>= parseAddr "index"
  room <- need "room"
  Right (mpd, index, room, apply)
  where
    pairsOf (('-' : '-' : k) : v : rest) = ((k, v) :) <$> pairsOf rest
    pairsOf [] = Right []
    pairsOf (w : _) = Left ("unexpected: " <> w)

-- | HOST:PORT, for the option named.
parseAddr :: String -> String -> Either String Addr
parseAddr k v = case break (== ':') (reverse v) of
  (p, ':' : h) | Just port <- readMaybe (reverse p) -> Right (Addr (reverse h) port)
  _ -> Left ("--" <> k <> " is HOST:PORT, not " <> v)

-- | The deck's process: @run@, @feed@ for MPD's pipe output, @yield@ for
-- a renderer's hook, and two separate processes that only watch the
-- Conductor: @scrobble@ tells ListenBrainz what the room listened to and
-- @lyrics@ keeps the lyrics of what it hears for the page.
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["feed", "--socket", path] -> feedMain path
    ["yield", "--conductor", hp] -> case parseAddr "conductor" hp of
      Left why -> hPutStrLn stderr why >> exitFailure
      Right addr -> do
        r <- askYield addr
        case r of
          Right was -> putStrLn (if was then "playing" else "silent")
          Left why -> hPutStrLn stderr ("nixtune-deck: the card was not yielded: " <> why) >> exitFailure
    ("scrobble" : rest) -> scrobbleMain rest
    ("lyrics" : rest) -> lyricsMain rest
    ("playlists-to-index" : rest) -> case moveOptions rest of
      Left why -> hPutStrLn stderr (why <> "\n\n" <> usage) >> exitFailure
      Right (mpd, index, room, apply) -> do
        ok <- movePlaylists mpd index (B.pack room) apply
        unless ok exitFailure
    ("run" : rest) -> case parseOptions rest of
      Right o -> runDeck o
      Left why -> hPutStrLn stderr (why <> "\n\n" <> usage) >> exitFailure
    _ -> hPutStrLn stderr usage >> exitFailure

-- ---------------------------------------------------------------------
-- The deck
-- ---------------------------------------------------------------------

data In = InEvent Event | InChunk BS.ByteString

data Env = Env
  { envQueue :: TQueue In
  , envPages :: Pages
  , envConductor :: Conductor
  , envWorker :: JobId -> Work -> IO ()
  , envBuffers :: Buffers
  , envCard :: Maybe CardOut
  , envWriter :: Maybe Card.Writer
  , envPin :: Maybe Card.Control
  , -- | Where the mix is written: the card, or the room's stream.
    envOutlet :: IORef Outlet
  , -- | The room's stream, its sample format, and how the mix is brought
    -- down to its rate when that is not the deck's own.
    envStream :: Maybe (StreamOut, Sample, Maybe Down)
  , envGrant :: TVar Grant
  , envDrain :: TVar Int
  , envAudible :: TVar (Maybe Audible)
  , envTarget :: TVar Int
  , envStateDir :: FilePath
  , envSample :: Sample
  , envChannels :: Int
  , envFrameBytes :: Int
  , envBlock :: Int
  , envRate :: Int
  , envSeed :: IORef Word32
  , envReopenAt :: IORef Int
  }

nowMs :: IO Int
nowMs = (\ns -> fromIntegral (ns `div` 1000000)) <$> getMonotonicTimeNSec

journal :: B.ByteString -> IO ()
journal t = B.putStrLn ("nixtune-deck: " <> t)

runDeck :: Options -> IO ()
runDeck o = do
  queue <- newTQueueIO
  let post = atomically . writeTQueue queue . InEvent
  (settings, stored) <- Store.load (optStateDir o)
  now <- nowMs
  let mode = case optStream o of
        Just so ->
          Streaming
            StreamFormat
              { streamRate = soRate so
              , streamFrameBytes = 4 * soChannels so
              , streamLatency = soRate so * soBufferMs so `div` 1000
              }
        Nothing -> Leveling (maybe ToMpd (const ToCard) (optControl o))
      cfg = Config mode (optFadeOut o) (optFadeIn o) (optCrossfadeOff o)
      target = fromMaybe 50 stored
      (engine0, effects0) = new cfg settings target now
  -- Leveling: the card's control is the level. Streaming: the control is
  -- held at 0 dB (put there each time the deck opens the card, since an
  -- AirPlay session sets it to AirPlay's volume) and the level is applied
  -- to the samples.
  -- In a group, with the card the Sendspin player's, the level is written
  -- to the group control the same way.
  writer <- case (optStream o, optControl o, optGroup o >>= goControl) of
    (Nothing, Just ctl, _) -> Just <$> Card.newWriter ctl
    (Just _, _, Just ctl) -> Just <$> Card.newWriter ctl
    _ -> pure Nothing
  let pin = case optStream o of
        Just _ -> optControl o
        Nothing -> Nothing
  audible <- newTVarIO Nothing
  replies <- newTVarIO M.empty
  grantV <- newTVarIO (Bytes 0)
  drainV <- newTVarIO 0
  worker <- spawnWorker (optMpd o) post
  spawnWatcher (optMpd o) post
  target' <- newTVarIO target
  follow <- newTVarIO Nothing
  roomConns <- newTVarIO M.empty
  playlists <- forM (optPlaylists o) $ \po ->
    newShared (poIndex po) (B.pack (poRoom po)) (poResume po) (Just (optStateDir o)) nowMs journal
  let conductor = Conductor (optMpd o) post audible replies target' nowMs follow roomConns playlists
      -- The room's own MPD, asked on a connection made for the asking.
      -- Nothing when MPD does not answer.
      askMpd :: (RoomAsk -> IO a) -> IO (Maybe a)
      askMpd f = do
        r <- try (bracket (openMpd (optMpd o)) (\c -> try (closeConn c) :: IO (Either SomeException ())) (f . roomAskOn conductor))
        pure (either (\(_ :: SomeException) -> Nothing) Just r)
      -- A page's cut on its way to the engine. With playlists kept on
      -- the index, a load in it becomes the playlist's tracks, and the
      -- cut is looked at for where a playlist is left or taken up
      -- ("Nixtune.Deck.PlaylistsRun"). A cut that cannot be prepared is
      -- refused to its page and does not reach MPD.
      postPage ev = case (playlists, ev) of
        (Just sh, Asked (FromPage c) (Cut ls)) -> do
          need <- needsPreparing sh ls
          if not need
            then post ev
            else do
              r <- askMpd (\ra -> prepare sh ra ls)
              case r of
                Just (Right pr) -> post (Asked (FromPage c) (Cut (prLines pr)))
                Just (Left refusal) -> post (Refused c (inWords refusal))
                Nothing -> post (Refused c "MPD did not answer")
        _ -> post ev
      -- MPD's refusal as a page shows it: the command and why.
      inWords refusal = case readAck (B.filter (/= '\n') refusal) of
        Just a -> ackVerb a <> ": " <> ackWhy a
        Nothing -> B.filter (/= '\n') refusal
  pages <- servePages (optPages o) postPage
  forM_ playlists $ \sh -> do
    startShared sh
    -- Whatever changes when the room moves on: MPD's song and state,
    -- and the song the room hears.
    let moved = fmap (\a -> (fmap stState (auStatus a), auStatus a >>= stSongId, fmap hsId (auHeard a))) <$> readTVar audible
    spawnBookmarker sh moved (fmap (>>= id) (askMpd raNow))
  serveConductor Machine (optConductor o) conductor
  forM_ (optRoom o) $ \a -> serveConductor Room a conductor
  card <- forM (optStream o) $ \so -> do
    feeds <- newTQueueIO
    serveFeed (soFeed so) (atomically . writeTQueue feeds)
    let frameBytes' = 4 * soChannels so
    spawnReader (frameBytes', frameBytes' * soRate so) feeds grantV drainV $ \case
      FeedChunk bs -> atomically (writeTQueue queue (InChunk bs))
      FeedStarted -> post FeedOpened
      FeedStopped -> post FeedEnded
      FeedDrained -> post Drained
    newCardOut (Card (soAplay so) (soDevice so) (soSample so) (soRate so) (soChannels so) (soBufferMs so * 1000))
  buffers <- newBuffers
  outlet <- newIORef ToTheCard
  streamOut <- case (optStream o, optGroup o) of
    (Just so, Just g) -> do
      out <- newStreamOut (goStream g) (goRate g) (sampleBytes (goSample g) * soChannels so) (journal . B.pack)
      down <- case soRate so `div` goRate g of
        1 -> pure Nothing
        factor -> Just <$> newDown factor (soChannels so)
      pure (Just (out, goSample g, down))
    _ -> pure Nothing
  seed <- newIORef 2463534242
  reopen <- newIORef 0
  let env =
        Env
          { envQueue = queue
          , envPages = pages
          , envConductor = conductor
          , envWorker = worker
          , envBuffers = buffers
          , envCard = card
          , envWriter = writer
          , envPin = pin
          , envOutlet = outlet
          , envStream = streamOut
          , envGrant = grantV
          , envDrain = drainV
          , envAudible = audible
          , envTarget = target'
          , envStateDir = optStateDir o
          , envSample = maybe S32 soSample (optStream o)
          , envChannels = maybe 2 soChannels (optStream o)
          , envFrameBytes = maybe 8 ((4 *) . soChannels) (optStream o)
          , envBlock = maybe 480 (\so -> soRate so `div` 100) (optStream o)
          , envRate = maybe 48000 soRate (optStream o)
          , envSeed = seed
          , envReopenAt = reopen
          }
  journal $ case optStream o of
    Just so -> "streaming at " <> B.pack (show (soRate so)) <> " Hz to " <> B.pack (soDevice so)
    Nothing -> "leveling only: the samples go from MPD to the card untouched"
  -- Said at every start, so a room that comes up quiet after a restart
  -- can be traced to the level that was kept.
  effects env (Journal ("level: starts at " <> B.pack (show target) <> " of 100, " <> maybe "the default, nothing having been kept" (const "kept from before the restart") stored) : effects0)
  loop env engine0

-- | Step the engine with an event, carry out what it says, and journal a
-- change of phase.
stepWith :: Env -> Int -> Maybe Event -> Engine -> IO Engine
stepWith env now ev e = do
  let (e', fx) = step now ev e
  phases e e'
  effects env fx
  pure e'

phases :: Engine -> Engine -> IO ()
phases a b = unless (phaseName a == phaseName b) $ journal (phaseName a <> " -> " <> phaseName b)

loop :: Env -> Engine -> IO ()
loop env e0 = do
  ins <- atomically (flushTQueue (envQueue env))
  now <- nowMs
  e1 <- foldM (take1 now) e0 ins
  e2 <- stepWith env now Nothing e1
  if outputOpened e2 && isJust (envCard env)
    then block env e2 >>= loop env
    else do
      e3 <- sleep env e2
      loop env e3
  where
    take1 now e = \case
      InEvent ev -> stepWith env now (Just ev) e
      InChunk bs -> do
        let (dest, e') = intake (BS.length bs `div` envFrameBytes env) e
        forM_ dest $ \sid -> addChunk (envBuffers env) sid bs
        pure e'

-- | Nothing to play: wait for the next input or the engine's deadline.
sleep :: Env -> Engine -> IO Engine
sleep env e = do
  now <- nowMs
  let micros = maybe 1000000 (\t -> max 0 (min 1000000 ((t - now) * 1000))) (nextWake e)
  timeout <- registerDelay micros
  atomically $ (() <$ peekTQueue (envQueue env)) `orElse` (readTVar timeout >>= check)
  pure e

-- | One block: the engine's plan, the samples mixed, the card written.
-- When this block is the last before the card is let go, the letting go
-- comes after the block is written. Done before it, the block found the
-- card closed and started a second aplay while the first was still
-- playing out, which failed with "Device or resource busy", or, had the
-- first just exited, took the card with nothing left to close it.
block :: Env -> Engine -> IO Engine
block env e = do
  now <- nowMs
  let n = envBlock env
      (plan, e', fx) = mixBlock n now e
      (closing, first) = partition (== CloseOutput) fx
  phases e e'
  effects env first
  parts <- forM plan $ \p -> do
    slices <- takeFrames (envBuffers env) (peSource p) (peFrames p * envFrameBytes env)
    pure (slices, peFrom p, peTo p)
  outlet <- readIORef (envOutlet env)
  case (outlet, envStream env, envCard env) of
    -- The room's stream: the same mix, in the stream's format, paced by
    -- the clock since a pipe has none.
    (ToTheStream, Just (out, sample, down), _) -> do
      bytes <- case down of
        Nothing -> mixFrames sample (envSeed env) (envChannels env) n parts
        Just d -> mixFramesDown d sample (envSeed env) n parts
      streamWrite out bytes
    (ToTheStream, Nothing, _) -> threadDelay (n * 1000000 `div` envRate env)
    (ToTheCard, _, Nothing) -> pure ()
    (ToTheCard, _, Just card) -> do
      bytes <- mixFrames (envSample env) (envSeed env) (envChannels env) n parts
      isOpen <- cardIsOpen card
      unless isOpen $ do
        due <- readIORef (envReopenAt env)
        when (now >= due) $ do
          writeIORef (envReopenAt env) (now + 1000)
          ok <- cardOpen card
          unless ok (journal "could not start aplay; trying again in a second")
      written <- cardWrite card bytes
      -- Without a card to pace the loop, real time does.
      unless written (threadDelay (n * 1000000 `div` envRate env))
  effects env closing
  pure e'

effects :: Env -> [Effect] -> IO ()
effects env = mapM_ one
  where
    one = \case
      Send c l -> sendTo (envPages env) c l
      Broadcast l -> broadcast (envPages env) l
      Answer c b -> answerClient (envConductor env) c b
      Run j w -> envWorker env j w
      Save s t -> saveSettings s t
      SetGrant g -> atomically (writeTVar (envGrant env) g)
      Drain -> atomically (modifyTVar' (envDrain env) (+ 1))
      Forget sid -> dropSource (envBuffers env) sid
      Split from to frames -> splitSource (envBuffers env) from to (frames * envFrameBytes env)
      SetOutlet o -> writeIORef (envOutlet env) o
      OpenOutput -> do
        outlet <- readIORef (envOutlet env)
        case outlet of
          ToTheStream -> forM_ (envStream env) (\(out, _, _) -> streamRestart out)
          ToTheCard -> forM_ (envCard env) $ \card -> do
            forM_ (envPin env) $ \ctl -> do
              r <- Card.pinControl ctl
              either (\why -> journal ("could not set the card's control to 0 dB: " <> B.pack why)) pure r
            ok <- cardOpen card
            unless ok (journal "could not start aplay")
      -- The card may be closed or dropped whatever the outlet is now: a
      -- card that was never opened answers at once.
      CloseOutput -> case envCard env of
        Just card -> cardClose card (atomically (writeTQueue (envQueue env) (InEvent OutputClosed)))
        Nothing -> atomically (writeTQueue (envQueue env) (InEvent OutputClosed))
      DropOutput -> case envCard env of
        Just card -> cardDrop card (atomically (writeTQueue (envQueue env) (InEvent OutputClosed)))
        Nothing -> atomically (writeTQueue (envQueue env) (InEvent OutputClosed))
      SetCard db -> forM_ (envWriter env) $ \w -> Card.writeDb w (isMute db) db
      Publish au -> atomically $ do
        writeTVar (envAudible env) (Just au)
        writeTVar (envTarget env) (auTarget au)
      Journal t -> journal t
    saveSettings :: Settings -> Int -> IO ()
    saveSettings s t = do
      r <- Store.save (envStateDir env) s t
      either (\why -> journal ("could not save the settings: " <> B.pack why)) pure r