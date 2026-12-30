-- | The room's Sendspin server (contract SendspinServer). It holds the
-- players the coordinator tells it to, reads the room's stream (written
-- by the room's deck, or by MPD's multiroom fifo output where no deck is
-- in the sample path), and sends every streaming player the same audio
-- with the same timestamps. During a calibration it sends two rooms a
-- click track of its own instead. On a room with a renderer for its
-- group (a zone's AirPlay receiver), it sends the renderer's sound in
-- the place of the room's own whenever the coordinator says so, read
-- from the renderer's pipe and steered onto this server's clock
-- ('Nixtune.Sendspin.Audio.steer').
--
-- Spec: github.com/Sendspin/spec at the commit 'specCommit' names.
-- Implemented: core messages version 1, Noise KKpsk2 with provisioned
-- long-term PSKs and both suites, the time responder, player@v1 with
-- PCM, send-ahead across the group, set_output_delay, stream start,
-- clear and end, buffer accounting and fragment reassembly. Deferred to
-- stage 5 (M19): FLAC, metadata@v1, the listener on 8927.
module Nixtune.Sendspin.Server
  ( start
  , specCommit
  )
where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (bracket, evaluate, finally)
import Control.Monad (filterM, forM, forM_, forever, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (partitionEithers)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Network.Socket qualified as Socket
import Nixtune.Mpd.Client qualified as Mpd
import Nixtune.Mpd.Protocol (Response (..))
import Nixtune.Net (connectHost)
import Nixtune.Room.Clock (Millis (..))
import Nixtune.Room.Config
import Nixtune.Room.Coordinator (Event (..))
import Nixtune.Room.Protocol (PlayerFault (..))
import Nixtune.Room.Keys (decodeBase64Url)
import Nixtune.Room.Name (RoomName, roomNameText)
import Nixtune.Room.Server (SendspinServer (..))
import Nixtune.Room.Sync (catchSync, describe, trySync)
import Nixtune.Sendspin.Margin (Held (..), Link, Moment (..), decide, margin, noLink, noneHeld, sample)
import Nixtune.Sendspin.Audio
import Nixtune.Sendspin.Connection
import Nixtune.Sendspin.Message
import Nixtune.Sendspin.Noise (StaticKey, mkPublicKey, mkStaticKey, staticPublic)
import Nixtune.Sendspin.PskId (Psk, base64Url, mkPsk)
import Numeric (showFFloat)
import System.Directory (doesPathExist)
import System.IO (IOMode (ReadWriteMode), hClose, openBinaryFile)
import System.Posix.Files (createNamedPipe, getFileStatus, isNamedPipe)
import System.Timeout (timeout)

-- | The commit of github.com/Sendspin/spec this server implements.
specCommit :: Text
specCommit = "f417b498e294d34c2c788918724443b6898f972f"

data Env = Env
  { cfg :: RoomConfig
  , say :: Text -> IO ()
  , post :: Event -> IO ()
  , serverKey :: StaticKey
  , serverId :: Text
  , psks :: Map RoomName Psk
  , conns :: TVar (Map RoomName PlayerConn)
  , nextConn :: TVar Int
  , timeline :: TVar (Maybe Timeline)
  , flowing :: TVar Bool
  , draining :: TVar (Maybe (Int64, Int64))
  -- ^ After a pause: when the drain began, and the audio unheard so far.
  , delays :: TVar (Map RoomName Millis)
  , clicks :: TVar (Maybe (Map RoomName Int64))
  -- ^ During a calibration: the rooms that get the click track, each
  -- with its lead in microseconds.
  , rendering :: TVar Bool
  -- ^ Whether the stream carries the renderer's sound: what the room's
  -- own stream delivers meanwhile is read and not sent.
  , restarts :: TVar (Int64, Int)
  -- ^ For the journal only: when a restart of the timeline was last
  -- journalled, and how many have gone unjournalled since.
  , links :: TVar (Map RoomName Link)
  -- ^ The round trips lately seen to each room's player, kept by room
  -- so a player that reconnects starts with what was learned.
  , needs :: TVar (Map RoomName Int64)
  -- ^ The send-ahead each room's link needed when it was last timed.
  , held :: TVar Held
  -- ^ What is held for the links while the timeline plays (Margin).
  }

fmt :: Env -> StreamFormat
fmt = streamFormat . sendspin . cfg

name :: Env -> Text
name = roomNameText . room . cfg

readSecretBytes :: FilePath -> IO (Either String ByteString)
readSecretBytes path = do
  r <- (Right <$> ByteString.readFile path) `catchSync` (pure . Left . describe)
  pure (either (Left . ((path <> ": ") <>)) (decodeBase64Url . decodeUtf8Lenient) r)

-- | Reads the server's key and its PSKs, checks the key against the
-- declaration, and starts the fifo reader.
start :: (Text -> IO ()) -> RoomConfig -> (Event -> IO ()) -> IO SendspinServer
start logTo c postEvent = do
  keyBytes <- readSecretBytes (serverKeyFile (secrets c))
  key <- either (fail . ("server key: " <>)) pure (keyBytes >>= maybe (Left "not a Curve25519 private key") Right . mkStaticKey)
  let sid = base64Url (staticPublic key)
  case peerOf c (room c) of
    Just p
      | peerServerKey p /= sid ->
          fail ("the server key's public half is " <> Text.unpack sid <> ", but this room is declared with " <> Text.unpack (peerServerKey p))
    _ -> pure ()
  read' <- traverse (\(r, path) -> fmap (\b -> (r, b >>= maybe (Left "not 32 bytes") Right . mkPsk)) (readSecretBytes path)) (Map.toList (serverPskFiles (secrets c)))
  let (bad, good) = partitionEithers [either (\e -> Left (roomNameText r <> ": " <> Text.pack e)) (Right . (r,)) v | (r, v) <- read']
  mapM_ (\e -> logTo ("PSK for " <> e)) bad
  env <-
    Env c logTo postEvent key sid (Map.fromList good)
      <$> newTVarIO Map.empty
      <*> newTVarIO 1
      <*> newTVarIO Nothing
      <*> newTVarIO False
      <*> newTVarIO Nothing
      <*> newTVarIO Map.empty
      <*> newTVarIO Nothing
      <*> newTVarIO False
      <*> newTVarIO (0, 0)
      <*> newTVarIO Map.empty
      <*> newTVarIO Map.empty
      <*> newTVarIO noneHeld
  logTo ("sendspin server " <> sid <> ", spec " <> specCommit)
  void (forkIO (fifoLoop env))
  void (forkIO (clickLoop env))
  forM_ (renderer (sendspin c)) (void . forkIO . rendererLoop env)
  pure
    SendspinServer
      { serverHold = hold env False
      , serverRelease = release env
      , serverHoldOwn = hold env True (room c)
      , serverReleaseOwn = release env (room c)
      , serverSetDelays = setDelays env
      , serverFlushAndSeekBack = flush env
      , serverClicks = setClicks env
      , serverRenderer = setRenderer env
      }

credentialsFor :: Env -> RoomName -> Either Text (PeerConfig, Credentials)
credentialsFor env r = do
  p <- maybe (Left "not declared") Right (peerOf (cfg env) r)
  pk <- either (const (Left "player key is not base64url")) Right (decodeBase64Url (peerPlayerKey p))
  key <- maybe (Left "player key is not a Curve25519 public key") Right (mkPublicKey pk)
  psk <- maybe (Left "no PSK provisioned for it") Right (Map.lookup r (psks env))
  pure (p, Credentials (serverKey env) (serverId env) (peerPlayerKey p) key psk)

-- | Connect to the room's player, unless already connected. A member's
-- connection that ends unasked is reported as PlayerGone; the room's own
-- player is reconnected instead, because the coordinator tracks no
-- membership for it (OwnPlayerIsNoMember).
hold :: Env -> Bool -> RoomName -> IO ()
hold env own r = do
  existing <- Map.lookup r <$> readTVarIO (conns env)
  live <- case existing of
    Just pc -> not . csReleased <$> readTVarIO (pcState pc)
    Nothing -> pure False
  case existing of
    Just pc | live -> do
      st <- readTVarIO (pcState pc)
      when (csStreaming st && not own) (post env (PlayerAvailable r))
    _ -> case credentialsFor env r of
      Left why -> do
        say env ("cannot hold " <> roomNameText r <> "'s player: " <> why)
        unless own (post env (PlayerGone r))
      Right (p, cr) -> do
        pc <- atomically $ do
          n <- readTVar (nextConn env)
          writeTVar (nextConn env) (n + 1)
          pure n
        conn <- newPlayerConn pc r own
        atomically (modifyTVar' (conns env) (Map.insert r conn))
        void . forkIO $ do
          let ss = sendspin (cfg env)
          connected <- connectWhileHeld env conn (peerHost p) (playerPort ss)
          forM_ connected $ \s ->
            (runPlayer (events env) (name env) (fmt env) s (peerHost p) (playerPort ss) (playerPath ss) cr conn `finally` Socket.close s)
              `catchSync` \e -> say env (roomNameText r <> "'s player: " <> Text.pack (describe e))
          ended env conn

-- | Connect to a held player, trying again every half second while
-- nothing listens there yet and the hold stands. A player listens only
-- once it has opened its device (KnownIssue
-- player_starts_only_with_dac_free), which can be after the hold: a
-- follower frees its DAC as it asks, and its player may be between
-- restarts then. A hold that never connects is ended by the coordinator
-- at the player-ready timeout, which releases it. Only the first failure
-- is logged.
connectWhileHeld :: Env -> PlayerConn -> Text -> Int -> IO (Maybe Socket.Socket)
connectWhileHeld env pc host port = go True
  where
    go firstTry = do
      released <- csReleased <$> readTVarIO (pcState pc)
      if released
        then pure Nothing
        else do
          r <- trySync (connectHost host port)
          case r of
            Right s -> pure (Just s)
            Left e -> do
              when firstTry $ do
                say env (roomNameText (pcRoom pc) <> "'s player: " <> Text.pack (describe e) <> "; trying again while it is held")
                -- So a hold that comes to nothing says why.
                unless (pcOwn pc) (post env (PlayerFailing (pcRoom pc) FaultUnreachable))
              threadDelay 500000
              go False

ended :: Env -> PlayerConn -> IO ()
ended env pc = do
  st <- atomically $ do
    modifyTVar' (conns env) (Map.update (\q -> if pcId q == pcId pc then Nothing else Just q) (pcRoom pc))
    void (tryPutTMVar (pcEnded pc) ())
    readTVar (pcState pc)
  unless (csReleased st) $
    if pcOwn pc
      then do
        threadDelay 2000000
        still <- Map.member (pcRoom pc) <$> readTVarIO (conns env)
        unless still (hold env True (pcRoom pc))
      else post env (PlayerGone (pcRoom pc))

-- | End the stream and close the connection, and return only once the
-- connection has ended, or after two seconds. That the player has also
-- closed the DAC is known only on the player's own machine, from its
-- stop hook; the coordinator there waits for that before it gives the
-- DAC to anything else (awaitPlayerClosed in Nixtune.Room.Daemon).
release :: Env -> RoomName -> IO ()
release env r = do
  waitFor <- atomically $ do
    m <- readTVar (conns env)
    case Map.lookup r m of
      Nothing -> pure Nothing
      Just pc -> do
        st <- readTVar (pcState pc)
        if csReleased st
          then pure Nothing
          else do
            when (csStreaming st) $ do
              void (flushTBQueue (pcAudio pc))
              writeTQueue (pcControl pc) (OutJson True (const streamEnd))
            writeTQueue (pcControl pc) OutClose
            writeTVar (pcState pc) st {csReleased = True, csStreaming = False}
            pure (Just pc)
  forM_ waitFor $ \pc ->
    void (timeout 2000000 (atomically (readTMVar (pcEnded pc))))

events :: Env -> Events
events env =
  Events
    { evLog = say env
    , evPlaying = readTVarIO (flowing env)
    , evState = onState env
    , evRefused = \pc -> unless (pcOwn pc) (post env (PlayerFailing (pcRoom pc) FaultUnpaired))
    , evTrip = onTrip env
    }

-- | A keep-alive's round trip to a room's player: kept, with the
-- send-ahead that room's link now needs. Nothing is done with it here;
-- the stream decides when it stamps (emitWith).
onTrip :: Env -> PlayerConn -> Int64 -> IO ()
onTrip env pc trip = do
  now <- nowMicros
  atomically $ do
    m <- readTVar (links env)
    let l = sample now trip (Map.findWithDefault noLink (pcRoom pc) m)
    writeTVar (links env) (Map.insert (pcRoom pc) l m)
    modifyTVar' (needs env) (Map.insert (pcRoom pc) (margin now l))

-- | The send-ahead the links of these rooms needed when last timed, and
-- the room that needs the most.
linkNeed :: Env -> [RoomName] -> STM (Int64, Maybe RoomName)
linkNeed env rooms = do
  m <- readTVar (needs env)
  pure $ case [(n, r) | r <- rooms, Just n <- [Map.lookup r m], n > 0] of
    [] -> (0, Nothing)
    found -> let (n, r) = maximum found in (n, Just r)

-- | A client/state: start the stream when the player first reports
-- itself available with its player object, end it when it reports
-- itself unavailable, and tell the coordinator either way.
onState :: Env -> PlayerConn -> Bool -> Maybe PlayerState -> IO ()
onState env pc available player = do
  wanted <- readTVarIO (delays env)
  change <- atomically $ do
    st <- readTVar (pcState pc)
    let ps = maybe (csPlayer st) Just player
        st' = st {csAvailable = available, csPlayer = ps}
    case (csFormat st, csReleased st) of
      (Just f, False)
        | available && not (csStreaming st) && isJust ps -> do
            writeTQueue (pcControl pc) (OutJson True (streamStartPcm f))
            -- Its first sound comes up from nothing ('fadeIn').
            writeTVar (pcState pc) st' {csStreaming = True, csFaded = 0}
            pure (Just True)
        | not available && csStreaming st -> do
            void (flushTBQueue (pcAudio pc))
            writeTQueue (pcControl pc) (OutJson True (const streamEnd))
            writeTVar (pcState pc) st' {csStreaming = False}
            pure (Just False)
      _ -> writeTVar (pcState pc) st' >> pure Nothing
  atomically (sendDelay pc wanted)
  unless (pcOwn pc) $ case change of
    Just True -> post env (PlayerAvailable (pcRoom pc))
    Just False -> post env (PlayerGone (pcRoom pc))
    Nothing -> pure ()

-- | set_output_delay to the delay the coordinator wants for this player,
-- when the player takes the command and reports something else. The
-- delay counts as applied from the moment the command is queued:
-- aiosendspin applies it without reporting it in client/state (KnownIssue
-- player_does_not_report_commanded_delay), and the send-ahead and the
-- buffer accounting must include it either way. A later report from the
-- player replaces it.
sendDelay :: PlayerConn -> Map RoomName Millis -> STM ()
sendDelay pc wanted = do
  st <- readTVar (pcState pc)
  case (Map.lookup (pcRoom pc) wanted, csPlayer st) of
    (Just (Millis d), Just ps)
      | "set_output_delay" `elem` supportedCommands ps
      , clamped <- fromIntegral (max 0 (min 5000 d))
      , clamped /= outputDelayMs ps
      , not (csReleased st) -> do
          writeTQueue (pcControl pc) (OutJson False (const (setOutputDelay clamped)))
          writeTVar (pcState pc) st {csPlayer = Just ps {outputDelayMs = clamped}}
    _ -> pure ()

setDelays :: Env -> Map RoomName Millis -> IO ()
setDelays env m = atomically $ do
  writeTVar (delays env) m
  pcs <- Map.elems <$> readTVar (conns env)
  mapM_ (`sendDelay` m) pcs

-- | PauseClears: clear every stream now, then let the fifo reader
-- discard what MPD still delivers and seek MPD back once it is quiet.
flush :: Env -> IO ()
flush env = do
  now <- nowMicros
  atomically $ do
    tl <- readTVar (timeline env)
    let unheard = maybe 0 (\t -> max 0 (timelineEnd (sRate (fmt env)) t - now)) tl
    writeTVar (timeline env) Nothing
    writeTVar (draining env) (Just (now, unheard))
    pcs <- Map.elems <$> readTVar (conns env)
    forM_ pcs $ \pc -> do
      st <- readTVar (pcState pc)
      when (csStreaming st) $ do
        void (flushTBQueue (pcAudio pc))
        writeTQueue (pcControl pc) (OutJson True streamClear)

-- | MPD's fifo plugin uses a fifo it finds and removes only one it made,
-- so nixtune-room makes it, and holds it open read-write: MPD then
-- always finds a reader, and the reader never sees end of file.
ensureFifo :: FilePath -> IO ()
ensureFifo path = do
  exists <- doesPathExist path
  if exists
    then do
      st <- getFileStatus path
      unless (isNamedPipe st) (fail (path <> " exists and is not a fifo"))
    else createNamedPipe path 0o660

fifoLoop :: Env -> IO ()
fifoLoop env = forever $ do
  readFifo env `catchSync` \e -> say env ("multiroom fifo: " <> Text.pack (describe e))
  threadDelay 5000000

readFifo :: Env -> IO ()
readFifo env = do
  let path = fifoPath (sendspin (cfg env))
      f = fmt env
      frameBytes = inputFrameBytes f
      chunkBytes = chunkFrames f * frameBytes
  ensureFifo path
  bracket (openBinaryFile path ReadWriteMode) hClose $ \h -> do
    lastData <- newIORef =<< nowMicros
    let -- Whether the stream's sound is coming from somewhere else: the
        -- click track of a calibration, or a renderer.
        elsewhere = (||) <$> (isJust <$> readTVarIO (clicks env)) <*> readTVarIO (rendering env)
        loop pending = do
          r <- timeout 50000 (ByteString.hGetSome h 65536)
          now <- nowMicros
          case r of
            Nothing -> do
              quietFor <- (now -) <$> readIORef lastData
              drain <- readTVarIO (draining env)
              clicking <- elsewhere
              case drain of
                Just (_, unheard) -> finishDrain env unheard
                Nothing -> unless (ByteString.null pending || clicking) (emit env pending)
              when (quietFor >= 500000 && not clicking) (setFlowing env False)
              loop ByteString.empty
            Just bytes -> do
              writeIORef lastData now
              drain <- readTVarIO (draining env)
              case drain of
                Just (began, unheard) -> do
                  let frames = fromIntegral (ByteString.length bytes `div` frameBytes)
                      unheard' = unheard + framesDuration (sRate f) frames
                  -- MPD did not stop: give up discarding after two
                  -- seconds rather than discard forever.
                  if now - began > 2000000
                    then finishDrain env unheard'
                    else atomically (writeTVar (draining env) (Just (began, unheard')))
                  loop ByteString.empty
                Nothing -> do
                  clicking <- elsewhere
                  let buf = pending <> bytes
                      whole = (ByteString.length buf `div` chunkBytes) * chunkBytes
                      (ready, rest) = ByteString.splitAt whole buf
                  -- During a calibration the click track is the only
                  -- sound, and while a renderer plays to the group its
                  -- sound is: the room's own is read, to keep its
                  -- frames aligned, and not sent.
                  unless clicking $ do
                    setFlowing env True
                    mapM_ (emit env) (splitEvery chunkBytes ready)
                  -- Keep only whole frames for later; a partial frame
                  -- waits in 'rest' for the bytes that complete it.
                  loop rest
    loop ByteString.empty

splitEvery :: Int -> ByteString -> [ByteString]
splitEvery n b
  | ByteString.null b = []
  | otherwise = let (x, y) = ByteString.splitAt n b in x : splitEvery n y

finishDrain :: Env -> Int64 -> IO ()
finishDrain env unheard = do
  atomically (writeTVar (draining env) Nothing)
  when (unheard > 0) $ do
    let secs = fromIntegral unheard / 1000000 :: Double
    r <- trySeek (Text.pack (showFFloat (Just 3) secs ""))
    case r of
      Left e -> say env ("seeking MPD back failed: " <> e)
      Right () -> pure ()
  where
    trySeek secs =
      ( bracket (Mpd.connect (mpdHost m) (mpdPort m)) Mpd.close $ \c -> do
          res <- Mpd.command c ("seekcur -" <> secs)
          pure $ case res of
            Done _ -> Right ()
            Failed e -> Left e
      )
        `catchSync` (pure . Left . Text.pack . describe)
      where
        m = mpd (cfg env)

setFlowing :: Env -> Bool -> IO ()
setFlowing env b = atomically $ do
  was <- readTVar (flowing env)
  when (was /= b) $ do
    writeTVar (flowing env) b
    pcs <- Map.elems <$> readTVar (conns env)
    forM_ pcs $ \pc -> do
      st <- readTVar (pcState pc)
      when (csActivated st && not (csReleased st)) $
        writeTQueue (pcControl pc) (OutJson False (const (groupUpdate b (name env))))

-- | Stamp one chunk of the room's own stream and queue it for every
-- streaming player.
emit :: Env -> ByteString -> IO ()
emit env = emitWith env (container (sendspin (cfg env))) 0

-- | Stamp one chunk of whole frames and queue it for every streaming
-- player, in its format. The streaming check and the queueing are one
-- transaction, so no chunk lands behind a stream/end or stream/clear.
-- The chunk's 24-bit samples sit in their four bytes as the container
-- says, and it plays no sooner than `least` microseconds from now.
emitWith :: Env -> Container -> Int64 -> ByteString -> IO ()
emitWith env box least raw = do
  let f = fmt env
      frames = fromIntegral (ByteString.length raw `div` inputFrameBytes f)
  now <- nowMicros
  pcs <- Map.elems <$> readTVarIO (conns env)
  streaming <- filterM (fmap (\s -> csStreaming s && not (csReleased s)) . readTVarIO . pcState) pcs
  formats <- nub . mapMaybe csFormat <$> mapM (readTVarIO . pcState) streaming
  payloads <- Map.fromList <$> traverse (\pf -> (pf,) <$> evaluate (pack box f pf raw)) formats
  let dur = framesDuration (sRate f) frames
  (dropped, restarted, raised) <- atomically $ do
    timings <- mapMaybe csPlayer <$> mapM (readTVar . pcState) streaming
    tl0 <- readTVar (timeline env)
    -- THE SEND-AHEAD AND THE LINKS (Margin; GroupStream in the spec).
    -- What the players ask for, any floor, and what is held for the
    -- links. What is held is chosen when a timeline starts and changes
    -- under a playing one only by a raise, which restarts the timeline
    -- for every player at once.
    was <- readTVar (held env)
    (need, slowest) <- linkNeed env (map pcRoom streaming)
    let asked = max least (sendAhead [(minBufferMs t, outputDelayMs t) | t <- timings])
        moment = case tl0 of
          Nothing -> Fresh
          Just _
            | isJust (restartLate (sRate f) (max asked (hAhead was)) now tl0) -> Late
            | otherwise -> Playing
        (is, raise) = decide now need moment was
        tl = if raise then Nothing else tl0
        ahead = max asked (hAhead is)
        (ts, tl') = stamp (sRate f) ahead now frames tl
    writeTVar (held env) is
    writeTVar (timeline env) (Just tl')
    when raise (clearPlayers env)
    -- For the journal: whether that was the timeline starting again
    -- under players that are playing, and how late the chunk was. At
    -- most one line a second; the rest are counted into the next.
    -- THE TIMELINE STARTING AGAIN IS TOLD TO THE PLAYERS. Before this
    -- the new timestamps were simply sent, and each player was left to
    -- notice by itself that it was no longer where the stream said: it
    -- corrects at most 2 ms a second and jumps only past half a second,
    -- so after a restart the rooms played apart, each for as long as
    -- its own player took (M27). A clear before the first chunk of the
    -- new timeline has every player start on it together.
    case restartLate (sRate f) ahead now tl of
      Just _ | not (null streaming) -> clearPlayers env
      _ -> pure ()
    told <- case restartLate (sRate f) ahead now tl of
      Just late | not (null streaming) -> do
        (lastAt, held) <- readTVar (restarts env)
        if now - lastAt >= 1000000
          then writeTVar (restarts env) (now, 0) >> pure (Just (late, ahead, held))
          else writeTVar (restarts env) (lastAt, held + 1) >> pure Nothing
      _ -> pure Nothing
    out <- concat <$> traverse (queue ts dur payloads) pcs
    pure (out, told, if raise then Just (hAhead was, hAhead is, need, slowest) else Nothing)
  forM_ raised $ \(wasAhead, isAhead, need, slowest) ->
    say env $
      "the stream was started again "
        <> Text.pack (show (isAhead `div` 1000))
        <> " ms ahead (it was "
        <> Text.pack (show (wasAhead `div` 1000))
        <> "): "
        <> maybe "a link" (\r -> roomNameText r <> "'s link") slowest
        <> " has needed "
        <> Text.pack (show (need `div` 1000))
        <> " ms. Every player was told to start afresh on it; no more than one such restart in two minutes"
  forM_ restarted $ \(late, ahead, held) ->
    say env $
      "the stream's timeline started again: a chunk came "
        <> Text.pack (show (late `div` 1000 + 50))
        <> " ms after its time (50 ms is allowed), send-ahead "
        <> Text.pack (show (ahead `div` 1000))
        <> " ms"
        <> (if held > 0 then ", and " <> Text.pack (show held) <> " more restarts in the second before" else "")
        <> ". Every player was told to start afresh on it"
  forM_ dropped $ \r -> say env (roomNameText r <> "'s player is a second behind; a chunk was dropped")
  where
    queue ts dur payloads pc = do
      st <- readTVar (pcState pc)
      case csFormat st >>= (`Map.lookup` payloads) of
        Just samples | csStreaming st && not (csReleased st) -> do
          full <- isFullTBQueue (pcAudio pc)
          if full
            then pure [pcRoom pc]
            else do
              -- A player that has just started gets its first chunks
              -- faded in; lazily, so the work is done by its sender.
              let fading = [pf | Just pf <- [csFormat st], csFaded st < fadeInFrames pf]
              case fading of
                pf : _ -> do
                  writeTVar (pcState pc) st {csFaded = csFaded st + ByteString.length samples `div` (pcmChannels pf * (if pcmBits pf == 24 then 3 else 2))}
                  writeTBQueue (pcAudio pc) (OutChunk ts dur (fadeIn pf (csFaded st) samples))
                [] -> writeTBQueue (pcAudio pc) (OutChunk ts dur samples)
              pure []
        _ -> pure []
-- ---------------------------------------------------------------------
-- A renderer for the group
-- ---------------------------------------------------------------------

-- | Every streaming player drops what it has buffered, so a change of
-- what the stream carries is heard at once and not a send-ahead later,
-- and the timeline starts afresh.
restart :: Env -> STM ()
restart env = do
  writeTVar (timeline env) Nothing
  clearPlayers env

-- | Tell every streaming player to let go of the audio it holds and
-- find its place afresh with the next chunk (stream/clear), and take
-- back what is queued for it and not yet sent. This is how every player
-- of a group comes onto a new timeline at the same moment.
clearPlayers :: Env -> STM ()
clearPlayers env = do
  pcs <- Map.elems <$> readTVar (conns env)
  forM_ pcs $ \pc -> do
    st <- readTVar (pcState pc)
    when (csStreaming st && not (csReleased st)) $ do
      void (flushTBQueue (pcAudio pc))
      writeTQueue (pcControl pc) (OutJson True streamClear)

-- | The stream carries the renderer's sound, or the room's own again.
-- Either change is a cut, as AirPlay's is on a room alone: the
-- players' buffers are cleared.
setRenderer :: Env -> Bool -> IO ()
setRenderer env on = do
  switched <- atomically $ do
    was <- readTVar (rendering env)
    writeTVar (rendering env) on
    when (was /= on) (restart env)
    pure (was /= on)
  when switched $
    say env (if on then "the stream carries the renderer's sound" else "the stream carries the room's own sound again")

rendererLoop :: Env -> RendererConfig -> IO ()
rendererLoop env rc = forever $ do
  readRenderer env rc `catchSync` \e -> say env ("renderer pipe: " <> Text.pack (describe e))
  threadDelay 5000000

-- | How far the stream may be stamped from where the renderer's sound
-- belongs before it is started afresh instead of steered, in
-- microseconds: behind, where the timeline would be started again
-- anyway ('stamp'), and ahead, where only a stall of the renderer or a
-- burst from it can have put it.
steerBehind, steerAhead :: Int64
steerBehind = 40000
steerAhead = 150000

-- | Read the renderer's pipe for as long as this process runs. The pipe
-- is held open read-write, as the room's stream is, so the renderer
-- always finds a reader and never blocks on one, and what it writes
-- while the stream is not its own is read and dropped. Its sound is in
-- the stream's format, whole frames to a write.
--
-- Each sample is to be heard a fixed time after the renderer writes it
-- (its lead), or the group's send-ahead after, if that is longer. How
-- far the stream's end is stamped from there is measured at every read
-- and steered towards nothing, a frame at a time.
readRenderer :: Env -> RendererConfig -> IO ()
readRenderer env rc = do
  let path = rendererFifo rc
      f = fmt env
      frameBytes = inputFrameBytes f
      width = frameBytes `div` sChannels f
      chunkBytes = chunkFrames f * frameBytes
      lead = rendererLeadMs rc * 1000
  ensureFifo path
  bracket (openBinaryFile path ReadWriteMode) hClose $ \h -> do
    lastData <- newIORef =<< nowMicros
    steering <- newIORef unsteered
    let loop pending = do
          r <- timeout 50000 (ByteString.hGetSome h 65536)
          now <- nowMicros
          on <- readTVarIO (rendering env)
          clicking <- isJust <$> readTVarIO (clicks env)
          case r of
            Nothing -> do
              quietFor <- (now -) <$> readIORef lastData
              -- The end of what was playing is less than a chunk: its
              -- whole frames are sent as they are.
              let (tail', rest) = ByteString.splitAt ((ByteString.length pending `div` frameBytes) * frameBytes) pending
              when (on && not clicking && not (ByteString.null tail')) (emitWith env FullScale32 lead tail')
              when (on && not clicking && quietFor >= 500000) (setFlowing env False)
              -- After a stretch of quiet the next sound starts at the
              -- start of a write, which is the start of a frame, and
              -- is steered from scratch.
              if quietFor >= 150000
                then writeIORef steering unsteered >> loop ByteString.empty
                else loop rest
            Just bytes -> do
              writeIORef lastData now
              let buf = pending <> bytes
                  whole = (ByteString.length buf `div` chunkBytes) * chunkBytes
                  (ready, rest) = ByteString.splitAt whole buf
              -- Read either way, to keep the frames aligned; sent only
              -- while the stream is the renderer's.
              when (on && not clicking) $ do
                measured <- atomically $ do
                  ahead <- aheadNow env lead
                  tl <- readTVar (timeline env)
                  let unstamped = framesDuration (sRate f) (fromIntegral (ByteString.length buf `div` frameBytes))
                      err = maybe 0 (\t -> timelineEnd (sRate f) t + unstamped - (now + ahead)) tl
                  if err < negate steerBehind || err > steerAhead
                    then restart env >> pure Nothing
                    else pure (Just err)
                when (isNothing measured) (writeIORef steering unsteered)
                setFlowing env True
                forM_ (splitEvery chunkBytes ready) $ \chunk -> do
                  st <- readIORef steering
                  let (how, st') = steer (fromMaybe 0 measured) (chunkFrames f) st
                  writeIORef steering st'
                  emitWith env FullScale32 lead (nudge (sChannels f) width how chunk)
              loop rest
    loop ByteString.empty

-- | How far ahead of now the stream is stamped: the group's send-ahead,
-- and no less than what is asked.
aheadNow :: Env -> Int64 -> STM Int64
aheadNow env least = do
  pcs <- Map.elems <$> readTVar (conns env)
  sts <- mapM (readTVar . pcState) pcs
  let timings = [t | st <- sts, csStreaming st, not (csReleased st), Just t <- [csPlayer st]]
  h <- readTVar (held env)
  pure (maximum [least, hAhead h, sendAhead [(minBufferMs t, outputDelayMs t) | t <- timings]])

-- ---------------------------------------------------------------------
-- The click track of a calibration
-- ---------------------------------------------------------------------

-- | Start, move or end the click track. Starting and ending it clears
-- every player's buffer, so the change is heard at once and not a
-- send-ahead later, and starts the timeline afresh.
setClicks :: Env -> Maybe (Map RoomName Millis) -> IO ()
setClicks env leads = do
  let wanted = fmap (Map.map (\(Millis ms) -> fromIntegral ms * 1000)) leads
  switched <- atomically $ do
    was <- readTVar (clicks env)
    writeTVar (clicks env) wanted
    let changed = isJust was /= isJust wanted
    when changed (restart env)
    pure changed
  when switched $ do
    say env (if isJust wanted then "calibration: the click track is on" else "calibration: the click track is off")
    -- The players are told there is sound while the clicks run; the
    -- stream's reader says so again once the room's own sound flows.
    setFlowing env (isJust wanted)

-- | While a calibration runs, send its rooms the click track: a chunk
-- every 20 ms, each when the chunks before it have had their time, so
-- the track neither drifts nor bunches.
clickLoop :: Env -> IO ()
clickLoop env = forever $ do
  atomically (readTVar (clicks env) >>= check . isJust)
  began <- nowMicros
  run began (0 :: Int64) `catchSync` \e -> say env ("click track: " <> Text.pack (describe e))
  where
    frames = fromIntegral (chunkFrames (fmt env)) :: Int64
    dur = framesDuration (sRate (fmt env)) frames
    run began n = do
      leads <- readTVarIO (clicks env)
      forM_ leads $ \ls -> do
        emitClicks env ls
        now <- nowMicros
        let due = began + (n + 1) * dur
        -- A stall of a fifth of a second starts the count again rather
        -- than sending a burst to catch up.
        if now > due + 200000
          then run now 0
          else do
            when (due > now) (threadDelay (fromIntegral (due - now)))
            run began (n + 1)

-- | Stamp one chunk of the click track and queue it for each room of
-- the calibration, rendered for that room: its own lead, its own
-- format.
emitClicks :: Env -> Map RoomName Int64 -> IO ()
emitClicks env leads = do
  let f = fmt env
      frames = fromIntegral (chunkFrames f) :: Int64
      dur = framesDuration (sRate f) frames
  now <- nowMicros
  pcs <- Map.elems <$> readTVarIO (conns env)
  targets <- fmap concat . forM pcs $ \pc -> do
    st <- readTVarIO (pcState pc)
    pure
      [ (pc, pf, lead)
      | csStreaming st
      , not (csReleased st)
      , Just pf <- [csFormat st]
      , Just lead <- [Map.lookup (pcRoom pc) leads]
      ]
  atomically $ do
    timings <- mapMaybe csPlayer <$> mapM (\(pc, _, _) -> readTVar (pcState pc)) targets
    tl <- readTVar (timeline env)
    h <- readTVar (held env)
    let ahead = max (hAhead h) (sendAhead [(minBufferMs t, outputDelayMs t) | t <- timings])
        (ts, tl') = stamp (sRate f) ahead now frames tl
    writeTVar (timeline env) (Just tl')
    forM_ targets $ \(pc, pf, lead) -> do
      st <- readTVar (pcState pc)
      full <- isFullTBQueue (pcAudio pc)
      when (csStreaming st && not (csReleased st) && not full) $
        writeTBQueue (pcAudio pc) (OutChunk ts dur (clickChunk pf ts (fromIntegral frames) lead))
