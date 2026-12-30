-- | The shell around the pure coordinator. One thread owns the room's
-- state and is the only caller of 'step'; everything else (websocket and
-- control-socket clients, MPD's idle connection, the clock, peer calls
-- that take a while) turns what it sees into an 'Event' on one queue.
--
-- Effects run in the order 'step' returns them, each finished before the
-- next starts, except peer calls whose answer arrives later as an event
-- (AskHold, Probe): those run on their own thread so the coordinator
-- never waits on another room (HooksAnswerFast, AnswersFromMemory).
--
-- One thing is kept across restarts: whether the room stands apart from
-- the zone it is declared in, as an empty file named "apart" in the
-- room's state directory. It is read once, as the coordinator's loop
-- begins, and written when the coordinator says so ('PersistApart').
module Nixtune.Room.Daemon
  ( Daemon
  , start
  , run
  , postEvent
  , currentStatus
  , monotonicNow
  )
where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (mapConcurrently_)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (bracket, catch, finally)
import Control.Monad (forever, void, when)
import Data.ByteString.Char8 qualified as Char8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as SocketBS
import Network.WebSockets qualified as WS
import Nixtune.Mpd.Client qualified as Mpd
import Nixtune.Mpd.Protocol (Output (..), PlayState (..), Response (..), outputNamed, parseOutputs, playState)
import Nixtune.Room.Clock (Instant (..))
import Nixtune.Room.Config
import Nixtune.Room.Coordinator (Effect (..), Event (..), step)
import Nixtune.Room.Coordinator qualified as Coordinator
import Nixtune.Room.Name (RoomName, roomNameText)
import Nixtune.Room.Outputs (Action (..), Routing (..))
import Nixtune.Room.State (CardOwner (..))
import Nixtune.Sendspin.Connection (nowMicros)
import Nixtune.Room.Peer qualified as Peer
import Nixtune.Room.Protocol (Refusal (..), ReplyTo (..), Request (..))
import Nixtune.Room.Server (SendspinServer (..))
import Nixtune.Room.State (RoomState (apart), heardFrom, initialState)
import Nixtune.Room.Status (peerView, statusOf)
import Nixtune.Room.Sync (catchSync, describe, trySync)
import Nixtune.Room.Wire
import System.Directory (createDirectoryIfMissing, doesFileExist, doesPathExist, removeFile)
import System.FilePath ((</>))
import System.Timeout (timeout)
import System.Posix.Files (setFileMode)

data Daemon = Daemon
  { config :: RoomConfig
  , coordinator :: Coordinator.Config
  , events :: TQueue Event
  , status :: TVar WireStatus
  , replies :: TVar (Map Int (Text -> IO ()))
  , subscribers :: TVar (Map Int (Text -> IO ()))
  , nextId :: TVar Int
  , mpdCommands :: Mpd.Connection
  , server :: SendspinServer
  , say :: Text -> IO ()
  -- ^ Where log lines go: stderr under systemd, nowhere in the tests.
  , playerOutput :: TVar Bool
  -- ^ Whether this room's player may have the DAC open, as its hooks
  -- report it: True from the start hook, which runs before the player
  -- opens the device, until the stop hook, which runs once it has closed
  -- it.
  }

monotonicNow :: IO Instant
monotonicNow = Instant . fromIntegral . (`div` 1000) <$> getMonotonicTimeNSec

postEvent :: Daemon -> Event -> IO ()
postEvent d = atomically . writeTQueue (events d)

currentStatus :: Daemon -> IO WireStatus
currentStatus = readTVarIO . status

fresh :: Daemon -> STM Int
fresh d = do
  n <- readTVar (nextId d)
  writeTVar (nextId d) (n + 1)
  pure n

-- | Connect to MPD, retrying while it starts, then put the outputs where
-- RoomBoots says they are: ALSA enabled, multiroom disabled.
start :: (Text -> IO ()) -> RoomConfig -> ((Event -> IO ()) -> IO SendspinServer) -> IO Daemon
start logTo cfg makeServer = do
  q <- newTQueueIO
  conn <- connectMpd cfg
  let st0 = initialState (room cfg)
  d <-
    Daemon cfg (coordinatorConfig cfg) q
      <$> newTVarIO (statusOf st0)
      <*> newTVarIO Map.empty
      <*> newTVarIO Map.empty
      <*> newTVarIO 1
      <*> pure conn
      <*> makeServer (atomically . writeTQueue q)
      <*> pure logTo
      <*> newTVarIO False
  case mpdRouting (mpd cfg) of
    ByOutputs -> do
      setOutput d (alsaOutput (mpd cfg)) True
      setOutput d (fifoOutput (mpd cfg)) False
    -- A room boots alone: the card is the deck's and its stream is off.
    ByConductor -> askConductor d CardDeck False
  playing <- mpdPlaying d
  postEvent d (MpdPlaying playing)
  pure d

connectMpd :: RoomConfig -> IO Mpd.Connection
connectMpd cfg = go (30 :: Int)
  where
    m = mpd cfg
    go n = do
      r <- trySync (Mpd.connect (mpdHost m) (mpdPort m))
      case r of
        Right c -> pure c
        Left e
          | n > 0 -> threadDelay 1000000 >> go (n - 1)
          | otherwise -> fail ("cannot reach MPD: " <> describe e)

run :: Daemon -> IO ()
run d = do
  stood <- readApart d
  -- The first tick at once, not a reconcile interval from now: a room
  -- of a zone looks to its leader as soon as it is up.
  postEvent d Tick
  mapConcurrently_
    id
    [ coordinatorLoop d (initialState (room (config d))) {apart = stood}
    , ticker d
    , mpdWatcher d
    , websocketServer d
    , controlServer d
    ]

-- | Where the room keeps whether it stands apart from its zone.
apartFile :: Daemon -> Maybe FilePath
apartFile d = (</> "apart") <$> stateDir (config d)

readApart :: Daemon -> IO Bool
readApart d = case apartFile d of
  Nothing -> pure False
  Just path -> doesFileExist path `catchSync` \e -> do
    say d ("could not read " <> Text.pack path <> ": " <> Text.pack (describe e))
    pure False

-- | A failure is journalled and the room carries on: it is apart, or
-- back, for as long as it runs, and says so in its status either way.
writeApart :: Daemon -> Bool -> IO ()
writeApart d stood = case apartFile d of
  Nothing -> pure ()
  Just path ->
    ( if stood
        then do
          mapM_ (createDirectoryIfMissing True) (stateDir (config d))
          writeFile path ""
        else do
          there <- doesFileExist path
          when there (removeFile path)
    )
      `catchSync` \e -> say d ("could not keep that the room is " <> (if stood then "apart from" else "back in") <> " its zone: " <> Text.pack (describe e))

coordinatorLoop :: Daemon -> RoomState -> IO ()
coordinatorLoop d = go Nothing
  where
    go told st = do
      ev <- atomically (readTQueue (events d))
      now <- monotonicNow
      let (st', effects) = step (coordinator d) now ev st
      atomically (writeTVar (status d) (statusOf st'))
      mapM_ (\e -> runEffect d e `catchSync` \x -> say d ("effect " <> Text.pack (show e) <> " failed: " <> Text.pack (describe x))) effects
      told' <- tellHeard d told (heardFrom st')
      go told' st'

-- | Tell the deck's Conductor whose queue the room is hearing
-- (nixtune-deck's nixtune_follow), when that is not what it was last
-- told: the Conductor of the room this one follows, or off. A client at
-- the room's port (Home Assistant, Music Assistant) is then answered by
-- the room that is playing. The first argument is what the Conductor
-- was last told, Nothing while it has been told nothing, which is so
-- when the coordinator starts: it then says even "off", since a deck
-- that outlived the last coordinator may still hold a room. A line that
-- fails is journalled and said again after the next event.
tellHeard :: Daemon -> Maybe (Maybe RoomName) -> Maybe RoomName -> IO (Maybe (Maybe RoomName))
tellHeard d told heard
  | mpdRouting (mpd (config d)) /= ByConductor = pure told
  | told == Just heard = pure told
  | otherwise = case heard of
      Nothing -> said "nixtune_follow off"
      Just r -> case Map.lookup r (peerConfigs (config d)) of
        Just p -> said ("nixtune_follow " <> peerHost p <> ":" <> Text.pack (show (mpdPeerPort (mpd (config d)))))
        -- Not a room this one knows: nothing to connect a client to.
        Nothing -> said "nixtune_follow off"
  where
    said line = do
      r <- trySync (Mpd.command (mpdCommands d) line)
      case r of
        Right (Done _) -> pure (Just heard)
        Right (Failed e) -> say d (line <> " was refused: " <> e) >> pure Nothing
        Left e -> say d (line <> " failed: " <> Text.pack (describe e)) >> pure Nothing

ticker :: Daemon -> IO ()
ticker d = forever $ do
  threadDelay (fromIntegral (reconcileIntervalMs (timing (config d))) * 1000)
  postEvent d Tick

mpdPlaying :: Daemon -> IO Bool
mpdPlaying d = do
  r <- Mpd.command (mpdCommands d) "status"
  pure $ case r of
    Done kv -> playState kv == Just Playing
    Failed _ -> False

-- | A second MPD connection that only idles, so the command connection is
-- never blocked behind it.
mpdWatcher :: Daemon -> IO ()
mpdWatcher d = do
  idleConn <- connectMpd (config d)
  Mpd.idleLoop idleConn ["player"] $ do
    playing <- mpdPlaying d
    postEvent d (MpdPlaying playing)

setOutput :: Daemon -> Text -> Bool -> IO ()
setOutput d name enabled = do
  r <- Mpd.command (mpdCommands d) "outputs"
  case r of
    Failed e -> say d ("outputs failed: " <> e)
    Done kv -> case outputNamed name (parseOutputs kv) of
      Nothing -> say d ("MPD has no output named " <> name)
      Just o -> do
        let verb = if enabled then "enableoutput " else "disableoutput "
        res <- Mpd.command (mpdCommands d) (verb <> Text.pack (show (outputId o)))
        case res of
          Failed e -> say d (verb <> name <> " failed: " <> e)
          Done _ -> pure ()

-- | Ask the deck's Conductor whose the card is and whether the deck's
-- mix goes to the room's stream (nixtune-deck's nixtune_group). The
-- answer comes once that is so: for a card that is no longer the deck's,
-- once the card is free. A refusal is journalled and the plan goes on,
-- as with any output that could not be switched; the coordinator says it
-- again at its next tick.
askConductor :: Daemon -> CardOwner -> Bool -> IO ()
askConductor d card stream = conductorLine d ("nixtune_group " <> cardWord <> (if stream then " on" else " off"))
  where
    cardWord = case card of
      CardDeck -> "deck"
      CardPlayer -> "player"
      CardAway -> "away"

-- | Send the deck's Conductor one of its own commands and wait for the
-- answer.
conductorLine :: Daemon -> Text -> IO ()
conductorLine d line = do
  r <- trySync (Mpd.command (mpdCommands d) line)
  case r of
    Right (Done _) -> pure ()
    Right (Failed e) -> say d (line <> " was refused: " <> e)
    Left e -> say d (line <> " failed: " <> Text.pack (describe e))

self' :: Daemon -> RoomName
self' = room . config

peerTimeout :: Daemon -> Integer
peerTimeout = fromIntegral . peerTimeoutMs . timing . config

-- | How long a hold can take to be answered. The source answers once its
-- server reports the player available (rule HoldRequested), which can
-- take up to the player-ready timeout, and the call itself takes up to
-- the peer timeout.
holdTimeout :: Daemon -> Integer
holdTimeout d = peerTimeout d + fromIntegral (playerReadyTimeoutMs (timing (config d)))

-- | Ask a peer and wait. Used for release and suspend, which the next
-- action in the plan depends on and which a peer answers at once.
askNow :: Daemon -> RoomName -> Request -> IO ()
askNow d r req = case peerOf (config d) r of
  Nothing -> say d ("no peer named " <> roomNameText r)
  Just p -> do
    result <- Peer.ask (fromIntegral (peerTimeout d)) p req
    case result of
      Right (Right ()) -> pure ()
      Right (Left why) -> say d (roomNameText r <> " refused " <> renderRequest req <> ": " <> refusalWord why)
      Left e -> say d (roomNameText r <> " did not answer " <> renderRequest req <> ": " <> Peer.describePeerError e)

runAction :: Daemon -> Action -> IO ()
runAction d = \case
  EnableAlsa -> setOutput d (alsaOutput (mpd (config d))) True
  DisableAlsa -> setOutput d (alsaOutput (mpd (config d))) False
  EnableFifo -> setOutput d (fifoOutput (mpd (config d))) True
  DisableFifo -> setOutput d (fifoOutput (mpd (config d))) False
  Route card stream -> askConductor d card stream
  -- Answered once the card's control is silent, a quarter of a second.
  Hush -> conductorLine d "nixtune_group hush"
  HoldOwnPlayer -> serverHoldOwn (server d)
  ReleaseOwnPlayer -> serverReleaseOwn (server d) >> awaitPlayerClosed d
  AskRelease r -> askNow d r (ReqRelease (self' d)) >> awaitPlayerClosed d
  AskSuspend r -> askNow d r (ReqSuspend (self' d)) >> awaitPlayerClosed d
  AskHold r -> void . forkIO $ do
    answer <- case peerOf (config d) r of
      Nothing -> pure (Left UnknownRoom)
      Just p -> do
        result <- Peer.ask (fromIntegral (holdTimeout d)) p (ReqHold (self' d))
        case result of
          Right a -> pure a
          Left e -> do
            say d (roomNameText r <> " did not answer " <> renderRequest (ReqHold (self' d)) <> ": " <> Peer.describePeerError e)
            pure (Left SourceUnreachable)
    postEvent d (HoldAnswered r answer)

-- | Wait until this room's player has closed the DAC. Every action that
-- lets the player go is followed by one that gives the DAC to something
-- else (MPD's ALSA output, or an interrupter once its hook is answered),
-- and the player closes the device on its own after the server lets it
-- go, with nothing in the protocol to say when it has. Its stop hook
-- does say so (packages/sendspin's stop-hook-after-release patch). A
-- player that died without reporting is given three seconds.
awaitPlayerClosed :: Daemon -> IO ()
awaitPlayerClosed d = do
  closed <- timeout 3000000 . atomically $ readTVar (playerOutput d) >>= check . not
  when (isNothing closed) $ do
    say d "the player did not report the DAC closed within 3 seconds; going on"
    atomically (writeTVar (playerOutput d) False)

runEffect :: Daemon -> Effect -> IO ()
runEffect d = \case
  Act a -> runAction d a
  Reply (ReplyTo n) x -> do
    sink <- atomically $ do
      m <- readTVar (replies d)
      writeTVar (replies d) (Map.delete n m)
      pure (Map.lookup n m)
    maybe (pure ()) ($ renderReply x) sink
  PauseMpd -> void (Mpd.command (mpdCommands d) "pause 1")
  -- The Conductor's own command (nixtune-deck): MPD paused, the sound
  -- cut with no fade, answered once the DAC is free. An MPD with no
  -- Conductor in front of it does not know the command and is paused,
  -- which with close_on_pause frees the DAC as well.
  YieldMpd -> do
    r <- Mpd.command (mpdCommands d) "nixtune_yield"
    case r of
      Failed _ -> void (Mpd.command (mpdCommands d) "pause 1")
      Done _ -> pure ()
  ResumeMpd -> void (Mpd.command (mpdCommands d) "pause 0")
  FlushAndSeekBack -> serverFlushAndSeekBack (server d)
  ServerHold r -> serverHold (server d) r
  ServerRelease r -> serverRelease (server d) r
  SendDelays m -> serverSetDelays (server d) m
  ServerClicks leads -> serverClicks (server d) leads
  ServerRenderer on -> serverRenderer (server d) on
  PersistApart stood -> writeApart d stood
  Probe r -> void . forkIO $ do
    view <- case peerOf (config d) r of
      Nothing -> pure Nothing
      Just p -> either (const Nothing) (Just . peerView) <$> Peer.askStatus (fromIntegral (peerTimeout d)) p
    postEvent d (PeerProbed r view)
  StatusChanged -> do
    line <- renderStatus <$> readTVarIO (status d)
    sinks <- Map.elems <$> readTVarIO (subscribers d)
    mapM_ ($ line) sinks

-- | Handle one line from any client. 'send' writes a line back to it;
-- 'onSubscribe' registers it for pushed status lines. 'local' is
-- whether the line came in on the control socket, which only this
-- machine's own services can reach: a renderer's hooks are taken from
-- there and from nowhere else, so no page or peer can cut a room's
-- music by claiming to be one.
handleLine :: Daemon -> Bool -> (Text -> IO ()) -> (Int -> IO ()) -> Text -> IO ()
handleLine d local send onSubscribe line = case parseCommand line of
  Left e -> send ("error " <> e)
  Right (CmdRequest (ReqRendererStarts _)) | not local -> send "error renderer-starts is for the control socket"
  Right (CmdRequest (ReqRendererEnds _)) | not local -> send "error renderer-ends is for the control socket"
  Right CmdStatus -> send . renderStatus =<< currentStatus d
  -- The clock the server stamps audio with, and lays the click track of
  -- a calibration on.
  Right CmdClock -> send . ("clock " <>) . Text.pack . show =<< nowMicros
  Right (CmdPlayerOutput _) -> send "error player-output is for the control socket"
  Right CmdSubscribe -> do
    n <- atomically $ do
      n <- fresh d
      modifyTVar' (subscribers d) (Map.insert n send)
      pure n
    send . renderStatus =<< currentStatus d
    onSubscribe n
  Right (CmdRequest req) -> do
    n <- atomically $ do
      n <- fresh d
      modifyTVar' (replies d) (Map.insert n send)
      pure n
    postEvent d (Requested (ReplyTo n) req)

-- | A send that never throws into the coordinator thread: a client that
-- has gone away just stops receiving.
safeSend :: (Text -> IO ()) -> Text -> IO ()
safeSend f t = f t `catchSync` \_ -> pure ()

websocketServer :: Daemon -> IO ()
websocketServer d =
  WS.runServer (Text.unpack (websocketHost l)) (websocketPort l) $ \pending -> do
    conn <- WS.acceptRequest pending
    lock <- newMVar ()
    subs <- newTVarIO []
    let send t = safeSend (\x -> withMVar lock (\_ -> WS.sendTextData conn x)) t
        unsubscribe = do
          ns <- readTVarIO subs
          atomically (modifyTVar' (subscribers d) (\m -> foldr Map.delete m ns))
        loop = forever $ do
          msg <- WS.receiveData conn
          mapM_ (handleLine d False send (\n -> atomically (modifyTVar' subs (n :)))) (filter (not . Text.null) (Text.lines msg))
    WS.withPingThread conn 30 (pure ()) (loop `catch` \(_ :: WS.ConnectionException) -> pure ())
      `finally` unsubscribe
  where
    l = listen (config d)

-- | The control socket: one line in, one line out, then closed. This is
-- what the AirPlay hooks and `nixtune-room ctl` use.
controlServer :: Daemon -> IO ()
controlServer d = do
  let path = controlSocket (listen (config d))
  exists <- doesPathExist path
  when exists (removeFile path)
  bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
    Socket.bind s (Socket.SockAddrUnix path)
    setFileMode path 0o660
    Socket.listen s 16
    forever $ do
      (c, _) <- Socket.accept s
      void . forkIO $ serveControl c `finally` Socket.close c
  where
    serveControl c = do
      line <- readControlLine c
      done <- newEmptyTMVarIO
      let send t = safeSend (\x -> SocketBS.sendAll c (encodeUtf8 x <> "\n")) t >> atomically (void (tryPutTMVar done ()))
      case parseCommand line of
        Right CmdSubscribe -> send "error subscribe is for websocket clients"
        Right (CmdPlayerOutput open) -> do
          atomically (writeTVar (playerOutput d) open)
          send "ok"
        _ -> handleLine d True send (\_ -> pure ()) line
      -- A request's reply may come from the coordinator thread. A follow
      -- is answered when its source answers the hold, so every request is
      -- answered within the hold timeout; this one is a second guard.
      void . timeout ((fromIntegral (holdTimeout d) + 5000) * 1000) . atomically $ takeTMVar done
    readControlLine c = go mempty
      where
        go acc = do
          chunk <- SocketBS.recv c 4096
          let acc' = acc <> chunk
          if Char8.null chunk || Char8.elem '\n' acc'
            then pure (Text.strip (decodeUtf8Lenient (Char8.takeWhile (/= '\n') acc')))
            else go acc'