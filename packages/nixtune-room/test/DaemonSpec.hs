-- | Two real daemons, the kitchen and the lab, each with a fake MPD and a
-- fake Sendspin server, talking to each other over their websockets the
-- way two Pis do. What is checked is what the daemons say about
-- themselves and the commands each sent its MPD.
module DaemonSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (void)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import FakeMpd
import Generators
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as SocketBS
import Nixtune.Room.Clock (Millis (..))
import Nixtune.Room.Config
import Nixtune.Room.Coordinator (Event (..))
import Nixtune.Room.Daemon qualified as Daemon
import Nixtune.Room.Name (RoomName, roomNameText)
import Nixtune.Room.Outputs (Routing (..))
import Nixtune.Room.Peer qualified as Peer
import Nixtune.Room.Protocol
import Nixtune.Room.Server (SendspinServer (..))
import Nixtune.Room.Wire (WireStatus (..))
import Nixtune.Room.Zone (Zone)
import Nixtune.Sendspin.Audio (Container (..), StreamFormat (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.Timeout (timeout)
import TempDir (withTempDir)
import Test.Hspec

freePort :: IO Int
freePort = do
  s <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
  p <- fromIntegral <$> Socket.socketPort s
  Socket.close s
  pure p

-- | A Sendspin server whose players report available the given number of
-- microseconds after they are held, and gone when released.
fakeServer :: Int -> (Event -> IO ()) -> IO SendspinServer
fakeServer delay post =
  pure
    SendspinServer
      { serverHold = \r -> void . forkIO $ threadDelay delay >> post (PlayerAvailable r)
      , serverRelease = post . PlayerGone
      , serverHoldOwn = pure ()
      , serverReleaseOwn = pure ()
      , serverSetDelays = \_ -> pure ()
      , serverFlushAndSeekBack = pure ()
      , serverClicks = \_ -> pure ()
      , serverRenderer = \_ -> pure ()
      }

data Home = Home
  { kitchenMpd :: FakeMpd
  , labMpd :: FakeMpd
  , ports :: Map.Map RoomName Int
  , dirOf :: FilePath
  , peerMs :: Int64
  , homeRouting :: Routing
  , homeZone :: Maybe Zone
  -- ^ The zone the kitchen and the lab are both declared in, if any.
  }

-- | Where a room keeps what outlasts a restart.
stateOf :: Home -> RoomName -> FilePath
stateOf h r = dirOf h </> ("state-" <> Text.unpack (roomNameText r))

configFor :: Home -> RoomName -> FakeMpd -> RoomConfig
configFor h r m =
  RoomConfig
    { room = r
    , peerConfigs =
        Map.fromList
          [(p, PeerConfig "127.0.0.1" port "/" (Millis 0) "-" "-") | (p, port) <- Map.toList (ports h)]
    , acousticsMs = Map.empty
    , timing = Timing 300 2000 2000 10000 100 (peerMs h)
    , listen = Listen "127.0.0.1" (Map.findWithDefault 0 r (ports h)) (dirOf h </> ("control-" <> show (Map.findWithDefault 0 r (ports h)) <> ".sock"))
    , mpd = MpdConfig "127.0.0.1" (fakePort m) "dac" "multiroom" 6611 (homeRouting h)
    , secrets = Secrets "" "" Map.empty Map.empty
    , sendspin = SendspinConfig 8928 "/sendspin" (dirOf h </> "fifo") (StreamFormat 44100 24 2) FullScale32 Nothing
    , roomZone = homeZone h
    , stateDir = Just (stateOf h r)
    }

quiet :: Text -> IO ()
quiet _ = pure ()

withHome :: (Home -> Daemon.Daemon -> Daemon.Daemon -> IO a) -> IO a
withHome = withHomeOf 50000 2000

-- | Two daemons whose players report available after the given delay in
-- microseconds, with the given peer timeout in milliseconds.
withHomeOf :: Int -> Int64 -> (Home -> Daemon.Daemon -> Daemon.Daemon -> IO a) -> IO a
withHomeOf = withHomeBy ByOutputs

-- | Two daemons on rooms whose deck carries the sound.
withConductors :: (Home -> Daemon.Daemon -> Daemon.Daemon -> IO a) -> IO a
withConductors = withHomeBy ByConductor 50000 2000

withHomeBy :: Routing -> Int -> Int64 -> (Home -> Daemon.Daemon -> Daemon.Daemon -> IO a) -> IO a
withHomeBy how delay timeoutMs = withHomeIn how delay timeoutMs Nothing (\_ -> pure ())

-- | Two daemons on rooms whose deck carries the sound, both declared in
-- the zone the lab leads. What is to be there before they start (a
-- room that was left standing apart) is put there first.
withZone :: (Home -> IO ()) -> (Home -> Daemon.Daemon -> Daemon.Daemon -> IO a) -> IO a
withZone = withHomeIn ByConductor 50000 2000 (Just house)

withHomeIn :: Routing -> Int -> Int64 -> Maybe Zone -> (Home -> IO ()) -> (Home -> Daemon.Daemon -> Daemon.Daemon -> IO a) -> IO a
withHomeIn how delay timeoutMs zoned prepare act = withTempDir "nixtune-room" $ \dir -> do
  km <- startFakeMpd True
  lm <- startFakeMpd True
  kp <- freePort
  lp <- freePort
  lv <- freePort
  let h = Home km lm (Map.fromList [(kitchen, kp), (lab, lp), (livingRoom, lv)]) dir timeoutMs how zoned
  prepare h
  -- The daemons' log goes nowhere: a refused or unanswered request is
  -- logged, and hspec's report is the output that matters here.
  kd <- Daemon.start quiet (configFor h kitchen km) (fakeServer delay)
  ld <- Daemon.start quiet (configFor h lab lm) (fakeServer delay)
  withAsync (Daemon.run kd) $ \_ -> withAsync (Daemon.run ld) $ \_ -> do
    threadDelay 200000
    act h kd ld

askRoom :: Home -> RoomName -> Request -> IO (Either Peer.PeerError (Either Refusal ()))
askRoom h r = Peer.ask 5000 (PeerConfig "127.0.0.1" (Map.findWithDefault 0 r (ports h)) "/" (Millis 0) "-" "-")

-- | Wait up to two seconds for a daemon's status to satisfy a predicate.
eventually :: Daemon.Daemon -> (WireStatus -> Bool) -> IO WireStatus
eventually d p = do
  r <- timeout 2000000 go
  maybe (Daemon.currentStatus d) pure r
  where
    go = do
      s <- Daemon.currentStatus d
      if p s then pure s else threadDelay 20000 >> go

-- | Wait up to two seconds for a value to satisfy a predicate.
settled :: IO a -> (a -> Bool) -> IO a
settled get p = do
  r <- timeout 2000000 go
  maybe get pure r
  where
    go = do
      x <- get
      if p x then pure x else threadDelay 20000 >> go

has :: Text -> FakeMpd -> IO Bool
has line m = elem line <$> mpdLog m

spec :: Spec
spec = describe "two daemons" $ do
  it "boot with the DAC output on and the multiroom output off" $
    withHome $ \h _ _ -> do
      os <- mpdOutputs (labMpd h)
      os `shouldBe` Map.fromList [(0, ("dac", True)), (1, ("multiroom", False))]
  it "group when the kitchen follows the lab, and ungroup when it leaves" $
    withHome $ \h kd ld -> do
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      k <- eventually kd ((== "peer-server") . wsPath)
      wsSource k `shouldBe` Just lab
      l <- eventually ld ((== "own-server") . wsPath)
      wsAudience l `shouldBe` Set.fromList [kitchen]
      -- The kitchen paused its own MPD and freed its DAC; the lab moved
      -- from its DAC output to the multiroom output without pausing.
      has "pause 1" (kitchenMpd h) `shouldReturn` True
      has "disableoutput 0" (kitchenMpd h) `shouldReturn` True
      has "enableoutput 1" (labMpd h) `shouldReturn` True
      has "disableoutput 0" (labMpd h) `shouldReturn` True
      has "pause 1" (labMpd h) `shouldReturn` False
      askRoom h kitchen ReqOwn `shouldReturn` Right (Right ())
      k' <- eventually kd ((== "direct") . wsPath)
      wsIntent k' `shouldBe` "own"
      l' <- eventually ld ((== "direct") . wsPath)
      wsAudience l' `shouldBe` Set.empty
      -- Status is published before the step's effects run, so wait for
      -- the last switch to land.
      os <- settled (mpdOutputs (labMpd h)) (== Map.fromList [(0, ("dac", True)), (1, ("multiroom", False))])
      os `shouldBe` Map.fromList [(0, ("dac", True)), (1, ("multiroom", False))]
  it "waits for a player slower than one peer call, up to the player-ready timeout" $
    withHomeOf 1000000 500 $ \h kd _ -> do
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      k <- eventually kd ((== "peer-server") . wsPath)
      wsSource k `shouldBe` Just lab
  it "gives the DAC back to MPD only once the player reports it closed" $
    withHome $ \h kd _ -> do
      let path = dirOf h </> ("control-" <> show (Map.findWithDefault 0 kitchen (ports h)) <> ".sock")
          dacEnables = length . filter (== "enableoutput 0") <$> mpdLog (kitchenMpd h)
      controlRequest path "player-output opening" `shouldReturn` "ok"
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "peer-server") . wsPath)
      before' <- dacEnables
      withAsync (askRoom h kitchen ReqOwn) $ \leaving -> do
        threadDelay 500000
        dacEnables `shouldReturn` before'
        controlRequest path "player-output closed" `shouldReturn` "ok"
        wait leaving `shouldReturn` Right (Right ())
      after' <- settled dacEnables (== before' + 1)
      after' `shouldBe` before' + 1
  it "carries on after MPD drops its connections, as it does to quiet clients" $
    withHome $ \h kd _ -> do
      dropClients (kitchenMpd h)
      dropClients (labMpd h)
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "peer-server") . wsPath)
      has "disableoutput 0" (kitchenMpd h) `shouldReturn` True
      has "enableoutput 1" (labMpd h) `shouldReturn` True
  it "refuses to follow a room that is not running, and stays as it was" $
    withHome $ \h kd _ -> do
      askRoom h kitchen (ReqFollow livingRoom) `shouldReturn` Right (Left SourceUnreachable)
      k <- Daemon.currentStatus kd
      wsPath k `shouldBe` "direct"
  it "on rooms whose deck carries the sound, asks the Conductor and never switches MPD's outputs" $
    withConductors $ \h kd ld -> do
      -- A room boots alone: the card is the deck's, its stream is off.
      has "nixtune_group deck off" (kitchenMpd h) `shouldReturn` True
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "peer-server") . wsPath)
      _ <- eventually ld ((== "own-server") . wsPath)
      -- The kitchen's card goes to its player; the lab's too, with its
      -- deck's mix on the room's stream.
      has "nixtune_group player off" (kitchenMpd h) `shouldReturn` True
      has "nixtune_group player on" (labMpd h) `shouldReturn` True
      has "pause 1" (kitchenMpd h) `shouldReturn` True
      has "pause 1" (labMpd h) `shouldReturn` False
      -- The card is asked for before MPD is paused, so joining does not
      -- wait for the listener's fade out.
      kl <- mpdLog (kitchenMpd h)
      dropWhile (/= "nixtune_group player off") kl `shouldContain` ["pause 1"]
      askRoom h kitchen ReqOwn `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "direct") . wsPath)
      _ <- eventually ld ((== "direct") . wsPath)
      back <- settled (mpdLog (labMpd h)) ((== "nixtune_group deck off") . last)
      last back `shouldBe` "nixtune_group deck off"
      kl' <- mpdLog (kitchenMpd h)
      ll' <- mpdLog (labMpd h)
      filter (\l -> "enableoutput" `Text.isPrefixOf` l || "disableoutput" `Text.isPrefixOf` l) (kl' <> ll') `shouldBe` []
  it "tells the Conductor whose queue the room is hearing, and only when that changes" $
    withConductors $ \h kd ld -> do
      -- A coordinator that has just started says so even when it is
      -- nobody's: a deck that outlived the last one may still hold a room.
      _ <- settled (mpdLog (kitchenMpd h)) (elem "nixtune_follow off")
      _ <- settled (mpdLog (labMpd h)) (elem "nixtune_follow off")
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "peer-server") . wsPath)
      _ <- eventually ld ((== "own-server") . wsPath)
      kl <- settled (mpdLog (kitchenMpd h)) (elem "nixtune_follow 127.0.0.1:6611")
      kl `shouldContain` ["nixtune_follow 127.0.0.1:6611"]
      -- The room that is followed is hearing its own queue.
      ll <- mpdLog (labMpd h)
      filter ("nixtune_follow" `Text.isPrefixOf`) ll `shouldBe` ["nixtune_follow off"]
      askRoom h kitchen ReqOwn `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "direct") . wsPath)
      kl' <- settled (mpdLog (kitchenMpd h)) ((== 3) . length . filter ("nixtune_follow" `Text.isPrefixOf`))
      filter ("nixtune_follow" `Text.isPrefixOf`) kl'
        `shouldBe` ["nixtune_follow off", "nixtune_follow 127.0.0.1:6611", "nixtune_follow off"]
  it "says nothing about whom the room follows where no deck carries the sound" $
    withHome $ \h kd _ -> do
      askRoom h kitchen (ReqFollow lab) `shouldReturn` Right (Right ())
      _ <- eventually kd ((== "peer-server") . wsPath)
      kl <- mpdLog (kitchenMpd h)
      filter ("nixtune_follow" `Text.isPrefixOf`) kl `shouldBe` []
  it "answers the clock a page draws a calibration by" $
    withHome $ \h _ _ -> do
      let path = dirOf h </> ("control-" <> show (Map.findWithDefault 0 lab (ports h)) <> ".sock")
      a <- controlRequest path "clock"
      threadDelay 20000
      b <- controlRequest path "clock"
      let micros t = read (Text.unpack (Text.drop 6 t)) :: Int
      Text.take 6 a `shouldBe` "clock "
      micros b - micros a `shouldSatisfy` (\d -> d >= 20000 && d < 500000)
  it "answers a hook on the control socket" $
    withHome $ \h _ ld -> do
      let path = dirOf h </> ("control-" <> show (Map.findWithDefault 0 lab (ports h)) <> ".sock")
      r <- controlRequest path "interruption-starts airplay"
      r `shouldBe` "ok"
      l <- Daemon.currentStatus ld
      wsPath l `shouldBe` "interrupted"
      controlRequest path "interruption-ends airplay" `shouldReturn` "ok"
      has "pause 0" (labMpd h) `shouldReturn` True
  it "brings a room of a zone to its leader by itself, lets it stand apart, and takes it back" $
    withZone (\_ -> pure ()) $ \h kd ld -> do
      -- Nobody asked for anything: the kitchen looked to the lab.
      k <- eventually kd ((== "peer-server") . wsPath)
      wsSource k `shouldBe` Just lab
      l <- eventually ld ((== Set.fromList [kitchen]) . wsAudience)
      wsPath l `shouldBe` "own-server"
      askRoom h kitchen (ReqFollow livingRoom) `shouldReturn` Right (Left InZone)
      askRoom h kitchen ReqZoneLeave `shouldReturn` Right (Right ())
      k' <- eventually kd ((== "direct") . wsPath)
      wsApart k' `shouldBe` True
      settled (doesFileExist (stateOf h kitchen </> "apart")) id `shouldReturn` True
      -- Several reconciles later it is still on its own.
      threadDelay 400000
      fmap wsPath (Daemon.currentStatus kd) `shouldReturn` "direct"
      askRoom h kitchen ReqZoneRejoin `shouldReturn` Right (Right ())
      k'' <- eventually kd ((== "peer-server") . wsPath)
      wsApart k'' `shouldBe` False
      settled (doesFileExist (stateOf h kitchen </> "apart")) not `shouldReturn` False
  it "starts a room apart from its zone when that is how it was left" $
    withZone (\h -> createDirectoryIfMissing True (stateOf h kitchen) >> writeFile (stateOf h kitchen </> "apart") "") $ \_ kd _ -> do
      threadDelay 500000
      k <- Daemon.currentStatus kd
      (wsPath k, wsApart k) `shouldBe` ("direct", True)
  it "splits a zone when its leader stands apart, and puts it together when the leader is back" $
    withZone (\_ -> pure ()) $ \h kd ld -> do
      _ <- eventually kd ((== "peer-server") . wsPath)
      askRoom h lab ReqZoneLeave `shouldReturn` Right (Right ())
      k <- eventually kd ((== "direct") . wsPath)
      wsApart k `shouldBe` False
      l <- eventually ld ((== Set.empty) . wsAudience)
      wsApart l `shouldBe` True
      askRoom h lab ReqZoneRejoin `shouldReturn` Right (Right ())
      k' <- eventually kd ((== "peer-server") . wsPath)
      wsSource k' `shouldBe` Just lab
  it "takes a renderer's hooks from the control socket and from nowhere else" $
    withZone (\_ -> pure ()) $ \h _ ld -> do
      _ <- eventually ld ((== Set.fromList [kitchen]) . wsAudience)
      let path = dirOf h </> ("control-" <> show (Map.findWithDefault 0 lab (ports h)) <> ".sock")
      -- Over the websocket, where pages and peers are, it is no request.
      askRoom h lab (ReqRendererStarts AirPlay) `shouldReturn` Left (Peer.Garbled "not a reply: error renderer-starts is for the control socket")
      fmap wsRendering (Daemon.currentStatus ld) `shouldReturn` Nothing
      controlRequest path "renderer-starts airplay" `shouldReturn` "ok"
      l <- eventually ld ((== Just AirPlay) . wsRendering)
      wsPath l `shouldBe` "own-server"
      -- The room's own music was cut for it.
      settled (has "pause 1" (labMpd h)) id `shouldReturn` True
      controlRequest path "renderer-ends airplay" `shouldReturn` "ok"
      _ <- eventually ld ((== Nothing) . wsRendering)
      settled (has "pause 0" (labMpd h)) id `shouldReturn` True

controlRequest :: FilePath -> Text -> IO Text
controlRequest path line = do
  s <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
  Socket.connect s (Socket.SockAddrUnix path)
  SocketBS.sendAll s (encodeUtf8 line <> "\n")
  r <- SocketBS.recv s 4096
  Socket.close s
  pure (Text.strip (decodeUtf8Lenient r))