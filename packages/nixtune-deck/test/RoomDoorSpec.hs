-- | The Conductor's second door, the room's port, with two pretend
-- rooms over real loopback sockets: a kitchen that follows, and a lab
-- it follows. Each has a pretend MPD behind its Conductor.
module RoomDoorSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, void)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Network.Socket
import Nixtune.Deck.Conductor
import Nixtune.Deck.Engine
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..), connectTcp)
import Nixtune.Deck.Requests (Request (..))
import System.Timeout (timeout)
import Test.Hspec

-- | A pretend MPD that says which room it is in its currentsong, wakes
-- an idle when told to, and remembers every line it was sent. Each
-- connection has one reader, which puts its lines in a queue; an idle
-- waits on that queue and on the wake. (With a second reader started
-- for each idle, a line sent after a woken idle was taken by whichever
-- of the two got there first, and a test that went on using the
-- connection hung now and then.)
fakeMpd :: B.ByteString -> TVar [B.ByteString] -> TVar Int -> IO Int
fakeMpd name seen wake = do
  s <- socket AF_INET Stream defaultProtocol
  setSocketOption s ReuseAddr 1
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen s 8
  port <- socketPort s
  void $ forkIO $ forever $ do
    (cs, _) <- accept s
    void $ forkIO $ do
      c <- wrap cs
      sendLines c ["OK MPD 0.24.0"]
      inbox <- newTQueueIO
      void $ forkIO $ do
        let pump = do
              r <- try (recvLine 65536 c)
              case r of
                Right (Just l) -> atomically (writeTQueue inbox (Just l)) >> pump
                Right Nothing -> atomically (writeTQueue inbox Nothing)
                Left (_ :: SomeException) -> atomically (writeTQueue inbox Nothing)
        pump
      let loop inList = do
            ml <- atomically (readTQueue inbox)
            case ml of
              Nothing -> pure ()
              Just l -> do
                atomically (modifyTVar' seen (<> [l]))
                case B.words l of
                  ["command_list_begin"] -> loop True
                  ["command_list_ok_begin"] -> loop True
                  ["command_list_end"] -> sendLines c ["OK"] >> loop False
                  _ | inList -> loop True
                  ("status" : _) -> sendLines c ["volume: -1", "state: play", "songid: 5", "elapsed: 2.500", "OK"] >> loop False
                  ("currentsong" : _) -> sendLines c ["file: " <> name <> ".flac", "Title: in the " <> name, "OK"] >> loop False
                  ("idle" : _) -> do
                    w0 <- readTVarIO wake
                    ev <- atomically $ (Left <$> readTQueue inbox) `orElse` (readTVar wake >>= \w -> check (w > w0) >> pure (Right ()))
                    case ev of
                      Left (Just "noidle") -> sendLines c ["OK"] >> loop False
                      Left _ -> pure ()
                      Right () -> sendLines c ["changed: player", "OK"] >> loop False
                  _ -> sendLines c ["OK"] >> loop False
      loop False `finally` closeConn c
  pure (fromIntegral port)

data RoomRig = RoomRig
  { rrSeen :: TVar [B.ByteString]
  , rrWake :: TVar Int
  , rrPosted :: TVar [Event]
  , rrTarget :: TVar Int
  , rrMachine :: Int
  , rrRoom :: Int
  }

freePort :: IO Int
freePort = do
  probe <- socket AF_INET Stream defaultProtocol
  bind probe (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  port <- fromIntegral <$> socketPort probe
  close probe
  pure port

-- | A room: a pretend MPD, a Conductor in front of it with both doors,
-- holding the given level, with a deck that is not streaming.
room :: B.ByteString -> Int -> IO RoomRig
room name level = do
  seen <- newTVarIO []
  wake <- newTVarIO 0
  mpdPort <- fakeMpd name seen wake
  posted <- newTVarIO []
  audible <- newTVarIO Nothing
  replies <- newTVarIO M.empty
  target <- newTVarIO level
  follow <- newTVarIO Nothing
  roomConns <- newTVarIO M.empty
  let con = Conductor (Addr "127.0.0.1" mpdPort) (\e -> atomically (modifyTVar' posted (<> [e]))) audible replies target (pure 1000) follow roomConns Nothing
  machine <- freePort
  serveConductor Machine (Addr "127.0.0.1" machine) con
  door <- freePort
  serveConductor Room (Addr "127.0.0.1" door) con
  threadDelay 20000
  pure (RoomRig seen wake posted target machine door)

dial :: Int -> IO Conn
dial port = do
  c <- connectTcp (Addr "127.0.0.1" port) >>= wrap
  _ <- recvLine 65536 c
  pure c

answer :: Conn -> IO [B.ByteString]
answer c = go []
  where
    go acc = do
      ml <- recvLine 65536 c
      case ml of
        Nothing -> pure (reverse acc)
        Just l
          | l == "OK" || B.isPrefixOf "ACK" l -> pure (reverse (l : acc))
          | otherwise -> go (l : acc)

ask' :: Conn -> B.ByteString -> IO [B.ByteString]
ask' c l = sendLines c [l] >> answer c

-- | The kitchen told to follow the lab, by the coordinator's command at
-- the kitchen's first door.
follows :: RoomRig -> RoomRig -> IO ()
follows kitchen lab = do
  c <- dial (rrMachine kitchen)
  r <- ask' c (followVerb <> " 127.0.0.1:" <> B.pack (show (rrMachine lab)))
  r `shouldBe` ["OK"]
  closeConn c

-- | Whether an answer is a refusal.
refused :: [B.ByteString] -> Bool
refused ls = case ls of
  (l : _) -> B.isPrefixOf "ACK" l
  [] -> False

-- | A case that must be over in ten seconds. Every case here waits on
-- sockets, and one that waits for ever would hold up the whole build;
-- this way it fails and says so.
quick :: String -> IO () -> Spec
quick name body = it name $ do
  r <- timeout 10000000 body
  r `shouldBe` Just ()

levels :: [Event] -> [Int]
levels es = [n | Asked _ (Level n) <- es]

spec :: Spec
spec = do
  quick "answers for this machine's MPD while the room follows nobody" $ do
    kitchen <- room "kitchen" 20
    c <- dial (rrRoom kitchen)
    song <- ask' c "currentsong"
    song `shouldContain` ["Title: in the kitchen"]
    g <- ask' c "getvol"
    g `shouldBe` ["volume: 20", "OK"]
    saw <- readTVarIO (rrSeen kitchen)
    saw `shouldContain` ["currentsong"]

  quick "answers for the room it follows, with its own level" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    kitchen `follows` lab
    c <- dial (rrRoom kitchen)
    song <- ask' c "currentsong"
    song `shouldContain` ["Title: in the lab"]
    st <- ask' c "status"
    st `shouldContain` ["volume: 20"]
    st `shouldNotContain` ["volume: 70"]
    st `shouldContain` ["state: play"]
    next <- ask' c "next"
    next `shouldBe` ["OK"]
    labSaw <- readTVarIO (rrSeen lab)
    labSaw `shouldContain` ["next"]
    kitchenSaw <- readTVarIO (rrSeen kitchen)
    kitchenSaw `shouldNotContain` ["next"]
    kitchenSaw `shouldNotContain` ["currentsong"]

  quick "keeps the level in its own room while it follows" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    kitchen `follows` lab
    c <- dial (rrRoom kitchen)
    r <- ask' c "setvol 33"
    r `shouldBe` ["OK"]
    g <- ask' c "getvol"
    g `shouldBe` ["volume: 33", "OK"]
    mine <- readTVarIO (rrPosted kitchen)
    levels mine `shouldBe` [33]
    theirs <- readTVarIO (rrPosted lab)
    levels theirs `shouldBe` []
    labSaw <- readTVarIO (rrSeen lab)
    filter (B.isPrefixOf "setvol") labSaw `shouldBe` []
    labLevel <- readTVarIO (rrTarget lab)
    labLevel `shouldBe` 70

  quick "disconnects the room's clients when whom it follows changes, and not the machine's" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    atDoor <- dial (rrRoom kitchen)
    atMachine <- dial (rrMachine kitchen)
    first <- ask' atDoor "currentsong"
    first `shouldContain` ["Title: in the kitchen"]
    kitchen `follows` lab
    gone <- recvLine 65536 atDoor
    gone `shouldBe` Nothing
    still <- ask' atMachine "currentsong"
    still `shouldContain` ["Title: in the kitchen"]
    back <- dial (rrRoom kitchen)
    then' <- ask' back "currentsong"
    then' `shouldContain` ["Title: in the lab"]

  quick "goes back to its own MPD when it follows nobody again" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    kitchen `follows` lab
    c <- dial (rrRoom kitchen)
    _ <- ask' c "currentsong"
    m <- dial (rrMachine kitchen)
    off <- ask' m (followVerb <> " off")
    off `shouldBe` ["OK"]
    gone <- recvLine 65536 c
    gone `shouldBe` Nothing
    back <- dial (rrRoom kitchen)
    song <- ask' back "currentsong"
    song `shouldContain` ["Title: in the kitchen"]

  quick "does not disconnect anybody when told the same room again" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    kitchen `follows` lab
    c <- dial (rrRoom kitchen)
    kitchen `follows` lab
    song <- ask' c "currentsong"
    song `shouldContain` ["Title: in the lab"]

  quick "refuses the Conductor's own commands at the room's door" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    c <- dial (rrRoom kitchen)
    y <- ask' c yieldVerb
    y `shouldSatisfy` refused
    g <- ask' c (groupVerb <> " deck off")
    g `shouldSatisfy` refused
    f <- ask' c (followVerb <> " 127.0.0.1:" <> B.pack (show (rrMachine lab)))
    f `shouldSatisfy` refused
    song <- ask' c "currentsong"
    song `shouldContain` ["Title: in the kitchen"]
    kitchen `follows` lab
    c2 <- dial (rrRoom kitchen)
    y2 <- ask' c2 yieldVerb
    y2 `shouldSatisfy` refused
    labSaw <- readTVarIO (rrSeen lab)
    filter (B.isPrefixOf "nixtune_") labSaw `shouldBe` []
    posted <- readTVarIO (rrPosted lab)
    length [() | ClientYield _ <- posted] `shouldBe` 0

  quick "sends a command list to the room it follows, whole, unless it sets a level" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    kitchen `follows` lab
    c <- dial (rrRoom kitchen)
    sendLines c ["command_list_begin", "clear", "add \"a.flac\"", "play 0", "command_list_end"]
    r <- answer c
    r `shouldBe` ["OK"]
    labSaw <- readTVarIO (rrSeen lab)
    labSaw `shouldContain` ["command_list_begin", "clear", "add \"a.flac\"", "play 0", "command_list_end"]
    sendLines c ["command_list_begin", "setvol 90", "play 0", "command_list_end"]
    r2 <- answer c
    r2 `shouldSatisfy` refused
    labSaw2 <- readTVarIO (rrSeen lab)
    filter (B.isPrefixOf "setvol") labSaw2 `shouldBe` []
    mine <- readTVarIO (rrPosted kitchen)
    levels mine `shouldBe` []
    -- The connection is still good after the refusal.
    song <- ask' c "currentsong"
    song `shouldContain` ["Title: in the lab"]

  quick "wakes an idle for the followed room's changes and for its own level" $ do
    kitchen <- room "kitchen" 20
    lab <- room "lab" 70
    kitchen `follows` lab
    c <- dial (rrRoom kitchen)
    sendLines c ["idle player mixer"]
    threadDelay 50000
    atomically (modifyTVar' (rrWake lab) (+ 1))
    r <- answer c
    r `shouldBe` ["changed: player", "OK"]
    sendLines c ["idle player mixer"]
    threadDelay 50000
    other <- dial (rrRoom kitchen)
    _ <- ask' other "setvol 44"
    r2 <- answer c
    r2 `shouldBe` ["changed: mixer", "OK"]
    sendLines c ["idle player"]
    threadDelay 50000
    _ <- ask' other "setvol 45"
    threadDelay 50000
    sendLines c ["noidle"]
    r3 <- answer c
    r3 `shouldBe` ["OK"]

  quick "puts the level in a status, replacing the volume or adding one" $ do
    withLevel 12 ["volume: 80", "state: play"] `shouldBe` ["volume: 12", "state: play"]
    withLevel 12 ["state: stop"] `shouldBe` ["volume: 12", "state: stop"]

  quick "refuses a follow it cannot read, at the first door" $ do
    kitchen <- room "kitchen" 20
    m <- dial (rrMachine kitchen)
    r <- ask' m (followVerb <> " nowhere")
    r `shouldSatisfy` refused
    r2 <- ask' m (followVerb <> " lab.lan:notaport")
    r2 `shouldSatisfy` refused
    c <- dial (rrRoom kitchen)
    song <- ask' c "currentsong"
    song `shouldContain` ["Title: in the kitchen"]
