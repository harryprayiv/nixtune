-- | The worker against a pretend MPD that closes its clients, as MPD
-- does to one that has been silent for connection_timeout.
module MpdLinkSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, void)
import Data.ByteString.Char8 qualified as B
import Network.Socket
import Nixtune.Deck.Engine
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..), spawnWorkerWith)
import Test.Hspec

-- | A pretend MPD: OK to everything but "previous", a status when
-- asked, and it remembers every line it was sent. `hangUp` ends every
-- client it has, from its own side, without a word.
--
-- A socket is closed only by the thread that reads it. `hangUp` shuts
-- the connection down, which the client sees as MPD going away and the
-- reading thread sees as the end of its stream; that thread then
-- closes the socket. Closing it from another thread while the reader
-- waits takes the descriptor from under the wait, and the runtime
-- prints "threadWait: invalid argument (Bad file descriptor)" into the
-- test's output for a thread nobody was watching.
data Fake = Fake
  { fakePort :: Int
  , fakeSeen :: TVar [B.ByteString]
  , hangUp :: IO ()
  }

fake :: IO Fake
fake = do
  seen <- newTVarIO []
  clients <- newTVarIO []
  s <- socket AF_INET Stream defaultProtocol
  setSocketOption s ReuseAddr 1
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen s 8
  port <- socketPort s
  void $ forkIO $ forever $ do
    (cs, _) <- accept s
    atomically (modifyTVar' clients (cs :))
    void $ forkIO $ quietly $ flip finally (quietly (close cs)) $ do
      c <- wrap cs
      sendLines c ["OK MPD 0.24.0"]
      let loop inList = do
            ml <- recvLine 65536 c
            case ml of
              Nothing -> pure ()
              Just l -> do
                atomically (modifyTVar' seen (<> [l]))
                case B.words l of
                  ["command_list_begin"] -> loop True
                  ["command_list_end"] -> sendLines c ["OK"] >> loop False
                  _ | inList -> loop True
                  ("status" : _) -> sendLines c ["state: play", "songid: 5", "OK"] >> loop False
                  -- Read, and then gone without an answer.
                  ["previous"] -> shutdown cs ShutdownBoth
                  _ -> sendLines c ["OK"] >> loop False
      loop False
  let hang = do
        cs <- atomically (swapTVar clients [])
        -- One that has already ended is closed, and refuses this.
        mapM_ (\c -> quietly (shutdown c ShutdownBoth)) cs
  pure (Fake (fromIntegral port) seen hang)

-- | Run something whose failure is not the test's business: a client
-- that went first.
quietly :: IO () -> IO ()
quietly act = void (try act :: IO (Either SomeException ()))

-- | The next event the worker posts, or Nothing after two seconds.
next :: TQueue Event -> IO (Maybe Event)
next q = do
  late <- registerDelay 2000000
  atomically ((Just <$> readTQueue q) `orElse` (readTVar late >>= check >> pure Nothing))

skip :: CutJob
skip = CutJob {cjFraming = Bare, cjLines = ["next"], cjResume = Nothing}

spec :: Spec
spec = do
  it "runs a cut, once, on a connection MPD closed while the worker was silent" $ do
    f <- fake
    q <- newTQueueIO
    run <- spawnWorkerWith 0 (Addr "127.0.0.1" (fakePort f)) (atomically . writeTQueue q)
    -- A poll opens the worker's connection, as the first one after a
    -- start does.
    run (JobId 1) DoPoll
    first <- next q
    case first of
      Just (Polled (JobId 1) (Right _)) -> pure ()
      other -> expectationFailure ("the poll: " <> show other)
    -- MPD's connection_timeout.
    hangUp f
    threadDelay 50000
    run (JobId 2) (DoCut skip)
    second <- next q
    case second of
      Just (Finished (JobId 2) (Right r)) -> crError r `shouldBe` Nothing
      other -> expectationFailure ("the cut: " <> show other)
    seen <- readTVarIO (fakeSeen f)
    length (filter (== "next") seen) `shouldBe` 1

  it "does not run a cut again when MPD goes after reading it" $ do
    f <- fake
    q <- newTQueueIO
    run <- spawnWorkerWith 0 (Addr "127.0.0.1" (fakePort f)) (atomically . writeTQueue q)
    run (JobId 1) DoPoll
    _ <- next q
    -- The pretend MPD reads "previous" and hangs up without an answer,
    -- so the cut may have run and must not be sent again.
    run (JobId 2) (DoCut skip {cjLines = ["previous"]})
    r <- next q
    case r of
      Just (Finished (JobId 2) (Left why)) -> why `shouldSatisfy` B.isPrefixOf "MPD connection failed"
      other -> expectationFailure ("the cut: " <> show other)
    -- The next job has a connection again.
    run (JobId 3) (DoCut skip)
    r' <- next q
    case r' of
      Just (Finished (JobId 3) (Right _)) -> pure ()
      other -> expectationFailure ("the cut after it: " <> show other)
    seen <- readTVarIO (fakeSeen f)
    length (filter (== "previous") seen) `shouldBe` 1