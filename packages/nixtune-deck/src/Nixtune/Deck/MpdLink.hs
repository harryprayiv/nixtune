-- | The deck's own connections to MPD: the worker, which carries out the
-- engine's MPD work one job at a time, and the watcher, which waits in
-- idle and reports what changed. Plus the reading of a whole reply,
-- binary parts included, which the Conductor uses too.
module Nixtune.Deck.MpdLink
  ( Addr (..)
  , connectTcp
  , ipv4First
  , firstThatWorks
  , openMpd
  , ask
  , Reply (..)
  , readReply
  , spawnWorker
  , spawnWorkerWith
  , provenFor
  , spawnWatcher
  , lineMost
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracketOnError, try)
import Control.Monad (forever, void)
import Data.ByteString.Char8 qualified as B
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket
import Nixtune.Deck.Engine (CutJob (..), CutResult (..), Event (..), Framing (..), JobId, Work (..))
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdText

-- | A host and port.
data Addr = Addr
  { -- | The host name or address.
    addrHost :: String
  , -- | The port.
    addrPort :: Int
  }
  deriving stock (Eq, Show)

-- | The longest line the deck reads from MPD or a client: MPD's own
-- limit for a request line is far less, and a reply line holding a long
-- tag is still well under this.
lineMost :: Int
lineMost = 1024 * 1024

-- | A TCP connection to the host: each address it resolves to is tried
-- in turn, the IPv4 ones first, and the first that connects is the
-- connection. A name on a network that also hands out IPv6 addresses
-- resolves to both kinds, often IPv6 first, and the Conductor of another
-- room listens on IPv4 only, so taking the first address alone was
-- refused there (2026-12-30: the room's port closed every client while
-- the room followed another). With no address that connects, the error
-- is the last one's.
connectTcp :: Addr -> IO Socket
connectTcp (Addr host port) = do
  let hints = defaultHints {addrSocketType = Stream}
  infos <- getAddrInfo (Just hints) (Just host) (Just (show port))
  case ipv4First infos of
    [] -> ioError (userError ("no address for " <> host))
    ais -> firstThatWorks (map dial ais)
  where
    dial ai =
      bracketOnError (socket (addrFamily ai) (addrSocketType ai) (addrProtocol ai)) close $ \s -> do
        setSocketOption s NoDelay 1
        connect s (addrAddress ai)
        pure s

-- | The same addresses with the IPv4 ones moved to the front, each kind
-- in the order it came.
ipv4First :: [AddrInfo] -> [AddrInfo]
ipv4First ais = filter ((== AF_INET) . addrFamily) ais <> filter ((/= AF_INET) . addrFamily) ais

-- | The result of the first action that does not fail. When all fail,
-- the failure is the last one's. The list is not empty.
firstThatWorks :: [IO a] -> IO a
firstThatWorks [] = ioError (userError "nothing to try")
firstThatWorks [x] = x
firstThatWorks (x : xs) = do
  r <- try x
  case r of
    Right a -> pure a
    Left (_ :: SomeException) -> firstThatWorks xs

-- | A connection to MPD with its greeting read.
openMpd :: Addr -> IO Conn
openMpd a = do
  c <- connectTcp a >>= wrap
  greeting <- recvLine lineMost c
  case greeting of
    Just g | B.isPrefixOf "OK MPD " g -> pure c
    _ -> closeConn c >> ioError (userError "MPD did not greet")

-- | A whole reply: its bytes exactly as MPD sent them, its lines (for the
-- deck's own reading; binary parts are left out), and the ACK line if
-- MPD refused.
data Reply = Reply
  { replyRaw :: B.ByteString
  , replyLines :: [B.ByteString]
  , replyAck :: Maybe B.ByteString
  }

-- | Read one reply through its OK or ACK. Nothing if the connection ends
-- first.
readReply :: Conn -> IO (Maybe Reply)
readReply c = go [] []
  where
    go raw ls = do
      ml <- recvLine lineMost c
      case ml of
        Nothing -> pure Nothing
        Just l
          | isOk l -> done (l : raw) ls Nothing
          | isAck l -> done (l : raw) ls (Just l)
          | Just n <- binaryLength l -> do
              body <- recvExactly (n + 1) c
              case body of
                Nothing -> pure Nothing
                Just b -> go (B.take n b : l : raw) ls
          | otherwise -> go (l : raw) (l : ls)
    done raw ls ack = pure (Just (Reply (B.concat [x <> "\n" | x <- reverse raw]) (reverse ls) ack))

-- | Send lines and read the reply's lines, or why it failed.
ask :: Conn -> [B.ByteString] -> IO (Either B.ByteString [B.ByteString])
ask c ls = do
  sendLines c ls
  r <- readReply c
  pure $ case r of
    Nothing -> Left "MPD closed the connection"
    Just (Reply _ _ (Just ack)) -> Left ack
    Just (Reply _ body Nothing) -> Right body

-- | Send lines and read the reply's lines, or MPD's refusal. Unlike
-- 'ask', a connection that ends before the reply is thrown, so the
-- worker sees it as a failed connection and not as an answer.
asking :: Conn -> [B.ByteString] -> IO (Either B.ByteString [B.ByteString])
asking c ls = do
  sendLines c ls
  r <- readReply c
  case r of
    Nothing -> ioError (userError "MPD closed the connection")
    Just (Reply _ _ (Just ack)) -> pure (Left ack)
    Just (Reply _ body Nothing) -> pure (Right body)

-- | How long after an answer the worker's connection is taken to be
-- alive without asking, in milliseconds. MPD's connection_timeout is
-- sixty seconds unless configured, so one second is far inside it.
provenFor :: Int
provenFor = 1000

-- | The worker: one connection, one job at a time, in order.
--
-- THE CONNECTION IS PROVEN BEFORE A JOB USES IT. MPD closes a client
-- that has sent nothing for connection_timeout (sixty seconds unless
-- configured), and the worker is silent whenever MPD is not playing:
-- the engine polls only while it plays. A write to a connection MPD
-- has closed succeeds, because the kernel takes the bytes, and the
-- failure shows only at the read. So a cut written to such a
-- connection looked sent, could not be tried again without the risk of
-- running twice, and was reported to the page as "MPD connection
-- failed: user error (MPD closed the connection)" although MPD had
-- never seen it. That was every first press after a minute's pause.
--
-- A connection that has not answered within 'provenFor' is therefore
-- asked for a ping first. No answer means a new connection, and the
-- job goes out on that one. A ping is not a cut, so nothing is run
-- twice.
--
-- A job that still fails because its connection went is tried once
-- more on a new one; a cut only if it never reached the wire, so a cut
-- is never run twice.
spawnWorker :: Addr -> (Event -> IO ()) -> IO (JobId -> Work -> IO ())
spawnWorker = spawnWorkerWith provenFor

-- | 'spawnWorker', with how long an answer proves the connection for,
-- in milliseconds. The tests give 0, so every job proves it.
spawnWorkerWith :: Int -> Addr -> (Event -> IO ()) -> IO (JobId -> Work -> IO ())
spawnWorkerWith proven addr post = do
  jobs <- newTQueueIO
  conn <- newIORef Nothing
  answered <- newIORef (0 :: Word64)
  let nowMs = (`div` 1000000) <$> getMonotonicTimeNSec
      touch = nowMs >>= writeIORef answered
      drop' = do
        old <- readIORef conn
        mapM_ (\c -> void (try (closeConn c) :: IO (Either SomeException ()))) old
        writeIORef conn Nothing
      fresh = do
        drop'
        c <- openMpd addr
        writeIORef conn (Just c)
        touch
        pure c
      -- The connection for the next job: the one held when it has
      -- answered lately or answers a ping now, a new one otherwise.
      live = do
        held <- readIORef conn
        case held of
          Nothing -> fresh
          Just c -> do
            now <- nowMs
            at <- readIORef answered
            if now - at < fromIntegral proven
              then pure c
              else do
                r <- try (asking c ["ping"]) :: IO (Either SomeException (Either B.ByteString [B.ByteString]))
                case r of
                  Right (Right _) -> touch >> pure c
                  _ -> fresh
      failed e = do
        drop'
        pure (Left (B.pack ("MPD connection failed: " <> show (e :: SomeException))))
      -- Run f, and once more on a new connection if it threw and
      -- mayRepeat says it may.
      attempt :: IO Bool -> (Conn -> IO a) -> IO (Either B.ByteString a)
      attempt mayRepeat f = do
        r1 <- try (live >>= f)
        case r1 of
          Right a -> touch >> pure (Right a)
          Left e1 -> do
            again <- mayRepeat
            if not again
              then failed e1
              else do
                r2 <- try (fresh >>= f)
                case r2 of
                  Right a -> touch >> pure (Right a)
                  Left e2 -> failed e2
      done = either Left (const (Right (CutResult "OK\n" Nothing Nothing)))
  void $ forkIO $ forever $ do
    (job, work) <- atomically (readTQueue jobs)
    case work of
      DoCut cj -> do
        sent <- newIORef False
        r <- attempt (not <$> readIORef sent) (runCut sent cj)
        post (Finished job r)
      DoPoll -> do
        r <- attempt (pure True) (\c -> asking c ["status"] >>= either (ioError . userError . B.unpack) pure)
        post (Polled job (parseStatus <$> r))
      -- MPD's refusal of either is not a failure of the job: a card
      -- with no mixer refuses setvol, and the level is the deck's.
      DoCrossfade n -> do
        r <- attempt (pure True) (\c -> asking c ["crossfade " <> B.pack (show n)])
        post (Finished job (done r))
      DoVolume n -> do
        r <- attempt (pure True) (\c -> asking c ["setvol " <> B.pack (show n)])
        post (Finished job (done r))
  pure (\j w -> atomically (writeTQueue jobs (j, w)))

-- | A cut on the worker's connection: the lines, then MPD's status, then
-- (when MPD is paused afterwards and the cut asks for it) MPD put back
-- where the room was.
runCut :: IORef Bool -> CutJob -> Conn -> IO CutResult
runCut sent cj c = do
  let wire = case cjFraming cj of
        Listed ok -> (if ok then "command_list_ok_begin" else "command_list_begin") : cjLines cj <> ["command_list_end"]
        Bare -> commandList False (cjLines cj)
  sendLines c wire
  writeIORef sent True
  mr <- readReply c
  case mr of
    Nothing -> ioError (userError "MPD closed the connection")
    Just r -> do
      st <- ask c ["status"]
      let status = either (const Nothing) (Just . parseStatus) st
      case (cjResume cj, status) of
        (Just (songId, at), Just s) | stState s == Paused ->
          void (ask c ["seekid " <> B.pack (show songId) <> " " <> showSeconds at])
        _ -> pure ()
      pure (CutResult (replyRaw r) (replyAck r) status)

-- | The watcher: waits in idle for the player, its options and the
-- queue, and reports MPD's status and current song after each change.
-- Reports the link going up and down, and keeps trying to reconnect.
spawnWatcher :: Addr -> (Event -> IO ()) -> IO ()
spawnWatcher addr post = void $ forkIO $ forever $ do
  r <- try $ do
    c <- openMpd addr
    post (Link True)
    let once = do
          st <- ask c ["status"] >>= either (ioError . userError . B.unpack) pure
          cur <- ask c ["currentsong"] >>= either (ioError . userError . B.unpack) pure
          post (Report (parseStatus st) (if null cur then Nothing else Just (B.concat [l <> "\n" | l <- cur])))
    once
    forever $ do
      _ <- ask c ["idle player options playlist"] >>= either (ioError . userError . B.unpack) pure
      once
  case r :: Either SomeException () of
    _ -> post (Link False)
  threadDelay 1000000