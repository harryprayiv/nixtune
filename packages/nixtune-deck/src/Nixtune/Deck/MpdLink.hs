-- | The deck's own connections to MPD: the worker, which carries out the
-- engine's MPD work one job at a time, and the watcher, which waits in
-- idle and reports what changed. Plus the reading of a whole reply,
-- binary parts included, which the Conductor uses too.
module Nixtune.Deck.MpdLink
  ( Addr (..)
  , connectTcp
  , openMpd
  , ask
  , Reply (..)
  , readReply
  , spawnWorker
  , spawnWatcher
  , lineMost
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracketOnError, try)
import Control.Monad (forever, void)
import Data.ByteString.Char8 qualified as B
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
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

-- | A TCP connection to the first address the host resolves to.
connectTcp :: Addr -> IO Socket
connectTcp (Addr host port) = do
  let hints = defaultHints {addrSocketType = Stream}
  infos <- getAddrInfo (Just hints) (Just host) (Just (show port))
  case infos of
    [] -> ioError (userError ("no address for " <> host))
    (ai : _) ->
      bracketOnError (socket (addrFamily ai) (addrSocketType ai) (addrProtocol ai)) close $ \s -> do
        setSocketOption s NoDelay 1
        connect s (addrAddress ai)
        pure s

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

-- | The worker: one connection, one job at a time, in order. A job that
-- fails because the connection had gone stale is tried once more on a
-- fresh one; a cut is retried only if it never reached MPD, so a cut
-- is never run twice.
spawnWorker :: Addr -> (Event -> IO ()) -> IO (JobId -> Work -> IO ())
spawnWorker addr post = do
  jobs <- newTQueueIO
  conn <- newIORef Nothing
  let fresh = do
        old <- readIORef conn
        mapM_ (\c -> void (try (closeConn c) :: IO (Either SomeException ()))) old
        writeIORef conn Nothing
        c <- openMpd addr
        writeIORef conn (Just c)
        pure c
      current = readIORef conn >>= maybe fresh pure
      failed e = do
        writeIORef conn Nothing
        pure (Left (B.pack ("MPD connection failed: " <> show (e :: SomeException))))
      -- Run f, and once more on a fresh connection if it threw and
      -- again says it may.
      attempt :: IO Bool -> (Conn -> IO a) -> IO (Either B.ByteString a)
      attempt mayRepeat f = do
        r1 <- try (current >>= f)
        case r1 of
          Right a -> pure (Right a)
          Left e1 -> do
            again <- mayRepeat
            if not again
              then failed e1
              else do
                r2 <- try (fresh >>= f)
                either failed (pure . Right) r2
  void $ forkIO $ forever $ do
    (job, work) <- atomically (readTQueue jobs)
    case work of
      DoCut cj -> do
        sent <- newIORef False
        r <- attempt (not <$> readIORef sent) (runCut sent cj)
        post (Finished job r)
      DoPoll -> do
        r <- attempt (pure True) (\c -> ask c ["status"] >>= either (ioError . userError . B.unpack) pure)
        post (Polled job (parseStatus <$> r))
      DoCrossfade n -> do
        r <- attempt (pure True) (\c -> ask c ["crossfade " <> B.pack (show n)])
        post (Finished job (either Left (const (Right (CutResult "OK\n" Nothing Nothing))) r))
      DoVolume n -> do
        r <- attempt (pure True) (\c -> ask c ["setvol " <> B.pack (show n)])
        post (Finished job (either Left (const (Right (CutResult "OK\n" Nothing Nothing))) r))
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