-- | How MPD's sound reaches the deck.
--
-- MPD's output is a pipe output: MPD runs a command and writes raw
-- samples to its standard input. The command is @nixtune-deck feed@,
-- which connects to the deck's feed socket, hands the deck that standard
-- input (the read end of MPD's pipe) as a file descriptor, and exits. The
-- deck then reads MPD's pipe directly, with nothing in between.
--
-- MPD's pipe output has no clock of its own: it writes as fast as the
-- deck reads. So the deck decides how far ahead of the room MPD runs, by
-- how much it reads ('Grant'). The pipe itself is shrunk to 16 KiB so
-- little sound waits in it, which keeps what is in flight at a cut small.
--
-- One feed at a time, in the order MPD opened them: MPD opens its output
-- again after a pause, and the old pipe is read to its end before the
-- new one.
module Nixtune.Deck.Feed
  ( FeedEvent (..)
  , serveFeed
  , feedMain
  , spawnReader
  , pipeBytes
  ) where

import Control.Concurrent (forkIO, threadWaitReadSTM)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forever, unless, void)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.IORef (newIORef, readIORef, writeIORef)
import Foreign.C.Error (Errno (..), eAGAIN, eINTR, eWOULDBLOCK, getErrno)
import Foreign.C.Types (CInt (..))
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket
import Nixtune.Deck.Engine (Grant (..))
import System.Directory (removeFile)
import System.Posix.Internals (c_close, c_fcntl_write, c_read, setNonBlockingFD)
import System.Posix.Types (Fd (..))
import System.IO (hPutStrLn, stderr)

-- | What the reader tells the deck.
data FeedEvent
  = -- | Sound from MPD.
    FeedChunk BS.ByteString
  | -- | MPD handed over a new pipe: a stream is starting.
    FeedStarted
  | -- | The pipe ended: MPD closed its output.
    FeedStopped
  | -- | The pipe has been emptied, as the deck asked.
    FeedDrained

-- | The size the pipe from MPD is shrunk to.
pipeBytes :: Int
pipeBytes = 16384

-- | Accept MPD's feed commands on a Unix socket and pass on the file
-- descriptor each one brings.
serveFeed :: FilePath -> (CInt -> IO ()) -> IO ()
serveFeed path got = do
  _ <- try (removeFile path) :: IO (Either SomeException ())
  s <- socket AF_UNIX Stream defaultProtocol
  bind s (SockAddrUnix path)
  listen s 8
  void $ forkIO $ forever $ do
    (c, _) <- accept s
    r <- try (recvFd c)
    close c
    case r of
      Right fd | fd >= 0 -> got fd
      Right _ -> pure ()
      Left (_ :: SomeException) -> pure ()

-- | @nixtune-deck feed@: what MPD runs. Hand our standard input to the
-- deck and leave.
feedMain :: FilePath -> IO ()
feedMain path =
  bracket (socket AF_UNIX Stream defaultProtocol) close $ \s -> do
    connect s (SockAddrUnix path)
    sendFd s 0

data Read' = Got BS.ByteString | Eof | Again | Broken

-- | Read up to n bytes without blocking.
readSome :: CInt -> Int -> IO Read'
readSome fd n = do
  result <- newIORef (0, Errno 0)
  bs <- BI.createUptoN n $ \p -> do
    r <- c_read fd p (fromIntegral n)
    err <- if r < 0 then getErrno else pure (Errno 0)
    writeIORef result (fromIntegral r :: Int, err)
    pure (max 0 (fromIntegral r))
  (r, err) <- readIORef result
  pure $
    if r > 0
      then Got bs
      else
        if r == 0
          then Eof
          else if err == eAGAIN || err == eWOULDBLOCK || err == eINTR then Again else Broken

-- | The reader: takes feeds in turn, reads each as the grant allows,
-- hands on whole frames only, drains on request, and says when a feed
-- starts and stops.
spawnReader ::
  -- | Bytes per frame, and bytes per second of MPD's stream.
  (Int, Int) ->
  -- | Feeds, as MPD opens them.
  TQueue CInt ->
  TVar Grant ->
  -- | Drain requests: a counter the engine moves forward.
  TVar Int ->
  (FeedEvent -> IO ()) ->
  IO ()
spawnReader (frameBytes, perSecond) feeds grantV drainV post = void $ forkIO $ do
  doneV <- newTVarIO (0 :: Int)
  let -- A drain request not yet answered, taken.
      takeDrain = do
        want <- readTVar drainV
        done <- readTVar doneV
        check (want > done)
        writeTVar doneV want

      -- No feed: drain requests are answered at once, and the next feed
      -- is waited for.
      idle = do
        next <- atomically $ (Right <$> readTQueue feeds) `orElse` (Left <$> takeDrain)
        case next of
          Left () -> post FeedDrained >> idle
          Right fd -> feed fd

      -- A feed that fails while it is read (the descriptor turning bad
      -- under it) ends as though MPD had closed it: the reader goes back
      -- to waiting for the next one rather than ending, so the deck
      -- never stops taking MPD's sound.
      feed fd = do
        setNonBlockingFD fd True
        _ <- c_fcntl_write fd 1031 (fromIntegral pipeBytes) -- F_SETPIPE_SZ
        post FeedStarted
        r <- try ((getMonotonicTimeNSec >>= pump fd BS.empty 0) `finally` void (c_close fd))
        either (\(e :: SomeException) -> hPutStrLn stderr ("nixtune-deck: the feed from MPD failed: " <> show e)) pure r
        post FeedStopped
        idle

      -- part: a partial frame carried over; tokens: bytes real time has
      -- earned while paced.
      pump fd part tokens lastNs = do
        drainNow <- atomically $ (True <$ takeDrain) `orElse` pure False
        if drainNow
          then do
            ended <- drain fd
            post FeedDrained
            if ended then pure () else getMonotonicTimeNSec >>= pump fd BS.empty 0
          else do
            g <- readTVarIO grantV
            now <- getMonotonicTimeNSec
            let earned = min (perSecond `div` 25) (tokens + fromIntegral (now - lastNs) * perSecond `div` 1000000000)
                allowed = case g of
                  Bytes n -> n
                  Paced -> earned
                kept = case g of
                  Paced -> earned
                  Bytes _ -> 0
            if allowed < frameBytes
              then do
                timeout <- registerDelay (case g of Paced -> 5000; Bytes _ -> 1000000)
                atomically $ changed g `orElse` (readTVar timeout >>= check)
                pump fd part kept now
              else do
                (waitReadable, unregister) <- threadWaitReadSTM (Fd fd)
                woke <- atomically $ (True <$ waitReadable) `orElse` (False <$ changed g)
                unregister
                if not woke
                  then pump fd part kept now
                  else do
                    r <- readSome fd (min allowed 65536)
                    case r of
                      Got bs -> do
                        let joined = part <> bs
                            whole = BS.length joined - BS.length joined `mod` frameBytes
                            (out, rest) = BS.splitAt whole joined
                        atomically $ modifyTVar' grantV $ \case
                          Bytes n -> Bytes (max 0 (n - BS.length bs))
                          Paced -> Paced
                        unless (BS.null out) (post (FeedChunk out))
                        pump fd rest (max 0 (kept - BS.length bs)) now
                      Again -> pump fd part kept now
                      Eof -> pure ()
                      Broken -> pure ()

      -- The grant changed from what was read, or a drain is asked for.
      changed g = do
        g' <- readTVar grantV
        want <- readTVar drainV
        done <- readTVar doneV
        check (g' /= g || want > done)

      -- Read and discard what is in the pipe now. True if the feed ended.
      drain fd = do
        r <- readSome fd 65536
        case r of
          Got _ -> drain fd
          Again -> pure False
          Eof -> pure True
          Broken -> pure True
  idle