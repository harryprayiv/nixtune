-- | The room's multiroom stream: where the deck writes its mix while the
-- room feeds a group, for the room's Sendspin server (nixtune-room) to
-- read, stamp and send to every player of the group.
--
-- It is a named pipe, made at boot by the multiroom module. The deck
-- opens it for reading and writing, so the open never waits for a reader
-- and a write never fails for want of one, and writes without blocking:
-- the loop that writes it is the loop that mixes, and it must never wait
-- on another process. A piece the pipe has no room for is dropped whole.
-- Every piece is whole frames and no longer than the kernel writes in
-- one go (PIPE_BUF, 4096 bytes), so the reader never sees part of a
-- frame and stays aligned whatever is dropped.
--
-- A pipe has no clock, so the deck paces itself: each block is written
-- when the frames before it have had their time on the monotonic clock,
-- counted from the first block, which is exact over any length of time.
-- A stall of more than a fifth of a second starts the count again rather
-- than racing to catch up; the server restarts its timeline the same
-- way.
module Nixtune.Deck.StreamOut
  ( StreamOut
  , newStreamOut
  , streamRestart
  , streamWrite
  , piecesOf
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (unless, when)
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BU
import Data.IORef
import Data.Word (Word64)
import Foreign.C.Types (CInt)
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import System.Posix.Internals (c_open, c_write, o_NONBLOCK, o_RDWR, withFilePath)

-- | The stream, its format, and where the pacing stands.
data StreamOut = StreamOut
  { soPath :: FilePath
  , soRate :: Int
  , soFrameBytes :: Int
  , soFd :: IORef (Maybe CInt)
  , -- | When the count began, in ns, and the frames written since.
    soPace :: IORef (Word64, Int)
  , -- | Whether the last piece was dropped, so a run of them is
    -- journalled once.
    soDropping :: IORef Bool
  , soJournal :: String -> IO ()
  }

-- | The stream at a path, with its rate and the bytes of one frame. The
-- pipe is opened with the first write.
newStreamOut :: FilePath -> Int -> Int -> (String -> IO ()) -> IO StreamOut
newStreamOut path rate frameBytes say =
  StreamOut path rate frameBytes <$> newIORef Nothing <*> newIORef (0, 0) <*> newIORef False <*> pure say

-- | The output opened: the pacing starts afresh with the next block.
streamRestart :: StreamOut -> IO ()
streamRestart so = writeIORef (soPace so) (0, 0)

-- | The longest piece written at once: what the kernel writes to a pipe
-- in one go.
pieceMost :: Int
pieceMost = 4096

-- | A block as pieces of whole frames, none longer than 'pieceMost'.
piecesOf :: Int -> BS.ByteString -> [BS.ByteString]
piecesOf frameBytes block
  | BS.null block = []
  | otherwise =
      let n = max frameBytes (pieceMost - pieceMost `mod` frameBytes)
          (a, b) = BS.splitAt n block
       in a : piecesOf frameBytes b

-- | Write one block of whole frames, when its time has come.
streamWrite :: StreamOut -> BS.ByteString -> IO ()
streamWrite so block = do
  let frames = BS.length block `div` soFrameBytes so
  (start, done) <- readIORef (soPace so)
  now <- getMonotonicTimeNSec
  let due = start + fromIntegral done * 1000000000 `div` fromIntegral (soRate so)
      late = now > due + 200000000
  if start == 0 || late
    then writeIORef (soPace so) (now, frames)
    else do
      when (due > now) $ threadDelay (fromIntegral ((due - now) `div` 1000))
      writeIORef (soPace so) (start, done + frames)
  fd <- readIORef (soFd so) >>= maybe (open so) (pure . Just)
  case fd of
    Nothing -> pure ()
    Just f -> mapM_ (piece f) (piecesOf (soFrameBytes so) block)
  where
    piece f p = do
      n <- BU.unsafeUseAsCStringLen p $ \(ptr, len) -> c_write f (castPtr ptr) (fromIntegral len)
      let dropped = fromIntegral n /= BS.length p
      was <- readIORef (soDropping so)
      when (dropped && not was) $
        soJournal so "the room's stream is not being read; its sound is dropped until it is"
      unless (dropped == was) $ writeIORef (soDropping so) dropped

open :: StreamOut -> IO (Maybe CInt)
open so = do
  fd <- withFilePath (soPath so) $ \p -> c_open p (o_RDWR .|. o_NONBLOCK) 0
  if fd < 0
    then do
      was <- readIORef (soDropping so)
      unless was $ soJournal so ("cannot open the room's stream at " <> soPath so)
      writeIORef (soDropping so) True
      pure Nothing
    else do
      writeIORef (soFd so) (Just fd)
      pure (Just fd)
