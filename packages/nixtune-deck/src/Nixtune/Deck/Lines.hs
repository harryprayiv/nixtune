-- | A socket read a line at a time, with a limit on how long a line may
-- be, plus exact reads for MPD's binary replies.
module Nixtune.Deck.Lines
  ( Conn
  , connSocket
  , wrap
  , recvLine
  , recvExactly
  , sendBytes
  , sendLines
  , closeConn
  , TooLong (..)
  ) where

import Control.Exception (Exception, throwIO)
import Data.ByteString.Char8 qualified as B
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Network.Socket (Socket, close)
import Network.Socket.ByteString (recv, sendAll)

-- | A connection read a line at a time.
data Conn = Conn
  { -- | The socket.
    connSocket :: Socket
  , -- | What has been read and not yet taken.
    connBuf :: IORef B.ByteString
  }

-- | A line longer than the limit: the peer is not speaking the protocol.
newtype TooLong = TooLong Int deriving stock (Show)

instance Exception TooLong

-- | A connection on a socket, with nothing read yet.
wrap :: Socket -> IO Conn
wrap s = Conn s <$> newIORef B.empty

-- | The next line without its newline, or Nothing at the end of the
-- stream. A carriage return before the newline is dropped too.
recvLine :: Int -> Conn -> IO (Maybe B.ByteString)
recvLine most c = go
  where
    go = do
      buf <- readIORef (connBuf c)
      case B.elemIndex '\n' buf of
        Just i -> do
          writeIORef (connBuf c) (B.drop (i + 1) buf)
          let l = B.take i buf
          pure (Just (if not (B.null l) && B.last l == '\r' then B.init l else l))
        Nothing
          | B.length buf > most -> throwIO (TooLong most)
          | otherwise -> do
              more <- recv (connSocket c) 65536
              if B.null more
                then pure Nothing
                else writeIORef (connBuf c) (buf <> more) >> go

-- | Exactly n bytes, or Nothing if the stream ends first.
recvExactly :: Int -> Conn -> IO (Maybe B.ByteString)
recvExactly n c = go
  where
    go = do
      buf <- readIORef (connBuf c)
      if B.length buf >= n
        then do
          writeIORef (connBuf c) (B.drop n buf)
          pure (Just (B.take n buf))
        else do
          more <- recv (connSocket c) 65536
          if B.null more then pure Nothing else writeIORef (connBuf c) (buf <> more) >> go

-- | Bytes, as they are.
sendBytes :: Conn -> B.ByteString -> IO ()
sendBytes c = sendAll (connSocket c)

-- | Lines, each with a newline, in one write.
sendLines :: Conn -> [B.ByteString] -> IO ()
sendLines c ls = sendAll (connSocket c) (B.concat [l <> "\n" | l <- ls])

-- | Close the connection.
closeConn :: Conn -> IO ()
closeConn = close . connSocket