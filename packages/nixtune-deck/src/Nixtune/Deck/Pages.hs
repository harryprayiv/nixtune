-- | The pages' side door: one line-based TCP connection per page, which
-- websocat turns into the page's websocket at /volume. Each connection
-- has a reader, which frames the page's requests, and a writer with a
-- bounded outbox; a page that stops reading long enough to fill its
-- outbox is disconnected rather than allowed to hold the deck up.
module Nixtune.Deck.Pages
  ( Pages
  , servePages
  , sendTo
  , broadcast
  , outboxMost
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, unless, void)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Network.Socket
import Nixtune.Deck.Engine (ConnId (..), Event (..), Origin (..))
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..))
import Nixtune.Deck.Requests (frame, newFramer)

-- | Lines a page's outbox holds before the page is let go.
outboxMost :: Int
outboxMost = 256

-- | The longest line a page may send.
pageLineMost :: Int
pageLineMost = 65536

data Out = Out (TBQueue B.ByteString) (TVar Bool)

-- | Every page connected.
newtype Pages = Pages (TVar (M.Map ConnId Out))

-- | Listen on an address for pages, posting what they say as events.
servePages :: Addr -> (Event -> IO ()) -> IO Pages
servePages (Addr host port) post = do
  pages <- newTVarIO M.empty
  next <- newTVarIO (1 :: Int)
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  infos <- getAddrInfo (Just hints) (Just host) (Just (show port))
  ai <- case infos of
    (a : _) -> pure a
    [] -> ioError (userError ("cannot listen on " <> host))
  s <- socket (addrFamily ai) Stream defaultProtocol
  setSocketOption s ReuseAddr 1
  bind s (addrAddress ai)
  listen s 32
  void $ forkIO $ forever $ do
    (cs, _) <- accept s
    cid <- atomically $ do
      n <- readTVar next
      writeTVar next (n + 1)
      pure (ConnId n)
    box <- newTBQueueIO (fromIntegral outboxMost)
    dead <- newTVarIO False
    atomically $ modifyTVar' pages (M.insert cid (Out box dead))
    c <- wrap cs
    let gone = do
          atomically $ do
            modifyTVar' pages (M.delete cid)
            writeTVar dead True
          _ <- try (closeConn c) :: IO (Either SomeException ())
          post (PageClosed cid)
    -- The writer.
    void $ forkIO $ do
      let loop = do
            next' <- atomically $ (Just <$> readTBQueue box) `orElse` (readTVar dead >>= check >> pure Nothing)
            case next' of
              -- Let go of a page that stopped reading.
              Nothing -> void (try (closeConn c) :: IO (Either SomeException ()))
              Just l -> do
                r <- try (sendLines c [l])
                case r of
                  Right () -> loop
                  Left (_ :: SomeException) -> atomically (writeTVar dead True)
      loop
    -- The reader.
    void $ forkIO $ (`finally` gone) $ do
      post (PageOpened cid)
      let loop framer = do
            ml <- try (recvLine pageLineMost c)
            case ml of
              Right (Just l) -> do
                let (framer', out) = frame framer l
                case out of
                  Nothing -> pure ()
                  Just (Right req) -> post (Asked (FromPage cid) req)
                  Just (Left why) -> post (Refused cid why)
                dead' <- readTVarIO dead
                unless dead' (loop framer')
              Right Nothing -> pure ()
              Left (_ :: SomeException) -> pure ()
      loop newFramer
  pure (Pages pages)

-- | Queue a line for one page. A page whose outbox is full is dropped.
sendTo :: Pages -> ConnId -> B.ByteString -> IO ()
sendTo (Pages pages) cid l = atomically $ do
  m <- readTVar pages
  case M.lookup cid m of
    Nothing -> pure ()
    Just o -> offer o l

-- | Queue a line for every page.
broadcast :: Pages -> B.ByteString -> IO ()
broadcast (Pages pages) l = atomically $ do
  m <- readTVar pages
  mapM_ (`offer` l) (M.elems m)

offer :: Out -> B.ByteString -> STM ()
offer (Out box dead) l = do
  full <- isFullTBQueue box
  if full then writeTVar dead True else writeTBQueue box l