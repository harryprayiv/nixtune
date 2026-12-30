-- | Reaching another room when its name resolves to more than one
-- address and not every address has anything listening.
module NetSpec (spec) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forever, void)
import Data.ByteString qualified as ByteString
import Network.Socket qualified as Socket
import Network.WebSockets qualified as WS
import Nixtune.Net (connectFirst, websocketOverPong)
import System.Timeout (timeout)
import Test.Hspec

loopback :: Socket.PortNumber -> Socket.AddrInfo
loopback port =
  Socket.defaultHints
    { Socket.addrFamily = Socket.AF_INET
    , Socket.addrSocketType = Socket.Stream
    , Socket.addrAddress = Socket.SockAddrInet port (Socket.tupleToHostAddress (127, 0, 0, 1))
    }

-- | A listening socket on a port the system picked.
withListener :: (Socket.PortNumber -> IO a) -> IO a
withListener act =
  bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
    Socket.bind s (Socket.addrAddress (loopback 0))
    Socket.listen s 4
    Socket.socketPort s >>= act

-- | A listening socket and its port.
withListenerSocket :: (Socket.Socket -> Socket.PortNumber -> IO a) -> IO a
withListenerSocket act =
  bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
    Socket.bind s (Socket.addrAddress (loopback 0))
    Socket.listen s 4
    Socket.socketPort s >>= act s

-- | A port nothing listens on: bound by the system, then let go.
closedPort :: IO Socket.PortNumber
closedPort = bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
  Socket.bind s (Socket.addrAddress (loopback 0))
  Socket.socketPort s

peerPortOf :: Socket.Socket -> IO Socket.PortNumber
peerPortOf s =
  Socket.getPeerName s >>= \case
    Socket.SockAddrInet port _ -> pure port
    other -> fail ("connected to an address that is not IPv4: " <> show other)

spec :: Spec
spec = describe "connectFirst" $ do
  it "connects to the second address when the first refuses" $ do
    refusing <- closedPort
    withListener $ \open -> do
      port <- bracket (connectFirst [loopback refusing, loopback open]) Socket.close peerPortOf
      port `shouldBe` open
  it "fails when every address refuses" $ do
    a <- closedPort
    b <- closedPort
    (connectFirst [loopback a, loopback b] >>= Socket.close) `shouldThrow` anyIOException

  -- What the server's timing of a room's link rests on
  -- (Nixtune.Sendspin.Connection): a ping sent on the websocket is
  -- answered by the other end, and the answer runs the action given.
  it "runs the action when the other end answers a ping, while something is reading" $ do
    r <- timeout 10000000 $ withListenerSocket $ \listener port -> do
      -- The other end: a websocket that only reads, as a player does. The
      -- library answers pings while it reads.
      server <- forkIO $ void $ (try :: IO () -> IO (Either SomeException ())) $ do
        (s, _) <- Socket.accept listener
        asked <- WS.makePendingConnection s WS.defaultConnectionOptions
        conn <- WS.acceptRequest asked
        forever (void (WS.receiveDataMessage conn))
      answered <- newEmptyMVar
      bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \c -> do
        Socket.connect c (Socket.addrAddress (loopback port))
        got <- websocketOverPong (putMVar answered ()) c "127.0.0.1" (fromIntegral port) "/" $ \conn -> do
          reader <- forkIO (void ((try :: IO () -> IO (Either SomeException ())) (forever (void (WS.receiveDataMessage conn)))))
          WS.sendPing conn ByteString.empty
          v <- timeout 5000000 (takeMVar answered)
          killThread reader
          pure v
        killThread server
        pure got
    r `shouldBe` Just (Just ())
