-- | The real Sendspin server on a room with a renderer for its group,
-- with no players: what is checked is that the renderer's pipe is
-- always being read, whether or not the stream is the renderer's, so a
-- renderer never blocks on it, and that the server says when the
-- stream changes hands. What a player hears of it is the rehearsal's
-- to check, and the rooms'.
module RendererSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, replicateM_)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import Generators
import Nixtune.Room.Clock (Millis (..))
import Nixtune.Room.Config
import Nixtune.Room.Keys
import Nixtune.Room.Outputs (Routing (..))
import Nixtune.Room.Server (SendspinServer (..))
import Nixtune.Sendspin.Audio (Container (..), StreamFormat (..))
import Nixtune.Sendspin.PskId (base64Url)
import Nixtune.Sendspin.Server qualified as Server
import System.Directory (doesPathExist)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, openBinaryFile)
import System.Timeout (timeout)
import TempDir (withTempDir)
import Test.Hspec

-- | The kitchen as a room with a renderer's pipe, its server's key
-- written where a secret would be.
kitchenWithRenderer :: FilePath -> IO RoomConfig
kitchenWithRenderer dir = do
  hk <- generateHome home
  let public field r = maybe "" (base64Url . identityPublic) (Map.lookup r (field hk))
      peer r = PeerConfig "127.0.0.1" 80 "/room" (Millis 0) (public servers r) (public players r)
  TextIO.writeFile (dir </> "server-key") (maybe "" (base64Url . identitySecret) (Map.lookup kitchen (servers hk)))
  pure
    RoomConfig
      { room = kitchen
      , peerConfigs = Map.fromList [(r, peer r) | r <- home]
      , acousticsMs = Map.empty
      , timing = Timing 10000 180000 10000 1800000 2000 15000
      , listen = Listen "127.0.0.1" 0 (dir </> "control.sock")
      , mpd = MpdConfig "127.0.0.1" 6600 "dac" "multiroom" 6600 ByConductor
      , secrets = Secrets (dir </> "server-key") "" Map.empty Map.empty
      , sendspin =
          SendspinConfig 8928 "/sendspin" (dir </> "fifo") (StreamFormat 48000 24 2) FullScale32 (Just (RendererConfig (dir </> "renderer") 1000))
      , roomZone = Nothing
      , stateDir = Nothing
      }

-- | Wait up to two seconds for something to be so.
within :: IO Bool -> IO Bool
within check = isJust <$> timeout 2000000 go
  where
    go = do
      ok <- check
      if ok then pure () else threadDelay 20000 >> go

said :: IORef [Text] -> Text -> IO Bool
said logged what = any (what `Text.isInfixOf`) <$> readIORef logged

spec :: Spec
spec = describe "the renderer's pipe" $ do
  it "is read whether or not the stream is the renderer's, and the server says when the stream changes hands" $
    withTempDir "nixtune-room" $ \dir -> do
      cfg <- kitchenWithRenderer dir
      logged <- newIORef []
      server <- Server.start (\l -> modifyIORef' logged (l :)) cfg (\_ -> pure ())
      let pipe = dir </> "renderer"
          -- 20 ms of 48 kHz stereo in 32-bit samples.
          chunk = ByteString.replicate (960 * 8) 0x11
          -- Far more than a pipe holds: it gets through only if read.
          burst = ByteString.replicate (512 * 1024) 0x22
          write h bytes = ByteString.hPut h bytes >> hFlush h
      within (doesPathExist pipe) `shouldReturn` True
      bracket (openBinaryFile pipe WriteMode) hClose $ \h -> do
        -- Not the renderer's stream: read and dropped.
        timeout 2000000 (write h burst) `shouldReturn` Just ()
        serverRenderer server True
        within (said logged "the stream carries the renderer's sound") `shouldReturn` True
        -- At the pace a renderer writes, with a frame split across two
        -- writes on the way.
        replicateM_ 10 (write h chunk >> threadDelay 20000)
        forM_ [ByteString.take 3 chunk, ByteString.drop 3 chunk] (write h)
        replicateM_ 10 (write h chunk >> threadDelay 20000)
        -- A burst, which no steering can follow: the stream starts afresh.
        timeout 2000000 (write h burst) `shouldReturn` Just ()
        -- Quiet, then sound again.
        threadDelay 300000
        replicateM_ 5 (write h chunk >> threadDelay 20000)
        serverRenderer server False
        within (said logged "the stream carries the room's own sound again") `shouldReturn` True
        timeout 2000000 (write h burst) `shouldReturn` Just ()
      said logged "renderer pipe:" `shouldReturn` False
  it "is not there on a room without a renderer for its group" $
    withTempDir "nixtune-room" $ \dir -> do
      cfg <- kitchenWithRenderer dir
      _ <- Server.start (\_ -> pure ()) cfg {sendspin = (sendspin cfg) {renderer = Nothing}} (\_ -> pure ())
      threadDelay 200000
      doesPathExist (dir </> "renderer") `shouldReturn` False
