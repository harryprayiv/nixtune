-- | room.json as nix/module/multiroom.nix writes it. The module and the
-- daemon are built apart, so the keys the module writes are checked here
-- against the keys the daemon reads: an unknown or missing key is a
-- refusal to start.
module ConfigSpec (spec) where

import Data.ByteString.Lazy.Char8 qualified as Lazy
import Generators (kitchen)
import Nixtune.Room.Config
import Nixtune.Room.Outputs (Routing (..))
import Nixtune.Sendspin.Audio (Container (..), StreamFormat (..))
import Test.Hspec

-- | What the module writes for a room whose deck carries the sound.
roomJson :: String -> String -> String
roomJson routing' container' =
  unlines
    [ "{"
    , "  \"room\": \"kitchen\","
    , "  \"peers\": {"
    , "    \"kitchen\": {\"host\": \"nixtune.lan\", \"port\": 80, \"path\": \"/room\", \"outputDelayMs\": 0,"
    , "                \"serverKey\": \"k1\", \"playerKey\": \"k2\"},"
    , "    \"lab\": {\"host\": \"labtunes.lan\", \"port\": 80, \"path\": \"/room\", \"outputDelayMs\": 3,"
    , "            \"serverKey\": \"k3\", \"playerKey\": \"k4\"}"
    , "  },"
    , "  \"acoustics\": {\"kitchen\": {\"lab\": 9}},"
    , "  \"timing\": {\"audienceGraceMs\": 10000, \"orphanTimeoutMs\": 180000, \"playerReadyTimeoutMs\": 10000,"
    , "             \"maxSuspensionMs\": 1800000, \"reconcileIntervalMs\": 2000, \"peerTimeoutMs\": 2000},"
    , "  \"listen\": {\"websocketHost\": \"127.0.0.1\", \"websocketPort\": 8605, \"controlSocket\": \"/run/nixtune-room/control.sock\"},"
    , "  \"mpd\": {\"host\": \"127.0.0.1\", \"port\": 6600, \"alsaOutput\": \"sndrpihifiberry\", \"fifoOutput\": \"multiroom\","
    , "          \"routing\": \"" <> routing' <> "\"},"
    , "  \"secrets\": {\"serverKey\": \"/run/secrets/a\", \"playerKey\": \"/run/secrets/b\", \"serverPsks\": {}, \"playerPsks\": {}},"
    , "  \"sendspin\": {\"playerPort\": 8928, \"playerPath\": \"/sendspin\", \"fifo\": \"/run/nixtune-room/fifo\","
    , "               \"format\": \"44100:24:2\", \"container\": \"" <> container' <> "\"}"
    , "}"
    ]

spec :: Spec
spec = describe "room.json" $ do
  it "reads a room whose deck carries the sound" $ do
    let r = decodeConfig (Lazy.pack (roomJson "conductor" "s32"))
    fmap room r `shouldBe` Right kitchen
    fmap (mpdRouting . mpd) r `shouldBe` Right ByConductor
    fmap (container . sendspin) r `shouldBe` Right FullScale32
    fmap (streamFormat . sendspin) r `shouldBe` Right (StreamFormat 44100 24 2)
  it "reads a room where MPD writes the card" $ do
    let r = decodeConfig (Lazy.pack (roomJson "outputs" "s24in32"))
    fmap (mpdRouting . mpd) r `shouldBe` Right ByOutputs
    fmap (container . sendspin) r `shouldBe` Right Low24In32
  it "refuses a routing or a container it does not know" $ do
    decodeConfig (Lazy.pack (roomJson "deck" "s32")) `shouldSatisfy` either (const True) (const False)
    decodeConfig (Lazy.pack (roomJson "conductor" "float")) `shouldSatisfy` either (const True) (const False)
