-- | room.json as nix/module/multiroom.nix writes it. The module and the
-- daemon are built apart, so the keys the module writes are checked here
-- against the keys the daemon reads: an unknown or missing key is a
-- refusal to start.
module ConfigSpec (spec) where

import Data.ByteString.Lazy.Char8 qualified as Lazy
import Data.Either (isLeft)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Generators (kitchen, lab)
import Nixtune.Room.Config
import Nixtune.Room.Outputs (Routing (..))
import Nixtune.Room.Zone (zoneLeader, zoneRooms)
import Nixtune.Sendspin.Audio (Container (..), StreamFormat (..))
import Test.Hspec

-- | What the module writes for a room in no zone.
roomJson :: String -> String -> String
roomJson routing' container' = roomJsonWith routing' container' "null" "null"

-- | The same room with a zone and a renderer's pipe as given, each as
-- the JSON the module writes for it.
roomJsonWith :: String -> String -> String -> String -> String
roomJsonWith routing' container' zone' renderer' =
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
    , "               \"format\": \"44100:24:2\", \"container\": \"" <> container' <> "\","
    , "               \"renderer\": " <> renderer' <> "},"
    , "  \"zone\": " <> zone' <> ","
    , "  \"stateDir\": \"/var/lib/nixtune-room\""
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
  it "takes the other rooms' Conductor port from mpd.peerPort, and the room's own port without it" $ do
    let plain = roomJson "conductor" "s32"
        named = Text.unpack (Text.replace "\"port\": 6600," "\"port\": 6600, \"peerPort\": 6700," (Text.pack plain))
        bad = Text.unpack (Text.replace "\"port\": 6600," "\"port\": 6600, \"peerPort\": 0," (Text.pack plain))
    named `shouldNotBe` plain
    fmap (mpdPeerPort . mpd) (decodeConfig (Lazy.pack plain)) `shouldBe` Right 6600
    fmap (mpdPeerPort . mpd) (decodeConfig (Lazy.pack named)) `shouldBe` Right 6700
    decodeConfig (Lazy.pack bad) `shouldSatisfy` isLeft
  it "reads a room where MPD writes the card" $ do
    let r = decodeConfig (Lazy.pack (roomJson "outputs" "s24in32"))
    fmap (mpdRouting . mpd) r `shouldBe` Right ByOutputs
    fmap (container . sendspin) r `shouldBe` Right Low24In32
  it "reads a room in no zone, with no renderer for its group" $ do
    let r = decodeConfig (Lazy.pack (roomJson "conductor" "s32"))
    fmap roomZone r `shouldBe` Right Nothing
    fmap (renderer . sendspin) r `shouldBe` Right Nothing
    fmap stateDir r `shouldBe` Right (Just "/var/lib/nixtune-room")
  it "reads the room's zone and the pipe of the zone's renderer" $ do
    let r =
          decodeConfig . Lazy.pack $
            roomJsonWith
              "conductor"
              "s32"
              "{\"name\": \"house\", \"leader\": \"lab\", \"rooms\": [\"kitchen\", \"lab\"]}"
              "{\"fifo\": \"/run/nixtune-room/renderer\", \"leadMs\": 1000}"
    fmap (fmap zoneLeader . roomZone) r `shouldBe` Right (Just lab)
    fmap (fmap zoneRooms . roomZone) r `shouldBe` Right (Just (Set.fromList [kitchen, lab]))
    fmap (renderer . sendspin) r `shouldBe` Right (Just (RendererConfig "/run/nixtune-room/renderer" 1000))
  it "refuses a zone that is not the room's own, has a room nobody declared, or has no leader among its rooms" $ do
    let with z = decodeConfig (Lazy.pack (roomJsonWith "conductor" "s32" z "null"))
        refused = either (const True) (const False)
    with "{\"name\": \"house\", \"leader\": \"lab\", \"rooms\": [\"lab\", \"attic\"]}" `shouldSatisfy` refused
    with "{\"name\": \"house\", \"leader\": \"lab\", \"rooms\": [\"kitchen\", \"lab\", \"attic\"]}" `shouldSatisfy` refused
    with "{\"name\": \"house\", \"leader\": \"lab\", \"rooms\": [\"kitchen\"]}" `shouldSatisfy` refused
    with "{\"name\": \"House\", \"leader\": \"lab\", \"rooms\": [\"kitchen\", \"lab\"]}" `shouldSatisfy` refused
    with "{\"name\": \"house\", \"leader\": \"kitchen\", \"rooms\": [\"kitchen\"]}" `shouldSatisfy` refused
  it "refuses a routing or a container it does not know" $ do
    decodeConfig (Lazy.pack (roomJson "deck" "s32")) `shouldSatisfy` either (const True) (const False)
    decodeConfig (Lazy.pack (roomJson "conductor" "float")) `shouldSatisfy` either (const True) (const False)
