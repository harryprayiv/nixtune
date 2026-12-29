module WireSpec (spec) where

import Data.Set qualified as Set
import Generators
import Nixtune.Room.Clock (Millis (..))
import Nixtune.Room.Protocol
import Nixtune.Room.Wire
import Test.Hspec
import Test.QuickCheck

genStatus :: Gen WireStatus
genStatus =
  WireStatus
    <$> elements home
    <*> elements ["own", "following", "silent"]
    <*> maybeRoom
    <*> (Set.fromList <$> sublistOf home)
    <*> (Set.fromList <$> sublistOf home)
    <*> maybeRoom
    <*> elements ["direct", "own-server", "peer-server", "off", "interrupted"]
    <*> oneof [pure Nothing, Just <$> arbitraryBoundedEnum]
    <*> maybeRoom
    <*> oneof [pure Nothing, Just <$> ((,,) <$> elements home <*> elements home <*> (Millis <$> chooseInt (0, 5000)))]
    <*> oneof [pure [], traverse (\r -> (,) r . Millis <$> chooseInt (0, 5000)) home]
    <*> arbitrary
    <*> oneof [pure Nothing, Just <$> arbitraryBoundedEnum]
  where
    maybeRoom = oneof [pure Nothing, Just <$> elements home]

genReq :: Gen Request
genReq =
  oneof
    [ ReqFollow <$> elements home
    , pure ReqOwn
    , pure ReqSilence
    , ReqHold <$> elements home
    , ReqRelease <$> elements home
    , ReqSuspend <$> elements home
    , ReqPin <$> elements home
    , pure ReqUnpin
    , ReqInterruptionStarts <$> arbitraryBoundedEnum
    , ReqInterruptionEnds <$> arbitraryBoundedEnum
    , ReqCalibrate <$> elements home <*> elements home <*> (Millis <$> chooseInt (0, 5000))
    , pure ReqCalibrateOff
    , ReqTravel <$> elements home <*> elements home <*> oneof [pure Nothing, Just . Millis <$> chooseInt (0, 5000)]
    , pure ReqZoneLeave
    , pure ReqZoneRejoin
    , ReqRendererStarts <$> arbitraryBoundedEnum
    , ReqRendererEnds <$> arbitraryBoundedEnum
    ]

spec :: Spec
spec = describe "line protocol" $ do
  it "reads back every request it writes" $
    forAll genReq $ \r -> parseCommand (renderRequest r) === Right (CmdRequest r)
  it "reads back every reply it writes" $
    forAll (oneof [pure (Right ()), Left <$> arbitraryBoundedEnum]) $ \x ->
      parseReply (renderReply x) === Right (x :: Either Refusal ())
  it "reads back every status it writes" $
    forAll genStatus $ \s -> parseStatus (renderStatus s) === Right s
  it "reads back the player's output reports" $
    forAll arbitrary $ \b -> parseCommand (renderCommand (CmdPlayerOutput b)) === Right (CmdPlayerOutput b)
  it "rejects what is not a command" $ do
    parseCommand "follow" `shouldSatisfy` either (const True) (const False)
    parseCommand "follow Lab" `shouldSatisfy` either (const True) (const False)
    parseCommand "interruption-starts bluetooth" `shouldSatisfy` either (const True) (const False)
    parseCommand "rm -rf /" `shouldSatisfy` either (const True) (const False)
    parseCommand "player-output open" `shouldSatisfy` either (const True) (const False)
    parseCommand "calibrate kitchen lab 5001" `shouldSatisfy` either (const True) (const False)
    parseCommand "calibrate kitchen lab -3" `shouldSatisfy` either (const True) (const False)
    parseCommand "calibrate kitchen 12" `shouldSatisfy` either (const True) (const False)
  it "reads the clock request" $
    parseCommand (renderCommand CmdClock) `shouldBe` Right CmdClock
  it "reads the status of a room built before calibration, which has no such field" $
    parseStatus "status room=lab intent=own source=- audience=kitchen suspended=- moved-to=- path=own-server interrupted-by=- focus=lab"
      `shouldBe` Right (WireStatus lab "own" Nothing (Set.fromList [kitchen]) mempty Nothing "own-server" Nothing (Just lab) Nothing [] False Nothing)
  it "reads the status of a room built before zones, which says nothing of standing apart or of a renderer" $
    parseStatus "status room=lab intent=own source=- audience=- suspended=- moved-to=- path=direct interrupted-by=- focus=- calibrating=- travel=-"
      `shouldBe` Right (WireStatus lab "own" Nothing mempty mempty Nothing "direct" Nothing Nothing Nothing [] False Nothing)
  it "refuses a status that says something other than yes or no of standing apart" $
    parseStatus "status room=lab intent=own source=- audience=- suspended=- moved-to=- path=direct interrupted-by=- focus=- apart=maybe"
      `shouldSatisfy` either (const True) (const False)
  it "writes the status line the spec shows" $
    renderStatus (WireStatus lab "own" Nothing (Set.fromList [kitchen]) mempty Nothing "own-server" Nothing (Just lab) (Just (lab, kitchen, Millis 9)) [(kitchen, Millis 31), (lab, Millis 0)] False (Just AirPlay))
      `shouldBe` "status room=lab intent=own source=- audience=kitchen suspended=- moved-to=- path=own-server interrupted-by=- focus=lab calibrating=lab:kitchen:9 travel=kitchen:31,lab:0 apart=no rendering=airplay"
  it "reads the zone requests and a renderer's hooks" $ do
    parseCommand "zone leave" `shouldBe` Right (CmdRequest ReqZoneLeave)
    parseCommand "zone rejoin" `shouldBe` Right (CmdRequest ReqZoneRejoin)
    parseCommand "renderer-starts airplay" `shouldBe` Right (CmdRequest (ReqRendererStarts AirPlay))
    parseCommand "renderer-ends airplay" `shouldBe` Right (CmdRequest (ReqRendererEnds AirPlay))
    parseCommand "zone" `shouldSatisfy` either (const True) (const False)
    parseCommand "zone split" `shouldSatisfy` either (const True) (const False)
    parseCommand "renderer-starts radio" `shouldSatisfy` either (const True) (const False)