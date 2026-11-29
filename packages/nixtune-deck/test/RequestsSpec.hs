-- | The pages' protocol and the stored settings.
module RequestsSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.Maybe (catMaybes)
import Nixtune.Deck.Level (Glide (..))
import Nixtune.Deck.Requests
import Nixtune.Deck.Store (parseStored, storedLine)
import Test.Hspec

feed :: [B.ByteString] -> [Either B.ByteString Request]
feed = catMaybes . snd . foldl (\(f, acc) l -> let (f', r) = frame f l in (f', acc <> [r])) (newFramer, [])

spec :: Spec
spec = do
  it "reads the simple requests" $
    feed ["level 40", "hold", "release", "kissaten 1", "fade 2500", "glide sneak", "glide linger"]
      `shouldBe` [Right (Level 40), Right Hold, Right Release, Right (Kissaten True), Right (Fade 2500), Right (SetGlide Sneak), Right (SetGlide Linger)]

  it "takes a cut whole, then goes back to requests" $
    feed ["cut 3", "clear", "add \"a b/c.flac\"", "play", "level 3"]
      `shouldBe` [Right (Cut ["clear", "add \"a b/c.flac\"", "play"]), Right (Level 3)]

  it "refuses a cut carrying anything but a transport or queue command" $
    feed ["cut 2", "next", "idle"] `shouldBe` [Left "a cut cannot carry: idle"]

  it "refuses numbers out of range" $ do
    feed ["level 101"] `shouldSatisfy` all isLeft'
    feed ["fade 499"] `shouldSatisfy` all isLeft'
    feed ["fade 12001"] `shouldSatisfy` all isLeft'
    feed ["glide wobble"] `shouldSatisfy` all isLeft'
    feed ["curve 3 50"] `shouldSatisfy` all isLeft'
    feed ["cut 0"] `shouldSatisfy` all isLeft'
    feed ["cut 10001"] `shouldSatisfy` all isLeft'

  it "ignores blank lines and a carriage return" $
    feed ["", "level 7\r"] `shouldBe` [Right (Level 7)]

  it "says the settings as a line" $
    settingsLine (Settings True 3200 Settle) `shouldBe` "settings 1 3200 settle"

  it "stores and reads back the settings" $ do
    let s = Settings True 3200 Ease
    storedLine s 61 `shouldBe` "1 3200 ease 61\n"
    parseStored (storedLine s 61) `shouldBe` Just (s, 61)
    parseStored "1 300 ease 40\n" `shouldBe` Nothing
    parseStored "1 3000 wobble 40\n" `shouldBe` Nothing
    parseStored "garbage" `shouldBe` Nothing

  it "reads a line kept before the glides, keeping its mode, fade and level" $ do
    parseStored "1 4000 3 50 72\n" `shouldBe` Just (Settings True 4000 Sneak, 72)
    parseStored "1 4000 9 50 72\n" `shouldBe` Nothing
  where
    isLeft' = either (const True) (const False)