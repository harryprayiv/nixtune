-- | The pages' protocol and the stored settings.
module RequestsSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.Maybe (catMaybes)
import Nixtune.Deck.Requests
import Nixtune.Deck.Store (parseStored, storedLine)
import Test.Hspec

feed :: [B.ByteString] -> [Either B.ByteString Request]
feed = catMaybes . snd . foldl (\(f, acc) l -> let (f', r) = frame f l in (f', acc <> [r])) (newFramer, [])

spec :: Spec
spec = do
  it "reads the simple requests" $
    feed ["level 40", "hold", "release", "kissaten 1", "fade 2500", "curve 3 50"]
      `shouldBe` [Right (Level 40), Right Hold, Right Release, Right (Kissaten True), Right (Fade 2500), Right (Shape 3 50)]

  it "takes a cut whole, then goes back to requests" $
    feed ["cut 3", "clear", "add \"a b/c.flac\"", "play", "level 3"]
      `shouldBe` [Right (Cut ["clear", "add \"a b/c.flac\"", "play"]), Right (Level 3)]

  it "refuses a cut carrying anything but a transport or queue command" $
    feed ["cut 2", "next", "idle"] `shouldBe` [Left "a cut cannot carry: idle"]

  it "refuses numbers out of range" $ do
    feed ["level 101"] `shouldSatisfy` all isLeft'
    feed ["fade 499"] `shouldSatisfy` all isLeft'
    feed ["fade 12001"] `shouldSatisfy` all isLeft'
    feed ["curve 6 50"] `shouldSatisfy` all isLeft'
    feed ["cut 0"] `shouldSatisfy` all isLeft'
    feed ["cut 10001"] `shouldSatisfy` all isLeft'

  it "ignores blank lines and a carriage return" $
    feed ["", "level 7\r"] `shouldBe` [Right (Level 7)]

  it "stores and reads back the settings" $ do
    let s = Settings True 3200 4 35
    parseStored (storedLine s 61) `shouldBe` Just (s, 61)
    parseStored "1 300 3 50 40\n" `shouldBe` Nothing
    parseStored "garbage" `shouldBe` Nothing
  where
    isLeft' = either (const True) (const False)
