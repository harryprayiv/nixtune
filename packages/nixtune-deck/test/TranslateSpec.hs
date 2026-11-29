-- | Transport commands made to mean the song the room hears.
module TranslateSpec (spec) where

import Nixtune.Deck.MpdText (PlayState (..), Status (..), emptyStatus)
import Nixtune.Deck.Translate
import Test.Hspec

playingSong :: Int -> Double -> Status
playingSong i e = emptyStatus {stState = Playing, stSongId = Just i, stElapsed = Just e, stSong = Just 0}

spec :: Spec
spec = do
  describe "when the room hears the song MPD is on" $ do
    let h = Just (Heard 4 30)
        st = playingSong 4 32.5
    it "leaves next and previous alone" $ do
      tLines (translate h st ["next"]) `shouldBe` ["next"]
      tLines (translate h st ["previous"]) `shouldBe` ["previous"]
    it "counts a relative seek from where the room is" $ do
      tLines (translate h st ["seekcur +10"]) `shouldBe` ["seekcur 40.000"]
      tLines (translate h st ["seekcur -45"]) `shouldBe` ["seekcur 0.000"]

  describe "when MPD has moved on to the next song" $ do
    let h = Just (Heard 4 178.2)
        st = playingSong 5 0.6
    it "makes next restart the song after the one the room hears" $
      tLines (translate h st ["next"]) `shouldBe` ["seekid 5 0"]
    it "makes previous go back past the song the room hears" $
      tLines (translate h st ["previous"]) `shouldBe` ["previous", "previous"]
    it "makes a seek a seek in the song the room hears" $ do
      tLines (translate h st ["seekcur 60"]) `shouldBe` ["seekid 4 60.000"]
      tLines (translate h st ["seekcur -8"]) `shouldBe` ["seekid 4 170.200"]

  describe "a pause" $ do
    it "remembers where the room was" $ do
      tResume (translate (Just (Heard 4 30.25)) (playingSong 4 33) ["pause"]) `shouldBe` Just (4, 30.25)
      tResume (translate (Just (Heard 4 30.25)) (playingSong 4 33) ["pause 1"]) `shouldBe` Just (4, 30.25)
    it "is not remembered when nothing is playing" $
      tResume (translate (Just (Heard 4 30.25)) (playingSong 4 33) {stState = Paused} ["pause"]) `shouldBe` Nothing

  it "leaves every other command alone" $
    tLines (translate (Just (Heard 4 1)) (playingSong 5 1) ["clear", "add \"x\"", "play"]) `shouldBe` ["clear", "add \"x\"", "play"]

  it "leaves everything alone with nothing heard" $
    tLines (translate Nothing (playingSong 5 1) ["next", "seekcur +5"]) `shouldBe` ["next", "seekcur +5"]
