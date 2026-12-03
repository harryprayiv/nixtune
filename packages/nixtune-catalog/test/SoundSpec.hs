module SoundSpec (spec) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Maybe (fromJust)
import Nixtune.Catalog.Json (parse)
import Nixtune.Catalog.Sound (Traits (..), Wheel (..), arrayLiteral, camelot, pitchClass, traitsFrom, wheelOf)
import Test.Hspec
import Test.QuickCheck (elements, forAll, property)

-- | A document shaped like the one the extractor of AcousticBrainz's
-- day writes: far more than the catalog keeps, the kept things among it.
older :: ByteString
older =
  "{\"lowlevel\": {\"average_loudness\": 0.81, \"dynamic_complexity\": 3.2, \"mfcc\": {\"mean\": [-650.1, 120.5, 10, 20, 1, 2, 3, 4, 5, 6, 7, 8, 9], \"cov\": [[1, 2], [3, 4]]}},\
  \ \"rhythm\": {\"bpm\": 124.02, \"danceability\": 1.31, \"beats_count\": 400, \"beats_position\": [0.5, 1.0]},\
  \ \"tonal\": {\"key_key\": \"A\", \"key_scale\": \"minor\", \"key_strength\": 0.72, \"chords_key\": \"C\"},\
  \ \"metadata\": {\"version\": {\"essentia\": \"2.1-beta2\"}}}"

-- | The same findings as a later extractor names them.
later :: ByteString
later = "{\"rhythm\": {\"bpm\": 90}, \"tonal\": {\"key_edma\": {\"key\": \"Eb\", \"scale\": \"major\", \"strength\": 0.6}, \"key_krumhansl\": {\"key\": \"C\", \"scale\": \"minor\", \"strength\": 0.5}}}"

traits :: ByteString -> Either String Traits
traits = traitsFrom . fromJust . parse

-- | The traits of a document that has some.
found :: ByteString -> Traits
found = either error id . traits

spec :: Spec
spec = describe "what a recording sounds like" $ do
  it "puts C major at 8B, A minor at 8A, and a fifth up one place on" $ do
    let at tonic mode = camelot <$> wheelOf tonic mode
    map (`at` "major") [ "C", "G", "D", "A", "E", "B", "F#", "Db", "Ab", "Eb", "Bb", "F" ] `shouldBe` map Just [ "8B", "9B", "10B", "11B", "12B", "1B", "2B", "3B", "4B", "5B", "6B", "7B" ]
    map (`at` "minor") [ "A", "E", "B", "F#", "C#", "G#", "Eb", "Bb", "F", "C", "G", "D" ] `shouldBe` map Just [ "8A", "9A", "10A", "11A", "12A", "1A", "2A", "3A", "4A", "5A", "6A", "7A" ]
  it "reads a sharp and its flat as one key, whatever the case" $ do
    wheelOf "C#" "major" `shouldBe` wheelOf "Db" "major"
    wheelOf "g#" "Minor" `shouldBe` wheelOf "Ab" "minor"
    wheelOf "H" "major" `shouldBe` Nothing
    wheelOf "C" "dorian" `shouldBe` Nothing
  it "gives every key a place from 1 to 12, a minor key the place of its relative major" $
    property $
      forAll (elements [ "C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B" ]) $ \tonic ->
        case (wheelOf tonic "major", pitchClass tonic) of
          (Just major, Just pc) ->
            let relative = [ "C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B" ] !! ((pc + 9) `mod` 12)
             in place major >= 1 && place major <= 12 && not (minor major) && (place <$> wheelOf relative "minor") == Just (place major)
          _ -> False
  it "keeps the tempo, the key and the rest from an extractor's document" $ do
    let t = found older
    bpm t `shouldBe` Just 124.02
    (key t, scale t, camelot <$> wheel t) `shouldBe` (Just "A", Just "minor", Just "8A")
    (keyStrength t, loudness t, danceability t, dynamics t) `shouldBe` (Just 0.72, Just 0.81, Just 1.31, Just 3.2)
    length (timbre t) `shouldBe` 13
  it "reads the key where a later extractor writes it" $ do
    let t = found later
    (bpm t, key t, camelot <$> wheel t, keyStrength t) `shouldBe` (Just 90, Just "Eb", Just "5B", Just 0.6)
    timbre t `shouldBe` []
  it "takes a tempo of nothing as no tempo, and keeps the key" $ do
    let t = found "{\"rhythm\": {\"bpm\": 0}, \"tonal\": {\"key_key\": \"D\", \"key_scale\": \"major\"}}"
    (bpm t, camelot <$> wheel t) `shouldBe` (Nothing, Just "10B")
  it "does not take a document with neither a tempo nor a key as an analysis" $ do
    traits "{}" `shouldSatisfy` isLeft
    traits "{\"rhythm\": {\"bpm\": nan}, \"tonal\": {\"key_key\": \"?\", \"key_scale\": \"major\"}}" `shouldSatisfy` isLeft
  it "writes numbers as an array PostgreSQL reads" $ do
    arrayLiteral [ 1, -2.5, 0.00001 ] `shouldBe` "{1.0000,-2.5000,0.0000}"
    arrayLiteral [] `shouldBe` "{}"
