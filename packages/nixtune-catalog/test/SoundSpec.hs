module SoundSpec (spec) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Maybe (fromJust)
import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Json (Value (..), parse, render)
import Nixtune.Catalog.Json qualified as Json
import Nixtune.Catalog.Sound (Loudness (..), Said (..), chordsSaid, chosenKey, edmaFirst, keysSaid, Traits (..), Wheel (..), arrayLiteral, camelot, energy, kept, loudnessFrom, pitchClass, profilePoints, traitsFrom, wheelOf)
import Test.Hspec
import Test.QuickCheck (choose, elements, forAll, property)

-- | A document shaped like the one the extractor of AcousticBrainz's
-- day writes: far more than the catalog keeps, the kept things among it.
older :: ByteString
older =
  "{\"lowlevel\": {\"average_loudness\": 0.81, \"dynamic_complexity\": 3.2,\
  \ \"spectral_centroid\": {\"dmean\": 1, \"dmean2\": 2, \"dvar\": 3, \"dvar2\": 4, \"max\": 9000, \"mean\": 1450.5, \"median\": 1300, \"min\": 80, \"var\": 250000},\
  \ \"mfcc\": {\"mean\": [-650.1, 120.5, 10, 20, 1, 2, 3, 4, 5, 6, 7, 8, 9], \"cov\": [[1, 2], [3, 4]], \"icov\": [[4, 3], [2, 1]]}},\
  \ \"rhythm\": {\"bpm\": 124.02, \"danceability\": 1.31, \"onset_rate\": 3.4, \"beats_count\": 400, \"beats_position\": [0.5, 1.0]},\
  \ \"tonal\": {\"key_key\": \"A\", \"key_scale\": \"minor\", \"key_strength\": 0.72, \"chords_key\": \"C\"},\
  \ \"metadata\": {\"version\": {\"essentia\": \"2.1-beta2\"}, \"audio_properties\": {\"replay_gain\": -9.1}, \"tags\": {\"title\": [\"So What\"]}}}"

-- | Loudness as ffmpeg writes it: a tenth of a second a frame. This
-- recording is silent for its first second, at -20 LUFS for ten, at
-- -40 for five, and silent for its last two.
written :: ByteString
written = B.unlines (concat (zipWith frame [ 0 :: Int .. ] levels))
  where
    levels = replicate 10 (-120.7) <> replicate 100 (-20) <> replicate 50 (-40) <> replicate 20 (-90 :: Double)
    frame n m =
      [ "frame:" <> B.pack (show n) <> "    pts:" <> B.pack (show (n * 4410)) <> " pts_time:" <> B.pack (show (fromIntegral n / 10 :: Double))
      , "lavfi.r128.M=" <> B.pack (show m)
      , "lavfi.r128.S=" <> B.pack (show m)
      , "lavfi.r128.I=" <> (if n < 10 then "-70.000" else "-21.800")
      , "lavfi.r128.LRA=" <> (if n < 100 then "0.000" else "12.500")
      , "lavfi.r128.LRA.low=-40.000"
      , "lavfi.r128.true_peaks_ch0=" <> (if n < 10 then "0.000" else "0.500")
      , "lavfi.r128.true_peak=" <> (if n < 10 then "0.000" else "0.500")
      ]

-- | The loudness in figures that hold one.
heard :: ByteString -> Loudness
heard = either error id . loudnessFrom

near :: Double -> Double -> Bool
near a b = abs (a - b) < 0.01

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
    (onsetRate t, brightness t) `shouldBe` (Just 3.4, Just 1450.5)
    length (timbre t) `shouldBe` 13
  it "keeps the document, less the statistics and the tags it can do without" $ do
    let d = detail (found older)
        has path = Json.at path d /= Nothing
    map has [ [ "lowlevel", "spectral_centroid", "mean" ], [ "lowlevel", "spectral_centroid", "var" ], [ "lowlevel", "mfcc", "cov" ], [ "rhythm", "beats_position" ], [ "tonal", "chords_key" ], [ "metadata", "audio_properties", "replay_gain" ], [ "metadata", "version", "essentia" ] ]
      `shouldBe` replicate 7 True
    map has ([ [ "lowlevel", "spectral_centroid", k ] | k <- [ "min", "max", "median", "dmean", "dmean2", "dvar", "dvar2" ] ] <> [ [ "lowlevel", "mfcc", "icov" ], [ "metadata", "tags" ] ])
      `shouldBe` replicate 9 False
    -- What is kept reads back as what was kept.
    parse (render d) `shouldBe` Just d
    kept d `shouldBe` d
  it "reads a recording's loudness, its silences and its ends from ffmpeg's figures" $ do
    let l = heard written
    (lufs l, lra l) `shouldBe` (-21.8, 12.5)
    fmap (near (-6.02)) (peak l) `shouldBe` Just True
    seconds l `shouldSatisfy` near 18
    lead l `shouldSatisfy` near 1
    tail' l `shouldSatisfy` near 2
    -- Its first fifteen seconds of sound are ten at -20 and five at
    -- -40: the loudness of their mean power, which is -21.74, and not
    -- the mean of -20 and -40. Its last fifteen are the same fifteen.
    fmap (near (-21.74)) (loudIn l) `shouldBe` Just True
    fmap (near (-21.74)) (loudOut l) `shouldBe` Just True
  it "draws the shape of a recording in as many points as a profile has, in order" $ do
    let l = heard written
    length (profile l) `shouldBe` profilePoints
    head (profile l) `shouldSatisfy` (< -60)
    profile l !! 20 `shouldSatisfy` near (-20)
    profile l !! 50 `shouldSatisfy` near (-40)
    last (profile l) `shouldBe` (-70)
  it "gives a short recording a point for each frame, and silence no peak and no ends" $ do
    let short = heard (B.unlines [ "frame:0    pts:0       pts_time:0", "lavfi.r128.M=-120.691", "lavfi.r128.I=-70.000", "lavfi.r128.LRA=0.000", "lavfi.r128.true_peak=0.000", "frame:1    pts:4410    pts_time:0.1", "lavfi.r128.M=nan", "lavfi.r128.I=-70.000" ])
    length (profile short) `shouldBe` 1
    (peak short, loudIn short, loudOut short) `shouldBe` (Nothing, Nothing, Nothing)
    (lead short, tail' short) `shouldBe` (0.2, 0)
    loudnessFrom "ffmpeg wrote something else\n" `shouldSatisfy` isLeft
  it "takes sound in the filter's first full window to have begun at the start" $ do
    let frame n m = [ "frame:" <> B.pack (show n) <> " pts:0 pts_time:" <> B.pack (show (fromIntegral n / 10 :: Double)), "lavfi.r128.M=" <> B.pack (show m), "lavfi.r128.I=-20.000" ]
        from first = heard (B.unlines (concat (zipWith frame [ 0 :: Int .. ] (replicate first (-120.7) <> replicate 30 (-20 :: Double)))))
    lead (from 3) `shouldBe` 0
    lead (from 4) `shouldSatisfy` near 0.4
    lead (from 25) `shouldSatisfy` near 2.5
  it "reckons energy between 1 and 10, higher for louder, busier, brighter, steadier and faster" $ do
    let l = heard written
        t = found older
        e = energy t l
    e `shouldSatisfy` (\x -> x >= 1 && x <= 10)
    energy t l { lufs = lufs l + 6 } `shouldSatisfy` (> e)
    energy t { onsetRate = Just 5 } l `shouldSatisfy` (> e)
    energy t { brightness = Just 2500 } l `shouldSatisfy` (> e)
    energy t { danceability = Just 2.5 } l `shouldSatisfy` (> e)
    energy t { bpm = Just 170 } l `shouldSatisfy` (> e)
    -- With only the loudness measured it is the loudness alone.
    energy (found later) { bpm = Nothing } l { lufs = -8 } `shouldBe` 10
    energy (found later) { bpm = Nothing } l { lufs = -30 } `shouldBe` 1
  it "keeps energy between 1 and 10 whatever was measured" $
    property $
      forAll ((,,) <$> choose (-90, 10) <*> choose (0, 40) <*> choose (0, 12000)) $ \(loud, busy, bright) ->
        let l = heard written
            e = energy (found older) { onsetRate = Just busy, brightness = Just bright } l { lufs = loud }
         in e >= 1 && e <= 10
  describe "choosing among the extractor's estimates of the key" $ do
    let said w t m d = Said w t m (Just d)
        chosen = fmap (\k -> (tonicSaid k, modeSaid k, sure k)) . chosenKey
    it "goes by the key two estimates give, whatever EDMA says and however sure it is" $ do
      chosen [ said "krumhansl" "E" "minor" 0.61, said "temperley" "E" "minor" 0.58, said "edma" "A" "minor" 0.93 ] `shouldBe` Just ("E", "minor", Just 0.61)
      chosen [ said "krumhansl" "C" "major" 0.4, said "temperley" "A" "minor" 0.7, said "edma" "A" "minor" 0.5 ] `shouldBe` Just ("A", "minor", Just 0.7)
    it "takes two spellings of one key for one key" $
      chosen [ said "krumhansl" "Eb" "minor" 0.5, said "temperley" "A" "major" 0.9, said "edma" "D#" "minor" 0.6 ] `shouldBe` Just ("Eb", "minor", Just 0.6)
    it "goes by the surest when all differ, and by Krumhansl before Temperley before EDMA between equals" $ do
      chosen [ said "krumhansl" "E" "minor" 0.5, said "temperley" "G" "major" 0.8, said "edma" "A" "minor" 0.7 ] `shouldBe` Just ("G", "major", Just 0.8)
      chosen [ said "krumhansl" "E" "minor" 0.7, said "temperley" "G" "major" 0.7, said "edma" "A" "minor" 0.7 ] `shouldBe` Just ("E", "minor", Just 0.7)
    it "goes by the one estimate there is, and says nothing of none or of one that is no key" $ do
      chosen [ said "extractor" "F#" "minor" 0.8 ] `shouldBe` Just ("F#", "minor", Just 0.8)
      chosen [] `shouldBe` Nothing
      chosen [ said "edma" "H" "minor" 0.8 ] `shouldBe` Nothing
    it "reads all three estimates and the chords' out of a document, and what the key used to be" $ do
      let doc = fromJust (parse "{\"tonal\": {\"key_edma\": {\"key\": \"A\", \"scale\": \"minor\", \"strength\": 0.9}, \"key_krumhansl\": {\"key\": \"E\", \"scale\": \"minor\", \"strength\": 0.6}, \"key_temperley\": {\"key\": \"E\", \"scale\": \"minor\", \"strength\": 0.5}, \"chords_key\": \"E\", \"chords_scale\": \"minor\"}}")
      map who (keysSaid doc) `shouldBe` [ "krumhansl", "temperley", "edma" ]
      fmap tonicSaid (chosenKey (keysSaid doc)) `shouldBe` Just "E"
      fmap tonicSaid (edmaFirst (keysSaid doc)) `shouldBe` Just "A"
      fmap (\c -> (tonicSaid c, modeSaid c)) (chordsSaid doc) `shouldBe` Just ("E", "minor")
  it "reads the key where a later extractor writes it" $ do
    let t = found later
    (bpm t, key t, camelot <$> wheel t, keyStrength t) `shouldBe` (Just 90, Just "Eb", Just "5B", Just 0.6)
    timbre t `shouldBe` []
    (onsetRate t, brightness t) `shouldBe` (Nothing, Nothing)
    detail t `shouldSatisfy` (/= Null)
  it "takes a tempo of nothing as no tempo, and keeps the key" $ do
    let t = found "{\"rhythm\": {\"bpm\": 0}, \"tonal\": {\"key_key\": \"D\", \"key_scale\": \"major\"}}"
    (bpm t, camelot <$> wheel t) `shouldBe` (Nothing, Just "10B")
  it "does not take a document with neither a tempo nor a key as an analysis" $ do
    traits "{}" `shouldSatisfy` isLeft
    traits "{\"rhythm\": {\"bpm\": nan}, \"tonal\": {\"key_key\": \"?\", \"key_scale\": \"major\"}}" `shouldSatisfy` isLeft
  it "writes numbers as an array PostgreSQL reads" $ do
    arrayLiteral [ 1, -2.5, 0.00001 ] `shouldBe` "{1.0000,-2.5000,0.0000}"
    arrayLiteral [] `shouldBe` "{}"
