-- | What a recording sounds like, as far as an analysis can say: its
-- tempo, its key, how loud and how steady it is, and a short
-- description of its timbre. Arithmetic and reading only; Analyse runs
-- the programs and Catalog keeps the result.
--
-- WHERE IT COMES FROM. Essentia's music extractor
-- (streaming_extractor_music, nixpkgs' essentia-extractor) reads one
-- file and writes a JSON document of several hundred measurements. The
-- catalog keeps the few that help put two tracks next to each other:
--
--   bpm           rhythm.bpm
--   key, scale    tonal.key_key and tonal.key_scale; a later extractor
--                 writes tonal.key_edma.key and .scale, or the same
--                 under key_krumhansl or key_temperley, and those are
--                 read too
--   keyStrength   how sure the extractor is of the key, 0 to 1
--   loudness      lowlevel.average_loudness, 0 to 1
--   danceability  rhythm.danceability, from 0 upwards; a steady
--                 machine beat scores highest
--   dynamics      lowlevel.dynamic_complexity: how much the loudness
--                 moves about, in dB
--   timbre        lowlevel.mfcc.mean: thirteen numbers that describe
--                 the average shape of the spectrum. Two recordings
--                 with close numbers have a similar overall tone. It
--                 is a coarse measure and says nothing about melody.
--
-- THE WHEEL. A key is also kept as its place on the Camelot wheel,
-- which is how a DJ reads keys: twelve places, each with a minor key
-- (A) and its relative major (B). Two tracks mix in key when they are
-- at the same place, or in the same mode one place apart.
module Nixtune.Catalog.Sound
  ( Traits (..)
  , traitsFrom
  , Wheel (..)
  , wheelOf
  , camelot
  , pitchClass
  , arrayLiteral
  , describe
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (toLower, toUpper)
import Data.List (intercalate)
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Nixtune.Catalog.Json (Value, at, number, numbers, text)
import Numeric (showFFloat)

-- | A place on the Camelot wheel: 1 to 12, and whether it is the minor
-- key there.
data Wheel = Wheel
  { place :: !Int
  , minor :: !Bool
  }
  deriving stock (Eq, Show)

data Traits = Traits
  { bpm :: !(Maybe Double)
  , key :: !(Maybe ByteString)
  -- ^ the tonic as the extractor names it: C, C#, Eb
  , scale :: !(Maybe ByteString)
  -- ^ major or minor
  , wheel :: !(Maybe Wheel)
  , keyStrength, loudness, danceability, dynamics :: !(Maybe Double)
  , timbre :: ![Double]
  }
  deriving stock (Eq, Show)

-- | A note name as one of the twelve pitch classes, C being 0. Sharps
-- and flats are both read, whatever the case of the letter.
pitchClass :: ByteString -> Maybe Int
pitchClass name = case B.unpack name of
  [ letter ] -> natural letter
  [ letter, '#' ] -> (\n -> (n + 1) `mod` 12) <$> natural letter
  [ letter, 'b' ] -> (\n -> (n + 11) `mod` 12) <$> natural letter
  _ -> Nothing
  where
    natural c = lookup (toUpper c) [ ('C', 0), ('D', 2), ('E', 4), ('F', 5), ('G', 7), ('A', 9), ('B', 11) ]

-- | Where a key is on the wheel. C major is 8B and A minor, its
-- relative, is 8A; a fifth up is one place on.
wheelOf :: ByteString -> ByteString -> Maybe Wheel
wheelOf tonic mode = do
  pc <- pitchClass tonic
  isMinor <- case B.map toLower mode of
    "minor" -> Just True
    "major" -> Just False
    _ -> Nothing
  -- A minor key is at its relative major's place, three semitones up.
  let asMajor = if isMinor then (pc + 3) `mod` 12 else pc
  pure (Wheel ((asMajor * 7 + 7) `mod` 12 + 1) isMinor)

-- | A place as it is written: 8A, 12B.
camelot :: Wheel -> ByteString
camelot w = B.pack (show (place w)) <> (if minor w then "A" else "B")

-- | The traits in an extractor's document. A document with neither a
-- tempo nor a key is not an analysis, and the reason is given.
traitsFrom :: Value -> Either String Traits
traitsFrom doc =
  let found = positive (num [ "rhythm", "bpm" ])
      tonic = firstOf [ str [ "tonal", "key_key" ], keyed "key" ]
      mode = B.map toLower <$> firstOf [ str [ "tonal", "key_scale" ], keyed "scale" ]
      traits =
        Traits
          { bpm = found
          , key = tonic
          , scale = mode
          , wheel = do
              t <- tonic
              m <- mode
              wheelOf t m
          , keyStrength = firstOf [ num [ "tonal", "key_strength" ], listToMaybe (mapMaybe (\k -> num [ "tonal", k, "strength" ]) laterKeys) ]
          , loudness = num [ "lowlevel", "average_loudness" ]
          , danceability = num [ "rhythm", "danceability" ]
          , dynamics = num [ "lowlevel", "dynamic_complexity" ]
          , timbre = maybe [] id (at [ "lowlevel", "mfcc", "mean" ] doc >>= numbers)
          }
   in if isNothing found && isNothing (wheel traits)
        then Left "the extractor's output has neither a tempo nor a key"
        else Right traits
  where
    num path = at path doc >>= number
    str path = at path doc >>= text
    laterKeys = [ "key_edma", "key_krumhansl", "key_temperley" ]
    keyed field = listToMaybe (mapMaybe (\k -> str [ "tonal", k, field ]) laterKeys)
    firstOf = listToMaybe . mapMaybe id
    -- A recording with no beat is given a tempo of nothing.
    positive v = case v of
      Just d | d > 0 -> Just d
      _ -> Nothing

-- | Numbers as PostgreSQL writes an array of them, for COPY.
arrayLiteral :: [Double] -> ByteString
arrayLiteral ds = B.pack ("{" <> intercalate "," (map (\d -> showFFloat (Just 4) d "") ds) <> "}")

-- | The traits in words, a line each, for `nixtune-catalog sound`.
describe :: Traits -> [String]
describe t =
  [ "tempo: " <> maybe "none found" (\d -> showFFloat (Just 1) d " bpm") (bpm t)
  , "key: "
      <> case (key t, scale t, wheel t) of
        (Just k, Just s, Just w) -> B.unpack k <> " " <> B.unpack s <> ", " <> B.unpack (camelot w) <> " on the wheel" <> maybe "" (\d -> ", strength " <> showFFloat (Just 2) d "") (keyStrength t)
        _ -> "none found"
  , "loudness: " <> shown (loudness t)
  , "danceability: " <> shown (danceability t)
  , "dynamics: " <> shown (dynamics t)
  , "timbre: " <> (if null (timbre t) then "none found" else show (length (timbre t)) <> " numbers")
  ]
  where
    shown = maybe "none found" (\d -> showFFloat (Just 2) d "")
