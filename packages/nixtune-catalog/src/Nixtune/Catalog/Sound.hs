-- | What a recording sounds like, as far as an analysis can say: its
-- tempo, its key, how loud it is from start to finish, how busy and
-- how bright, and a description of its timbre. Arithmetic and reading
-- only; Analyse runs the programs and Catalog keeps the result.
--
-- EVERYTHING AN ANALYSIS MEASURES IS KEPT, SO NO RECORDING IS ANALYSED
-- TWICE FOR A NEW IDEA. Analysing is the expensive part: a good part of
-- a minute of one processor for each recording, weeks for a library.
-- Working a new figure out from measurements already kept is a
-- statement over a table. So beside the columns that are asked for by
-- name, the extractor's whole document is kept (`detail`), less only
-- what can be had from the rest (`kept`), and a score such as `energy`
-- is worked out from the columns when it is wanted and is not itself
-- stored. A change to how energy is reckoned needs no recording
-- analysed again.
--
-- `analysisVersion` says what an analysis measured. A recording whose
-- analysis is of an earlier version is analysed again, after every
-- recording that has never been analysed (Catalog.unheard).
--
-- TWO PROGRAMS MEASURE, each what it is good at.
--
-- ffmpeg, in the pass that decodes the file for the extractor, measures
-- loudness the way broadcasters do (EBU R 128), which the extractor
-- nixpkgs ships is too old to do:
--
--   lufs          the loudness of the whole recording, in LUFS: about
--                 -23 for a quiet acoustic record, -8 for a modern loud
--                 master
--   lra           loudness range, in LU: how far apart its quiet and
--                 loud passages are
--   peak          the highest true peak, in dBTP; above 0 clips
--   seconds       how long the sound is
--   lead, tail    how long it is all but silent at the start and at the
--                 end, in seconds: what a change of track can skip
--   loudIn,       the loudness of its first and its last fifteen
--   loudOut       seconds of sound, in LUFS: what the track before it
--                 hands over to, and what it hands on
--   profile       its loudness at sixty four points from start to
--                 finish, in LUFS: the shape of the track, for drawing
--                 a set's rise and fall and for finding where a track
--                 has wound down
--
-- WHERE IT COMES FROM. Essentia's music extractor
-- (streaming_extractor_music, nixpkgs' essentia-extractor) reads one
-- file and writes a JSON document of several hundred measurements. The
-- catalog keeps the few that help put two tracks next to each other:
--
--   bpm           rhythm.bpm
--   key, scale    the key the extractor's estimates agree on
--                 (`chosenKey`). The extractor gives up to three, by
--                 three sets of weights for what a key sounds like:
--                 tonal.key_krumhansl, tonal.key_temperley and
--                 tonal.key_edma, the last tuned on electronic dance
--                 music. An older extractor gives one, tonal.key_key.
--   keyStrength   how sure the extractor is of the chosen key, 0 to 1
--   loudness      lowlevel.average_loudness, 0 to 1: the extractor's
--                 own measure, kept beside ffmpeg's because rows
--                 analysed before version 2 have only this one
--   danceability  rhythm.danceability, from 0 upwards; a steady
--                 machine beat scores highest
--   dynamics      lowlevel.dynamic_complexity: how much the loudness
--                 moves about, in dB
--   onsetRate     rhythm.onset_rate: notes and hits begun a second.
--                 How busy the playing is, whatever the tempo
--   brightness    lowlevel.spectral_centroid.mean, in Hz: where the
--                 weight of the spectrum sits. A ride cymbal and a
--                 trumpet raise it; a bass and a brushed snare do not
--   detail        the rest of the document (`kept`)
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
  ( analysisVersion
  , Traits (..)
  , traitsFrom
  , kept
  , Loudness (..)
  , loudnessFrom
  , quietBelow
  , profilePoints
  , energy
  , Wheel (..)
  , wheelOf
  , camelot
  , Said (..)
  , keysSaid
  , chordsSaid
  , chosenKey
  , edmaFirst
  , keyRule
  , pitchClass
  , arrayLiteral
  , describe
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (toLower, toUpper)
import Data.List (groupBy, intercalate, sortOn)
import Data.Maybe (catMaybes, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Nixtune.Catalog.Json (Value (..), at, number, numbers, text)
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
  , onsetRate, brightness :: !(Maybe Double)
  , detail :: !Value
  -- ^ the extractor's document, less what `kept` leaves out
  }
  deriving stock (Eq, Show)

-- | What an analysis measures, as a number that goes up when it
-- measures more. 1 was the tempo, the key and the extractor's own few
-- figures. 2 adds ffmpeg's loudness, the onset rate, the brightness and
-- the extractor's document.
analysisVersion :: Int
analysisVersion = 2

-- | The part of the extractor's document that is kept.
--
-- The extractor describes each thing it measures frame by frame with
-- nine statistics. The mean and the variance are kept, and the
-- covariance where there is one (the timbre's, which is what a proper
-- comparison of two timbres uses). The least, the greatest, the median
-- and the four statistics of the frame to frame change are left out, as
-- is the inverse of the covariance, which is had from the covariance.
-- The file's tags are left out because the catalog has them from the
-- probe. Everything else stays, the time of every beat included. That
-- is roughly a tenth of the document.
kept :: Value -> Value
kept = \case
  Object ms -> Object [ (k, kept v) | (k, v) <- ms, k `notElem` dropped ms ]
  Array vs -> Array (map kept vs)
  v -> v
  where
    dropped ms
      | any ((== "mean") . fst) ms = [ "min", "max", "median", "dmean", "dmean2", "dvar", "dvar2", "icov" ]
      | otherwise = [ "tags" ]

-- | Loudness, as ffmpeg's ebur128 filter measures it (the module's
-- head says what each is).
data Loudness = Loudness
  { lufs :: !Double
  , lra :: !Double
  , peak :: !(Maybe Double)
  -- ^ none for a recording that is silence throughout
  , seconds :: !Double
  , lead, tail' :: !Double
  , loudIn, loudOut :: !(Maybe Double)
  -- ^ none for a recording with nothing above `quietBelow`
  , profile :: ![Double]
  }
  deriving stock (Eq, Show)

-- | The momentary loudness, in LUFS, at or under which a recording is
-- taken to be making no sound: the run-in before the first note, the
-- room after the last.
quietBelow :: Double
quietBelow = -60

-- | How many points a profile has.
profilePoints :: Int
profilePoints = 64

-- | How much of the start and of the end `loudIn` and `loudOut` are
-- the loudness of, in seconds.
edge :: Double
edge = 15

-- | The loudness in what ffmpeg wrote: the ebur128 filter's figures,
-- ten times a second, as the ametadata filter prints them (Analyse has
-- the command). Each frame is a line "frame:N pts:N pts_time:SECONDS"
-- and then a line for each figure, "lavfi.r128.M=-23.1".
--
--   M        momentary loudness: the last 0.4 seconds
--   I        integrated loudness so far; the last frame's is the whole
--            recording's
--   LRA      loudness range so far, likewise
--   true_peak  the highest peak so far, as a fraction of full scale
--
-- A loudness is a logarithm of a power, so a span's loudness is the
-- logarithm of its mean power and not the mean of its figures.
--
-- THE SILENCES ERR TOWARDS KEEPING SOUND. They are for a change of
-- track to skip, and skipping a first note is the worse mistake. The
-- filter gives no figure until its 0.4 second window is full, so sound
-- first seen in the first full window may have begun at the very
-- start, and `lead` is then nothing. At the end the last note stays in
-- the window for up to 0.4 seconds after it stops, so `tail'` is short
-- by up to that much. Elsewhere `lead` is right to a tenth of a second.
loudnessFrom :: ByteString -> Either String Loudness
loudnessFrom written = case frames of
  [] -> Left "ffmpeg measured no loudness"
  _ ->
    Right
      Loudness
        { lufs = lastOf "I" (-70)
        , lra = lastOf "LRA" 0
        , peak = case maximum (0 : mapMaybe (lookupKey "true_peak") frames) of
            p | p > 0 -> Just (20 * logBase 10 p)
            _ -> Nothing
        , seconds = whole
        , lead = maybe whole (\(t, _) -> if t <= window then 0 else t) firstHeard
        , tail' = maybe 0 (\(t, _) -> max 0 (whole - t - step)) lastHeard
        , loudIn = (\(t, _) -> span' t (t + edge)) <$> firstHeard
        , loudOut = (\(t, _) -> span' (t + step - edge) (t + step)) <$> lastHeard
        , profile = map meanLoudness (chunks profilePoints momentary)
        }
  where
    step = 0.1
    -- When the filter's window is first full, with half a frame of
    -- slack for a time that is a sum of tenths.
    window = 0.35
    -- A frame: when it is, and its figures by name.
    frames :: [(Double, [(ByteString, Double)])]
    frames = go (B.lines written)
      where
        go [] = []
        go (l : rest)
          | "frame:" `B.isPrefixOf` l =
              let (own, after) = break ("frame:" `B.isPrefixOf`) rest
                  at' = listToMaybe [ t | w <- B.words l, Just v <- [ B.stripPrefix "pts_time:" w ], Just t <- [ readDouble v ] ]
                  figures = [ (k, d) | f <- own, Just kv <- [ B.stripPrefix "lavfi.r128." f ], let (k, v) = B.break (== '=') kv, Just d <- [ readDouble (B.drop 1 v) ] ]
               in maybe id (\t -> ((t, figures) :)) at' (go after)
          | otherwise = go rest
    lookupKey k (_, fs) = lookup k fs
    lastOf k otherwise' = maybe otherwise' id (listToMaybe (mapMaybe (lookupKey k) (reverse frames)))
    momentary = [ (t, m) | f@(t, _) <- frames, Just m <- [ lookupKey "M" f ] ]
    whole = maybe 0 ((+ step) . fst) (listToMaybe (reverse frames))
    heard = filter ((> quietBelow) . snd) momentary
    firstHeard = listToMaybe heard
    lastHeard = listToMaybe (reverse heard)
    -- Half a frame of slack at each end: the times are sums of tenths,
    -- which a float does not hold exactly, and a frame on the line
    -- belongs to the span it starts.
    span' from to = meanLoudness [ x | x@(t, _) <- momentary, t >= from - step / 2, t < to - step / 2 ]
    -- The loudness of a run of frames: of their mean power, and never
    -- under the filter's own floor.
    meanLoudness [] = -70
    meanLoudness xs =
      let power = sum [ 10 ** (m / 10) | (_, m) <- xs ] / fromIntegral (length xs)
       in if power > 0 then max (-70) (10 * logBase 10 power) else -70

-- | A list cut into so many runs of as near the same length as can be,
-- in order; fewer runs when there are fewer things than that.
chunks :: Int -> [a] -> [[a]]
chunks n xs = [ take (hi i - lo i) (drop (lo i) xs) | i <- [ 0 .. parts - 1 ] ]
  where
    len = length xs
    parts = min n len
    lo i = i * len `div` parts
    hi i = (i + 1) * len `div` parts

-- | A number as ffmpeg prints one: -23.1, 0.044, 12, and nan or inf,
-- which are no number.
readDouble :: ByteString -> Maybe Double
readDouble t = case reads (fixUp (B.unpack t)) of
  [ (d, "") ] | not (isNaN d || isInfinite d) -> Just d
  _ -> Nothing
  where
    -- Haskell reads 5 and 0.5 and -0.5, and not .5 or 5.
    fixUp ('-' : rest) = '-' : fixUp rest
    fixUp ('.' : rest) = '0' : '.' : rest
    fixUp other = if not (null other) && last other == '.' then other <> "0" else other

-- | How much a recording lifts a room, from 1 to 10, from what has been
-- measured of it. None without ffmpeg's loudness, which an analysis
-- before version 2 does not have.
--
-- THIS IS A FIRST RECKONING AND HAS NOT BEEN SET AGAINST ANYONE'S EARS.
-- It is the weighted mean of up to five things, each brought to a scale
-- of 0 to 1, over those that were measured:
--
--   how loud      lufs, -30 to -8            weight 0.35
--   how busy      onsetRate, 0 to 6 a second 0.25
--   how bright    brightness, 500 to 3000 Hz 0.15
--   how steady    danceability, 0 to 3       0.15
--   how fast      bpm, 60 to 180             0.10
--
-- Loudness leads because it is what a room feels first, and it is also
-- the weakest part: a 1959 record and its 2010 remaster differ by ten
-- LUFS and are the same performance. Nothing is stored from this, so
-- the weights and the ranges can change without a recording being
-- analysed again (`nixtune-catalog sound FILE` prints it, for trying
-- them on records whose energy is known).
energy :: Traits -> Loudness -> Double
energy t l = 1 + 9 * (sum [ w * x | (w, x) <- terms ] / sum (map fst terms))
  where
    terms =
      catMaybes
        [ Just (0.35, scaled (-30) (-8) (lufs l))
        , (\d -> (0.25, scaled 0 6 d)) <$> onsetRate t
        , (\d -> (0.15, scaled 500 3000 d)) <$> brightness t
        , (\d -> (0.15, scaled 0 3 d)) <$> danceability t
        , (\d -> (0.10, scaled 60 180 d)) <$> bpm t
        ]
    scaled lo hi d = max 0 (min 1 ((d - lo) / (hi - lo)))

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

-- | One estimate of a key: whose it is, the tonic, the mode, and how
-- sure it was.
data Said = Said
  { who :: !ByteString
  , tonicSaid :: !ByteString
  , modeSaid :: !ByteString
  , sure :: !(Maybe Double)
  }
  deriving stock (Eq, Show)

-- | Which way of choosing among the estimates a row's key was chosen
-- by. A row chosen by an earlier way is chosen again from the
-- document kept with it, without the file being analysed again.
--
--   0  the first estimate found, EDMA's before the others
--   1  `chosenKey`
keyRule :: Int
keyRule = 1

-- | Every estimate of the key in an extractor's document, in the order
-- they are trusted when nothing else separates them: Krumhansl's and
-- Temperley's weights, which were measured on listeners and on written
-- music, before EDMA's, which were fitted to electronic dance music.
keysSaid :: Value -> [Said]
keysSaid doc =
  mapMaybe from [ ("krumhansl", [ "tonal", "key_krumhansl" ]), ("temperley", [ "tonal", "key_temperley" ]), ("edma", [ "tonal", "key_edma" ]) ]
    <> maybe [] pure (Said "extractor" <$> str [ "tonal", "key_key" ] <*> (B.map toLower <$> str [ "tonal", "key_scale" ]) <*> pure (num [ "tonal", "key_strength" ]))
  where
    from (name, path) = Said name <$> str (path <> [ "key" ]) <*> (B.map toLower <$> str (path <> [ "scale" ])) <*> pure (num (path <> [ "strength" ]))
    num path = at path doc >>= number
    str path = at path doc >>= text

-- | The key the extractor reckons from the chords it heard, where it
-- gives one (tonal.chords_key, tonal.chords_scale). It is a fourth
-- opinion, reached another way: from which chords come up most, where
-- the others weigh every note sounded. It is shown beside the others
-- and has no vote, since nothing here has measured how far to trust
-- it.
chordsSaid :: Value -> Maybe Said
chordsSaid doc = Said "chords" <$> (at [ "tonal", "chords_key" ] doc >>= text) <*> (B.map toLower <$> (at [ "tonal", "chords_scale" ] doc >>= text)) <*> pure Nothing

-- | The key to go by, of several estimates.
--
-- WHY NOT THE FIRST. Until 2026-12-18 the key was the first estimate
-- in the document, and EDMA's came first. The owner found Metallica's
-- records filed mostly under A minor, which they are not: they are in
-- E minor. EDMA's weights are fitted to electronic dance music and
-- were deciding the key of every jazz and rock record in the library
-- by themselves, with two other estimates beside them unread.
--
--   a key two or more estimates give   is the key. Its strength is the
--                                      greatest any of them gave it.
--   all of them differ                 the one its estimate was surest
--                                      of; between equals, the order
--                                      of `keysSaid`
--
-- Two estimates give one key when they are the same place on the
-- wheel, so Eb minor and D# minor are one.
--
-- WHAT THIS DOES NOT MEND. All three estimates weigh the notes a track
-- sounds against what a major and a minor key sound like. Metal that
-- sits on E and plays F natural over it (the Phrygian mode) sounds the
-- notes of A minor exactly, and all three may say A minor together.
-- Agreement among them then says nothing. `nixtune-catalog keys`
-- prints every estimate for a track, the chords' among them, so that
-- can be seen on the owner's own files before anything is built on it.
chosenKey :: [Said] -> Maybe Said
chosenKey said = case sortOn (\g -> (Down (length g), Down (maximum (map (sure . snd) g)), minimum (map fst g))) groups of
  (g : _) -> case sortOn fst g of
    ((_, first) : _) -> Just first { sure = maximum (map (sure . snd) g) }
    [] -> Nothing
  [] -> Nothing
  where
    placed = [ (n, s) | (n, s) <- zip [ 0 :: Int .. ] said, Just _ <- [ wheelOf (tonicSaid s) (modeSaid s) ] ]
    groups = groupBy (\a b -> place' a == place' b) (sortOn place' placed)
    place' (_, s) = (\w -> (place w, minor w)) <$> wheelOf (tonicSaid s) (modeSaid s)

-- | What the key was before `chosenKey`: the extractor's own where it
-- gave one, and otherwise EDMA's, then Krumhansl's, then Temperley's.
-- Kept so the difference the change makes can be counted.
edmaFirst :: [Said] -> Maybe Said
edmaFirst said = listToMaybe (mapMaybe (\name -> listToMaybe (filter ((== name) . who) said)) [ "extractor", "edma", "krumhansl", "temperley" ])

-- | The traits in an extractor's document. A document with neither a
-- tempo nor a key is not an analysis, and the reason is given.
traitsFrom :: Value -> Either String Traits
traitsFrom doc =
  let found = positive (num [ "rhythm", "bpm" ])
      chosen = chosenKey (keysSaid doc)
      tonic = tonicSaid <$> chosen
      mode = modeSaid <$> chosen
      traits =
        Traits
          { bpm = found
          , key = tonic
          , scale = mode
          , wheel = do
              t <- tonic
              m <- mode
              wheelOf t m
          , keyStrength = chosen >>= sure
          , loudness = num [ "lowlevel", "average_loudness" ]
          , danceability = num [ "rhythm", "danceability" ]
          , dynamics = num [ "lowlevel", "dynamic_complexity" ]
          , timbre = maybe [] id (at [ "lowlevel", "mfcc", "mean" ] doc >>= numbers)
          , onsetRate = num [ "rhythm", "onset_rate" ]
          , brightness = num [ "lowlevel", "spectral_centroid", "mean" ]
          , detail = kept doc
          }
   in if isNothing found && isNothing (wheel traits)
        then Left "the extractor's output has neither a tempo nor a key"
        else Right traits
  where
    num path = at path doc >>= number
    -- A recording with no beat is given a tempo of nothing.
    positive v = case v of
      Just d | d > 0 -> Just d
      _ -> Nothing

-- | Numbers as PostgreSQL writes an array of them, for COPY.
arrayLiteral :: [Double] -> ByteString
arrayLiteral ds = B.pack ("{" <> intercalate "," (map (\d -> showFFloat (Just 4) d "") ds) <> "}")

-- | What was found in words, a line each, for `nixtune-catalog sound`.
describe :: Traits -> Loudness -> [String]
describe t l =
  [ "tempo: " <> maybe "none found" (\d -> showFFloat (Just 1) d " bpm") (bpm t)
  , "key: "
      <> case (key t, scale t, wheel t) of
        (Just k, Just s, Just w) -> B.unpack k <> " " <> B.unpack s <> ", " <> B.unpack (camelot w) <> " on the wheel" <> maybe "" (\d -> ", strength " <> showFFloat (Just 2) d "") (keyStrength t)
        _ -> "none found"
  , "loudness: " <> showFFloat (Just 1) (lufs l) " LUFS, range " <> showFFloat (Just 1) (lra l) " LU, true peak " <> maybe "none" (\d -> showFFloat (Just 1) d " dBTP") (peak l)
  , "length: " <> showFFloat (Just 1) (seconds l) " s, silent for " <> showFFloat (Just 1) (lead l) " s at the start and " <> showFFloat (Just 1) (tail' l) " s at the end"
  , "comes in at " <> lu (loudIn l) <> " and goes out at " <> lu (loudOut l) <> " (the first and last 15 s of sound)"
  , "shape, start to finish, in LUFS: " <> unwords (map (\d -> show (round d :: Int)) (profile l))
  , "onsets: " <> maybe "none found" (\d -> showFFloat (Just 2) d " a second") (onsetRate t)
  , "brightness: " <> maybe "none found" (\d -> showFFloat (Just 0) d " Hz") (brightness t)
  , "danceability: " <> shown (danceability t)
  , "dynamics: " <> shown (dynamics t)
  , "the extractor's own loudness: " <> shown (loudness t)
  , "timbre: " <> (if null (timbre t) then "none found" else show (length (timbre t)) <> " numbers")
  , "energy, 1 to 10: " <> showFFloat (Just 1) (energy t l) " (a first reckoning; see Sound.energy)"
  ]
  where
    shown = maybe "none found" (\d -> showFFloat (Just 2) d "")
    lu = maybe "nothing" (\d -> showFFloat (Just 1) d " LUFS")
