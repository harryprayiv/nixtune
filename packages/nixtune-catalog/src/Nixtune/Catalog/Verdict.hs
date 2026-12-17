-- | Whether a file is the recording its tags say it is: what is known,
-- and what follows from it. Nothing here reads a file, a database or
-- the network. Verify gathers the evidence and this module weighs it.
--
-- THE QUESTION. A file's tags carry a MusicBrainz recording id. A
-- tagger put it there, and a tagger can be wrong: it can give a
-- concert recording the id of the studio take of the same song, and
-- then every name on the file is the studio album's. The catalog
-- cannot know what a file really is. It can ask three witnesses that
-- do not depend on one another whether the tag is believable.
--
--   LENGTH   MusicBrainz says how long the recording is. A file tagged
--            as it should run about that long. A concert take of a
--            song is rarely within a few seconds of the studio one.
--
--   SOUND    AcoustID says which recordings a fingerprint of this
--            sound has been linked to. The tagged one should be among
--            them. This witness is the weakest: the links are made
--            from other people's tags, and the mistake being looked
--            for is one other people's taggers make too.
--
--   TWINS    Other files in the library tagged as the same recording
--            should sound like this one (Print.likeness). This asks
--            nobody outside the library.
--
-- THE VERDICTS.
--
--   verified   the length agrees, AcoustID agrees, and no twin says
--              otherwise
--   plausible  nothing disagrees, and not every witness had something
--              to say
--   suspect    a witness disagrees; the reasons say which
--   unchecked  no witness has been asked yet
--   untagged   there is no recording id to check
--
-- A verdict is not a correction. Nothing is renamed and no tag is
-- written anywhere. `suspect` means a person should look.
module Nixtune.Catalog.Verdict
  ( Verdict (..)
  , Recorded (..)
  , Sounded (..)
  , Evidence (..)
  , judge
  , word
  , verdicts
  , strong
  , clock
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B

data Verdict = Verified | Plausible | Suspect | Unchecked | Untagged
  deriving stock (Eq, Show, Enum, Bounded)

-- | A verdict as the database and the status file write it.
word :: Verdict -> ByteString
word = \case
  Verified -> "verified"
  Plausible -> "plausible"
  Suspect -> "suspect"
  Unchecked -> "unchecked"
  Untagged -> "untagged"

-- | Every verdict, in the order they are reported.
verdicts :: [ByteString]
verdicts = map word [ minBound .. maxBound ]

-- | What MusicBrainz said about the tagged id.
data Recorded
  = NotAsked
  | NoSuch
  -- ^ it knows no recording with that id
  | Recorded !ByteString !(Maybe Int)
  -- ^ the id it answers to now, and the recording's length in
  -- milliseconds where it gives one
  deriving stock (Eq, Show)

-- | What AcoustID said about the sound: for each recording linked to a
-- sound that matched, the match's score. A sound it knows with no
-- recording linked is there with an empty id.
data Sounded
  = Unasked
  | Sounded ![(ByteString, Double)]
  deriving stock (Eq, Show)

data Evidence = Evidence
  { tagged :: !(Maybe ByteString)
  -- ^ the recording id in the file's tags
  , fileMs :: !(Maybe Int)
  -- ^ how long the file runs
  , recorded :: !Recorded
  , sounded :: !Sounded
  , alike :: !Int
  -- ^ other sounds in the library tagged as this recording that sound
  -- like this one
  , unlike :: !Int
  -- ^ and that do not
  }
  deriving stock (Eq, Show)

-- | A match at or over this score is AcoustID saying the sound is the
-- same. Under it, it is a resemblance and is not counted.
strong :: Double
strong = 0.8

data Length = LengthAgrees | LengthNear !Int | LengthDiffers !Int !Int | LengthUnknown
  deriving stock (Eq)

data Sound = SoundAgrees | SoundDiffers | SoundUnknown | SoundUnasked
  deriving stock (Eq)

data Twins = TwinsFine | TwinsSplit | TwinsOutvoted
  deriving stock (Eq)

-- | Lengths within four seconds, or two percent of the recording if
-- that is more, agree. MusicBrainz's length is taken from the releases
-- the recording is on, which differ among themselves by the silence
-- each pressing left around the track.
agrees :: Int -> Int
agrees ms = max 4000 (ms `div` 50)

-- | Lengths more than ten seconds apart, or five percent if that is
-- more, differ. Between the two the length says nothing.
differs :: Int -> Int
differs ms = max 10000 (ms `div` 20)

-- | Weigh the evidence: the verdict, and why, in words a person reads
-- in a list of suspects.
judge :: Evidence -> (Verdict, [String])
judge e = case tagged e of
  Nothing -> (Untagged, [ "no recording id in its tags" ])
  Just ident
    | B.null ident -> (Untagged, [ "no recording id in its tags" ])
    | recorded e == NotAsked && sounded e == Unasked && alike e + unlike e == 0 -> (Unchecked, [])
    | recorded e == NoSuch -> (Suspect, "MusicBrainz knows no recording with the id in its tags" : said)
    | lengthOf == LengthAgrees && soundOf ident == SoundAgrees && twins == TwinsFine -> (Verified, [])
    | bad ident -> (Suspect, said)
    | otherwise -> (Plausible, said)
    where
      said = lengthSaid <> soundSaid ident <> twinsSaid
      bad i = case (lengthOf, soundOf i, twins) of
        (LengthDiffers _ _, _, _) -> True
        (_, _, TwinsOutvoted) -> True
        -- AcoustID naming other recordings is not much by itself:
        -- MusicBrainz often has one performance under several ids that
        -- nobody has merged. With a length that agrees it is left at
        -- plausible. Without one there is nothing on the tag's side.
        (l, SoundDiffers, _) -> l /= LengthAgrees
        _ -> False
  where
    lengthOf = case (fileMs e, recorded e) of
      (Just file, Recorded _ (Just theirs))
        | gap <= agrees theirs -> LengthAgrees
        | gap > differs theirs -> LengthDiffers file theirs
        | otherwise -> LengthNear gap
        where
          gap = abs (file - theirs)
      _ -> LengthUnknown
    lengthSaid = case (lengthOf, recorded e) of
      (LengthDiffers file theirs, _) -> [ "it runs " <> clock file <> " and the recording it is tagged as runs " <> clock theirs ]
      (LengthNear gap, _) -> [ "its length is " <> show ((gap + 500) `div` 1000) <> " s from the recording's, which is neither close nor far" ]
      (LengthUnknown, Recorded _ Nothing) -> [ "MusicBrainz gives no length for the recording" ]
      (LengthUnknown, NotAsked) -> [ "MusicBrainz has not been asked about the recording yet" ]
      _ -> []
    names ident = ident : case recorded e of
      Recorded now _ -> [ now ]
      _ -> []
    soundOf ident = case sounded e of
      Unasked -> SoundUnasked
      Sounded ms ->
        let heard = [ r | (r, s) <- ms, s >= strong, not (B.null r) ]
         in if any (`elem` names ident) heard
              then SoundAgrees
              else if null heard then SoundUnknown else SoundDiffers
    soundSaid ident = case soundOf ident of
      SoundDiffers -> [ "AcoustID knows this sound, and not as the recording it is tagged as" ]
      SoundUnknown -> [ "AcoustID does not know this sound" ]
      SoundUnasked -> [ "AcoustID has not been asked about this sound" ]
      SoundAgrees -> []
    -- A file that sounds unlike most of the others tagged as its
    -- recording is the odd one. With one other and no more, either may
    -- be.
    twins
      | unlike e == 0 || alike e >= unlike e = TwinsFine
      | alike e == 0 && unlike e == 1 = TwinsSplit
      | otherwise = TwinsOutvoted
    twinsSaid = case twins of
      TwinsOutvoted -> [ "it sounds unlike " <> show (unlike e) <> " of the " <> show (alike e + unlike e) <> " other sounds tagged as this recording" ]
      TwinsSplit -> [ "one other sound is tagged as this recording and the two are different performances, so one of them is mistagged" ]
      TwinsFine -> []

-- | Milliseconds as minutes and seconds: 4:07.
clock :: Int -> String
clock ms =
  let s = (ms + 500) `div` 1000
      (m, r) = s `divMod` 60
   in show m <> ":" <> (if r < 10 then "0" else "") <> show r
