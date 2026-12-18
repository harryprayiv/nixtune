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
  , sameTitle
  , far
  , bySound
  , word
  , verdicts
  , strong
  , clock
  ) where

import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isAscii, toLower)
import Data.List (isPrefixOf)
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
  , namesake :: !Bool
  -- ^ AcoustID knows the sound, strongly, as a recording with the
  -- title the file carries, whatever that recording's id
  }
  deriving stock (Eq, Show)

-- | A match at or over this score is AcoustID saying the sound is the
-- same. Under it, it is a resemblance and is not counted.
strong :: Double
strong = 0.8

data Length = LengthAgrees | LengthNear !Int | LengthDiffers !Int !Int | LengthFar !Int !Int | LengthUnknown
  deriving stock (Eq)

data Sound = SoundAgrees | SoundNamesake | SoundDiffers | SoundUnknown | SoundUnasked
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

-- | Lengths more than thirty seconds apart, or a fifth of the
-- recording if that is more, are far apart: another performance, a
-- file cut short, a whole side in one file. That is enough to doubt a
-- file by itself. A length that differs by less is not (see `judge`).
far :: Int -> Int
far ms = max 30000 (ms `div` 5)

-- | Whether two titles are one, as AcoustID and a file's tags write
-- them: letters and digits only, whatever their case. "Don’t Leave the
-- Light On Baby" is "Don't Leave the Light on Baby". "Body and Soul
-- (take 2)" is not "Body and Soul", and "Hidden Place (live)" is not
-- "Hidden Place": what stands in brackets is what tells two recordings
-- of a song apart, so it is kept.
sameTitle :: ByteString -> ByteString -> Bool
sameTitle a b = not (B.null (bare a)) && bare a == bare b
  where
    -- Bytes over 127 are letters of other alphabets and accented ones,
    -- in UTF-8, and stay. Curly quotes and dashes are bytes over 127
    -- too, and are taken out by name.
    bare = B.filter (\c -> not (isAscii c) || isAlphaNum c) . B.map (\c -> if isAscii c then toLower c else c) . strip
    strip t = foldr (\mark -> B.concat . pieces mark) t [ "\226\128\152", "\226\128\153", "\226\128\156", "\226\128\157", "\226\128\144", "\226\128\145", "\226\128\147", "\226\128\148" ]
    pieces mark t = case B.breakSubstring mark t of
      (before, rest) | B.null rest -> [ before ]
                     | otherwise -> before : pieces mark (B.drop (B.length mark) rest)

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
        (LengthFar _ _, _, _) -> True
        (_, _, TwinsOutvoted) -> True
        -- A length that differs, and is not far off, is not enough by
        -- itself. It was, and the owner's list of suspects was full of
        -- files twelve and fifteen seconds from MusicBrainz's figure
        -- with nothing else against them (2026-12-18): MusicBrainz
        -- takes a recording's length from one of the releases it is
        -- on, and pressings differ by more than ten seconds in their
        -- fades and the gaps they leave. It needs a second witness:
        -- AcoustID knowing the sound as something else, or the one
        -- other file tagged as the recording being another
        -- performance.
        (LengthDiffers _ _, s, tw) -> s == SoundDiffers || tw == TwinsSplit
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
        | gap > far theirs -> LengthFar file theirs
        | gap > differs theirs -> LengthDiffers file theirs
        | otherwise -> LengthNear gap
        where
          gap = abs (file - theirs)
      _ -> LengthUnknown
    lengthSaid = case (lengthOf, recorded e) of
      (LengthDiffers file theirs, _) -> [ "it runs " <> clock file <> " and the recording it is tagged as runs " <> clock theirs ]
      (LengthFar file theirs, _) -> [ "it runs " <> clock file <> " and the recording it is tagged as runs " <> clock theirs ]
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
              else
                if null heard
                  then SoundUnknown
                  -- AcoustID names other ids, and one of them has this
                  -- file's own title. MusicBrainz keeps one performance
                  -- under several ids that nobody has merged, a
                  -- compilation's copy beside the album's, and most of
                  -- the owner's "not as the recording it is tagged as"
                  -- were Benny Goodman's Undecided known as Benny
                  -- Goodman and His Orchestra's Undecided. That is not
                  -- the sound being against the tags.
                  else if namesake e then SoundNamesake else SoundDiffers
    soundSaid ident = case soundOf ident of
      SoundDiffers -> [ "AcoustID knows this sound, and not as the recording it is tagged as" ]
      SoundNamesake -> [ "AcoustID knows this sound under another id with the same title" ]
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

-- | Whether a suspect's reasons include its SOUND being against its
-- tags: AcoustID knows the sound as another recording, or it sounds
-- unlike most of the other files tagged as its recording, or
-- MusicBrainz has no recording with its id at all.
--
-- The other way to be suspect is by length alone: the file runs longer
-- or shorter than MusicBrainz says the recording does. That is the
-- weaker ground. The same recording is cut into tracks differently
-- from one edition to the next, with a pause or applause on the end,
-- and in classical music most of all: of the owner's classical tracks
-- 252 in about 3,650 were suspect, three times the library's rate
-- (2026-12-18). A page that plays whole albums leaves out the suspects
-- this is true of and keeps the rest, marked (Api, /v1/doubts).
--
-- It reads the reasons as `judge` words them, which is why it lives
-- beside `judge`: a reason reworded there is reworded here.
bySound :: [String] -> Bool
bySound = any (\r -> any (`isPrefixOf` r) [ "AcoustID knows this sound, and not as", "it sounds unlike ", "MusicBrainz knows no recording" ])

-- | Milliseconds as minutes and seconds: 4:07.
clock :: Int -> String
clock ms =
  let s = (ms + 500) `div` 1000
      (m, r) = s `divMod` 60
   in show m <> ":" <> (if r < 10 then "0" else "") <> show r
