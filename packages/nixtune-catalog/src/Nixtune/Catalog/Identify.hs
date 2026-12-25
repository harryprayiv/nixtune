-- | Saying what a new file is from its sound.
--
-- This is the part of MusicBrainz Picard the catalog had not taken
-- over. Until 2026-12-25 a new file was named from the tags it
-- arrived with, and the tags were Picard's: the owner dragged every
-- download through it. Picard matched files to albums by their old
-- tags and by clusters, and got it wrong in ways that only showed
-- later. On 2026-12-24 its renamed directory held "Aya Hamada / Bach
-- Goldberg Variations (2023)" with four files for one variation, of
-- 13, 19, 18 and 35 megabytes: other players' recordings, filed under
-- her album.
--
-- Here nothing is taken from a file but its sound and its length.
--
--   1. The file is fingerprinted (Print) and AcoustID is asked what
--      recordings that sound is (`candidates`).
--   2. MusicBrainz is asked what releases those recordings are on,
--      with every track of each (Ask.askReleases).
--   3. The files of one folder are placed together (`choose`): the
--      release that has the most of them is taken, each file gets the
--      track that is its recording, and what is left over is placed
--      the same way among the releases that remain.
--
-- A folder that is an album lands on that album, because no other
-- release has all of its recordings. A folder of loose tracks lands
-- track by track, each on the release `better` prefers: an official
-- album before a compilation, the earliest before a reissue.
--
-- THE TAGS A FILE ARRIVES WITH are a hint and no more. A recording id
-- in them is believed when AcoustID also gives it for the sound
-- (`candidates`), and a release id when that release has the file's
-- recording (`choose`). A tag the sound contradicts is not used.
--
-- Everything here is pure. Shelve does the asking and the writing.
module Nixtune.Catalog.Identify
  ( Heard (..)
  , Pick (..)
  , candidates
  , choose
  , taggedBy
  , tagsToWrite
  , retaggable
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (toLower)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Nixtune.Catalog.Ask (Match (..), Medium (..), Named (..), Release (..), Slot (..))
import Nixtune.Catalog.Name (Tagged (..))
import Nixtune.Catalog.Verdict (strong)

-- | One file, as far as placing it goes.
data Heard = Heard
  { hFile :: !FilePath
  , hRecordings :: ![ByteString]
  -- ^ the recordings its sound may be, the likeliest first
  , hRelease :: !(Maybe ByteString)
  -- ^ the release its tags name, if they name one
  , hDisc, hTrack :: !(Maybe Int)
  -- ^ where its tags say it is on that release
  }
  deriving stock (Eq, Show)

-- | Where a file was placed.
data Pick = Pick
  { pRelease :: !Release
  , pMedium :: !Medium
  , pSlot :: !Slot
  }
  deriving stock (Eq, Show)

-- | The recordings AcoustID gives for a sound, the likeliest first.
--
-- Only a match AcoustID is sure of counts (Verdict.strong). Under one
-- match there are often several recordings: the same performance
-- entered twice in MusicBrainz, and now and then a recording somebody
-- submitted against the wrong file. A recording whose length is more
-- than ten seconds from the file's is not the file. One that a tenth
-- as many people have said as have said the commonest is taken for a
-- stray submission and dropped.
--
-- When the file's own tags name one of the recordings that are left,
-- that one alone is kept: the sound and the tag agree.
candidates :: Maybe Int -> Maybe ByteString -> [Match] -> [ByteString]
candidates fileSeconds tagged matches = case [ r | Just t <- [ B.map toLower <$> tagged ], r <- kept, r == t ] of
  r : _ -> [ r ]
  [] -> kept
  where
    said = [ (recording n, fromMaybe 0 (nSources n), score m) | m <- matches, score m >= strong, n <- named m, long n, not (B.null (recording n)) ]
    long n = case (fileSeconds, nSeconds n) of
      (Just mine, Just theirs) -> abs (fromIntegral mine - theirs) <= (10 :: Double)
      _ -> True
    most = maximum (0 : [ s | (_, s, _) <- said ])
    ordered = sortOn (\(r, s, sc) -> (Down s, Down sc, r)) [ x | x@(_, s, _) <- said, s * 10 >= most ]
    kept = dedupe S.empty [ r | (r, _, _) <- ordered ]
    dedupe _ [] = []
    dedupe seen (r : rest)
      | S.member r seen = dedupe seen rest
      | otherwise = r : dedupe (S.insert r seen) rest

-- | How one release ranks against another when both hold the same
-- number of the folder's files. Smaller is better.
--
-- For two files or more: the release the files' own tags name, then a
-- release the folder fills completely, then the one whose track count
-- is nearest the number of files, so an album is not filed as the box
-- set that also has it. After that, and from the start for a file on
-- its own: official before not, an album before an EP before a single
-- before a compilation, the earliest date, and the id so that two runs
-- agree.
rank :: Int -> Release -> [(Heard, Medium, Slot)] -> (Int, Int, Int, Int, Int, ByteString, ByteString)
rank folder r placed =
  ( negate (length [ () | (h, _, _) <- placed, hRelease h == Just (relId r) ])
  , if many && length placed == total then 0 else 1
  , if many then abs (total - folder) else 0
  , if relOfficial r then 0 else 1
  , kind
  , if B.null (relDate r) then "9999" else relDate r
  , relId r
  )
  where
    many = length placed >= 2
    total = sum (map mCount (relMedia r))
    kind
      | "Compilation" `elem` relKinds r = 4
      | not (null (relKinds r)) = 3
      | relKind r == "Album" = 0
      | relKind r == "EP" = 1
      | relKind r == "Single" = 2
      | otherwise = 5

-- | The files of a folder a release has, each on its track. A track
-- is given to one file. A file takes the track its tags point at when
-- that track is its recording, and otherwise the first free track
-- that is its likeliest recording.
place :: Release -> [Heard] -> [(Heard, Medium, Slot)]
place r = go S.empty
  where
    slots = [ (m, s) | m <- relMedia r, s <- mSlots m ]
    go _ [] = []
    go used (h : rest) =
      let free = [ (order, m, s) | (m, s) <- slots, S.notMember (sTrackId s) used, Just at <- [ lookup (sRecording s) (zip (hRecordings h) [ 0 :: Int .. ]) ], let order = (pointed h m s, at, mPosition m, sPosition s) ]
       in case sortOn (\(o, _, _) -> o) free of
            (_, m, s) : _ -> (h, m, s) : go (S.insert (sTrackId s) used) rest
            [] -> go used rest
    pointed h m s = if hRelease h == Just (relId r) && hDisc h `elem` [ Nothing, Just (mPosition m) ] && hTrack h == Just (sPosition s) then 0 else 1 :: Int

-- | Place the files of one folder among the releases known. What comes
-- back is every file that was placed, and the files no release has.
choose :: [Release] -> [Heard] -> ([(FilePath, Pick)], [FilePath])
choose releases files = go files
  where
    folder = length files
    go [] = ([], [])
    go left =
      let tried = [ (r, placed) | r <- releases, let placed = place r left, not (null placed) ]
       in case sortOn (\(r, placed) -> (negate (length placed), rank folder r placed)) tried of
            [] -> ([], map hFile left)
            (r, placed) : _ ->
              let taken = S.fromList [ hFile h | (h, _, _) <- placed ]
                  (more, lost) = go [ h | h <- left, S.notMember (hFile h) taken ]
               in ([ (hFile h, Pick r m s) | (h, m, s) <- placed ] <> more, lost)

text :: ByteString -> Text
text = decodeUtf8With lenientDecode

full :: ByteString -> Maybe Text
full b = if B.null b then Nothing else Just (text b)

-- | The tags a file placed here has, as the naming takes them (Name).
taggedBy :: Pick -> Text -> Tagged
taggedBy (Pick r m s) ext =
  Tagged
    { tAlbumArtist = full (relArtist r)
    , tArtist = full (if B.null (sArtist s) then relArtist r else sArtist s)
    , tAlbum = full (relTitle r)
    , tTitle = full (sTitle s)
    , tDate = full (relDate r)
    , tRecording = full (sRecording s)
    , tTrack = Just (sPosition s)
    , tDisc = Just (mPosition m)
    , tTotalDiscs = Just (length (relMedia r))
    , tExt = ext
    }

-- | The kinds of file whose tags can be written (Retag), by extension:
-- the ones ffmpeg can copy into a new file of the same kind with every
-- tag the catalog reads. An MP4 is not among them: ffmpeg cannot write
-- the MusicBrainz ids where an MP4 keeps them.
retaggable :: Text -> Bool
retaggable ext = T.toLower ext `elem` [ "flac", "mp3", "ogg", "oga", "opus" ]

-- | The tags to write into a file placed here, as ffmpeg is given
-- them: a name and a value. The names are the ones Picard writes, so
-- anything that reads Picard's tags reads these, with one exception:
-- in an MP3 Picard keeps the recording id in a UFID frame, which
-- ffmpeg cannot write, and here it is a text frame, "MusicBrainz Track
-- Id". The catalog reads either (Probe).
--
-- A Vorbis comment (FLAC, Ogg, Opus) has the track number and the
-- count as two tags, and ID3 has them as one, "3/12".
--
-- An id with nothing to say is written empty, which removes the tag:
-- an id left over from the tags the file came with would name
-- something the file is not.
tagsToWrite :: Pick -> Text -> [(String, String)]
tagsToWrite (Pick r m s) ext =
  [ ("title", str (sTitle s))
  , ("artist", str (if B.null (sArtist s) then relArtist r else sArtist s))
  , ("album", str (relTitle r))
  , ("album_artist", str (relArtist r))
  , ("date", str (relDate r))
  ]
    <> numbers
    <> [ (key vorbis id3, str value)
       | (vorbis, id3, value) <-
           [ ("MUSICBRAINZ_TRACKID", "MusicBrainz Track Id", sRecording s)
           , ("MUSICBRAINZ_RELEASETRACKID", "MusicBrainz Release Track Id", sTrackId s)
           , ("MUSICBRAINZ_ALBUMID", "MusicBrainz Album Id", relId r)
           , ("MUSICBRAINZ_RELEASEGROUPID", "MusicBrainz Release Group Id", relGroup r)
           , ("MUSICBRAINZ_ARTISTID", "MusicBrainz Artist Id", first (if null (sArtistIds s) then relArtistIds r else sArtistIds s))
           , ("MUSICBRAINZ_ALBUMARTISTID", "MusicBrainz Album Artist Id", first (relArtistIds r))
           , ("RELEASETYPE", "MusicBrainz Album Type", B.map toLower (relKind r))
           , ("RELEASESTATUS", "MusicBrainz Album Status", B.map toLower (relStatus r))
           ]
       ]
  where
    mp3 = T.toLower ext == "mp3"
    key vorbis id3 = if mp3 then id3 else vorbis
    str = T.unpack . text
    first = fromMaybe "" . listToMaybe
    discs = length (relMedia r)
    numbers
      | mp3 = [ ("track", show (sPosition s) <> "/" <> show (mCount m)), ("disc", show (mPosition m) <> "/" <> show discs) ]
      | otherwise =
          [ ("track", show (sPosition s))
          , ("TRACKTOTAL", show (mCount m))
          , ("TOTALTRACKS", show (mCount m))
          , ("disc", show (mPosition m))
          , ("DISCTOTAL", show discs)
          , ("TOTALDISCS", show discs)
          ]
