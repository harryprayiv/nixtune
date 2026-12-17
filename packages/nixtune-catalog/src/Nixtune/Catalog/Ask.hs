-- | The two services the verification stage asks, and what each says.
--
-- ACOUSTID is asked what a sound is. It is sent a fingerprint and the
-- file's length and answers with the sounds it knows that match, each
-- with a score and the MusicBrainz recordings people have said that
-- sound is. Anybody may say so: a fingerprint is linked to whatever
-- recording id was in the tags of the file it was sent from. So its
-- answer is one witness and is never taken alone (Verdict).
--
-- MUSICBRAINZ is asked what a recording id stands for: how long that
-- recording is, what it is called, and the note its editors keep
-- beside the title to tell it from others of the same name, which is
-- where "live, 1975-03-21: Budokan" is written. It also says when an
-- id has been merged into another, by answering with the other.
--
-- Both are asked through curl, a program on the machine, for the
-- reason psql is (Psql): the catalog then depends on nothing outside
-- GHC's own libraries. What is built and what is read back are
-- functions of their own here, tried in the package's tests, and curl
-- is run by two small ones at the end.
--
-- NOTHING ABOUT THE LIBRARY LEAVES THE MACHINE but a fingerprint with a
-- length, and a recording id. No file name, no tag, no path.
module Nixtune.Catalog.Ask
  ( Curl (..)
  , Match (..)
  , Named (..)
  , Recording (..)
  , agent
  , soundForm
  , matchesFrom
  , recordingUrl
  , recordingFrom
  , askSound
  , askRecording
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isHexDigit, toLower)
import Data.Maybe (mapMaybe)
import Nixtune.Catalog.Child (capture)
import Nixtune.Catalog.Json (Value (..))
import Nixtune.Catalog.Json qualified as Json

-- | curl, and the name the catalog gives for itself when it asks.
data Curl = Curl
  { cPath :: !FilePath
  , cAgent :: !String
  }
  deriving stock (Eq, Show)

-- | The name a service is given. MusicBrainz asks every program to say
-- what it is and how its owner can be reached, and turns away one that
-- does not.
agent :: String -> String
agent contact = "nixtune-catalog/0.1.0 ( " <> contact <> " )"

-- | A sound AcoustID knows that matches, and the recordings linked to
-- it.
data Match = Match
  { acoustid :: !ByteString
  , score :: !Double
  , named :: ![Named]
  }
  deriving stock (Eq, Show)

-- | One recording somebody has said a sound is.
data Named = Named
  { recording :: !ByteString
  , nSeconds :: !(Maybe Double)
  , nTitle :: !(Maybe ByteString)
  , nArtist :: !(Maybe ByteString)
  , nSources :: !(Maybe Int)
  -- ^ how many times that has been said
  }
  deriving stock (Eq, Show)

-- | What MusicBrainz says a recording id stands for.
data Recording = Recording
  { nowId :: !ByteString
  -- ^ the id it answers with: another, when the one asked about has
  -- been merged
  , lengthMs :: !(Maybe Int)
  , rTitle :: !(Maybe ByteString)
  , note :: !(Maybe ByteString)
  }
  deriving stock (Eq, Show)

-- | How long curl may take with one request, in seconds.
patience :: Int
patience = 45

-- ---------------------------------------------------------------------
-- AcoustID

soundAddress :: String
soundAddress = "https://api.acoustid.org/v2/lookup"

-- | The form a lookup posts. The key and the fingerprint are of
-- characters a form carries as they are (Print.packed has seen to the
-- fingerprint, `keyOk` in Verify to the key).
soundForm :: ByteString -> Int -> ByteString -> ByteString
soundForm key secs letters =
  "client=" <> key <> "&meta=recordings+sources&duration=" <> B.pack (show secs) <> "&fingerprint=" <> letters

-- | AcoustID's answer read. An answer that says it is an error is that
-- error in its own words.
matchesFrom :: ByteString -> Either String [Match]
matchesFrom body = case Json.parse body of
  Nothing -> Left "AcoustID's answer is not JSON"
  Just doc -> case Json.at [ "status" ] doc >>= Json.text of
    Just "ok" -> case Json.at [ "results" ] doc of
      Just (Array rs) -> Right (mapMaybe match rs)
      _ -> Right []
    _ -> Left ("AcoustID: " <> maybe "an answer with no status" B.unpack (Json.at [ "error", "message" ] doc >>= Json.text))
  where
    match r = do
      ident <- Json.at [ "id" ] r >>= Json.text
      s <- Json.at [ "score" ] r >>= Json.number
      let names = case Json.at [ "recordings" ] r of
            Just (Array ns) -> mapMaybe name ns
            _ -> []
      pure (Match ident s names)
    name n = do
      ident <- Json.at [ "id" ] n >>= Json.text
      let artists = case Json.at [ "artists" ] n of
            Just (Array as) -> mapMaybe (\a -> Json.at [ "name" ] a >>= Json.text) as
            _ -> []
      pure
        Named
          { recording = B.map toLower ident
          , nSeconds = Json.at [ "duration" ] n >>= Json.number
          , nTitle = Json.at [ "title" ] n >>= Json.text
          , nArtist = if null artists then Nothing else Just (B.intercalate ", " artists)
          , nSources = round <$> (Json.at [ "sources" ] n >>= Json.number)
          }

-- | Ask AcoustID what a sound is. The form, with the key in it, goes to
-- curl's standard input.
askSound :: Curl -> ByteString -> Int -> ByteString -> IO (Either String [Match])
askSound curl key secs letters = do
  out <- capture patience (cPath curl) [ "-sS", "--max-time", "30", "-A", cAgent curl, "--data-binary", "@-", soundAddress ] (soundForm key secs letters)
  pure (out >>= matchesFrom)

-- ---------------------------------------------------------------------
-- MusicBrainz

-- | Where a recording is asked about, or nothing when what the tag
-- holds is not shaped like an id: 36 characters, hexadecimal in groups
-- of 8, 4, 4, 4 and 12. Only an id of that shape is ever put in an
-- address.
recordingUrl :: ByteString -> Maybe String
recordingUrl ident
  | map B.length groups == [ 8, 4, 4, 4, 12 ] && all (B.all isHexDigit) groups =
      Just ("https://musicbrainz.org/ws/2/recording/" <> B.unpack (B.map toLower ident) <> "?fmt=json")
  | otherwise = Nothing
  where
    groups = B.split '-' ident

-- | What curl printed for a recording, read: the answer, and on a line
-- of its own after it the number the server answered with, which curl
-- is asked to add. A recording there is none of is `Nothing`. A server
-- that is busy, or anything else, is a reason, and the id is asked
-- about again later.
recordingFrom :: ByteString -> Either String (Maybe Recording)
recordingFrom out = case B.readInt code of
  Just (200, _) -> case Json.parse body of
    Nothing -> Left "MusicBrainz's answer is not JSON"
    Just doc -> case Json.at [ "id" ] doc >>= Json.text of
      Nothing -> Left "MusicBrainz's answer names no recording"
      Just ident ->
        Right . Just $
          Recording
            { nowId = B.map toLower ident
            , lengthMs = round <$> (Json.at [ "length" ] doc >>= Json.number)
            , rTitle = Json.at [ "title" ] doc >>= Json.text
            , note = case Json.at [ "disambiguation" ] doc >>= Json.text of
                Just d | not (B.null d) -> Just d
                _ -> Nothing
            }
  Just (n, _)
    | n == 404 || n == 400 -> Right Nothing
    | n == 503 || n == 429 -> Left "MusicBrainz is busy"
    | otherwise -> Left ("MusicBrainz answered " <> show n)
  Nothing -> Left "MusicBrainz gave no answer"
  where
    (body, code) = case B.elemIndexEnd '\n' trimmed of
      Just i -> (B.take i trimmed, B.drop (i + 1) trimmed)
      Nothing -> ("", trimmed)
    trimmed = B.dropWhileEnd (`elem` [ '\n', '\r', ' ' ]) out

-- | Ask MusicBrainz about one recording id. The caller has made the
-- address with `recordingUrl`.
askRecording :: Curl -> String -> IO (Either String (Maybe Recording))
askRecording curl address = do
  out <- capture patience (cPath curl) [ "-sS", "--max-time", "30", "-A", cAgent curl, "-w", "\n%{http_code}", address ] ""
  pure (out >>= recordingFrom)
