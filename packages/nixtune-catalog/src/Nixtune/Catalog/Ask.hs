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
  , recordingsUrl
  , recordingsFrom
  , shaped
  , askSound
  , askRecording
  , askRecordingAgain
  , askRecordings
  , again
  , busy
  , busyWaits
  , Pressing (..)
  , Album (..)
  , pressingsUrl
  , pressingsFrom
  , firstPressed
  , askAlbum
  , Release (..)
  , Medium (..)
  , Slot (..)
  , releasesUrl
  , releasesFrom
  , askReleases
  ) where

import Control.Concurrent (threadDelay)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isHexDigit, toLower)
import Data.List (group, sort, sortOn)
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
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
--
-- AcoustID's page on its web service says that from 1 January 2027 a
-- lookup is refused (error 21, user_key_required) unless it also
-- carries the key of the person asking, `user`, which is on that
-- person's own page at acoustid.org. Until then it may be left out.
soundForm :: ByteString -> Maybe ByteString -> Int -> ByteString -> ByteString
soundForm key user secs letters =
  "client=" <> key <> maybe "" ("&user=" <>) user <> "&meta=recordings+sources&duration=" <> B.pack (show secs) <> "&fingerprint=" <> letters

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
askSound :: Curl -> ByteString -> Maybe ByteString -> Int -> ByteString -> IO (Either String [Match])
askSound curl key user secs letters = do
  out <- capture patience (cPath curl) [ "-sS", "--max-time", "30", "-A", cAgent curl, "--data-binary", "@-", soundAddress ] (soundForm key user secs letters)
  pure (out >>= matchesFrom)

-- ---------------------------------------------------------------------
-- MusicBrainz

-- | Where a recording is asked about, or nothing when what the tag
-- holds is not shaped like an id: 36 characters, hexadecimal in groups
-- of 8, 4, 4, 4 and 12. Only an id of that shape is ever put in an
-- address.
recordingUrl :: ByteString -> Maybe String
recordingUrl ident
  | shaped ident = Just ("https://musicbrainz.org/ws/2/recording/" <> B.unpack (B.map toLower ident) <> "?fmt=json")
  | otherwise = Nothing

-- | Whether a tag's value is shaped like an id.
shaped :: ByteString -> Bool
shaped ident = map B.length groups == [ 8, 4, 4, 4, 12 ] && all (B.all isHexDigit) groups
  where
    groups = B.split '-' ident

-- | Where many recordings are asked about at once: MusicBrainz's
-- search, asked for the recordings with any of these ids. One question
-- then does the work of as many as there are ids, which is kinder to a
-- server that turns away one question in five and a hundred times
-- quicker. Ids that are not shaped like one are left out.
--
-- The search knows a recording only by the id it goes by now. An id
-- that has been merged into another, or that there is no recording
-- for, is simply not in the answer, and is asked about by itself
-- afterwards (`recordingUrl`), where MusicBrainz says which it is.
recordingsUrl :: [ByteString] -> String
recordingsUrl idents =
  "https://musicbrainz.org/ws/2/recording?fmt=json&limit=100&query=rid%3A%28"
    <> B.unpack (B.intercalate "%20OR%20" (map (B.map toLower) (filter shaped idents)))
    <> "%29"

-- | What curl printed, as the answer and the number the server
-- answered with, which curl is asked to add on a line of its own.
numbered :: ByteString -> (ByteString, Maybe Int)
numbered out = case B.elemIndexEnd '\n' trimmed of
  Just i -> (B.take i trimmed, fst <$> B.readInt (B.drop (i + 1) trimmed))
  Nothing -> ("", fst <$> B.readInt trimmed)
  where
    trimmed = B.dropWhileEnd (`elem` [ '\n', '\r', ' ' ]) out

-- | One recording out of an answer of either kind.
recordingIn :: Value -> Maybe Recording
recordingIn doc = do
  ident <- Json.at [ "id" ] doc >>= Json.text
  pure
    Recording
      { nowId = B.map toLower ident
      , lengthMs = round <$> (Json.at [ "length" ] doc >>= Json.number)
      , rTitle = Json.at [ "title" ] doc >>= Json.text
      , note = case Json.at [ "disambiguation" ] doc >>= Json.text of
          Just d | not (B.null d) -> Just d
          _ -> Nothing
      }

-- | The search's answer read: the recordings it found, each under the
-- id it goes by.
recordingsFrom :: ByteString -> Either String [Recording]
recordingsFrom out = case numbered out of
  (body, Just 200) -> case Json.parse body of
    Nothing -> Left "MusicBrainz's answer is not JSON"
    Just doc -> case Json.at [ "recordings" ] doc of
      Just (Array rs) -> Right (mapMaybe recordingIn rs)
      _ -> Left "MusicBrainz's answer lists no recordings"
  (_, Just n)
    | n == 503 || n == 429 -> Left busy
    | otherwise -> Left ("MusicBrainz answered " <> show n)
  (_, Nothing) -> Left "MusicBrainz gave no answer"

-- | What curl printed for a recording, read: the answer, and on a line
-- of its own after it the number the server answered with, which curl
-- is asked to add. A recording there is none of is `Nothing`. A server
-- that is busy, or anything else, is a reason, and the id is asked
-- about again later.
recordingFrom :: ByteString -> Either String (Maybe Recording)
recordingFrom out = case numbered out of
  (body, Just 200) -> case Json.parse body of
    Nothing -> Left "MusicBrainz's answer is not JSON"
    Just doc -> maybe (Left "MusicBrainz's answer names no recording") (Right . Just) (recordingIn doc)
  (_, Just n)
    | n == 404 || n == 400 -> Right Nothing
    | n == 503 || n == 429 -> Left busy
    | otherwise -> Left ("MusicBrainz answered " <> show n)
  (_, Nothing) -> Left "MusicBrainz gave no answer"

-- | What a server too busy to answer is read as.
busy :: String
busy = "MusicBrainz is busy"

-- | How long to wait before asking MusicBrainz the same thing again,
-- in seconds, each time it gives no answer. After the last it is a
-- failure.
--
-- MusicBrainz gives no answer to a good share of questions at any time
-- of day, however slowly it is asked: its limit is on everybody
-- together as well as on each asker. On blade on 2026-12-17 about one
-- question in five got "busy", or a connection closed while it was
-- being made, and the next question a few seconds later was answered.
busyWaits :: [Int]
busyWaits = [ 2, 4, 8, 16, 32 ]

-- | Ask about one recording id, and ask again after each wait for as
-- long as there is no answer of any kind: a busy server, a connection
-- that was closed, an answer that cannot be read. "There is no such
-- recording" is an answer and is not asked again.
askRecordingAgain :: [Int] -> Curl -> String -> IO (Either String (Maybe Recording))
askRecordingAgain waits curl address = again waits (askRecording curl address)

-- ---------------------------------------------------------------------
-- An album as it was first released
--
-- MusicBrainz keeps every edition of an album under one release group:
-- the LP of 1969, the CD of 1987, the remaster, and the box of 2019
-- whose second and third discs are session takes and demos. A file
-- from any of them carries the group's id and the album's name. So
-- "every track of Abbey Road" is forty tracks where the record has
-- seventeen.
--
-- What the record has is how many tracks it had when it first came
-- out. A later edition nearly always starts with those, in that order,
-- and puts what it adds after them: at the end of the disc, or on
-- discs of their own. So a track is on the album proper when it falls
-- within that many, counting through its own edition's discs.
--
-- One question to MusicBrainz gives both halves: every release in the
-- group, each with its date, whether it is official, and how many
-- tracks each of its discs has.

-- | One release of a group, as far as this needs it.
data Pressing = Pressing
  { pId :: !ByteString
  , pDate :: !ByteString
  -- ^ "1969-09-26", "1969", or empty
  , pOfficial :: !Bool
  , pMedia :: ![Int]
  -- ^ how many tracks each disc has, in order
  }
  deriving stock (Eq, Show)

-- | What is kept about a release group.
data Album = Album
  { aYear :: !(Maybe Int)
  -- ^ the year it first came out
  , aTracks :: !(Maybe Int)
  -- ^ how many tracks it had then
  , aPressings :: ![Pressing]
  }
  deriving stock (Eq, Show)

-- | Where a group's releases are asked for, a hundred at a time.
pressingsUrl :: ByteString -> Int -> Maybe String
pressingsUrl ident from
  | shaped ident =
      Just ("https://musicbrainz.org/ws/2/release?release-group=" <> B.unpack (B.map toLower ident) <> "&inc=media&limit=100&offset=" <> show (max 0 from) <> "&fmt=json")
  | otherwise = Nothing

-- | One page of a group's releases read: how many there are in all,
-- and the ones on this page. A group MusicBrainz does not know is
-- `Nothing`.
pressingsFrom :: ByteString -> Either String (Maybe (Int, [Pressing]))
pressingsFrom out = case numbered out of
  (body, Just 200) -> case Json.parse body of
    Nothing -> Left "MusicBrainz's answer is not JSON"
    Just doc -> case Json.at [ "releases" ] doc of
      Just (Array rs) -> Right (Just (maybe (length rs) round (Json.at [ "release-count" ] doc >>= Json.number), mapMaybe pressing rs))
      _ -> Left "MusicBrainz's answer lists no releases"
  (_, Just n)
    | n == 404 || n == 400 -> Right Nothing
    | n == 503 || n == 429 -> Left busy
    | otherwise -> Left ("MusicBrainz answered " <> show n)
  (_, Nothing) -> Left "MusicBrainz gave no answer"
  where
    pressing r = do
      ident <- Json.at [ "id" ] r >>= Json.text
      let media = case Json.at [ "media" ] r of
            Just (Array ms) -> [ maybe 0 round (Json.at [ "track-count" ] m >>= Json.number) | m <- sortOn place ms ]
            _ -> []
          place m = maybe (0 :: Int) round (Json.at [ "position" ] m >>= Json.number)
      pure
        Pressing
          { pId = B.map toLower ident
          , pDate = maybe "" id (Json.at [ "date" ] r >>= Json.text)
          , pOfficial = (Json.at [ "status" ] r >>= Json.text) == Just "Official"
          , pMedia = media
          }

-- | The year a group first came out and how many tracks it had then.
--
-- The year is the earliest on an official release that says when it
-- came out. The count is the commonest among the official releases of
-- that year, because one of them is sometimes an oddity: a promotional
-- sampler, a cassette with a track added. When two counts are as
-- common the larger is taken, since a count that is too large leaves
-- extras in and one that is too small cuts the record short. With no
-- official release dated, any dated release is gone by.
firstPressed :: [Pressing] -> Maybe (Int, Int)
firstPressed ps = case filter (\(_, p) -> pOfficial p) dated of
  [] -> pick dated
  official -> pick official
  where
    dated = [ (y, p) | p <- ps, Just y <- [ yearOf (pDate p) ], sum (pMedia p) > 0 ]
    yearOf d = case B.readInt (B.take 4 d) of
      Just (y, rest) | B.null rest && y > 1800 && y < 3000 -> Just y
      _ -> Nothing
    pick [] = Nothing
    pick found =
      let first = minimum (map fst found)
          counts = [ sum (pMedia p) | (y, p) <- found, y == first ]
          byCommonness = sortOn (\g -> (Down (length g), Down (head' g))) (group (sort counts))
       in case byCommonness of
            (g : _) -> Just (first, head' g)
            [] -> Nothing
    head' = foldr const 0

-- | How many pages of a group's releases are read: a thousand releases.
-- The few groups with more are judged by their first thousand.
pagesAtMost :: Int
pagesAtMost = 10

-- | Ask MusicBrainz for every release of a group, a page after
-- another with `pause` seconds between, each page asked again while
-- there is no answer. `Nothing` is a group it does not know.
askAlbum :: [Int] -> Double -> Curl -> ByteString -> IO (Either String (Maybe Album))
askAlbum waits pause curl ident = go 0 []
  where
    go page sofar = case pressingsUrl ident (page * 100) of
      Nothing -> pure (Right Nothing)
      Just address -> do
        r <- again waits (page' address)
        case r of
          Left why -> pure (Left why)
          Right Nothing -> pure (Right Nothing)
          Right (Just (count, ps)) ->
            let all' = sofar <> ps
             in if null ps || length all' >= count || page + 1 >= pagesAtMost
                  then pure (Right (Just (Album (fst <$> firstPressed all') (snd <$> firstPressed all') all')))
                  else threadDelay (round (pause * 1e6)) >> go (page + 1) all'
    page' address = do
      out <- capture patience (cPath curl) [ "-sS", "-L", "--max-redirs", "3", "--proto-redir", "=https", "--max-time", "30", "-A", cAgent curl, "-w", "\n%{http_code}", address ] ""
      pure (out >>= pressingsFrom)

-- | Ask, and ask again after each wait for as long as there is no
-- answer.
again :: [Int] -> IO (Either String a) -> IO (Either String a)
again waits ask = do
  r <- ask
  case (r, waits) of
    (Left _, w : rest) -> threadDelay (w * 1000000) >> again rest ask
    _ -> pure r

-- | Ask MusicBrainz's search about many recording ids at once.
askRecordings :: Curl -> [ByteString] -> IO (Either String [Recording])
askRecordings curl idents = do
  out <- capture patience (cPath curl) [ "-sS", "-L", "--max-redirs", "3", "--proto-redir", "=https", "--max-time", "30", "-A", cAgent curl, "-w", "\n%{http_code}", recordingsUrl idents ] ""
  pure (out >>= recordingsFrom)

-- | Ask MusicBrainz about one recording id. The caller has made the
-- address with `recordingUrl`.
--
-- curl follows where it is sent on (-L). MusicBrainz answers a
-- question about an id that has been merged into another by sending
-- the asker on to the other, and the answer there carries the id it
-- goes by now (`nowId`). It is kept to MusicBrainz's own protocol and
-- to three steps.
askRecording :: Curl -> String -> IO (Either String (Maybe Recording))
askRecording curl address = do
  out <- capture patience (cPath curl) [ "-sS", "-L", "--max-redirs", "3", "--proto-redir", "=https", "--max-time", "30", "-A", cAgent curl, "-w", "\n%{http_code}", address ] ""
  pure (out >>= recordingFrom)

-- ---------------------------------------------------------------------
-- The releases a recording is on
--
-- What Picard looked up to name a file: every release that has the
-- recording, each with its title, who it is by, when it came out, and
-- every track of every disc with the recording that track is. One
-- question answers for a whole album, since the other files of the
-- album are other tracks of the same releases.

-- | One track of a release.
data Slot = Slot
  { sPosition :: !Int
  -- ^ where it is on its disc, counted from one
  , sTrackId :: !ByteString
  , sRecording :: !ByteString
  , sTitle :: !ByteString
  -- ^ as the release prints it, which is what Picard put in the title
  , sArtist :: !ByteString
  , sArtistIds :: ![ByteString]
  }
  deriving stock (Eq, Show)

-- | One disc.
data Medium = Medium
  { mPosition :: !Int
  , mCount :: !Int
  -- ^ how many tracks it has
  , mSlots :: ![Slot]
  }
  deriving stock (Eq, Show)

data Release = Release
  { relId :: !ByteString
  , relTitle :: !ByteString
  , relArtist :: !ByteString
  , relArtistIds :: ![ByteString]
  , relDate :: !ByteString
  -- ^ "1969-09-26", "1969", or empty
  , relOfficial :: !Bool
  , relStatus :: !ByteString
  , relGroup :: !ByteString
  , relKind :: !ByteString
  -- ^ "Album", "Single", "EP", or empty
  , relKinds :: ![ByteString]
  -- ^ "Compilation", "Live", "Soundtrack" and the like
  , relMedia :: ![Medium]
  }
  deriving stock (Eq, Show)

-- | Where the releases of a recording are asked for. MusicBrainz gives
-- at most a hundred a page, and fewer when their tracks pass five
-- hundred, so the next page starts after as many as have come.
releasesUrl :: ByteString -> Int -> Maybe String
releasesUrl ident from
  | shaped ident =
      Just ("https://musicbrainz.org/ws/2/release?recording=" <> B.unpack (B.map toLower ident) <> "&inc=artist-credits+release-groups+media+recordings&limit=100&offset=" <> show (max 0 from) <> "&fmt=json")
  | otherwise = Nothing

-- | An artist credit as it is printed, and the ids in it.
credit :: Value -> (ByteString, [ByteString])
credit v = case Json.at [ "artist-credit" ] v of
  Just (Array cs) ->
    ( B.concat [ maybe "" id (Json.at [ "name" ] c >>= Json.text) <> maybe "" id (Json.at [ "joinphrase" ] c >>= Json.text) | c <- cs ]
    , mapMaybe (\c -> B.map toLower <$> (Json.at [ "artist", "id" ] c >>= Json.text)) cs
    )
  _ -> ("", [])

-- | One page of a recording's releases read: how many there are in
-- all, and the ones on this page. A recording MusicBrainz does not
-- know is `Nothing`.
releasesFrom :: ByteString -> Either String (Maybe (Int, [Release]))
releasesFrom out = case numbered out of
  (body, Just 200) -> case Json.parse body of
    Nothing -> Left "MusicBrainz's answer is not JSON"
    Just doc -> case Json.at [ "releases" ] doc of
      Just (Array rs) -> Right (Just (maybe (length rs) round (Json.at [ "release-count" ] doc >>= Json.number), mapMaybe release rs))
      _ -> Left "MusicBrainz's answer lists no releases"
  (_, Just n)
    | n == 404 || n == 400 -> Right Nothing
    | n == 503 || n == 429 -> Left busy
    | otherwise -> Left ("MusicBrainz answered " <> show n)
  (_, Nothing) -> Left "MusicBrainz gave no answer"
  where
    int v = maybe (0 :: Int) round (v >>= Json.number)
    str v = maybe "" id (v >>= Json.text)
    release r = do
      ident <- Json.at [ "id" ] r >>= Json.text
      title <- Json.at [ "title" ] r >>= Json.text
      let (by, ids) = credit r
          media = case Json.at [ "media" ] r of
            Just (Array ms) -> sortOn mPosition (map medium ms)
            _ -> []
          status = str (Json.at [ "status" ] r)
      pure
        Release
          { relId = B.map toLower ident
          , relTitle = title
          , relArtist = by
          , relArtistIds = ids
          , relDate = str (Json.at [ "date" ] r)
          , relOfficial = status == "Official"
          , relStatus = status
          , relGroup = B.map toLower (str (Json.at [ "release-group", "id" ] r))
          , relKind = str (Json.at [ "release-group", "primary-type" ] r)
          , relKinds = case Json.at [ "release-group", "secondary-types" ] r of
              Just (Array ks) -> mapMaybe Json.text ks
              _ -> []
          , relMedia = media
          }
    medium m =
      let slots = case Json.at [ "tracks" ] m of
            Just (Array ts) -> sortOn sPosition (mapMaybe slot ts)
            _ -> []
       in Medium { mPosition = int (Json.at [ "position" ] m), mCount = max (length slots) (int (Json.at [ "track-count" ] m)), mSlots = slots }
    slot t = do
      ident <- Json.at [ "id" ] t >>= Json.text
      recording <- Json.at [ "recording", "id" ] t >>= Json.text
      let (by, ids) = credit t
      pure
        Slot
          { sPosition = int (Json.at [ "position" ] t)
          , sTrackId = B.map toLower ident
          , sRecording = B.map toLower recording
          , sTitle = str (Json.at [ "title" ] t)
          , sArtist = by
          , sArtistIds = ids
          }

-- | How many pages of a recording's releases are read. A recording on
-- more releases than that is named from the ones read.
releasePagesAtMost :: Int
releasePagesAtMost = 8

-- | Ask MusicBrainz for the releases a recording is on, a page after
-- another with `pause` seconds between, each page asked again while
-- there is no answer. `Nothing` is a recording it does not know.
askReleases :: [Int] -> Double -> Curl -> ByteString -> IO (Either String (Maybe [Release]))
askReleases waits pause curl ident = go (0 :: Int) []
  where
    go page sofar = case releasesUrl ident (length sofar) of
      Nothing -> pure (Right Nothing)
      Just address -> do
        r <- again waits (page' address)
        case r of
          Left why -> pure (Left why)
          Right Nothing -> pure (Right Nothing)
          Right (Just (count, rs)) ->
            let all' = sofar <> rs
             in if null rs || length all' >= count || page + 1 >= releasePagesAtMost
                  then pure (Right (Just all'))
                  else threadDelay (round (pause * 1e6)) >> go (page + 1) all'
    page' address = do
      out <- capture patience (cPath curl) [ "-sS", "-L", "--max-redirs", "3", "--proto-redir", "=https", "--max-time", "60", "-A", cAgent curl, "-w", "\n%{http_code}", address ] ""
      pure (out >>= releasesFrom)
