-- | The catalog, read over HTTP: `nixtune-catalog api`.
--
-- The database admits only the catalog's own account over the local
-- socket, and that is how it stays. This is the one door for everything
-- else: a small HTTP server, run as that account, that only reads. A
-- player's page asks it what the library's files are, and plays them
-- through MPD as before.
--
-- WHAT IT ANSWERS
--
--   GET  /v1/health   200 and "ok" while the database answers.
--
--   POST /v1/tracks   The body is file paths, one a line, each relative
--                     to its root: the string MPD calls the file, since
--                     a player's music directory is the same export
--                     (nix/module/catalog.nix). The reply is one line
--                     for each path the catalog has read, in no order,
--                     as seven fields between tabs:
--
--                       path, audio id, release group, release,
--                       recording, disc, track
--
--                     in COPY's text format, the same one Psql speaks:
--                     an absent value is \N, and tab, newline and
--                     backslash inside a value are escaped. A path the
--                     catalog has not read has no line.
--
--   POST /v1/query    The track list a player's page shows: the files
--                     that pass a filter, one row for each sound, in
--                     an order, a window at a time. The body is lines
--                     of a name, a tab and a value, the value in COPY's
--                     text format:
--
--                       genre, artist, album   a value the file's tag
--                                 must equal; several lines of one name
--                                 are alternatives. artist is the album
--                                 artist, or the artist of a file with
--                                 none, as MPD's albumartist is
--                       q         text that must be in the title,
--                                 artist, album artist, album, genre or
--                                 date, whatever the case
--                       who       a name that must be the file's
--                                 artist or its album artist, whatever
--                                 the case; several are alternatives
--                       lossless  1 for files of a lossless format only
--                       identified  1 for files that carry a MusicBrainz
--                                 recording id only
--                       once      1 for one row for each recording: of
--                                 the files that carry one recording id
--                                 the one from the earliest release is
--                                 kept, and then the best copy of that. A
--                                 file with no recording id is still one
--                                 row for each sound.
--                       from, to  the first and the last year, by the
--                                 original date, or the date of a file
--                                 with none
--                       bpm_from, bpm_to   the slowest and the fastest
--                                 tempo, in whole beats a minute. Either
--                                 leaves out every file whose recording
--                                 has no tempo in the catalog (Sound)
--                       key       a place on the Camelot wheel the
--                                 recording's key must be at, as 8A or
--                                 11B; several are alternatives
--                       like      one file's path. With it, `by` lines
--                                 say in what the result must be like
--                                 that file's recording, which is itself
--                                 left out:
--                                   key     in a key that mixes with its
--                                           key: the same place on the
--                                           wheel, or the same mode one
--                                           place either way
--                                   tempo   within 6 percent of its
--                                           tempo, or of half or twice it
--                                   genre   of its genre, whatever the
--                                           case
--                                   timbre  with a timbre to compare
--                                           with its timbre
--                                 A file whose recording has not been
--                                 analysed is like nothing by key, tempo
--                                 or timbre.
--                       sound     1 to have each row end with two more
--                                 fields, the tempo and the place on the
--                                 wheel
--                       sort      one of `sortKeys`; another name, or
--                                 none, is the library's own order,
--                                 which is by path
--                       desc      1 to turn the sort round
--                       offset, limit   the window; limit is at most
--                                 `maxPage`
--
--                     The filter is applied first, and then files that
--                     hold the same sound (one audio id) are shown
--                     once, as the best of them: lossless before lossy,
--                     then depth and rate, then one with a recording id
--                     before one without, then bit rate. So a search for an
--                     album finds its tracks even where another album
--                     holds the same recordings.
--
--                     The reply is one line a row, `queryFields`
--                     fields between tabs, in the same format:
--
--                       path, audio id, title, artist, album artist,
--                       album, date, original date, genre, disc, track,
--                       duration in ms, codec, sample rate, bits,
--                       channels, bit rate, size in bytes, when the
--                       catalog first saw it (unix seconds), 1 if it
--                       has a MusicBrainz recording id and 0 if not,
--                       composer, how many files hold this sound among
--                       those the filter passed, and how many rows the
--                       whole result has
--
--                     and, when the request said `sound 1`,
--                     `soundFields` more: the tempo in beats a minute to
--                     one decimal place, and the place on the wheel.
--                     Both are absent for a recording not analysed.
--
-- Anything else is 404 or 405. A body over `maxBody` bytes, or with
-- more than `maxPaths` lines, is 413: a page never asks for more than
-- album mode orders at once.
--
-- IT DOES NOT WRITE. Every statement it sends is a constant in this
-- file, and the paths a request names travel through COPY into a
-- temporary table, like every row the catalog writes, so nothing a
-- client sends is ever part of a statement. The session is also made
-- read-only by default once that table exists, and the server then
-- refuses an UPDATE, a DROP or a CREATE sent on it (tried). That
-- setting is a default and not a wall: a session can still open a
-- transaction as read write by saying so, and this one runs as the
-- catalog's own role, which owns the tables. What keeps the api from
-- writing is that it has no statement that does. A role with SELECT
-- alone would make the server keep it, and is not built.
--
-- IT DOES NOT SPEAK TLS AND ASKS NO PASSWORD. It is for a LAN, behind a
-- firewall that says who may reach it, and what it gives out is the
-- names of the files in a music library. A player's nginx is what a
-- browser talks to (nix/module/ui.nix proxies /catalog/ to it), so the
-- page asks its own origin and no cross-origin rule is involved.
--
-- One connection, one request, then the connection is closed. A request
-- that takes more than `patience` seconds is dropped.
module Nixtune.Catalog.Api
  ( answer
  , Request (..)
  , Problem (..)
  , parseHead
  , respond
  , maxBody
  , maxPaths
  , maxPage
  , Query (..)
  , readQuery
  , sortKeys
  , queryFields
  , soundFields
  , likenesses
  ) where

import Control.Concurrent (forkFinally)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace, toLower, toUpper)
import Network.Socket
  ( AddrInfo (..)
  , AddrInfoFlag (..)
  , Socket
  , SocketOption (..)
  , SocketType (..)
  , accept
  , bind
  , close
  , defaultHints
  , getAddrInfo
  , gracefulClose
  , listen
  , openSocket
  , setSocketOption
  , withSocketsDo
  )
import Network.Socket.ByteString (recv, sendAll)
import Nixtune.Catalog.Psql (Db, copyIn, copyLine, exec, rows, uncopyLine)
import Nixtune.Catalog.Psql qualified as Psql
import Nixtune.Catalog.Settings (Settings (..))
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)

-- | The most bytes a request's body may be. Four thousand paths, which
-- is what album mode orders at once, at five hundred bytes each.
maxBody :: Int
maxBody = 2000000

-- | The most paths one request may ask about.
maxPaths :: Int
maxPaths = 5000

-- | Seconds one request may take, from its first byte to its last.
patience :: Int
patience = 15

-- | The most rows one reply to a query holds: what album mode orders at
-- once, so a page can fetch a whole selection to queue it.
maxPage :: Int
maxPage = 4000

-- | How many fields a row of a query's reply has.
queryFields :: Int
queryFields = 23

-- | How many more a row has when the request said `sound 1`.
soundFields :: Int
soundFields = 2

data Request = Request
  { method :: !ByteString
  , target :: !ByteString
  , bodyLength :: !Int
  }
  deriving stock (Eq, Show)

data Problem
  = Malformed
  | TooLarge
  deriving stock (Eq, Show)

-- | The request line and headers, which is everything up to the blank
-- line, without it. Only Content-Length is read from the headers.
parseHead :: ByteString -> Either Problem Request
parseHead raw = case B.lines raw of
  [] -> Left Malformed
  (first : headers) -> case B.words (strip first) of
    [ m, t, v ] | "HTTP/1." `B.isPrefixOf` v -> do
      n <- lengthOf headers
      if n > maxBody then Left TooLarge else Right (Request m (B.takeWhile (/= '?') t) n)
    _ -> Left Malformed
  where
    strip = B.dropWhileEnd isSpace
    lengthOf hs =
      case [ B.dropWhile isSpace (B.drop 1 v) | h <- hs, let (k, v) = B.break (== ':') h, B.map toLower k == "content-length" ] of
        [] -> Right 0
        (v : _) -> case B.readInt (strip v) of
          Just (n, rest) | B.null rest && n >= 0 -> Right n
          _ -> Left Malformed

-- | A whole response: status, a content type, a body.
respond :: Int -> ByteString -> ByteString -> ByteString
respond code kind body =
  B.concat
    [ "HTTP/1.1 "
    , B.pack (show code)
    , " "
    , reason
    , "\r\nContent-Type: "
    , kind
    , "\r\nContent-Length: "
    , B.pack (show (B.length body))
    , "\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n"
    , body
    ]
  where
    reason = case code of
      200 -> "OK"
      400 -> "Bad Request"
      404 -> "Not Found"
      405 -> "Method Not Allowed"
      413 -> "Content Too Large"
      503 -> "Service Unavailable"
      _ -> "Error"

plain :: Int -> ByteString -> ByteString
plain code = respond code "text/plain; charset=utf-8"

say :: String -> IO ()
say = hPutStrLn stderr

-- | Listen and answer, for ever.
answer :: Settings -> IO ()
answer s = withSocketsDo $ do
  let (host, port) = listenOn s
  addr <-
    getAddrInfo (Just defaultHints { addrFlags = [ AI_PASSIVE, AI_NUMERICSERV ], addrSocketType = Stream }) (Just host) (Just (show port)) >>= \case
      (a : _) -> pure a
      [] -> ioError (userError ("cannot listen on " <> host <> ": no such address"))
  held <- newMVar Nothing
  bracket (openSocket addr) close $ \sock -> do
    setSocketOption sock ReuseAddr 1
    bind sock (addrAddress addr)
    listen sock 64
    say ("api: answering on " <> host <> ":" <> show port)
    forever $ do
      (conn, _) <- accept sock
      void (forkFinally (void (timeout (patience * 1000000) (one s held conn))) (const (gracefulClose conn 2000)))

-- | One connection: read a request, answer it.
one :: Settings -> MVar (Maybe Db) -> Socket -> IO ()
one s held conn = do
  got <- readHead conn B.empty
  reply <- case got of
    Nothing -> pure (plain 400 "that was not an HTTP request\n")
    Just (raw, extra) -> case parseHead raw of
      Left Malformed -> pure (plain 400 "that was not an HTTP request\n")
      Left TooLarge -> pure (plain 413 "the body is too large\n")
      Right r -> route s held r =<< readBody conn (bodyLength r) extra
  sendAll conn reply

-- | Read up to the blank line. What came after it in the same read is
-- the start of the body. Headers over 16 kB are not a request.
readHead :: Socket -> ByteString -> IO (Maybe (ByteString, ByteString))
readHead conn acc
  | B.length acc > 16384 = pure Nothing
  | otherwise = case B.breakSubstring "\r\n\r\n" acc of
      (h, rest) | not (B.null rest) -> pure (Just (h, B.drop 4 rest))
      _ -> do
        more <- recv conn 4096
        if B.null more then pure Nothing else readHead conn (acc <> more)

readBody :: Socket -> Int -> ByteString -> IO ByteString
readBody conn n acc
  | B.length acc >= n = pure (B.take n acc)
  | otherwise = do
      more <- recv conn 65536
      if B.null more then pure acc else readBody conn n (acc <> more)

route :: Settings -> MVar (Maybe Db) -> Request -> ByteString -> IO ByteString
route s held r body = case (target r, method r) of
  ("/v1/health", "GET") -> asking s held (\db -> rows db "select 1") (const (plain 200 "ok\n"))
  ("/v1/health", _) -> pure (plain 405 "GET only\n")
  ("/v1/tracks", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> asking s held (tracks paths) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/tracks", _) -> pure (plain 405 "POST only\n")
  ("/v1/query", "POST") -> asking s held (queried (readQuery body)) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
  ("/v1/query", _) -> pure (plain 405 "POST only\n")
  _ -> pure (plain 404 "no such thing here\n")

-- | What the catalog knows of these paths. A file under two roots at
-- the same relative path is one line: the page has one name for it.
tracks :: [ByteString] -> Db -> IO [[Maybe ByteString]]
tracks paths db = do
  exec db "delete from asked"
  copyIn db "asked (rel)" [ [ Just p ] | p <- paths ]
  rows
    db
    "select distinct on (f.rel) f.rel, t.audio_id, t.mb_release_group, t.mb_release, t.mb_recording, t.disc, t.track\
    \ from files f join tracks t on t.path = f.path\
    \ where f.stage = 'probed' and f.rel in (select rel from asked)\
    \ order by f.rel, f.path"

-- | A query, as read from a request's body.
data Query = Query
  { wants :: ![(ByteString, ByteString)]
  -- ^ genre, artist, album, who, q and key lines, and at most one
  -- like line, the values as text
  , lossless :: !Bool
  , identified :: !Bool
  -- ^ only files that carry a MusicBrainz recording id
  , perRecording :: !Bool
  -- ^ one row for each recording, not one for each sound
  , years :: !(Maybe Int, Maybe Int)
  -- ^ the first and the last year, either or both
  , tempo :: !(Maybe Int, Maybe Int)
  -- ^ the slowest and the fastest tempo, either or both
  , likeBy :: ![ByteString]
  -- ^ in what the result must be like the `like` file: names from
  -- `likenesses`. Empty when the request named no such file.
  , withSound :: !Bool
  -- ^ each row ends with the tempo and the place on the wheel
  , sortBy :: !ByteString
  , descending :: !Bool
  , offset :: !Int
  , limit :: !Int
  }
  deriving stock (Eq, Show)

-- | Read a body. A line that is not a known name and a value is left
-- out. The sort is a name from `sortKeys` or it is the library's own
-- order, and the window is numbers within bounds, so everything of a
-- query that reaches a statement is this program's own text. The
-- values a client sent are decoded here and written out again by
-- `copyIn`, so they reach the database as COPY rows of this program's
-- making and a line of the body can never end the COPY early.
readQuery :: ByteString -> Query
readQuery body =
  Query
    { wants =
        [ (k, v) | (k, v) <- pairs, k `elem` [ "genre", "artist", "album", "who", "q" ], not (B.null v) ]
          <> [ ("key", B.map toUpper v) | ("key", v) <- pairs, onWheel v ]
          <> take 1 [ ("like", v) | ("like", v) <- pairs, not (B.null v) ]
    , lossless = lookup "lossless" pairs == Just "1"
    , identified = lookup "identified" pairs == Just "1"
    , perRecording = lookup "once" pairs == Just "1"
    , years = (year "from", year "to")
    , tempo = (beats "bpm_from", beats "bpm_to")
    , likeBy = if any ((== "like") . fst) pairs then [ v | v <- likenesses, ("by", v) `elem` pairs ] else []
    , withSound = lookup "sound" pairs == Just "1"
    , sortBy = case lookup "sort" pairs of
        Just k | k `elem` map fst sortKeys -> k
        _ -> "path"
    , descending = lookup "desc" pairs == Just "1"
    , offset = max 0 (number "offset" 0)
    , limit = max 1 (min maxPage (number "limit" 200))
    }
  where
    pairs = [ (k, v) | line <- B.lines body, [ Just k, Just v ] <- [ uncopyLine (B.dropWhileEnd (== '\r') line) ] ]
    number name fallback = case lookup name pairs >>= B.readInt of
      Just (n, rest) | B.null rest -> n
      _ -> fallback
    -- A year is four digits' worth, so it is compared as text with the
    -- first four characters of a date.
    year name = case lookup name pairs >>= B.readInt of
      Just (n, rest) | B.null rest, n >= 0, n <= 9999 -> Just n
      _ -> Nothing
    beats name = case lookup name pairs >>= B.readInt of
      Just (n, rest) | B.null rest, n >= 1, n <= 999 -> Just n
      _ -> Nothing
    -- 1A to 12B, in either case.
    onWheel v = case B.readInt v of
      Just (n, mode) -> n >= 1 && n <= 12 && B.map toUpper mode `elem` [ "A", "B" ]
      Nothing -> False

-- | In what a result can be asked to be like one file.
likenesses :: [ByteString]
likenesses = [ "key", "tempo", "genre", "timbre" ]

-- | What a result can be ordered by, and the SQL each name stands for,
-- over the columns of `best` below. Text is ordered without case.
sortKeys :: [(ByteString, ByteString)]
sortKeys =
  [ ("path", "rel")
  , ("title", "lower(coalesce(title, rel))")
  , ("artist", "lower(artist)")
  , ("albumartist", "lower(coalesce(nullif(album_artist, ''), artist))")
  , ("album", "lower(album)")
  , ("year", "left(coalesce(nullif(original_date, ''), date), 4)")
  , ("date", "coalesce(nullif(original_date, ''), date)")
  , ("genre", "lower(genre)")
  , ("composer", "lower((select value from tags g where g.path = best.path and g.key = 'composer'))")
  , ("track", "track")
  , ("disc", "disc")
  , ("time", "duration_ms")
  , ("codec", "codec")
  , ("rate", "sample_rate")
  , ("bits", "bits")
  , ("bitrate", "bit_rate")
  , ("size", "size")
  , ("added", "added")
  , ("copies", "copies")
  , ("bpm", "bpm")
  -- Round the wheel, the minor key of a place before its major.
  , ("key", "(wheel * 2 + case when minor then 0 else 1 end)")
  -- How far the timbre is from the `like` file's; nothing without one.
  , ("near", "near")
  ]

-- | The extensions of the formats that keep every sample, as the page
-- has them (Mpd.losslessExtensions).
losslessFiles :: ByteString
losslessFiles = "('flac', 'wav', 'aiff', 'aif', 'alac', 'ape', 'wv', 'dsf', 'dff')"

-- | Run a query. The names and values go in through COPY; the
-- statement is put together from the fixed pieces here.
queried :: Query -> Db -> IO [[Maybe ByteString]]
queried q db = do
  exec db "delete from wanted_of"
  copyIn db "wanted_of (kind, value)" [ [ Just k, Just v ] | (k, v) <- wants q ]
  rows db $
    -- The file a result is to be like, with what its recording sounds
    -- like when that is known: one row, or none when no file is named
    -- or the catalog has not read it.
    "with seed as (\
    \ select t.audio_id as seed_id, lower(t.genre) as seed_genre, h.bpm as seed_bpm, h.wheel as seed_wheel, h.minor as seed_minor, h.timbre as seed_timbre\
    \ from wanted_of w join files f on f.rel = w.value and f.stage = 'probed' join tracks t on t.path = f.path\
    \ left join sound h on h.audio_id = t.audio_id and h.state = 'analysed'\
    \ where w.kind = 'like' order by f.path limit 1),\
    \ hit as (\
    \ select t.*, f.rel, f.size, extract(epoch from f.first_seen)::bigint as added,\
    \ s.bpm, s.camelot, s.wheel, s.minor,\
    \ case when seed.seed_timbre is null or s.timbre is null then null else\
    \ (select sqrt(sum((a - b) ^ 2)) from unnest(s.timbre[2:13], seed.seed_timbre[2:13]) as pair (a, b)) end as near,\
    \ lower(substring(f.rel from '[^.]+$')) in "
      <> losslessFiles
      <> " as keeps, "
      <> (if perRecording q then "coalesce(t.mb_recording, t.audio_id)" else "t.audio_id")
      <> " as one\
         \ from tracks t join files f on f.path = t.path\
         \ left join sound s on s.audio_id = t.audio_id and s.state = 'analysed'\
         \ left join seed on true\
         \ where f.stage = 'probed'"
      <> narrowed "genre" "t.genre"
      <> narrowed "key" "s.camelot"
      <> maybe "" (\n -> " and s.bpm >= " <> B.pack (show n)) (fst (tempo q))
      <> maybe "" (\n -> " and s.bpm <= " <> B.pack (show n)) (snd (tempo q))
      <> (if any ((== "like") . fst) (wants q) then " and seed.seed_id is not null and t.audio_id <> seed.seed_id" else "")
      <> concatMap' alike (likeBy q)
      <> narrowed "artist" "coalesce(nullif(t.album_artist, ''), t.artist)"
      <> narrowed "album" "t.album"
      <> " and (not exists (select 1 from wanted_of where kind = 'q')\
         \ or exists (select 1 from wanted_of where kind = 'q' and position(lower(value) in lower(concat_ws(chr(1), t.title, t.artist, t.album_artist, t.album, t.genre, t.date))) > 0))"
      <> " and (not exists (select 1 from wanted_of where kind = 'who')\
         \ or lower(t.artist) in (select lower(value) from wanted_of where kind = 'who')\
         \ or lower(t.album_artist) in (select lower(value) from wanted_of where kind = 'who'))"
      <> (if lossless q then " and lower(substring(f.rel from '[^.]+$')) in " <> losslessFiles else "")
      <> (if identified q then " and t.mb_recording is not null" else "")
      <> maybe "" (\y -> " and left(coalesce(nullif(t.original_date, ''), t.date), 4) >= '" <> fourDigits y <> "'") (fst (years q))
      <> maybe "" (\y -> " and left(coalesce(nullif(t.original_date, ''), t.date), 4) <= '" <> fourDigits y <> "'") (snd (years q))
      <> "), best as (\
         \ select distinct on (one) *, count(*) over (partition by one) as copies from hit\
         \ order by one, "
      -- Of the files of one recording the earliest release is kept,
      -- which is the record it was made for and not a later collection.
      <> (if perRecording q then "coalesce(nullif(original_date, ''), date) asc nulls last, " else "")
      <> "keeps desc, bits desc nulls last, sample_rate desc nulls last, (mb_recording is not null) desc, bit_rate desc nulls last, rel)\
         \ select rel, audio_id, title, artist, album_artist, album, date, original_date, genre, disc, track, duration_ms,\
         \ codec, sample_rate, bits, channels, bit_rate, size, added,\
         \ case when mb_recording is null then 0 else 1 end,\
         \ (select value from tags g where g.path = best.path and g.key = 'composer'),\
         \ copies, count(*) over ()"
      <> (if withSound q then ", round(bpm::numeric, 1), camelot" else "")
      <> " from best order by "
      <> maybe "rel" id (lookup (sortBy q) sortKeys)
      <> (if descending q then " desc" else " asc")
      <> " nulls last, lower(album), disc, track, rel limit "
      <> B.pack (show (limit q))
      <> " offset "
      <> B.pack (show (offset q))
  where
    concatMap' f = B.concat . map f
    -- One likeness, as a condition on a file's recording (s) and the
    -- named file's (seed). Each is false where either has no analysis.
    alike = \case
      "key" -> " and (s.wheel = seed.seed_wheel or (s.minor = seed.seed_minor and (s.wheel - seed.seed_wheel + 12) % 12 in (1, 11)))"
      -- ln 1.06 is 0.0583 and ln 2 is 0.6931.
      "tempo" -> " and s.bpm > 0 and seed.seed_bpm > 0 and (abs(ln(s.bpm / seed.seed_bpm)) <= 0.0583 or abs(abs(ln(s.bpm / seed.seed_bpm)) - 0.6931) <= 0.0583)"
      "genre" -> " and lower(t.genre) = seed.seed_genre"
      "timbre" -> " and s.timbre is not null and seed.seed_timbre is not null"
      _ -> ""
    fourDigits y = let t = B.pack (show y) in B.replicate (4 - B.length t) '0' <> t
    narrowed kind column =
      " and (not exists (select 1 from wanted_of where kind = '"
        <> kind
        <> "') or "
        <> column
        <> " in (select value from wanted_of where kind = '"
        <> kind
        <> "'))"

-- | Run one piece of database work on the one session, which is opened
-- when first needed and opened again after it has failed. Requests take
-- turns. A database that does not answer is 503, and the next request
-- tries afresh.
--
-- A session whose work was cut short is closed and never used again,
-- whatever cut it: psql may still be printing the answer to the request
-- that was dropped, and the next request would read that as its own.
-- That includes a request that ran out of `patience`, which arrives
-- here as an exception like any other.
asking :: Settings -> MVar (Maybe Db) -> (Db -> IO a) -> (a -> ByteString) -> IO ByteString
asking s held work shape = modifyMVar held $ \current -> do
  r <- try $ do
    db <- maybe (session s) pure current
    out <- work db `onException` (try (Psql.close db) :: IO (Either SomeException ()))
    pure (db, out)
  case r of
    Right (db, out) -> pure (Just db, shape out)
    Left (e :: SomeException) -> do
      say ("api: the database did not answer: " <> show e)
      pure (Nothing, plain 503 "the catalog's database is not answering\n")

-- | A session for reading: read-only by default, with its two temporary
-- tables. The tables are made first, because a read-only transaction
-- may fill a temporary table but not create one.
session :: Settings -> IO Db
session s = do
  db <- Psql.open (psqlPath s) (database s)
  exec db "create temporary table asked (rel text)"
  exec db "create temporary table wanted_of (kind text, value text)"
  exec db "set default_transaction_read_only to on"
  exec db ("set statement_timeout to " <> B.pack (show ((patience - 5) * 1000)))
  pure db