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
--   POST /v1/suspect  The body is file paths, as for /v1/tracks. The
--                     reply is one line for each of them the catalog
--                     doubts is the recording its tags say (Verdict,
--                     the verdict `suspect`): the path, alone on the
--                     line, in the same format. A path with any other
--                     verdict, or none yet, has no line. A page asks
--                     this before it puts tracks in album order, and
--                     leaves those files out. It is a question of its
--                     own, and not an eighth field of /v1/tracks,
--                     because a page reads a line of /v1/tracks only
--                     when it has seven.
--
--   POST /v1/extras   The body is file paths, as for /v1/tracks. The
--                     reply is one line for each of them that is not on
--                     its album as the album first came out: the path,
--                     alone on the line. An album is a release group,
--                     and holds every edition of the record, so the
--                     session takes on the third disc of a box carry
--                     the album's name. The catalog has asked
--                     MusicBrainz how many tracks the album had when it
--                     was first released, and how many tracks each disc
--                     of every edition has (Ask.firstPressed). A file
--                     is an extra when, counting through its own
--                     edition's discs, it falls after that many. A file
--                     whose album MusicBrainz has not been asked about,
--                     or with no track number, has no line. A page asks
--                     this before it puts tracks in album order.
--                     An album MusicBrainz has not been asked about is
--                     asked about now, ahead of everything else, and
--                     the reply waits up to `albumWait` seconds for it
--                     (extrasOnceAsked).
--
--   POST /v1/doubts   The body is file paths. The reply is one line for
--                     each of them the catalog doubts: the path, then
--                     `sound` where its fingerprint is against its
--                     tags and `length` where only its length is.
--
--   POST /v1/unplaced The body is file paths. The reply is one line for
--                     each of them the catalog cannot say is on its
--                     album as first released or not: no release group
--                     or track number in its tags, or an album
--                     MusicBrainz has not answered about. /v1/extras
--                     says nothing of these, so a page asks this after
--                     it to tell "no extras" from "not known".
--
--   POST /v1/alike    The body is file paths. The reply is one line for
--                     each two of them that are copies of one recording
--                     by their tags and their fingerprints: the two
--                     paths, then `same`, `differs` or `unmeasured`,
--                     then the path of the better copy of the two where
--                     they are two masters and one is cleaner or more
--                     dynamic (pairsWhere). A page asks this to learn
--                     whether a lossless copy may be played in place of
--                     a lossy one in the middle of an album.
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
--                       file      a path the file's own must equal, as
--                                 a player's MPD names it; several are
--                                 alternatives. This is how a page asks
--                                 about the tracks of its queue, and
--                                 about the one that is playing
--                       every     1 for one row for each file, with no
--                                 choosing between copies of one sound
--                       who       a name that must be the file's
--                                 artist or its album artist, whatever
--                                 the case; several are alternatives
--                       lossless  1 for files of a lossless format only
--                       identified  1 for files that carry a MusicBrainz
--                                 recording id only
--                       marks     1 for three more fields at the end of
--                                 each row, after the tempo and key if
--                                 those were asked for: the file's
--                                 verdict (Verdict) or \N; `album` when
--                                 it is on its album as first released,
--                                 `extra` when a later edition added it
--                                 (/v1/extras), \N when that is not
--                                 known; and the year the album first
--                                 came out
--                       sure      1 to leave out every file the catalog
--                                 doubts is the recording its tags say
--                                 (the verdict `suspect`), before copies
--                                 are chosen between. A smart playlist
--                                 asks this way, so a concert tagged as
--                                 the studio take is in no mix. A file
--                                 not yet judged is kept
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
-- A RESULT IS WORKED OUT ONCE AND READ A WINDOW AT A TIME. Working a
-- query out means reading every file the filter passes, choosing the
-- best copy of each sound and ordering what is left: on a library of
-- 150,000 files that is about two seconds for an unfiltered list,
-- whichever 200 rows of it were asked for. A page that scrolls asks for
-- window after window of the same result, and paid those two seconds
-- for each, one request at a time. So the first request of a query
-- writes the whole ordered result, as row numbers and paths, into a
-- temporary table of the session (`result`), and that request and
-- every later one for the same filter and order read their window out
-- of it by row number, which takes milliseconds (`windowStatement`).
--
-- A held result is used for `keepFor` seconds and while the catalog's
-- walk counter stands where it stood, so a walk that changed the
-- library is seen at the next request. Until then the rows keep their
-- numbers: two windows of one result can neither repeat a row nor miss
-- one because a file was read between them, which they could when each
-- window was worked out afresh. What is shown of a row (tags, tempo,
-- key) is read at the time of the window and is current. `maxHeld`
-- results are held; the one unused longest makes room for a new one.
-- A request that names files (`file`) is about a queue, which changes
-- with every track added, so its result is worked out into a table of
-- its own (`scratch`), read once and not held: holding it would push a
-- library's result out for a question nobody asks twice.
--
-- IT WRITES ONE THING IN THE CATALOG: which albums a page is waiting
-- to hear about (`albums_wanted`, by `wantStatement`, for /v1/extras).
-- The rows are release group ids read out of the catalog's own tables,
-- never text a client sent. Every statement it sends is a constant
-- in this file, and the paths a request names travel through COPY into
-- a temporary table, like every row the catalog writes, so nothing a
-- client sends is ever part of a statement. What it writes is its own
-- session's temporary tables: the names a request sent, and the
-- results it is holding. The session is also made
-- read-only by default once that table exists, and the server then
-- refuses an UPDATE, a DROP or a CREATE sent on it (tried). That
-- setting is a default and not a wall: a session can still open a
-- transaction as read write by saying so, and this one runs as the
-- catalog's own role, which owns the tables. What keeps the api from
-- writing anything else is that it has no other statement that does. A role with SELECT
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
  , queryKey
  , keepFor
  , maxHeld
  , resultStatement
  , windowStatement
  , suspectStatement
  , extrasStatement
  , placeSql
  , wantStatement
  , waitingStatement
  , unplacedStatement
  , doubtsStatement
  , alikeStatement
  , pairsWhere
  , clearerBy
  , widerBy
  , sameLength
  , sameLoudness
  , albumWait
  , albumsWaitedFor
  , askedFiles
  ) where

import Control.Concurrent (forkFinally, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (forM_, forever, unless, void, when)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace, toLower, toUpper)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (partition)
import Data.Maybe (fromMaybe)
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)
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
import Nixtune.Catalog.Print qualified as Print
import Nixtune.Catalog.Psql (Db, copyIn, copyLine, exec, rows, uncopyLine)
import Nixtune.Catalog.Psql qualified as Psql
import Nixtune.Catalog.Schema (albumsWantedTable)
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
one :: Settings -> MVar (Maybe Session) -> Socket -> IO ()
one s held conn = do
  got <- readHead conn B.empty
  reply <- case got of
    Nothing -> pure (plain 400 "that was not an HTTP request\n")
    Just (raw, extra) -> case parseHead raw of
      Left Malformed -> pure (plain 400 "that was not an HTTP request\n")
      Left TooLarge -> pure (plain 413 "the body is too large\n")
      Right r -> do
        body <- readBody conn (bodyLength r) extra
        began <- getPOSIXTime
        out <- route s held r body
        took <- subtract began <$> getPOSIXTime
        -- A question that kept a page waiting is said in the journal,
        -- with what it was and how much it was asked about.
        when (took >= 1) (say ("api: " <> B.unpack (target r) <> " took " <> showFFloat (Just 1) (realToFrac took :: Double) "" <> " s for " <> show (B.count '\n' body + 1) <> " lines asked"))
        pure out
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

route :: Settings -> MVar (Maybe Session) -> Request -> ByteString -> IO ByteString
route s held r body = case (target r, method r) of
  ("/v1/health", "GET") -> asking s held (\se -> rows (sDb se) "select 1") (const (plain 200 "ok\n"))
  ("/v1/health", _) -> pure (plain 405 "GET only\n")
  ("/v1/tracks", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> asking s held (tracks paths . sDb) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/tracks", _) -> pure (plain 405 "POST only\n")
  ("/v1/suspect", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> asking s held (suspect paths . sDb) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/suspect", _) -> pure (plain 405 "POST only\n")
  ("/v1/extras", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> extrasOnceAsked s held paths
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/extras", _) -> pure (plain 405 "POST only\n")
  ("/v1/unplaced", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> asking s held (unplaced paths . sDb) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/unplaced", _) -> pure (plain 405 "POST only\n")
  ("/v1/doubts", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> asking s held (doubts paths . sDb) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/doubts", _) -> pure (plain 405 "POST only\n")
  ("/v1/alike", "POST")
    | length paths > maxPaths -> pure (plain 413 "too many paths\n")
    | otherwise -> asking s held (alikeOf paths . sDb) (respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine)
    where
      paths = filter (not . B.null) (map (B.dropWhileEnd (== '\r')) (B.lines body))
  ("/v1/alike", _) -> pure (plain 405 "POST only\n")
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

-- | Which of these paths the catalog doubts are the recordings their
-- tags say. A catalog that checks nothing has no verdicts, and the
-- answer is none of them.
suspect :: [ByteString] -> Db -> IO [[Maybe ByteString]]
suspect paths db = do
  exec db "delete from asked"
  copyIn db "asked (rel)" [ [ Just p ] | p <- paths ]
  rows db suspectStatement

suspectStatement :: ByteString
suspectStatement =
  "select distinct f.rel from files f join verdicts v on v.path = f.path\
  \ where f.stage = 'probed' and v.verdict = 'suspect' and f.rel in (select rel from asked)\
  \ order by f.rel"

-- | Which of these paths the catalog doubts, and on what ground: a
-- line each, the path and `sound` or `length` (Verdict.bySound).
-- /v1/suspect names the same files without saying which. A page that
-- plays whole albums asks this one, leaves out the files doubted by
-- their sound and keeps the ones doubted only by their length.
doubts :: [ByteString] -> Db -> IO [[Maybe ByteString]]
doubts paths db = do
  exec db "delete from asked"
  copyIn db "asked (rel)" [ [ Just p ] | p <- paths ]
  rows db doubtsStatement

doubtsStatement :: ByteString
doubtsStatement =
  "select distinct on (f.rel) f.rel, case when v.by_sound then 'sound' else 'length' end\
  \ from asked k join files f on f.rel = k.rel join verdicts v on v.path = f.path\
  \ where f.stage = 'probed' and v.verdict = 'suspect' order by f.rel, v.by_sound desc"

-- | Seconds /v1/extras waits for MusicBrainz to be asked about albums
-- it is asked about for the first time. A player's proxy gives up on
-- the api after eight (nix/module/ui.nix), and the page reads no
-- answer as no extras, so this has to end well inside that.
albumWait :: Int
albumWait = 3

-- | The most unasked albums a request waits for.
albumsWaitedFor :: Int
albumsWaitedFor = 2

-- | Answer /v1/extras, first having MusicBrainz asked about any album
-- among these files that it has not been asked about.
--
-- WHY IT WAITS. The albums of a library are asked about in the
-- background, a few thousand of them at one every couple of seconds,
-- after every recording id. Until an album's turn came this answered
-- "no extras" for it, which is the same answer as "an album with no
-- extras", and a box set queued in Kissaten mode played whole with
-- nothing said. So the albums asked about here are put at the head of
-- that line (`albums_wanted`, Verify.albumWanted), and this waits up
-- to `albumWait` seconds for the answers. One album is one or two
-- seconds. What is still not known when the wait ends is named by
-- /v1/unplaced, so the page can say so.
--
-- The session's lock is let go between looks, so other requests are
-- answered while this one waits.
extrasOnceAsked :: Settings -> MVar (Maybe Session) -> [ByteString] -> IO ByteString
extrasOnceAsked s held paths = go (0 :: Int)
  where
    go n = do
      reply <- asking s held (look n . sDb) (fromMaybe B.empty)
      if B.null reply then threadDelay 500000 >> go (n + 1) else pure reply
    -- `asking` answers 503 itself when the database fails, so what
    -- comes back is a whole reply, or nothing, which is to look again.
    look n db = do
      exec db "delete from asked"
      copyIn db "asked (rel)" [ [ Just p ] | p <- paths ]
      exec db "begin read write"
      exec db wantStatement
      exec db "commit"
      waiting <- rows db waitingStatement
      -- Waited for only where a few albums are unasked: one record
      -- queued for the first time. A long list with hundreds of
      -- unasked albums cannot be answered in the time there is, so it
      -- is answered at once with what is known, the albums are left
      -- at the head of MusicBrainz's line, and /v1/unplaced names the
      -- files not judged.
      let few = case waiting of
            [ [ Just w ] ] -> maybe False (\(k, _) -> k > 0 && k <= albumsWaitedFor) (B.readInt w)
            _ -> False
      if n < albumWait * 2 && few
        then pure Nothing
        else Just . respond 200 "text/tab-separated-values; charset=utf-8" . B.unlines . map copyLine <$> rows db extrasStatement

-- | Put the release groups of the files asked about, those MusicBrainz
-- has not been asked about, among the ones it is asked about first. A
-- group it failed on is left for a day, as the background asking
-- leaves it.
wantStatement :: ByteString
wantStatement =
  -- The albums of the files asked about are found first and set aside,
  -- as in `pairsWhere` and for the same reason: written as one join it
  -- took 2.8 seconds for 3,000 files.
  "insert into albums_wanted (mb_release_group)\
  \ with mine as materialized (select distinct t.mb_release_group as g from asked k\
  \ join files f on f.rel = k.rel join tracks t on t.path = f.path\
  \ where f.stage = 'probed' and t.mb_release_group is not null and t.mb_release_group <> '')\
  \ select m.g from mine m\
  \ where not exists (select 1 from albums a where a.mb_release_group = m.g\
  \ and (a.state <> 'failed' or a.asked_at > now() - interval '1 day'))\
  \ on conflict (mb_release_group) do nothing"

-- | How many of the groups asked about are still to be asked of
-- MusicBrainz, as far as waiting for them is any use: none when some
-- group has been wanted for over a minute and a half, because then
-- nothing is asking (verification is off, or outside its hours, or
-- MusicBrainz is not answering) and waiting would only make every
-- answer slow.
waitingStatement :: ByteString
waitingStatement =
  "select case when exists (select 1 from albums_wanted where wanted_at < now() - interval '90 seconds') then 0\
  \ else (select count(*) from albums_wanted w where w.mb_release_group in\
  \ (select t.mb_release_group from files f join tracks t on t.path = f.path where f.rel in (select rel from asked))) end"

-- | Which of these paths are copies of one another, and whether one
-- can be played where the other would have been.
alikeOf :: [ByteString] -> Db -> IO [[Maybe ByteString]]
alikeOf paths db = do
  exec db "delete from asked"
  copyIn db "asked (rel)" [ [ Just p ] | p <- paths ]
  rows db alikeStatement

-- | Seconds two copies of one master may differ in length. An MP3
-- carries a few hundredths of a second of padding its FLAC does not; a
-- different edit or a longer fade is whole seconds.
sameLength :: Double
sameLength = 1.0

-- | LU two copies of one master may differ in loudness. Encoding a
-- file moves its measured loudness by about a tenth; a remaster moves
-- it by several.
sameLoudness :: Double
sameLoudness = 1.0

-- | dB one copy has to stand further over its noise floor than the
-- other to be called the better for it (Levels.snr). Six is a factor
-- of two in amplitude: a transfer from vinyl or tape against a digital
-- master is tens, two encodings of one master are a fraction of one.
clearerBy :: Double
clearerBy = 6.0

-- | LU one copy's loudness has to range further than the other's to be
-- called the better for it (Sound.lra). A master pressed flat to be
-- loud loses several.
widerBy :: Double
widerBy = 1.5

-- | Each two of the paths asked about that are tagged as one recording
-- and whose fingerprints are of one performance (`twins`, at or over
-- Print.same), with a word and, where they are two masters, the better
-- of them.
--
-- THE WORD: whether one can be played where the other would have been.
--
--   same        they run the same length to within `sameLength`, are
--               as loud as each other to within `sameLoudness`, and
--               neither stands `clearerBy` dB further over its noise
--               than the other: one master. A page may play one where
--               it would have played the other, in the middle of an
--               album, without a jump.
--   differs     one of the three is further apart than that: a
--               remaster, another edit, a noisier transfer
--   unmeasured  the lengths agree and the loudness of one of them has
--               not been measured (the analysis has not reached it, or
--               reached it before it measured loudness)
--
-- Noise is part of `same` because a first trial said it had to be: a
-- copy with 9.6 dB more noise, as long and as loud as the clean one,
-- was called the same master and nothing was said against it. Where
-- the noise of one has not been measured yet, length and loudness
-- decide alone.
--
-- THE BETTER COPY, for two that are not `same`. The owner asked that
-- copies of one track be told apart by how the level moves through
-- them and by how far each stands over its noise. In this order, the
-- first that separates them deciding:
--
--   noise      one stands at least `clearerBy` dB further over its
--              noise floor (Levels): the cleaner transfer
--   range      one's loudness ranges at least `widerBy` LU further
--              (sound.lra): the master with its dynamics left in
--   clipping   one's true peak is over full scale and the other's is
--              not (sound.peak)
--
-- Noise first, because a noisy transfer is heard all the way through
-- and a narrow range only as a matter of taste. Where none separates
-- them, or the figures are not there, neither is named. A page uses
-- this to choose which edition of an album to play (Album, P95).
--
-- The length is the probe's, which every file has. The loudness, range
-- and peak are the analysis's. The noise figure is measured for sounds
-- that have a copy (Verify.levelAll). Two copies that are not tagged
-- as one recording, or whose fingerprints have not been compared, have
-- no line: nothing is known of them.
--
-- `mine` is a query giving the files wanted, one row each of path,
-- rel, audio_id, mb_recording and duration_ms. Both files of a pair
-- are among them. The columns: the two paths, the word, the better
-- path, why, then for each of the two its loudness, range, true peak
-- and dB over its noise floor, and last the fingerprints' likeness.
--
-- WHY IT STARTS FROM THE FILES WANTED. It was first written as one
-- join over every pair of copies in the library with the files asked
-- about as a condition on the end, and PostgreSQL ran it that way
-- round: every pair in the library made and sorted, then each checked
-- against the list. For 3,000 files queued out of 78,000 that took
-- 8.8 seconds, which is longer than a player's proxy waits, and the
-- page went on to queue with no answer while the query ran on with
-- the api's one session held. Now the files wanted are found first
-- and set aside (`materialized`), and only their pairs are looked up:
-- 0.1 seconds for the same question.
pairsWhere :: ByteString -> ByteString
pairsWhere mine =
  "with mine as materialized (" <> mine <> ") select x.a, x.b, x.word, case when x.word = 'same' then null else x.better end as better,\
  \ case when x.word = 'same' then null else x.why end as why,\
  \ x.lufs_a, x.lra_a, x.peak_a, x.snr_a, x.lufs_b, x.lra_b, x.peak_b, x.snr_b, x.likeness from (\
  \ select distinct on (ta.rel, tb.rel) ta.rel as a, tb.rel as b,\
  \ case when ta.duration_ms is null or tb.duration_ms is null or abs(ta.duration_ms - tb.duration_ms) > "
    <> B.pack (show (round (sameLength * 1000) :: Int))
    <> " then 'differs'\
       \ when sa.lufs is null or sb.lufs is null then 'unmeasured'\
       \ when abs(sa.lufs - sb.lufs) > "
    <> real sameLoudness
    <> " then 'differs'\
       \ when la.noise is not null and lb.noise is not null and abs((la.rms - la.noise) - (lb.rms - lb.noise)) >= "
    <> real clearerBy
    <> " then 'differs' else 'same' end as word,\
       \ case when la.noise is not null and lb.noise is not null and abs((la.rms - la.noise) - (lb.rms - lb.noise)) >= "
    <> real clearerBy
    <> " then (case when la.rms - la.noise > lb.rms - lb.noise then ta.rel else tb.rel end)\
       \ when sa.lra is not null and sb.lra is not null and abs(sa.lra - sb.lra) >= "
    <> real widerBy
    <> " then (case when sa.lra > sb.lra then ta.rel else tb.rel end)\
       \ when sa.peak is not null and sb.peak is not null and (sa.peak > 0) <> (sb.peak > 0)\
       \ then (case when sa.peak > 0 then tb.rel else ta.rel end) end as better,\
       \ case when la.noise is not null and lb.noise is not null and abs((la.rms - la.noise) - (lb.rms - lb.noise)) >= "
    <> real clearerBy
    <> " then 'noise'\
       \ when sa.lra is not null and sb.lra is not null and abs(sa.lra - sb.lra) >= "
    <> real widerBy
    <> " then 'range'\
       \ when sa.peak is not null and sb.peak is not null and (sa.peak > 0) <> (sb.peak > 0) then 'clipping' end as why,\
       \ sa.lufs as lufs_a, sa.lra as lra_a, sa.peak as peak_a, la.rms - la.noise as snr_a,\
       \ sb.lufs as lufs_b, sb.lra as lra_b, sb.peak as peak_b, lb.rms - lb.noise as snr_b, w.likeness\
       \ from mine ta join twins w on w.a = ta.audio_id\
       \ join mine tb on tb.audio_id = w.b and tb.mb_recording = ta.mb_recording\
       \ left join sound sa on sa.audio_id = ta.audio_id and sa.state = 'analysed'\
       \ left join sound sb on sb.audio_id = tb.audio_id and sb.state = 'analysed'\
       \ left join levels la on la.audio_id = ta.audio_id and la.state = 'measured'\
       \ left join levels lb on lb.audio_id = tb.audio_id and lb.state = 'measured'\
       \ where w.likeness >= "
    <> real Print.same
    <> " order by ta.rel, tb.rel) x"
  where
    real d = B.pack (showFFloat (Just 2) d "")

-- | What /v1/alike answers: for the paths asked about, the two paths,
-- the word, and the better of the two where one is named.
alikeStatement :: ByteString
alikeStatement = "select p.a, p.b, p.word, p.better from (" <> pairsWhere askedFiles <> ") p order by p.a, p.b"

-- | The files asked about, as `pairsWhere` wants them.
askedFiles :: ByteString
askedFiles =
  "select f.path, f.rel, t.audio_id, t.mb_recording, t.duration_ms from asked a\
  \ join files f on f.rel = a.rel join tracks t on t.path = f.path where f.stage = 'probed'"

-- | Which of these paths the catalog cannot say are on their album as
-- first released or not: the file has no release group or no track
-- number in its tags, or MusicBrainz has not been asked about the
-- album, or did not know it, or lists no dated release with tracks to
-- count. /v1/extras is silent about exactly these, and a page that
-- leaves extras out has to be able to say which files it could not
-- judge.
unplaced :: [ByteString] -> Db -> IO [[Maybe ByteString]]
unplaced paths db = do
  exec db "delete from asked"
  copyIn db "asked (rel)" [ [ Just p ] | p <- paths ]
  rows db unplacedStatement

unplacedStatement :: ByteString
unplacedStatement =
  "select distinct f.rel from files f join tracks t on t.path = f.path\
  \ where f.stage = 'probed' and f.rel in (select rel from asked)\
  \ and (t.track is null or t.mb_release_group is null or t.mb_release_group = ''\
  \ or not exists (select 1 from albums a where a.mb_release_group = t.mb_release_group and a.state = 'known' and a.tracks > 0))\
  \ order by f.rel"

-- | A track's place in its edition is its number plus the tracks on
-- the discs before its own. Those are MusicBrainz's count for the
-- edition where it gave one. Where it did not, because the edition is
-- one it does not list, they are the highest track number the library
-- holds on each earlier disc of that edition, which is the least they
-- can be.
extrasStatement :: ByteString
extrasStatement =
  "select distinct f.rel from files f join tracks t on t.path = f.path\
  \ join albums a on a.mb_release_group = t.mb_release_group and a.state = 'known' and a.tracks > 0\
  \ left join pressings p on p.mb_release = lower(t.mb_release)\
  \ where f.stage = 'probed' and f.rel in (select rel from asked) and t.track is not null and "
    <> placeSql
    <> " > a.tracks order by f.rel"

-- | Where a track falls in its own edition, as SQL over a track `t` and
-- its edition's pressing `p`, which may be missing.
placeSql :: ByteString
placeSql =
  "(t.track + case\
  \ when coalesce(t.disc, 1) <= 1 then 0\
  \ when p.media is not null and coalesce(array_length(p.media, 1), 0) >= t.disc - 1\
  \ then (select coalesce(sum(m), 0) from unnest(p.media[1:t.disc - 1]) m)\
  \ else coalesce((select sum(x.top) from (select max(o.track) as top from tracks o\
  \ where o.mb_release = t.mb_release and coalesce(o.disc, 1) < t.disc group by coalesce(o.disc, 1)) x), 0)\
  \ end)"

-- | A query, as read from a request's body.
data Query = Query
  { wants :: ![(ByteString, ByteString)]
  -- ^ genre, artist, album, who, q, file and key lines, and at most one
  -- like line, the values as text
  , lossless :: !Bool
  , identified :: !Bool
  -- ^ only files that carry a MusicBrainz recording id
  , sure :: !Bool
  -- ^ no file the catalog doubts is the recording its tags say
  , perRecording :: !Bool
  -- ^ one row for each recording, not one for each sound
  , perFile :: !Bool
  -- ^ one row for each file, with no choosing between copies
  , years :: !(Maybe Int, Maybe Int)
  -- ^ the first and the last year, either or both
  , tempo :: !(Maybe Int, Maybe Int)
  -- ^ the slowest and the fastest tempo, either or both
  , likeBy :: ![ByteString]
  -- ^ in what the result must be like the `like` file: names from
  -- `likenesses`. Empty when the request named no such file.
  , withSound :: !Bool
  , withMarks :: !Bool
  -- ^ each row ends with the catalog's marks on the file: its verdict,
  -- whether it is on its album as first released, and that year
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
        [ (k, v) | (k, v) <- pairs, k `elem` [ "genre", "artist", "album", "who", "q", "file" ], not (B.null v) ]
          <> [ ("key", B.map toUpper v) | ("key", v) <- pairs, onWheel v ]
          <> take 1 [ ("like", v) | ("like", v) <- pairs, not (B.null v) ]
    , lossless = lookup "lossless" pairs == Just "1"
    , identified = lookup "identified" pairs == Just "1"
    , sure = lookup "sure" pairs == Just "1"
    , perRecording = lookup "once" pairs == Just "1"
    , perFile = lookup "every" pairs == Just "1"
    , years = (year "from", year "to")
    , tempo = (beats "bpm_from", beats "bpm_to")
    , likeBy = if any ((== "like") . fst) pairs then [ v | v <- likenesses, ("by", v) `elem` pairs ] else []
    , withSound = lookup "sound" pairs == Just "1"
    , withMarks = lookup "marks" pairs == Just "1"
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

-- | Whether a query names anything of a kind.
has :: ByteString -> Query -> Bool
has kind q = any ((== kind) . fst) (wants q)

-- | What makes two requests the same result: everything of a query but
-- its window and whether the rows end with the tempo and key, which are
-- read at the time of the window. Two requests with the same key are
-- two windows of one result.
queryKey :: Query -> ByteString
queryKey q =
  B.pack
    ( show
        ( wants q
        , (lossless q, identified q, perRecording q, perFile q, sure q)
        , years q
        , tempo q
        , likeBy q
        , (sortBy q, descending q)
        )
    )

-- | How many results the session holds at once.
maxHeld :: Int
maxHeld = 6

-- | How many seconds a held result is used for. A result that asks
-- anything of the analysis is kept for less, because the analysis is
-- writing while the library is being listened to and a recording it
-- has just finished should be found soon.
keepFor :: Query -> Double
keepFor q
  | has "key" q || has "like" q || tempo q /= (Nothing, Nothing) || sortBy q `elem` [ "bpm", "key", "near" ] = 90
  | otherwise = 600

-- | The statement that works a query out and writes its whole result,
-- in order, into a table (`result` or `scratch`) under a number. The names and values the
-- request sent are in `wanted_of` by then; the statement is put
-- together from the fixed pieces here, the number, and numbers this
-- program read as numbers.
--
-- A condition is written only for a kind of name the request sent. The
-- earlier form, "no such name was sent, or the value is one of them",
-- was one statement for every request, and the planner could not use
-- an index for it or leave it out.
resultStatement :: ByteString -> Int -> Query -> ByteString
resultStatement table qid q =
  "insert into "
    <> table
    <> " (qid, ord, path, copies, near) "
    -- The file a result is to be like, with what its recording sounds
    -- like when that is known: one row, or none when no file is named
    -- or the catalog has not read it.
    <> "with seed as (\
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
    <> (if perFile q then "t.path" else if perRecording q then "coalesce(t.mb_recording, t.audio_id)" else "t.audio_id")
    <> " as one\
       \ from tracks t join files f on f.path = t.path\
       \ left join sound s on s.audio_id = t.audio_id and s.state = 'analysed'\
       \ left join seed on true\
       \ where f.stage = 'probed'"
    <> narrowed "file" "f.rel"
    <> narrowed "genre" "t.genre"
    <> narrowed "key" "s.camelot"
    <> maybe "" (\n -> " and s.bpm >= " <> B.pack (show n)) (fst (tempo q))
    <> maybe "" (\n -> " and s.bpm <= " <> B.pack (show n)) (snd (tempo q))
    <> (if has "like" q then " and seed.seed_id is not null and t.audio_id <> seed.seed_id" else "")
    <> concatMap' alike (likeBy q)
    <> narrowed "artist" "coalesce(nullif(t.album_artist, ''), t.artist)"
    <> narrowed "album" "t.album"
    <> ( if has "q" q
           then " and exists (select 1 from wanted_of where kind = 'q' and position(lower(value) in lower(concat_ws(chr(1), t.title, t.artist, t.album_artist, t.album, t.genre, t.date))) > 0)"
           else ""
       )
    <> ( if has "who" q
           then
             " and (lower(t.artist) in (select lower(value) from wanted_of where kind = 'who')\
             \ or lower(t.album_artist) in (select lower(value) from wanted_of where kind = 'who'))"
           else ""
       )
    <> (if lossless q then " and lower(substring(f.rel from '[^.]+$')) in " <> losslessFiles else "")
    <> (if identified q then " and t.mb_recording is not null" else "")
    <> (if sure q then " and not exists (select 1 from verdicts v where v.path = t.path and v.verdict = 'suspect')" else "")
    <> maybe "" (\y -> " and left(coalesce(nullif(t.original_date, ''), t.date), 4) >= '" <> fourDigits y <> "'") (fst (years q))
    <> maybe "" (\y -> " and left(coalesce(nullif(t.original_date, ''), t.date), 4) <= '" <> fourDigits y <> "'") (snd (years q))
    <> "), best as (\
       \ select distinct on (one) *, count(*) over (partition by one) as copies from hit\
       \ order by one, "
    -- Of the files of one recording the earliest release is kept,
    -- which is the record it was made for and not a later collection.
    <> (if perRecording q then "coalesce(nullif(original_date, ''), date) asc nulls last, " else "")
    <> "keeps desc, bits desc nulls last, sample_rate desc nulls last, (mb_recording is not null) desc, bit_rate desc nulls last, rel),\
       \ keyed as (select path, copies, near, "
    <> maybe "rel" id (lookup (sortBy q) sortKeys)
    <> " as k, lower(album) as by_album, disc, track, rel from best)\
       \ select "
    <> B.pack (show qid)
    <> ", row_number() over (order by k"
    <> (if descending q then " desc" else " asc")
    <> " nulls last, by_album, disc, track, rel) - 1, path, copies, near from keyed"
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
    narrowed kind column
      | has kind q = " and " <> column <> " in (select value from wanted_of where kind = '" <> kind <> "')"
      | otherwise = ""

-- | The statement that reads one window of a result: its table, number,
-- how many rows the whole result has, whether each row ends with the
-- tempo and the key, and the window. What is shown of each file is
-- read now, from the catalog's own tables, by the path the result
-- holds; only which files, and in what order, is the result's.
windowStatement :: ByteString -> Int -> Int -> Bool -> Bool -> Int -> Int -> ByteString
windowStatement table qid total sound marks from count =
  "select f.rel, t.audio_id, t.title, t.artist, t.album_artist, t.album, t.date, t.original_date, t.genre, t.disc, t.track, t.duration_ms,\
  \ t.codec, t.sample_rate, t.bits, t.channels, t.bit_rate, f.size, extract(epoch from f.first_seen)::bigint,\
  \ case when t.mb_recording is null then 0 else 1 end,\
  \ (select value from tags g where g.path = t.path and g.key = 'composer'),\
  \ r.copies, "
    <> B.pack (show total)
    <> (if sound then ", round(s.bpm::numeric, 1), s.camelot" else "")
    <> ( if marks
           then ", v.verdict, case when a.tracks is null or t.track is null then null when " <> placeSql <> " > a.tracks then 'extra' else 'album' end, a.first_year"
           else ""
       )
    <> " from "
    <> table
    <> " r join tracks t on t.path = r.path join files f on f.path = r.path"
    <> (if sound then " left join sound s on s.audio_id = t.audio_id and s.state = 'analysed'" else "")
    <> ( if marks
           then
             " left join verdicts v on v.path = t.path\
             \ left join albums a on a.mb_release_group = t.mb_release_group and a.state = 'known' and a.tracks > 0\
             \ left join pressings p on p.mb_release = lower(t.mb_release)"
           else ""
       )
    <> " where r.qid = "
    <> B.pack (show qid)
    <> " and r.ord >= "
    <> B.pack (show from)
    <> " and r.ord < "
    <> B.pack (show (from + count))
    <> " order by r.ord"

-- | One result the session is holding: what it is the result of, its
-- number in `result`, how many rows it has, the walk counter it was
-- worked out at, and when, in seconds on a clock that only goes
-- forward.
data Held = Held
  { hKey :: !ByteString
  , hId :: !Int
  , hTotal :: !Int
  , hWalk :: !ByteString
  , hAt :: !Double
  }

-- | The one session: the database, the results it holds, most lately
-- used first, and the number the next result takes.
data Session = Session
  { sDb :: !Db
  , sHeld :: !(IORef [Held])
  , sNext :: !(IORef Int)
  }

-- | Run a query: find its result among the ones held, or work it out,
-- and read the window asked for out of it. One that names files is
-- worked out into `scratch` and read from there, and is not held.
queried :: Query -> Session -> IO [[Maybe ByteString]]
queried q se
  | has "file" q = do
      let db = sDb se
      exec db "delete from scratch"
      -- Kept small: a temporary table is never vacuumed by the server.
      exec db "vacuum scratch"
      named db q
      exec db (resultStatement "scratch" 0 q)
      total <- counted db "scratch" 0
      rows db (windowStatement "scratch" 0 total (withSound q) (withMarks q) (offset q) (limit q))
  | otherwise = do
      h <- resultOf q se
      rows (sDb se) (windowStatement "result" (hId h) (hTotal h) (withSound q) (withMarks q) (offset q) (limit q))

-- | Put the names and values a request sent where a statement reads
-- them.
named :: Db -> Query -> IO ()
named db q = do
  exec db "delete from wanted_of"
  copyIn db "wanted_of (kind, value)" [ [ Just k, Just v ] | (k, v) <- wants q ]

-- | How many rows a result has.
counted :: Db -> ByteString -> Int -> IO Int
counted db table qid =
  rows db ("select count(*) from " <> table <> " where qid = " <> B.pack (show qid)) >>= \case
    ((Just n : _) : _) | Just (c, _) <- B.readInt n -> pure c
    _ -> pure 0

-- | The held result of a query, worked out now unless one is held that
-- is young enough and was worked out at the walk the catalog is still
-- on.
resultOf :: Query -> Session -> IO Held
resultOf q se = do
  let db = sDb se
      key = queryKey q
  now <- getMonotonicTime
  walk <-
    rows db "select value from meta where key = 'walk'" >>= \case
      ((Just v : _) : _) -> pure v
      _ -> pure ""
  held <- readIORef (sHeld se)
  let good h = hKey h == key && hWalk h == walk && now - hAt h < keepFor q
  case partition good held of
    (h : _, rest) -> do
      writeIORef (sHeld se) (h : rest)
      pure h
    ([], _) -> do
      -- An older result of this same query goes, and so does whatever
      -- has gone unused longest once there are too many.
      let (same, others) = partition ((== key) . hKey) held
          (kept, over) = splitAt (maxHeld - 1) others
          gone = same <> over
      writeIORef (sHeld se) kept
      forM_ gone (\h -> exec db ("delete from result where qid = " <> B.pack (show (hId h))))
      -- A temporary table is never vacuumed by the server, so the rows
      -- just deleted would otherwise hold their space for as long as
      -- the session lives.
      unless (null gone) (exec db "vacuum result")
      qid <- readIORef (sNext se)
      writeIORef (sNext se) (qid + 1)
      named db q
      exec db (resultStatement "result" qid q)
      total <- counted db "result" qid
      let h = Held key qid total walk now
      writeIORef (sHeld se) (h : kept)
      pure h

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
--
-- The results the session held go with it: they were its temporary
-- table.
asking :: Settings -> MVar (Maybe Session) -> (Session -> IO a) -> (a -> ByteString) -> IO ByteString
asking s held work shape = modifyMVar held $ \current -> do
  r <- try $ do
    se <- maybe (session s) pure current
    out <- work se `onException` (try (Psql.close (sDb se)) :: IO (Either SomeException ()))
    pure (se, out)
  case r of
    Right (se, out) -> pure (Just se, shape out)
    Left (e :: SomeException) -> do
      say ("api: the database did not answer: " <> show e)
      pure (Nothing, plain 503 "the catalog's database is not answering\n")

-- | A session for reading: read-only by default, with its four
-- temporary tables. The tables are made first, because a read-only
-- transaction may fill a temporary table but not create one.
--
-- Sorts are given memory enough to order a library without writing it
-- to disk first, and the server's just-in-time compiler is off: it
-- costs a second or more to start on a statement of this size, on
-- every request, and saves less than that.
session :: Settings -> IO Session
session s = do
  db <- Psql.open (psqlPath s) (database s)
  exec db "create temporary table asked (rel text)"
  exec db "create temporary table wanted_of (kind text, value text)"
  exec db "create temporary table result (qid integer not null, ord integer not null, path text not null, copies integer not null, near double precision, primary key (qid, ord))"
  exec db "create temporary table scratch (qid integer not null, ord integer not null, path text not null, copies integer not null, near double precision, primary key (qid, ord))"
  -- The one table of the catalog's own that the api writes
  -- (wantStatement). Made here too, since on a new machine or after an
  -- update the api can be asked before the service has made it.
  exec db albumsWantedTable
  exec db "set default_transaction_read_only to on"
  exec db ("set statement_timeout to " <> B.pack (show ((patience - 5) * 1000)))
  exec db "set work_mem to '64MB'"
  exec db "set jit to off"
  Session db <$> newIORef [] <*> newIORef 1
