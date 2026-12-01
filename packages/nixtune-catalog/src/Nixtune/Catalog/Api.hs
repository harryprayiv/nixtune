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
  ) where

import Control.Concurrent (forkFinally)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace, toLower)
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
import Nixtune.Catalog.Psql (Db, copyIn, copyLine, exec, rows)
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

-- | A session for reading: read-only by default, with its one temporary
-- table. The table is made first, because a read-only transaction may
-- fill a temporary table but not create one.
session :: Settings -> IO Db
session s = do
  db <- Psql.open (psqlPath s) (database s)
  exec db "create temporary table asked (rel text)"
  exec db "set default_transaction_read_only to on"
  exec db ("set statement_timeout to " <> B.pack (show ((patience - 5) * 1000)))
  pure db
