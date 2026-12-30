-- | @nixtune-deck lyrics@: watch the Conductor and keep the lyrics of
-- the song the room hears, and of the one after it, where nginx serves
-- them to the page. What is asked and where it is kept is in
-- "Nixtune.Deck.Lyrics".
--
-- A process of its own, like @scrobble@: it sends the Conductor only
-- @status@ and @playlistid@, and the deck runs the same without it.
--
-- A song is looked up once. What LRCLIB answers is kept as it came; a
-- song it does not have is kept as a marker and asked about again after
-- a week, since lyrics are added there all the time. When LRCLIB cannot
-- be reached nothing is kept and nothing is asked for a minute.
module Nixtune.Deck.LyricsRun
  ( lyricsMain
  , Options (..)
  , parseOptions
  , Ask
  , settle
  , Kept (..)
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, bracket, try)
import Control.Monad (forM_, when)
import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTime)
import Nixtune.Deck.Lines (Conn, closeConn)
import Nixtune.Deck.Lyrics
import Nixtune.Deck.MpdLink (Addr (..), ask, openMpd)
import Nixtune.Deck.MpdText (Status (..), pairs, parseStatus)
import Nixtune.Deck.Scrobble (Song (..), songOf)
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime, renameFile)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data Options = Options
  { opConductor :: Addr
  , -- | The directory nginx serves as the page's lyrics.
    opCache :: FilePath
  , -- | LRCLIB, or a server of one's own that answers alike.
    opApi :: String
  , opCurl :: FilePath
  }
  deriving stock (Eq, Show)

usage :: String
usage = "nixtune-deck lyrics --conductor HOST:PORT --cache DIR [--api URL] [--curl PATH]"

parseOptions :: [String] -> Either String Options
parseOptions args = do
  kv <- pairsOf args
  hp <- need "conductor" kv
  addr <- case break (== ':') (reverse hp) of
    (p, ':' : h) | Just port <- readMaybe (reverse p) -> Right (Addr (reverse h) port)
    _ -> Left ("--conductor is HOST:PORT, not " <> hp)
  cache <- need "cache" kv
  pure
    Options
      { opConductor = addr
      , opCache = cache
      , opApi = fromMaybe "https://lrclib.net/api" (lookup "api" kv)
      , opCurl = fromMaybe "curl" (lookup "curl" kv)
      }
  where
    need k kv = maybe (Left ("--" <> k <> " is required")) Right (lookup k kv)
    pairsOf (('-' : '-' : k) : v : rest) = ((k, v) :) <$> pairsOf rest
    pairsOf [] = Right []
    pairsOf (w : _) = Left ("unexpected: " <> w)

-- | Ask LRCLIB one question: the HTTP status and the body, or nothing
-- when it was not reached.
type Ask = B.ByteString -> IO (Maybe (Int, B.ByteString))

-- | What became of one song.
data Kept
  = -- | The lyrics are to be kept, as given.
    KeepLyrics B.ByteString
  | -- | LRCLIB has none; the marker is to be kept.
    KeepNone
  | -- | Nothing is to be kept; ask again later.
    KeepNothing
  deriving stock (Eq, Show)

-- | Look a song up: with its album, and without when LRCLIB has none
-- under that album.
settle :: Ask -> Song -> IO Kept
settle asking song = case question True song of
  Nothing -> pure KeepNothing
  Just q -> do
    r <- asking q
    case fmap (uncurry verdict) r of
      Just Found -> pure (maybe KeepNothing (KeepLyrics . snd) r)
      Just NotThere -> case (soAlbum song, question False song) of
        (Just _, Just q') -> do
          r' <- asking q'
          pure $ case fmap (uncurry verdict) r' of
            Just Found -> maybe KeepNothing (KeepLyrics . snd) r'
            Just NotThere -> KeepNone
            _ -> KeepNothing
        _ -> pure KeepNone
      _ -> pure KeepNothing

-- | LRCLIB over curl. The body comes back followed by a line holding
-- the status.
curlAsk :: Options -> Ask
curlAsk o q = do
  let args =
        [ "--silent"
        , "--max-time"
        , "15"
        , "--max-filesize"
        , "2000000"
        , "--user-agent"
        , "nixtune (https://github.com/harryprayiv/nixtune)"
        , "--write-out"
        , "\n%{http_code}"
        , opApi o <> "/get?" <> B.unpack q
        ]
  r <- try (readProcessWithExitCode (opCurl o) args "")
  pure $ case r of
    Left (_ :: IOException) -> Nothing
    Right (_, out, _) ->
      let b = B.pack out
          (body, code) = B.breakEnd (== '\n') b
       in case readMaybe (B.unpack (B.filter (not . isSpace) code)) of
            Just n | n > 0 -> Just (n, B.dropWhileEnd (== '\n') body)
            _ -> Nothing

-- | Seconds a marker stands before the song is asked about again.
markerAge :: Double
markerAge = 7 * 86400

-- | Whether a song still has to be looked up.
owed :: FilePath -> IO Bool
owed path = do
  there <- doesFileExist path
  if not there
    then pure True
    else do
      body <- B.readFile path
      if not (isNone body)
        then pure False
        else do
          at <- getModificationTime path
          now <- getCurrentTime
          pure (realToFrac (diffUTCTime now at) > markerAge)

-- | Put a file in place whole, so nginx never serves half of one.
place :: FilePath -> B.ByteString -> IO ()
place path body = do
  createDirectoryIfMissing True (takeDirectory path)
  B.writeFile (path <> ".part") body
  renameFile (path <> ".part") path

lyricsMain :: [String] -> IO ()
lyricsMain args = case parseOptions args of
  Left why -> hPutStrLn stderr (why <> "\n\n" <> usage) >> exitFailure
  Right o -> do
    createDirectoryIfMissing True (opCache o)
    hPutStrLn stderr ("nixtune-deck lyrics: watching " <> addrHost (opConductor o) <> ":" <> show (addrPort (opConductor o)))
    forever' (watch o)
  where
    -- The unit starts as the deck does, a moment before the Conductor
    -- listens, so the first tries at a start are expected to fail and
    -- are not journalled. It is said once when it has gone on for half
    -- a minute, and each time a connection that was up is lost.
    forever' = go (0 :: Int)
      where
        go misses act = do
          began <- getMonotonicTime
          r <- try act
          ended <- getMonotonicTime
          let wasUp = ended - began > 10
              misses' = if wasUp then 1 else misses + 1
          case r of
            Left (e :: SomeException) ->
              when (wasUp || misses' == 6) (hPutStrLn stderr ("nixtune-deck lyrics: the Conductor is away: " <> show e))
            Right () -> pure ()
          threadDelay 5_000_000
          go misses' act

-- | The songs to have lyrics for: the one the room hears and the next.
songsNow :: Conn -> IO (Either B.ByteString [Song])
songsNow c = do
  rs <- ask c ["status"]
  case rs of
    Left why -> pure (Left why)
    Right ls -> do
      let st = parseStatus ls
      songs <- mapM one (catMaybes [stSongId st, stNextSongId st])
      pure (Right (catMaybes songs))
  where
    one sid = do
      r <- ask c ["playlistid " <> B.pack (show sid)]
      pure (either (const Nothing) (songOf . pairs) r)

watch :: Options -> IO ()
watch o = bracket (openMpd (opConductor o)) closeConn $ \c -> do
  hPutStrLn stderr "nixtune-deck lyrics: connected to the Conductor"
  loop c 0
  where
    -- 'quiet' is the steady time before which LRCLIB is not asked,
    -- after it could not be reached.
    loop c quiet = do
      now <- getMonotonicTime
      r <- songsNow c
      case r of
        Left why -> ioError (userError (B.unpack why))
        Right songs -> do
          quiet' <- if now < quiet then pure quiet else go songs
          threadDelay 2_000_000
          loop c quiet'
    go [] = pure 0
    go (song : rest) = case cacheFile (soFile song) of
      Nothing -> go rest
      Just rel -> do
        let path = opCache o </> rel
        need <- owed path
        if not need
          then go rest
          else do
            k <- settle (curlAsk o) song
            case k of
              KeepLyrics body -> place path body >> said "kept" song >> go rest
              KeepNone -> place path noneMarker >> said "none at LRCLIB for" song >> go rest
              KeepNothing -> do
                -- A song that cannot be asked about is not a failure.
                let asked = question True song /= Nothing
                when asked (hPutStrLn stderr "nixtune-deck lyrics: LRCLIB was not reached; asking again in a minute")
                if asked then (+ 60) <$> getMonotonicTime else go rest
    said what song =
      forM_ (soTitle song) $ \t -> hPutStrLn stderr ("nixtune-deck lyrics: " <> what <> " " <> B.unpack t)
