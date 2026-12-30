-- | @nixtune-deck scrobble@: watch the Conductor and tell ListenBrainz
-- what the room listened to. The rule for what a listen is lives in
-- "Nixtune.Deck.Scrobble"; this module looks, keeps the listens that
-- are waiting, and sends them.
--
-- It is a process of its own. It connects to the Conductor as any MPD
-- client does and only ever sends @status@ and @playlistid@, so it
-- cannot change what the room plays, and the deck runs the same with or
-- without it.
--
-- A listen is written to a file before it is sent and taken out when
-- ListenBrainz has accepted it, so listens made while the network is
-- away, or across a restart, are sent later with the time they
-- happened. ListenBrainz is reached with curl: the token goes to curl on
-- its standard input and is never on a command line.
module Nixtune.Deck.ScrobbleRun
  ( scrobbleMain
  , Options (..)
  , parseOptions
  , Outcome (..)
  , outcomeOf
  , tokenOk
  , curlConfig
  , Spool (..)
  , fileSpool
  , keep
  , flush
  , spoolMost
  , look
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, bracket, try)
import Control.Monad (unless, when)
import Data.ByteString.Char8 qualified as B
import Data.Char (isAlphaNum, isSpace)
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import Nixtune.Deck.Lines (Conn, closeConn)
import Nixtune.Deck.MpdLink (Addr (..), ask, openMpd)
import Nixtune.Deck.MpdText (Status (..), pairs, parseStatus)
import Nixtune.Deck.Scrobble
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, stderr)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import Text.Read (readMaybe)

data Options = Options
  { -- | The Conductor, on this machine.
    opConductor :: Addr
  , -- | The file holding the ListenBrainz user token, and nothing else.
    opTokenFile :: FilePath
  , -- | The directory for the listens that are waiting.
    opSpool :: FilePath
  , -- | The ListenBrainz server.
    opApi :: String
  , opCurl :: FilePath
  }
  deriving stock (Eq, Show)

usage :: String
usage =
  "nixtune-deck scrobble --conductor HOST:PORT --token-file PATH --spool DIR\n\
  \                      [--api URL] [--curl PATH]"

parseOptions :: [String] -> Either String Options
parseOptions args = do
  kv <- pairsOf args
  hp <- need "conductor" kv
  addr <- case break (== ':') (reverse hp) of
    (p, ':' : h) | Just port <- readMaybe (reverse p) -> Right (Addr (reverse h) port)
    _ -> Left ("--conductor is HOST:PORT, not " <> hp)
  token <- need "token-file" kv
  spool <- need "spool" kv
  pure
    Options
      { opConductor = addr
      , opTokenFile = token
      , opSpool = spool
      , opApi = fromMaybe "https://api.listenbrainz.org" (lookup "api" kv)
      , opCurl = fromMaybe "curl" (lookup "curl" kv)
      }
  where
    need k kv = maybe (Left ("--" <> k <> " is required")) Right (lookup k kv)
    pairsOf (('-' : '-' : k) : v : rest) = ((k, v) :) <$> pairsOf rest
    pairsOf [] = Right []
    pairsOf (w : _) = Left ("unexpected: " <> w)

-- | What came of handing ListenBrainz something.
data Outcome
  = -- | Accepted.
    Taken
  | -- | Refused as malformed. Sending it again would be refused again.
    Malformed
  | -- | Not accepted this time, and why: no network, a busy server, a
    -- token that was not accepted. Worth sending again later.
    Later String
  deriving stock (Eq, Show)

-- | What an HTTP status from ListenBrainz means for a submission.
outcomeOf :: Int -> Outcome
outcomeOf code
  | code >= 200 && code < 300 = Taken
  | code == 400 = Malformed
  | code == 401 = Later "ListenBrainz did not accept the token"
  | code == 429 = Later "ListenBrainz asked for fewer requests"
  | otherwise = Later ("ListenBrainz answered " <> show code)

-- | Whether a token is one that can be written into curl's config: a
-- ListenBrainz token is letters, digits and dashes.
tokenOk :: B.ByteString -> Bool
tokenOk t = not (B.null t) && B.all (\c -> isAlphaNum c || c == '-') t

-- | What curl reads on its standard input for one submission. The body
-- is read from a file, so MPD's text never has to be quoted for curl.
curlConfig :: String -> B.ByteString -> FilePath -> B.ByteString
curlConfig api token body =
  B.unlines
    [ "url = \"" <> B.pack api <> "/1/submit-listens\""
    , "request = \"POST\""
    , "header = \"Authorization: Token " <> token <> "\""
    , "header = \"Content-Type: application/json\""
    , "data-binary = \"@" <> B.pack body <> "\""
    ]

-- | Send one body to ListenBrainz.
post :: Options -> B.ByteString -> B.ByteString -> IO Outcome
post o token body = do
  let file = opSpool o </> "sending.json"
      args = ["--silent", "--max-time", "20", "--output", "/dev/null", "--write-out", "%{http_code}", "--config", "-"]
      cp = (proc (opCurl o) args) {std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit}
  r <- try $ do
    B.writeFile file body
    withCreateProcess cp $ \mi mo _ ph -> case (mi, mo) of
      (Just hin, Just hout) -> do
        B.hPut hin (curlConfig (opApi o) token file)
        hClose hin
        out <- B.hGetContents hout
        ec <- waitForProcess ph
        pure (ec, out)
      _ -> pure (ExitFailure 1, "")
  pure $ case r of
    Left (e :: IOException) -> Later ("curl could not be run: " <> show e)
    Right (_, out) -> case readMaybe (B.unpack (B.filter (not . isSpace) out)) of
      Just code | code > 0 -> outcomeOf code
      _ -> Later "ListenBrainz was not reached"

-- | The listens that are waiting, oldest first, each as
-- 'listenJson' wrote it.
data Spool = Spool
  { spRead :: IO [B.ByteString]
  , spWrite :: [B.ByteString] -> IO ()
  }

-- | The most listens kept waiting: about two weeks of a bar open all
-- day. Beyond it the oldest are let go.
spoolMost :: Int
spoolMost = 5000

-- | The spool as a file of one listen a line, replaced whole so a
-- power cut leaves either the old file or the new one.
fileSpool :: FilePath -> Spool
fileSpool dir = Spool rd wr
  where
    file = dir </> "waiting"
    rd = do
      there <- doesFileExist file
      if there then filter (not . B.null) . B.lines <$> B.readFile file else pure []
    wr ls
      | null ls = do
          there <- doesFileExist file
          when there (removeFile file)
      | otherwise = do
          B.writeFile (file <> ".new") (B.unlines ls)
          renameFile (file <> ".new") file

-- | Put a listen with the ones waiting.
keep :: Spool -> B.ByteString -> IO ()
keep sp l = do
  ls <- spRead sp
  let allOf = ls <> [l]
  spWrite sp (drop (length allOf - spoolMost) allOf)

-- | Send the waiting listens, oldest first, at most this many, stopping
-- at the first that has to wait. One that ListenBrainz calls malformed
-- is let go, so it cannot hold back the ones behind it. Answers how many
-- were accepted and why it stopped, when it did.
flush :: Int -> (B.ByteString -> IO Outcome) -> Spool -> IO (Int, Maybe String)
flush most send sp = do
  ls <- spRead sp
  go 0 (take most ls) (drop most ls)
  where
    go n [] rest = (n, Nothing) <$ unlessSame n rest
    go n (l : more) rest = do
      r <- send (submission "single" [l])
      case r of
        Taken -> go (n + 1) more rest
        Malformed -> do
          hPutStrLn stderr "nixtune-deck scrobble: ListenBrainz refused a listen as malformed; it is dropped"
          go n more rest
        Later why -> (n, Just why) <$ spWrite sp (l : more <> rest)
    -- All of this round is gone from the front.
    unlessSame _ rest = spWrite sp rest

-- | One look at the Conductor: the status, and the song it says the
-- room hears. The song is asked for by its id, since MPD's current song
-- is already the next one while the room still hears the end of this
-- one.
look :: Conn -> IO (Either B.ByteString Seen)
look c = do
  rs <- ask c ["status"]
  case rs of
    Left why -> pure (Left why)
    Right ls -> do
      let st = parseStatus ls
      song <- case stSongId st of
        Nothing -> pure Nothing
        Just sid -> do
          r <- ask c ["playlistid " <> B.pack (show sid)]
          pure (either (const Nothing) (songOf . pairs) r)
      pure (Right (Seen (stState st) (stSongId st) (stElapsed st) song))

-- | Seconds between two looks.
every :: Int
every = 2

scrobbleMain :: [String] -> IO ()
scrobbleMain args = case parseOptions args of
  Left why -> hPutStrLn stderr (why <> "\n\n" <> usage) >> exitFailure
  Right o -> do
    token <- B.filter (not . isSpace) <$> B.readFile (opTokenFile o)
    unless (tokenOk token) $ do
      hPutStrLn stderr "nixtune-deck scrobble: the token file does not hold a ListenBrainz user token"
      exitFailure
    createDirectoryIfMissing True (opSpool o)
    hPutStrLn stderr ("nixtune-deck scrobble: watching " <> addrHost (opConductor o) <> ":" <> show (addrPort (opConductor o)))
    forever' (watch o token (fileSpool (opSpool o)))
  where
    forever' act = do
      r <- try act
      case r of
        Left (e :: SomeException) -> hPutStrLn stderr ("nixtune-deck scrobble: the Conductor is away: " <> show e)
        Right () -> pure ()
      threadDelay 5_000_000
      forever' act

-- | Watch through one connection, until it ends.
watch :: Options -> B.ByteString -> Spool -> IO ()
watch o token sp = bracket (openMpd (opConductor o)) closeConn (\c -> loop c emptyTally 0 Nothing)
  where
    send = post o token
    -- 'quiet' is the steady time before which nothing waiting is sent,
    -- after a submission that had to wait. 'said' is the last reason
    -- journalled, so a network away for a day is one line and not one
    -- every minute.
    loop c ty quiet said = do
      now <- getMonotonicTime
      unix <- floor <$> getPOSIXTime
      r <- look c
      case r of
        Left why -> ioError (userError (B.unpack why))
        Right seen -> do
          let (ty', tolds) = observe now unix seen ty
          mapM_ tell tolds
          waiting <- spRead sp
          (quiet', said') <-
            if null waiting || now < quiet
              then pure (quiet, said)
              else do
                (n, stopped) <- flush 5 send sp
                when (n > 0) (hPutStrLn stderr ("nixtune-deck scrobble: " <> show n <> " sent"))
                case stopped of
                  Nothing -> pure (0, Nothing)
                  Just why -> do
                    when (said /= Just why) (hPutStrLn stderr ("nixtune-deck scrobble: waiting: " <> why))
                    pure (now + 60, Just why)
          threadDelay (every * 1_000_000)
          loop c ty' quiet' said'
    tell = \case
      -- Not kept and not repeated: it is only what a profile shows as
      -- playing at this moment.
      PlayingNow song -> () <$ send (submission "playing_now" [listenJson Nothing song])
      Listened at song -> keep sp (listenJson (Just at) song)
