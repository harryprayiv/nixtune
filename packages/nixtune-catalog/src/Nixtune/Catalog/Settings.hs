-- | The command line. nix/module/catalog.nix writes it from the
-- options, so there is no configuration file and nothing is read from
-- the environment except what psql itself reads (PGPASSWORD and the
-- rest, for a database on another machine).
module Nixtune.Catalog.Settings
  ( Command (..)
  , Settings (..)
  , Wish (..)
  , parse
  , usage
  ) where

import Nixtune.Catalog.Pace (Limits (..), parseHours)
import Text.Read (readMaybe)

data Settings = Settings
  { database :: !String
  , roots :: ![FilePath]
  , limits :: !Limits
  , rescanMinutes :: !Int
  , psqlPath, ffprobePath, ffmpegPath :: !FilePath
  , fetchCommand :: !(Maybe FilePath)
  , intake :: !(Maybe FilePath)
  , statusFile :: !(Maybe FilePath)
  , once :: !Bool
  }
  deriving stock (Eq, Show)

-- | A track somebody wants, as `want` takes it.
data Wish = Wish
  { wArtist, wTitle, wAlbum, wIsrc, wRecording, wSource, wRef, wNote :: !(Maybe String)
  }
  deriving stock (Eq, Show)

data Command
  = Run !Settings
  | Plan ![FilePath]
  | Status !Settings
  | Want !Settings !Wish
  deriving stock (Eq, Show)

defaults :: Settings
defaults =
  Settings
    { database = "postgresql:///nixtune-catalog?host=/run/postgresql"
    , roots = []
    , limits = Limits { steady = 10, whenIdle = 100, idleBelow = 5, idleFor = 120, hours = Nothing, maxRead = Nothing }
    , rescanMinutes = 30
    , psqlPath = "psql"
    , ffprobePath = "ffprobe"
    , ffmpegPath = "ffmpeg"
    , fetchCommand = Nothing
    , intake = Nothing
    , statusFile = Nothing
    , once = False
    }

usage :: String
usage =
  unlines
    [ "nixtune-catalog run --root DIR [--root DIR ...] [options]   index the library, for ever"
    , "nixtune-catalog plan --root DIR [--root DIR ...]            say what this machine is and how it would be used"
    , "nixtune-catalog status [--database URI]                     count the files at each stage"
    , "nixtune-catalog want --title T [--artist A] [--album B] [--isrc I] [--recording MBID] [--source S] [--ref R] [--note N]"
    , ""
    , "options:"
    , "  --database URI        default postgresql:///nixtune-catalog?host=/run/postgresql"
    , "  --percent N           share of the whole machine while it is in use, 0 to 100 (10); 0 works only when it is quiet"
    , "  --idle-percent N      share of the whole machine while it is quiet (100)"
    , "  --idle-below N        the machine is quiet when everything else uses under N percent of it (5)"
    , "  --idle-for SECONDS    and has done for this long (120)"
    , "  --hours HH:MM-HH:MM   only work between these times; may cross midnight"
    , "  --max-read-mbps N     megabytes a second read from the library, on average"
    , "  --rescan-minutes N    how long after one pass the next walk starts (30)"
    , "  --fetch-command PATH  a program run once for each wanted track"
    , "  --intake DIR          where that program is told to put files; list it as a --root too"
    , "  --status-file PATH    keep a file of counts there, in Prometheus's text format; name it *.prom"
    , "  --once                one pass and stop"
    , "  --psql, --ffprobe, --ffmpeg PATH"
    ]

parse :: [String] -> Either String Command
parse = \case
  ("run" : rest) -> do
    s <- settings defaults rest
    if null (roots s) then Left "run needs at least one --root" else Right (Run s)
  ("plan" : rest) -> do
    s <- settings defaults rest
    if null (roots s) then Left "plan needs at least one --root" else Right (Plan (roots s))
  ("status" : rest) -> Status <$> settings defaults rest
  ("want" : rest) -> do
    (s, w) <- wish defaults (Wish Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing) rest
    case (wTitle w, wRecording w, wIsrc w) of
      (Nothing, Nothing, Nothing) -> Left "want needs a --title, a --recording or an --isrc"
      _ -> Right (Want s w)
  _ -> Left usage

number :: String -> String -> Int -> Int -> Either String Int
number name v low high = case readMaybe v of
  Just n | n >= low && n <= high -> Right n
  _ -> Left (name <> " takes a whole number from " <> show low <> " to " <> show high <> ", not " <> show v)

settings :: Settings -> [String] -> Either String Settings
settings s = \case
  [] -> Right s { roots = reverse (roots s) }
  ("--once" : r) -> settings s { once = True } r
  (flag : v : r) -> do
    next <- one s flag v
    settings next r
  [ flag ] -> Left (flag <> " needs a value")

one :: Settings -> String -> String -> Either String Settings
one s flag v =
  let l = limits s
   in case flag of
        "--database" -> Right s { database = v }
        "--root" -> if take 1 v == "/" then Right s { roots = v : roots s } else Left "--root takes an absolute path"
        "--percent" -> (\n -> s { limits = l { steady = n } }) <$> number flag v 0 100
        "--idle-percent" -> (\n -> s { limits = l { whenIdle = n } }) <$> number flag v 0 100
        "--idle-below" -> (\n -> s { limits = l { idleBelow = n } }) <$> number flag v 1 100
        "--idle-for" -> (\n -> s { limits = l { idleFor = n } }) <$> number flag v 0 86400
        "--hours" -> case parseHours v of
          Just h -> Right s { limits = l { hours = Just h } }
          Nothing -> Left "--hours takes HH:MM-HH:MM"
        "--max-read-mbps" -> (\n -> s { limits = l { maxRead = Just (fromIntegral n * 1e6) } }) <$> number flag v 1 100000
        "--rescan-minutes" -> (\n -> s { rescanMinutes = n }) <$> number flag v 1 100000
        "--fetch-command" -> Right s { fetchCommand = Just v }
        "--intake" -> Right s { intake = Just v }
        "--status-file" -> if take 1 v == "/" then Right s { statusFile = Just v } else Left "--status-file takes an absolute path"
        "--psql" -> Right s { psqlPath = v }
        "--ffprobe" -> Right s { ffprobePath = v }
        "--ffmpeg" -> Right s { ffmpegPath = v }
        _ -> Left ("unknown option " <> flag)

wish :: Settings -> Wish -> [String] -> Either String (Settings, Wish)
wish s w = \case
  [] -> Right (s, w)
  ("--database" : v : r) -> wish s { database = v } w r
  ("--psql" : v : r) -> wish s { psqlPath = v } w r
  ("--artist" : v : r) -> wish s w { wArtist = Just v } r
  ("--title" : v : r) -> wish s w { wTitle = Just v } r
  ("--album" : v : r) -> wish s w { wAlbum = Just v } r
  ("--isrc" : v : r) -> wish s w { wIsrc = Just v } r
  ("--recording" : v : r) -> wish s w { wRecording = Just v } r
  ("--source" : v : r) -> wish s w { wSource = Just v } r
  ("--ref" : v : r) -> wish s w { wRef = Just v } r
  ("--note" : v : r) -> wish s w { wNote = Just v } r
  (flag : _) -> Left ("unknown option " <> flag)