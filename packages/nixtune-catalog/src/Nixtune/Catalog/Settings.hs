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
  , extractorPath :: !(Maybe FilePath)
  -- ^ Essentia's music extractor; with none, nothing is analysed
  , scratch :: !FilePath
  -- ^ where a recording is decoded to while it is analysed
  , analyseMaxMinutes :: !Int
  -- ^ a recording longer than this is not analysed
  , fetchCommand :: !(Maybe FilePath)
  , intake :: !(Maybe FilePath)
  , statusFile :: !(Maybe FilePath)
  , listenOn :: !(String, Int)
  , fpcalcPath :: !(Maybe FilePath)
  -- ^ Chromaprint's fpcalc; with none, nothing is fingerprinted
  , curlPath :: !FilePath
  , contact :: !(Maybe String)
  -- ^ how the catalog's owner can be reached, which MusicBrainz asks
  -- to be told; with none, MusicBrainz is not asked
  , acoustidKeyFile :: !(Maybe FilePath)
  , acoustidUserKeyFile :: !(Maybe FilePath)
  -- ^ a file holding an AcoustID application key; with none, AcoustID
  -- is not asked
  , listed :: !Int
  -- ^ how many files `suspects` lists
  , shelveQueue, shelveRenamed, shelveLibrary :: !(Maybe FilePath)
  -- ^ where new music is put, where it is moved to under its name,
  -- and the library it is copied into (Shelve). New music is put away
  -- only when all three are given
  , dryRun :: !Bool
  -- ^ say what putting new music away would do, and write nothing
  , settleSeconds :: !Int
  -- ^ how long a new file has to have been left alone
  , applyIt :: !Bool
  -- ^ `tidy` and `untidy` do what they say; without it they only say
  , everything :: !Bool
  -- ^ `tidy` moves every file that is not where its tags put it, not
  -- only those in a folder with a mark in square brackets
  , stripMark :: !(Maybe String)
  -- ^ `tidy` also takes this mark off the folder of any file its tags
  -- have no move for: HQ for a folder ending " [HQ]"
  , logFile :: !(Maybe FilePath)
  -- ^ where `tidy` writes its moves and `untidy` reads them
  , playlistDir :: !(Maybe FilePath)
  -- ^ a directory of saved playlists to rewrite with the moves
  , byChecksumOnly :: !Bool
  -- ^ put a new file in the library even when the library holds the
  -- same sound under other bytes, as music.sh did
  , removeRenamed :: !Bool
  -- ^ remove a file from the renamed directory once the library holds
  -- the same bytes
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
  | Api !Settings
  | Sound !Settings !FilePath
  | Check !Settings !FilePath
  | AlbumOf !Settings !FilePath
  | Suspects !Settings
  | Albums !Settings !String
  | Copies !Settings !String
  | Keys !Settings !String
  | Shelved !Settings
  | Names !Settings
  | Tidy !Settings
  | Untidy !Settings
  | Relist !Settings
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
    , extractorPath = Nothing
    , scratch = "/tmp/nixtune-catalog-scratch"
    , analyseMaxMinutes = 30
    , fetchCommand = Nothing
    , intake = Nothing
    , statusFile = Nothing
    , listenOn = ("127.0.0.1", 8611)
    , fpcalcPath = Nothing
    , curlPath = "curl"
    , contact = Nothing
    , acoustidKeyFile = Nothing
    , acoustidUserKeyFile = Nothing
    , listed = 200
    , shelveQueue = Nothing
    , shelveRenamed = Nothing
    , shelveLibrary = Nothing
    , dryRun = False
    , settleSeconds = 120
    , removeRenamed = False
    , byChecksumOnly = False
    , applyIt = False
    , everything = False
    , logFile = Nothing
    , stripMark = Nothing
    , playlistDir = Nothing
    , once = False
    }

usage :: String
usage =
  unlines
    [ "nixtune-catalog run --root DIR [--root DIR ...] [options]   index the library, for ever"
    , "nixtune-catalog plan --root DIR [--root DIR ...]            say what this machine is and how it would be used"
    , "nixtune-catalog status [--database URI]                     count the files at each stage"
    , "nixtune-catalog api [--listen HOST:PORT] [--database URI]   answer a player's page over HTTP"
    , "nixtune-catalog sound FILE --extractor PATH [--ffmpeg PATH]  analyse one file and say what was found; writes nothing"
    , "nixtune-catalog check FILE --fpcalc PATH [--contact C] [--acoustid-key-file PATH]  say whether one file is believably what its tags say; writes nothing"
    , "nixtune-catalog album FILE --contact C                       ask MusicBrainz how many tracks one file's album had when first released, and say whether the file is one of them; writes nothing"
    , "nixtune-catalog suspects [--limit N] [--database URI]       list the files a witness disagrees with, and why"
    , "nixtune-catalog copies WORD [--limit N] [--database URI]    set the copies of the tracks with WORD in their title side by side: loudness, range, peak, noise, and which is the better"
    , "nixtune-catalog keys WORD [--limit N] [--database URI]      print every estimate of the key of the tracks with WORD in their artist, album or title, the one gone by, and a count"
    , "nixtune-catalog albums WORD [--limit N] [--database URI]    say what is known of the albums with WORD in their name: first release, its track count, the extras here"
    , "nixtune-catalog shelved [--limit N] [--database URI]        list the new files that were not put into the library, and why"
    , "nixtune-catalog names [--limit N] [--database URI]          name every file in the catalog from its tags and count how many are called that in the library; writes nothing"
    , "nixtune-catalog tidy [--apply] [--all] [--strip-mark WORD] [--log FILE] [--playlists DIR] [--limit N]   say which files are not in the folder their tags give, and with --apply rename them there; nothing is copied or deleted"
    , "nixtune-catalog untidy --log FILE [--apply] [--playlists DIR]                       put back what a tidy moved, from its log"
    , "nixtune-catalog relist --log FILE --playlists DIR [--apply]                         rewrite saved playlists for the moves in a tidy's log, where that was not done when it ran"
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
    , "  --extractor PATH      Essentia's streaming_extractor_music; with it, every recording is analysed for tempo, key, loudness and the rest"
    , "  --scratch DIR         where a recording is decoded to while it is analysed (/tmp/nixtune-catalog-scratch)"
    , "  --analyse-max-minutes N  a recording longer than this is not analysed (30)"
    , "  --fpcalc PATH         Chromaprint's fpcalc; with it, every recording is fingerprinted and files are checked against their tags"
    , "  --contact TEXT        an address or a page the catalog's owner can be reached at; MusicBrainz is asked about recordings only when this is given"
    , "  --acoustid-key-file PATH  a file holding an AcoustID application key; AcoustID is asked about sounds only when this is given"
    , "  --acoustid-user-key-file PATH  a file holding your own AcoustID user key, which AcoustID wants with every lookup from 1 January 2027"
    , "  --curl PATH           the curl both are asked through (curl)"
    , "  --limit N             how many files `suspects` lists (200)"
    , "  --shelve-queue DIR    where new music is put; with the two below, it is named from its tags and put into the library"
    , "  --shelve-renamed DIR  where it is moved to under that name"
    , "  --shelve-library DIR  the library it is then copied into, with its checksum in its name; list it as a --root too"
    , "  --dry-run             say what putting new music away would do, and write nothing"
    , "  --apply               tidy, untidy: do it. Without this they only say what they would do"
    , "  --all                 tidy: every file that is not where its tags put it, not only those in a folder marked [HQ] or the like"
    , "  --strip-mark WORD     tidy: also move a file its tags have no move for out of a folder ending \" [WORD]\" into the same folder without it"
    , "  --log FILE            tidy: where the moves are written (the library's root, .tidy_log); untidy: the log to undo"
    , "  --playlists DIR       tidy, untidy: a directory of saved playlists (.m3u) to rewrite with the moves"
    , "  --by-checksum-only    copy a new file into the library even when the library already holds the same sound under other bytes (music.sh's rule); without this such a file is not copied"
    , "  --remove-renamed      remove a file from the renamed directory once the library holds it, byte for byte"
    , "  --settle-seconds N    a new file changed less than this long ago is left for the next pass (120)"
    , "  --fetch-command PATH  a program run once for each wanted track"
    , "  --intake DIR          where that program is told to put files; list it as a --root too"
    , "  --status-file PATH    keep a file of counts there, in Prometheus's text format; name it *.prom"
    , "  --listen HOST:PORT    where `api` listens (127.0.0.1:8611); an IPv6 address goes in brackets"
    , "  --once                one pass and stop"
    , "  --psql, --ffprobe, --ffmpeg PATH"
    ]

parse :: [String] -> Either String Command
parse = \case
  ("run" : rest) -> do
    s <- settings defaults rest
    let shelving = [ shelveQueue s, shelveRenamed s, shelveLibrary s ]
    if null (roots s)
      then Left "run needs at least one --root"
      else
        if any (/= Nothing) shelving && elem Nothing shelving
          then Left "putting new music away needs all three of --shelve-queue, --shelve-renamed and --shelve-library"
          else Right (Run s)
  ("plan" : rest) -> do
    s <- settings defaults rest
    if null (roots s) then Left "plan needs at least one --root" else Right (Plan (roots s))
  ("status" : rest) -> Status <$> settings defaults rest
  ("api" : rest) -> Api <$> settings defaults rest
  ("sound" : file : rest) | take 2 file /= "--" -> do
    s <- settings defaults rest
    case extractorPath s of
      Nothing -> Left "sound needs --extractor, the path of streaming_extractor_music"
      Just _ -> Right (Sound s file)
  ("sound" : _) -> Left "sound takes a file first: nixtune-catalog sound FILE --extractor PATH"
  ("check" : file : rest) | take 2 file /= "--" -> do
    s <- settings defaults rest
    case fpcalcPath s of
      Nothing -> Left "check needs --fpcalc, the path of Chromaprint's fpcalc"
      Just _ -> Right (Check s file)
  ("check" : _) -> Left "check takes a file first: nixtune-catalog check FILE --fpcalc PATH"
  ("album" : file : rest) | take 2 file /= "--" -> do
    s <- settings defaults rest
    case contact s of
      Nothing -> Left "album needs --contact, an address or a page MusicBrainz can reach you at"
      Just _ -> Right (AlbumOf s file)
  ("album" : _) -> Left "album takes a file first: nixtune-catalog album FILE --contact C"
  ("suspects" : rest) -> Suspects <$> settings defaults rest
  ("albums" : word : rest) | take 2 word /= "--" -> (\s -> Albums s word) <$> settings defaults rest
  ("albums" : _) -> Left "albums takes part of an album's name first: nixtune-catalog albums Pepper"
  ("copies" : word : rest) | take 2 word /= "--" -> (\s -> Copies s word) <$> settings defaults rest
  ("keys" : word : rest) | take 2 word /= "--" -> (\s -> Keys s word) <$> settings defaults rest
  ("keys" : _) -> Left "keys takes part of an artist's, an album's or a track's name first: nixtune-catalog keys Metallica"
  ("copies" : _) -> Left "copies takes part of a track's title first: nixtune-catalog copies Blackened"
  ("shelved" : rest) -> Shelved <$> settings defaults rest
  ("names" : rest) -> Names <$> settings defaults rest
  ("tidy" : rest) -> Tidy <$> settings defaults rest
  ("untidy" : rest) -> do
    s <- settings defaults rest
    maybe (Left "untidy needs --log, the log a tidy wrote") (const (Right (Untidy s))) (logFile s)
  ("relist" : rest) -> do
    s <- settings defaults rest
    case (logFile s, playlistDir s) of
      (Just _, Just _) -> Right (Relist s)
      _ -> Left "relist needs --log, the log a tidy wrote, and --playlists, the directory of saved playlists"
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
  ("--dry-run" : r) -> settings s { dryRun = True } r
  ("--apply" : r) -> settings s { applyIt = True } r
  ("--all" : r) -> settings s { everything = True } r
  ("--remove-renamed" : r) -> settings s { removeRenamed = True } r
  ("--by-checksum-only" : r) -> settings s { byChecksumOnly = True } r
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
        "--extractor" -> Right s { extractorPath = Just v }
        "--scratch" -> if take 1 v == "/" then Right s { scratch = v } else Left "--scratch takes an absolute path"
        "--analyse-max-minutes" -> (\n -> s { analyseMaxMinutes = n }) <$> number flag v 1 1440
        "--fetch-command" -> Right s { fetchCommand = Just v }
        "--intake" -> Right s { intake = Just v }
        "--status-file" -> if take 1 v == "/" then Right s { statusFile = Just v } else Left "--status-file takes an absolute path"
        "--listen" -> (\at -> s { listenOn = at }) <$> listenAt v
        "--fpcalc" -> Right s { fpcalcPath = Just v }
        "--curl" -> Right s { curlPath = v }
        "--contact" ->
          if not (null v) && all (\c -> c >= ' ' && c /= '\DEL') v
            then Right s { contact = Just v }
            else Left "--contact takes an address or a page, on one line"
        "--acoustid-key-file" -> if take 1 v == "/" then Right s { acoustidKeyFile = Just v } else Left "--acoustid-key-file takes an absolute path"
        "--acoustid-user-key-file" -> if take 1 v == "/" then Right s { acoustidUserKeyFile = Just v } else Left "--acoustid-user-key-file takes an absolute path"
        "--shelve-queue" -> if take 1 v == "/" then Right s { shelveQueue = Just v } else Left "--shelve-queue takes an absolute path"
        "--shelve-renamed" -> if take 1 v == "/" then Right s { shelveRenamed = Just v } else Left "--shelve-renamed takes an absolute path"
        "--shelve-library" -> if take 1 v == "/" then Right s { shelveLibrary = Just v } else Left "--shelve-library takes an absolute path"
        "--settle-seconds" -> (\n -> s { settleSeconds = n }) <$> number flag v 0 86400
        "--strip-mark" -> if null v || any (`elem` ("/[]" :: String)) v then Left "--strip-mark takes the word inside the brackets, such as HQ" else Right s { stripMark = Just v }
        "--log" -> if take 1 v == "/" then Right s { logFile = Just v } else Left "--log takes an absolute path"
        "--playlists" -> if take 1 v == "/" then Right s { playlistDir = Just v } else Left "--playlists takes an absolute path"
        "--limit" -> (\n -> s { listed = n }) <$> number flag v 1 1000000
        "--psql" -> Right s { psqlPath = v }
        "--ffprobe" -> Right s { ffprobePath = v }
        "--ffmpeg" -> Right s { ffmpegPath = v }
        _ -> Left ("unknown option " <> flag)

-- | HOST:PORT, the host an address or a name, an IPv6 address in
-- brackets. The port is what follows the last colon.
listenAt :: String -> Either String (String, Int)
listenAt v = case break (== ':') (reverse v) of
  (trop, ':' : tsoh)
    | not (null tsoh)
    , Just n <- readMaybe (reverse trop)
    , n >= 1 && n <= (65535 :: Int) ->
        Right (unbracket (reverse tsoh), n)
  _ -> Left ("--listen takes HOST:PORT, not " <> show v)
  where
    unbracket h = case h of
      '[' : rest | not (null rest), last rest == ']' -> init rest
      _ -> h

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