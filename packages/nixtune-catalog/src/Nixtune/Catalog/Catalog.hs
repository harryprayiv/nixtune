-- | The catalog at work: walk the library, probe what is new, ask for
-- what is wanted, analyse recordings until the next walk is due, and
-- do it again, at the pace it is allowed.
--
-- Everything it knows is in the database, and every stage keeps its
-- place there, so the process can be stopped at any moment and loses
-- at most the batch it had in hand.
--
--   WALK   Every audio file under every root is listed with its size
--          and time. A file that is new, or whose size or time changed,
--          is marked `found`. When the whole walk of a root has been
--          read without an error and found at least one file, the rows
--          under that root the walk did not see are marked `gone`. A
--          root that is missing, unreadable in part, or empty marks
--          nothing gone: a NAS that is down is not an empty library.
--
--   PROBE  Files marked `found` are read, a batch at a time, by as many
--          workers as the pace allows: tags and format from ffprobe,
--          the audio id from ffmpeg. A file that cannot be read is
--          marked `failed` with the reason and is tried again when its
--          size or time changes.
--
--   FETCH  With a fetch command configured, each `wanted` row is handed
--          to it once (rule Fetch). The command is the person's own
--          program; the catalog only says what is wanted and where to
--          put it, and finds the file on a later walk like any other.
--
--   ANALYSE With an extractor configured, every recording is analysed
--          for its tempo, its key and the rest of Sound.Traits: once
--          for each audio id, from whichever file of it is first by
--          path. One recording takes a good part of a minute of one
--          processor, so a library takes weeks at a small share, and
--          the stage never holds up the others: it works from the end
--          of one pass until the next walk is due, and is picked up
--          again after that walk and probe, from the table. A
--          recording that could not be analysed is marked failed with
--          the reason and tried again after thirty days. One longer
--          than the configured length is left out. A file that is not
--          there when its turn comes (a NAS that went away) marks
--          nothing, and the stage rests until the next pass.
--
--   VERIFY With fpcalc, a contact or an AcoustID key configured, every
--          file is checked against the recording its tags say it is
--          (Verify, Verdict). Sounds are fingerprinted before the
--          analysis, in the same time between walks; the two services
--          are asked the whole time the catalog runs, each from a
--          thread and a connection of its own; and every file is judged
--          again after each probe.
--
--   SHELVE With a queue, a renamed directory and a library named, new
--          music is put away before each walk (Shelve): named from its
--          tags, moved, copied into the library with its checksum in
--          its name, and the copy read back. It is the one stage that
--          writes to the music. What became of each file is kept in
--          the table `shelved` and said once.
--
--   STATUS With a status file configured, the counts of files at each
--          stage, the pace and the time of the last whole pass are
--          kept in it (Report), for the node exporter and for a status
--          bar. It is written again after the walk, after every batch
--          read, at the end of a pass, and whenever the pace changes.
module Nixtune.Catalog.Catalog
  ( serve
  , status
  , want
  , hear
  , shelved
  , names
  , tidy
  , untidy
  , relist
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently_, link, withAsync)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isHexDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), ZonedTime (..), getZonedTime)
import Nixtune.Catalog.Analyse (Rig (..), analyse, prepare)
import Nixtune.Catalog.Machine (Plan (..), describe, ownSeconds, sample, survey)
import Nixtune.Catalog.Pace (Limits (..), Mode (..), Purse, Watch, crew, earn, observe, purse, restFor, waitFor, watching)
import Nixtune.Catalog.Probe (Facts (..), Tools (..), ffmpegVersion, probe)
import Nixtune.Catalog.Psql (Db, copyIn, exec, rows)
import Nixtune.Catalog.Psql qualified as Psql
import Nixtune.Catalog.Report (Report (..))
import Nixtune.Catalog.Report qualified as Report
import Nixtune.Catalog.Schema (schema)
import Nixtune.Catalog.Flac qualified as Flac
import Nixtune.Catalog.Hear (Ears, checkFile, ears, placeFolder)
import Nixtune.Catalog.Retag (retag)
import Nixtune.Catalog.Name (Fit (..), Tagged (..), fit, marked, totalDiscsFrom)
import Nixtune.Catalog.Tidy (Move (..))
import Nixtune.Catalog.Tidy qualified as Tidy
import Nixtune.Catalog.Settings (Settings (..), Wish (..))
import Nixtune.Catalog.Shelve (Does (..), Fate (..), Note (..), Places (..), Tally (..), fateWord, shelve)
import Nixtune.Catalog.Json qualified as Json
import Nixtune.Catalog.Sound (Loudness (..), Traits (..), Wheel (..), analysisVersion, arrayLiteral, camelot)
import Nixtune.Catalog.Sound qualified as Sound
import Nixtune.Catalog.Verify (Bench (..), Hands (..))
import Nixtune.Catalog.Verify qualified as Verify
import Nixtune.Catalog.Walk (Found (..), nameCrc, relativeTo, walk)
import Numeric (showFFloat)
import System.Directory (doesDirectoryExist, doesFileExist, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (IOMode (AppendMode), hFlush, hPutStrLn, stderr, stdout, withFile)
import System.Process (CreateProcess (..), proc, waitForProcess, withCreateProcess)

say :: String -> IO ()
say l = putStrLn l >> hFlush stdout

now :: IO Double
now = realToFrac <$> getPOSIXTime

text :: String -> ByteString
text = encodeUtf8 . T.pack

untext :: ByteString -> String
untext = either (const "") T.unpack . decodeUtf8'

int :: Integral a => a -> ByteString
int = B.pack . show . toInteger

-- | The pace, kept up to date by `look` and read by every worker.
data Pacer = Pacer
  { pLimits :: !Limits
  , pCoresOf :: !Int
  , pWatch :: !(IORef Watch)
  , pMode :: !(IORef (Maybe Mode))
  , pLooked :: !(IORef Double)
  , pPurse :: !(MVar Purse)
  , pChanged :: !(Mode -> IO ())
  -- ^ told each new mode, after the journal is
  , pBeat :: !(IO ())
  -- ^ run at every sample that changed nothing, so the status file is
  -- never old while the catalog is alive
  }

-- | Sample the machine when the last sample is five seconds old.
look :: Pacer -> IO Mode
look p = do
  t <- now
  last' <- readIORef (pLooked p)
  when (t - last' >= 5) $ do
    writeIORef (pLooked p) t
    s <- sample t
    forM_ s $ \one -> do
      z <- getZonedTime
      let TimeOfDay h m _ = localTimeOfDay (zonedTimeToLocalTime z)
      w <- readIORef (pWatch p)
      let (w', mode) = observe (pLimits p) (h * 60 + m) one w
      old <- readIORef (pMode p)
      writeIORef (pWatch p) w'
      writeIORef (pMode p) (Just mode)
      when (Just mode /= old) $ do
        say $ case mode of
          Closed -> "pace: resting (outside the hours, or the machine is in use and --percent is 0)"
          Paced n -> "pace: " <> show n <> " percent of the machine"
        pChanged p mode
      when (Just mode == old) (pBeat p)
  fromMaybe Closed <$> readIORef (pMode p)

-- | Wait until work is allowed and the purse holds processor time,
-- and say at what percent of the machine. While work is not allowed
-- the purse earns nothing.
allowed :: Pacer -> IO Int
allowed p = do
  mode <- look p
  t <- now
  own <- ownSeconds
  case mode of
    Closed -> do
      modifyMVar_ (pPurse p) (const (pure (purse t own)))
      threadDelay 5000000
      allowed p
    Paced n -> do
      wait <- modifyMVar (pPurse p) $ \held ->
        let counted = earn n (pCoresOf p) t own held in pure (counted, waitFor n (pCoresOf p) counted)
      if wait <= 0
        then pure n
        else threadDelay (round (wait * 1e6)) >> allowed p

-- | Rest after reading, when a reading limit is set.
restFrom :: Pacer -> Double -> Integer -> IO ()
restFrom p took bytes = do
  let whole = restFor (maxRead (pLimits p)) took bytes
  when (whole > 0.01) (threadDelay (round (whole * 1e6)))

-- | Index for ever, or once.
serve :: Settings -> IO ()
serve s = do
  plan <- survey (roots s)
  mapM_ say (describe plan)
  say
    ( "pace: "
        <> show (steady (limits s))
        <> " percent of the machine in use, "
        <> show (whenIdle (limits s))
        <> " percent when everything else has used under "
        <> show (idleBelow (limits s))
        <> " percent for "
        <> show (idleFor (limits s))
        <> " s"
    )
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  noteFfmpeg s db
  t0 <- now
  own0 <- ownSeconds
  board <- newStatus s db
  pacer <- Pacer (limits s) (pCores plan) <$> newIORef watching <*> newIORef Nothing <*> newIORef 0 <*> newMVar (purse t0 own0) <*> pure (paceChanged board) <*> pure (beat board)
  rig <- analysisRig s
  (verifying, verifySaid) <- Verify.bench s
  mapM_ say verifySaid
  -- The services are asked from a thread of their own, which has its
  -- own connection: one psql child answers one caller at a time.
  askDb <- forM verifying (\_ -> (,) <$> Psql.open (psqlPath s) (database s) <*> Psql.open (psqlPath s) (database s))
  let hands = Hands (allowed pacer) (restFrom pacer) ((/= Closed) <$> look pacer) say
  recount board db
  drySaid <- newIORef False
  -- What names new music from its sound, when there is all it takes.
  hearing <- maybe (pure Nothing) ears verifying
  forM_ (places s) $ \_ ->
    say
      ( case hearing of
          Just _ -> "shelve: new music is named from its sound: fingerprinted, asked about at AcoustID, and placed on a release MusicBrainz has. The tags a file arrives with are a hint"
          Nothing -> "shelve: new music is named from the tags it arrives with. To have it named from its sound, the catalog needs fpcalc, an AcoustID key and a contact for MusicBrainz (verify)"
      )
  started <- newIORef True
  let pass = do
        shelveAll s pacer db drySaid hearing started
        walkAll s pacer db
        recount board db
        probeAll s plan pacer board db
        fetchAll s pacer db
        forM_ verifying (\_ -> Verify.judgeAll hands db)
        passDone board db
      printing due = forM_ verifying $ \b -> forM_ (bFpcalc b) (\fpcalc -> Verify.printAll hands plan db fpcalc due)
      -- The copies of one recording, measured for level and noise so
      -- the better of two can be told (Levels). After the judging,
      -- which is what finds out which sounds are copies.
      levelling due = forM_ verifying $ \_ -> Verify.levelAll hands plan db (ffmpegPath s) due
      asking due = forM_ verifying $ \b -> forM_ askDb (\(one, other) -> Verify.askAll hands b one other due)
      -- The services are asked for as long as the catalog runs, walk or
      -- no walk, in rounds as long as the time between two walks. A
      -- round that ends early, because nothing is configured or a
      -- service was given up on, waits out its time.
      askForever = do
        due <- (+ fromIntegral (rescanMinutes s * 60)) <$> now
        asking (Just due)
        t <- now
        when (t < due) (threadDelay (round ((due - t) * 1e6)))
        askForever
      -- The machine is still watched while waiting, so the pace in
      -- the status file stays true and the file stays fresh.
      waitUntil due = do
        t <- now
        when (t < due) $ do
          void (look pacer)
          threadDelay (round (min 30 (due - t) * 1e6))
          waitUntil due
      -- Half of the time to the next walk goes to measuring levels
      -- and the rest to the analysis. Each is a pass over the whole
      -- library, and either one given all the time would keep the
      -- other from starting for days.
      halfway due = do
        t <- now
        pure (t + (due - t) / 2)
      forever' = do
        pass
        rekeyAll db
        say ("pass done; the next walk is in " <> show (rescanMinutes s) <> " minutes" <> maybe "" (const ", and files are checked against their tags until then") verifying <> maybe "" (const ", and recordings are analysed until then") rig)
        due <- (+ fromIntegral (rescanMinutes s * 60)) <$> now
        printing (Just due)
        halfway due >>= levelling . Just
        forM_ rig (\r -> analyseAll plan pacer board db r (Just due))
        waitUntil due
        forever'
  if once s
    then do
      pass
      rekeyAll db
      printing Nothing
      asking Nothing
      forM_ verifying (\_ -> Verify.judgeAll hands db >> recount board db)
      levelling Nothing
      forM_ rig (\r -> analyseAll plan pacer board db r Nothing)
      forM_ askDb (\(one, other) -> Psql.close one >> Psql.close other)
      Psql.close db
    else withAsync askForever (\asker -> link asker >> forever')

-- | Choose again the key of every analysed recording whose key was
-- chosen by an earlier rule (Sound.keyRule), from the extractor's
-- document that is kept with it. No file is read and nothing is
-- analysed again: the document holds every estimate the extractor
-- made, and only which of them is gone by has changed.
rekeyAll :: Db -> IO ()
rekeyAll db = do
  exec db "create temporary table if not exists rekeyed (audio_id text primary key, said boolean, key text, scale text, camelot text, wheel smallint, minor boolean, key_strength real)"
  exec db ("update sound set key_rule = " <> rule <> " where key_rule < " <> rule <> " and detail is null")
  (seen, moved) <- loop (0 :: Int) (0 :: Int)
  when (seen > 0) (say ("keys: the key of " <> show seen <> " recordings was chosen again from the estimates kept with them; " <> show moved <> " changed place on the wheel"))
  where
    rule = int Sound.keyRule
    loop seen moved = do
      batch <- rows db ("select audio_id, camelot, detail::text from sound where key_rule < " <> rule <> " and detail is not null order by audio_id limit 200")
      let again = [ (a, old, Json.parse d >>= Sound.chosenKey . Sound.keysSaid) | [ Just a, old, Just d ] <- batch ]
          placed k = Sound.wheelOf (Sound.tonicSaid k) (Sound.modeSaid k)
          row (a, _, chosen) = case chosen >>= \k -> (,) k <$> placed k of
            Just (k, w) ->
              [ Just a, Just "t", Just (Sound.tonicSaid k), Just (Sound.modeSaid k), Just (camelot w), Just (int (place w))
              , Just (if minor w then "t" else "f"), (\d -> B.pack (showFFloat (Just 4) d "")) <$> Sound.sure k
              ]
            -- A document with no estimate that can be placed leaves
            -- the row's key as it is.
            Nothing -> [ Just a, Just "f", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing ]
          changed = length [ () | (_, old, chosen) <- again, Just k <- [ chosen ], Just w <- [ placed k ], old /= Just (camelot w) ]
      if null again
        then pure (seen, moved)
        else do
          exec db "begin"
          exec db "truncate rekeyed"
          copyIn db "rekeyed (audio_id, said, key, scale, camelot, wheel, minor, key_strength)" (map row again)
          exec db
            ( "update sound s set key = r.key, scale = r.scale, camelot = r.camelot, wheel = r.wheel, minor = r.minor,\
              \ key_strength = r.key_strength from rekeyed r where r.audio_id = s.audio_id and r.said" )
          exec db ("update sound s set key_rule = " <> rule <> " from rekeyed r where r.audio_id = s.audio_id")
          exec db "commit"
          loop (seen + length again) (moved + changed)

-- | Write down which ffmpeg is making the audio ids, and say so when
-- it is not the one that made the ids already there.
noteFfmpeg :: Settings -> Db -> IO ()
noteFfmpeg s db = do
  version <- ffmpegVersion (Tools (ffprobePath s) (ffmpegPath s))
  forM_ version $ \v -> do
    before <- rows db "select value from meta where key = 'ffmpeg'"
    case before of
      [ [ Just old ] ]
        | old /= v ->
            say ("ids: the audio ids so far were made by " <> untext old <> " and this is " <> untext v <> ". If a format's ids come out different, files of that format will show as new sounds.")
      _ -> pure ()
    exec db "create temporary table if not exists tool (value text)"
    exec db "truncate tool"
    copyIn db "tool (value)" [ [ Just v ] ]
    exec db "insert into meta (key, value) select 'ffmpeg', value from tool on conflict (key) do update set value = excluded.value"

-- ---------------------------------------------------------------------
-- Status

-- | What the status file was last written from. Nothing is kept, and
-- nothing is written, when no status file is configured.
data Status = Status
  { sPath :: !(Maybe FilePath)
  , sLast :: !(MVar Report)
  , sUnheard :: !(Maybe ByteString)
  -- ^ which recordings are waiting to be analysed, as the FROM and
  -- WHERE of a statement (`unheard`); none where nothing is analysed
  }

-- | Start from what the database remembers: when a whole pass last
-- finished is kept in `meta`, so a restart does not forget it.
newStatus :: Settings -> Db -> IO Status
newStatus s db = do
  before <- rows db "select value from meta where key = 'last_pass'"
  let finished = case before of
        [ [ Just v ] ] -> fst <$> B.readInteger v
        _ -> Nothing
  let waiting = const (unheard s) <$> extractorPath s
  (\held -> Status (statusFile s) held waiting) <$> newMVar (Report [] [] [] [] [] 0 finished 0)

-- | Change what is reported and write the file.
publish :: Status -> (Report -> Report) -> IO ()
publish st change = forM_ (sPath st) $ \path -> do
  t <- now
  r <- modifyMVar (sLast st) $ \old -> let new = (change old) { written = floor t } in pure (new, new)
  problem <- Report.write path r
  forM_ problem say

-- | How old the status file may get before it is written again with
-- nothing new to say, in seconds.
beatEvery :: Integer
beatEvery = 60

-- | Write the file again when it is getting old. A reader takes a file
-- much older than this to mean the catalog has stopped.
beat :: Status -> IO ()
beat st = forM_ (sPath st) $ \_ -> do
  t <- now
  r <- readMVar (sLast st)
  when (floor t - written r >= beatEvery) (publish st id)

paceChanged :: Status -> Mode -> IO ()
paceChanged st mode = publish st $ \r -> r { pace = case mode of Closed -> 0; Paced n -> n }

-- | Count the files at each stage and the wanted tracks in each state
-- again, and write the file.
recount :: Status -> Db -> IO ()
recount st db = forM_ (sPath st) $ \_ -> do
  byStage <- rows db "select stage, count(*) from files group by stage"
  byState <- rows db "select state, count(*) from wanted group by state"
  -- An analysis of an earlier version is counted apart, as "outdated":
  -- it is in use, and it is waiting to be done again.
  bySound <- rows db ("select case when state = 'analysed' and analysis < " <> int analysisVersion <> " then 'outdated' else state end, count(*) from sound group by 1")
  waiting <- maybe (pure []) (\from -> rows db ("select count(distinct t.audio_id) " <> from)) (sUnheard st)
  let pairs rs = [ (k, fromInteger n) | [ Just k, Just v ] <- rs, Just (n, _) <- [ B.readInteger v ] ]
      still = [ ("waiting", fromInteger n) | [ Just v ] <- waiting, Just (n, _) <- [ B.readInteger v ] ]
  byVerdict <- Verify.counts db
  -- One row of numbers, in the order of the names beside it.
  done <-
    rows
      db
      "select (select count(distinct t.audio_id) from tracks t join files f on f.path = t.path where f.stage = 'probed'),\
      \ (select count(*) from prints where state = 'printed'), (select count(*) from prints where state = 'failed'),\
      \ (select count(*) from asked where state = 'answered'),\
      \ (select count(*) from levels where state = 'measured'), (select count(*) from levels where state = 'failed'),\
      \ (select count(distinct mb_release_group) from tracks where mb_release_group is not null),\
      \ (select count(*) from albums), (select count(*) from albums where state = 'known'),\
      \ (select count(distinct mb_recording) from tracks where mb_recording is not null), (select count(*) from recordings),\
      \ (select count(*) from verdicts where verdict = 'suspect' and by_sound), (select count(*) from verdicts where verdict = 'suspect' and not by_sound),\
      \ (select count(*) from shelved where state = 'shelved'), (select count(*) from shelved where state = 'duplicate'),\
      \ (select count(*) from shelved where state = 'held'), (select count(*) from shelved where state = 'failed'),\
      \ (select count(*) from shelved where state = 'same_sound')"
  let worked = case done of
        [ r ] -> [ (name, fromInteger n) | (name, Just v) <- zip Report.jobs r, Just (n, _) <- [ B.readInteger v ] ]
        _ -> []
  publish st (\r -> r { files = pairs byStage, sound = pairs bySound <> still, wanted = pairs byState, checked = byVerdict, work = worked })

-- | A whole pass has finished. The time is written to the database as
-- well as to the file.
passDone :: Status -> Db -> IO ()
passDone st db = do
  t <- floor <$> now :: IO Integer
  exec db ("insert into meta (key, value) values ('last_pass', '" <> int t <> "') on conflict (key) do update set value = excluded.value")
  modifyMVar_ (sLast st) (\r -> pure r { lastPass = Just t })
  recount st db
  -- With no status file `recount` does nothing, which is right: the
  -- time is in the database either way.

-- ---------------------------------------------------------------------
-- Walk

walkAll :: Settings -> Pacer -> Db -> IO ()
walkAll s pacer db = do
  void (allowed pacer)
  exec db "update meta set value = (value::bigint + 1)::text where key = 'walk'"
  number <- rows db "select value from meta where key = 'walk'"
  let walkNo = case number of
        [ [ Just v ] ] -> v
        _ -> "0"
  exec db "create temporary table if not exists seen (path text primary key, root text, rel text, size bigint, mtime bigint, name_crc text)"
  forM_ (roots s) $ \root -> do
    there <- doesDirectoryExist root
    if not there
      then say ("walk: " <> root <> " is not there, so nothing under it is marked gone")
      else do
        let rootB = text root
        count <- newIORef (0 :: Int)
        began <- now
        let visit files = do
              exec db "truncate seen"
              copyIn
                db
                "seen (path, root, rel, size, mtime, name_crc)"
                [ [ Just (fPath f), Just rootB, Just (relativeTo rootB (fPath f)), Just (int (fSize f)), Just (int (fMtime f)), nameCrc (fPath f) ]
                | f <- files
                ]
              exec db $
                "insert into files (path, root, rel, size, mtime, name_crc, stage, seen_walk)\
                \ select path, root, rel, size, mtime, name_crc, 'found', "
                  <> walkNo
                  <> " from seen\
                     \ on conflict (path) do update set\
                     \ stage = case when files.size <> excluded.size or files.mtime <> excluded.mtime or files.stage = 'gone' then 'found' else files.stage end,\
                     \ size = excluded.size, mtime = excluded.mtime, name_crc = excluded.name_crc,\
                     \ root = excluded.root, rel = excluded.rel, seen_walk = excluded.seen_walk"
              modifyIORef' count (+ length files)
        -- The walk waits to be allowed before its first directory and
        -- on the purse between directories, like any other work.
        void (allowed pacer)
        (unreadable, misnamed) <- walk rootB (void (allowed pacer)) visit
        n <- readIORef count
        took <- subtract began <$> now
        say ("walk: " <> root <> ": " <> show n <> " audio files in " <> show (round took :: Int) <> " s")
        when (misnamed > 0) (say ("walk: " <> show misnamed <> " files under " <> root <> " have names that are not UTF-8 and are left out"))
        if unreadable > 0 || n == 0
          then say ("walk: " <> root <> (if n == 0 then " held no audio files" else " had " <> show unreadable <> " directories that could not be read") <> ", so nothing under it is marked gone")
          else do
            exec db "truncate seen"
            copyIn db "seen (path)" [ [ Just rootB ] ]
            exec db ("update files set stage = 'gone' where root = (select path from seen) and seen_walk < " <> walkNo <> " and stage <> 'gone'")

-- ---------------------------------------------------------------------
-- Probe

data Outcome = Read' !ByteString !Facts | Unread !ByteString !String

probeAll :: Settings -> Plan -> Pacer -> Status -> Db -> IO ()
probeAll s plan pacer board db = do
  exec db "create temporary table if not exists got (path text primary key, audio_id text, title text, artist text, album_artist text, album text, date text, original_date text, genre text, disc integer, track integer, duration_ms integer, codec text, sample_rate integer, bits integer, channels integer, bit_rate integer, mb_recording text, mb_track text, mb_release text, mb_release_group text, mb_artist text, mb_album_artist text, isrc text)"
  exec db "create temporary table if not exists got_tags (path text, key text, value text)"
  exec db "create temporary table if not exists got_failed (path text primary key, error text)"
  let tools = Tools (ffprobePath s) (ffmpegPath s)
      loop total = do
        -- How many files are read before any of them is written down.
        -- At a small share a file takes seconds, and the plan's batch
        -- would be most of an hour with nothing to show for it and
        -- that much to do again after a restart. So the batch is two
        -- files for each percent of the machine the catalog has, and
        -- never more than the plan's: ten files at 5 percent.
        percent <- allowed pacer
        let size' = max 4 (min (pBatch plan) (percent * 2))
        batch <- rows db ("select path, size from files where stage = 'found' order by path limit " <> int size')
        let todo = [ (p, maybe 0 (fromMaybe 0 . fmap fst . B.readInteger) size) | [ Just p, size ] <- batch ]
        if null todo
          then when (total > 0) (say ("probe: caught up, " <> show total <> " files read this pass"))
          else do
            let workers = crew percent (pCores plan) (pReaders plan)
            queue <- newMVar todo
            done <- newMVar []
            forConcurrently_ [ 1 .. workers ] (\_ -> worker tools pacer queue done)
            outcomes <- readMVar done
            store db outcomes
            recount board db
            let n = total + length outcomes
            when (n `div` 1000 /= total `div` 1000) (say ("probe: " <> show n <> " files read this pass"))
            loop n
  loop (0 :: Int)

worker :: Tools -> Pacer -> MVar [(ByteString, Integer)] -> MVar [Outcome] -> IO ()
worker tools pacer queue done = do
  next <- modifyMVar queue $ \case
    [] -> pure ([], Nothing)
    (x : rest) -> pure (rest, Just x)
  forM_ next $ \(path, size) -> do
    void (allowed pacer)
    began <- now
    result <- probe tools (untext path)
    took <- subtract began <$> now
    modifyMVar_ done (pure . (either (Unread path) (Read' path) result :))
    restFrom pacer took size
    worker tools pacer queue done

store :: Db -> [Outcome] -> IO ()
store db outcomes = do
  exec db "begin"
  exec db "truncate got, got_tags, got_failed"
  copyIn
    db
    "got (path, audio_id, title, artist, album_artist, album, date, original_date, genre, disc, track, duration_ms, codec, sample_rate, bits, channels, bit_rate, mb_recording, mb_track, mb_release, mb_release_group, mb_artist, mb_album_artist, isrc)"
    [ [ Just p, Just (audioId f), title f, artist f, albumArtist f, album f, date f, originalDate f, genre f, int <$> disc f, int <$> track f, int <$> durationMs f, codec f, int <$> sampleRate f, int <$> bits f, int <$> channels f, int <$> bitRate f, mbRecording f, mbTrack f, mbRelease f, mbReleaseGroup f, mbArtist f, mbAlbumArtist f, isrc f ]
    | Read' p f <- outcomes
    ]
  copyIn db "got_tags (path, key, value)" [ [ Just p, Just k, Just v ] | Read' p f <- outcomes, (k, v) <- tags f ]
  copyIn db "got_failed (path, error)" [ [ Just p, Just (text e) ] | Unread p e <- outcomes ]
  exec db "delete from tracks where path in (select path from got union all select path from got_failed)"
  exec db "delete from tags where path in (select path from got union all select path from got_failed)"
  exec db "insert into tracks select * from got"
  exec db "insert into tags (path, key, value) select path, key, value from got_tags on conflict do nothing"
  exec db "update files set stage = 'probed', error = null, probed_at = now() where path in (select path from got)"
  exec db "update files set stage = 'failed', error = got_failed.error, probed_at = now() from got_failed where files.path = got_failed.path"
  -- A wanted track has arrived when a file with its recording id or
  -- its ISRC is in the library.
  exec db "update wanted set state = 'arrived' where state in ('wanted', 'asked', 'failed') and exists (select 1 from got where (wanted.mb_recording is not null and got.mb_recording = wanted.mb_recording) or (wanted.isrc is not null and got.isrc = wanted.isrc))"
  exec db "commit"

-- ---------------------------------------------------------------------
-- Analyse

-- | The programs and the scratch directory, when an extractor is
-- configured and the scratch directory can be used. A scratch
-- directory that cannot be used is said in the journal, and nothing
-- is analysed; the rest of the catalog's work goes on.
analysisRig :: Settings -> IO (Maybe Rig)
analysisRig s = case extractorPath s of
  Nothing -> pure Nothing
  Just extractor -> do
    let rig = Rig (ffmpegPath s) extractor (scratch s)
    problem <- prepare rig
    case problem of
      Just why -> say ("analysis: " <> why <> ", so nothing is analysed") >> pure Nothing
      Nothing -> do
        say ("analysis: recordings of up to " <> show (analyseMaxMinutes s) <> " minutes are analysed by " <> extractor)
        pure (Just rig)

-- | The recordings waiting to be analysed, as the FROM and WHERE of a
-- statement: files that have been read, of a length worth analysing,
-- whose sound has no analysis of this version (Sound.analysisVersion)
-- and has not been tried in the last thirty days. So a recording
-- analysed before the analysis measured what it now measures is
-- waiting again.
unheard :: Settings -> ByteString
unheard s =
  "from tracks t join files f on f.path = t.path\
  \ where f.stage = 'probed' and t.duration_ms between 1000 and "
    <> int (analyseMaxMinutes s * 60000)
    <> " and not exists (select 1 from sound h where h.audio_id = t.audio_id and ((h.state = 'analysed' and h.analysis >= "
    <> int analysisVersion
    <> ") or coalesce(h.tried_at, case when h.state = 'failed' then h.analysed_at end) > now() - interval '30 days'))"

-- | Of those, the ones that have never been analysed at all, as a
-- further condition. They go first: a recording with no tempo and no
-- key is worth more than a second look at one that has them.
neverHeard :: ByteString
neverHeard = " and not exists (select 1 from sound h where h.audio_id = t.audio_id and h.state = 'analysed')"

data Heard = Heard !ByteString !(Either String (Traits, Loudness)) | Absent

-- | Analyse recordings until none is waiting, or until `due`.
analyseAll :: Plan -> Pacer -> Status -> Db -> Rig -> Maybe Double -> IO ()
analyseAll plan pacer board db rig due = do
  exec db "create temporary table if not exists heard (audio_id text primary key, state text, error text, bpm real, key text, scale text, camelot text, wheel smallint, minor boolean, key_strength real, loudness real, danceability real, dynamics real, timbre real[], lufs real, lra real, peak real, seconds real, lead real, tail real, loud_in real, loud_out real, profile real[], onset_rate real, brightness real, detail jsonb)"
  let finish total why = when (total > 0) (say ("analysis: " <> why <> ", " <> show total <> " recordings analysed since the last walk"))
      loop total = do
        t <- now
        if maybe False (t >=) due
          then finish total "the next walk is due"
          else do
            percent <- allowed pacer
            -- A recording takes long enough that a batch is two for
            -- each worker: a restart loses at most that.
            let workers = crew percent (pCores plan) (pReaders plan)
            -- Recordings never analysed first, and only when there are
            -- none of those the ones whose analysis is an older one.
            let asking more from = rows db ("select distinct on (t.audio_id) t.audio_id, t.path, f.size " <> from <> more <> " order by t.audio_id, t.path limit " <> int (workers * 2))
            fresh <- maybe (pure []) (asking neverHeard) (sUnheard board)
            batch <- if null fresh then maybe (pure []) (asking "") (sUnheard board) else pure fresh
            let todo = [ (a, p, maybe 0 (fromMaybe 0 . fmap fst . B.readInteger) size) | [ Just a, Just p, size ] <- batch ]
            if null todo
              then finish total "caught up"
              else do
                queue <- newMVar todo
                done <- newMVar []
                forConcurrently_ [ 1 .. workers ] (\n -> hearer rig pacer ("worker" <> show n) queue done)
                outcomes <- readMVar done
                let heard = [ (a, r) | Heard a r <- outcomes ]
                storeSound db heard
                recount board db
                let n = total + length heard
                when (n `div` 100 /= total `div` 100) (say ("analysis: " <> show n <> " recordings analysed since the last walk"))
                -- With every file of a batch away there is nothing to
                -- mark, and asking again would get the same batch.
                if null heard
                  then say "analysis: the files waiting are not there to read, so it rests until after the next walk"
                  else loop n
  loop (0 :: Int)

hearer :: Rig -> Pacer -> String -> MVar [(ByteString, ByteString, Integer)] -> MVar [Heard] -> IO ()
hearer rig pacer name queue done = do
  next <- modifyMVar queue $ \case
    [] -> pure ([], Nothing)
    (x : rest) -> pure (rest, Just x)
  forM_ next $ \(audio, path, size) -> do
    void (allowed pacer)
    there <- doesFileExist (untext path)
    if not there
      then modifyMVar_ done (pure . (Absent :))
      else do
        began <- now
        result <- analyse rig name (untext path)
        took <- subtract began <$> now
        modifyMVar_ done (pure . (Heard audio result :))
        restFrom pacer took size
    hearer rig pacer name queue done

-- | Keep what a batch found.
--
-- A recording that was analysed has every figure replaced. One that
-- could not be is marked failed, with the reason, unless it has an
-- analysis from before: then that analysis stays as it is, only the
-- time it was tried is kept, and `unheard` leaves it alone for thirty
-- days. A failed second look does not cost a recording the tempo and
-- key its first look found.
storeSound :: Db -> [(ByteString, Either String (Traits, Loudness))] -> IO ()
storeSound db heard = unless (null heard) $ do
  let real = fmap (\d -> B.pack (showFFloat (Just 4) d ""))
      row (audio, Left why) = [ Just audio, Just "failed", Just (text why) ] <> replicate 23 Nothing
      row (audio, Right (t, l)) =
        [ Just audio
        , Just "analysed"
        , Nothing
        , real (bpm t)
        , key t
        , scale t
        , camelot <$> wheel t
        , int . place <$> wheel t
        , (\w -> if minor w then "t" else "f") <$> wheel t
        , real (keyStrength t)
        , real (loudness t)
        , real (danceability t)
        , real (dynamics t)
        , if null (timbre t) then Nothing else Just (arrayLiteral (timbre t))
        , real (Just (lufs l))
        , real (Just (lra l))
        , real (peak l)
        , real (Just (seconds l))
        , real (Just (lead l))
        , real (Just (tail' l))
        , real (loudIn l)
        , real (loudOut l)
        , if null (profile l) then Nothing else Just (arrayLiteral (profile l))
        , real (onsetRate t)
        , real (brightness t)
        , Just (Json.render (detail t))
        ]
      measured = "bpm, key, scale, camelot, wheel, minor, key_strength, loudness, danceability, dynamics, timbre, lufs, lra, peak, seconds, lead, tail, loud_in, loud_out, profile, onset_rate, brightness, detail"
      replaced = B.intercalate ", " [ c <> " = excluded." <> c | c <- B.splitWith (== ',') (B.filter (/= ' ') measured) ]
  exec db "begin"
  exec db "truncate heard"
  copyIn db ("heard (audio_id, state, error, " <> measured <> ")") (map row heard)
  exec db
    ( "insert into sound (audio_id, state, error, " <> measured <> ", analysis, analysed_at, tried_at)\
      \ select audio_id, state, error, " <> measured <> ", " <> int analysisVersion <> ", now(), now() from heard where state = 'analysed'\
      \ on conflict (audio_id) do update set state = excluded.state, error = excluded.error, " <> replaced <> ",\
      \ analysis = excluded.analysis, analysed_at = excluded.analysed_at, tried_at = excluded.tried_at"
    )
  exec db
    "insert into sound (audio_id, state, error, analysed_at, tried_at)\
    \ select audio_id, state, error, now(), now() from heard where state = 'failed'\
    \ on conflict (audio_id) do update set tried_at = excluded.tried_at,\
    \ error = case when sound.state = 'analysed' then sound.error else excluded.error end,\
    \ analysed_at = case when sound.state = 'analysed' then sound.analysed_at else excluded.analysed_at end"
  exec db "commit"

-- | Analyse one file and say what was found. For trying the extractor
-- on a machine before the service is given it: nothing is written but
-- the scratch files, which are removed.
hear :: Settings -> FilePath -> IO ()
hear s file = case extractorPath s of
  Nothing -> hPutStrLn stderr "sound needs --extractor" >> exitFailure
  Just extractor -> do
    let rig = Rig (ffmpegPath s) extractor (scratch s)
    problem <- prepare rig
    forM_ problem (\why -> hPutStrLn stderr why >> exitFailure)
    result <- analyse rig "one" file
    case result of
      Left why -> hPutStrLn stderr ("not analysed: " <> why) >> exitFailure
      Right (traits, loudness) -> mapM_ say (Sound.describe traits loudness)

-- ---------------------------------------------------------------------
-- Fetch

-- | How many times a wanted track is handed to the fetch command
-- before it is marked failed.
fetchTries :: Int
fetchTries = 3

fetchAll :: Settings -> Pacer -> Db -> IO ()
fetchAll s pacer db = forM_ (fetchCommand s) $ \command -> do
  wanted <- rows db "select id, mb_recording, isrc, artist, title, album, source, source_ref from wanted where state = 'wanted' order by id limit 50"
  unless (null wanted) (say ("fetch: " <> show (length wanted) <> " wanted tracks go to " <> command))
  base <- getEnvironment
  outcomes <- forM wanted $ \case
    [ Just ident, recording, isrcOf, artistOf, titleOf, albumOf, source, ref ] -> do
      void (allowed pacer)
      let field name v = ("NIXTUNE_WANTED_" <> name, maybe "" untext v)
          extra =
            [ ("NIXTUNE_WANTED_ID", untext ident)
            , field "RECORDING" recording
            , field "ISRC" isrcOf
            , field "ARTIST" artistOf
            , field "TITLE" titleOf
            , field "ALBUM" albumOf
            , field "SOURCE" source
            , field "REF" ref
            , ("NIXTUNE_INTAKE", fromMaybe "" (intake s))
            ]
      r <- try (withCreateProcess (proc command []) { env = Just (extra <> base) } (\_ _ _ ph -> waitForProcess ph))
      pure $ case r of
        Right ExitSuccess -> [ Just ident, Just "t", Nothing ]
        Right (ExitFailure n) -> [ Just ident, Just "f", Just (text ("ended with " <> show n)) ]
        Left (e :: IOException) -> [ Just ident, Just "f", Just (text (show e)) ]
    _ -> pure []
  exec db "create temporary table if not exists fetched (id bigint primary key, ok boolean, note text)"
  exec db "truncate fetched"
  copyIn db "fetched (id, ok, note)" (filter (not . null) outcomes)
  exec db $
    "update wanted set tries = wanted.tries + 1, asked_at = now(), note = coalesce(fetched.note, wanted.note),\
    \ state = case when fetched.ok then 'asked' when wanted.tries + 1 >= "
      <> int fetchTries
      <> " then 'failed' else 'wanted' end\
         \ from fetched where wanted.id = fetched.id"

-- ---------------------------------------------------------------------
-- The other commands

-- | Counts, for a person: files by stage, and wanted tracks by state.
status :: Settings -> IO ()
status s = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  stages <- rows db "select stage, count(*) from files group by stage order by stage"
  forM_ stages $ \r -> say ("files " <> unwords [ untext v | Just v <- r ])
  ids <- rows db "select count(*), count(distinct audio_id), count(mb_recording) from tracks"
  forM_ ids $ \case
    [ Just a, Just b, Just c ] -> say ("tracks " <> untext a <> ", distinct audio ids " <> untext b <> ", with a MusicBrainz recording id " <> untext c)
    _ -> pure ()
  heard <- rows db ("select case when state = 'analysed' and analysis < " <> int analysisVersion <> " then 'outdated' else state end, count(*) from sound group by 1 order by 1")
  forM_ heard $ \r -> say ("sound " <> unwords [ untext v | Just v <- r ])
  recent <- rows db "select error from sound where state = 'failed' order by analysed_at desc limit 5"
  forM_ recent $ \r -> say ("sound failed lately: " <> unwords [ untext v | Just v <- r ])
  wants <- rows db "select state, count(*) from wanted group by state order by state"
  forM_ wants $ \r -> say ("wanted " <> unwords [ untext v | Just v <- r ])
  judged <- rows db "select verdict, count(*) from verdicts group by verdict order by verdict"
  forM_ judged $ \r -> say ("verdict " <> unwords [ untext v | Just v <- r ])
  -- How far each of the slower jobs has got, of the sounds there are.
  sounds <- rows db "select count(distinct audio_id) from tracks t join files f on f.path = t.path where f.stage = 'probed'"
  let ofAll = case sounds of
        [ [ Just n ] ] -> " of " <> untext n <> " sounds"
        _ -> ""
  forM_ [ ("fingerprinted", "prints", "printed"), ("asked of AcoustID", "asked", "answered"), ("levels measured", "levels", "measured") ] $ \(what, table, good) -> do
    r <- rows db ("select count(*) filter (where state = '" <> good <> "'), count(*) filter (where state = 'failed') from " <> table)
    forM_ r $ \case
      [ Just a, Just b ] -> say (what <> " " <> untext a <> ofAll <> ", failed " <> untext b)
      _ -> pure ()
  albums <- rows db "select (select count(distinct mb_release_group) from tracks where mb_release_group is not null), (select count(*) from albums), (select count(*) from albums where state = 'known')"
  forM_ albums $ \case
    [ Just a, Just b, Just c ] -> say ("albums in the tags " <> untext a <> ", asked of MusicBrainz " <> untext b <> ", known there " <> untext c)
    _ -> pure ()
  recordings <- rows db "select (select count(distinct mb_recording) from tracks where mb_recording is not null), (select count(*) from recordings)"
  forM_ recordings $ \case
    [ Just a, Just b ] -> say ("recordings in the tags " <> untext a <> ", asked of MusicBrainz " <> untext b)
    _ -> pure ()
  put <- rows db "select state, count(*) from shelved group by state order by state"
  forM_ put $ \r -> say ("new music " <> unwords [ untext v | Just v <- r ])
  Psql.close db

-- ---------------------------------------------------------------------
-- New music

-- | The three directories, when all are given.
places :: Settings -> Maybe Places
places s = Places <$> shelveQueue s <*> shelveRenamed s <*> shelveLibrary s

-- | A number no other program is likely to ask PostgreSQL to hold as
-- an advisory lock. The stage holds it while it works, so two
-- catalogs given the same directories do not both copy one file.
shelveLock :: ByteString
shelveLock = "8611122401"

-- | Put new music away (Shelve), record what became of each file, and
-- say what is new since the last pass.
--
-- A dry run is done once, on the first pass after the catalog starts.
-- It keeps nothing, so every later pass would fingerprint and ask
-- about the same files to say the same thing.
shelveAll :: Settings -> Pacer -> Db -> IORef Bool -> Maybe Ears -> IORef Bool -> IO ()
shelveAll s pacer db drySaid hearing started = forM_ (places s) $ \p -> do
  got <- rows db ("select pg_try_advisory_lock(" <> shelveLock <> ")")
  quiet <- readIORef drySaid
  if got /= [ [ Just "t" ] ]
    then say "shelve: another catalog is putting new music away just now, so this pass does not"
    else if quiet then void (rows db ("select pg_advisory_unlock(" <> shelveLock <> ")")) else do
      -- What was held on an earlier pass, and when. Forgotten on the
      -- first pass after a start, so a restart tries it all again.
      first <- readIORef started
      writeIORef started False
      before <- if first then pure [] else rows db "select path, floor(extract(epoch from at))::bigint, reason from shelved where state = 'held'"
      -- The renamed files already known to hold a sound the library
      -- has, so they are not read again.
      settled <- rows db "select path, shelved_as from shelved where state = 'same_sound' and shelved_as is not null"
      let tools = Tools (ffprobePath s) (ffmpegPath s)
          -- Where the library has a sound. An id is hex, and anything
          -- else is not asked about.
          hex v = not (B.null v) && B.all (\c -> isHexDigit c || c == '-') v
          soundAt facts pcm = do
            same <-
              if hex (audioId facts)
                then rows db ("select f.path from tracks t join files f on f.path = t.path where t.audio_id = '" <> audioId facts <> "' and f.stage = 'probed' order by f.path limit 1")
                else pure []
            case (same, pcm, mbRecording facts) of
              ([ [ Just path ] ], _, _) -> pure (Just (untext path, False))
              -- The library's FLACs of the same recording, each asked
              -- what its decoded audio is. A handful of small reads.
              (_, Just key, Just recording) | hex recording -> do
                others <- rows db ("select f.path from tracks t join files f on f.path = t.path where t.mb_recording = '" <> recording <> "' and t.codec = 'flac' and f.stage = 'probed' order by f.path limit 40")
                matching <- forM [ untext path | [ Just path ] <- others ] (\path -> (\k -> [ path | k == Just key ]) <$> Flac.pcmKey path)
                pure (case concat matching of
                  path : _ -> Just (path, True)
                  [] -> Nothing)
              _ -> pure Nothing
          does =
            Does
              { dPause = void (allowed pacer)
              , dSay = if quiet then const (pure ()) else say
              , dProbe = probe tools
              , dDry = dryRun s
              , dSettle = fromIntegral (settleSeconds s)
              , dRemove = removeRenamed s
              , dSameSound = if byChecksumOnly s then Nothing else Just soundAt
              , dAlready = M.fromList [ (untext path, untext there) | [ Just path, Just there ] <- settled ]
              , dBudget = 600
              , dIdentify = placeFolder <$> hearing
              , dRetag = retag (ffmpegPath s)
              , dCheck = checkFile <$> hearing
              , dHeld = M.fromList [ (untext path, (maybe 0 fst (B.readInteger at), untext why)) | [ Just path, Just at, Just why ] <- before ]
              }
      done <- shelve does p
      void (rows db ("select pg_advisory_unlock(" <> shelveLock <> ")"))
      case done of
        Left why -> say ("shelve: nothing was done: " <> why)
        Right (t, notes) -> do
          news <- if dryRun s then pure notes else recordShelved db notes
          let line n = case nFate n of
                Shelved -> "shelve: [COPY] " <> nPath n <> " -> " <> fromMaybe "" (nAs n)
                Duplicate -> "shelve: [SKIP DUP] " <> nPath n <> ": " <> nReason n
                SameSound -> "shelve: [SAME SOUND] " <> nPath n <> ": " <> nReason n
                Held -> "shelve: " <> (if queued n then "left in the queue: " else "HELD in the renamed directory, not copied: ") <> nPath n <> ": " <> nReason n
                Failed -> "shelve: FAILED " <> nPath n <> ": " <> nReason n
              queued n = text (pQueue p <> "/") `B.isPrefixOf` text (nPath n)
              most = 25
          -- Each kind of outcome has its own allowance, so 192 files
          -- left in the queue do not push everything else off the page.
          let shown = concat [ take most [ n | n <- news, nFate n == fate ] | fate <- [ Failed, Shelved, SameSound, Duplicate, Held ] ]
          unless quiet $ do
            mapM_ (say . line) shown
            when (length news > length shown) (say ("shelve: and " <> show (length news - length shown) <> " more; `nixtune-catalog shelved` lists what was not put away"))
          when (dryRun s) (writeIORef drySaid True)
          when (tTaken t + tCopied t + tFailed t + tRemoved t + tLater t > 0 || not (null news) || (dryRun s && not quiet)) $
            say
              ( "shelve: "
                  <> (if dryRun s then "DRY RUN, nothing was written. Would have taken in " else "took in ")
                  <> show (tTaken t)
                  <> " from the queue ("
                  <> show (tRetagged t)
                  <> " with tags written from what their sound is) and copied "
                  <> show (tCopied t)
                  <> " into the library; "
                  <> show (tDuplicate t)
                  <> " duplicates, "
                  <> show (tSameSound t)
                  <> " not copied because the library has the same sound under other bytes, "
                  <> show (tHeld t)
                  <> " left in the queue, "
                  <> show (tDoubted t)
                  <> " held in the renamed directory because their sound is not what their tags say, "
                  <> show (tFailed t)
                  <> " failed, "
                  <> show (tThere t)
                  <> " already in the library, "
                  <> show (tPassed t)
                  <> " under names that are not taken, "
                  <> show (tSettling t)
                  <> " changed too lately to touch"
                  <> (if tLater t > 0 then ", " <> show (tLater t) <> " that could not be asked about and wait for the next pass" else "")
                  <> (if tWaiting t > 0 then ", " <> show (tWaiting t) <> " in the renamed directory still waiting for a checksum (ten minutes of reading a pass)" else "")
                  <> (if removeRenamed s then "; " <> show (tRemoved t) <> (if dryRun s then " would be compared with the library and removed from the renamed directory if the same" else " removed from the renamed directory, the library holding the same bytes") else "")
              )

-- | Keep what became of each file, and give back the notes that say
-- something the table did not already say. A file that was held or
-- failed and is not any more has its row taken out.
recordShelved :: Db -> [Note] -> IO [Note]
recordShelved db notes = do
  exec db "create temporary table if not exists shelving (path text primary key, came_from text, state text, reason text, shelved_as text, crc text)"
  exec db "truncate shelving"
  let byPath = [ (text (nPath n), n) | n <- notes ]
  copyIn
    db
    "shelving (path, came_from, state, reason, shelved_as, crc)"
    [ [ Just path, text <$> nCameFrom n, Just (text (fateWord (nFate n))), Just (text (nReason n)), text <$> nAs n, text <$> nCrc n ]
    | (path, n) <- byPath
    ]
  new <- rows db "select n.path from shelving n left join shelved s on s.path = n.path where s.path is null or s.state <> n.state or s.reason <> n.reason"
  exec db
    "insert into shelved (path, came_from, state, reason, shelved_as, crc) select path, came_from, state, reason, shelved_as, crc from shelving\
    \ on conflict (path) do update set came_from = coalesce(excluded.came_from, shelved.came_from), state = excluded.state,\
    \ reason = excluded.reason, shelved_as = excluded.shelved_as, crc = excluded.crc, at = now()\
    \ where shelved.state <> excluded.state or shelved.reason <> excluded.reason"
  exec db "delete from shelved s where s.state in ('held', 'failed') and not exists (select 1 from shelving n where n.path = s.path)"
  let fresh = [ p | [ Just p ] <- new ]
  pure [ n | (path, n) <- byPath, path `elem` fresh ]

-- | List the new files that were not put into the library, and why.
shelved :: Settings -> IO ()
shelved s = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  counts <- rows db "select state, count(*) from shelved group by state order by state"
  when (null counts) (say "nothing has been put away or left out yet")
  forM_ counts $ \r -> say (unwords [ untext v | Just v <- r ])
  listed' <- rows db ("select state, path, reason, to_char(at, 'YYYY-MM-DD HH24:MI') from shelved where state <> 'shelved' order by state desc, at desc limit " <> int (listed s))
  forM_ listed' $ \case
    [ Just state, Just path, Just reason, Just at ] -> say (untext at <> "  " <> untext state <> "  " <> untext path <> "\n    " <> untext reason)
    _ -> pure ()
  Psql.close db

-- | Name every file in the catalog from its tags, the way new music is
-- named (Name), and count how many are called exactly that in the
-- library now. Nothing is written or renamed. It is how the naming can
-- be checked against a library Picard and music.sh named.
names :: Settings -> IO ()
names s = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  all' <-
    rows
      db
      "select f.rel, t.album_artist, t.artist, t.album, t.title, t.date, t.mb_recording, t.track, t.disc,\
      \ (select g.value from tags g where g.path = t.path and g.key in ('totaldiscs', 'disctotal') order by g.key desc limit 1),\
      \ (select g.value from tags g where g.path = t.path and g.key in ('disc', 'discnumber') order by g.key limit 1),\
      \ coalesce(t.codec, '?') || ' ' || coalesce(t.bits::text, '?') || ' bit ' || coalesce(t.sample_rate::text, '?') || ' Hz'\
      \ from tracks t join files f on f.path = t.path where f.stage = 'probed' order by f.rel"
  let number v = v >>= \b -> case reads (B.unpack b) of
        [ (n, "") ] -> Just (n :: Int)
        _ -> Nothing
      utf v = v >>= either (const Nothing) Just . decodeUtf8'
      fits =
        [ (rel', fit tagged rel', maybe "?" untext format')
        | [ Just rel, albumArtist', artist', album', title', date', recording, track', disc', total, discTag, format' ] <- all'
        , Right rel' <- [ decodeUtf8' rel ]
        , let tagged =
                Tagged
                  { tAlbumArtist = utf albumArtist'
                  , tArtist = utf artist'
                  , tAlbum = utf album'
                  , tTitle = utf title'
                  , tDate = utf date'
                  , tRecording = utf recording
                  , tTrack = number track'
                  , tDisc = number disc'
                  , tTotalDiscs = totalDiscsFrom total discTag
                  , tExt = T.takeWhileEnd (/= '.') rel'
                  }
        ]
      count p = length (filter (\(_, f, _) -> p f) fits)
      formats rows' = M.toList (M.fromListWith (+) [ (f, 1 :: Int) | f <- rows' ])
      other = \case
        OtherFolder e -> Just e
        OtherName e -> Just e
        _ -> Nothing
  say (show (length fits) <> " files in the catalog")
  say (show (count (== Same)) <> " are called exactly what their tags would call them now")
  say (show (count (\case OtherFolder _ -> True; _ -> False)) <> " would be in another folder")
  say (show (count (\case OtherName _ -> True; _ -> False)) <> " would be in the same folder under another name")
  say (show (count (\case Unnamed _ -> True; _ -> False)) <> " could not be named from their tags")
  say (show (count (== NotShelved)) <> " have names that do not end in _~ and a checksum, so music.sh did not put them there")
  -- The folders that differ only by a mark in square brackets, by
  -- mark, with the formats of the files in them, so what earns a folder
  -- its mark can be read off.
  let marks = M.toList (M.fromListWith (<>) [ (m, [ format' ]) | (rel, f, format') <- fits, Just e <- [ other f ], Just m <- [ marked rel e ] ])
  forM_ marks $ \(m, formats') -> do
    say (show (length formats') <> " are in the folder their tags give with [" <> T.unpack m <> "] after it. Their formats:")
    forM_ (formats formats') (\(f, n) -> say ("    " <> show n <> "  " <> f))
  unless (null marks) $ do
    say "and the formats of the files that are called exactly what their tags give:"
    forM_ (formats [ format' | (_, Same, format') <- fits ]) (\(f, n) -> say ("    " <> show n <> "  " <> f))
  let differing = [ (rel, e) | (rel, f, _) <- fits, Just e <- [ other f ], marked rel e == Nothing ]
  say (show (length differing) <> " differ in some other way")
  unless (null differing) (say ("the first " <> show (min (listed s) (length differing)) <> " of those, each as it is and then as its tags give it, without the checksum:"))
  forM_ (take (listed s) differing) $ \(rel, e) -> say ("  is    " <> T.unpack rel <> "\n  tags  " <> T.unpack e)
  Psql.close db

-- | Every file the catalog has read, as its root, its path under it
-- and the tags a name is made from.
taggedFiles :: Db -> IO [(ByteString, T.Text, Tagged)]
taggedFiles db = do
  all' <-
    rows
      db
      "select f.root, f.rel, t.album_artist, t.artist, t.album, t.title, t.date, t.mb_recording, t.track, t.disc,\
      \ (select g.value from tags g where g.path = t.path and g.key in ('totaldiscs', 'disctotal') order by g.key desc limit 1),\
      \ (select g.value from tags g where g.path = t.path and g.key in ('disc', 'discnumber') order by g.key limit 1)\
      \ from tracks t join files f on f.path = t.path where f.stage = 'probed' order by f.rel"
  let number v = v >>= \b -> case reads (B.unpack b) of
        [ (n, "") ] -> Just (n :: Int)
        _ -> Nothing
      utf v = v >>= either (const Nothing) Just . decodeUtf8'
  pure
    [ ( root
      , rel'
      , Tagged
          { tAlbumArtist = utf albumArtist'
          , tArtist = utf artist'
          , tAlbum = utf album'
          , tTitle = utf title'
          , tDate = utf date'
          , tRecording = utf recording
          , tTrack = number track'
          , tDisc = number disc'
          , tTotalDiscs = totalDiscsFrom total discTag
          , tExt = T.takeWhileEnd (/= '.') rel'
          }
      )
    | [ Just root, Just rel, albumArtist', artist', album', title', date', recording, track', disc', total, discTag ] <- all'
    , Right rel' <- [ decodeUtf8' rel ]
    ]

-- | Hold the lock the putting away of new music holds, so the service
-- does not copy into a folder while it is being renamed, and refuse
-- while music.sh's own lock is there. The answer is why not.
aloneIn :: Db -> FilePath -> IO (Maybe String)
aloneIn db root = do
  got <- rows db ("select pg_try_advisory_lock(" <> shelveLock <> ")")
  locked <- doesFileExist (root <> "/.dedupe.lock")
  pure $
    if got /= [ [ Just "t" ] ]
      then Just "the catalog is putting new music away just now; try again in a few minutes"
      else if locked then Just ("music.sh's lock, " <> root <> "/.dedupe.lock, is there") else Nothing

-- | Say which files are not in the folder their tags give, and with
-- --apply rename them there (Tidy).
tidy :: Settings -> IO ()
tidy s = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  files' <- taggedFiles db
  let roots' = M.toList (M.fromListWith (flip (<>)) [ (root, [ (rel, t) ]) | (root, rel, t) <- files' ])
  when (null roots') (say "the catalog has no files")
  forM_ roots' $ \(rootB, under) -> do
    let root = untext rootB
        (moves, refused) = Tidy.plan (everything s) (T.pack <$> stripMark s) under
        whole m = Move (T.pack root <> "/" <> mFrom m) (T.pack root <> "/" <> mTo m)
        folders = length (M.toList (M.fromListWith (\_ a -> a) [ (T.dropWhileEnd (/= '/') (mFrom m), ()) | m <- moves ]))
        logPath = fromMaybe (root <> "/.tidy_log") (logFile s)
    say (root <> ": " <> show (length under) <> " files in the catalog")
    say (show (length moves) <> " to move, out of " <> show folders <> " folders" <> (if everything s then "" else " (only folders with a mark in square brackets after the name their tags give; --all takes every file that is not where its tags put it)"))
    say (show (length refused) <> " left where they are because the move is not safe")
    forM_ (take (listed s) refused) $ \(rel, why) -> say ("  left  " <> T.unpack rel <> "\n        " <> why)
    unless (applyIt s) $ do
      say ("the first " <> show (min (listed s) (length moves)) <> " moves:")
      forM_ (take (listed s) moves) $ \m -> say ("  from  " <> T.unpack (mFrom m) <> "\n  to    " <> T.unpack (mTo m))
    forM_ (playlistDir s) $ \dir -> do
      lists <- Tidy.playlists False dir moves
      say (show (length lists) <> " playlists in " <> dir <> " have lines that " <> (if applyIt s then "are rewritten" else "would be rewritten") <> ":")
      forM_ lists $ \(name, n) -> say ("  " <> show n <> " lines  " <> name)
    if not (applyIt s)
      then say "NOTHING WAS CHANGED. Run it again with --apply to make the moves."
      else do
        busy <- aloneIn db root
        writable <- try (B.writeFile (root <> "/.nixtune-tidy-writable") "" >> removeFile (root <> "/.nixtune-tidy-writable"))
        case (busy, writable) of
          (Just why, _) -> say ("NOTHING WAS CHANGED: " <> why)
          (_, Left (e :: IOException)) -> say ("NOTHING WAS CHANGED: this account cannot write in " <> root <> ": " <> show e)
          (Nothing, Right ()) -> do
            (done, failed) <- withFile logPath AppendMode (\h -> B.hPutStr h (text ("root=" <> root <> "\n")) >> Tidy.apply (Just h) (map whole moves))
            say (show done <> " files moved. Every move is in " <> logPath)
            say (show (length failed) <> " were not moved")
            let already = length [ () | (_, why) <- failed, why == "it is already at its new place" ]
            when (already > 0) (say ("  " <> show already <> " of them are already at their new place: an earlier run moved them and the catalog has not read the library again since"))
            forM_ (take (listed s) [ f | f@(_, why) <- failed, why /= "it is already at its new place" ]) $ \(m, why) -> say ("  " <> T.unpack (mFrom m) <> "\n        " <> why)
            forM_ (playlistDir s) (\dir -> void (Tidy.playlists True dir [ m | m <- moves, whole m `notElem` map fst failed ]))
            say ("to put everything back: nixtune-catalog untidy --log " <> logPath <> " --apply")
            say "the catalog finds the files under their new names on its next walk and reads them again; what it knows of their sound is kept"
  Psql.close db

-- | Put back what a tidy moved, from its log.
untidy :: Settings -> IO ()
untidy s = forM_ (logFile s) $ \path -> do
  logged <- Tidy.readLog path
  case logged of
    Left e -> say ("the log could not be read: " <> e)
    Right moves -> do
      say (show (length moves) <> " moves in " <> path)
      if not (applyIt s)
        then say "NOTHING WAS CHANGED. Run it again with --apply to put back every file that is at its new place and not at its old one."
        else do
          (done, failed) <- Tidy.undo moves
          say (show done <> " files put back")
          say (show (length failed) <> " could not be put back")
          forM_ (take (listed s) failed) $ \(m, why) -> say ("  " <> T.unpack (mFrom m) <> "\n        " <> why)
          forM_ (playlistDir s) $ \dir -> do
            -- A playlist names a file by its path under the library's
            -- root, and the log holds whole paths and names the root.
            roots' <- Tidy.logRoots path
            let back = [ Move (mTo m) (mFrom m) | Just m <- map (Tidy.under roots') moves ]
            lists <- Tidy.playlists True dir back
            say (show (length lists) <> " playlists rewritten")

-- | Rewrite saved playlists for the moves in a tidy's log. For a
-- directory of playlists that was not at hand when the tidy ran.
relist :: Settings -> IO ()
relist s = forM_ ((,) <$> logFile s <*> playlistDir s) $ \(path, dir) -> do
  logged <- Tidy.readLog path
  roots' <- Tidy.logRoots path
  case logged of
    Left e -> say ("the log could not be read: " <> e)
    Right moves -> do
      lists <- Tidy.playlists (applyIt s) dir [ m | Just m <- map (Tidy.under roots') moves ]
      say (show (length lists) <> " playlists in " <> dir <> " have lines that " <> (if applyIt s then "were rewritten; each is kept as it was beside it, ending .before-tidy" else "would be rewritten") <> ":")
      forM_ lists $ \(name, n) -> say ("  " <> show n <> " lines  " <> name)
      unless (applyIt s) (say "NOTHING WAS CHANGED. Run it again with --apply.")

-- | Add one wanted track.
want :: Settings -> Wish -> IO ()
want s w = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  exec db "create temporary table wish (mb_recording text, isrc text, artist text, title text, album text, source text, source_ref text, note text)"
  copyIn
    db
    "wish (mb_recording, isrc, artist, title, album, source, source_ref, note)"
    [ [ text <$> wRecording w, text <$> wIsrc w, text <$> wArtist w, text <$> wTitle w, text <$> wAlbum w, Just (text (fromMaybe "hand" (wSource w))), Just (text (fromMaybe "" (wRef w))), text <$> wNote w ] ]
  exec db "insert into wanted (mb_recording, isrc, artist, title, album, source, source_ref, note) select * from wish on conflict do nothing"
  say "wanted: added"
  Psql.close db