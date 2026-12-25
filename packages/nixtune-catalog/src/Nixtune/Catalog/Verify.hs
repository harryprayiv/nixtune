-- | The verification stage: is each file the recording its tags say?
--
-- Verdict says what the question is and how the evidence is weighed.
-- This module gathers the evidence and keeps it, in four parts that
-- each keep their place in the database like every other stage.
--
--   PRINT   Every sound is fingerprinted once (Print), from whichever
--           file of it is first by path. This is work for a processor
--           and is done at the catalog's pace, before the analysis in
--           the time between two walks, because it is a second or two
--           a recording where the analysis is most of a minute.
--
--   ASK     MusicBrainz is asked about every recording id in the tags,
--           fifty at a time through its search and then one at a time
--           for the ids the search did not know, which are the merged
--           and the deleted. AcoustID is asked about every fingerprint
--           (Ask). This is waiting
--           and no work: each service is asked no faster than it allows
--           (`recordingEvery`, `soundEvery`), whatever the pace is. So
--           it runs the whole time the service does, beside the walk,
--           the print and the analysis, each service from a thread and
--           a connection to the database of its own. It rests when the
--           catalog is outside its hours.
--
--   TWINS   Sounds tagged as one recording are compared with each
--           other, each pair once.
--
--   JUDGE   Every file's evidence is read back and weighed, and the
--           verdict written down with its reasons. This is done again
--           on every pass, from the tables, so a verdict is never older
--           than the evidence and a change in how evidence is weighed
--           reaches every file on the next pass with nothing asked
--           again.
--
-- MusicBrainz gives no answer to a good share of questions whatever
-- the hour: it says it is busy, or closes the connection. Such a
-- question is asked again after two seconds, then four, up to five
-- times (Ask.busyWaits), before it counts as a failure.
--
-- A service that fails is asked again later: a recording or a sound
-- whose question failed is tried again after a day. Five failures in a
-- row and that service is left alone until the next round of asking,
-- which is as long as the time between two walks, with the reason in
-- the journal once.
--
-- THE KEY. AcoustID wants an application key, which is free and is
-- registered at acoustid.org. The catalog reads it from a file, hands
-- it to curl on standard input, and never writes it to the journal,
-- the database or a command line.
module Nixtune.Catalog.Verify
  ( Bench (..)
  , Hands (..)
  , bench
  , keyOk
  , printAll
  , levelAll
  , copiesLike
  , keysLike
  , askAll
  , judgeAll
  , counts
  , check
  , suspects
  , albumsLike
  , albumOf
  , ordinal
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_, forConcurrently_)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Nixtune.Catalog.Api (pairsWhere, placeSql)
import Nixtune.Catalog.Ask (Album (..), Curl (..), Match (..), Named (..), Pressing (..), Recording (..), again, agent, askAlbum, askRecording, askRecordingAgain, askRecordings, askSound, busyWaits, recordingUrl, shaped)
import Nixtune.Catalog.Json qualified as Json
import Nixtune.Catalog.Levels (Levels)
import Nixtune.Catalog.Levels qualified as Levels
import Nixtune.Catalog.Machine (Plan (..))
import Nixtune.Catalog.Pace (crew)
import Nixtune.Catalog.Print (Print (..), different, likeness, same, signed, unsigned)
import Nixtune.Catalog.Print qualified as Print
import Nixtune.Catalog.Probe (Facts (..), Tools (..), probe)
import Nixtune.Catalog.Probe qualified as Probe
import Nixtune.Catalog.Psql (Db, copyIn, exec, rows)
import Nixtune.Catalog.Psql qualified as Psql
import Nixtune.Catalog.Schema (schema)
import Nixtune.Catalog.Settings (Settings (..))
import Nixtune.Catalog.Sound (Said (..), camelot, chordsSaid, chosenKey, edmaFirst, keysSaid, wheelOf)
import Nixtune.Catalog.Verdict (Evidence (..), Recorded (..), Sounded (..), Verdict (..), bySound, clock, judge, sameTitle, strong, word)
import Numeric (showFFloat)
import System.Directory (doesFileExist)
import Text.Read (readMaybe)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | What the stage has to work with, from the settings.
data Bench = Bench
  { bFpcalc :: !(Maybe FilePath)
  , bCurl :: !Curl
  , bMusicBrainz :: !Bool
  -- ^ a contact was given, so MusicBrainz is asked
  , bKey :: !(Maybe ByteString)
  -- ^ the AcoustID key, so AcoustID is asked
  , bUser :: !(Maybe ByteString)
  -- ^ the key of the person asking, which AcoustID wants with every
  -- lookup from 1 January 2027
  }

-- | The catalog's pacing, as the stage needs it. Catalog owns the pace
-- and hands these over.
data Hands = Hands
  { hAllowed :: !(IO Int)
  -- ^ wait until work is allowed, and say at what percent
  , hRested :: !(Double -> Integer -> IO ())
  -- ^ rest after reading so many bytes in so long
  , hOpen :: !(IO Bool)
  -- ^ whether the catalog may work at all just now
  , hSay :: !(String -> IO ())
  }

now :: IO Double
now = realToFrac <$> getPOSIXTime

text :: String -> ByteString
text = encodeUtf8 . T.pack

untext :: ByteString -> String
untext = either (const "") T.unpack . decodeUtf8'

int :: Integral a => a -> ByteString
int = B.pack . show . toInteger

whole :: Maybe ByteString -> Maybe Int
whole v = v >>= B.readInt >>= \(n, rest) -> if B.null rest then Just n else Nothing

lower :: ByteString -> ByteString
lower = B.map toLower

-- | An AcoustID key is letters and digits. Anything else in the file is
-- not sent.
keyOk :: ByteString -> Bool
keyOk k = not (B.null k) && B.length k <= 64 && B.all isAlphaNum k

-- | What the settings give the stage, and what to say about it in the
-- journal. Nothing when no part of the stage is configured.
bench :: Settings -> IO (Maybe Bench, [String])
bench s = do
  (key, keySaid) <- case acoustidKeyFile s of
    Nothing -> pure (Nothing, [ "verify: no AcoustID key file is set, so AcoustID is not asked what a sound is" ])
    Just path -> do
      r <- try (B.readFile path)
      pure $ case r of
        Left (e :: IOException) -> (Nothing, [ "verify: the AcoustID key file cannot be read, so AcoustID is not asked: " <> show e ])
        Right bytes ->
          let k = B.filter (not . isSpace) bytes
           in if keyOk k
                then (Just k, [ "verify: AcoustID is asked what each sound is" ])
                else (Nothing, [ "verify: the AcoustID key file does not hold a key (letters and digits, up to 64), so AcoustID is not asked" ])
  (user, userSaid) <- case acoustidUserKeyFile s of
    Nothing -> pure (Nothing, [ "verify: no AcoustID user key file is set. AcoustID says it refuses lookups without one from 1 January 2027" | key /= Nothing ])
    Just path -> do
      r <- try (B.readFile path)
      pure $ case r of
        Left (e :: IOException) -> (Nothing, [ "verify: the AcoustID user key file cannot be read, so lookups go without it: " <> show e ])
        Right bytes ->
          let k = B.filter (not . isSpace) bytes
           in if keyOk k
                then (Just k, [ "verify: AcoustID lookups carry the user key" ])
                else (Nothing, [ "verify: the AcoustID user key file does not hold a key (letters and digits, up to 64), so lookups go without it" ])
  let told = fromMaybe "no contact given" (contact s)
      b = Bench (fpcalcPath s) (Curl (curlPath s) (agent told)) (contact s /= Nothing) key user
      printSaid = case fpcalcPath s of
        Just p -> [ "verify: every sound is fingerprinted by " <> p ]
        Nothing -> [ "verify: no fpcalc is set, so nothing is fingerprinted and no sound is compared" ]
      brainzSaid =
        if bMusicBrainz b
          then [ "verify: MusicBrainz is asked about each recording id in the tags" ]
          else [ "verify: no contact is set, so MusicBrainz is not asked about recordings" ]
  pure $
    if fpcalcPath s == Nothing && contact s == Nothing
      then (Nothing, [])
      else (Just b, printSaid <> brainzSaid <> keySaid <> userSaid)

-- ---------------------------------------------------------------------
-- Print

data Taken = Taken !ByteString !(Either String Print) | Away

-- | Fingerprint sounds until none is waiting, or until `due`.
printAll :: Hands -> Plan -> Db -> FilePath -> Maybe Double -> IO ()
printAll hands plan db fpcalc due = do
  exec db "create temporary table if not exists printed (audio_id text primary key, state text, error text, seconds integer, compact text, frames integer[])"
  let finish total why = when (total > 0) (hSay hands ("verify: " <> why <> ", " <> show total <> " sounds fingerprinted since the last walk"))
      loop total = do
        t <- now
        if maybe False (t >=) due
          then finish total "the next walk is due"
          else do
            percent <- hAllowed hands
            let workers = crew percent (pCores plan) (pReaders plan)
            batch <-
              rows db $
                "select distinct on (t.audio_id) t.audio_id, t.path, f.size from tracks t join files f on f.path = t.path\
                \ where f.stage = 'probed' and not exists (select 1 from prints p where p.audio_id = t.audio_id\
                \ and (p.state = 'printed' or p.printed_at > now() - interval '30 days'))\
                \ order by t.audio_id, t.path limit "
                  <> int (workers * 8)
            let todo = [ (a, p, maybe 0 (fromMaybe 0 . fmap fst . B.readInteger) size) | [ Just a, Just p, size ] <- batch ]
            if null todo
              then finish total "every sound has a fingerprint"
              else do
                queue <- newMVar todo
                done <- newMVar []
                forConcurrently_ [ 1 .. workers ] (\_ -> printer hands fpcalc queue done)
                outcomes <- readMVar done
                let taken = [ (a, r) | Taken a r <- outcomes ]
                storePrints db taken
                let n = total + length taken
                when (n `div` 1000 /= total `div` 1000) (hSay hands ("verify: " <> show n <> " sounds fingerprinted since the last walk"))
                if null taken
                  then hSay hands "verify: the files waiting for a fingerprint are not there to read, so it rests until after the next walk"
                  else loop n
  loop (0 :: Int)

printer :: Hands -> FilePath -> MVar [(ByteString, ByteString, Integer)] -> MVar [Taken] -> IO ()
printer hands fpcalc queue done = do
  next <- modifyMVar queue $ \case
    [] -> pure ([], Nothing)
    (x : rest) -> pure (rest, Just x)
  forM_ next $ \(audio, path, size) -> do
    _ <- hAllowed hands
    there <- doesFileExist (untext path)
    if not there
      then modifyMVar_ done (pure . (Away :))
      else do
        began <- now
        result <- Print.take' fpcalc (untext path)
        took <- subtract began <$> now
        modifyMVar_ done (pure . (Taken audio result :))
        -- fpcalc reads two minutes of the file, twice. Eight megabytes
        -- is two minutes of most lossless music.
        hRested hands took (min size 8000000)
    printer hands fpcalc queue done

storePrints :: Db -> [(ByteString, Either String Print)] -> IO ()
storePrints db taken = unless (null taken) $ do
  let row (audio, Left why) = [ Just audio, Just "failed", Just (text why), Nothing, Nothing, Nothing ]
      row (audio, Right p) = [ Just audio, Just "printed", Nothing, Just (int (seconds p)), Just (compact p), Just (frameLiteral (frames p)) ]
  exec db "begin"
  exec db "truncate printed"
  copyIn db "printed (audio_id, state, error, seconds, compact, frames)" (map row taken)
  exec db
    "insert into prints (audio_id, state, error, seconds, compact, frames, printed_at)\
    \ select audio_id, state, error, seconds, compact, frames, now() from printed\
    \ on conflict (audio_id) do update set state = excluded.state, error = excluded.error, seconds = excluded.seconds,\
    \ compact = excluded.compact, frames = excluded.frames, printed_at = excluded.printed_at"
  exec db "commit"

-- ---------------------------------------------------------------------
-- Levels

-- | Measure the level over the noise floor (Levels) of every sound
-- that has not been measured, until none is waiting or until `due`.
--
-- EVERY SOUND, the whole library. A first version read only the
-- sounds that have a copy, to spare the library a pass, and the owner
-- said plainly that he wants the pass: the figures are wanted for
-- every file, and more of them (2026-12-18).
-- The sounds that have a copy go first (`twins`, at or over
-- Print.same), because those are the ones something is being chosen
-- between today. Then the rest, in the order of their ids.
-- It is a whole decode of each file, so it takes the stage's pace like
-- fingerprinting does, and the journal says how far it has got.
levelAll :: Hands -> Plan -> Db -> FilePath -> Maybe Double -> IO ()
levelAll hands plan db ffmpeg due = do
  exec db "create temporary table if not exists levelled (audio_id text primary key, state text, error text, rms real, noise real, peak real, rms_peak real, rms_trough real, flat real, peak_count real, entropy real, dc_offset real, bits text)"
  let finish total why = when (total > 0) (hSay hands ("verify: " <> why <> ", " <> show total <> " sounds measured for level and noise since the last walk"))
      loop total = do
        t <- now
        if maybe False (t >=) due
          then finish total "the next walk is due"
          else do
            percent <- hAllowed hands
            let workers = crew percent (pCores plan) (pReaders plan)
            batch <-
              rows db $
                "select x.audio_id, x.path, x.size from (\
                \ select distinct on (t.audio_id) t.audio_id, t.path, f.size,\
                \ exists (select 1 from twins w where w.likeness >= "
                  <> B.pack (showFFloat (Just 2) same "")
                  <> " and (w.a = t.audio_id or w.b = t.audio_id)) as copied\
                     \ from tracks t join files f on f.path = t.path\
                     \ where f.stage = 'probed'\
                     \ and not exists (select 1 from levels l where l.audio_id = t.audio_id\
                     \ and (l.state = 'measured' or l.measured_at > now() - interval '30 days'))\
                     \ order by t.audio_id, t.path) x order by x.copied desc, x.audio_id limit "
                  <> int (workers * 8)
            let todo = [ (a, p, maybe 0 (fromMaybe 0 . fmap fst . B.readInteger) size) | [ Just a, Just p, size ] <- batch ]
            if null todo
              then finish total "every sound is measured"
              else do
                queue <- newMVar todo
                done <- newMVar []
                forConcurrently_ [ 1 .. workers ] (\_ -> leveller hands ffmpeg queue done)
                outcomes <- readMVar done
                storeLevels db outcomes
                let n = total + length outcomes
                when (n `div` 500 /= total `div` 500) (hSay hands ("verify: " <> show n <> " sounds measured for level and noise since the last walk"))
                if null outcomes
                  then hSay hands "verify: the files waiting to be measured are not there to read, so it rests until after the next walk"
                  else loop n
  loop (0 :: Int)

leveller :: Hands -> FilePath -> MVar [(ByteString, ByteString, Integer)] -> MVar [(ByteString, Either String Levels)] -> IO ()
leveller hands ffmpeg queue done = do
  next <- modifyMVar queue $ \case
    [] -> pure ([], Nothing)
    (x : rest) -> pure (rest, Just x)
  forM_ next $ \(audio, path, size) -> do
    _ <- hAllowed hands
    there <- doesFileExist (untext path)
    when there $ do
      began <- now
      result <- Levels.take' ffmpeg (untext path)
      took <- subtract began <$> now
      modifyMVar_ done (pure . ((audio, result) :))
      -- The whole file is read, once.
      hRested hands took size
    leveller hands ffmpeg queue done

storeLevels :: Db -> [(ByteString, Either String Levels)] -> IO ()
storeLevels db taken = unless (null taken) $ do
  let real d = B.pack (showFFloat (Just 2) d "")
      wide d = B.pack (showFFloat (Just 6) d "")
      row (audio, Left why) = [ Just audio, Just "failed", Just (text why) ] <> replicate 10 Nothing
      row (audio, Right l) =
        [ Just audio, Just "measured", Nothing, Just (real (Levels.rms l)), real <$> Levels.noise l, Just (real (Levels.top l))
        , real <$> Levels.rmsPeak l, real <$> Levels.rmsTrough l, wide <$> Levels.flat l, real <$> Levels.peakCount l
        , wide <$> Levels.entropy l, wide <$> Levels.dcOffset l, Levels.bits l
        ]
  exec db "begin"
  exec db "truncate levelled"
  copyIn db "levelled (audio_id, state, error, rms, noise, peak, rms_peak, rms_trough, flat, peak_count, entropy, dc_offset, bits)" (map row taken)
  exec db
    "insert into levels (audio_id, state, error, rms, noise, peak, rms_peak, rms_trough, flat, peak_count, entropy, dc_offset, bits, measured_at)\
    \ select audio_id, state, error, rms, noise, peak, rms_peak, rms_trough, flat, peak_count, entropy, dc_offset, bits, now() from levelled\
    \ on conflict (audio_id) do update set state = excluded.state, error = excluded.error, rms = excluded.rms,\
    \ noise = excluded.noise, peak = excluded.peak, rms_peak = excluded.rms_peak, rms_trough = excluded.rms_trough,\
    \ flat = excluded.flat, peak_count = excluded.peak_count, entropy = excluded.entropy, dc_offset = excluded.dc_offset,\
    \ bits = excluded.bits, measured_at = excluded.measured_at"
  exec db "commit"

-- | Frames as PostgreSQL writes an array of integers.
frameLiteral :: [Print.Frame] -> ByteString
frameLiteral fs = "{" <> B.intercalate "," (map (B.pack . show . signed) fs) <> "}"

-- | And read back from `array_to_string(frames, ',')`.
framesFrom :: ByteString -> [Print.Frame]
framesFrom v = [ unsigned (fromIntegral n) | part <- B.split ',' v, Just (n, rest) <- [ B.readInt part ], B.null rest ]

-- ---------------------------------------------------------------------
-- Ask

-- | The least time between two questions to MusicBrainz, in seconds.
-- It allows one a second. At 1.1 it turned away about one question in
-- three from blade on 2026-12-17, so the catalog keeps well under.
recordingEvery :: Double
recordingEvery = 1.5

-- | How many recording ids are asked about in one question to
-- MusicBrainz's search (Ask.recordingsUrl). Fifty ids make an address
-- of about two thousand characters.
together :: Int
together = 50

-- | The least time between two questions to AcoustID. It allows three
-- a second.
soundEvery :: Double
soundEvery = 0.4

-- | How long a service is left alone after it fails, in seconds.
afterFailure :: Double
afterFailure = 60

-- | How many failures in a row end the asking of one service until
-- after the next walk.
giveUp :: Int
giveUp = 5

-- | One service being asked: how to get the next question, when it may
-- next be asked, and how it has been going.
data Line = Line
  { lName :: !String
  , lEvery :: !Double
  , lNext :: !(IO (Maybe (IO (Either String ()))))
  -- ^ the next question, as the action that asks it and keeps the
  -- answer, or nothing when none is waiting
  , lAt :: !(IORef Double)
  , lFails :: !(IORef Int)
  , lAsked :: !(IORef Int)
  }

-- | Ask the services until nothing is waiting, or until `due`. With a
-- `due`, an empty queue is looked at again every minute, because the
-- fingerprints are being made while this runs.
--
-- Each service is asked from a thread of its own, on a connection of
-- its own (`db` for MusicBrainz, `soundDb` for AcoustID). They were
-- asked in turn from one at first, and on blade on 2026-12-17 the
-- seconds spent waiting to ask a busy MusicBrainz again were seconds
-- AcoustID was not asked in: 482 questions in half an hour where its
-- pace allows 4,500.
askAll :: Hands -> Bench -> Db -> Db -> Maybe Double -> IO ()
askAll hands b db soundDb due = do
  exec db "create temporary table if not exists told (mb_recording text primary key, state text, now_id text, length_ms integer, title text, note text, error text)"
  exec soundDb "create temporary table if not exists answered (audio_id text primary key, state text, error text)"
  exec soundDb "create temporary table if not exists answer (audio_id text, acoustid text, mb_recording text, score real, seconds real, title text, artist text, sources integer)"
  t0 <- now
  -- The ids the search did not know, which are asked about one at a
  -- time. Kept for as long as this process runs; after a restart they
  -- are in a question to the search once more, which costs little.
  missed <- newIORef Set.empty
  recordingLine <-
    if bMusicBrainz b
      then (: []) <$> line "MusicBrainz" recordingEvery t0 (fmap Group <$> albumWanted db) (recordingQuestions db missed) (askAbout b db missed)
      else pure []
  soundLine <- case bKey b of
    Just key -> (: []) <$> line "AcoustID" soundEvery t0 (pure Nothing) (soundsWaiting soundDb) (askOneSound b key soundDb)
    Nothing -> pure []
  concurrently_ (asked recordingLine) (asked soundLine)
  where
    asked ls = unless (null ls) (go ls)
    report ls = forM_ ls $ \l -> do
      n <- readIORef (lAsked l)
      when (n > 0) (hSay hands ("verify: " <> lName l <> " was asked " <> show n <> " times in this round"))
    past t = maybe False (t >=)
    go ls = do
        t <- now
        if past t due
          then report ls
          else do
            working <- hOpen hands
            if not working
              then threadDelay 30000000 >> go ls
              else do
                alive <- filterM (fmap (< giveUp) . readIORef . lFails) ls
                if null alive
                  then report ls
                  else do
                    ready <- forM alive (\l -> (,) l <$> readIORef (lAt l))
                    worked <- try' (map fst (sortOn snd ready))
                    if worked
                      then go ls
                      else case due of
                        Nothing -> report ls
                        Just at -> do
                          t' <- now
                          idle (max 1 (min 60 (at - t')))
                          go ls
    -- Nothing is waiting to be asked. Sleep, a second at a time, and
    -- stop as soon as a page wants an album asked about: it is waiting
    -- for the answer with a track list half queued (Api, /v1/extras).
    idle :: Double -> IO ()
    idle left
      | left <= 0 = pure ()
      | otherwise = do
          wanted <- if bMusicBrainz b then albumWanted db else pure Nothing
          case wanted of
            Just _ -> pure ()
            Nothing -> threadDelay 1000000 >> idle (left - 1)
    try' [] = pure False
    try' (l : rest) = do
      job <- lNext l
      case job of
        Nothing -> try' rest
        Just ask -> do
          at <- readIORef (lAt l)
          t <- now
          when (at > t) (threadDelay (round ((at - t) * 1e6)))
          r <- ask
          t' <- now
          case r of
            Right () -> do
              writeIORef (lFails l) 0
              modifyIORef' (lAsked l) (+ 1)
              writeIORef (lAt l) (t' + lEvery l)
            Left why -> do
              n <- (+ 1) <$> readIORef (lFails l)
              writeIORef (lFails l) n
              writeIORef (lAt l) (t' + afterFailure)
              when (n == 1) (hSay hands ("verify: " <> lName l <> ": " <> why))
              when (n == giveUp) (hSay hands ("verify: " <> lName l <> " has failed " <> show giveUp <> " times in a row and is left alone until the next round"))
          pure True


-- | A line over a queue that is filled from the database fifty at a
-- time. `first` is looked at before every question, and what it gives
-- is asked ahead of the queue: somebody is waiting for it.
line :: String -> Double -> Double -> IO (Maybe q) -> IO [q] -> (q -> IO (Either String ())) -> IO Line
line name every t0 first fill ask = do
  queue <- newIORef []
  let fromQueue = do
        held <- readIORef queue
        waiting <- if null held then fill else pure held
        case waiting of
          [] -> pure Nothing
          (q : rest) -> writeIORef queue rest >> pure (Just (ask q))
      next = first >>= maybe fromQueue (pure . Just . ask)
  Line name every next <$> newIORef t0 <*> newIORef 0 <*> newIORef 0

recordingsWaiting :: Db -> IO [ByteString]
recordingsWaiting db = do
  rs <-
    rows
      db
      "select distinct t.mb_recording from tracks t join files f on f.path = t.path\
      \ where f.stage = 'probed' and t.mb_recording is not null and t.mb_recording <> ''\
      \ and not exists (select 1 from recordings r where r.mb_recording = t.mb_recording\
      \ and (r.state <> 'failed' or r.asked_at > now() - interval '1 day'))\
      \ order by 1 limit 400"
  pure [ r | [ Just r ] <- rs ]

-- | A question for MusicBrainz: about many recording ids at once,
-- through its search; about one; or about a release group, which is an
-- album in all its editions.
data Question = Many ![ByteString] | One !ByteString | Group !ByteString

-- | The next questions. Ids the search has not been asked about go to
-- it, `together` at a time. Only when there are none of those are the
-- ids it did not know asked about one by one.
recordingQuestions :: Db -> IORef (Set.Set ByteString) -> IO [Question]
recordingQuestions db missed = do
  waiting <- recordingsWaiting db
  known <- readIORef missed
  let (singly, fresh) = partition (`Set.member` known) waiting
  if not (null fresh)
    then pure (map Many (chunks fresh))
    else
      if not (null singly)
        then pure (map One singly)
        else map Group <$> albumsWaiting db
  where
    chunks [] = []
    chunks xs = let (a, rest) = splitAt together xs in a : chunks rest

askAbout :: Bench -> Db -> IORef (Set.Set ByteString) -> Question -> IO (Either String ())
askAbout b db missed = \case
  One ident -> askOneRecording b db ident
  Many idents -> askManyRecordings b db missed idents
  Group ident -> askOneAlbum b db ident

-- | The release group a page asked about longest ago that MusicBrainz
-- has not been asked about (Api, /v1/extras). Somebody queued that
-- album and is waiting to hear which of its tracks are the album, so
-- it is asked before any recording id and before the groups nobody has
-- asked for.
albumWanted :: Db -> IO (Maybe ByteString)
albumWanted db = do
  rs <- rows db "select mb_release_group from albums_wanted order by wanted_at, mb_release_group limit 1"
  pure (case rs of
    ([ Just g ] : _) -> Just g
    _ -> Nothing)

-- | The release groups in the tags that MusicBrainz has not been asked
-- about. They wait until no recording id does: whether a file is what
-- its tags say comes before which edition's extras it is.
albumsWaiting :: Db -> IO [ByteString]
albumsWaiting db = do
  rs <-
    rows
      db
      "select distinct t.mb_release_group from tracks t join files f on f.path = t.path\
      \ where f.stage = 'probed' and t.mb_release_group is not null and t.mb_release_group <> ''\
      \ and not exists (select 1 from albums a where a.mb_release_group = t.mb_release_group\
      \ and (a.state <> 'failed' or a.asked_at > now() - interval '1 day'))\
      \ order by 1 limit 50"
  pure [ r | [ Just r ] <- rs ]

-- | Ask about one release group and keep the year it first came out,
-- how many tracks it had then, and every release of it with its discs.
-- A group with more than a hundred releases is several questions, the
-- same time apart as any others.
askOneAlbum :: Bench -> Db -> ByteString -> IO (Either String ())
askOneAlbum b db ident = do
  answer <- askAlbum busyWaits recordingEvery (bCurl b) ident
  let row = case answer of
        Right (Just a) -> [ Just ident, Just "known", int <$> aYear a, int <$> aTracks a, Nothing ]
        Right Nothing -> [ Just ident, Just "unknown", Nothing, Nothing, Nothing ]
        Left why -> [ Just ident, Just "failed", Nothing, Nothing, Just (text why) ]
      pressed = case answer of
        Right (Just a) -> [ [ Just (pId p), Just (lower ident), if B.null (pDate p) then Nothing else Just (pDate p), Just (if pOfficial p then "t" else "f"), Just ("{" <> B.intercalate "," (map int (pMedia p)) <> "}") ] | p <- aPressings a ]
        _ -> []
  exec db "create temporary table if not exists album_told (mb_release_group text primary key, state text, first_year integer, tracks integer, error text)"
  exec db "create temporary table if not exists pressing_told (mb_release text primary key, mb_release_group text, date text, official boolean, media integer[])"
  exec db "begin"
  exec db "truncate album_told, pressing_told"
  copyIn db "album_told (mb_release_group, state, first_year, tracks, error)" [ row ]
  -- A release listed twice across two pages is kept once.
  copyIn db "pressing_told (mb_release, mb_release_group, date, official, media)" (Map.elems (Map.fromList [ (r, p) | p@(r : _) <- pressed ]))
  exec db
    "insert into albums (mb_release_group, state, first_year, tracks, error, asked_at)\
    \ select mb_release_group, state, first_year, tracks, error, now() from album_told\
    \ on conflict (mb_release_group) do update set state = excluded.state, first_year = excluded.first_year,\
    \ tracks = excluded.tracks, error = excluded.error, asked_at = excluded.asked_at"
  exec db
    "insert into pressings (mb_release, mb_release_group, date, official, media)\
    \ select mb_release, mb_release_group, date, official, media from pressing_told\
    \ on conflict (mb_release) do update set mb_release_group = excluded.mb_release_group, date = excluded.date,\
    \ official = excluded.official, media = excluded.media"
  -- Whatever the answer, it has been asked: a group that failed is not
  -- asked for again by a page for a day (Api.wantStatement).
  exec db "delete from albums_wanted where mb_release_group in (select mb_release_group from album_told)"
  exec db "commit"
  pure (either Left (const (Right ())) answer)

-- | Ask the search about many ids and keep what it knows. An id it
-- does not know is remembered, to be asked about by itself. What is in
-- a tag and is not shaped like an id is written down as unknown and
-- nobody is asked. When the search gives no answer nothing is written
-- and every id is still waiting.
askManyRecordings :: Bench -> Db -> IORef (Set.Set ByteString) -> [ByteString] -> IO (Either String ())
askManyRecordings b db missed idents = do
  let (good, odd') = partition shaped idents
  answer <- if null good then pure (Right []) else again busyWaits (askRecordings (bCurl b) good)
  case answer of
    Left why -> pure (Left why)
    Right found -> do
      let byId = Map.fromList [ (nowId r, r) | r <- found ]
          knownRows = [ [ Just ident, Just "known", Just (nowId r), int <$> lengthMs r, rTitle r, note r, Nothing ] | ident <- good, Just r <- [ Map.lookup (lower ident) byId ] ]
          oddRows = [ [ Just ident, Just "unknown", Nothing, Nothing, Nothing, Nothing, Nothing ] | ident <- odd' ]
      storeRecordings db (knownRows <> oddRows)
      modifyIORef' missed (\s -> foldr Set.insert s [ ident | ident <- good, not (Map.member (lower ident) byId) ])
      pure (Right ())

storeRecordings :: Db -> [[Maybe ByteString]] -> IO ()
storeRecordings db rs = unless (null rs) $ do
  exec db "truncate told"
  copyIn db "told (mb_recording, state, now_id, length_ms, title, note, error)" rs
  exec db
    "insert into recordings (mb_recording, state, now_id, length_ms, title, note, error, asked_at)\
    \ select mb_recording, state, now_id, length_ms, title, note, error, now() from told\
    \ on conflict (mb_recording) do update set state = excluded.state, now_id = excluded.now_id, length_ms = excluded.length_ms,\
    \ title = excluded.title, note = excluded.note, error = excluded.error, asked_at = excluded.asked_at"

-- | Ask about one recording id and keep the answer. What is in the tag
-- and is not shaped like an id is written down as unknown and nobody
-- is asked.
askOneRecording :: Bench -> Db -> ByteString -> IO (Either String ())
askOneRecording b db ident = do
  answer <- case recordingUrl ident of
    Nothing -> pure (Right Nothing)
    -- A question that gets no answer is asked again, a little later
    -- each time, before it is written down as failed.
    Just address -> askRecordingAgain busyWaits (bCurl b) address
  let row = case answer of
        Right (Just r) -> [ Just ident, Just "known", Just (nowId r), int <$> lengthMs r, rTitle r, note r, Nothing ]
        Right Nothing -> [ Just ident, Just "unknown", Nothing, Nothing, Nothing, Nothing, Nothing ]
        Left why -> [ Just ident, Just "failed", Nothing, Nothing, Nothing, Nothing, Just (text why) ]
  storeRecordings db [ row ]
  pure (either Left (const (Right ())) answer)

soundsWaiting :: Db -> IO [(ByteString, Int, ByteString)]
soundsWaiting db = do
  rs <-
    rows
      db
      "select p.audio_id, p.seconds, p.compact from prints p\
      \ where p.state = 'printed' and p.compact is not null and p.seconds is not null\
      \ and exists (select 1 from tracks t join files f on f.path = t.path where t.audio_id = p.audio_id and f.stage = 'probed')\
      \ and not exists (select 1 from asked a where a.audio_id = p.audio_id\
      \ and (a.state <> 'failed' or a.asked_at > now() - interval '1 day'))\
      \ order by 1 limit 50"
  pure [ (a, secs, letters) | [ Just a, s, Just letters ] <- rs, Just secs <- [ whole s ] ]

-- | Ask what one sound is and keep the answer, replacing an earlier
-- one.
askOneSound :: Bench -> ByteString -> Db -> (ByteString, Int, ByteString) -> IO (Either String ())
askOneSound b key db (audio, secs, letters) = do
  answer <- askSound (bCurl b) key (bUser b) secs letters
  let real d = Just (B.pack (showFFloat (Just 4) d ""))
      lines' = case answer of
        Left _ -> []
        Right ms ->
          concat
            [ if null (named m)
                then [ [ Just audio, Just (acoustid m), Just "", real (score m), Nothing, Nothing, Nothing, Nothing ] ]
                else [ [ Just audio, Just (acoustid m), Just (recording n), real (score m), nSeconds n >>= real, nTitle n, nArtist n, int <$> nSources n ] | n <- named m ]
            | m <- ms
            ]
  exec db "begin"
  exec db "truncate answered, answer"
  copyIn db "answered (audio_id, state, error)" [ [ Just audio, Just (either (const "failed") (const "answered") answer), either (Just . text) (const Nothing) answer ] ]
  copyIn db "answer (audio_id, acoustid, mb_recording, score, seconds, title, artist, sources)" lines'
  -- A question that failed leaves an earlier answer where it is.
  exec db "delete from heard_as where audio_id in (select audio_id from answered where state = 'answered')"
  exec db "insert into heard_as (audio_id, acoustid, mb_recording, score, seconds, title, artist, sources) select audio_id, acoustid, mb_recording, score, seconds, title, artist, sources from answer on conflict do nothing"
  exec db
    "insert into asked (audio_id, state, error, asked_at) select audio_id, state, error, now() from answered\
    \ on conflict (audio_id) do update set error = excluded.error, asked_at = excluded.asked_at,\
    \ state = case when asked.state = 'answered' then asked.state else excluded.state end"
  exec db "commit"
  pure (either Left (const (Right ())) answer)

-- ---------------------------------------------------------------------
-- Twins and the judging

-- | A recording id on more sounds than this is not a recording: it is
-- a tagger's mistake repeated, and comparing every pair of them would
-- be days of work that says nothing.
twinsAtMost :: Int
twinsAtMost = 12

-- | Compare the sounds tagged as one recording that have not been
-- compared, then weigh every file's evidence and write the verdicts.
judgeAll :: Hands -> Db -> IO ()
judgeAll hands db = do
  exec db "create temporary table if not exists pair (a text, b text, primary key (a, b))"
  exec db "create temporary table if not exists paired (a text, b text, likeness real)"
  exec db "create temporary table if not exists page_at (path text)"
  exec db "create temporary table if not exists judged (path text primary key, verdict text, reasons text, by_sound boolean)"
  compared <- twinsLoop 0
  when (compared > 0) (hSay hands ("verify: " <> show compared <> " pairs of sounds tagged as one recording compared"))
  exec db "truncate page_at"
  copyIn db "page_at (path)" [ [ Just "" ] ]
  changed <- pages 0
  exec db "delete from verdicts v where not exists (select 1 from tracks t join files f on f.path = t.path where t.path = v.path and f.stage = 'probed')"
  when (changed > 0) (hSay hands ("verify: " <> show changed <> " files have a new verdict"))
  where
    twinsLoop :: Int -> IO Int
    twinsLoop total = do
      _ <- hAllowed hands
      exec db "truncate pair, paired"
      exec db $
        "insert into pair (a, b) select distinct x.audio_id, y.audio_id from tracks x\
        \ join tracks y on y.mb_recording = x.mb_recording and x.audio_id < y.audio_id\
        \ join prints px on px.audio_id = x.audio_id and px.state = 'printed'\
        \ join prints py on py.audio_id = y.audio_id and py.state = 'printed'\
        \ where x.mb_recording is not null and x.mb_recording <> ''\
        \ and (select count(distinct z.audio_id) from tracks z where z.mb_recording = x.mb_recording) <= "
          <> int twinsAtMost
          <> " and not exists (select 1 from twins w where w.a = x.audio_id and w.b = y.audio_id) limit 300"
      pairs <- rows db "select a, b from pair"
      if null pairs
        then pure total
        else do
          held <- rows db "select audio_id, array_to_string(frames, ',') from prints where audio_id in (select a from pair union select b from pair)"
          let prints = Map.fromList [ (a, framesFrom f) | [ Just a, Just f ] <- held ]
              real d = B.pack (showFFloat (Just 4) d "")
              -- Two sounds too short to compare are written down with
              -- no likeness, so the pair is not looked at again.
              one a b' = [ Just a, Just b', real <$> (Map.lookup a prints >>= \x -> Map.lookup b' prints >>= likeness x) ]
          copyIn db "paired (a, b, likeness)" [ one a b' | [ Just a, Just b' ] <- pairs ]
          exec db "insert into twins (a, b, likeness) select a, b, likeness from paired on conflict do nothing"
          twinsLoop (total + length pairs)
    threshold d = B.pack (showFFloat (Just 4) d "")
    twinCount :: ByteString -> ByteString
    twinCount test =
      "(select count(*) from twins w where w.likeness "
        <> test
        <> " and ((w.a = t.audio_id and exists (select 1 from tracks o where o.audio_id = w.b and o.mb_recording = t.mb_recording))\
           \ or (w.b = t.audio_id and exists (select 1 from tracks o where o.audio_id = w.a and o.mb_recording = t.mb_recording))))"
    pages :: Int -> IO Int
    pages total = do
      _ <- hAllowed hands
      page <-
        rows db $
          "select t.path, t.mb_recording, t.duration_ms, r.state, r.now_id, r.length_ms, a.state,\
          \ (select string_agg(h.mb_recording || '=' || h.score::text, ',') from heard_as h where h.audio_id = t.audio_id), "
            <> twinCount (">= " <> threshold same)
            <> ", "
            <> twinCount ("<= " <> threshold different)
            -- The titles AcoustID knows the sound by, strongly, for
            -- Verdict.sameTitle to set beside the file's own. The
            -- character between them is one no title holds.
            <> ", t.title, (select string_agg(h.title, E'\\x01') from heard_as h where h.audio_id = t.audio_id and h.title is not null and h.score >= "
            <> threshold strong
            <> ") from tracks t join files f on f.path = t.path and f.stage = 'probed'\
               \ left join recordings r on r.mb_recording = t.mb_recording\
               \ left join asked a on a.audio_id = t.audio_id\
               \ where t.path > (select path from page_at) order by t.path limit 2000"
      case mapMaybe weighed page of
        [] -> pure total
        found -> do
          exec db "begin"
          exec db "truncate judged"
          copyIn db "judged (path, verdict, reasons, by_sound)" [ [ Just p, Just v, Just why, Just (if heard then "t" else "f") ] | (p, v, why, heard) <- found ]
          before <- rows db "select count(*) from judged j left join verdicts v on v.path = j.path where v.path is null or v.verdict <> j.verdict or v.reasons <> j.reasons"
          exec db
            "insert into verdicts (path, verdict, reasons, by_sound, judged_at) select path, verdict, reasons, by_sound, now() from judged\
            \ on conflict (path) do update set verdict = excluded.verdict, reasons = excluded.reasons, by_sound = excluded.by_sound, judged_at = excluded.judged_at\
            \ where verdicts.verdict <> excluded.verdict or verdicts.reasons <> excluded.reasons or verdicts.by_sound <> excluded.by_sound"
          exec db "truncate page_at"
          copyIn db "page_at (path)" [ [ Just (maximum [ p | (p, _, _, _) <- found ]) ] ]
          exec db "commit"
          let n = case before of
                [ [ c ] ] -> fromMaybe 0 (whole c)
                _ -> 0
          pages (total + n)
    weighed = \case
      [ Just path, recordingId, duration, rState, rNow, rLength, aState, heard, alikeN, unlikeN, title, heardTitles ] ->
        let named' = case (title, heardTitles) of
              (Just mine, Just theirs) -> any (sameTitle mine) (B.split '\x01' theirs)
              _ -> False
            (v, why) = judge (evidence recordingId duration rState rNow rLength aState heard (fromMaybe 0 (whole alikeN)) (fromMaybe 0 (whole unlikeN)) named')
         in Just (path, word v, text (joined why), v == Suspect && bySound why)
      _ -> Nothing

-- | The reasons as one line.
joined :: [String] -> String
joined [] = ""
joined (w : ws) = w <> concatMap ("; " <>) ws

-- | A row of the judging query as evidence.
evidence :: Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Maybe ByteString -> Int -> Int -> Bool -> Evidence
evidence recordingId duration rState rNow rLength aState heard alikeN unlikeN named' =
  Evidence
    { tagged = lower <$> recordingId
    , fileMs = whole duration
    , recorded = case rState of
        Just "known" -> Recorded (maybe "" lower rNow) (whole rLength)
        Just "unknown" -> NoSuch
        _ -> NotAsked
    , sounded = case aState of
        Just "answered" -> Sounded (maybe [] heardFrom heard)
        _ -> Unasked
    , alike = alikeN
    , unlike = unlikeN
    , namesake = named'
    }
  where
    heardFrom v = [ (lower r, d) | part <- B.split ',' v, let (r, s) = B.break (== '=') part, Just d <- [ readDouble (B.drop 1 s) ] ]
    readDouble s = case reads (B.unpack s) :: [(Double, String)] of
      [ (d, "") ] -> Just d
      _ -> Nothing

-- | How many files have each verdict, for the status file.
counts :: Db -> IO [(ByteString, Int)]
counts db = do
  rs <- rows db "select verdict, count(*) from verdicts group by verdict"
  pure [ (v, n) | [ Just v, c ] <- rs, Just n <- [ whole c ] ]

-- ---------------------------------------------------------------------
-- The commands

-- | Check one file and say what was found. For trying fpcalc, the key
-- and the network on a machine before the service is given them. It
-- reads no database and writes nothing, and it does not know the
-- file's twins.
check :: Settings -> FilePath -> IO ()
check s file = do
  (made, said) <- bench s
  mapM_ putStrLn said
  case (made, fpcalcPath s) of
    (Just b, Just fpcalc) -> do
      facts <- probe (Tools (ffprobePath s) (ffmpegPath s)) file
      case facts of
        Left why -> hPutStrLn stderr ("not read: " <> why) >> exitFailure
        Right f -> do
          putStrLn ("tagged as: " <> maybe "?" untext (artist f) <> " - " <> maybe "?" untext (title f) <> maybe "" (\a -> " (" <> untext a <> ")") (album f))
          putStrLn ("recording id in its tags: " <> maybe "none" untext (mbRecording f))
          putStrLn ("it runs: " <> maybe "an unknown time" clock (durationMs f))
          taken <- Print.take' fpcalc file
          case taken of
            Left why -> hPutStrLn stderr ("no fingerprint: " <> why) >> exitFailure
            Right p -> do
              putStrLn ("fingerprint: " <> show (length (frames p)) <> " frames, " <> show (B.length (compact p)) <> " characters packed")
              known <- case (bMusicBrainz b, mbRecording f >>= recordingUrl) of
                (True, Just address) -> do
                  r <- askRecording (bCurl b) address
                  case r of
                    Left why -> putStrLn ("MusicBrainz: " <> why) >> pure NotAsked
                    Right Nothing -> putStrLn "MusicBrainz: knows no recording with that id" >> pure NoSuch
                    Right (Just rec') -> do
                      putStrLn
                        ( "MusicBrainz: "
                            <> maybe "?" untext (rTitle rec')
                            <> maybe "" (\n -> " (" <> untext n <> ")") (note rec')
                            <> ", "
                            <> maybe "no length given" clock (lengthMs rec')
                            <> (if Just (nowId rec') /= (lower <$> mbRecording f) then ", now under the id " <> untext (nowId rec') else "")
                        )
                      pure (Recorded (nowId rec') (lengthMs rec'))
                _ -> pure NotAsked
              heard <- case bKey b of
                Nothing -> pure (Unasked, False)
                Just key -> do
                  r <- askSound (bCurl b) key (bUser b) (seconds p) (compact p)
                  case r of
                    Left why -> putStrLn why >> pure (Unasked, False)
                    Right ms -> do
                      when (null ms) (putStrLn "AcoustID: does not know this sound")
                      forM_ ms $ \m -> do
                        putStrLn ("AcoustID: a sound it knows, score " <> showFFloat (Just 2) (score m) "" <> (if null (named m) then ", with no recording linked" else ""))
                        forM_ (named m) $ \n ->
                          putStrLn
                            ( "  "
                                <> maybe "?" untext (nArtist n)
                                <> " - "
                                <> maybe "?" untext (nTitle n)
                                <> maybe "" (\d -> ", " <> clock (round (d * 1000))) (nSeconds n)
                                <> maybe "" (\c -> ", said " <> show c <> " times") (nSources n)
                                <> " ["
                                <> untext (recording n)
                                <> "]"
                                <> (if Just (recording n) == (lower <$> mbRecording f) then "  <- the id in its tags" else "")
                            )
                      pure
                        ( Sounded (concat [ if null (named m) then [ ("", score m) ] else [ (recording n, score m) | n <- named m ] | m <- ms ])
                        , or [ sameTitle mine theirs | Just mine <- [ title f ], m <- ms, score m >= strong, n <- named m, Just theirs <- [ nTitle n ] ]
                        )
              let (v, why) = judge (Evidence (lower <$> mbRecording f) (durationMs f) known (fst heard) 0 0 (snd heard))
              putStrLn ("verdict: " <> B.unpack (word v))
              mapM_ (putStrLn . ("  " <>)) why
    _ -> hPutStrLn stderr "check needs --fpcalc" >> exitFailure

-- | Where a track falls in its own edition, counting through the discs
-- before its own: track 3 of disc 2, after a disc of 17, is the 20th.
-- Nothing when the edition's discs are not known that far.
ordinal :: [Int] -> Int -> Int -> Maybe Int
ordinal media disc track
  | disc <= 1 = Just track
  | length media >= disc - 1 = Just (sum (take (disc - 1) media) + track)
  | otherwise = Nothing

-- | Ask MusicBrainz about the album one file is from and say whether
-- the file is on it as it first came out. For trying the question on a
-- machine. It reads no database and writes nothing.
albumOf :: Settings -> FilePath -> IO ()
albumOf s file = do
  (made, _) <- bench s
  case made of
    Just b | bMusicBrainz b -> do
      facts <- probe (Tools (ffprobePath s) (ffmpegPath s)) file
      case facts of
        Left why -> hPutStrLn stderr ("not read: " <> why) >> exitFailure
        Right f -> do
          putStrLn ("tagged as: " <> maybe "?" untext (artist f) <> " - " <> maybe "?" untext (title f) <> maybe "" (\a -> " (" <> untext a <> ")") (Probe.album f))
          putStrLn ("disc " <> maybe "?" show (disc f) <> ", track " <> maybe "?" show (track f))
          case mbReleaseGroup f of
            Nothing -> putStrLn "no release group id in its tags, so there is nothing to ask"
            Just g -> do
              putStrLn ("release group id in its tags: " <> untext g)
              r <- askAlbum busyWaits recordingEvery (bCurl b) g
              case r of
                Left why -> hPutStrLn stderr why >> exitFailure
                Right Nothing -> putStrLn "MusicBrainz knows no release group with that id"
                Right (Just a) -> do
                  putStrLn ("MusicBrainz lists " <> show (length (aPressings a)) <> " releases of it, " <> show (length (filter pOfficial (aPressings a))) <> " of them official")
                  putStrLn ("first released: " <> maybe "no release says when" show (aYear a))
                  putStrLn ("tracks then: " <> maybe "not known" show (aTracks a))
                  let own = [ p | p <- aPressings a, Just (pId p) == (lower <$> mbRelease f) ]
                  case own of
                    (p : _) -> do
                      putStrLn ("this file's edition: " <> (if B.null (pDate p) then "undated" else untext (pDate p)) <> ", discs of " <> joined' (map show (pMedia p)) <> " tracks")
                      case (aTracks a, track f) of
                        (Just n, Just t) -> case ordinal (pMedia p) (fromMaybe 1 (disc f)) t of
                          Just o -> putStrLn ("it is track " <> show o <> " of its edition: " <> (if o > n then "an extra, past the " <> show n <> " the album had" else "on the album as first released"))
                          Nothing -> putStrLn "its disc is past the discs MusicBrainz lists for the edition"
                        _ -> pure ()
                    [] -> putStrLn "this file's edition is not among them, so where it falls is reckoned from the library's other files of that edition"
    _ -> hPutStrLn stderr "album needs --contact, which MusicBrainz asks to be told" >> exitFailure
  where
    joined' [] = "no"
    joined' (w : ws) = w <> concatMap (", " <>) ws

-- | What the catalog holds about the albums whose name has `word` in
-- it: the year MusicBrainz says each first came out and with how many
-- tracks, how many files of it are here, and how many of those the
-- catalog calls extras. It asks nobody and writes nothing. This is the
-- question to put when Kissaten mode queued more than the album: it
-- says whether MusicBrainz was asked, what it said, and what follows.
albumsLike :: Settings -> String -> IO ()
albumsLike s word' = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  exec db "create temporary table album_like (word text)"
  copyIn db "album_like (word)" [ [ Just (text word') ] ]
  found <-
    rows db $
      "select coalesce(min(t.album), '?'), coalesce(t.mb_release_group, ''), coalesce(a.state, ''), a.first_year, a.tracks, a.error,\
      \ count(*), count(*) filter (where a.state = 'known' and a.tracks > 0 and t.track is not null and "
        <> placeSql
        <> " > a.tracks),\
           \ count(*) filter (where t.track is null),\
           \ (select count(*) from albums_wanted w where w.mb_release_group = t.mb_release_group)\
           \ from files f join tracks t on t.path = f.path\
           \ left join albums a on a.mb_release_group = t.mb_release_group\
           \ left join pressings p on p.mb_release = lower(t.mb_release)\
           \ where f.stage = 'probed' and t.album ilike '%' || (select word from album_like limit 1) || '%'\
           \ group by t.mb_release_group, a.state, a.first_year, a.tracks, a.error order by 1, 2 limit "
        <> int (listed s)
  when (null found) (putStrLn ("no album here has \"" <> word' <> "\" in its name"))
  forM_ found $ \case
    [ Just name, Just g, Just state, year, count, why, Just files, Just beyond, Just bare, Just wanted ] -> do
      putStrLn (untext name)
      putStrLn ("  release group: " <> (if B.null g then "none in the tags, so there is nothing to ask MusicBrainz" else untext g))
      putStrLn ("  files here: " <> untext files <> (if bare == "0" then "" else ", " <> untext bare <> " of them with no track number"))
      unless (B.null g) $ putStrLn $ "  MusicBrainz: " <> case (state, year, count) of
        ("known", Just y, Just n) -> "first released " <> untext y <> " with " <> untext n <> " tracks"
        ("known", _, _) -> "knows it, and lists no dated release with tracks to count"
        ("unknown", _, _) -> "does not know that release group"
        ("failed", _, _) -> "did not answer when asked (" <> maybe "no reason kept" untext why <> "); asked again after a day"
        _ -> "not asked yet" <> (if wanted == "0" then "" else ", and a page is waiting for it")
      when (state == "known" && count /= Nothing) (putStrLn ("  extras, left out by Kissaten mode: " <> untext beyond <> " of " <> untext files))
    _ -> pure ()

-- | The copies of the tracks whose title has `word` in it, two by two:
-- each one's loudness, loudness range, true peak and how far it stands
-- over its noise floor, whether the catalog takes the two for one
-- master, and which it calls the better where they are two. What
-- /v1/alike tells a page, with the figures it was decided on. It asks
-- nobody and writes nothing.
copiesLike :: Settings -> String -> IO ()
copiesLike s word' = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  exec db "create temporary table copy_like (word text)"
  copyIn db "copy_like (word)" [ [ Just (text word') ] ]
  measured <- rows db "select (select count(*) from levels where state = 'measured'), (select count(*) from levels where state = 'failed'), (select count(distinct t.audio_id) from tracks t join files f on f.path = t.path where f.stage = 'probed')"
  forM_ measured $ \case
    [ Just done, Just failed, Just all' ] -> putStrLn ("sounds measured for level and noise: " <> untext done <> " of " <> untext all' <> (if failed == "0" then "" else ", " <> untext failed <> " could not be"))
    _ -> pure ()
  found <-
    rows db $
      "select (select coalesce(t.artist, '?') || ' - ' || coalesce(t.title, '?') from tracks t join files f on f.path = t.path where f.rel = p.a limit 1), p.* from ("
        <> pairsWhere "select f.path, f.rel, t.audio_id, t.mb_recording, t.duration_ms from files f join tracks t on t.path = f.path where f.stage = 'probed' and t.title ilike '%' || (select word from copy_like limit 1) || '%'"
        <> ") p order by 1, p.a, p.b limit "
        <> int (listed s)
  when (null found) (putStrLn ("no track with \"" <> word' <> "\" in its title has a copy the catalog has compared it with"))
  -- The rest of what was measured of each file, by its path.
  exec db "create temporary table copy_rel (rel text)"
  copyIn db "copy_rel (rel)" [ [ Just r ] | r <- Set.toList (Set.fromList (concat [ [ a, b' ] | (_ : Just a : Just b' : _) <- found ])) ]
  more <-
    rows db
      "select distinct on (f.rel) f.rel, l.rms, l.rms_peak, l.rms_trough, l.noise, l.flat, l.bits, l.dc_offset\
      \ from files f join tracks t on t.path = f.path join levels l on l.audio_id = t.audio_id and l.state = 'measured'\
      \ where f.rel in (select rel from copy_rel) order by f.rel"
  let rest = Map.fromList [ (r, fields) | (Just r : fields) <- more ]
  forM_ found $ \case
    [ name, Just a, Just b', Just verdict, better, why, lufsA, lraA, peakA, snrA, lufsB, lraB, peakB, snrB, likeness' ] -> do
      let figure unit = maybe "not measured" (\v -> shown v <> unit)
          shown v = maybe (untext v) (\d -> showFFloat (Just 1) (d :: Double) "") (readMaybe (untext v))
          one tag rel lufs lra peak' snr' = do
            putStrLn ("  " <> tag <> "  " <> untext rel)
            putStrLn ("     loudness " <> figure " LUFS" lufs <> ", range " <> figure " LU" lra <> ", true peak " <> figure " dBTP" peak' <> ", over its noise floor " <> figure " dB" snr')
            case Map.lookup rel rest of
              Just [ level, loudest, quietest, floor', flat', depth, dc ] ->
                putStrLn ("     level " <> figure " dB" level <> ", loudest stretch " <> figure " dB" loudest <> ", quietest " <> figure " dB" quietest <> ", noise floor " <> figure " dB" floor' <> ", flat factor " <> figure "" flat' <> ", bits carrying signal " <> maybe "not measured" untext depth <> ", DC offset " <> maybe "not measured" untext dc)
              _ -> putStrLn "     not yet measured for level and noise"
      putStrLn (maybe "?" untext name)
      one "A" a lufsA lraA peakA snrA
      one "B" b' lufsB lraB peakB snrB
      putStrLn ("  fingerprints alike: " <> maybe "?" shown likeness')
      putStrLn $ "  " <> case verdict of
        "same" -> "one master: either can be played where the other would have been"
        "unmeasured" -> "the loudness of one is not measured yet, so they are not taken for one master"
        _ -> "two masters: the length, the loudness or the noise differs"
      when (verdict /= "same") $ putStrLn $ "  " <> case (better, why) of
        (Just which, Just reason) ->
          "the better: " <> (if which == a then "A" else "B") <> ", " <> case reason of
            "noise" -> "which stands further over its noise"
            "range" -> "whose loudness ranges further"
            _ -> "which does not clip"
        _ -> "neither is called the better: the figures do not separate them, or are not there"
    _ -> pure ()

-- | Every estimate of the key of the tracks with `word` in their
-- artist, album or title: Krumhansl's, Temperley's and EDMA's, the
-- chords', the one the catalog goes by (Sound.chosenKey), and the one
-- it went by before (Sound.edmaFirst). Then both counted over those
-- tracks, so a whole artist's keys can be read at a glance. It reads
-- the documents kept from the analysis; no file is read and nothing
-- is written.
keysLike :: Settings -> String -> IO ()
keysLike s word' = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  exec db "create temporary table key_like (word text)"
  copyIn db "key_like (word)" [ [ Just (text word') ] ]
  found <-
    rows db $
      "select distinct on (t.audio_id) coalesce(t.artist, '?') || ' - ' || coalesce(t.title, '?') || coalesce(' (' || t.album || ')', ''), sd.detail::text\
      \ from tracks t join files f on f.path = t.path join sound sd on sd.audio_id = t.audio_id and sd.state = 'analysed' and sd.detail is not null\
      \ cross join key_like k\
      \ where f.stage = 'probed' and (t.artist ilike '%' || k.word || '%' or t.album ilike '%' || k.word || '%' or t.title ilike '%' || k.word || '%')\
      \ order by t.audio_id, t.path limit "
        <> int (listed s)
  let read' = [ (untext name, said, chordsSaid doc) | [ Just name, Just d ] <- found, Just doc <- [ Json.parse d ], let said = keysSaid doc ]
      named k = untext (tonicSaid k) <> " " <> untext (modeSaid k) <> maybe "" (\w -> ", " <> untext (camelot w)) (wheelOf (tonicSaid k) (modeSaid k))
      one k = untext (who k) <> ": " <> untext (tonicSaid k) <> " " <> untext (modeSaid k) <> maybe "" (\d -> " " <> showFFloat (Just 2) d "") (sure k)
      agreed said k = length [ () | o <- said, wheelOf (tonicSaid o) (modeSaid o) == wheelOf (tonicSaid k) (modeSaid k) ]
      tally picks = sortOn (\(n, k) -> (negate n, k)) [ (length g, k) | g@(k : _) <- groupRuns (sortOn id picks) ]
      groupRuns [] = []
      groupRuns (x : xs) = let (same', rest) = span (== x) xs in (x : same') : groupRuns rest
      counted picks = joined' [ k <> " " <> show n | (n, k) <- tally picks ]
      joined' [] = "none"
      joined' (w : ws) = w <> concatMap (", " <>) ws
  when (null read') (putStrLn ("no analysed track has \"" <> word' <> "\" in its artist, album or title"))
  forM_ (sortOn (\(n, _, _) -> n) read') $ \(name, said, chords) -> do
    putStrLn name
    putStrLn ("  gone by: " <> maybe "no estimate" (\k -> named k <> " (" <> show (agreed said k) <> " of " <> show (length said) <> " estimates)") (chosenKey said))
    putStrLn ("  " <> joined' (map one said) <> maybe "" (\c -> "; chords: " <> untext (tonicSaid c) <> " " <> untext (modeSaid c)) chords)
  unless (null read') $ do
    putStrLn ""
    putStrLn (show (length read') <> " tracks")
    putStrLn ("  by agreement (now):   " <> counted [ named k | (_, said, _) <- read', Just k <- [ chosenKey said ] ])
    putStrLn ("  EDMA first (before):  " <> counted [ named k | (_, said, _) <- read', Just k <- [ edmaFirst said ] ])
    putStrLn ("  by the chords:        " <> counted [ untext (tonicSaid c) <> " " <> untext (modeSaid c) | (_, _, Just c) <- read' ])
    putStrLn ("  all estimates agree on " <> show (length [ () | (_, said, _) <- read', Just k <- [ chosenKey said ], length said > 1, agreed said k == length said ]) <> " of them")

-- | The verdicts counted, how far the stage has got, and the suspect
-- files with why each is one and what AcoustID would call it instead.
suspects :: Settings -> IO ()
suspects s = do
  db <- Psql.open (psqlPath s) (database s)
  mapM_ (exec db) schema
  let out = putStrLn . untext
  byVerdict <- rows db "select verdict, count(*) from verdicts group by verdict order by verdict"
  forM_ byVerdict $ \r -> out ("files " <> B.unwords [ v | Just v <- r ])
  progress <-
    rows
      db
      "select (select count(distinct t.audio_id) from tracks t join files f on f.path = t.path where f.stage = 'probed'),\
      \ (select count(*) from prints where state = 'printed'),\
      \ (select count(*) from asked where state = 'answered'),\
      \ (select count(distinct t.mb_recording) from tracks t join files f on f.path = t.path where f.stage = 'probed' and t.mb_recording <> ''),\
      \ (select count(*) from recordings where state <> 'failed')"
  forM_ progress $ \case
    [ Just sounds, Just printed', Just asked', Just ids, Just known ] -> do
      out ("sounds " <> sounds <> ", fingerprinted " <> printed' <> ", AcoustID asked about " <> asked')
      out ("recording ids in the tags " <> ids <> ", MusicBrainz asked about " <> known)
    _ -> pure ()
  albumProgress <-
    rows
      db
      "select (select count(distinct t.mb_release_group) from tracks t join files f on f.path = t.path where f.stage = 'probed' and t.mb_release_group <> ''),\
      \ (select count(*) from albums where state <> 'failed'),\
      \ (select count(*) from albums where state = 'known' and tracks is not null)"
  forM_ albumProgress $ \case
    [ Just groups, Just askedOf, Just counted ] -> out ("albums in the tags " <> groups <> ", MusicBrainz asked about " <> askedOf <> ", with a first release to count " <> counted)
    _ -> pure ()
  found <-
    rows db $
      "select v.path, v.reasons, t.artist, t.title, t.album, r.title, r.note,\
      \ (select string_agg(distinct coalesce(h.artist, '?') || ' - ' || coalesce(h.title, '?') || ' [' || h.mb_recording || ']', '; ')\
      \ from heard_as h where h.audio_id = t.audio_id and h.score >= "
        <> B.pack (showFFloat (Just 2) strong "")
        <> " and h.mb_recording <> '' and h.mb_recording <> lower(coalesce(t.mb_recording, ''))\
           \ and (h.seconds is null or t.duration_ms is null or abs(h.seconds * 1000 - t.duration_ms) <= 4000))\
           \ from verdicts v join tracks t on t.path = v.path left join recordings r on r.mb_recording = t.mb_recording\
           \ where v.verdict = 'suspect' order by v.path limit "
        <> int (listed s)
  forM_ found $ \case
    [ Just path, why, artistOf, titleOf, albumName, theirTitle, theirNote, others ] -> do
      out ""
      out path
      out ("  tagged as: " <> fromMaybe "?" artistOf <> " - " <> fromMaybe "?" titleOf <> maybe "" (\a -> " (" <> a <> ")") albumName)
      forM_ theirTitle (\t -> out ("  MusicBrainz calls that recording: " <> t <> maybe "" (\n -> " (" <> n <> ")") theirNote))
      forM_ why (\w -> unless (B.null w) (out ("  why: " <> w)))
      forM_ others (\o -> out ("  AcoustID knows a sound this long as: " <> o))
    _ -> pure ()
  Psql.close db
