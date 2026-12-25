-- | Putting new music into the library.
--
-- THIS IS THE ONE PART OF THE CATALOG THAT WRITES TO THE MUSIC. Every
-- other stage only reads it. This one is off stopAt three directories
-- are named, and it writes in those three and nowhere else.
--
-- It does what the owner did by hand for every batch of new music
-- stopAt 2026-12-24: MusicBrainz Picard moved files out of a queue
-- directory into a "renamed" directory under names made from their
-- tags, and a shell script, music.sh, copied them from there into the
-- library with a checksum in each name. Name says what the names are.
--
--   TAKE IN   Every audio file under the queue that has been left
--             alone for a while is read for its tags (Probe) and moved
--             to the renamed directory under Picard's name. A name
--             already taken there gets " (1)", " (2)", as Picard gave
--             it. A file whose tags cannot name it stays in the queue,
--             and the reason is kept (table `shelved`) and said.
--
--             With `dIdentify` (Identify, and the catalog gives it
--             whenever it has fpcalc, an AcoustID key and a contact for
--             MusicBrainz) the tags are not what names a file. The
--             files of a folder are placed by their sound, each on a
--             track of a release, and a file whose tags do not already
--             say exactly that is written out again with the tags that
--             do (`dRetag`): into the renamed directory, under a
--             temporary name, never over the download. The new file is
--             read back, and it replaces the download only if its sound
--             is the download's to the last packet, a FLAC's decoded
--             audio is the same, and its tags give the name it was
--             written under. Without `dIdentify` nothing is looked up
--             and no tag is written: a file is named from the tags it
--             arrives with, as it was until 2026-12-25.
--
--   SHELVE    Every file under the renamed directory whose name ends
--             in "~", eight hex digits and an extension is copied into
--             the same folder of the library, as music.sh copied it:
--             its CRC-32 is taken (or read from the folder's
--             `.checksums`, where it is kept), the copy is named
--             "name_~crc.ext", written beside its place under a
--             temporary name, read back and its checksum compared, and
--             only then given its name. The folder's `.checksums` in
--             the library gets a line for it, and `.sync_log` at the
--             library's root a line as music.sh wrote it. A file whose
--             copy is already there is passed over; one whose checksum
--             is already in that library folder's `.checksums` under
--             another name is a duplicate, and is not copied. The file
--             in the renamed directory is left where it is, as music.sh
--             left it.
--
-- WHAT IS NOT AS IT WAS. music.sh took its cached checksum from the
-- first line of `.checksums` that had the file's name anywhere in it,
-- so "x.mp3" could be given the checksum of "01 x.mp3"; here the name
-- must be the whole of the line's name. music.sh wrote a line to
-- `.sync_log` and its console log for every duplicate on every run;
-- here a duplicate is told once (Catalog). There is no console log:
-- the journal is it. And a file changed within the last two minutes is
-- left for the next pass, so a download still being written is never
-- taken half way.
--
-- Nothing is ever deleted from the library, and nothing in it is
-- written over: a copy goes to a name that is not there, or it is not
-- made.
--
-- THE RENAMED COPY. With `dRemove` (off unless asked for), a file in
-- the renamed directory is removed once it is certain the library
-- holds it: the two files are read side by side, and the renamed one
-- is removed only if every byte is the same. A checksum is not taken
-- as proof for this. The file compared with is the copy just made, the
-- copy that was already there, or, for a duplicate, the library file
-- the folder's `.checksums` names for that checksum. A file that
-- differs, or whose twin cannot be read, stays.
--
-- THE SAME SOUND UNDER OTHER BYTES. music.sh told two files apart by
-- the checksum of the whole file, which changes with every edit of a
-- tag. A track saved three times with its tags rewritten in between
-- was three files to it, and all three went into the library: the
-- owner's has albums with every track three times over, and on
-- 2026-12-24 a dry run found 1,204 more such copies about to go in.
-- So before a file is copied its audio is identified the way the
-- catalog identifies every file (Probe: a hash of the encoded sound,
-- which no tag touches), and when the library already holds that
-- sound the file is not copied (`dSameSound`). It is told once, with
-- where the sound is, and it stays in the renamed directory: it is not
-- the same bytes, so `dRemove` never takes it. The library's copy
-- keeps its own tags.
--
-- AND THE SAME AUDIO ENCODED AGAIN. On blade that caught 66 of the
-- first 795 files read, and the owner's three saves of one track were
-- still all to be copied: they are three encodings, different packets
-- and so different audio ids, of what may be one piece of audio. A
-- FLAC says what its decoded audio is in its first bytes (Flac), so a
-- FLAC is also not copied when the library, or this run, already has
-- a FLAC of the same decoded audio. A 16 bit and a 24 bit release of
-- a recording are different audio and are both copied; so are a FLAC
-- and an MP3 of it, and two different rips.
--
-- TAGS THE SOUND CONTRADICTS. The renamed directory also holds what
-- Picard put there, and Picard gave one album's names to other
-- players' recordings (Identify). So with `dCheck` a file is asked
-- about before it is copied: when AcoustID knows its sound as other
-- recordings than the one its tags name, it is held where it is and
-- said, and moving it back to the queue has it named from its sound.
-- A file AcoustID does not know is copied on its tags, unless other
-- files in the folder share its name (Picard's " (1)", " (2)"), in
-- which case it is held too: several files under one name that
-- cannot be told apart by sound are not put in the library.
--
-- WHAT IS REMEMBERED. A file that was held is not fingerprinted and
-- asked about again on every pass (`dHeld`). It is tried again when
-- it changes, and the catalog forgets the lot when it starts, so a
-- restart tries everything once more.
--
-- THE BUDGET. Reading whole files that this run did not bring in
-- itself, to take a checksum the folder's `.checksums` does not have
-- or to compare a file with its copy, is done for `dBudget` seconds a
-- pass and no longer. A renamed directory with years of files in it is
-- worked through over many passes and never holds up the walk; the
-- files not reached are counted as waiting. (On a dry run nothing is
-- kept, so the same files wait every pass.)
module Nixtune.Catalog.Shelve
  ( Places (..)
  , Does (..)
  , Fate (..)
  , Placed (..)
  , Checked (..)
  , Note (..)
  , Tally (..)
  , shelve
  , ready
  , fateWord
  , cacheLines
  , (</>)
  , folderOf
  , nameOf
  , tryIO
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Char (isDigit)
import Data.List (isPrefixOf, partition, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (getZonedTime)
import Nixtune.Catalog.Crc (crcOfFile)
import Nixtune.Catalog.Ask (Release (..), Slot (..))
import Nixtune.Catalog.Flac (pcmKey)
import Nixtune.Catalog.Identify (Pick (..), retaggable, taggedBy, tagsToWrite)
import Nixtune.Catalog.Name (Named (..), Tagged (..), inPattern, named, shelfName, taggedFrom)
import Nixtune.Catalog.Probe (Facts (..))
import Nixtune.Catalog.Walk (Found (..), walk)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeFile, renameFile)

-- | The three directories.
data Places = Places
  { pQueue :: !FilePath
  -- ^ where new music is put
  , pRenamed :: !FilePath
  -- ^ where it is moved to under Picard's name
  , pLibrary :: !FilePath
  -- ^ where it is copied to with its checksum in its name
  }
  deriving stock (Eq, Show)

-- | What the stage is given to work with.
data Does = Does
  { dPause :: !(IO ())
  -- ^ called between directories and before every copy, which is where
  -- the stage is paced
  , dSay :: !(String -> IO ())
  , dProbe :: !(FilePath -> IO (Either String Facts))
  , dDry :: !Bool
  -- ^ say what would be done, and write nothing at all
  , dSettle :: !Integer
  -- ^ seconds a file has to have been left alone
  , dRemove :: !Bool
  -- ^ remove a file from the renamed directory once the library holds
  -- the same bytes
  , dSameSound :: !(Maybe (Facts -> Maybe BS.ByteString -> IO (Maybe (FilePath, Bool))))
  -- ^ where in the library a file's sound already is, from what a
  -- probe read of it and the key of its decoded audio (Flac), and
  -- whether it is the decoded audio and not the encoded sound that is
  -- the same; with nothing here files are told apart by checksum
  -- alone, as music.sh told them
  , dAlready :: !(M.Map FilePath FilePath)
  -- ^ renamed files found on an earlier pass to hold a sound the
  -- library has, with where; they are not read again while that file
  -- is there
  , dBudget :: !Integer
  -- ^ seconds a pass may spend reading whole files it did not bring in
  -- itself
  , dIdentify :: !(Maybe ([(FilePath, Facts)] -> IO [(FilePath, Placed)]))
  -- ^ place the files of one queue folder by their sound; with nothing
  -- here a file is named from the tags it arrives with
  , dRetag :: !(FilePath -> FilePath -> [(String, String)] -> IO (Either String ()))
  -- ^ write a file out again, to the second path, with these tags and
  -- the same sound
  , dCheck :: !(Maybe (FilePath -> Facts -> IO Checked))
  -- ^ whether a renamed file's sound is what its tags say
  , dHeld :: !(M.Map FilePath (Integer, String))
  -- ^ the files held on an earlier pass: when, and why. One that has
  -- not changed since is held for the same reason with nothing read
  }

-- | What identifying a queue file came to.
data Placed
  = Placed !Pick
  -- ^ its sound is this track of this release
  | ByTags !String
  -- ^ its sound is not known to anybody, so its tags name it if they
  -- can; the words say so in the journal
  | NoName !String
  -- ^ it cannot be named, and why
  | Later !String
  -- ^ it could not be asked about just now

-- | What asking about a renamed file's sound came to.
data Checked
  = Agrees
  | Contradicted !String
  -- ^ its sound is something else, and what
  | Unknown
  -- ^ nobody knows its sound
  | NotNow !String

data Fate = Shelved | Duplicate | SameSound | Held | Failed
  deriving stock (Eq, Ord, Show)

fateWord :: Fate -> String
fateWord = \case
  Shelved -> "shelved"
  Duplicate -> "duplicate"
  SameSound -> "same_sound"
  Held -> "held"
  Failed -> "failed"

-- | What became of one file.
data Note = Note
  { nPath :: !FilePath
  -- ^ where it was found: in the queue for a file held there, in the
  -- renamed directory for the rest
  , nCameFrom :: !(Maybe FilePath)
  -- ^ where in the queue it was taken from, when this run took it
  , nFate :: !Fate
  , nReason :: !String
  , nAs :: !(Maybe FilePath)
  -- ^ what it is in the library
  , nCrc :: !(Maybe String)
  }
  deriving stock (Eq, Show)

data Tally = Tally
  { tTaken :: !Int
  -- ^ moved from the queue to the renamed directory
  , tCopied :: !Int
  , tDuplicate :: !Int
  , tThere :: !Int
  -- ^ already in the library
  , tHeld :: !Int
  , tFailed :: !Int
  , tPassed :: !Int
  -- ^ in the renamed directory under a name music.sh did not take
  , tSettling :: !Int
  -- ^ changed too lately to touch
  , tRemoved :: !Int
  -- ^ removed from the renamed directory, the library holding the same
  -- bytes
  , tSameSound :: !Int
  -- ^ not copied, the library holding the same sound under other bytes
  , tWaiting :: !Int
  -- ^ in the renamed directory with no checksum yet, and not reached
  -- within this pass's budget
  , tDoubted :: !Int
  -- ^ held in the renamed directory, the sound not being what the tags
  -- say
  , tLater :: !Int
  -- ^ could not be asked about on this pass
  , tRetagged :: !Int
  -- ^ taken in with their tags written from what their sound is
  }
  deriving stock (Eq, Show)

(</>) :: FilePath -> FilePath -> FilePath
a </> b
  | null b = a
  | null a = b
  | last a == '/' = a <> b
  | otherwise = a <> "/" <> b

folderOf, nameOf :: FilePath -> FilePath
folderOf p = case break (== '/') (reverse p) of
  (_, '/' : rest) -> reverse rest
  _ -> ""
nameOf = reverse . takeWhile (/= '/') . reverse

-- | A path below a directory, without the directory.
below :: FilePath -> FilePath -> FilePath
below dir p = let d = if not (null dir) && last dir == '/' then dir else dir <> "/" in if d `isPrefixOf` p then drop (length d) p else p

inside :: FilePath -> FilePath -> Bool
inside outer inner = (trail outer) `isPrefixOf` (trail inner)
  where
    trail d = if not (null d) && last d == '/' then d else d <> "/"

tryIO :: IO a -> IO (Either String a)
tryIO act = either (\(e :: IOException) -> Left (show e)) Right <$> try act

-- | Whether the stage can run, or why not. Nothing is done at all
-- unless every one of these holds.
ready :: Bool -> Places -> IO (Either String ())
ready dry p = do
  let dirs = [ ("the queue", pQueue p), ("the renamed directory", pRenamed p), ("the library", pLibrary p) ]
  there <- mapM (doesDirectoryExist . snd) dirs
  locked <- doesFileExist (pLibrary p </> ".dedupe.lock")
  let nested = [ a <> " and " <> b | (i, (a, x)) <- numbered dirs, (j, (b, y)) <- numbered dirs, i < j, inside x y || inside y x ]
  case () of
    _ | (what, dir) : _ <- [ d | (d, False) <- zip dirs there ] -> pure (Left (what <> ", " <> dir <> ", is not there"))
      | n : _ <- nested -> pure (Left (n <> " are the same directory or one is inside the other"))
      | locked -> pure (Left ("music.sh's lock, " <> (pLibrary p </> ".dedupe.lock") <> ", is there, so music.sh is taken to be running. If it is not, delete that file"))
      | dry -> pure (Right ())
      | otherwise -> do
          cannot <- mapM writable dirs
          pure $ case [ w | Just w <- cannot ] of
            w : _ -> Left w
            [] -> Right ()
  where
    numbered = zip [ 0 :: Int .. ]
    writable (what, dir) = do
      let mark = dir </> ".nixtune-shelve-writable"
      r <- tryIO (BS.writeFile mark "" >> removeFile mark)
      pure (either (\e -> Just (what <> ", " <> dir <> ", cannot be written to by this account: " <> e)) (const Nothing) r)

-- | The lines of a `.checksums` file: a checksum, two spaces, a name.
cacheLines :: Text -> [(Text, Text)]
cacheLines = concatMap line . T.lines
  where
    line l = case T.splitAt 8 l of
      (crc, rest)
        | T.length crc == 8
        , Just name <- T.stripPrefix "  " rest
        , not (T.null name) ->
            [ (crc, name) ]
      _ -> []

readCache :: FilePath -> IO [(Text, Text)]
readCache path = either (const []) (cacheLines . decodeUtf8With lenientDecode) <$> tryIO (BS.readFile path)

appendLine :: FilePath -> Text -> IO ()
appendLine path l = void (tryIO (BS.appendFile path (encodeUtf8 (l <> "\n"))))

copyFile' :: FilePath -> FilePath -> IO (Either String ())
copyFile' from to = tryIO (BL.readFile from >>= BL.writeFile to)

seconds :: IO Integer
seconds = floor <$> getPOSIXTime

-- | One run of the stage: take in, then shelve. The answer is why
-- nothing was done, or the count and what became of each file that was
-- not simply already in the library.
shelve :: Does -> Places -> IO (Either String (Tally, [Note]))
shelve does p = do
  can <- ready (dDry does) p
  case can of
    Left why -> pure (Left why)
    Right () -> do
      tally <- newIORef (Tally 0 0 0 0 0 0 0 0 0 0 0 0 0 0)
      notes <- newIORef []
      cameFrom <- newIORef M.empty
      takeIn does p tally notes cameFrom
      origins <- readIORef cameFrom
      putAway does p tally notes origins
      t <- readIORef tally
      ns <- readIORef notes
      pure (Right (t, reverse ns))

note :: IORef [Note] -> Note -> IO ()
note notes n = modifyIORef' notes (n :)

-- | The queue, into the renamed directory under Picard's names. A
-- folder is taken as a whole, because its files are placed together,
-- and it is left alone while any file in it is still being written.
takeIn :: Does -> Places -> IORef Tally -> IORef [Note] -> IORef (M.Map FilePath FilePath) -> IO ()
takeIn does p tally notes cameFrom = void (walk (encodeUtf8 (T.pack (pQueue p))) (dPause does) visit)
  where
    count f = modifyIORef' tally f
    pathOf f = T.unpack (decodeUtf8With lenientDecode (fPath f))
    hold path why = do
      count (\t -> t { tHeld = tHeld t + 1 })
      note notes (Note path Nothing Held why Nothing Nothing)
    failed path why = do
      count (\x -> x { tFailed = tFailed x + 1 })
      note notes (Note path Nothing Failed why Nothing Nothing)
    visit files = do
      t <- seconds
      let sorted = sortOn fPath files
          remembered f = case M.lookup (pathOf f) (dHeld does) of
            Just (at, _) -> fMtime f <= at
            Nothing -> False
          (known, fresh) = partition remembered sorted
      if any (\f -> t - fMtime f < dSettle does) sorted
        then count (\x -> x { tSettling = tSettling x + length sorted })
        else do
          forM_ known (\f -> hold (pathOf f) (maybe "" snd (M.lookup (pathOf f) (dHeld does))))
          probed <- mapM (\f -> (,) (pathOf f) <$> dProbe does (pathOf f)) fresh
          forM_ [ (path, e) | (path, Left e) <- probed ] (\(path, e) -> hold path ("it could not be read: " <> e))
          let good = [ (path, fs) | (path, Right fs) <- probed ]
          placed <- case dIdentify does of
            Just identify | not (null good) -> identify good
            _ -> pure []
          forM_ good $ \(path, fs) -> case (dIdentify does, lookup path placed) of
            (Nothing, _) -> byTags path fs ""
            (Just _, Just (Placed pick)) -> bySound path fs pick
            (Just _, Just (ByTags why)) -> byTags path fs why
            (Just _, Just (NoName why)) -> hold path why
            (Just _, Just (Later why)) -> later path why
            (Just _, Nothing) -> later path "it was not asked about"
    later path why = do
      count (\x -> x { tLater = tLater x + 1 })
      dSay does ("shelve: " <> below (pQueue p) path <> " waits for the next pass: " <> why)
    -- Named from the tags it came with.
    byTags path fs why = case named (taggedFrom fs path) of
      Left e -> hold path (if null why then e else why <> ", and its tags cannot name it: " <> e)
      Right n -> place path fs n Nothing why
    -- Named from what its sound is.
    bySound path fs pick =
      let ext = T.takeWhileEnd (/= '.') (T.pack path)
          tagged = taggedBy pick ext
          r = pRelease pick
          already = taggedFrom fs path == tagged && (lower <$> mbRelease fs) == Just (relId r)
          what = T.unpack (fromMaybe "?" (tArtist tagged) <> " - " <> fromMaybe "?" (tTitle tagged) <> ", track " <> T.pack (show (sPosition (pSlot pick))) <> " of " <> fromMaybe "?" (tAlbum tagged))
       in case named tagged of
            Left e -> hold path ("its sound is " <> what <> ", which cannot name it: " <> e)
            Right n
              | already -> place path fs n Nothing ""
              | not (retaggable ext) -> hold path ("its sound is " <> what <> ", its tags do not say so, and tags cannot be written to a ." <> T.unpack ext <> " file here. Tag it and it is taken in")
              | otherwise -> place path fs n (Just (tagsToWrite pick ext, tagged)) what
    lower = encodeUtf8 . T.toLower . decodeUtf8With lenientDecode
    place path fs n rewrite why = do
      let dir = foldl (</>) (pRenamed p) (map T.unpack (nDirs n))
          wanted = dir </> T.unpack (nFile n)
      -- A file of that name that is this very sound is a second copy
      -- of the download, and is not taken in beside it as " (1)".
      -- (Only when files are named from their sound: without that, it
      -- is as Picard did it.)
      twin <- do
        there <- doesFileExist wanted
        if there && maybe False (const True) (dIdentify does) then either (const Nothing) (Just . audioId) <$> dProbe does wanted else pure Nothing
      free <- firstFree dir (T.unpack (nFile n))
      case free of
        _ | twin == Just (audioId fs) -> hold path ("the renamed directory already has this sound, as " <> below (pRenamed p) wanted)
        Nothing -> hold path ("a hundred files are already called " <> T.unpack (nFile n) <> " in " <> dir)
        Just target
          | dDry does -> do
              dSay does ("shelve: [WOULD TAKE IN] " <> below (pQueue p) path <> " -> " <> below (pRenamed p) target <> said)
              taken
          | otherwise -> do
              moved <- case rewrite of
                Nothing -> move path dir target
                Just (tags, tagged) -> rewritten path fs dir target tags tagged
              case moved of
                Left e -> failed path ("it could not be taken in as " <> target <> ": " <> e)
                Right () -> do
                  dSay does ("shelve: took in " <> below (pQueue p) path <> " as " <> below (pRenamed p) target <> said)
                  modifyIORef' cameFrom (M.insert target path)
                  taken
      where
        said = case (rewrite, why) of
          (Just _, _) -> " (tags written: " <> why <> ")"
          (Nothing, "") -> ""
          (Nothing, _) -> " (" <> why <> ")"
        taken = count (\x -> x { tTaken = tTaken x + 1, tRetagged = tRetagged x + maybe 0 (const 1) rewrite })
    -- Write the file out with its new tags beside where it is going,
    -- read that back, and only then let it take the download's place.
    rewritten path fs dir target tags tagged = do
      let tmp = target <> ".tmp"
          give e = tryIO (removeFile tmp) >> pure (Left e)
      made <- tryIO (createDirectoryIfMissing True dir)
      case made of
        Left e -> pure (Left e)
        Right () -> do
          wrote <- dRetag does path tmp tags
          case wrote of
            Left e -> give ("its tags could not be written: " <> e)
            Right () -> do
              back <- dProbe does tmp
              was <- pcmKey path
              is <- pcmKey tmp
              case back of
                Left e -> give ("the file with its tags written could not be read back: " <> e)
                Right now
                  | audioId now /= audioId fs -> give "the file with its tags written does not hold the same sound, so the download was left as it is"
                  | was /= is -> give "the file with its tags written does not decode to the same audio, so the download was left as it is"
                  | taggedFrom now target /= tagged -> give "the tags did not read back as they were written, so the download was left as it is"
                  | otherwise -> do
                      placed <- tryIO (renameFile tmp target)
                      case placed of
                        Left e -> give e
                        Right () -> do
                          gone <- tryIO (removeFile path)
                          case gone of
                            Left e -> dSay does ("shelve: " <> path <> " is in the renamed directory with its tags written and could not be removed from the queue: " <> e)
                            Right () -> pure ()
                          pure (Right ())

-- | The first of "name.ext", "name (1).ext", "name (2).ext" that is
-- not there.
firstFree :: FilePath -> FilePath -> IO (Maybe FilePath)
firstFree dir file = go (0 :: Int)
  where
    (txe, mets) = break (== '.') (reverse file)
    stem = reverse (drop 1 mets)
    ext = reverse txe
    candidate n = dir </> (if n == 0 then file else stem <> " (" <> show n <> ")." <> ext)
    go n
      | n > 99 = pure Nothing
      | otherwise = do
          taken <- doesPathExist (candidate n)
          if taken then go (n + 1) else pure (Just (candidate n))

-- | Move a file. On one file system that is a rename. Across two it is
-- a copy that is read back and compared before the original is
-- removed.
move :: FilePath -> FilePath -> FilePath -> IO (Either String ())
move from dir to = do
  made <- tryIO (createDirectoryIfMissing True dir)
  case made of
    Left e -> pure (Left e)
    Right () -> do
      renamed <- tryIO (renameFile from to)
      case renamed of
        Right () -> pure (Right ())
        Left _ -> do
          let tmp = to <> ".tmp"
          copied <- copyFile' from tmp
          was <- crcOfFile from
          is <- crcOfFile tmp
          case (copied, was, is) of
            (Right (), Right a, Right b) | a == b -> do
              done <- tryIO (renameFile tmp to >> removeFile from)
              pure done
            (Left e, _, _) -> tryIO (removeFile tmp) >> pure (Left e)
            _ -> tryIO (removeFile tmp) >> pure (Left "the copy did not read back the same")

-- | The renamed directory, into the library with checksums in the
-- names. music.sh's main loop.
putAway :: Does -> Places -> IORef Tally -> IORef [Note] -> M.Map FilePath FilePath -> IO ()
putAway does p tally notes origins = do
  began <- seconds
  heard <- newIORef M.empty
  void (walk (encodeUtf8 (T.pack (pRenamed p))) (dPause does) (visit heard (began + dBudget does)))
  where
    count f = modifyIORef' tally f
    -- Whether the library has a file's sound already: where, or the
    -- sound's id for a new one, or that there was no time to read it.
    sounding heard stopAt path = case dSameSound does of
      Nothing -> pure (Right [])
      Just known -> do
        before <- maybe (pure False) doesFileExist (M.lookup path (dAlready does))
        t <- seconds
        case M.lookup path (dAlready does) of
          Just there | before -> pure (Left (Just (there, False)))
          _ | t >= stopAt, M.notMember path origins -> pure (Left Nothing)
          _ -> do
            facts <- dProbe does path
            case facts of
              -- A file that cannot be read for its sound is told apart
              -- by its checksum, as it always was.
              Left _ -> pure (Right [])
              Right fs -> do
                pcm <- pcmKey path
                so <- readIORef heard
                let keys = audioId fs : [ "pcm:" <> k | Just k <- [ pcm ] ]
                    mine = case (M.lookup (audioId fs) so, pcm >>= \k -> M.lookup ("pcm:" <> k) so) of
                      (Just there, _) -> Just (there, False)
                      (_, Just there) -> Just (there, True)
                      _ -> Nothing
                theirs <- maybe (known fs pcm) (pure . Just) mine
                pure (maybe (Right keys) (Left . Just) theirs)
    -- Remove a renamed file the library holds byte for byte. `mine`
    -- is whether this run made the library's copy.
    settle stopAt mine path twin = when (dRemove does) $ do
      t <- seconds
      when (mine || t < stopAt) $
        if dDry does
          then count (\x -> x { tRemoved = tRemoved x + 1 })
          else do
            dPause does
            same <- sameBytes path twin
            when same $ do
              gone <- tryIO (removeFile path)
              case gone of
                Right () -> count (\x -> x { tRemoved = tRemoved x + 1 })
                Left e -> dSay does ("shelve: " <> path <> " is in the library byte for byte and could not be removed: " <> e)
    -- The name Picard's " (1)", " (2)" were added to.
    shared name = case break (== '.') (reverse name) of
      (txe, '.' : mets) -> case mets of
        ')' : more | (_ : _, '(' : ' ' : stem) <- span isDigit more -> reverse stem <> "." <> reverse txe
        _ -> name
      _ -> name
    doubt path why = do
      count (\x -> x { tDoubted = tDoubted x + 1 })
      note notes (Note path (M.lookup path origins) Held why Nothing Nothing)
    -- Whether a file may be copied, as far as its sound goes. One this
    -- run named from its sound has been asked about already.
    checked stopAt crowded f path = case dCheck does of
      Nothing -> pure True
      Just _ | M.member path origins -> pure True
      Just check -> case M.lookup path (dHeld does) of
        Just (at, why) | fMtime f <= at -> doubt path why >> pure False
        _ -> do
          t <- seconds
          if t >= stopAt
            then count (\x -> x { tWaiting = tWaiting x + 1 }) >> pure False
            else do
              facts <- dProbe does path
              case facts of
                Left _ -> pure True
                Right fs -> do
                  answer <- check path fs
                  case answer of
                    Agrees -> pure True
                    Unknown
                      | crowded -> doubt path "other files in this folder have its name with a number after it, and AcoustID does not know its sound, so it cannot be told which of them is what the name says" >> pure False
                      | otherwise -> pure True
                    Contradicted what -> doubt path ("its tags are wrong: its sound is " <> what <> ". Move it back to the queue and it is named from its sound") >> pure False
                    NotNow _ -> count (\x -> x { tWaiting = tWaiting x + 1 }) >> pure False
    visit _ _ [] = pure ()
    visit heard stopAt files@(first : _) = do
      let dir = folderOf (T.unpack (decodeUtf8With lenientDecode (fPath first)))
          rel = below (pRenamed p) dir
          relDir = if dir == pRenamed p || rel == dir then "" else rel
          destDir = pLibrary p </> relDir
      known <- M.fromListWith (\_ old -> old) . map (\(c, n) -> (n, c)) . reverse <$> readCache (dir </> ".checksums")
      shelvedCrcs <- newIORef . M.fromListWith (\_ old -> old) . reverse =<< readCache (destDir </> ".checksums")
      shelvedNames <- newIORef . S.fromList . either (const []) id =<< tryIO (listDirectory destDir)
      let together = M.fromListWith (+) [ (shared (nameOf (T.unpack (decodeUtf8With lenientDecode (fPath f)))), 1 :: Int) | f <- files ]
      forM_ (sortOn fPath files) $ \f -> do
        let path = T.unpack (decodeUtf8With lenientDecode (fPath f))
            name = nameOf path
            crowded = M.findWithDefault 1 (shared name) together > 1
        if not (inPattern (T.pack name))
          then count (\x -> x { tPassed = tPassed x + 1 })
          else do
            t <- seconds
            let cached = case M.lookup (T.pack name) known of
                  Just c | T.length c == 8 -> Just (T.unpack c)
                  _ -> Nothing
            case cached of
              Nothing | t - fMtime f < dSettle does, M.notMember path origins -> count (\x -> x { tSettling = tSettling x + 1 })
              Nothing | t >= stopAt, M.notMember path origins -> count (\x -> x { tWaiting = tWaiting x + 1 })
              _ -> do
                crc <- case cached of
                  Just c -> pure (Right c)
                  Nothing -> do
                    fresh <- crcOfFile path
                    forM_ fresh $ \c -> unless (dDry does) (appendLine (dir </> ".checksums") (T.pack c <> "  " <> T.pack name))
                    pure fresh
                case crc of
                  Left e -> do
                    count (\x -> x { tFailed = tFailed x + 1 })
                    note notes (Note path (M.lookup path origins) Failed ("its checksum could not be taken: " <> e) Nothing Nothing)
                  Right c -> do
                    let new = T.unpack (shelfName (T.pack c) (T.pack name))
                        dest = destDir </> new
                    names <- readIORef shelvedNames
                    crcs <- readIORef shelvedCrcs
                    if S.member new names
                      then count (\x -> x { tThere = tThere x + 1 }) >> settle stopAt False path dest
                      else
                        if M.member (T.pack c) crcs
                          then do
                            count (\x -> x { tDuplicate = tDuplicate x + 1 })
                            note notes (Note path (M.lookup path origins) Duplicate ("a file with its checksum, " <> c <> ", is already in " <> destDir) Nothing (Just c))
                            forM_ (M.lookup (T.pack c) crcs) (\twin -> settle stopAt False path (destDir </> T.unpack twin))
                          else do
                           sound <- sounding heard stopAt path
                           case sound of
                            Left Nothing -> count (\x -> x { tWaiting = tWaiting x + 1 })
                            Left (Just (there, decoded)) -> do
                              count (\x -> x { tSameSound = tSameSound x + 1 })
                              note notes (Note path (M.lookup path origins) SameSound ((if decoded then "the same audio, encoded differently, is already in the library as " else "its sound is already in the library as ") <> there) (Just there) (Just c))
                            Right audio -> do
                             may <- checked stopAt crowded f path
                             when may $ do
                              let taken = do
                                   modifyIORef' shelvedNames (S.insert new)
                                   modifyIORef' shelvedCrcs (M.insert (T.pack c) (T.pack new))
                                   forM_ audio (\a -> modifyIORef' heard (M.insert a dest))
                                   count (\x -> x { tCopied = tCopied x + 1 })
                              if dDry does
                               then dSay does ("shelve: [WOULD COPY] " <> below (pRenamed p) path <> " -> " <> (relDir </> new)) >> taken >> settle stopAt True path dest
                               else do
                                 dPause does
                                 copied <- copyIn path destDir dest c
                                 case copied of
                                   Left e -> do
                                     count (\x -> x { tFailed = tFailed x + 1 })
                                     note notes (Note path (M.lookup path origins) Failed e Nothing (Just c))
                                   Right () -> do
                                     appendLine (destDir </> ".checksums") (T.pack c <> "  " <> T.pack new)
                                     stamp <- formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" <$> getZonedTime
                                     appendLine (pLibrary p </> ".sync_log") (T.pack ("[" <> stamp <> "] COPY " <> below (pRenamed p) path <> " -> " <> (relDir </> new)))
                                     note notes (Note path (M.lookup path origins) Shelved "" (Just dest) (Just c))
                                     taken
                                     settle stopAt True path dest

-- | Whether two files hold the same bytes, read side by side. A file
-- that cannot be read is not the same as anything.
sameBytes :: FilePath -> FilePath -> IO Bool
sameBytes a b = do
  r <- tryIO $ do
    x <- BL.readFile a
    y <- BL.readFile b
    let same = x == y
    same `seq` pure same
  pure (r == Right True)

-- | Copy one file to its place in the library: to a temporary name
-- beside it, read back and compared, then renamed. A name that is
-- there is never written over.
copyIn :: FilePath -> FilePath -> FilePath -> String -> IO (Either String ())
copyIn from destDir dest crc = do
  let tmp = dest <> ".tmp"
  made <- tryIO (createDirectoryIfMissing True destDir)
  taken <- doesPathExist dest
  case made of
    Left e -> pure (Left ("its folder in the library could not be made: " <> e))
    Right ()
      | taken -> pure (Left (dest <> " is already there"))
      | otherwise -> do
          copied <- copyFile' from tmp
          case copied of
            Left e -> tryIO (removeFile tmp) >> pure (Left ("it could not be copied: " <> e))
            Right () -> do
              back <- crcOfFile tmp
              if back == Right crc
                then do
                  placed <- tryIO (renameFile tmp dest)
                  case placed of
                    Left e -> tryIO (removeFile tmp) >> pure (Left ("its copy could not be given its name: " <> e))
                    Right () -> pure (Right ())
                else do
                  void (tryIO (removeFile tmp))
                  pure (Left ("its copy read back with checksum " <> either id id back <> " and not " <> crc <> ", and was removed"))
