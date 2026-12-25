-- | The asking that Identify's placing rests on: fpcalc, AcoustID and
-- MusicBrainz, for the files of one queue folder (`placeFolder`) and
-- for one renamed file (`checkFile`). Shelve is handed these two and
-- knows nothing of the services.
--
-- HOW MUCH IS ASKED. Every file is fingerprinted and AcoustID is asked
-- about it once. MusicBrainz is asked for the releases of a file's
-- likeliest recording, and that answer has every track of each
-- release, so the other files of an album are answered by it too: a
-- file is not asked about when a release already in hand has its
-- recording and has at least half of the folder. A folder of loose
-- tracks is one question a file.
--
-- AcoustID is given a third of a second between questions and
-- MusicBrainz a second and a half. The verifier asks both from its own
-- thread at the same time (Verify.askAll), and MusicBrainz's own
-- answer to being asked too fast is waited out and asked again
-- (Ask.again).
module Nixtune.Catalog.Hear
  ( Ears (..)
  , ears
  , placeFolder
  , checkFile
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as M
import Data.Maybe (listToMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Nixtune.Catalog.Ask (Curl, Match (..), Medium (..), Named (..), Recording (..), Release (..), Slot (..), askRecordingAgain, askReleases, askSound, busyWaits, recordingUrl)
import Nixtune.Catalog.Identify (Heard (..), candidates, choose)
import Nixtune.Catalog.Print (Print (..))
import Nixtune.Catalog.Print qualified as Print
import Nixtune.Catalog.Probe (Facts (..), normal)
import Nixtune.Catalog.Shelve (Checked (..), Placed (..))
import Nixtune.Catalog.Verdict (strong)
import Nixtune.Catalog.Verify (Bench (..))

-- | What the asking needs. There is one only when all of it is set.
data Ears = Ears
  { eFpcalc :: !FilePath
  , eCurl :: !Curl
  , eKey :: !ByteString
  , eUser :: !(Maybe ByteString)
  , eReleases :: !(IORef (M.Map ByteString (Maybe [Release])))
  -- ^ what MusicBrainz has said about a recording, for as long as the
  -- catalog runs
  }

ears :: Bench -> IO (Maybe Ears)
ears b = case (bFpcalc b, bKey b, bMusicBrainz b) of
  (Just fpcalc, Just key, True) -> Just . Ears fpcalc (bCurl b) key (bUser b) <$> newIORef M.empty
  _ -> pure Nothing

untext :: ByteString -> String
untext = T.unpack . decodeUtf8With lenientDecode

-- | What AcoustID says a file's sound is.
hear :: Ears -> FilePath -> IO (Either String [Match])
hear e path = do
  taken <- Print.take' (eFpcalc e) path
  case taken of
    Left why -> pure (Left ("it could not be fingerprinted: " <> why))
    Right p -> do
      threadDelay 350000
      either (Left . ("AcoustID could not be asked: " <>)) Right <$> askSound (eCurl e) (eKey e) (eUser e) (Print.seconds p) (compact p)

-- | A recording as AcoustID names it, for saying.
calledBy :: [Match] -> ByteString -> String
calledBy matches ident = case [ n | m <- matches, n <- named m, recording n == ident ] of
  n : _ -> maybe "?" untext (nArtist n) <> " - " <> maybe "?" untext (nTitle n)
  [] -> untext ident

-- | The releases a recording is on, asked once.
releasesOf :: Ears -> ByteString -> IO (Either String (Maybe [Release]))
releasesOf e ident = do
  known <- M.lookup ident <$> readIORef (eReleases e)
  case known of
    Just answer -> pure (Right answer)
    Nothing -> do
      threadDelay 1500000
      answer <- askReleases busyWaits 1.5 (eCurl e) ident
      case answer of
        Right rs -> modifyIORef' (eReleases e) (M.insert ident rs) >> pure (Right rs)
        Left why -> pure (Left why)

has :: Release -> ByteString -> Bool
has r ident = or [ sRecording s == ident | m <- relMedia r, s <- mSlots m ]

-- | Place the files of one queue folder.
placeFolder :: Ears -> [(FilePath, Facts)] -> IO [(FilePath, Placed)]
placeFolder e files = do
  heard <- forM files $ \(path, fs) -> do
    matches <- hear e path
    pure (path, fs, matches)
  let seconds fs = (\ms -> (ms + 500) `div` 1000) <$> durationMs fs
      asked = [ (path, fs, ms, candidates (seconds fs) (mbRecording fs) ms) | (path, fs, Right ms) <- heard ]
      known = [ x | x@(_, _, _, _ : _) <- asked ]
      folder = length files
  -- The releases, asked for file by file until every file has one
  -- that is plainly its album, or has been asked about itself.
  let gather releases failures [] = pure (releases, failures)
      gather releases failures ((path, _, _, wanted) : rest) = do
        let holds r = length [ () | (_, _, _, theirs) <- known, any (has r) theirs ]
            settled = folder >= 2 && or [ holds r * 2 >= folder | r <- releases, any (has r) wanted ]
        if settled
          then gather releases failures rest
          else do
            answer <- firstKnown wanted
            case answer of
              Left why -> gather releases ((path, why) : failures) rest
              Right rs -> gather (releases <> [ r | r <- rs, relId r `notElem` map relId releases ]) failures rest
      firstKnown [] = pure (Right [])
      firstKnown (ident : more) = do
        answer <- releasesOf e ident
        case answer of
          Left why -> pure (Left why)
          Right (Just rs@(_ : _)) -> pure (Right rs)
          Right _ -> firstKnown (take 1 more)
  (releases, failures) <- gather [] [] known
  let (picked, _) = choose releases [ Heard path wanted (B.map toLower <$> mbRelease fs) (disc fs) (track fs) | (path, fs, _, wanted) <- known ]
      outcome (path, _, Left why) = (path, Later why)
      outcome (path, fs, Right ms) = case (lookup path picked, lookup path failures, candidates (seconds fs) (mbRecording fs) ms) of
        (Just pick, _, _) -> (path, Placed pick)
        (Nothing, Just why, _) -> (path, Later ("MusicBrainz could not be asked: " <> why))
        (Nothing, Nothing, []) -> (path, ByTags (if any ((>= strong) . score) ms then "AcoustID knows its sound only as recordings of another length" else "AcoustID does not know its sound"))
        (Nothing, Nothing, ident : _) -> (path, NoName ("its sound is " <> calledBy ms ident <> " (recording " <> untext ident <> "), which MusicBrainz has on no release, so there is no album to file it under"))
  pure (map outcome heard)

-- | Whether a renamed file's sound is what its tags say.
--
-- It is, when AcoustID gives the tagged recording for the sound; when
-- it gives a recording of the same title by the same artist, which is
-- how one performance entered twice in MusicBrainz looks; and when
-- the tagged id has since been merged into one AcoustID gives, which
-- MusicBrainz is asked about only if it has come to that.
checkFile :: Ears -> FilePath -> Facts -> IO Checked
checkFile e path fs = do
  matches <- hear e path
  case matches of
    Left why -> pure (NotNow why)
    Right ms -> do
      let given = [ n | m <- ms, score m >= strong, n <- named m ]
          ids = map recording given
          same n = case (title fs, artist fs, nTitle n, nArtist n) of
            (Just t, Just a, Just t', Just a') -> normal t == normal t' && normal a == normal a'
            _ -> False
          other = maybe "something AcoustID has no name for" (calledBy ms) (listToMaybe (candidates Nothing Nothing ms))
      case B.map toLower <$> mbRecording fs of
        _ | null given -> pure Unknown
        Nothing -> pure Unknown
        Just tagged
          | tagged `elem` ids || any same given -> pure Agrees
          | otherwise -> case recordingUrl tagged of
              Nothing -> pure (Contradicted other)
              Just address -> do
                threadDelay 1500000
                now <- askRecordingAgain busyWaits (eCurl e) address
                pure $ case now of
                  Right (Just r) | nowId r `elem` ids -> Agrees
                  Left why -> NotNow ("MusicBrainz could not be asked: " <> why)
                  _ -> Contradicted other
