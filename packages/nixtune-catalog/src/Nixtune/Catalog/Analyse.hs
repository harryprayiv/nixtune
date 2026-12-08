-- | One recording analysed: decoded, handed to the extractor, and the
-- extractor's findings read back (Sound says what is kept and why).
--
-- TWO STEPS, AND WHY. The extractor nixpkgs ships is a program built
-- once, years ago, with the decoders of its day inside it. The catalog
-- does not ask it to open a music file. ffmpeg, the one the probe
-- already trusts with every file in the library, decodes the file to
-- plain 16 bit stereo at 44100 Hz, which is the rate the extractor
-- works at whatever it is given, and the extractor reads that. So what
-- can be analysed is what ffmpeg can decode, and a format the old
-- program never heard of is no different from any other.
--
-- THE SAME PASS MEASURES LOUDNESS. ffmpeg has the whole recording
-- through its hands once to decode it, and its ebur128 filter measures
-- loudness the way broadcasters do (EBU R 128) on the way past, which
-- the old extractor cannot. The filter's figures, ten times a second,
-- are written beside the decoded sound by the ametadata filter, and
-- Sound.loudnessFrom reads the recording's loudness, its range, its
-- peak, its silences and its shape out of them. So loudness costs no
-- second reading of the file. ffmpeg is run with the scratch directory
-- as its working directory and is given that file by its bare name,
-- because a filter's options are a small language of their own in
-- which a path would have to be escaped.
--
-- THE SCRATCH DIRECTORY holds the decoded sound, ffmpeg's loudness
-- figures and the extractor's document while one file is being analysed, and nothing afterwards:
-- both are removed whether the analysis worked or not. Ten megabytes a
-- minute of music, so nix/module/catalog.nix puts it in memory, where
-- writing it wears nothing out, and Catalog leaves out recordings too
-- long for that to be sensible.
--
-- Both programs are told, or are known, to use one thread, and each is
-- given a time it must finish in: a program that hangs is ended and
-- the recording is marked as failed, with the reason.
module Nixtune.Catalog.Analyse
  ( Rig (..)
  , analyse
  , prepare
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, finally, try)
import Control.Monad (void)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Json qualified as Json
import Nixtune.Catalog.Sound (Loudness, Traits, loudnessFrom, traitsFrom)
import System.Directory (createDirectoryIfMissing, listDirectory, makeAbsolute, removeFile)
import System.Exit (ExitCode (..))
import System.IO (IOMode (WriteMode), hSetBinaryMode, withFile)
import System.Posix.Files (ownerModes, setFileMode)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import System.Timeout (timeout)

-- | The programs an analysis runs, and where it may write.
data Rig = Rig
  { rFfmpeg :: !FilePath
  , rExtractor :: !FilePath
  , rScratch :: !FilePath
  }

-- | How long either program may take with one recording, in seconds.
patience :: Int
patience = 1200

-- | Make the scratch directory, for this account alone, and empty it
-- of whatever a run that was stopped half way left there.
prepare :: Rig -> IO (Maybe String)
prepare rig = do
  r <- try $ do
    createDirectoryIfMissing True (rScratch rig)
    setFileMode (rScratch rig) ownerModes
    left <- listDirectory (rScratch rig)
    mapM_ (\name -> removeFile (rScratch rig <> "/" <> name)) left
  pure $ case r of
    Left (e :: IOException) -> Just ("the scratch directory " <> rScratch rig <> " cannot be used: " <> show e)
    Right () -> Nothing

-- | Run a program to its end, or end it when it has taken too long.
-- What it prints is thrown away; what it complains of is kept, for the
-- reason given when it fails.
run :: Maybe FilePath -> FilePath -> [String] -> IO (Either String ())
run inDir program args = do
  r <- try $ withFile "/dev/null" WriteMode $ \nowhere ->
    timeout (patience * 1000000) $
      withCreateProcess (proc program args) { cwd = inDir, std_in = NoStream, std_out = UseHandle nowhere, std_err = CreatePipe } $ \_ _ err ph -> do
        said <- newEmptyMVar
        case err of
          Just h -> do
            hSetBinaryMode h True
            void (forkIO (BS.hGetContents h >>= putMVar said))
          Nothing -> putMVar said ""
        code <- waitForProcess ph
        complaint <- takeMVar said
        pure (code, complaint)
  pure $ case r of
    Left (e :: IOException) -> Left (program <> ": " <> show e)
    Right Nothing -> Left (program <> " was ended after " <> show (patience `div` 60) <> " minutes")
    Right (Just (ExitSuccess, _)) -> Right ()
    Right (Just (ExitFailure n, complaint)) -> Left (program <> " ended with " <> show n <> reason (B.take 300 (lastLine complaint)))
  where
    reason line = if B.null line then "" else ": " <> B.unpack line
    lastLine c = case filter (not . B.null) (B.lines c) of
      [] -> ""
      ls -> last ls

-- | Analyse one file. `name` is this worker's own name for its scratch
-- files, so two workers never share one.
analyse :: Rig -> String -> FilePath -> IO (Either String (Traits, Loudness))
analyse rig name given = work `finally` tidy
  where
    wav = rScratch rig <> "/" <> name <> ".wav"
    json = rScratch rig <> "/" <> name <> ".json"
    loud = name <> ".loud"
    tidy = mapM_ (\f -> void (try (removeFile f) :: IO (Either IOException ()))) [ wav, json, rScratch rig <> "/" <> loud ]
    work = do
      -- ffmpeg runs in the scratch directory, so the file it is to read
      -- is named from the root.
      path <- makeAbsolute given
      decoded <-
        run
          (Just (rScratch rig))
          (rFfmpeg rig)
          [ "-v", "error", "-nostdin", "-threads", "1", "-i", path, "-map", "0:a:0", "-vn"
          , "-af", "ebur128=metadata=1:peak=true,ametadata=mode=print:file=" <> loud
          , "-ac", "2", "-ar", "44100", "-c:a", "pcm_s16le", "-f", "wav", "-y", wav
          ]
      case decoded of
        Left e -> pure (Left e)
        Right () -> do
          measured <- try (BS.readFile (rScratch rig <> "/" <> loud))
          case measured of
            Left (e :: IOException) -> pure (Left ("ffmpeg wrote no loudness to read: " <> show e))
            Right figures -> case loudnessFrom figures of
              Left why -> pure (Left why)
              Right loudness -> do
                extracted <- run Nothing (rExtractor rig) [ wav, json ]
                case extracted of
                  Left e -> pure (Left e)
                  Right () -> do
                    document <- try (BS.readFile json)
                    pure $ case document of
                      Left (e :: IOException) -> Left ("the extractor wrote nothing to read: " <> show e)
                      Right bytes -> case Json.parse bytes of
                        Nothing -> Left "the extractor's output is not JSON"
                        Just doc -> (\t -> (t, loudness)) <$> traitsFrom doc
