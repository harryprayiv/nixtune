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
-- THE SCRATCH DIRECTORY holds the decoded sound and the extractor's
-- document while one file is being analysed, and nothing afterwards:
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
import Nixtune.Catalog.Sound (Traits, traitsFrom)
import System.Directory (createDirectoryIfMissing, listDirectory, removeFile)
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
run :: FilePath -> [String] -> IO (Either String ())
run program args = do
  r <- try $ withFile "/dev/null" WriteMode $ \nowhere ->
    timeout (patience * 1000000) $
      withCreateProcess (proc program args) { std_in = NoStream, std_out = UseHandle nowhere, std_err = CreatePipe } $ \_ _ err ph -> do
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
analyse :: Rig -> String -> FilePath -> IO (Either String Traits)
analyse rig name path = work `finally` tidy
  where
    wav = rScratch rig <> "/" <> name <> ".wav"
    json = rScratch rig <> "/" <> name <> ".json"
    tidy = mapM_ (\f -> void (try (removeFile f) :: IO (Either IOException ()))) [ wav, json ]
    work = do
      decoded <- run (rFfmpeg rig) [ "-v", "error", "-nostdin", "-threads", "1", "-i", path, "-map", "0:a:0", "-vn", "-ac", "2", "-ar", "44100", "-c:a", "pcm_s16le", "-f", "wav", "-y", wav ]
      case decoded of
        Left e -> pure (Left e)
        Right () -> do
          extracted <- run (rExtractor rig) [ wav, json ]
          case extracted of
            Left e -> pure (Left e)
            Right () -> do
              document <- try (BS.readFile json)
              pure $ case document of
                Left (e :: IOException) -> Left ("the extractor wrote nothing to read: " <> show e)
                Right bytes -> case Json.parse bytes of
                  Nothing -> Left "the extractor's output is not JSON"
                  Just doc -> traitsFrom doc
