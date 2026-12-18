-- | A program run to its end for what it prints.
--
-- The verification stage runs two programs it reads the output of:
-- fpcalc, which prints a fingerprint, and curl, which prints what a web
-- service answered (Print, Ask). Analyse has its own runner, which
-- throws the output away and keeps the complaint; this one keeps both.
--
-- Whatever is given as input goes to the program's standard input and
-- nowhere else. That is how the AcoustID key reaches curl: a program's
-- arguments can be read by every account on the machine, its input by
-- none.
module Nixtune.Catalog.Child
  ( capture
  , captureBoth
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import System.Exit (ExitCode (..))
import System.IO (hClose, hSetBinaryMode)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import System.Timeout (timeout)

-- | Run `program` with `args`, give it `input`, and give back what it
-- printed. It has `seconds` to finish in. A program that fails, is not
-- there, or takes too long is a reason in words, ending with the last
-- line it complained with.
capture :: Int -> FilePath -> [String] -> ByteString -> IO (Either String ByteString)
capture seconds program args input = fmap fst <$> captureBoth seconds program args input

-- | The same, and what it printed as complaint too. ffmpeg prints what
-- its filters measured there and nothing on its output (Levels).
captureBoth :: Int -> FilePath -> [String] -> ByteString -> IO (Either String (ByteString, ByteString))
captureBoth seconds program args input = do
  r <- try $
    timeout (seconds * 1000000) $
      withCreateProcess (proc program args) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe } $ \i o e ph -> do
        printed <- newEmptyMVar
        complained <- newEmptyMVar
        let reading h box = case h of
              Just handle -> do
                hSetBinaryMode handle True
                void (forkIO (BS.hGetContents handle >>= putMVar box))
              Nothing -> putMVar box ""
        reading o printed
        reading e complained
        case i of
          Just handle -> do
            hSetBinaryMode handle True
            -- A program that ends without reading its input closes the
            -- pipe, and writing to it then fails. That is the program's
            -- failure, which its exit says; it is not this one's.
            void (try (BS.hPut handle input >> hClose handle) :: IO (Either IOException ()))
          Nothing -> pure ()
        code <- waitForProcess ph
        out <- takeMVar printed
        err <- takeMVar complained
        pure (code, out, err)
  pure $ case r of
    Left (e :: IOException) -> Left (program <> ": " <> show e)
    Right Nothing -> Left (program <> " was ended after " <> show seconds <> " s")
    Right (Just (ExitSuccess, out, err)) -> Right (out, err)
    Right (Just (ExitFailure n, _, err)) -> Left (program <> " ended with " <> show n <> reason (B.take 300 (lastLine err)))
  where
    reason line = if B.null line then "" else ": " <> B.unpack line
    lastLine c = case filter (not . B.null) (B.lines c) of
      [] -> ""
      ls -> last ls
