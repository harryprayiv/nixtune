-- | The room's stream as a real named pipe: what the deck writes is what
-- a reader gets, at the pace of real time, and a reader that is not
-- there costs the deck no time and never a part of a frame.
module StreamOutSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.ByteString qualified as BS
import Data.IORef
import GHC.Clock (getMonotonicTimeNSec)
import Nixtune.Deck.StreamOut
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (IOMode (..), hClose, openBinaryFile)
import System.Process (callProcess)
import Test.Hspec

-- | A named pipe for the length of a test.
withPipe :: String -> (FilePath -> IO a) -> IO a
withPipe name act = do
  dir <- getTemporaryDirectory
  ns <- getMonotonicTimeNSec
  let path = dir <> "/nixtune-deck-" <> name <> "-" <> show ns
  bracket (callProcess "mkfifo" [path] >> pure path) removeFile act

-- | A block of so many frames of 8 bytes, each frame its own number
-- twice, so a frame out of place or cut in two shows.
blockOf :: Int -> Int -> BS.ByteString
blockOf from n = BS.concat [BS.replicate 8 (fromIntegral (i `mod` 251)) | i <- [from .. from + n - 1]]

millisSince :: IO a -> IO (a, Int)
millisSince act = do
  t0 <- getMonotonicTimeNSec
  a <- act
  t1 <- getMonotonicTimeNSec
  pure (a, fromIntegral ((t1 - t0) `div` 1000000))

spec :: Spec
spec = do
  it "cuts a block into whole frames, no piece longer than a pipe takes at once" $ do
    let block = blockOf 0 2000
        ps = piecesOf 8 block
    BS.concat ps `shouldBe` block
    all (\p -> BS.length p <= 4096 && BS.length p `mod` 8 == 0) ps `shouldBe` True
    piecesOf 6 (BS.replicate 6000 1) `shouldSatisfy` all (\p -> BS.length p `mod` 6 == 0)

  it "delivers every block to a reader, in order, at the pace of real time" $
    withPipe "paced" $ \path -> do
      notes <- newIORef []
      out <- newStreamOut path 4800 8 (\t -> modifyIORef' notes (t :))
      got <- newEmptyMVar
      -- Fifty blocks of 10 ms: half a second of sound.
      let blocks = [blockOf (i * 48) 48 | i <- [0 .. 49]]
          total = sum (map BS.length blocks)
      void $ forkIO $ do
        h <- openBinaryFile path ReadMode
        let go acc
              | BS.length acc >= total = pure acc
              | otherwise = BS.hGetSome h 65536 >>= \b -> go (acc <> b)
        go BS.empty >>= putMVar got
        hClose h
      streamRestart out
      (_, ms) <- millisSince (forM_ blocks (streamWrite out))
      bytes <- takeMVar got
      bytes `shouldBe` BS.concat blocks
      -- The first block goes at once and each later one in its turn.
      ms `shouldSatisfy` (\t -> t >= 440 && t <= 700)
      readIORef notes `shouldReturn` []

  it "does not wait for a reader that is not there, and what is dropped is whole frames" $
    withPipe "unread" $ \path -> do
      notes <- newIORef []
      out <- newStreamOut path 4800000 8 (\t -> modifyIORef' notes (t :))
      -- Far more than a pipe holds, at a rate that asks for no waiting.
      let blocks = [blockOf (i * 480) 480 | i <- [0 .. 99]]
      streamRestart out
      (_, ms) <- millisSince (forM_ blocks (streamWrite out))
      ms `shouldSatisfy` (< 1000)
      length <$> readIORef notes `shouldReturn` 1
      -- What the pipe took is whole frames, each as it was written.
      h <- openBinaryFile path ReadWriteMode
      bytes <- BS.hGetNonBlocking h 1000000
      hClose h
      BS.length bytes `shouldSatisfy` (> 0)
      BS.length bytes `mod` 8 `shouldBe` 0
      let frames = [BS.take 8 (BS.drop (i * 8) bytes) | i <- [0 .. BS.length bytes `div` 8 - 1]]
      all (\f -> BS.all (== BS.head f) f) frames `shouldBe` True

  it "says so once and carries on when the stream cannot be opened" $ do
    notes <- newIORef []
    out <- newStreamOut "/nonexistent/nixtune/stream" 4800000 8 (\t -> modifyIORef' notes (t :))
    forM_ [0 .. 9 :: Int] $ \i -> streamWrite out (blockOf (i * 48) 48)
    length <$> readIORef notes `shouldReturn` 1
    threadDelay 1000
