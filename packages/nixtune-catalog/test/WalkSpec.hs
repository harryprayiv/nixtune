module WalkSpec (spec) where

import Control.Exception (bracket)
import Data.ByteString.Char8 qualified as B
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Nixtune.Catalog.Walk
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Process (getProcessID)
import Test.Hspec

spec :: Spec
spec = describe "the walk" $ do
  it "takes audio files by the end of their name, in any case" $
    map isAudio [ "a.flac", "a.FLAC", "a.mp3", "a.m4a", "a.opus", "a.txt", "a.jpg", "flac", ".checksums", "a.flac.tmp.123" ] `shouldBe` [ True, True, True, True, True, False, False, False, False, False ]
  it "reads the checksum the renaming scripts put in a name" $ do
    nameCrc "01 [Adele_19] Daydreamer ~27e08fb0_~a50dcafb.mp3" `shouldBe` Just "a50dcafb"
    nameCrc "01 [Adele_19] Daydreamer ~27E08FB0.mp3" `shouldBe` Just "27e08fb0"
    nameCrc "01 Daydreamer.mp3" `shouldBe` Nothing
    nameCrc "~1234567.mp3" `shouldBe` Nothing
    nameCrc "x ~123456789.mp3" `shouldBe` Nothing
    nameCrc "~zzzzzzzz.mp3" `shouldBe` Nothing
  it "says a path without its root" $ do
    relativeTo "/srv/music" "/srv/music/A/b.flac" `shouldBe` "A/b.flac"
    relativeTo "/srv/music/" "/srv/music/A/b.flac" `shouldBe` "A/b.flac"
    relativeTo "/srv/music" "/srv/musical/b.flac" `shouldBe` "/srv/musical/b.flac"
  it "finds every audio file, follows a link to a file, and does not follow a link to a directory" $
    withTree $ \root -> do
      seen <- newIORef []
      pauses <- newIORef (0 :: Int)
      (unreadable, misnamed) <- walk (B.pack root) (modifyIORef' pauses (+ 1)) (\fs -> modifyIORef' seen (map fPath fs <>))
      found <- sort . map (relativeTo (B.pack root)) <$> readIORef seen
      found `shouldBe` [ "A/1.flac", "A/B/2.mp3", "A/linked.flac" ]
      (unreadable, misnamed) `shouldBe` (0, 0)
      readIORef pauses >>= (`shouldSatisfy` (>= 3))
  where
    withTree = bracket make removeDirectoryRecursive
    make = do
      tmp <- getTemporaryDirectory
      pid <- getProcessID
      let root = tmp <> "/nixtune-catalog-walk-" <> show pid
      createDirectoryIfMissing True (root <> "/A/B")
      createDirectoryIfMissing True (root <> "/.hidden")
      writeFile (root <> "/A/1.flac") "one"
      writeFile (root <> "/A/B/2.mp3") "two"
      writeFile (root <> "/A/cover.jpg") "no"
      writeFile (root <> "/A/.checksums") "no"
      writeFile (root <> "/.hidden/3.flac") "no"
      createSymbolicLink (root <> "/A/1.flac") (root <> "/A/linked.flac")
      -- A link back up the tree, which would never end if followed.
      createSymbolicLink root (root <> "/A/B/loop")
      pure root
