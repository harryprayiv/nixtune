module AnalyseSpec (spec) where

import Data.Either (isLeft)
import Nixtune.Catalog.Analyse
import Nixtune.Catalog.Sound (Loudness (..), Traits (..), camelot)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.Posix.Files (ownerModes, setFileMode)
import System.Posix.Process (getProcessID)
import Test.Hspec

-- | Stand-ins for the two programs, as shell scripts: a decoder that
-- writes a file where its last argument says and loudness figures
-- where its filter says, and an extractor that writes a document to
-- its second. Neither ffmpeg nor the extractor is
-- there when the package is built, so what is tried here is the
-- catalog's own part: what it runs, what it reads back, what it leaves
-- behind and what it says when a program fails.
script :: FilePath -> String -> IO ()
script path body = writeFile path ("#!/bin/sh\n" <> body) >> setFileMode path ownerModes

-- | The decoder: the sound to its last argument, and to the file its
-- filter argument names, in the directory it is run in, two frames of
-- loudness as ffmpeg's ametadata filter prints them.
decoder :: String
decoder =
  "for last; do :; done\necho sound > \"$last\"\n\
  \for a; do case \"$a\" in *ametadata*file=*) out=\"${a##*file=}\";; esac; done\n\
  \printf 'frame:0    pts:0       pts_time:0\\nlavfi.r128.M=-20.000\\nlavfi.r128.I=-21.500\\nlavfi.r128.LRA=4.000\\nlavfi.r128.true_peak=0.500\\nframe:1    pts:4410    pts_time:0.1\\nlavfi.r128.M=-20.000\\nlavfi.r128.I=-21.500\\nlavfi.r128.LRA=4.000\\nlavfi.r128.true_peak=0.500\\n' > \"$out\"\n"

spec :: Spec
spec = describe "analysing one file" $ around withDir $ do
  it "decodes, extracts, reads the document and leaves nothing in the scratch directory" $ \dir -> do
    script (dir <> "/decode") decoder
    script (dir <> "/extract") "test -s \"$1\" || exit 3\necho chatter\nprintf '%s' '{\"rhythm\": {\"bpm\": 100.5}, \"tonal\": {\"key_key\": \"G\", \"key_scale\": \"major\"}}' > \"$2\"\n"
    let rig = Rig (dir <> "/decode") (dir <> "/extract") (dir <> "/scratch")
    prepare rig `shouldReturn` Nothing
    Right (t, l) <- analyse rig "w1" "/music/a file.flac"
    (bpm t, camelot <$> wheel t) `shouldBe` (Just 100.5, Just "9B")
    (lufs l, lra l, seconds l) `shouldBe` (-21.5, 4, 0.2)
    listDirectory (dir <> "/scratch") `shouldReturn` []
  it "says which program failed and with what, and still leaves nothing behind" $ \dir -> do
    script (dir <> "/decode") decoder
    script (dir <> "/extract") "echo half > \"$2\"\necho first line >&2\necho could not make sense of it >&2\nexit 2\n"
    let rig = Rig (dir <> "/decode") (dir <> "/extract") (dir <> "/scratch")
    prepare rig `shouldReturn` Nothing
    r <- analyse rig "w1" "/music/a.flac"
    r `shouldBe` Left (dir <> "/extract ended with 2: could not make sense of it")
    listDirectory (dir <> "/scratch") `shouldReturn` []
  it "does not run the extractor when ffmpeg measured no loudness" $ \dir -> do
    script (dir <> "/decode") "for last; do :; done\necho sound > \"$last\"\n"
    script (dir <> "/extract") "echo ran > \"$0.ran\"\n"
    let rig = Rig (dir <> "/decode") (dir <> "/extract") (dir <> "/scratch")
    prepare rig `shouldReturn` Nothing
    r <- analyse rig "w1" "/music/a.flac"
    r `shouldSatisfy` isLeft
    filter (== "extract.ran") <$> listDirectory dir `shouldReturn` []
    listDirectory (dir <> "/scratch") `shouldReturn` []
  it "does not run the extractor when the file cannot be decoded" $ \dir -> do
    script (dir <> "/decode") "echo no such file >&2\nexit 1\n"
    script (dir <> "/extract") "echo ran > \"$0.ran\"\n"
    let rig = Rig (dir <> "/decode") (dir <> "/extract") (dir <> "/scratch")
    prepare rig `shouldReturn` Nothing
    r <- analyse rig "w1" "/music/a.flac"
    r `shouldBe` Left (dir <> "/decode ended with 1: no such file")
    filter (== "extract.ran") <$> listDirectory dir `shouldReturn` []
  it "does not take a document that is not JSON, or one with no findings" $ \dir -> do
    script (dir <> "/decode") decoder
    script (dir <> "/extract") "echo 'not json' > \"$2\"\n"
    let rig = Rig (dir <> "/decode") (dir <> "/extract") (dir <> "/scratch")
    prepare rig `shouldReturn` Nothing
    analyse rig "w1" "/music/a.flac" `shouldReturn` Left "the extractor's output is not JSON"
    script (dir <> "/extract") "echo '{}' > \"$2\"\n"
    r <- analyse rig "w1" "/music/a.flac"
    r `shouldSatisfy` isLeft
  it "says so when a program is not there" $ \dir -> do
    let rig = Rig (dir <> "/nothing-here") (dir <> "/extract") (dir <> "/scratch")
    prepare rig `shouldReturn` Nothing
    r <- analyse rig "w1" "/music/a.flac"
    r `shouldSatisfy` isLeft
  it "empties the scratch directory of what a stopped run left there" $ \dir -> do
    createDirectoryIfMissing True (dir <> "/scratch")
    writeFile (dir <> "/scratch/worker1.wav") "left over"
    prepare (Rig "x" "y" (dir <> "/scratch")) `shouldReturn` Nothing
    listDirectory (dir <> "/scratch") `shouldReturn` []
  where
    withDir act = do
      tmp <- getTemporaryDirectory
      pid <- getProcessID
      let dir = tmp <> "/nixtune-catalog-analyse-" <> show pid
      createDirectoryIfMissing True dir
      () <- act dir
      removeDirectoryRecursive dir
