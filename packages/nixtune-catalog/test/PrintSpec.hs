module PrintSpec (spec) where

import Data.Bits (complement, xor)
import Data.Either (isLeft)
import Data.Word (Word32)
import Nixtune.Catalog.Print
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Posix.Files (ownerModes, setFileMode)
import System.Posix.Process (getProcessID)
import Test.Hspec
import Test.QuickCheck

-- | Frames that look like no other frames: a counter put through a
-- mixing step, so about half the bits of any two differ.
noise :: Word32 -> Int -> [Word32]
noise seed n = take n (tail (iterate step seed))
  where
    step x = let y = x * 1664525 + 1013904223 in y `xor` (y `div` 65536)

spec :: Spec
spec = describe "fingerprints" $ do
  describe "what fpcalc prints" $ do
    it "reads the length and the packed fingerprint" $
      packed "DURATION=215\nFINGERPRINT=AQADtEmUaEkSRZEGAAAA_-x\n" `shouldBe` Right (215, "AQADtEmUaEkSRZEGAAAA_-x")
    it "reads a length written with a fraction, and Windows line ends" $
      packed "DURATION=215.37\r\nFINGERPRINT=AQAD\r\n" `shouldBe` Right (215, "AQAD")
    it "does not take a fingerprint with a character the packing never uses" $ do
      packed "DURATION=215\nFINGERPRINT=AQAD&client=other\n" `shouldSatisfy` isLeft
      packed "DURATION=215\nFINGERPRINT=AQ AD\n" `shouldSatisfy` isLeft
    it "says so when there is nothing to fingerprint, or nothing was printed" $ do
      packed "DURATION=0\nFINGERPRINT=\n" `shouldSatisfy` isLeft
      packed "" `shouldSatisfy` isLeft
      plain "DURATION=3\nFINGERPRINT=\n" `shouldSatisfy` isLeft
    it "reads the numbers, whichever side of nothing they were printed on" $ do
      plain "DURATION=215\nFINGERPRINT=1,2,4294967295\n" `shouldBe` Right (215, [ 1, 2, 4294967295 ])
      plain "DURATION=215\nFINGERPRINT=1,-1,-2147483648\n" `shouldBe` Right (215, [ 1, 4294967295, 2147483648 ])
    it "does not take numbers that are not" $ do
      plain "DURATION=215\nFINGERPRINT=1,two,3\n" `shouldSatisfy` isLeft
      plain "DURATION=215\nFINGERPRINT=1,99999999999\n" `shouldSatisfy` isLeft
    it "keeps every frame through the database's integer and back" $
      property (\w -> unsigned (signed w) == (w :: Word32))
  describe "how alike two are" $ do
    let a = noise 7 900
    it "is 1 for a fingerprint and itself" $
      likeness a a `shouldBe` Just 1
    it "is 1 when one starts a few seconds into the other" $ do
      likeness (drop 40 a) a `shouldBe` Just 1
      likeness a (drop 40 a) `shouldBe` Just 1
    it "is near nothing for two unrelated fingerprints" $
      likeness a (noise 99 900) `shouldSatisfy` maybe False (< different)
    it "is next to nothing for a fingerprint and its opposite, wherever the two are slid" $
      likeness a (map complement a) `shouldSatisfy` maybe False (< 0.05)
    it "stays over the line for one performance with one bit in ten wrong" $ do
      let spoil i w = if i `mod` 10 == (0 :: Int) then complement w else w
      likeness a (zipWith spoil [ 0 .. ] a) `shouldSatisfy` maybe False (>= same)
    it "says nothing when the two share too little" $ do
      likeness (take 50 a) a `shouldBe` Nothing
      likeness [] a `shouldBe` Nothing
    it "is the same whichever is given first" $
      property $ \(Positive s) (Positive t) ->
        let x = noise s 150; y = noise t 150 in likeness x y == likeness y x
    it "leaves a band between alike and different" $
      same `shouldSatisfy` (> different)
  describe "running fpcalc" $ around withDir $ do
    it "runs it twice and keeps both forms" $ \dir -> do
      script (dir <> "/fpcalc") "case \"$1\" in -raw) echo DURATION=200; echo FINGERPRINT=5,6,7;; *) echo DURATION=200; echo FINGERPRINT=AQAD;; esac\n"
      take' (dir <> "/fpcalc") "/music/a file.flac" `shouldReturn` Right (Print 200 "AQAD" [ 5, 6, 7 ])
    it "says why when fpcalc fails" $ \dir -> do
      script (dir <> "/fpcalc") "echo 'ERROR: could not open the input file' >&2\nexit 2\n"
      take' (dir <> "/fpcalc") "/music/a.flac" `shouldReturn` Left (dir <> "/fpcalc ended with 2: ERROR: could not open the input file")
    it "says so when fpcalc is not there" $ \dir -> do
      r <- take' (dir <> "/nothing-here") "/music/a.flac"
      r `shouldSatisfy` isLeft
  where
    script path body = writeFile path ("#!/bin/sh\n" <> body) >> setFileMode path ownerModes
    withDir act = do
      tmp <- getTemporaryDirectory
      pid <- getProcessID
      let dir = tmp <> "/nixtune-catalog-print-" <> show pid
      createDirectoryIfMissing True dir
      () <- act dir
      removeDirectoryRecursive dir
