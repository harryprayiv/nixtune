-- | The sample arithmetic.
module MixerSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.Int (Int16, Int32)
import Data.IORef (newIORef)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import Nixtune.Deck.Engine (SrcId (..))
import Nixtune.Deck.Mixer
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec

floats :: [Float] -> BS.ByteString
floats xs = unsafePerformIO $ BI.create (4 * length xs) $ \p ->
  mapM_ (\(i, x) -> pokeElemOff (castPtr p) i x) (zip [0 ..] xs)

int32s :: BS.ByteString -> [Int32]
int32s bs = unsafePerformIO $ BS.useAsCString bs $ \p ->
  mapM (peekElemOff (castPtr p)) [0 .. BS.length bs `div` 4 - 1]

int16s :: BS.ByteString -> [Int16]
int16s bs = unsafePerformIO $ BS.useAsCString bs $ \p ->
  mapM (peekElemOff (castPtr p)) [0 .. BS.length bs `div` 2 - 1]

spec :: Spec
spec = do
  it "passes a source through at amplitude 1" $ do
    seed <- newIORef 1
    out <- mixFrames S32 seed 2 2 [([floats [0.5, -0.5, 0.25, 1]], 1, 1)]
    int32s out `shouldBe` [1073741824, -1073741824, 536870912, 2147483647]

  it "ramps the amplitude across the block, frame by frame" $ do
    seed <- newIORef 1
    out <- mixFrames S32 seed 1 4 [([floats [1, 1, 1, 1]], 0, 1)]
    let got = map (\x -> fromIntegral x / 2147483647 :: Double) (int32s out)
    and (zipWith (\a b -> abs (a - b) < 1e-8) got [0, 0.25, 0.5, 0.75]) `shouldBe` True

  it "adds sources and clips the sum instead of wrapping" $ do
    seed <- newIORef 1
    out <- mixFrames S32 seed 1 2 [([floats [0.75, -0.75]], 1, 1), ([floats [0.75, -0.75]], 1, 1)]
    int32s out `shouldBe` [2147483647, -2147483647]

  it "reads a source across chunk boundaries and leaves silence after a short one" $ do
    seed <- newIORef 1
    out <- mixFrames S32 seed 1 4 [([floats [0.5], floats [0.5]], 1, 1)]
    int32s out `shouldBe` [1073741824, 1073741824, 0, 0]

  it "dithers a 16-bit output within one step" $ do
    seed <- newIORef 2463534242
    out <- mixFrames S16 seed 1 1000 [([floats (replicate 1000 0.25)], 1, 1)]
    let xs = int16s out
    all (\x -> abs (fromIntegral x - 8191.75 :: Double) <= 1.5) xs `shouldBe` True
    length (filter (/= head' xs) xs) `shouldSatisfy` (> 0)

  it "hands out a source's sound in order, split anywhere" $ do
    b <- newBuffers
    addChunk b (SrcId 1) "abcd"
    addChunk b (SrcId 1) "efgh"
    one <- takeFrames b (SrcId 1) 3
    two <- takeFrames b (SrcId 1) 4
    three <- takeFrames b (SrcId 1) 4
    (BS.concat one, BS.concat two, BS.concat three) `shouldBe` ("abc", "defg", "h")

  it "splits a source's sound, the start staying and the rest moving" $ do
    b <- newBuffers
    addChunk b (SrcId 1) "abcd"
    addChunk b (SrcId 1) "efgh"
    _ <- takeFrames b (SrcId 1) 1
    splitSource b (SrcId 1) (SrcId 2) 4
    addChunk b (SrcId 2) "ij"
    stay <- takeFrames b (SrcId 1) 99
    moved <- takeFrames b (SrcId 2) 99
    (BS.concat stay, BS.concat moved) `shouldBe` ("bcde", "fghij")

  describe "bringing the mix down to the stream's rate" $ do
    -- One channel at 96 kHz, in blocks of 960 frames, as the deck mixes.
    let tone hz amp frames from = floats [realToFrac (amp * sin (2 * pi * hz * fromIntegral (from + i) / 96000 :: Double)) | i <- [0 .. frames - 1 :: Int]]
        run factor blocks = do
          seed <- newIORef 1
          d <- newDown factor 1
          outs <- mapM (\b -> mixFramesDown d S32 seed 960 [([b], 1, 1)]) blocks
          pure (map (\x -> fromIntegral x / 2147483647 :: Double) (int32s (BS.concat outs)))
        peak = maximum . map abs
        dB x = 20 * logBase 10 (max 1.0e-12 x) :: Double

    it "has taps that add up to one, 97 of them for a half and 193 for a quarter" $ do
      (length (downTaps 2), length (downTaps 4)) `shouldBe` (97, 193)
      abs (sum (downTaps 2) - 1) `shouldSatisfy` (< 1.0e-12)
      abs (sum (downTaps 4) - 1) `shouldSatisfy` (< 1.0e-12)

    it "gives half the frames, and leaves a 1 kHz tone at its level" $ do
      out <- run 2 [tone 1000 0.5 960 (b * 960) | b <- [0 .. 9]]
      length out `shouldBe` 4800
      abs (dB (peak (drop 480 out)) - dB 0.5) `shouldSatisfy` (< 0.01)

    it "leaves 20 kHz, the top of what is heard, at its level" $ do
      out <- run 2 [tone 20000 0.5 960 (b * 960) | b <- [0 .. 19]]
      -- A tone that near the new half rate shows its peak only now and
      -- then among the samples, so the level is taken from its power.
      let steady = drop 480 out
          rms = sqrt (sum (map (\x -> x * x) steady) / fromIntegral (length steady))
      abs (dB (rms * sqrt 2) - dB 0.5) `shouldSatisfy` (< 0.05)

    it "keeps out what would fold back into the stream: 30 kHz is 90 dB down" $ do
      out <- run 2 [tone 30000 0.5 960 (b * 960) | b <- [0 .. 9]]
      dB (peak (drop 480 out)) - dB 0.5 `shouldSatisfy` (< -90)

    it "carries the filter from block to block: ten blocks are one unbroken signal" $ do
      -- The same 9600 frames in ten blocks and in blocks cut elsewhere
      -- come out the same, sample for sample.
      whole <- run 2 [tone 440 0.5 960 (b * 960) | b <- [0 .. 9]]
      seed <- newIORef 1
      d <- newDown 2 1
      first <- mixFramesDown d S32 seed 960 [([tone 440 0.5 480 0, tone 440 0.5 480 480], 1, 1)]
      rest <- mapM (\b -> mixFramesDown d S32 seed 960 [([tone 440 0.5 960 (b * 960)], 1, 1)]) [1 .. 9 :: Int]
      map (\x -> fromIntegral x / 2147483647 :: Double) (int32s (BS.concat (first : rest))) `shouldBe` whole
      -- No step where one block meets the next: a 440 Hz tone at 0.5
      -- moves 0.029 a sample at most at 48 kHz.
      maximum (zipWith (\a b -> abs (a - b)) whole (drop 1 whole)) `shouldSatisfy` (< 0.03)

    it "brings a quarter down the same way, and keeps the channels apart" $ do
      seed <- newIORef 1
      d <- newDown 4 2
      downFactor d `shouldBe` 4
      -- Left a 1 kHz tone, right silence.
      let stereo from = floats (concat [[realToFrac (0.5 * sin (2 * pi * 1000 * fromIntegral (from + i) / 192000 :: Double)), 0] | i <- [0 .. 1919 :: Int]])
      outs <- mapM (\b -> mixFramesDown d S32 seed 1920 [([stereo (b * 1920)], 1, 1)]) [0 .. 9 :: Int]
      let xs = map (\x -> fromIntegral x / 2147483647 :: Double) (int32s (BS.concat outs))
          left = [x | (i, x) <- zip [0 :: Int ..] xs, even i]
          right = [x | (i, x) <- zip [0 :: Int ..] xs, odd i]
      length left `shouldBe` 4800
      abs (dB (peak (drop 480 left)) - dB 0.5) `shouldSatisfy` (< 0.01)
      peak right `shouldBe` 0
  where
    head' (x : _) = x
    head' [] = 0