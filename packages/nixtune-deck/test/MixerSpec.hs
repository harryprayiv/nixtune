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
  where
    head' (x : _) = x
    head' [] = 0