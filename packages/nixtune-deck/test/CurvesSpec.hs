-- | The table of curves: each one's ends, middle and shape.
module CurvesSpec (spec) where

import Control.Monad (forM_)
import Nixtune.Deck.Curves
import Test.Hspec
import Test.QuickCheck

near :: Double -> Double -> Bool
near a b = abs (a - b) < 1.0e-3

grid :: [Double]
grid = [fromIntegral i / 400 | i <- [0 .. 400 :: Int]]

spec :: Spec
spec = do
  it "rises from 0 to 1, and only rises" $
    forM_ [("linear" :: String, linear), ("S-curve", sCurve), ("power 0.5", powerCurve 0.5), ("power 2", powerCurve 2), ("loudness", loudnessIn), ("equal power", equalPowerIn), ("equal gain", equalGainIn), ("dipped", dippedIn)] $ \(name, g) -> do
      (name, g 0, g 1) `shouldBe` (name, 0, 1)
      (name, and (zipWith (\a b -> g b + 1.0e-12 >= g a) grid (drop 1 grid))) `shouldBe` (name, True)

  it "has the gains at the middle the table gives" $ do
    linear 0.5 `shouldSatisfy` near 0.5
    equalPowerIn 0.5 `shouldSatisfy` near 0.7071
    sCurve 0.5 `shouldSatisfy` near 0.5
    dippedIn 0.5 `shouldSatisfy` near 0.25
    equalGainIn 0.5 `shouldSatisfy` near 0.7071
    powerCurve 2 0.5 `shouldSatisfy` near 0.25

  it "keeps the powers of each constant-power pair adding up to one" $ property $ \(Small (i :: Int)) ->
    let t = fromIntegral (abs i `mod` 1001) / 1000
     in near (equalPowerIn t ^ (2 :: Int) + equalPowerOut t ^ (2 :: Int)) 1
          && near (equalGainIn t ^ (2 :: Int) + equalGainOut t ^ (2 :: Int)) 1

  it "makes the even-loudness fade half as loud half way through" $
    -- Loudness goes as amplitude to the 0.6, so half loudness is 0.5^(5/3).
    (loudnessIn 0.5 ** 0.6) `shouldSatisfy` near 0.5

  it "starts the even-loudness fade and equal power without a jump, and equal gain with one" $ do
    loudnessIn 0.001 `shouldSatisfy` (< 0.001)
    equalPowerIn 0.001 `shouldSatisfy` (< 0.002)
    equalGainIn 0.001 `shouldSatisfy` (> 0.03)

  it "finds where along a law a gain is" $ property $ \(Small (i :: Int)) ->
    let a = fromIntegral (abs i `mod` 1001) / 1000
     in near (equalPowerIn (equalPowerPosition a)) a && near (loudnessIn (loudnessPosition a)) a

  it "has the slow fade as the formula makes it, not as the table says" $ do
    slowFadeOut 0 `shouldSatisfy` near 1
    slowFadeOut 1 `shouldSatisfy` near 0
    slowFadeOut 0.5 `shouldSatisfy` near 0.7071
    -- Steepest in its last moment.
    let slope t = (slowFadeOut (t + 0.001) - slowFadeOut t) / 0.001
    slope 0.998 `shouldSatisfy` (< -4)
    abs (slope 0.5) `shouldSatisfy` (< 0.01)
