-- | Curves, envelopes, the spring and the percent mapping.
module ShapeSpec (spec) where

import Control.Monad (forM_)
import Nixtune.Deck.Shape
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "curves" $ do
    it "start at 0 and end at 1 for every order and pivot" $
      forM_ [1 .. 5] $ \o -> forM_ [0, 1, 25, 50, 75, 99, 100] $ \p -> do
        let c = curveFromSettings o p
        curveAt c 0 `shouldBe` 0
        curveAt c 1 `shouldBe` 1

    it "only rise and stay between 0 and 1" $
      forM_ [1 .. 5] $ \o -> forM_ [0 .. 100] $ \p -> do
        let c = curveFromSettings o p
            ys = [curveAt c (fromIntegral i / 500) | i <- [0 .. 500 :: Int]]
        all (\y -> y >= 0 && y <= 1) ys `shouldBe` True
        and (zipWith (\a b -> b + 1e-12 >= a) ys (drop 1 ys)) `shouldBe` True

    it "meet at the pivot without a step" $
      forM_ [1 .. 5] $ \o -> forM_ [1 .. 99] $ \p -> do
        let c = curveFromSettings o p
            x = curvePivot c
        abs (curveAt c (x - 1e-9) - curveAt c (x + 1e-9)) `shouldSatisfy` (< 1e-6)

  describe "envelopes" $ do
    it "reach their end exactly and stay there" $ do
      let e = Envelope 1 0 100 320 plainCurve
      powerAt e 100 `shouldBe` 1
      powerAt e 420 `shouldBe` 0
      powerAt e 9999 `shouldBe` 0
      envelopeDone e 420 `shouldBe` True
      envelopeDone e 419 `shouldBe` False

    it "crossing in opposite directions keep the total power at 1" $ property $ \(Positive n) (Small o) (Small p) ->
      let c = curveFromSettings (1 + abs o `mod` 5) (abs p `mod` 101)
          up = Envelope 0 1 0 (n + 1) c
          down = Envelope 1 0 0 (n + 1) c
       in all (\f -> abs (powerAt up f + powerAt down f - 1) < 1e-9) [0 .. n + 1]

  describe "the spring" $ do
    it "arrives exactly, never overshooting" $
      forM_ [(-60, 0), (0, -50), (-20, -19.5), (-30, -31), (-72, -3)] $ \(from, to) -> do
        let s = springFor 1354
            go :: Int -> Double -> Double -> Bool -> Bool
            go k pos vel ok
              | k > 5000 = False
              | otherwise =
                  let (p, v, done) = springStep s pos vel to 0.01
                      inside = if to > from then p <= to && p + 1e-9 >= pos else p >= to && p <= pos + 1e-9
                   in if not inside then False else if done then ok && p == to else go (k + 1) p v ok
        go 0 from 0 True `shouldBe` True

    it "keeps to its speed limits" $ do
      let s = Spring 50 upSpeed downSpeed
          steps = take 300 (iterate (\(p, v) -> let (p', v', _) = springStep s p v 0 0.01 in (p', v')) (-70, 0))
      all (\(_, v) -> v <= upSpeed + 1e-9 && v >= -downSpeed - 1e-9) steps `shouldBe` True

  describe "the percent mapping" $ do
    it "puts 100% at 0 dB and 0% at silence" $ do
      percentToDb 100 `shouldBe` 0
      dbToAmp (percentToDb 0) `shouldBe` 0
      dbToPercent (percentToDb 0) `shouldBe` 0

    it "round-trips every percentage" $
      forM_ [0 .. 100] $ \p -> dbToPercent (percentToDb p) `shouldBe` p
