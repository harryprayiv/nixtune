-- | The percent mapping and the level's motions.
module LevelSpec (spec) where

import Control.Monad (forM_)
import Data.Maybe (fromMaybe)
import Nixtune.Deck.Level
import Test.Hspec

paces :: [Pace]
paces = Promptly : map Gliding allGlides

-- | The level every 10 ms from one place to another, from the start of a
-- motion to past its end.
travel :: Pace -> Double -> Double -> [Double]
travel p a b = case moveTo p Nothing a 0 b of
  Nothing -> [b]
  Just m -> [levelAt m (fromIntegral k / 100) | k <- [0 .. ceiling (motionEnd m * 100) + 2 :: Int]]

spec :: Spec
spec = do
  describe "the percent mapping" $ do
    it "puts 100% at 0 dB and 0% at silence" $ do
      percentToDb 100 `shouldBe` 0
      dbToAmp (percentToDb 0) `shouldBe` 0
      dbToPercent (percentToDb 0) `shouldBe` 0
    it "round-trips every percentage" $
      forM_ [0 .. 100] $ \p -> dbToPercent (percentToDb p) `shouldBe` p
    it "round-trips decibels through a gain" $
      forM_ [-70, -40, -6, 0] $ \d -> abs (ampToDb (dbToAmp d) - d) `shouldSatisfy` (< 1.0e-9)

  describe "a motion" $ do
    it "starts where the level is, arrives exactly, and never passes either end" $
      forM_ paces $ \p -> forM_ [(-30, -6), (-6, -30), (muteDb, -12), (-12, muteDb), (-50, -49.5)] $ \(a, b) -> do
        let xs = travel p a b
            lo = min a b
            hi = max a b
            s0 = head' xs
        (p, a, b, if isMute a then s0 <= floorDb + 1.0e-9 else abs (s0 - a) < 1.0e-9) `shouldBe` (p, a, b, True)
        (p, a, b, last xs) `shouldBe` (p, a, b, b)
        (p, a, b, all (\x -> x >= lo - 1.0e-9 && x <= hi + 1.0e-9) xs) `shouldBe` (p, a, b, True)

    it "only goes one way" $
      forM_ paces $ \p -> forM_ [(-30, -6), (-6, -30), (-12, muteDb)] $ \(a, b) -> do
        let xs = travel p a b
            up = b > a
            ok = and (zipWith (\x y -> if up then y + 1.0e-9 >= x else y <= x + 1.0e-9) xs (drop 1 xs))
        (p, a, b, ok) `shouldBe` (p, a, b, True)

    it "sneaks: slowly, smoothly, never more than 1.6 dB a second" $ do
      let xs = travel (Gliding Sneak) (-24) (-12)
          steps = zipWith (-) (drop 1 xs) xs
      length xs `shouldSatisfy` (> 1100)
      maximum steps `shouldSatisfy` (<= 0.016)

    it "goes promptly in no more than half a decibel each 10 ms" $
      forM_ [(-72, 0), (0, -72), (-30, -27), (-20, -6)] $ \(a, b) -> do
        let xs = travel Promptly a b
        maximum (zipWith (\x y -> abs (y - x)) xs (drop 1 xs)) `shouldSatisfy` (<= 0.5)

    it "keeps moving while a drag keeps moving the target" $
      forM_ paces $ \p -> do
        -- The target creeps up 0.5 dB every 50 ms for two seconds.
        let go :: Int -> Maybe Motion -> Double -> [Double] -> [Double]
            go k m pos acc
              | k > 200 = reverse acc
              | otherwise =
                  let t = fromIntegral k / 100
                      pos' = maybe pos (`levelAt` t) m
                      target = -30 + 0.5 * fromIntegral (min 40 (k `div` 5))
                      m' = if k `mod` 5 == 0 then moveTo p m pos' t target else m
                   in go (k + 1) m' pos' (pos' : acc)
            xs = go 0 Nothing (-30) []
            windows = [take 30 (drop i xs) | i <- [20, 50 .. 170]]
        (p, all (\w -> last w > head' w) windows) `shouldBe` (p, True)
        -- And gets somewhere: a curve started afresh at every step of a
        -- drag would barely leave its flat start.
        (p, last xs - head' xs >= 1) `shouldBe` (p, True)

    it "turns back without a jump" $
      case moveTo (Gliding Ease) Nothing (-30) 0 (-10) of
        Nothing -> expectationFailure "no motion"
        Just m -> do
          let mid = levelAt m 0.5
          case moveTo (Gliding Ease) (Just m) mid 0.5 (-40) of
            Nothing -> expectationFailure "no motion back"
            Just m' -> do
              abs (levelAt m' 0.5 - mid) `shouldSatisfy` (< 1.0e-9)
              levelAt m' 0.51 `shouldSatisfy` (<= mid + 0.05)

    it "has no motion where the level already is" $
      moveTo (Gliding Sneak) Nothing (-12) 0 (-12) `shouldBe` Nothing

  describe "a timed motion" $ do
    it "takes exactly the time it was given, whatever the distance" $
      forM_ [0, 0.5, 3, 7.25] $ \s -> forM_ [(-30, -29.5), (-6, muteDb), (muteDb, 0)] $ \(a, b) ->
        fmap (\m -> motionEnd m - mvStart m) (moveTo (Timed s) Nothing a 1 b) `shouldBe` Just s

    it "starts where the level is, arrives exactly, never passes either end, and only goes one way" $
      forM_ [(-30, -6), (-6, -30), (-12, muteDb), (muteDb, -12)] $ \(a, b) -> do
        let xs = travel (Timed 4) a b
            lo = min a b
            hi = max a b
            up = b > a
        (a, b, last xs) `shouldBe` (a, b, b)
        (a, b, all (\x -> x >= lo - 1.0e-9 && x <= hi + 1.0e-9) xs) `shouldBe` (a, b, True)
        (a, b, and (zipWith (\x y -> if up then y + 1.0e-9 >= x else y <= x + 1.0e-9) xs (drop 1 xs))) `shouldBe` (a, b, True)

    it "follows a glide's curve over a time that was asked for (a sweep)" $ do
      fmap (\m -> motionEnd m - mvStart m) (moveTo (Shaped Linger 3) Nothing (-30) 1 (-10)) `shouldBe` Just 3
      case (moveTo (Shaped Linger 4) Nothing (-30) 0 (-10), moveTo (Timed 4) Nothing (-30) 0 (-10)) of
        (Just m, Just t) -> do
          -- Linger is gain along the square: a quarter of the way in gain at half time.
          abs (levelAt m 2 - ampToDb (dbToAmp (-30) + (dbToAmp (-10) - dbToAmp (-30)) / 4)) `shouldSatisfy` (< 1.0e-9)
          abs (levelAt m 4 + 10) `shouldSatisfy` (< 1.0e-9)
          levelAt m 2 `shouldNotBe` levelAt t 2
        _ -> expectationFailure "no motion"
    it "fades to silence evenly: half way in time is half way down to the floor" $
      case moveTo (Timed 6) Nothing (-12) 0 muteDb of
        Nothing -> expectationFailure "no motion"
        Just m -> abs (levelAt m 3 - (-12 + floorDb) / 2) `shouldSatisfy` (< 1.0e-9)

    it "starts afresh when asked again, so a repeat takes its whole time" $
      case moveTo (Timed 4) Nothing (-6) 0 muteDb of
        Nothing -> expectationFailure "no motion"
        Just m -> do
          let mid = levelAt m 2
          case moveTo (Timed 4) (Just m) mid 2 muteDb of
            Nothing -> expectationFailure "no second motion"
            Just m' -> do
              motionEnd m' `shouldBe` 6
              abs (levelAt m' 2 - mid) `shouldSatisfy` (< 1.0e-9)

    it "with no time is at its target at once" $
      fmap (`levelAt` 0) (moveTo (Timed 0) Nothing (-20) 0 (-3)) `shouldBe` Just (-3)

  describe "the glides' names" $
    it "read back" $
      forM_ allGlides $ \g -> readGlide (glideName g) `shouldBe` Just g
  where
    head' xs = fromMaybe 0 (case xs of (x : _) -> Just x; [] -> Nothing)
