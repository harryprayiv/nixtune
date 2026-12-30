-- | The send-ahead a link needs, from the round trips seen on it.
module MarginSpec (spec) where

import Data.Int (Int64)
import Nixtune.Sendspin.Margin
import Test.Hspec
import Test.QuickCheck (NonNegative (..), property)

ms :: Int64 -> Int64
ms = (* 1000)

-- | Round trips a second apart from time 0, in milliseconds, each taken
-- as under a hundred seconds.
seen :: [Int64] -> Link
seen trips = foldl (\l (i, t) -> sample (i * 1000000) (ms (t `mod` 100000)) l) noLink (zip [0 ..] trips)

-- | The kitchen on 2026-12-30: a hundred round trips, mostly a few
-- milliseconds, with stalls of up to 370 ms.
kitchen :: [Int64]
kitchen = concat (replicate 10 [2, 1, 3, 2, 190, 2, 1, 310, 2, 6]) <> [370]

spec :: Spec
spec = do
  it "needs nothing on a link nothing has been seen on" $
    margin 0 noLink `shouldBe` 0

  it "needs nothing on a wired link" $
    margin (ms 60000) (seen (replicate 60 2)) `shouldBe` 0

  it "needs nothing while the worst is under a tenth of a second" $
    margin (ms 3000) (seen [1, 99, 1]) `shouldBe` 0

  it "covers the kitchen's link as measured: its worst and half again, and 50 ms" $ do
    let l = seen kitchen
    worst (ms 100000) l `shouldBe` ms 370
    margin (ms 100000) l `shouldBe` ms 700

  it "rises with the first slow round trip" $
    margin (ms 1000) (seen [2, 300]) `shouldBe` ms 500

  it "falls two minutes after the last slow one, and not before" $ do
    let l = sample (ms 1000) (ms 300) noLink
    margin (ms 120000) l `shouldBe` ms 500
    margin (ms 121001) l `shouldBe` 0

  it "is never more than two seconds, whatever round trip it is handed" $ do
    margin (ms 1000) (seen [5000]) `shouldBe` most
    margin 1000000 (sample 1000000 maxBound noLink) `shouldBe` most
    margin 1000000 (sample 1000000 minBound noLink) `shouldBe` 0

  it "is never less than the worst round trip in the window, up to the cap" $
    property $ \trips ->
      let l = seen (map getNonNegative trips)
          now = fromIntegral (length trips) * 1000000
          w = worst now l
       in w < calm || margin now l >= min most w

  it "is a whole number of tenths of a second" $
    property $ \trips ->
      let l = seen (map getNonNegative trips)
       in margin (fromIntegral (length trips) * 1000000) l `mod` 100000 == 0

  it "never falls when another round trip is seen at the same moment" $
    property $ \trips (NonNegative extra) ->
      let l = seen (map getNonNegative trips)
          now = fromIntegral (length trips) * 1000000
       in margin now (sample now (ms extra) l) >= margin now l

  it "keeps what it saw when the clock is handed back an earlier time" $ do
    let l = sample (ms 500) (ms 2) (sample (ms 1000) (ms 300) noLink)
    margin (ms 1000) l `shouldBe` ms 500

  it "forgets what is older than the window, so it does not grow without end" $
    seen (replicate 1000 2) `shouldSatisfy` (\l -> length (show l) < 20000)
