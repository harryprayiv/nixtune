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

  it "falls thirty minutes after the last slow one, and not before" $ do
    let l = sample (ms 1000) (ms 300) noLink
    margin (ms 1800000) l `shouldBe` ms 500
    margin (ms 1801001) l `shouldBe` 0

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
    seen (replicate 5000 2) `shouldSatisfy` (\l -> length (show l) < 60000)


  describe "what is held while a timeline plays" $ do
    it "starts a timeline holding twice the need, and nothing for a calm link" $ do
      decide 0 0 Fresh noneHeld `shouldBe` (Held 0 Nothing, False)
      decide 0 (ms 500) Fresh noneHeld `shouldBe` (Held (ms 1000) Nothing, False)
      decide 0 (ms 1500) Fresh noneHeld `shouldBe` (Held most Nothing, False)

    it "keeps what is held when the timeline starts again late, and takes more if the link needs it" $ do
      decide (ms 9000) (ms 100) Late (Held (ms 1000) (Just (ms 5000))) `shouldBe` (Held (ms 1000) (Just (ms 5000)), False)
      decide (ms 9000) (ms 800) Late (Held (ms 1000) Nothing) `shouldBe` (Held (ms 1600) Nothing, False)

    it "plays on untouched while the need stays within what is held" $ do
      let held = Held (ms 1000) Nothing
      decide (ms 5000) (ms 700) Playing held `shouldBe` (held, False)
      decide (ms 5000) (ms 1000) Playing held `shouldBe` (held, False)

    it "raises once when the need grows past it, and asks for the restart" $
      decide (ms 5000) (ms 1100) Playing (Held (ms 1000) Nothing) `shouldBe` (Held most (Just (ms 5000)), True)

    it "does not raise again within two minutes, and may after" $ do
      let held = Held (ms 600) (Just (ms 5000))
      decide (ms 60000) (ms 900) Playing held `shouldBe` (held, False)
      decide (ms 125000) (ms 900) Playing held `shouldBe` (Held (ms 1800) (Just (ms 125000)), True)

    it "on the lab's journal of 2026-12-30 restarts once where the first version moved seven times" $ do
      -- (seconds after 15:39:57, the need the link showed then, in ms)
      let needs = [(0, 500), (173, 600), (482, 600), (494, 600), (500, 600), (702, 900), (721, 1100)]
          step (held, n) (t, need) =
            let (held', raised) = decide (ms (t * 1000)) (ms need) Playing held
             in (held', if raised then n + 1 else n :: Int)
          -- The timeline had started with nothing seen on the link.
          (final, raises) = foldl step (noneHeld, 0) needs
      raises `shouldBe` 2
      hAhead final `shouldBe` most

    it "never restarts a playing timeline twice within two minutes, whatever the link does" $
      property $ \steps ->
        let go _ _ [] = True
            go held t ((NonNegative dt, NonNegative need) : rest) =
              let t' = t + ms (dt `mod` 300000)
                  (held', raised) = decide t' (ms (need `mod` 3000)) Playing held
                  ok = not raised || maybe True (\was -> t' - was >= cooldown) (hRaisedAt held)
               in ok && go held' t' rest
         in go noneHeld 0 steps

    it "never holds less than before while a timeline plays, and never more than the cap" $
      property $ \(NonNegative now) (NonNegative need) (NonNegative had) ->
        let held = Held (ms (had `mod` 2001)) Nothing
            (held', _) = decide (ms now) (ms (need `mod` 3000)) Playing held
         in hAhead held' >= hAhead held && hAhead held' <= most
