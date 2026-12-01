-- | The pace, held to nixtune-catalog.allium's rules Hours, Quiet, Crew
-- and Rest.
module PaceSpec (spec) where

import Nixtune.Catalog.Pace
import Test.Hspec
import Test.QuickCheck

limits :: Limits
limits = Limits { steady = 10, whenIdle = 100, idleBelow = 5, idleFor = 120, hours = Nothing, maxRead = Nothing }

-- | A machine of four processors sampled every five seconds, where the
-- others use `others` of it and the catalog `own`, both 0 to 1.
samples :: [(Double, Double)] -> [Sample]
samples = go 0 0 0 0
  where
    go _ _ _ _ [] = []
    go t allTime idle own ((others, mine) : rest) =
      let allTime' = allTime + 20
          idle' = idle + 20 * (1 - others - mine)
          own' = own + 20 * mine
       in Sample (t + 5) allTime' idle' own' : go (t + 5) allTime' idle' own' rest

run :: Limits -> Int -> [Sample] -> [Mode]
run l minute = go watching
  where
    go _ [] = []
    go w (s : rest) = let (w', m) = observe l minute s w in m : go w' rest

spec :: Spec
spec = describe "the pace" $ do
  describe "hours" $ do
    it "is any time when no hours are set" $ property $ \(NonNegative m) -> inHours Nothing (m `mod` 1440)
    it "is inside a stretch within one day" $ do
      map (inHours (Just (60, 360))) [ 59, 60, 200, 359, 360 ] `shouldBe` [ False, True, True, True, False ]
    it "is inside a stretch across midnight" $ do
      map (inHours (Just (1380, 300))) [ 1379, 1380, 0, 299, 300, 720 ] `shouldBe` [ False, True, True, True, False, False ]
    it "reads HH:MM-HH:MM and refuses anything else" $ do
      parseHours "01:30-06:00" `shouldBe` Just (90, 360)
      parseHours "23:00-05:00" `shouldBe` Just (1380, 300)
      map parseHours [ "", "1-6", "25:00-06:00", "01:60-02:00", "01:00", "aa:bb-cc:dd" ] `shouldBe` replicate 6 Nothing
    it "does nothing outside the hours, however quiet the machine is" $
      run limits { hours = Just (60, 120) } 600 (samples (replicate 40 (0, 0))) `shouldSatisfy` all (== Closed)

  describe "quiet" $ do
    it "works at the steady share while the machine is in use" $
      run limits 0 (samples (replicate 40 (0.3, 0.1))) `shouldSatisfy` all (== Paced 10)
    it "goes to the idle share only after the others have been quiet for the whole time" $ do
      let modes = run limits 0 (samples (replicate 40 (0.01, 0.1)))
      -- The first sample has nothing before it, so the quiet starts at
      -- the second, and 120 s of five-second samples later it is full.
      take 25 modes `shouldSatisfy` all (== Paced 10)
      drop 26 modes `shouldSatisfy` all (== Paced 100)
    it "does not count its own work as the machine being in use" $
      last (run limits 0 (samples (replicate 40 (0.01, 0.9)))) `shouldBe` Paced 100
    it "drops back at the first busy sample, and waits the whole time again" $ do
      let modes = run limits 0 (samples (replicate 40 (0.01, 0.5) <> [ (0.5, 0.2) ] <> replicate 30 (0.01, 0.5)))
      modes !! 39 `shouldBe` Paced 100
      modes !! 40 `shouldBe` Paced 10
      take 20 (drop 41 modes) `shouldSatisfy` all (== Paced 10)
      last modes `shouldBe` Paced 100
    it "with a steady share of 0 works only when the machine is quiet" $ do
      let modes = run limits { steady = 0 } 0 (samples (replicate 10 (0.4, 0) <> replicate 40 (0.01, 0)))
      take 30 modes `shouldSatisfy` all (== Closed)
      last modes `shouldBe` Paced 100
    it "never works below the steady share for being quiet" $
      last (run limits { steady = 60, whenIdle = 20 } 0 (samples (replicate 40 (0, 0)))) `shouldBe` Paced 60
    it "reads a busy share between 0 and 1 whatever the samples say" $ property $ \(a, b, c, d, e, f) ->
      let x = othersBusy (Sample 0 a b c) (Sample 5 (a + abs d) (b + e) (c + f)) in x >= 0 && x <= 1

  describe "the purse" $ do
    it "starts empty, so nothing is owed for time before the catalog was allowed to work" $
      waitFor 10 4 (purse 0 0) `shouldSatisfy` (> 0)
    it "earns the share of the machine for every second and spends what was used" $ do
      -- 10 percent of four processors is 0.4 s of processor a second.
      -- Five seconds earn 2 s of processor, of which 1.5 was used.
      let later = earn 10 4 5 1.5 (purse 0 0)
      waitFor 10 4 later `shouldBe` 0
      -- The next second earns 0.4 and uses 1.5, which leaves a debt.
      waitFor 10 4 (earn 10 4 6 3.0 later) `shouldSatisfy` (> 0)
    it "does not save up time it had nothing to do in" $ do
      let rich = earn 10 4 3600 0 (purse 0 0)
          poorer = earn 10 4 3600 0.9 rich
      waitFor 10 4 poorer `shouldSatisfy` (> 0)
    it "waits as long as the debt takes to earn back, and never over five seconds" $ do
      let owing = earn 10 4 1 2.4 (purse 0 0)
      waitFor 10 4 owing `shouldBe` 5
      waitFor 100 4 (earn 100 4 1 4.4 (purse 0 0)) `shouldSatisfy` (\w -> w > 0.1 && w < 0.13)
    it "holds any run of work to its share, give or take the last piece" $ property $ \(Positive p) (Positive c) jobs ->
      let percent = 1 + p `mod` 100
          cores = 1 + c `mod` 16
          rate = fromIntegral percent / 100 * fromIntegral cores :: Double
          costs = map (\(Positive j) -> min 3 j) jobs :: [Double]
          -- One worker: wait for the purse, do a piece of work that
          -- takes its cost in both wall time and processor time.
          step (t, used, held) cost =
            let counted = earn percent cores t used held
                wait = waitFor percent cores counted
             in if wait > 0 then step (t + wait, used, counted) cost else (t + cost, used + cost, counted)
          (end, spent, _) = foldl step (0, 0, purse 0 0) costs
       in null costs || spent <= end * rate + 3 + 2 * rate

  describe "the crew" $ do
    it "is one worker under one processor's worth" $ do
      crew 10 4 4 `shouldBe` 1
      crew 25 4 4 `shouldBe` 1
      crew 5 1 1 `shouldBe` 1
    it "is whole workers above that, never more than the cap" $ do
      crew 100 4 4 `shouldBe` 4
      crew 100 16 2 `shouldBe` 2
      crew 60 4 4 `shouldBe` 2

  describe "the rest" $ do
    it "is nothing with no reading limit" $
      restFor Nothing 2 500000000 `shouldBe` 0
    it "holds reading to the limit" $
      -- 50 MB in 1 s against 10 MB a second is four more seconds.
      restFor (Just 10e6) 1 50000000 `shouldBe` 4
    it "is never negative and never over ten minutes" $ property $ \(Positive took) (NonNegative bytes) ->
      let r = restFor (Just 1e6) took bytes in r >= 0 && r <= 600
