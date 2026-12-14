-- | A level over a time a client chose, and a mute that remembers: what
-- Home Assistant asks for through the Conductor (nixtune_fade,
-- nixtune_mute, nixtune_unmute). Driven through the engine on a leveling
-- deck, where every change of level is a write to the card that can be
-- watched with its time.
module MuteSpec (spec) where

import Nixtune.Deck.Engine
import Nixtune.Deck.Level (Glide (..), muteDb, percentToDb)
import Nixtune.Deck.MpdText (PlayState (..), Status (..), emptyStatus)
import Nixtune.Deck.Requests (Request (..), Settings (..), defaultSettings)
import Test.Hspec

playingStatus :: Status
playingStatus = emptyStatus {stState = Playing, stSongId = Just 1, stSong = Just 0, stElapsed = Just 1}

cfg :: Config
cfg = Config (Leveling ToCard) 320 900 (Just 0)

-- | A deck at a level, linked to a playing MPD.
deck :: Settings -> Int -> Engine
deck s target =
  fst $
    foldl
      (\(e, fx) (t, ev) -> let (e', fx') = step t ev e in (e', fx <> fx'))
      (new cfg s target 0)
      [(1, Just (Link True)), (2, Just (Report playingStatus Nothing))]

-- | What a Conductor client asks for, at a time.
ask :: Int -> Request -> Engine -> Engine
ask t req e = fst (step t (Just (Asked (FromClient (ClientId 7)) req)) e)

-- | A page sets the level, at a time.
pageLevel :: Int -> Int -> Engine -> Engine
pageLevel t p e = fst (step t (Just (Asked (FromPage (ConnId 1)) (Level p))) e)

-- | Every write to the card, with its time, ticking every 10 ms.
writes :: Engine -> [Int] -> (Engine, [(Int, Double)])
writes e0 = foldl one (e0, [])
  where
    one (e, acc) t = let (e', fx) = step t Nothing e in (e', acc <> [(t, d) | SetCard d <- fx])

-- | The card's level as the deck writes it: in half decibels.
card :: Int -> Double
card p = if p == 0 then muteDb else fromIntegral (round (percentToDb p * 2) :: Int) / 2

-- | When the card first reached a level.
arrival :: Double -> [(Int, Double)] -> Maybe Int
arrival d ws = case [t | (t, x) <- ws, x == d] of
  (t : _) -> Just t
  [] -> Nothing

spec :: Spec
spec = do
  describe "nixtune_fade" $ do
    it "moves for exactly the time it was given, outside Kissaten mode" $ do
      -- The card reaches the target's half decibel a little before the
      -- end, where the curve eases in; the motion itself ends on time.
      let e1 = ask 100 (LevelOver 80 5000) (deck defaultSettings 30)
          at t = fst (writes e1 [110, 120 .. t])
          (_, ws) = writes e1 [110, 120 .. 7000]
      moving (at 5090) `shouldBe` True
      moving (at 5110) `shouldBe` False
      arrival (card 80) ws `shouldSatisfy` maybe False (\t -> t >= 4500 && t <= 5110)

    it "arrives in the time it was given in Kissaten mode too, not along the glide" $ do
      let k = defaultSettings {kissaten = True, glide = Sneak}
          (_, ws) = writes (ask 100 (LevelOver 80 1000) (deck k 30)) [110, 120 .. 7000]
      arrival (card 80) ws `shouldSatisfy` maybe False (\t -> t >= 900 && t <= 1110)

    it "moves the card one way, in half-decibel steps, never jumping" $ do
      let (_, ws) = writes (ask 100 (LevelOver 10 3000) (deck defaultSettings 90)) [110, 120 .. 4000]
          ds = map snd ws
      all (\(a, b) -> b < a && a - b <= 0.5 + 1.0e-9) (zip ds (drop 1 ds)) `shouldBe` True

  describe "nixtune_mute and nixtune_unmute" $ do
    it "mute goes to silence in its time and unmute comes back to the level it left" $ do
      let (e1, ws1) = writes (ask 100 (Mute 3000) (deck defaultSettings 50)) [110, 120 .. 4000]
          (_, ws2) = writes (ask 4000 (Unmute 2000) e1) [4010, 4020 .. 7000]
      arrival muteDb ws1 `shouldSatisfy` maybe False (\t -> t >= 2900 && t <= 3110)
      arrival (card 50) ws2 `shouldSatisfy` maybe False (\t -> t >= 5800 && t <= 6110)

    it "keeps the level through a second mute" $ do
      let e1 = fst (writes (ask 100 (Mute 1000) (deck defaultSettings 50)) [110, 120 .. 1500])
          e2 = fst (writes (ask 1500 (Mute 1000) e1) [1510, 1520 .. 3000])
          (_, ws) = writes (ask 3000 (Unmute 1000) e2) [3010, 3020 .. 5000]
      arrival (card 50) ws `shouldSatisfy` maybe False (\t -> t >= 3900 && t <= 4110)

    it "leaves a level somebody set since the mute as it is" $ do
      let e1 = fst (writes (ask 100 (Mute 1000) (deck defaultSettings 50)) [110, 120 .. 1500])
          e2 = fst (writes (pageLevel 1500 20 e1) [1510, 1520 .. 4000])
          (_, ws) = writes (ask 4000 (Unmute 1000) e2) [4010, 4020 .. 6000]
      ws `shouldBe` []

    it "does not come back after a page has set silence itself and then a fade" $ do
      let e1 = fst (writes (ask 100 (Mute 1000) (deck defaultSettings 50)) [110, 120 .. 1500])
          e2 = fst (writes (ask 1500 (LevelOver 0 500) e1) [1510, 1520 .. 2500])
          (_, ws) = writes (ask 2500 (Unmute 1000) e2) [2510, 2520 .. 4000]
      ws `shouldBe` []

    it "does nothing on an unmute with no mute before it" $ do
      let (_, ws) = writes (ask 100 (Unmute 1000) (deck defaultSettings 0)) [110, 120 .. 2000]
      ws `shouldBe` []
