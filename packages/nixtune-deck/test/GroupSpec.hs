-- | A room in a group of rooms: what the multiroom coordinator asks of
-- the deck through the Conductor's nixtune_group, in the pretend room.
--
--   G1  MPD's output never changes. The coordinator asks the deck whose
--       the card is and whether the mix goes to the room's stream.
--   G2  A card that stops being the deck's is free before the
--       coordinator is answered, and the deck writes nothing to it
--       afterwards. Sound on it is taken down over the handover ramp and
--       the card played out: no step, no fade the listener would wait
--       for, and never a drop.
--   G3  On the room's stream the mix goes out whole: every fade and
--       crossfade in it, the room's level not.
--   G4  While the card is the Sendspin player's, the room's level is on
--       the card's control, there before the answer and moved along the
--       same motion afterwards.
--   G5  A card that comes back to the deck starts from nothing over the
--       same ramp, with the level in the samples again.
--   G6  Before a sounding player is let go, the control goes down to
--       silence in small steps (a hush) and the coordinator is answered
--       when it is there. The room's level is kept through it.
module GroupSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.Engine
import Nixtune.Deck.Level (dbToAmp, muteDb, percentToDb)
import Nixtune.Deck.Requests (Request (..), Settings (..), defaultSettings)
import Test.Hspec
import World

-- | Start playing and let the lookahead fill.
playing :: Setup -> World
playing su = ticks 300 (pageCut ["play"] (start su))

-- | The coordinator, as Conductor client 9.
groupAsk :: CardOwner -> Bool -> World -> World
groupAsk owner stream = deliver (ClientGroup (ClientId 9) owner stream)

answered :: World -> [B.ByteString]
answered w = [b | (ClientId 9, b) <- wAnswers w]

-- | The control's half-decibel step for a percentage.
card :: Int -> Double
card p = if p == 0 then muteDb else fromIntegral (round (percentToDb p * 2) :: Int) / 2

-- | The loudest amplitude at the end of each block since a time.
peaksSince :: Int -> World -> [Double]
peaksSince t w = [maximum (0 : [to | (_, _, to, _) <- bEntries b]) | b <- blocks w, bTime b > t]

-- | The sources sounding in each block since a time.
voicesSince :: Int -> World -> [Int]
voicesSince t w = [length [() | (_, from, to, _) <- bEntries b, from > 0 || to > 0] | b <- blocks w, bTime b > t]

kissatenOn :: Settings
kissatenOn = defaultSettings {kissaten = True, fadeMs = 2500}

spec :: Spec
spec = do
  describe "a room alone" $
    it "has the card and no stream, and is answered at once when asked for just that" $ do
      let w = groupAsk CardOurs False (playing defaultSetup)
      cardOwner (wEngine w) `shouldBe` CardOurs
      streamOn (wEngine w) `shouldBe` False
      answered w `shouldBe` ["OK\n"]
      wOutlets w `shouldBe` []

  describe "the card going to the room's Sendspin player (G2, G4)" $ do
    it "takes the sound down over the handover ramp and plays the card out, never a drop" $ do
      let w0 = playing defaultSetup {suTarget = 60}
          t0 = wTime w0
          w1 = ticks 40 (groupAsk CardPlayers False w0)
          peaks = peaksSince t0 w1
      -- Four blocks of 10 ms: down, in a straight line, to nothing.
      length peaks `shouldSatisfy` (\n -> n >= 4 && n <= 5)
      and (zipWith (>) peaks (drop 1 peaks)) `shouldBe` True
      last peaks `shouldBe` 0
      wDrops w1 `shouldBe` 0

    it "answers only once the card is free, and writes nothing to it afterwards" $ do
      let w0 = playing defaultSetup
          t0 = wTime w0
          asked = groupAsk CardPlayers False w0
          during = ticks 10 asked
          later = ticks 40 asked
      answered during `shouldBe` []
      answered later `shouldBe` ["OK\n"]
      outputOpened (wEngine later) `shouldBe` False
      cardOwner (wEngine later) `shouldBe` CardPlayers
      let w2 = ticks 300 later
      [bTime b | b <- blocks w2, bTime b > t0 + 100] `shouldBe` []

    it "puts the room's level on the card's control before it answers" $ do
      let w = ticks 40 (groupAsk CardPlayers False (playing defaultSetup {suTarget = 60}))
      map snd (wCardLevels w) `shouldBe` [card 60]
      answered w `shouldBe` ["OK\n"]

    it "then moves the level on the control, in steps of half a decibel, and arrives" $ do
      let w0 = ticks 40 (groupAsk CardPlayers False (playing defaultSetup {suTarget = 60}))
          w1 = ticks 400 (page (Level 20) w0)
          ds = map snd (wCardLevels w1)
      last ds `shouldBe` card 20
      all (\(a, b) -> b < a && a - b <= 0.5 + 1.0e-9) (zip ds (drop 1 ds)) `shouldBe` True

    it "leaves the card alone when this room's own MPD is played meanwhile" $ do
      let w0 = groupAsk CardPlayers False (start defaultSetup)
          w1 = ticks 300 (pageCut ["play"] w0)
      answered w0 `shouldBe` ["OK\n"]
      blocks w1 `shouldBe'` []

  describe "the room's stream (G3)" $ do
    it "carries the mix whole: the room's level is not in it" $ do
      let w0 = playing defaultSetup {suTarget = 50}
          t0 = wTime w0
          w1 = ticks 200 (groupAsk CardPlayers True w0)
      streamOn (wEngine w1) `shouldBe` True
      map snd (wOutlets w1) `shouldBe` [ToTheStream]
      -- After the handover the stream runs, at full scale whatever the
      -- room's level is.
      let late = [p | (b, p) <- zip [bl | bl <- blocks w1, bTime bl > t0] (peaksSince t0 w1), bTime b > t0 + 1000]
      late `shouldSatisfy` (not . null)
      all (\p -> abs (p - 1) < 1.0e-9) late `shouldBe` True
      dbToAmp (percentToDb 50) `shouldSatisfy` (< 0.5)

    it "carries a skip's crossfade, so every room of the group hears the same one" $ do
      let w0 = ticks 200 (groupAsk CardPlayers True (playing defaultSetup {suSettings = kissatenOn}))
          t0 = wTime w0
          w1 = ticks 200 (pageCut ["next"] w0)
      maximum (0 : voicesSince t0 w1) `shouldBe` 2

    it "starts at once from silence, with no card to wait for" $ do
      let w0 = groupAsk CardAway True (start defaultSetup)
          w1 = ticks 100 (pageCut ["play"] w0)
      answered w0 `shouldBe` ["OK\n"]
      blocks w1 `shouldSatisfy` (not . null)
      wCardLevels w1 `shouldBe` []

  describe "the card coming back to the deck (G5)" $ do
    it "starts from nothing over the ramp, with the level in the samples again" $ do
      let w0 = ticks 200 (groupAsk CardPlayers True (playing defaultSetup {suTarget = 50}))
          w1 = groupAsk CardOurs False w0
          t1 = wTime w1
          w2 = ticks 200 w1
          peaks = peaksSince t1 w2
          level = dbToAmp (percentToDb 50)
      map snd (wOutlets w2) `shouldBe` [ToTheStream, ToTheCard]
      cardOwner (wEngine w2) `shouldBe` CardOurs
      take 1 peaks `shouldSatisfy` all (< level)
      and (zipWith (<=) (take 4 peaks) (drop 1 (take 5 peaks))) `shouldBe` True
      abs (last peaks - level) `shouldSatisfy` (< 1.0e-9)

    it "is answered as soon as the stream has stopped" $ do
      let w0 = ticks 200 (groupAsk CardPlayers True (playing defaultSetup))
          w1 = ticks 3 (groupAsk CardOurs False w0)
      drop 1 (answered w1) `shouldBe` ["OK\n"]

  describe "asking again for what is already so" $ do
    it "is answered at once and changes nothing that sounds" $ do
      let w0 = ticks 200 (groupAsk CardPlayers True (playing defaultSetup))
          n = length (blocks w0)
          w1 = groupAsk CardPlayers True w0
      answered w1 `shouldBe` ["OK\n", "OK\n"]
      length (wOutlets w1) `shouldBe` 1
      length (blocks (ticks 10 w1)) `shouldBe` n + 10

    it "writes the level to the control again, for a control a restarted player made anew" $ do
      let w0 = ticks 40 (groupAsk CardPlayers False (playing defaultSetup {suTarget = 60}))
          w1 = groupAsk CardPlayers False w0
      map snd (wCardLevels w1) `shouldBe` [card 60, card 60]
      let alone = groupAsk CardOurs False (groupAsk CardOurs False (playing defaultSetup {suTarget = 60}))
      wCardLevels alone `shouldBe` []

  describe "a hush, before a sounding player is let go (G6)" $ do
    let held = ticks 40 (groupAsk CardPlayers False (playing defaultSetup {suTarget = 60}))
        hushAsk = deliver (ClientHush (ClientId 9))

    it "takes the control down to silence in small steps, and answers only then" $ do
      let during = ticks 20 (hushAsk held)
          settled = ticks 30 (hushAsk held)
          ds = map snd (drop 1 (wCardLevels settled))
      answered during `shouldBe` ["OK\n"]
      answered settled `shouldBe` ["OK\n", "OK\n"]
      last ds `shouldBe` muteDb
      and (zipWith (>) ds (drop 1 ds)) `shouldBe` True
      -- No step of more than 4 dB while anything can still be heard.
      all (\(a, b) -> a - b <= 4) [(a, b) | (a, b) <- zip ds (drop 1 ds), a > -45, b > muteDb] `shouldBe` True
      length ds `shouldSatisfy` (>= 20)

    it "keeps the room's level: the deck's card comes back with it in the samples" $ do
      let w0 = ticks 30 (hushAsk held)
          t0 = wTime w0
          w1 = ticks 300 (pageCut ["play"] (ticks 5 (groupAsk CardOurs False w0)))
      last (peaksSince (t0 + 500) w1) `shouldSatisfy` (\p -> abs (p - dbToAmp (percentToDb 60)) < 1.0e-6)

    it "is ended by the coordinator saying the card is still the player's" $ do
      let w0 = ticks 30 (hushAsk held)
          w1 = groupAsk CardPlayers False w0
      snd (last (wCardLevels w1)) `shouldBe` card 60

    it "is answered at once where the level is not on the control" $ do
      let w = hushAsk (playing defaultSetup {suTarget = 60})
      answered w `shouldBe` ["OK\n"]
      wCardLevels w `shouldBe` []

  describe "a leveling deck" $
    it "refuses, since MPD's outputs are the coordinator's to switch there" $ do
      let cfg = Config (Leveling ToCard) 320 900 (Just 0)
          (e0, _) = new cfg defaultSettings 50 0
          (_, fx) = step 1 (Just (ClientGroup (ClientId 9) CardPlayers False)) e0
      [b | Answer (ClientId 9) b <- fx] `shouldSatisfy` all ("ACK" `B.isPrefixOf`)
      [() | Answer _ _ <- fx] `shouldBe` [()]
  where
    shouldBe' :: [Block] -> [Int] -> Expectation
    shouldBe' bs ts = map bTime bs `shouldBe` ts
