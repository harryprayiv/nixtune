-- | The engine in the pretend room: the named situations that went wrong
-- before, and random sessions, each held to the rules of
-- nixtune-deck.allium.
--
-- THE RULES EVERY BLOCK IS HELD TO
--
--   R1  No jumps. A source's amplitude at the start of a block is where
--       it ended the block before, and a source starts from silence.
--   R2  What is fading out never comes back up: once a newer source has
--       been heard, an older one's own gain only falls.
--   R3  Old sound never comes back. Every frame a source plays was
--       written by MPD after the last jump before that source began,
--       except the stdio leftover, which only comes first and only
--       while the source is still all but silent.
--   R4  A source is one continuous stretch of sound: each frame follows
--       the one before, or starts the next song.
--   R5  What the deck tells the clients the room hears is what the room
--       hears.
module EngineSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Data.Maybe (isJust, mapMaybe)
import Nixtune.Deck.Engine
import Nixtune.Deck.Level (Glide (..), percentToDb)
import Nixtune.Deck.MpdText (PlayState (..), Status (..), emptyStatus)
import Nixtune.Deck.Requests (Request (..), Settings (..), defaultSettings)
import Test.Hspec
import Test.QuickCheck
import World

playingStatus :: Status
playingStatus = emptyStatus {stState = Playing, stSongId = Just 1, stSong = Just 0, stElapsed = Just 1}

percentToDb' :: Int -> Double
percentToDb' p = fromIntegral (round (percentToDb p * 2) :: Int) / 2

kissatenOn :: Settings
kissatenOn = defaultSettings {kissaten = True, fadeMs = 2500}

-- | Start playing and let the lookahead fill.
playing :: Setup -> World
playing su = ticks 300 (pageCut ["play"] (start su))

-- | A Conductor client asks for the card, as the AirPlay hook does.
yields :: Int -> World -> World
yields c = deliver (ClientYield (ClientId c))

head' :: [Block] -> Block
head' (b : _) = b
head' [] = Block 0 [] Nothing Nothing (1, 1)

-- ---------------------------------------------------------------------
-- The rules
-- ---------------------------------------------------------------------

type Problem = String

rules :: World -> [Problem]
rules w = r1 bs <> r2 bs <> r3 bs <> r4 bs <> r5 lengths bs
  where
    bs = blocks w
    lengths = M.fromList [(i, fromIntegral n / fromIntegral rate) | (i, n) <- mQueue (wMpd w)]

eps :: Double
eps = 1e-9

r1 :: [Block] -> [Problem]
r1 bs = go M.empty bs
  where
    go _ [] = []
    go seen (b : rest) =
      let here = [(s, (a0, a1)) | (s, a0, a1, _) <- bEntries b]
          bad =
            [ "R1 jump: " <> show s <> " at " <> show (bTime b) <> " from " <> show prev <> " to " <> show a0
            | (s, (a0, _)) <- here
            , let prev = maybe 0 snd (M.lookup s seen)
            , abs (a0 - prev) > 1e-6
            ]
       in bad <> go (M.union (M.fromList here) seen) rest

-- | Judged on each source's own gain: the amplitude without the level,
-- which a person may be raising while a track fades.
r2 :: [Block] -> [Problem]
r2 bs = concatMap check bs
  where
    check b =
      let newest = maximum (SrcId 0 : [s | (s, _, _, _) <- bEntries b])
          (l0, l1) = bLevel b
       in [ "R2 rises: " <> show s <> " at " <> show (bTime b)
          | (s, a0, a1, _) <- bEntries b
          , l0 > 0 && l1 > 0
          , s < newest
          , a1 / l1 > a0 / l0 + eps
          , heardBefore s newest b
          ]
    heardBefore _ newest b = any (\b' -> bTime b' < bTime b && any (\(s', _, a, _) -> s' == newest && a > 0) (bEntries b')) bs

r3 :: [Block] -> [Problem]
r3 bs = concatMap check (M.toList bySource)
  where
    bySource = M.fromListWith (flip (<>)) [(s, [(a1, rs)]) | b <- bs, (s, _, a1, rs) <- bEntries b]
    check (s, plays) =
      let runs = concatMap snd plays
          real = filter ((/= 0) . spanSong) runs
          gens = map spanGen real
          leftoverLate = dropWhile ((== 0) . spanSong) runs
          lateOld = filter ((== 0) . spanSong) leftoverLate
          loudLeftover = [a | (a, rs) <- plays, any ((== 0) . spanSong) rs, a > 0.05]
       in [ "R3 " <> show s <> " mixes generations " <> show (minimum gens, maximum gens)
          | not (null gens)
          , minimum gens /= maximum gens
          ]
            <> ["R3 " <> show s <> " plays leftover after its own sound" | not (null lateOld)]
            <> ["R3 " <> show s <> " plays leftover at " <> show (maximum loudLeftover) | not (null loudLeftover)]

r4 :: [Block] -> [Problem]
r4 bs = concatMap check (M.toList bySource)
  where
    bySource = M.fromListWith (flip (<>)) [(s, rs) | b <- bs, (s, _, _, rs) <- bEntries b]
    check (s, runs) = mapMaybe (pairCheck s) (zip real (drop 1 real))
      where
        real = filter ((/= 0) . spanSong) runs
    pairCheck s (a, b)
      | spanSong a == spanSong b && spanStart b == spanStart a + spanCount a = Nothing
      | spanSong b == spanSong a + 1 && spanStart b == 0 = Nothing
      | otherwise = Just ("R4 " <> show s <> " breaks between " <> show a <> " and " <> show b)

-- | What the deck publishes as heard, against what the room hears. The
-- deck places a song's start from MPD's elapsed time, which runs ahead of
-- what the deck has read by whatever waits in the pipe (at most 21 ms
-- here, as on the player); the first 60 ms of a song are not judged. Nor
-- are the last 160 ms of a song (a card's buffer and a block): the deck
-- forgets a source once its last frame is written to the card, so a
-- track that ends under another, older one still sounding stops being
-- named a card's buffer before the room stops hearing it.
r5 :: M.Map Int Double -> [Block] -> [Problem]
r5 lengths bs = concatMap check bs
  where
    tailEnd = fromIntegral latencyFrames / fromIntegral rate + 0.01
    check b = case (bHeard b, bTruth b) of
      (Just au, Just (song, t))
        | Just h <- auHeard au
        , let said = hsElapsed h + fromIntegral (bTime b - auAt au) / 1000
        , t > 0.1
        , said > 0.06
        , maybe True (\len -> t < len - tailEnd) (M.lookup song lengths) ->
            [ "R5 at " <> show (bTime b) <> ": said " <> show (hsId h, said) <> ", heard " <> show (song, t)
            | hsId h /= song || abs (said - t) > 0.08
            ]
      _ -> []

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  describe "a skip" $ do
    it "crossfades in Kissaten mode: both tracks are heard together" $ do
      let w = ticks 400 (pageCut ["next"] (playing defaultSetup {suSettings = kissatenOn}))
          both = [b | b <- blocks w, length [() | (_, _, a, _) <- bEntries b, a > 0.25] >= 2]
      rules w `shouldBe` []
      length both `shouldSatisfy` (> 0)

    it "fades the old track out using its own sound, never silence first" $ do
      let w0 = playing defaultSetup
          w = ticks 200 (pageCut ["next"] w0)
          later = drop (length (blocks w0)) (blocks w)
          firstTwo = take 2 later
      rules w `shouldBe` []
      -- The block right after the press still carries the old source,
      -- loud, and falling.
      [length (bEntries b) | b <- firstTwo] `shouldSatisfy` all (>= 1)
      [a | b <- take 1 firstTwo, (_, _, a, _) <- bEntries b] `shouldSatisfy` any (> 0.3)

    it "never lets the old track come back, however slow MPD is" $ do
      let su = defaultSetup {suLatencies = [400, 3, 900, 50], suLeftovers = [25, 0, 7]}
          w = foldl (\x _ -> ticks 150 (pageCut ["next"] x)) (playing su) [1 :: Int .. 6]
      rules w `shouldBe` []

    it "means the track after the one the room hears, even when MPD has moved on" $ do
      let su = defaultSetup {suSongs = [(i, 10) | i <- [1 .. 6]]}
          -- 9.3 s into song 1 the room still hears song 1, and MPD,
          -- a lookahead ahead, is already writing song 2.
          w0 = ticks (930 - 300) (playing su)
          heardBefore = bTruth (last (blocks w0))
          w = ticks 500 (pageCut ["next"] w0)
      fmap fst heardBefore `shouldBe` Just 1
      fmap fst (bTruth (last (blocks w))) `shouldBe` Just 2
      rules w `shouldBe` []

  describe "a track's natural end" $ do
    let su = defaultSetup {suSettings = kissatenOn, suSongs = [(i, 10) | i <- [1 .. 4]]}
        -- Play through the end of song 1 and well into song 2.
        w = ticks (1300 - 300) (playing su)
        later = [b | b <- blocks w, bTime b > 6000]
        overlap = [b | b <- later, length [() | (_, _, a, _) <- bEntries b, a > 0.02] >= 2]
    it "is crossfaded by the deck, with MPD's own crossfade held at 0" $ do
      wXfades w `shouldSatisfy` (\xs -> not (null xs) && all (== 0) xs)
      length (wSplits w) `shouldBe` 1
      rules w `shouldBe` []
      fmap fst (bTruth (last (blocks w))) `shouldBe` Just 2

    it "keeps the room's power steady: equal power across the whole crossfade" $ do
      length overlap `shouldSatisfy` (\n -> n >= 240 && n <= 260)
      [sum [a * a | (_, _, a, _) <- bEntries b] | b <- overlap] `shouldSatisfy` all (\p -> abs (p - 1) < 0.01)

    it "starts the next song at its first frame, give or take the pipe" $ do
      let incoming = [rs | (_, to, _) <- wSplits w, b <- blocks w, (s, _, _, rs) <- bEntries b, s == to, not (null rs)]
          first' = case concat incoming of
            (r : _) -> Just r
            [] -> Nothing
          nearStart r =
            (spanSong r == 2 && spanStart r <= 120)
              || (spanSong r == 1 && spanStart r >= songFrames 10 - 120)
      first' `shouldSatisfy` maybe False nearStart

    it "tells the pages it hears both songs, one going and one coming" $ do
      let said = [B.words l | (_, l) <- wSent w, B.isPrefixOf "voices" l]
          both ws = case ws of
            ("voices" : a1 : _ : _ : st1 : _ : _ : a2 : _ : _ : st2 : _) -> (a1, st1, a2, st2) == ("1", "out", "2", "in")
            _ -> False
      said `shouldSatisfy` any both

    it "is the host's crossfade outside Kissaten mode, and none when it is 0" $ do
      let three = ticks 1000 (playing defaultSetup {suCrossfadeOff = Just 3, suSongs = [(i, 10) | i <- [1 .. 4]]})
          none = ticks 1000 (playing defaultSetup {suSongs = [(i, 10) | i <- [1 .. 4]]})
      [k | (_, _, k) <- wSplits three] `shouldSatisfy` (\ks -> length ks == 1 && all (\k -> abs (k - 3 * rate) <= 48) ks)
      wSplits none `shouldBe` []
      rules three `shouldBe` []
      rules none `shouldBe` []

    it "joins songs too short to crossfade as MPD streamed them" $ do
      let w' = ticks 1100 (playing su {suSongs = [(1, 4), (2, 0.4), (3, 6)]})
      wSplits w' `shouldBe` []
      rules w' `shouldBe` []

  describe "the law a fade follows" $ do
    it "brings a track in from silence with even loudness" $ do
      let w = ticks 200 (pageCut ["play"] (start defaultSetup {suSettings = kissatenOn}))
          firstAt = minimum [bTime b | b <- blocks w, not (null (bEntries b))]
          -- Half way through the 2.5 s fade in.
          mid = [a | b <- blocks w, bTime b == firstAt + 1240, (_, _, a, _) <- bEntries b]
      mid `shouldSatisfy` all (\a -> abs (a - 0.5 ** (5 / 3)) < 0.02)
      length mid `shouldBe` 1

    it "crossfades a skip in equal power" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn}
          w = ticks 300 (pageCut ["next"] w0)
          overlap = [b | b <- drop (length (blocks w0)) (blocks w), length [() | (_, _, a, _) <- bEntries b, a > 0.05] >= 2]
      overlap `shouldSatisfy` (not . null)
      [sum [a * a | (_, _, a, _) <- bEntries b] | b <- overlap] `shouldSatisfy` all (\p -> p > 0.9 && p < 1.1)

    it "fades a pause to silence with even loudness" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn}
          w = ticks 300 (pageCut ["pause"] w0)
          tail' = [(bTime b, a) | b <- drop (length (blocks w0)) (blocks w), (_, _, a, _) <- bEntries b]
          t0 = minimum (map fst tail')
          mid = [a | (t, a) <- tail', t == t0 + 1240]
      mid `shouldSatisfy` all (\a -> abs (a - 0.5 ** (5 / 3)) < 0.03)
      length mid `shouldBe` 1

  describe "a track started from silence" $
    it "keeps its first frame and rises from nothing" $ do
      let w = ticks 100 (pageCut ["play"] (start defaultSetup))
          firsts = [r | b <- blocks w, (_, _, _, r : _) <- bEntries b]
      take 1 firsts `shouldBe` [Span 1 0 48 1]
      rules w `shouldBe` []

  describe "a pause" $ do
    it "resumes from what the room last heard" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn}
          at = maybe (-1) snd (bTruth (last (blocks w0)))
          w1 = ticks 300 (pageCut ["pause"] w0)
          w2 = ticks 300 (pageCut ["play"] w1)
          resumed = [rs | b <- drop (length (blocks w1)) (blocks w2), (_, _, _, rs) <- bEntries b, not (null rs)]
          firstFrame = case concat resumed of
            (r : _) | spanSong r /= 0 -> Just (fromIntegral (spanStart r) / fromIntegral rate :: Double)
            (_ : r : _) -> Just (fromIntegral (spanStart r) / fromIntegral rate)
            _ -> Nothing
      rules w2 `shouldBe` []
      firstFrame `shouldSatisfy` maybe False (\t -> abs (t - at) < 0.1)

    it "forgets the faded track as soon as its fade is done, unplayed sound and all" $ do
      let w0 = playing defaultSetup
          old = maximum (SrcId 0 : [sid | (sid, _, _, _) <- bEntries (last (blocks w0))])
          w = ticks 200 (pageCut ["pause"] w0)
          withOld = [b | b <- drop (length (blocks w0)) (blocks w), any (\(sid, _, _, _) -> sid == old) (bEntries b)]
      rules w `shouldBe` []
      length withOld `shouldSatisfy` (<= 34)

    it "releases the card once the fade is done" $ do
      let w = ticks 400 (pageCut ["pause"] (playing defaultSetup))
      outputOpened (wEngine w) `shouldBe` False
      wOutput w `shouldBe` False

  describe "a Conductor client" $ do
    it "gets a skip answered as soon as the new sound is coming, not after the fade" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn}
          w1 = ticks 10 (client 7 ["next"] w0)
          w2 = ticks 300 w1
      wAnswers w1 `shouldBe` [(ClientId 7, "OK\n")]
      rules w2 `shouldBe` []

    it "gets a pause answered once the sound has faded and the card is free" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn}
          w1 = ticks 50 (client 7 ["pause"] w0)
          w2 = ticks 400 w1
      wAnswers w1 `shouldBe` []
      wAnswers w2 `shouldBe` [(ClientId 7, "OK\n")]
      wOutput w2 `shouldBe` False

  describe "a yield of the card (AirPlay)" $ do
    let sounding' bs = [bTime b | b <- bs, any (\(_, _, a, _) -> a > 0) (bEntries b)]
    it "is a hard cut: not one more block sounds, the card is dropped, and it does not wait for MPD" $ do
      -- A 60 s fade is set, and MPD takes 2.5 s to answer the pause.
      let w0 = playing defaultSetup {suSettings = kissatenOn {fadeMs = 60000}, suLatencies = [2500]}
          w = ticks 3 (yields 7 w0)
      sounding' (drop (length (blocks w0)) (blocks w)) `shouldBe` []
      wDrops w `shouldBe` 1
      wOutput w `shouldBe` False
      wAnswers w `shouldBe` [(ClientId 7, "yielded: playing\nOK\n")]
      rules w `shouldBe` []

    it "is answered when the card is free and not before" $ do
      let w1 = yields 7 (playing defaultSetup)
          w2 = ticks 2 w1
      wAnswers w1 `shouldBe` []
      wAnswers w2 `shouldBe` [(ClientId 7, "yielded: playing\nOK\n")]

    it "pauses MPD as well, and leaves the card alone while MPD is slow to do it" $ do
      let w0 = playing defaultSetup {suLatencies = [2500]}
          steps = take 60 (drop 1 (iterate (ticks 5) (yields 7 w0)))
          w = last steps
      map wOutput steps `shouldSatisfy` all not
      filter (== ["pause 1"]) (wCutsRun w) `shouldBe` [["pause 1"]]
      map fst (wAnswers w) `shouldBe` [ClientId 7]
      rules w `shouldBe` []

    it "cuts a fade already under way" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn {fadeMs = 8000}}
          w1 = ticks 100 (pageCut ["pause"] w0)
          w = ticks 40 (yields 7 w1)
      rules w `shouldBe` []
      sounding' (drop (length (blocks w1)) (blocks w)) `shouldBe` []
      wDrops w `shouldBe` 1
      wOutput w `shouldBe` False
      wAnswers w `shouldBe` [(ClientId 7, "yielded: silent\nOK\n")]

    it "cuts both tracks of a crossfade while a skip is still with MPD" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn {fadeMs = 8000}, suLatencies = [300]}
          w1 = ticks 5 (pageCut ["next"] w0)
          w = ticks 120 (yields 7 w1)
      rules w `shouldBe` []
      sounding' (drop (length (blocks w1)) (blocks w)) `shouldBe` []
      wOutput w `shouldBe` False
      map fst (wAnswers w) `shouldBe` [ClientId 7]

    it "drops a card that was already playing out its buffer" $ do
      -- The pause's fade has ended and the card is closing when the
      -- yield comes.
      let w0 = playing defaultSetup
          closing = until (not . wOutput) (ticks 1) (client 3 ["pause"] w0)
          w = ticks 3 (yields 7 closing)
      wDrops w `shouldBe` 1
      [a | (ClientId 7, a) <- wAnswers w] `shouldBe` ["yielded: silent\nOK\n"]

    it "resumes from what the room was hearing when the sound was cut" $ do
      let w0 = playing defaultSetup {suSettings = kissatenOn}
          at = maybe (-1) snd (bTruth (last (blocks w0)))
          w1 = ticks 100 (yields 7 w0)
          w2 = ticks 300 (pageCut ["play"] w1)
          resumed = [rs | b <- drop (length (blocks w1)) (blocks w2), (_, _, _, rs) <- bEntries b, not (null rs)]
          firstFrame = case concat resumed of
            (r : _) | spanSong r /= 0 -> Just (fromIntegral (spanStart r) / fromIntegral rate :: Double)
            (_ : r : _) -> Just (fromIntegral (spanStart r) / fromIntegral rate)
            _ -> Nothing
      rules w2 `shouldBe` []
      firstFrame `shouldSatisfy` maybe False (\t -> abs (t - at) < 0.1)

    it "refuses the cuts still waiting their turn, which would start MPD into a card that is gone" $ do
      let w0 = playing defaultSetup {suLatencies = [300]}
          w1 = client 4 ["seekcur 20"] (ticks 2 (pageCut ["next"] w0))
          w = ticks 200 (yields 7 w1)
      rules w `shouldBe` []
      wOutput w `shouldBe` False
      [a | (ClientId 4, a) <- wAnswers w] `shouldBe` ["ACK [5@0] {} the card was given to something else\n"]
      [a | (ClientId 7, a) <- wAnswers w] `shouldBe` ["yielded: playing\nOK\n"]
      filter (== ["seekcur 20"]) (wCutsRun w) `shouldBe` []

    it "says silent when MPD was not playing, and leaves it so" $ do
      let w = ticks 40 (yields 7 (start defaultSetup))
      wAnswers w `shouldBe` [(ClientId 7, "yielded: silent\nOK\n")]
      wOutput w `shouldBe` False

    it "comes back with a fade in when MPD is played again" $ do
      let w1 = ticks 60 (yields 7 (playing defaultSetup))
          w2 = ticks 200 (pageCut ["play"] w1)
          rises = [a | b <- drop (length (blocks w1)) (blocks w2), (_, _, a, _) <- bEntries b]
      rules w2 `shouldBe` []
      take 1 rises `shouldSatisfy` all (< 0.05)
      rises `shouldSatisfy` any (> 0.95)

  describe "a scrub" $ do
    it "stays silent while held and fades in on release" $ do
      let w0 = playing defaultSetup
          held = foldl (\x t -> ticks 25 (pageCut ["seekcur " <> B.pack (show t)] x)) (page Hold w0) [10, 15, 20, 25 :: Int]
          w = ticks 200 (page Release held)
          during = drop (length (blocks w0) + 40) (blocks held)
          released = drop (length (blocks held)) (blocks w)
          newest b = maximum (SrcId 0 : [s | (s, _, _, _) <- bEntries b])
      rules w `shouldBe` []
      [a | b <- during, (s, _, a, _) <- bEntries b, s == newest b] `shouldSatisfy` all (< 1e-9)
      [a | b <- released, (_, _, a, _) <- bEntries b] `shouldSatisfy` any (> 0.5)

    it "lapses when the page goes quiet" $ do
      let w = ticks 450 (pageCut ["seekcur 12"] (page Hold (playing defaultSetup)))
          lastB = last (blocks w)
      [a | (_, _, a, _) <- bEntries lastB] `shouldSatisfy` any (> 0.5)

  describe "MPD that never answers" $
    it "is given up on, the page is told, and the deck takes the stream again" $ do
      let w0 = playing defaultSetup
          w = ticks 1100 (pageCut ["next"] w0 {wSilent = True})
      (ConnId 1, "err MPD did not answer") `elem` wSent w `shouldBe` True
      phaseName (wEngine w) `shouldBe` "open"

  describe "the level" $
    it "moves without a jump however it is pushed" $ do
      let w0 = playing defaultSetup
          w = foldl (\x l -> ticks 7 (page (Level l) x)) w0 ([5, 90, 0, 100, 33] <> replicate 20 70 <> [1, 99])
      r1 (blocks (ticks 300 w)) `shouldBe` []

  describe "the end of the queue" $ do
    it "fades the last track playing out when something else is asked for" $ do
      -- MPD's stream ends at 4 s, while the room is a lookahead behind;
      -- play is pressed while the end of the track is still to come.
      let su = defaultSetup {suSongs = [(1, 4)]}
          w0 = ticks (360 - 300) (playing su)
          w = ticks 100 (pageCut ["play"] w0)
          later = drop (length (blocks w0)) (blocks w)
          old = [(bTime b, a) | b <- later, (s, _, a, _) <- bEntries b, s == SrcId 1]
          cutAt = bTime (head' (later <> blocks w0))
      [a | (t, a) <- old, t >= cutAt + 400] `shouldSatisfy` all (< 1.0e-9)
      rules w `shouldBe` []

    it "drops what a scrub held when the queue ran out under it" $ do
      let su = defaultSetup {suSongs = [(1, 4)]}
          -- Released while the 0.4 s it held is still being played,
          -- silently, after MPD has reached the end of the queue.
          held = ticks 20 (pageCut ["seekcur 3.6"] (page Hold (playing su)))
          w = ticks 150 (page Release held)
          later = drop (length (blocks held)) (blocks w)
      -- Only the track that was playing before the scrub, fading out.
      [a | b <- later, (s, _, a, _) <- bEntries b, s /= SrcId 1] `shouldSatisfy` all (< 1.0e-9)
      rules w `shouldBe` []

    it "plays the last track out to its end" $ do
      let su = defaultSetup {suSongs = [(1, 3), (2, 2)]}
          w = ticks 700 (pageCut ["play"] (start su))
          heard = mapMaybe bTruth (blocks w)
      rules w `shouldBe` []
      maximum [t | (s, t) <- heard, s == 2] `shouldSatisfy` (> 1.8)
      outputOpened (wEngine w) `shouldBe` False

  describe "MPD opening its output again by itself" $
    it "fades from the old stream into the new one" $ do
      let w0 = playing defaultSetup
          w = ticks 200 (deliver FeedOpened w0)
      rules w `shouldBe` []

  describe "leveling (no deck in the sample path)" $ do
    let cfg = Config (Leveling ToCard) 320 900 (Just 0)
        boot = foldl (\(e, fx) (t, ev) -> let (e', fx') = step t ev e in (e', fx <> fx')) (new cfg defaultSettings 50 0)
        linked = boot [(1, Just (Link True)), (2, Just (Report playingStatus Nothing))]
        cards fx = [d | SetCard d <- fx]
    it "puts the card at the stored level when it starts" $
      cards (snd (new cfg defaultSettings 50 0)) `shouldBe` [percentToDb' 50]
    it "moves the card promptly in half-decibel steps, never jumping, and arrives" $ do
      let (e1, _) = step 100 (Just (Asked (FromPage (ConnId 1)) (Level 90))) (fst linked)
          run' (e, acc) t = let (e', fx) = step t Nothing e in (e', acc <> cards fx)
          (_, written) = foldl run' (e1, []) [110, 120 .. 4000]
          steps = zipWith (-) (drop 1 written) written
      last written `shouldBe` (fromIntegral (round (percentToDb' 90 * 2) :: Int) / 2)
      all (\d -> d > 0 && d <= 0.5 + 1e-9) steps `shouldBe` True
    it "writes down each level the room is left at, once, with who asked for it" $ do
      let said fx = [l | Journal l <- fx, "level: " `B.isPrefixOf` l]
          run' (e, acc) t = let (e', fx) = step t Nothing e in (e', acc <> fx)
          -- A fader dragged from 50 through 40 and 30 to 14.
          drag e = foldl (\(x, acc) (t, p) -> let (x', fx) = step t (Just (Asked (FromPage (ConnId 7)) (Level p))) x in (x', acc <> fx)) (e, []) [(100, 40), (150, 30), (200, 14)]
          (e1, during) = drag (fst linked)
          (e2, arrived) = foldl run' (e1, []) [300, 400 .. 20000]
          (e3, resting) = foldl run' (e2, []) [20100, 20200 .. 40000]
          (e4, fx4) = step 40100 (Just (Asked (FromClient (ClientId 2)) (Level 25))) e3
          (_, later) = foldl run' (e4, fx4) [40200, 40300 .. 60000]
      said during `shouldBe` []
      said arrived `shouldBe` ["level: now 14 of 100, was 50, asked by a page (connection 7)"]
      said resting `shouldBe` []
      said later `shouldBe` ["level: now 25 of 100, was 14, asked by an MPD client (ClientId 2)"]
    it "runs a cut at once, as MPD's own cut, and answers a client when MPD has" $ do
      let (e1, fx1) = step 100 (Just (ClientCut (ClientId 3) Bare ["next"])) (fst linked)
          jobs = [j | Run j (DoCut _) <- fx1]
      length jobs `shouldBe` 1
      phaseName e1 `shouldBe` "running"
      case jobs of
        (j : _) -> do
          let (e2, fx2) = step 130 (Just (Finished j (Right (CutResult "OK\n" Nothing (Just playingStatus))))) e1
          [a | Answer _ a <- fx2] `shouldBe` ["OK\n"]
          phaseName e2 `shouldBe` "open"
        [] -> expectationFailure "no job"
    it "yields by pausing MPD, which lets go of the card itself, and answers when MPD has" $ do
      let (e1, fx1) = step 100 (Just (ClientYield (ClientId 3))) (fst linked)
          jobs = [(j, cjLines c) | Run j (DoCut c) <- fx1]
      map snd jobs `shouldBe` [["pause 1"]]
      case jobs of
        ((j, _) : _) -> do
          let (_, fx2) = step 130 (Just (Finished j (Right (CutResult "OK\n" Nothing (Just playingStatus {stState = Paused}))))) e1
          [a | Answer _ a <- fx2] `shouldBe` ["yielded: playing\nOK\n"]
        [] -> expectationFailure "no job"
    it "glides in Kissaten mode: sneak drifts there over seconds, in steps no one hears" $ do
      let cfgK = cfg
          linkedK =
            foldl (\(e, fx) (t, ev) -> let (e', fx') = step t ev e in (e', fx <> fx')) (new cfgK kissatenOn {glide = Sneak} 50 0) [(1, Just (Link True)), (2, Just (Report playingStatus Nothing))]
          (e1, _) = step 100 (Just (Asked (FromPage (ConnId 1)) (Level 60))) (fst linkedK)
          run' (e, acc) t = let (e', fx) = step t Nothing e in (e', acc <> [(t, d) | d <- cards fx])
          (_, written) = foldl run' (e1, []) [110, 120 .. 9000]
          arrived = [t | (t, d) <- written, d == fromIntegral (round (percentToDb 60 * 2) :: Int) / 2]
      take 1 arrived `shouldSatisfy` all (> 3000)
      all (\(a, b) -> b - a <= 0.5 + 1.0e-9 && b >= a) (zip (map snd written) (drop 1 (map snd written))) `shouldBe` True

    it "takes a level somebody else set on the card, once its own level is still" $ do
      let (e1, _) = step 1000 (Just (Report playingStatus {stVolume = Just 20} Nothing)) (fst linked)
          (_, fx2) = step 1001 (Just (PageOpened (ConnId 9))) e1
      [l | Send _ l <- fx2] `shouldContain` ["level 20 20 0"]

  describe "random sessions" $ do
    it "keep every rule" $ property $ \(Session acts lats lefts kiss xfade) ->
      let su =
            defaultSetup
              { suSettings = if kiss then kissatenOn else defaultSettings
              , suLatencies = lats
              , suLeftovers = lefts
              , suCrossfadeOff = xfade
              , suSongs = [(i, 12) | i <- [1 .. 12]]
              }
          w = foldl act (playing su) acts
       in counterexample (unlines (take 5 (rules w))) (null (rules w) && isJust (Just (wEngine w)))

    it "end with the card free and the yield answered once when they end in a yield, whatever came before" $
      property $ \(Session acts lats lefts kiss xfade) ->
        let su =
              defaultSetup
                { suSettings = if kiss then kissatenOn else defaultSettings
                , suLatencies = lats
                , suLeftovers = lefts
                , suCrossfadeOff = xfade
                , suSongs = [(i, 12) | i <- [1 .. 12]]
                }
            w0 = foldl act (playing su) acts
            -- Every cut still waiting is answered first, each as slowly
            -- as this MPD ever is.
            patienceTicks = (maximum lats * (2 + length acts) + 300) `div` 10 + 1
            w = ticks patienceTicks (yields 99 w0)
            mine = [a | (ClientId 99, a) <- wAnswers w]
         in counterexample (show (mine, wOutput w, phaseName (wEngine w))) $
              null (rules w)
                && not (wOutput w)
                && not (outputOpened (wEngine w))
                && length mine == 1
                && all (B.isPrefixOf "yielded: ") mine

-- ---------------------------------------------------------------------
-- Random sessions
-- ---------------------------------------------------------------------

data Act = Wait Int | Next | Previous | SeekTo Int | SeekBy Int | Pause | Play | Scrub [Int] | Fade' Int | Kiss Bool | GlideTo Glide | LevelTo Int | Yield
  deriving stock (Show)

data Session = Session [Act] [Int] [Int] Bool (Maybe Int)
  deriving stock (Show)

instance Arbitrary Session where
  arbitrary = do
    n <- chooseInt (3, 14)
    acts <- vectorOf n actGen
    lats <- listOf1 (frequency [(6, chooseInt (1, 60)), (2, chooseInt (60, 600)), (1, chooseInt (600, 2500))])
    lefts <- listOf1 (chooseInt (0, leftoverMost))
    Session acts lats lefts <$> arbitrary <*> elements [Just 0, Just 2, Nothing]
    where
      actGen =
        frequency
          [ (6, Wait <$> chooseInt (1, 400))
          , (3, pure Next)
          , (2, pure Previous)
          , (2, SeekTo <$> chooseInt (0, 25))
          , (2, SeekBy <$> chooseInt (-10, 10))
          , (2, pure Pause)
          , (2, pure Play)
          , (1, pure Yield)
          , (1, Scrub <$> listOf1 (chooseInt (0, 25)))
          , (1, Fade' <$> chooseInt (500, 5000))
          , (1, Kiss <$> arbitrary)
          , (1, GlideTo <$> elements [minBound .. maxBound])
          , (2, LevelTo <$> chooseInt (0, 100))
          ]
  shrink (Session acts l f k x) = [Session a l f k x | a <- shrinkList (const []) acts]

act :: World -> Act -> World
act w = \case
  Wait n -> ticks n w
  Next -> ticks 5 (pageCut ["next"] w)
  Previous -> ticks 5 (pageCut ["previous"] w)
  SeekTo t -> ticks 5 (pageCut ["seekcur " <> B.pack (show t)] w)
  SeekBy d -> ticks 5 (pageCut ["seekcur " <> (if d >= 0 then "+" else "-") <> B.pack (show (abs d))] w)
  Pause -> ticks 5 (pageCut ["pause 1"] w)
  Play -> ticks 5 (pageCut ["play"] w)
  Yield -> ticks 5 (yields 9 w)
  Scrub ts -> ticks 30 (page Release (foldl (\x t -> ticks 25 (pageCut ["seekcur " <> B.pack (show t)] x)) (page Hold w) ts))
  Fade' ms -> ticks 2 (page (Fade ms) w)
  Kiss on -> ticks 2 (page (Kissaten on) w)
  GlideTo g -> ticks 2 (page (SetGlide g) w)
  LevelTo l -> ticks 2 (page (Level l) w)