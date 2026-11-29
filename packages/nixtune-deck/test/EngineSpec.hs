-- | The engine in the pretend room: the named situations that went wrong
-- before, and random sessions, each held to the rules of
-- nixtune-deck.allium.
--
-- THE RULES EVERY BLOCK IS HELD TO
--
--   R1  No jumps. A source's amplitude at the start of a block is where
--       it ended the block before, and a source starts from silence.
--   R2  What is fading out never comes back up: once a newer source has
--       been heard, an older one only falls.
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
import Nixtune.Deck.MpdText (PlayState (..), Status (..), emptyStatus)
import Nixtune.Deck.Shape (percentToDb)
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

-- ---------------------------------------------------------------------
-- The rules
-- ---------------------------------------------------------------------

type Problem = String

rules :: World -> [Problem]
rules w = r1 bs <> r2 bs <> r3 bs <> r4 bs <> r5 bs
  where
    bs = blocks w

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

r2 :: [Block] -> [Problem]
r2 bs = concatMap check bs
  where
    check b =
      let newest = maximum (SrcId 0 : [s | (s, _, _, _) <- bEntries b])
       in [ "R2 rises: " <> show s <> " at " <> show (bTime b)
          | (s, a0, a1, _) <- bEntries b
          , s < newest
          , a1 > a0 + eps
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
-- here, as on the player); the first 60 ms of a song are not judged.
r5 :: [Block] -> [Problem]
r5 bs = concatMap check bs
  where
    check b = case (bHeard b, bTruth b) of
      (Just au, Just (song, t))
        | Just h <- auHeard au
        , let said = hsElapsed h + fromIntegral (bTime b - auAt au) / 1000
        , t > 0.1
        , said > 0.06 ->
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
      let su = defaultSetup {suSettings = kissatenOn, suSongs = [(i, 10) | i <- [1 .. 6]]}
          -- 9.3 s into song 1 the room still hears song 1, and MPD,
          -- 2.7 s ahead, is already writing song 2.
          w0 = ticks (930 - 300) (playing su)
          heardBefore = bTruth (last (blocks w0))
          w = ticks 500 (pageCut ["next"] w0)
      fmap fst heardBefore `shouldBe` Just 1
      fmap fst (bTruth (last (blocks w))) `shouldBe` Just 2
      rules w `shouldBe` []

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

    it "releases the card once the fade is done" $ do
      let w = ticks 400 (pageCut ["pause"] (playing defaultSetup))
      outputOpened (wEngine w) `shouldBe` False
      wOutput w `shouldBe` False

  describe "a front door client" $ do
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

  describe "the end of the queue" $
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
    it "moves the card in half-decibel steps, never jumping, and arrives" $ do
      let (e1, _) = step 100 (Just (Asked (FromPage (ConnId 1)) (Level 90))) (fst linked)
          run' (e, acc) t = let (e', fx) = step t Nothing e in (e', acc <> cards fx)
          (_, written) = foldl run' (e1, []) [110, 120 .. 4000]
          steps = zipWith (-) (drop 1 written) written
      last written `shouldBe` (fromIntegral (round (percentToDb' 90 * 2) :: Int) / 2)
      all (\d -> d > 0 && d <= 0.5 + 1e-9) steps `shouldBe` True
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
    it "takes a level somebody else set on the card, once its own spring is still" $ do
      let (e1, _) = step 1000 (Just (Report playingStatus {stVolume = Just 20} Nothing)) (fst linked)
          (_, fx2) = step 1001 (Just (PageOpened (ConnId 9))) e1
      [l | Send _ l <- fx2] `shouldContain` ["level 20 20 0"]

  describe "random sessions" $
    it "keep every rule" $ property $ \(Session acts lats lefts kiss) ->
      let su =
            defaultSetup
              { suSettings = if kiss then kissatenOn else defaultSettings
              , suLatencies = lats
              , suLeftovers = lefts
              }
          w = foldl act (playing su) acts
       in counterexample (unlines (take 5 (rules w))) (null (rules w) && isJust (Just (wEngine w)))

-- ---------------------------------------------------------------------
-- Random sessions
-- ---------------------------------------------------------------------

data Act = Wait Int | Next | Previous | SeekTo Int | SeekBy Int | Pause | Play | Scrub [Int] | Fade' Int | Kiss Bool
  deriving stock (Show)

data Session = Session [Act] [Int] [Int] Bool
  deriving stock (Show)

instance Arbitrary Session where
  arbitrary = do
    n <- chooseInt (3, 14)
    acts <- vectorOf n actGen
    lats <- listOf1 (frequency [(6, chooseInt (1, 60)), (2, chooseInt (60, 600)), (1, chooseInt (600, 2500))])
    lefts <- listOf1 (chooseInt (0, leftoverMost))
    Session acts lats lefts <$> arbitrary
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
          , (1, Scrub <$> listOf1 (chooseInt (0, 25)))
          , (1, Fade' <$> chooseInt (500, 5000))
          , (1, Kiss <$> arbitrary)
          ]
  shrink (Session acts l f k) = [Session a l f k | a <- shrinkList (const []) acts]

act :: World -> Act -> World
act w = \case
  Wait n -> ticks n w
  Next -> ticks 5 (pageCut ["next"] w)
  Previous -> ticks 5 (pageCut ["previous"] w)
  SeekTo t -> ticks 5 (pageCut ["seekcur " <> B.pack (show t)] w)
  SeekBy d -> ticks 5 (pageCut ["seekcur " <> (if d >= 0 then "+" else "-") <> B.pack (show (abs d))] w)
  Pause -> ticks 5 (pageCut ["pause 1"] w)
  Play -> ticks 5 (pageCut ["play"] w)
  Scrub ts -> ticks 30 (page Release (foldl (\x t -> ticks 25 (pageCut ["seekcur " <> B.pack (show t)] x)) (page Hold w) ts))
  Fade' ms -> ticks 2 (page (Fade ms) w)
  Kiss on -> ticks 2 (page (Kissaten on) w)
