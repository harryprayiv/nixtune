-- | The server's pure parts: packing the room's samples, timestamps, the
-- group's send-ahead, buffer accounting, the format a player gets, the
-- click track of a calibration, steering a renderer's sound onto the
-- server's clock, and the wire framing.
module StreamSpec (spec) where

import Data.Bits (shiftR)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (fromJust, isJust, isNothing)
import Nixtune.Sendspin.Audio
import Nixtune.Sendspin.Message
import Test.Hspec
import Test.QuickCheck

cd24 :: StreamFormat
cd24 = StreamFormat 44100 24 2

pcm :: Int -> PcmFormat
pcm = PcmFormat 44100 `flip` 2

-- | Runs of equal neighbours.
group' :: [Int] -> [[Int]]
group' [] = []
group' (x : xs) = let (same, rest) = span (== x) xs in (x : same) : group' rest

spec :: Spec
spec = do
  describe "packing" $ do
    it "packs MPD's 24 bits in 32-bit containers into 3 bytes, little-endian" $
      pack Low24In32 cd24 (pcm 24) (ByteString.pack [1, 2, 3, 0, 4, 5, 6, 0xff])
        `shouldBe` ByteString.pack [1, 2, 3, 4, 5, 6]
    it "keeps the top 16 bits for a player that takes only 16" $
      pack Low24In32 cd24 (pcm 16) (ByteString.pack [1, 2, 3, 0, 4, 5, 6, 0xff])
        `shouldBe` ByteString.pack [2, 3, 5, 6]
    it "takes the top three bytes of the deck's full-scale 32-bit samples" $
      pack FullScale32 cd24 (pcm 24) (ByteString.pack [9, 1, 2, 3, 9, 4, 5, 6])
        `shouldBe` ByteString.pack [1, 2, 3, 4, 5, 6]
    it "takes the top two bytes of the deck's samples for a player that takes only 16" $
      pack FullScale32 cd24 (pcm 16) (ByteString.pack [9, 1, 2, 3, 9, 4, 5, 6])
        `shouldBe` ByteString.pack [2, 3, 5, 6]
    it "makes three bytes of every four" $
      property $ \(Positive frames) ->
        let raw = ByteString.replicate (frames * inputFrameBytes cd24) 7
         in ByteString.length (pack FullScale32 cd24 (pcm 24) raw) === frames * 6

  describe "a player's first sound" $ do
    let fadeFrames = fadeInFrames (pcm 16)
        s16 bytes i = let lo = fromIntegral (ByteString.index bytes i) :: Int; hi = fromIntegral (ByteString.index bytes (i + 1)) in (lo + hi * 256 + 32768) `mod` 65536 - 32768
        s24 bytes i = let b n = fromIntegral (ByteString.index bytes (i + n)) :: Int in (b 0 + b 1 * 256 + b 2 * 65536 + 8388608) `mod` 16777216 - 8388608
        -- A steady 16-bit sample of 20000 (0x4e20), and its negative.
        steady n = ByteString.concat (replicate (n * 2) (ByteString.pack [0x20, 0x4e]))
        steadyDown n = ByteString.concat (replicate (n * 2) (ByteString.pack [0xe0, 0xb1]))
    it "takes 300 ms" $ fadeFrames `shouldBe` 13230
    it "starts from nothing and rises without a step to the whole sample" $ do
      let out = fadeIn (pcm 16) 0 (steady fadeFrames)
          left = [s16 out (i * 4) | i <- [0 .. fadeFrames - 1]]
      take 1 left `shouldBe` [0]
      and (zipWith (<=) left (drop 1 left)) `shouldBe` True
      maximum (zipWith (flip (-)) left (drop 1 left)) `shouldSatisfy` (<= 4)
      last left `shouldSatisfy` (>= 19999)
    it "keeps the sign of a sample and treats both channels alike" $ do
      let out = fadeIn (pcm 16) (fadeFrames `div` 2) (steadyDown 4)
      [s16 out (i * 2) | i <- [0 .. 7]] `shouldSatisfy` all (\v -> v < -9000 && v > -11000)
    it "carries on across chunks from the frames already sent" $ do
      let whole = fadeIn (pcm 16) 0 (steady 882)
          a = fadeIn (pcm 16) 0 (steady 441)
          b = fadeIn (pcm 16) 441 (steady 441)
      a <> b `shouldBe` whole
    it "scales 24-bit samples in three bytes" $ do
      let raw = ByteString.concat (replicate 4 (ByteString.pack [0x00, 0x00, 0xc0]))
          out = fadeIn (pcm 24) (fadeInFrames (pcm 24) `div` 2) raw
      -- 0xc00000 is -4194304; half way up the fade is half of it.
      [s24 out (i * 3) | i <- [0 .. 3]] `shouldSatisfy` all (\v -> abs (v + 2097152) < 2000)
    it "leaves the samples alone once it is over" $
      property $ \ws ->
        let raw = ByteString.pack (take (4 * (length ws `div` 4)) ws)
         in fadeIn (pcm 16) fadeFrames raw === raw

  describe "the click track" $ do
    let left16 bytes i = let lo = fromIntegral (ByteString.index bytes (i * 4)) :: Int; hi = fromIntegral (ByteString.index bytes (i * 4 + 1)) in (lo + hi * 256 + 32768) `mod` 65536 - 32768
        -- The bed never passes 128 of 16383; the click does within its
        -- first few samples.
        firstSound bytes = case [i | i <- [0 .. ByteString.length bytes `div` 4 - 1], abs (left16 bytes i) > 600] of
          (i : _) -> i
          [] -> -1
    it "puts the focus room's click on the whole multiples of the period" $ do
      -- 20 ms from 5 ms before a multiple: the click starts at frame
      -- 221, the first whose time is at or after it (220.5 frames in).
      let chunk = clickChunk (pcm 16) (3 * clickPeriod - 5000) 882 0
      ByteString.length chunk `shouldBe` 882 * 4
      firstSound chunk `shouldSatisfy` (\i -> i >= 221 && i <= 224)
    it "plays another room's click earlier by its lead, to the sample" $ do
      let near = clickChunk (pcm 16) (3 * clickPeriod - 15000) 882 0
          ahead = clickChunk (pcm 16) (3 * clickPeriod - 15000) 882 10000
      -- 10 ms at 44.1 kHz is 441 frames.
      firstSound near - firstSound ahead `shouldBe` 441
    it "is never digital silence between clicks: a bed of noise 42 dB under the click" $ do
      let chunk = clickChunk (pcm 16) (clickPeriod `div` 2) 882 0
          ls = [left16 chunk i | i <- [0 .. 881]]
      maximum (map abs ls) `shouldSatisfy` (\m -> m > 100 && m <= 128)
      length (filter (== 0) ls) `shouldSatisfy` (< 20)
      -- No run of zeros long enough for a sink to call silence.
      maximum (0 : map length (filter (all (== 0) . take 1) (group' ls))) `shouldSatisfy` (< 4)
      abs (fromIntegral (sum ls) / 882 :: Double) `shouldSatisfy` (< 12)
    it "has the same bed whatever chunks it is cut into" $ do
      let whole = clickChunk (pcm 24) 1000000 882 0
          a = clickChunk (pcm 24) 1000000 441 0
          b = clickChunk (pcm 24) 1010000 441 0
      a <> b `shouldBe` whole
    it "is the same in both channels and never clips" $
      property $ \(NonNegative k) ->
        let chunk = clickChunk (pcm 16) (fromIntegral (k :: Int) * 20000) 882 0
            s16 i = let lo = fromIntegral (ByteString.index chunk i) :: Int; hi = fromIntegral (ByteString.index chunk (i + 1)) in (lo + hi * 256 + 32768) `mod` 65536 - 32768
            frames = [(s16 (i * 4), s16 (i * 4 + 2)) | i <- [0 .. 881]]
         in conjoin [all (uncurry (==)) frames === True, all (\(l, _) -> abs l <= 16383 + 128) frames === True]
    it "starts sharply and has died away by its end" $ do
      abs (clickSample 250) `shouldSatisfy` (> 0.5)
      abs (clickSample (clickLength - 1)) `shouldSatisfy` (< 0.02)
      clickSample clickLength `shouldBe` 0
  describe "format" $ do
    let fmt c b = SupportedFormat c (PcmFormat 44100 b 2)
    it "takes the player's PCM entry at the stream's depth" $
      choosePcm cd24 [fmt "flac" 24, fmt "pcm" 16, fmt "pcm" 24] `shouldBe` Just (pcm 24)
    it "falls back to 16-bit PCM" $
      choosePcm cd24 [fmt "flac" 24, fmt "pcm" 16] `shouldBe` Just (pcm 16)
    it "refuses a player without PCM at the stream's rate" $
      choosePcm cd24 [fmt "flac" 24, SupportedFormat "pcm" (PcmFormat 48000 24 2)] `shouldBe` Nothing
    it "reads the module's stream format" $ do
      parseStreamFormat "44100:24:2" `shouldBe` Right cd24
      parseStreamFormat "96000:24:2" `shouldSatisfy` either (const True) (const False)
  describe "timeline" $ do
    it "starts the stream one send-ahead from now" $
      fst (stamp 44100 300000 1000000 882 Nothing) `shouldBe` 1300000
    it "stamps each chunk where the last one ended" $ do
      let (_, t1) = stamp 44100 300000 1000000 882 Nothing
          (ts2, _) = stamp 44100 300000 1020000 882 (Just t1)
      ts2 `shouldBe` 1300000 + framesDuration 44100 882
    it "never drifts from the sample count" $
      property $ \(Positive k) ->
        let go 0 t = t
            go n t = go (n - 1 :: Int) (snd (stamp 44100 300000 (-300000) 882 (Just t)))
         in timelineEnd 44100 (go k (Timeline 0 0)) === framesDuration 44100 (fromIntegral k * 882)
    it "restarts later, never earlier, after MPD stopped writing" $ do
      let (_, t1) = stamp 44100 300000 1000000 882 Nothing
          (ts, _) = stamp 44100 300000 9000000 882 (Just t1)
      ts `shouldBe` 9300000
    it "says for the journal when the timeline starts again, and how late the chunk was" $ do
      let (_, t1) = stamp 48000 200000 1000000 960 Nothing
      -- On time, and up to 50 ms late: the timeline goes on.
      restartLate 48000 200000 1020000 (Just t1) `shouldBe` Nothing
      restartLate 48000 200000 1070000 (Just t1) `shouldBe` Nothing
      -- 80 ms late: it starts again, 30 ms past what is allowed.
      restartLate 48000 200000 1100000 (Just t1) `shouldBe` Just 30000
      -- No timeline yet is a start, not a restart.
      restartLate 48000 200000 1000000 Nothing `shouldBe` Nothing
    it "says so exactly when the stamp does start again" $
      property $ \(NonNegative gap) (Positive ahead) ->
        let a = 100000 + (ahead `mod` 2000000)
            (_, t1) = stamp 48000 a 1000000 960 Nothing
            now = 1000000 + (gap `mod` 3000000)
            (_, t2) = stamp 48000 a now 960 (Just t1)
            startedAgain = tlBase t2 /= tlBase t1
         in (restartLate 48000 a now (Just t1) /= Nothing) === startedAgain
    it "gives every player at least its buffer plus its output delay" $ do
      sendAhead [(250, 0), (100, 400)] `shouldBe` 500000
      sendAhead [] `shouldBe` minimumSendAhead
  describe "buffer accounting" $ do
    let one = fromJust (admit 100 0 60 1000 noOutstanding)
    it "refuses a chunk that would exceed the capacity" $
      isNothing (admit 100 500 60 2000 one) `shouldBe` True
    it "frees what has finished playing" $
      isJust (admit 100 1000 60 2000 one) `shouldBe` True
  describe "steering a renderer's sound" $ do
    let -- Samples as bytes, little-endian; fromIntegral keeps the low byte.
        s16 xs = ByteString.pack (concatMap (\x -> [fromIntegral x, fromIntegral (x `shiftR` 8)]) (xs :: [Int]))
        -- Six stereo frames whose left channel counts up in hundreds
        -- and whose right counts down.
        ramp = s16 (concat [[100 * i, negate (100 * i)] | i <- [0 .. 5]])
    it "leaves a chunk alone when there is nothing to correct" $
      nudge 2 2 Keep ramp `shouldBe` ramp
    it "puts in a frame half way between its neighbours" $
      nudge 2 2 Insert ramp `shouldBe` s16 (concat [[v, negate v] | v <- [0, 100, 200, 250, 300, 400, 500]])
    it "takes a frame out and leaves the one before it half way to the one that went" $
      nudge 2 2 Drop ramp `shouldBe` s16 (concat [[v, negate v] | v <- [0, 100, 250, 400, 500]])
    it "does the same to 32-bit samples" $ do
      let s32 xs = ByteString.pack (concatMap (\x -> [fromIntegral (x `shiftR` (8 * b)) | b <- [0 .. 3]]) (xs :: [Int]))
          wide = s32 [v * 65536 | i <- [0 .. 5], v <- [100 * i, negate (100 * i)]]
      nudge 2 4 Insert wide `shouldBe` s32 [x * 65536 | v <- [0, 100, 200, 250, 300, 400, 500], x <- [v, negate v]]
      nudge 2 4 Drop wide `shouldBe` s32 [x * 65536 | v <- [0, 100, 250, 400, 500], x <- [v, negate v]]
    it "changes a chunk by exactly one frame, or not at all when it is too short to have a middle" $
      property $
        forAll (chooseInt (0, 400)) $ \frames ->
          let chunk = ByteString.replicate (frames * 8) 7
              grown = ByteString.length (nudge 2 4 Insert chunk) `div` 8
              shrunk = ByteString.length (nudge 2 4 Drop chunk) `div` 8
           in if frames < 4 then (grown, shrunk) === (frames, frames) else (grown, shrunk) === (frames + 1, frames - 1)
    it "does nothing while the renderer's clock and the server's agree" $ do
      let turns = scanl (\(_, st) _ -> steer 0 960 st) (Keep, unsteered) [1 .. 5000 :: Int]
      [n | (n, _) <- turns, n /= Keep] `shouldBe` []
    it "holds a renderer whose clock runs fast or slow within a few milliseconds, a frame at a time" $
      property $
        forAll (chooseInt (-150, 150)) $ \ppm ->
          let frameUs = 1000000 / 48000 :: Double
              -- Ten minutes of 20 ms chunks. Each chunk the renderer has
              -- delivered its 20 ms in a little more or less than that;
              -- a frame taken out or put in moves the error back by one
              -- frame's time.
              go :: (Double, Steering, Double, Int) -> Int -> (Double, Steering, Double, Int)
              go (err, st, most, count) _ =
                let drifted = err + fromIntegral ppm * 0.02
                    (how, st') = steer (round drifted) 960 st
                    err' = case how of
                      Keep -> drifted
                      Drop -> drifted - frameUs
                      Insert -> drifted + frameUs
                 in (err', st', max most (abs err'), count + (if how == Keep then 0 else 1))
              (final, _, worst, moved) = foldl go (0, unsteered, 0, 0 :: Int) [1 .. 30000 :: Int]
              -- What the gain settles at for this drift, and the frames
              -- the two clocks differ by in ten minutes.
              settles = abs (fromIntegral ppm) / steerGain
              owed = abs (fromIntegral ppm) * 600 * 48000 / 1000000 :: Double
           in counterexample (show (final, worst, moved)) $
                conjoin
                  [ property (worst <= settles * 1.2 + 200)
                  , property (abs (abs final - settles) <= settles * 0.2 + 200)
                  , property (abs (fromIntegral moved - owed) <= owed * 0.2 + 4)
                  ]
    it "never changes the rate by more than its limit, however far off it finds the stream" $ do
      let turns = scanl (\(_, st) _ -> steer 10000000 960 st) (Keep, unsteered) [1 .. 50000 :: Int]
          moved = length [() | (n, _) <- turns, n /= Keep]
      -- 500 ppm of 50000 chunks of 960 frames is 24000 frames.
      moved `shouldSatisfy` (<= 24000)

  describe "framing" $ do
    it "lays out an audio chunk as the player role defines it" $
      audioFrame 0x0102030405060708 0x0a0b0c0d (Char8.pack "pcm")
        `shouldBe` ByteString.pack ([4, 1, 2, 3, 4, 5, 6, 7, 8, 0x0a, 0x0b, 0x0c, 0x0d] <> map (fromIntegral . fromEnum) "pcm")
    it "saturates send_ahead at both ends" $ do
      sendAheadField 100 200 `shouldBe` 0
      sendAheadField (10 ^ (12 :: Int)) 0 `shouldBe` maxBound
      sendAheadField 300 100 `shouldBe` 200
    it "reassembles fragments into the original message" $ do
      let (s1, a) = reassemble noFragments (ByteString.pack [1, 2, 0, 0x7b])
          (s2, b) = reassemble s1 (ByteString.pack [1, 0, 0x7d])
          (_, c) = reassemble s2 (ByteString.pack [1, 1, 0x21])
      (a, b, c) `shouldBe` (Partial, Partial, Complete 0 (Char8.pack "{}!"))
    it "refuses a message while a fragment is in flight" $ do
      let (s1, _) = reassemble noFragments (ByteString.pack [1, 2, 0, 0x7b])
      snd (reassemble s1 (ByteString.pack [0, 0x7b])) `shouldSatisfy` isError
    it "refuses an empty message and reserved flag bits" $ do
      snd (reassemble noFragments ByteString.empty) `shouldSatisfy` isError
      snd (reassemble noFragments (ByteString.pack [1, 4, 0])) `shouldSatisfy` isError
  describe "client/init" $ do
    it "reads a version 1 init" $
      parseClientInit (Char8.pack "{\"type\":\"client/init\",\"payload\":{\"client_id\":\"abc\",\"version\":1,\"suite\":\"25519_ChaChaPoly_SHA256\"}}")
        `shouldBe` Right (ClientInit "abc" "25519_ChaChaPoly_SHA256")
    it "refuses another version before looking at the rest" $
      parseClientInit (Char8.pack "{\"type\":\"client/init\",\"payload\":{\"version\":2}}") `shouldBe` Left UnsupportedVersion
    it "calls anything else malformed" $
      parseClientInit (Char8.pack "not json") `shouldBe` Left Malformed
  where
    isError = \case
      ProtocolError _ -> True
      _ -> False
