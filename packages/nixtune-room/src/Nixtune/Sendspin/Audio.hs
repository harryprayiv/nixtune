-- | The arithmetic of the audio stream, kept pure: which PCM format a
-- player gets, packing the room's samples for it, when each chunk plays,
-- the group's send-ahead, the player's buffer accounting, and the click
-- track of a calibration.
--
-- Times are microseconds on the server's monotonic clock.
module Nixtune.Sendspin.Audio
  ( StreamFormat (..)
  , Container (..)
  , parseStreamFormat
  , inputFrameBytes
  , chunkFrames
  , choosePcm
  , pack
  , framesDuration
  , Timeline (..)
  , timelineEnd
  , stamp
  , sendAhead
  , minimumSendAhead
  , Outstanding
  , noOutstanding
  , admit
  , fadeInFrames
  , fadeIn
  , clickPeriod
  , clickLength
  , clickSample
  , clickChunk
  , bedSample
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Internal qualified as Internal
import Data.ByteString.Unsafe (unsafeIndex)
import Data.Foldable (find)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Int (Int64, Int8)
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (poke)
import Nixtune.Sendspin.Message (PcmFormat (..), SupportedFormat (..))
import Text.Read (readMaybe)

-- | What MPD's multiroom output writes: multiroom.streamFormat.
data StreamFormat = StreamFormat
  { sRate :: Int
  , sBits :: Int
  , sChannels :: Int
  }
  deriving stock (Eq, Show)

-- | "44100:24:2", as MPD and the module option write it. Only what every
-- Sendspin player must accept: 44.1 or 48 kHz, 16 or 24 bits, 1 or 2
-- channels.
parseStreamFormat :: Text -> Either String StreamFormat
parseStreamFormat t = case traverse (readMaybe . Text.unpack) (Text.splitOn ":" t) of
  Just [r, b, c]
    | r `elem` [44100, 48000], b `elem` [16, 24], c `elem` [1, 2] -> Right (StreamFormat r b c)
  _ -> Left ("stream format must be rate:bits:channels with rate 44100 or 48000, bits 16 or 24, channels 1 or 2: " <> Text.unpack t)

-- | How a 24-bit sample sits in the four bytes it is written in.
data Container
  = -- | MPD's fifo output: the 24 bits in the low three bytes.
    Low24In32
  | -- | nixtune-deck: a full-scale 32-bit sample, whose top three bytes
    -- are the 24 bits.
    FullScale32
  deriving stock (Eq, Show)

-- | 24-bit samples are written in 32-bit containers and 16-bit samples
-- in 16 bits, little-endian.
inputFrameBytes :: StreamFormat -> Int
inputFrameBytes f = sChannels f * (if sBits f == 24 then 4 else 2)

-- | 20 ms of frames.
chunkFrames :: StreamFormat -> Int
chunkFrames f = sRate f `div` 50

-- | The player's PCM entry at the stream's rate and channels: at the
-- stream's depth when listed, else at 16 bits, which every player that
-- lists PCM at all must take. Nothing when it lists neither.
choosePcm :: StreamFormat -> [SupportedFormat] -> Maybe PcmFormat
choosePcm f formats =
  find (== wanted (sBits f)) pcm `orElse` find (== wanted 16) pcm
  where
    pcm = [sfFormat s | s <- formats, sfCodec s == "pcm"]
    wanted b = PcmFormat (sRate f) b (sChannels f)
    orElse (Just a) _ = Just a
    orElse Nothing b = b

-- | The room's samples, little-endian, packed for the player: 24 bits
-- in 3 bytes, or the top 16 bits of a 24-bit sample. The input is whole
-- frames.
pack :: Container -> StreamFormat -> PcmFormat -> ByteString -> ByteString
pack box f out input = case (sBits f, pcmBits out, box) of
  (24, 24, Low24In32) -> repack 4 [0, 1, 2]
  (24, _, Low24In32) -> repack 4 [1, 2]
  (24, 24, FullScale32) -> repack 4 [1, 2, 3]
  (24, _, FullScale32) -> repack 4 [2, 3]
  _ -> input
  where
    samples = ByteString.length input `div` 4
    repack width keep =
      let k = length keep
       in Internal.unsafeCreate (samples * k) $ \dst ->
            let go i
                  | i >= samples = pure ()
                  | otherwise = do
                      write dst (i * k) [unsafeIndex input (i * width + j) | j <- keep]
                      go (i + 1)
             in go 0
    write :: Ptr Word8 -> Int -> [Word8] -> IO ()
    write dst at bytes = sequence_ [poke (dst `plusPtr` (at + n)) b | (n, b) <- zip [0 ..] bytes]

-- | How many frames a player's first sound takes to come up: 300 ms.
fadeInFrames :: PcmFormat -> Int
fadeInFrames f = pcmRate f * 3 `div` 10

-- | A chunk for a player that has just started to stream, with so many
-- frames of its fade-in already sent: each sample scaled along a raised
-- cosine from nothing to whole over 'fadeInFrames'. A player joins a
-- stream wherever the music is, and without this its first sample is
-- the middle of a waveform, heard as a pop. The same chunk once the
-- fade is over.
fadeIn :: PcmFormat -> Int -> ByteString -> ByteString
fadeIn f done input
  | done >= total = input
  | otherwise =
      Internal.unsafeCreate (frames * channels * width) $ \dst ->
        let go i
              | i >= frames = pure ()
              | otherwise = do
                  let u = min 1 (fromIntegral (done + i) / fromIntegral total) :: Double
                      g = (1 - cos (pi * u)) / 2
                  sequence_
                    [ let at = (i * channels + c) * width
                          n = round (fromIntegral (sampleAt at) * g) :: Int
                       in sequence_ [poke (dst `plusPtr` (at + b)) (fromIntegral (n `shiftR` (8 * b)) :: Word8) | b <- [0 .. width - 1]]
                    | c <- [0 .. channels - 1]
                    ]
                  go (i + 1)
         in go 0
  where
    total = fadeInFrames f
    width = if pcmBits f == 24 then 3 else 2
    channels = pcmChannels f
    frames = ByteString.length input `div` (channels * width)
    -- Little-endian and signed: the top byte carries the sign.
    sampleAt :: Int -> Int
    sampleAt at =
      let low = foldr (\b acc -> acc `shiftL` 8 .|. fromIntegral (unsafeIndex input (at + b))) 0 [0 .. width - 2]
          top = fromIntegral (fromIntegral (unsafeIndex input (at + width - 1)) :: Int8) :: Int
       in top `shiftL` (8 * (width - 1)) .|. low

framesDuration :: Int -> Int64 -> Int64
framesDuration rate n = n * 1000000 `div` fromIntegral rate

-- | Where the stream is: the time its first sample since the last
-- (re)start plays, and how many frames have been stamped since.
-- Timestamps come from the frame count, so they never drift from the
-- sample clock.
data Timeline = Timeline
  { tlBase :: Int64
  , tlFrames :: Int64
  }
  deriving stock (Eq, Show)

timelineEnd :: Int -> Timeline -> Int64
timelineEnd rate t = tlBase t + framesDuration rate (tlFrames t)

-- | The timestamp of the next chunk of n frames, and the timeline after
-- it. The stream restarts at now + send-ahead when there is none, and
-- when the next timestamp has fallen too far behind that: after MPD
-- stopped writing for a while, or when the send-ahead has grown. A
-- restart only ever moves the timeline later, so no audio overlaps.
stamp :: Int -> Int64 -> Int64 -> Int64 -> Maybe Timeline -> (Int64, Timeline)
stamp rate ahead now n current = (ts, t {tlFrames = tlFrames t + n})
  where
    fresh = Timeline (now + ahead) 0
    slack = min 50000 (ahead `div` 2)
    t = case current of
      Just c | timelineEnd rate c >= now + ahead - slack -> c
      _ -> fresh
    ts = timelineEnd rate t

-- | Never less than this, so a player reporting no buffer still gets the
-- chunk before its time.
minimumSendAhead :: Int64
minimumSendAhead = 100000

-- | The group's send-ahead: the largest min_buffer_ms plus
-- output_delay_ms among the players streaming.
sendAhead :: [(Int64, Int64)] -> Int64
sendAhead timings = maximum (minimumSendAhead : [(minBuf + delay) * 1000 | (minBuf, delay) <- timings])

-- | Chunks sent and not yet finished playing: completion time and size.
newtype Outstanding = Outstanding (Seq (Int64, Int))

noOutstanding :: Outstanding
noOutstanding = Outstanding Seq.empty

-- | Player Buffer Accounting: whether a chunk of this size, finishing at
-- this time, fits under the player's capacity now.
admit :: Int -> Int64 -> Int -> Int64 -> Outstanding -> Maybe Outstanding
admit capacity now size completion (Outstanding s0)
  | total + size > capacity = Nothing
  | otherwise = Just (Outstanding (s |> (completion, size)))
  where
    s = dropDone s0
    total = sum (fmap snd s)
    dropDone q = case viewl q of
      (c, _) :< rest | c <= now -> dropDone rest
      _ -> q

-- ---------------------------------------------------------------------
-- The click track of a calibration
-- ---------------------------------------------------------------------

-- | One click every this many microseconds. The focus room's clicks
-- leave its speakers at the whole multiples of it on the server's clock,
-- which is all a page needs to know to draw them as they sound.
clickPeriod :: Int64
clickPeriod = 750000

-- | How long a click lasts, in microseconds.
clickLength :: Int64
clickLength = 12000

-- | The click at a time into it, in microseconds: a 1 kHz tone that
-- starts within a quarter of a millisecond and dies away in a few, from
-- -1 to 1. The sharp start is what an ear lines two clicks up by: two
-- that are apart are heard as a flam, two that coincide as one.
clickSample :: Int64 -> Double
clickSample p
  | p < 0 || p >= clickLength = 0
  | otherwise = attack * decay * sin (2 * pi * 1000 * t)
  where
    t = fromIntegral p / 1000000 :: Double
    attack = min 1 (fromIntegral p / 250)
    decay = exp (negate (fromIntegral p) / 2500)

-- | The bed under the click track at a time: white noise 42 dB under
-- the click, the same in every room, from -1 to 1. It is there so the
-- track is never digital silence. An HDMI sink (a monitor, an audio
-- extractor, a receiver) mutes its output on digital silence and takes
-- longer to open again than a click lasts, so a track of clicks in
-- silence is never heard through one, while music is: on labtunes
-- (vc4-hdmi) on 2026-12-14 the clicks were unheard at any level and the
-- music played. The bed is also how a room is known to be playing the
-- track at all: turned up, it is a faint hiss.
bedSample :: Int64 -> Double
bedSample t =
  let h = (fromIntegral t * 2654435761 + 40503) :: Word32
      x = (h `xor` (h `shiftR` 15)) * 2246822519
      y = x `xor` (x `shiftR` 13)
   in fromIntegral (y .&. 0xffff) / 32768 - 1

-- | How far under the click's peak the bed's is, as a factor: 42 dB.
bedLevel :: Double
bedLevel = 1 / 128

-- | A chunk of the click track for one player: so many frames from a
-- timestamp, the bed and on it the clicks, in the player's PCM format. A
-- room's lead is how long before the focus room's click its own leaves
-- its speakers; the focus room's is 0. The click is placed to the
-- sample, so a change of lead is heard at the very next click.
clickChunk :: PcmFormat -> Int64 -> Int -> Int64 -> ByteString
clickChunk f ts frames lead =
  Internal.unsafeCreate (frames * width * channels) $ \dst ->
    let go i
          | i >= frames = pure ()
          | otherwise = do
              let t = ts + fromIntegral i * 1000000 `div` fromIntegral (pcmRate f)
                  v = clickSample ((t + lead) `mod` clickPeriod) + bedLevel * bedSample t
                  n = round (v * peak) :: Int
              sequence_
                [ poke (dst `plusPtr` ((i * channels + c) * width + b)) (fromIntegral (n `shiftR` (8 * b)) :: Word8)
                | c <- [0 .. channels - 1]
                , b <- [0 .. width - 1]
                ]
              go (i + 1)
     in go 0
  where
    width = if pcmBits f == 24 then 3 else 2
    channels = pcmChannels f
    -- Half of full scale: loud enough to place by ear at a room's usual
    -- level, with room to spare.
    peak = if pcmBits f == 24 then 4194303 else 16383 :: Double
