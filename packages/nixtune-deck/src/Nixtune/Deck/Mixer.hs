-- | The samples: each source's buffered sound, the mix of a block from
-- the engine's plan, and the card.
--
-- MPD sends 32-bit float samples, interleaved, at one fixed rate and
-- channel count (services.nixtune.seamless). A block is mixed in double
-- precision: each source's samples times an amplitude that moves in a
-- straight line across the block from the plan's start to its end, which
-- at 10 ms a block follows the engine's curves without a step anyone
-- could hear. The sum is written to the card as 32-bit integers, or for
-- a 16-bit output as 16-bit integers with triangular dither.
--
-- The room's multiroom stream takes the same mix. A group's stream is at
-- 44.1 or 48 kHz, which is what every Sendspin player takes, and a deck
-- on a DAC runs at twice or four times that (services.nixtune.seamless),
-- so the mix is brought down on its way to the stream ('Down'): low-pass
-- filtered at the stream's half rate and every second or fourth frame
-- kept. The filter carries its history from one block to the next, so
-- the stream is one unbroken signal.
--
-- The card is written through aplay, one process for as long as there
-- is sound, reading raw samples on its standard input. aplay owns the
-- card's buffer, recovers from an underrun by itself, and lets go of the
-- card when its input ends, once it has played out what it holds. For a
-- hard cut (AirPlay taking the card) aplay is killed instead, and what
-- it held is not played.
module Nixtune.Deck.Mixer
  ( Sample (..)
  , sampleBytes
  , Buffers
  , newBuffers
  , addChunk
  , dropSource
  , splitSource
  , takeFrames
  , mixFrames
  , Down
  , newDown
  , downFactor
  , downTaps
  , mixFramesDown
  , Card (..)
  , CardOut
  , newCardOut
  , cardOpen
  , cardDrop
  , cardIsOpen
  , cardWrite
  , cardClose
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, void, when)
import Data.Bits (shiftL, shiftR, xor)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Int (Int16, Int32)
import Data.Foldable (toList)
import Data.IORef
import Data.Map.Strict qualified as M
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import Data.Sequence qualified as Seq
import Data.Word (Word32)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (advancePtr, allocaArray, copyArray, moveArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekElemOff, pokeByteOff, pokeElemOff)
import GHC.IO.FD (fdFD)
import GHC.IO.Handle.FD (handleToFd)
import Nixtune.Deck.Engine (SrcId)
import System.Exit (ExitCode)
import System.IO (BufferMode (..), Handle, hClose, hSetBinaryMode, hSetBuffering)
import System.Posix.Internals (c_fcntl_write)
import System.Process

-- | What the card is written as.
data Sample
  = -- | 32-bit integers.
    S32
  | -- | 16-bit integers, dithered.
    S16
  deriving stock (Eq, Show)

-- | Bytes a sample of the card's format takes.
sampleBytes :: Sample -> Int
sampleBytes S32 = 4
sampleBytes S16 = 2

-- ---------------------------------------------------------------------
-- Buffers
-- ---------------------------------------------------------------------

-- | Each source's sound not yet played, as the chunks it arrived in; the
-- first may have been partly played already.
newtype Buffers = Buffers (IORef (M.Map SrcId (Seq BS.ByteString)))

-- | No source has any sound yet.
newBuffers :: IO Buffers
newBuffers = Buffers <$> newIORef M.empty

-- | Sound has arrived for a source.
addChunk :: Buffers -> SrcId -> BS.ByteString -> IO ()
addChunk (Buffers r) sid bs = modifyIORef' r (M.alter (Just . maybe (Seq.singleton bs) (|> bs)) sid)

-- | A source is gone; its sound is dropped.
dropSource :: Buffers -> SrcId -> IO ()
dropSource (Buffers r) sid = modifyIORef' r (M.delete sid)

-- | Split a source's sound not yet played: its first n bytes stay with
-- it, and the rest become another source's. A track's natural end is
-- crossfaded this way: the next song's sound, already in the first
-- source's buffer, starts a source of its own.
splitSource :: Buffers -> SrcId -> SrcId -> Int -> IO ()
splitSource (Buffers r) from to n = modifyIORef' r $ \m -> case M.lookup from m of
  Nothing -> m
  Just q ->
    let (front, back) = cutAt n q
     in M.insert to back (M.insert from front m)

-- | Take up to n bytes from a source, as slices of its chunks.
takeFrames :: Buffers -> SrcId -> Int -> IO [BS.ByteString]
takeFrames (Buffers r) sid n = do
  m <- readIORef r
  case M.lookup sid m of
    Nothing -> pure []
    Just q -> do
      let (got, left) = cutAt n q
      writeIORef r (M.insert sid left m)
      pure (toList got)

-- | The first n bytes of a run of chunks, and the rest.
cutAt :: Int -> Seq BS.ByteString -> (Seq BS.ByteString, Seq BS.ByteString)
cutAt n0 q0 = go n0 q0 Seq.empty
  where
    go want q acc
      | want <= 0 = (acc, q)
      | otherwise = case viewl q of
          EmptyL -> (acc, q)
          c :< rest
            | BS.length c <= want -> go (want - BS.length c) rest (acc |> c)
            | otherwise -> (acc |> BS.take want c, BS.drop want c Seq.<| rest)

-- ---------------------------------------------------------------------
-- Mixing
-- ---------------------------------------------------------------------

-- | Mix n frames of ch channels: for each part, its float samples (as
-- slices) and the amplitude at the start and the end of the block. A part
-- shorter than the block leaves silence after it. Returns the block in
-- the card's sample format.
mixFrames :: Sample -> IORef Word32 -> Int -> Int -> [([BS.ByteString], Double, Double)] -> IO BS.ByteString
mixFrames fmt seed ch n parts =
  allocaArray (n * ch) $ \(acc :: Ptr Double) -> do
    sumParts acc ch n parts
    quantize fmt seed acc (n * ch)

-- | The parts of a block summed into n frames of ch channels, in double
-- precision.
sumParts :: Ptr Double -> Int -> Int -> [([BS.ByteString], Double, Double)] -> IO ()
sumParts acc ch n parts = do
    fillBytes acc 0 (n * ch * 8)
    forM_ parts $ \(slices, a0, a1) -> do
      let slope = (a1 - a0) / fromIntegral n
      frameRef <- newIORef (0 :: Int)
      forM_ slices $ \slice -> do
        base <- readIORef frameRef
        let frames = min (n - base) (BS.length slice `div` (4 * ch))
        BU.unsafeUseAsCString slice $ \p -> do
          let src = castPtr p :: Ptr Float
              total = frames * ch
              -- k runs over the slice's samples; the gain moves once a
              -- frame, at each frame's first channel.
              loop !k !c !g
                | k >= total = pure ()
                | otherwise = do
                    x <- peekElemOff src k
                    let dst = base * ch + k
                    old <- peekElemOff acc dst
                    pokeElemOff acc dst (old + g * realToFrac x)
                    if c + 1 == ch then loop (k + 1) 0 (g + slope) else loop (k + 1) (c + 1) g
          loop 0 0 (a0 + slope * fromIntegral base)
        writeIORef frameRef (base + frames)

-- | So many samples in double precision, as the format's integers.
quantize :: Sample -> IORef Word32 -> Ptr Double -> Int -> IO BS.ByteString
quantize fmt seed acc total =
    BI.create (total * sampleBytes fmt) $ \out -> do
      let loop k = when (k < total) $ do
            v <- peekElemOff acc k
            case fmt of
              S32 -> pokeByteOff out (k * 4) (toS32 v)
              S16 -> do
                d <- dither seed
                pokeByteOff out (k * 2) (toS16 v d)
            loop (k + 1)
      loop 0

toS32 :: Double -> Int32
toS32 v = fromIntegral (round (max (-1) (min 1 v) * 2147483647) :: Int)

toS16 :: Double -> Double -> Int16
toS16 v d = fromIntegral (max (-32768) (min 32767 (round (v * 32767 + d) :: Int)))

-- | Triangular dither of one 16-bit step, from two uniform draws.
dither :: IORef Word32 -> IO Double
dither seed = do
  a <- next
  b <- next
  pure (a - b)
  where
    next = do
      x0 <- readIORef seed
      let x1 = x0 `xor` (x0 `shiftL` 13)
          x2 = x1 `xor` (x1 `shiftR` 17)
          x3 = x2 `xor` (x2 `shiftL` 5)
      writeIORef seed x3
      pure (fromIntegral x3 / 4294967296)

-- ---------------------------------------------------------------------
-- Down to the stream's rate
-- ---------------------------------------------------------------------

-- | A mix brought down to a whole fraction of its rate: the factor, the
-- low-pass filter's taps, and the frames of the mix before this block
-- that the filter still reaches back into.
data Down = Down
  { dnFactor :: !Int
  , dnChannels :: !Int
  , dnTaps :: !Int
  , dnCoeffs :: !(ForeignPtr Double)
  , dnHistory :: !(ForeignPtr Double)
  }

-- | The factor a mix is brought down by.
downFactor :: Down -> Int
downFactor = dnFactor

-- | The filter for bringing a mix down by a factor: a sinc cut at the
-- new half rate under a Kaiser window, 48 taps for each unit of the
-- factor and one more. For a 96 kHz mix brought to 48 kHz that is level
-- to within a twentieth of a decibel at 20 kHz and 90 dB down from
-- 28 kHz up; what lies between 24 and 28 kHz folds back between 20 and
-- 24 kHz, above what is heard. The taps add up to one.
downTaps :: Int -> [Double]
downTaps factor = map (/ total) raw
  where
    n = 48 * factor + 1
    mid = fromIntegral (n - 1) / 2 :: Double
    cut = 0.5 / fromIntegral factor :: Double
    beta = 9.0 :: Double
    raw = [sinc (2 * cut * (fromIntegral k - mid)) * kaiser k | k <- [0 .. n - 1]]
    total = sum raw
    sinc x = if abs x < 1.0e-12 then 1 else sin (pi * x) / (pi * x)
    kaiser k =
      let r = (fromIntegral k - mid) / mid
       in bessel0 (beta * sqrt (max 0 (1 - r * r))) / bessel0 beta
    -- The modified Bessel function of order zero, by its series.
    bessel0 x = sum (takeWhile (> 1.0e-16) (scanl (\t m -> t * (x / (2 * m)) ^ (2 :: Int)) 1 [1 ..]))

-- | A mix of ch channels brought down by a factor, starting from silence.
newDown :: Int -> Int -> IO Down
newDown factor ch = do
  let taps = downTaps factor
      n = length taps
  coeffs <- mallocForeignPtrArray n
  withForeignPtr coeffs $ \p -> forM_ (zip [0 ..] taps) (uncurry (pokeElemOff p))
  history <- mallocForeignPtrArray ((n - 1) * ch)
  withForeignPtr history $ \p -> fillBytes p 0 ((n - 1) * ch * 8)
  pure (Down factor ch n coeffs history)

-- | 'mixFrames' for the room's stream: n frames mixed at the deck's
-- rate, n divided by the factor frames returned, in the stream's sample
-- format. n is a whole multiple of the factor.
mixFramesDown :: Down -> Sample -> IORef Word32 -> Int -> [([BS.ByteString], Double, Double)] -> IO BS.ByteString
mixFramesDown Down {..} fmt seed n parts =
  let ch = dnChannels
      back = dnTaps - 1
      outFrames = n `div` dnFactor
   in allocaArray ((back + n) * ch) $ \(work :: Ptr Double) ->
        allocaArray (outFrames * ch) $ \(out :: Ptr Double) ->
          withForeignPtr dnCoeffs $ \h ->
            withForeignPtr dnHistory $ \hist -> do
              -- The frames before this block, then this block.
              copyArray work hist (back * ch)
              sumParts (work `advancePtr` (back * ch)) ch n parts
              let frame !j
                    | j >= outFrames = pure ()
                    | otherwise = do
                        let base = j * dnFactor * ch
                            chan !c
                              | c >= ch = pure ()
                              | otherwise = do
                                  let tap !k !acc
                                        | k >= dnTaps = pure acc
                                        | otherwise = do
                                            x <- peekElemOff work (base + k * ch + c)
                                            w <- peekElemOff h k
                                            tap (k + 1) (acc + x * w)
                                  y <- tap 0 0
                                  pokeElemOff out (j * ch + c) y
                                  chan (c + 1)
                        chan 0
                        frame (j + 1)
              frame 0
              -- What the next block's filter reaches back into.
              moveArray hist (work `advancePtr` (n * ch)) (back * ch)
              quantize fmt seed out (outFrames * ch)

-- ---------------------------------------------------------------------
-- The card
-- ---------------------------------------------------------------------

-- | How to reach the card.
data Card = Card
  { -- | aplay.
    cardAplay :: FilePath
  , -- | The ALSA device.
    cardDevice :: String
  , -- | The sample format the card is written in.
    cardSample :: Sample
  , -- | Frames a second.
    cardRate :: Int
  , -- | Channels.
    cardChannels :: Int
  , -- | The card's buffer, in microseconds.
    cardBufferUs :: Int
  }

-- | The card, the aplay writing it while there is sound, and any aplay
-- that has been told to finish and is still playing out its buffer.
data CardOut = CardOut Card (IORef (Maybe (Handle, ProcessHandle))) (IORef (Int, [(Int, ProcessHandle)]))

-- | The card, not yet open.
newCardOut :: Card -> IO CardOut
newCardOut card = CardOut card <$> newIORef Nothing <*> newIORef (0, [])

-- | Start aplay. False if it could not be started.
cardOpen :: CardOut -> IO Bool
cardOpen (CardOut Card {..} ref _) = do
  let args =
        [ "-q"
        , "-D"
        , cardDevice
        , "-t"
        , "raw"
        , "-f"
        , case cardSample of S32 -> "S32_LE"; S16 -> "S16_LE"
        , "-c"
        , show cardChannels
        , "-r"
        , show cardRate
        , "--buffer-time=" <> show cardBufferUs
        , "--period-time=" <> show (cardBufferUs `div` 4)
        ]
  r <- try $ do
    (Just h, _, _, ph) <- createProcess (proc cardAplay args) {std_in = CreatePipe}
    hSetBinaryMode h True
    hSetBuffering h NoBuffering
    -- Keep little waiting in the pipe to aplay, so what the engine
    -- decides is heard a card's buffer later and not more.
    fd <- handleToFd h
    _ <- c_fcntl_write (fdFD fd) 1031 16384
    pure (h, ph)
  case r of
    Right hp -> writeIORef ref (Just hp) >> pure True
    Left (_ :: SomeException) -> pure False

-- | Whether aplay is running.
cardIsOpen :: CardOut -> IO Bool
cardIsOpen (CardOut _ ref _) = maybe False (const True) <$> readIORef ref

-- | Write a block. False if aplay has gone; it is then closed.
cardWrite :: CardOut -> BS.ByteString -> IO Bool
cardWrite out@(CardOut _ ref _) bs = do
  m <- readIORef ref
  case m of
    Nothing -> pure False
    Just (h, _) -> do
      r <- try (BS.hPut h bs)
      case r of
        Right () -> pure True
        Left (_ :: SomeException) -> cardClose out (pure ()) >> pure False

-- | End aplay's input; aplay plays what it has and exits, and then the
-- card is free and the action runs.
cardClose :: CardOut -> IO () -> IO ()
cardClose (CardOut _ ref ending) after = do
  m <- readIORef ref
  writeIORef ref Nothing
  case m of
    Nothing -> after
    Just (h, ph) -> do
      n <- atomicModifyIORef' ending (\(k, ps) -> ((k + 1, (k, ph) : ps), k))
      void $ forkIO $ do
        _ <- try (hClose h) :: IO (Either SomeException ())
        _ <- try (waitForProcess ph) :: IO (Either SomeException ExitCode)
        atomicModifyIORef' ending (\(k, ps) -> ((k, filter ((/= n) . fst) ps), ()))
        after

-- | Let the card go at once, for a hard cut: aplay is killed, so what
-- the card still held is not played, and the action runs when the card
-- is free. An aplay that was already playing out its buffer after
-- 'cardClose' is killed too; the action given to that close still runs,
-- so this one's does not run a second time for it.
cardDrop :: CardOut -> IO () -> IO ()
cardDrop (CardOut _ ref ending) after = do
  (_, old) <- readIORef ending
  forM_ old $ \(_, ph) -> try (terminateProcess ph) :: IO (Either SomeException ())
  m <- readIORef ref
  writeIORef ref Nothing
  case m of
    Nothing -> when (null old) after
    Just (h, ph) -> void $ forkIO $ do
      _ <- try (terminateProcess ph) :: IO (Either SomeException ())
      _ <- try (hClose h) :: IO (Either SomeException ())
      _ <- try (waitForProcess ph) :: IO (Either SomeException ExitCode)
      after