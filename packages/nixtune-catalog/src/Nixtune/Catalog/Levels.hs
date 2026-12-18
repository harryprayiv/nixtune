-- | How loud a file's sound is over its own noise floor.
--
-- The owner has the same track more than once: a CD rip beside a
-- remaster, a transfer from vinyl beside a download. Which of two
-- copies is the better one to play is not said by the container. Two
-- things say it, and the analysis measures only one of them:
--
--   how far the loudness moves through the track   Sound.lra, from the
--                                                  analysis
--   how far the music stands over the noise        this module
--
-- ffmpeg's `astats` filter reads a file once, decoding it, and prints
-- among other things:
--
--   RMS level dB     the level of the whole file
--   Noise floor dB   the level of its quietest short stretch: tape
--                    hiss, a record's surface, a noisy transfer
--   Peak level dB    its highest sample
--
-- `snr` is the first less the second, in dB. It is a figure for
-- setting two copies of ONE recording side by side and for nothing
-- else: across different music it says how quiet the quiet parts are,
-- which is the music's business.
--
-- WHERE IT SAYS NOTHING. A file with a stretch of digital silence has
-- no noise floor to measure (ffmpeg prints -inf), and so has no figure.
-- A CD track that fades to nothing is such a file. Its copies are then
-- told apart by loudness range alone.
--
-- EVERY SOUND IS MEASURED (Verify.levelAll), the ones that have a copy
-- first. The owner's word, 2026-12-18: the whole library, and the more
-- that is known of each file the better. So everything `astats` says
-- of a file as a whole is kept, not only the three figures above:
--
--   RMS peak, RMS trough   the loudest and the quietest stretch, in dB
--   Flat factor            how long the signal sits at its peak: over
--                          nothing on a clean master, high on one that
--                          was clipped or limited hard
--   Peak count             how often it reaches its highest sample
--   Entropy                how much of the sample space the file uses
--   Bit depth              the bits that actually carry signal, as
--                          ffmpeg prints them: a 24-bit file made from
--                          a 16-bit one says 16 here
--   DC offset              a fault of the transfer when it is not zero
--
-- Of these only the first three decide anything yet (Api.pairsWhere).
-- The rest are printed by `nixtune-catalog copies`.
module Nixtune.Catalog.Levels
  ( Levels (..)
  , snr
  , levelsFrom
  , arguments
  , take'
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace)
import Nixtune.Catalog.Child (captureBoth)
import Text.Read (readMaybe)

-- | A file's levels, in dB below full scale. `noise` is absent where
-- the file has digital silence in it.
data Levels = Levels
  { rms :: !Double
  , noise :: !(Maybe Double)
  , top :: !Double
  , rmsPeak, rmsTrough :: !(Maybe Double)
  , flat :: !(Maybe Double)
  , peakCount :: !(Maybe Double)
  , entropy :: !(Maybe Double)
  , dcOffset :: !(Maybe Double)
  , bits :: !(Maybe ByteString)
  -- ^ as printed, "16/16" or "12/16/16/16" by ffmpeg's version
  }
  deriving (Eq, Show)

-- | How far the whole file's level stands over its noise floor, in dB.
snr :: Levels -> Maybe Double
snr l = (rms l -) <$> noise l

-- | What ffmpeg is run with for one file. The first audio stream only,
-- and the figures for all channels together.
arguments :: FilePath -> [String]
arguments file = [ "-hide_banner", "-nostdin", "-v", "info", "-i", file, "-map", "0:a:0", "-af", "astats=measure_perchannel=none", "-f", "null", "-" ]

-- | Read the figures out of what ffmpeg printed. A file that is all
-- silence has no level at all and is a reason, not a reading.
levelsFrom :: ByteString -> Either String Levels
levelsFrom out = case (figure "RMS level dB", figure "Peak level dB") of
  (Just (Just r), Just (Just p)) ->
    Right
      Levels
        { rms = r
        , noise = also "Noise floor dB"
        , top = p
        , rmsPeak = also "RMS peak dB"
        , rmsTrough = also "RMS trough dB"
        , flat = also "Flat factor"
        , peakCount = also "Peak count"
        , entropy = also "Entropy"
        , dcOffset = also "DC offset"
        , bits = case said "Bit depth" of
            Just v | not (B.null v) && B.all (\c -> c == '/' || (c >= '0' && c <= '9')) v -> Just v
            _ -> Nothing
        }
  (Just Nothing, _) -> Left "the file is silent"
  (Nothing, _) -> Left "ffmpeg printed no RMS level (astats)"
  (_, _) -> Left "ffmpeg printed no peak level (astats)"
  where
    -- The value after the last "key:" in the output: Nothing where the
    -- key is not printed, Just Nothing where it is and is not a number
    -- (-inf, nan).
    figure :: ByteString -> Maybe (Maybe Double)
    figure key = (\v -> finite =<< readMaybe (B.unpack v)) <$> said key
    also key = maybe Nothing id (figure key)
    -- What is printed after the last "] key:", the key being the whole
    -- of what stands before the colon: "Peak count" is not found in
    -- "Abs Peak count", nor "RMS level dB" in another key.
    said :: ByteString -> Maybe ByteString
    said key = case [ B.dropWhileEnd isSpace (B.dropWhile isSpace rest) | l <- B.lines out, let (_, at) = B.breakSubstring ("] " <> key <> ":") l, not (B.null at), let rest = B.drop (B.length key + 3) at ] of
      [] -> Nothing
      found -> Just (last found)
    finite d = if isNaN d || isInfinite d then Nothing else Just (d :: Double)

-- | Measure one file. Ten minutes are allowed: it is a whole decode,
-- and a long file on a slow disk is minutes.
take' :: FilePath -> FilePath -> IO (Either String Levels)
take' ffmpeg file = do
  r <- captureBoth 600 ffmpeg (arguments file) ""
  pure (r >>= \(_, complained) -> levelsFrom complained)
