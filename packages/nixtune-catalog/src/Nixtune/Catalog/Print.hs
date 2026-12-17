-- | A recording's fingerprint: what Chromaprint makes of how it sounds.
--
-- WHAT A FINGERPRINT IS. Chromaprint listens to the first two minutes
-- of a recording and writes down, about eight times a second, 32 bits
-- that say how the energy in the twelve pitch classes is moving. Two
-- encodings of one performance give nearly the same bits. Two
-- performances of one song, a studio take and a concert, do not: the
-- tempo drifts, the notes land at other moments, and the bits disagree
-- about as often as two unrelated recordings' would.
--
-- The audio id (Probe) says whether two files hold the same encoded
-- sound, bit for bit. The fingerprint says whether two files hold the
-- same performance, however each was encoded.
--
-- TWO FORMS, TWO RUNS. fpcalc prints a fingerprint either packed into
-- letters, which is the form the AcoustID service takes, or as plain
-- numbers, which is the form two fingerprints can be compared in. It
-- prints one form a run. The catalog keeps both and runs it twice; a
-- run reads two minutes of one file and takes about a second.
--
-- `likeness` is the catalog's own comparison and asks nobody. It is
-- what lets two files tagged as the same recording be held against
-- each other (Verdict, the twins).
module Nixtune.Catalog.Print
  ( Print (..)
  , Frame
  , take'
  , packed
  , plain
  , likeness
  , same
  , different
  , signed
  , unsigned
  ) where

import Data.Bits (popCount, xor)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Int (Int32)
import Data.Word (Word32)
import Nixtune.Catalog.Child (capture)

-- | The 32 bits Chromaprint writes for one eighth of a second.
type Frame = Word32

-- | What fpcalc found in one file.
data Print = Print
  { seconds :: !Int
  -- ^ the length of the whole file, as fpcalc measured it
  , compact :: !ByteString
  -- ^ the fingerprint packed, as AcoustID takes it
  , frames :: ![Frame]
  -- ^ the fingerprint as numbers, one for each eighth of a second
  }
  deriving stock (Eq, Show)

-- | How much of a recording is fingerprinted, in seconds. AcoustID's
-- own fingerprints are of this much, so a lookup has to be too.
listened :: Int
listened = 120

-- | How long one run of fpcalc may take, in seconds.
patience :: Int
patience = 300

-- | Fingerprint one file.
take' :: FilePath -> FilePath -> IO (Either String Print)
take' fpcalc file = do
  one <- capture patience fpcalc [ "-length", show listened, file ] ""
  case one >>= packed of
    Left why -> pure (Left why)
    Right (secs, letters) -> do
      two <- capture patience fpcalc [ "-raw", "-length", show listened, file ] ""
      pure $ case two >>= plain of
        Left why -> Left why
        Right (_, numbers) -> Right (Print secs letters numbers)

-- | The lines fpcalc prints, as names and values.
fields :: ByteString -> [(ByteString, ByteString)]
fields out = [ (name, B.drop 1 rest) | l <- B.lines out, let (name, rest) = B.break (== '=') (B.filter (/= '\r') l), not (B.null rest) ]

-- | A whole number of seconds from "215" or from "215.37".
wholeSeconds :: ByteString -> Maybe Int
wholeSeconds v = case B.readInt v of
  Just (n, rest) | n >= 0 && (B.null rest || B.take 1 rest == ".") -> Just n
  _ -> Nothing

-- | What `fpcalc FILE` prints: the length and the packed fingerprint.
-- A fingerprint with any character AcoustID's packing does not use is
-- not one, and is never sent anywhere.
packed :: ByteString -> Either String (Int, ByteString)
packed out = case (lookup "DURATION" fs >>= wholeSeconds, lookup "FINGERPRINT" fs) of
  (Just secs, Just letters)
    | B.null letters -> Left "fpcalc found nothing to fingerprint"
    | B.all ok letters -> Right (secs, letters)
    | otherwise -> Left "fpcalc printed a fingerprint that is not one"
  _ -> Left "fpcalc printed no length and fingerprint"
  where
    fs = fields out
    ok c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-' || c == '_'

-- | What `fpcalc -raw FILE` prints: the length and the numbers.
plain :: ByteString -> Either String (Int, [Frame])
plain out = case (lookup "DURATION" fs >>= wholeSeconds, lookup "FINGERPRINT" fs) of
  (Just secs, Just list) -> case traverse number (filter (not . B.null) (B.split ',' list)) of
    Just ns@(_ : _) -> Right (secs, ns)
    Just [] -> Left "fpcalc found nothing to fingerprint"
    Nothing -> Left "fpcalc printed a fingerprint that is not numbers"
  _ -> Left "fpcalc printed no length and fingerprint"
  where
    fs = fields out
    -- fpcalc has printed these both as numbers from nothing up and as
    -- numbers either side of nothing, in different versions. The 32
    -- bits are the same either way.
    number v = case B.readInteger v of
      Just (n, rest) | B.null rest && n >= -2147483648 && n <= 4294967295 -> Just (fromInteger n)
      _ -> Nothing

-- | A frame as PostgreSQL's integer holds it, and back. The same 32
-- bits, read as a number either side of nothing.
signed :: Frame -> Int32
signed = fromIntegral

unsigned :: Int32 -> Frame
unsigned = fromIntegral

-- | How far one fingerprint is slid against the other in looking for
-- where they line up, in frames each way: about ten seconds. Two rips
-- of one track differ by the silence at the start, which is rarely
-- more than two or three.
slide :: Int
slide = 80

-- | The fewest frames two fingerprints must share, once lined up, for
-- their likeness to mean anything: about twelve seconds.
shared :: Int
shared = 100

-- | How alike two fingerprints are, from 0 to 1, or nothing when they
-- share too little to say.
--
-- At every slide, the frames that overlap are compared bit by bit.
-- Unrelated sound disagrees on half its bits, so the share of bits
-- that agree is stretched to run from 0, at a half, to 1, at all of
-- them. The answer is the best any slide gives.
likeness :: [Frame] -> [Frame] -> Maybe Double
likeness a b = case [ score | k <- [ negate slide .. slide ], Just score <- [ at k ] ] of
  [] -> Nothing
  scores -> Just (maximum scores)
  where
    at k =
      let (x, y) = if k >= 0 then (drop k a, b) else (a, drop (negate k) b)
          n = min (length x) (length y)
          wrong = sum (zipWith (\p q -> popCount (p `xor` q)) x y)
          agree = 1 - fromIntegral wrong / (32 * fromIntegral n) :: Double
       in if n < shared then Nothing else Just (max 0 (2 * agree - 1))

-- | At or over this, two fingerprints are taken to be of one
-- performance: they agree on nearly three bits in four. AcoustID's own
-- matching draws its line near the same place. The figure has not been
-- measured against a library of known pairs, and `different` leaves a
-- band between the two where the comparison says nothing.
same :: Double
same = 0.45

-- | At or under this, they are taken to be of two performances: they
-- agree on five bits in eight or fewer, where unrelated sound agrees
-- on four.
different :: Double
different = 0.25
