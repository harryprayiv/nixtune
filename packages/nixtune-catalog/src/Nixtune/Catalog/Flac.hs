-- | What a FLAC file says about the audio it holds, read from its
-- first few bytes.
--
-- Every FLAC begins with a block called STREAMINFO, and in it the
-- encoder writes the sample rate, the number of channels, the bits in
-- a sample, how many samples there are, and an MD5 of the audio as it
-- is once decoded. Two FLAC files made from one source at different
-- compression settings, or by different encoders, are different bytes
-- and different packets, so the catalog's audio id (Probe) tells them
-- apart; this tells that they are the same audio. A 16 bit and a 24
-- bit release of one recording are different audio and have different
-- keys, as they should.
--
-- It costs one small read. Nothing is decoded.
--
-- A file with no MD5 written (sixteen zero bytes: some encoders that
-- write to a pipe leave it so) has no key, and neither has a file that
-- is not a FLAC.
module Nixtune.Catalog.Flac
  ( pcmKey
  , pcmKeyFrom
  ) where

import Control.Exception (IOException, try)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Numeric (showHex)
import System.IO (IOMode (ReadMode), SeekMode (AbsoluteSeek), hSeek, withBinaryFile)

-- | The key of a FLAC's decoded audio, from the bytes the file begins
-- with (after any ID3v2 tag): its format, its length and its MD5, in
-- hex. 42 bytes are enough.
pcmKeyFrom :: ByteString -> Maybe ByteString
pcmKeyFrom bytes
  | BS.length bytes < 42 = Nothing
  | BS.take 4 bytes /= "fLaC" = Nothing
  -- The first block's type is the low seven bits of the fifth byte,
  -- and STREAMINFO is type 0 and 34 bytes long.
  | BS.index bytes 4 .&. 0x7f /= 0 = Nothing
  | BS.take 3 (BS.drop 5 bytes) /= BS.pack [ 0, 0, 34 ] = Nothing
  | BS.all (== 0) md5 = Nothing
  | otherwise = Just (B.pack (concatMap two (BS.unpack (format <> md5))))
  where
    info = BS.take 34 (BS.drop 8 bytes)
    -- Sample rate, channels, bits and the count of samples.
    format = BS.take 8 (BS.drop 10 info)
    md5 = BS.drop 18 info
    two w = let h = showHex w "" in replicate (2 - length h) '0' <> h

-- | How long an ID3v2 tag at the start of a file is, header included.
-- Some programs put one before the FLAC marker.
id3Length :: ByteString -> Integer
id3Length h
  | BS.length h >= 10 && BS.take 3 h == "ID3" =
      10 + foldl (\n b -> (n `shiftL` 7) .|. fromIntegral (b .&. 0x7f)) 0 (BS.unpack (BS.take 4 (BS.drop 6 h)))
  | otherwise = 0

-- | The key of a file's decoded audio, when it is a FLAC that has one.
pcmKey :: FilePath -> IO (Maybe ByteString)
pcmKey path = do
  r <- try $ withBinaryFile path ReadMode $ \h -> do
    start <- BS.hGet h 10
    hSeek h AbsoluteSeek (id3Length start)
    pcmKeyFrom <$> BS.hGet h 42
  pure (either (\(_ :: IOException) -> Nothing) id r)
