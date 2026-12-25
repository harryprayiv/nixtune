-- | Writing a file out again with new tags and the same sound.
--
-- ffmpeg copies every stream of the file as it is, packet for packet,
-- into a new file of the same kind, with the tags it is given in place
-- of the ones of the same names. Nothing is decoded and nothing is
-- encoded. The file it is given is only read.
--
-- WHAT THE NEW FILE KEEPS: the sound, bit for bit (Shelve reads it
-- back and does not go on unless that is so), a cover picture in a
-- FLAC or an MP3, and every tag that was not given anew.
--
-- WHAT IT DOES NOT KEEP, because ffmpeg writes the container afresh:
-- a FLAC's seek table, padding and application blocks; an MP3's UFID,
-- PRIV and GEOB frames, and the name of the encoder in its first
-- frame (the count of samples to skip at the start and the end, which
-- is what gapless playing needs, is kept: that was checked with a LAME
-- file on 2026-12-25). An Ogg or Opus file with a cover picture is not
-- written at all: ffmpeg cannot put the picture back, it says so, and
-- the file is held for it.
module Nixtune.Catalog.Retag
  ( retag
  , retagArgs
  , formatOf
  ) where

import Data.ByteString.Char8 qualified as B
import Data.Char (toLower)
import Nixtune.Catalog.Child (capture)

-- | What ffmpeg calls the kind of file an extension is, for the kinds
-- whose tags are written (Identify.writable).
formatOf :: String -> Maybe String
formatOf ext = case map toLower ext of
  "flac" -> Just "flac"
  "mp3" -> Just "mp3"
  "ogg" -> Just "ogg"
  "oga" -> Just "ogg"
  "opus" -> Just "opus"
  _ -> Nothing

-- | What ffmpeg is run with. The output's kind is said outright, since
-- its name ends in ".tmp". A tag given with nothing after the "=" is
-- removed.
retagArgs :: String -> FilePath -> FilePath -> [(String, String)] -> [String]
retagArgs format from to tags =
  [ "-v", "error", "-nostdin", "-y", "-i", from, "-map", "0", "-c", "copy", "-map_metadata", "0" ]
    <> (if ogg then [ "-map_metadata:s:a:0", "0:s:a:0" ] else [])
    <> (if format == "mp3" then [ "-id3v2_version", "4" ] else [])
    <> concat [ [ if ogg then "-metadata:s:a:0" else "-metadata", name <> "=" <> clean value ] | (name, value) <- tags ]
    <> [ "-f", format, to ]
  where
    -- An Ogg file keeps its tags with its audio stream, not the file.
    ogg = format `elem` [ "ogg", "opus" ]
    clean = filter (`notElem` ("\0\r\n" :: String))

-- | How long one file may take, in seconds. It is a copy of the file.
patience :: Int
patience = 600

-- | Write `from` to `to` with these tags. The extension is `from`'s.
retag :: FilePath -> FilePath -> FilePath -> [(String, String)] -> IO (Either String ())
retag ffmpeg from to tags = case formatOf (reverse (takeWhile (/= '.') (reverse from))) of
  Nothing -> pure (Left "tags are not written to this kind of file")
  Just format -> do
    out <- capture patience ffmpeg (retagArgs format from to tags) ""
    pure (either (Left . B.unpack . B.take 300 . B.pack) (const (Right ())) out)
