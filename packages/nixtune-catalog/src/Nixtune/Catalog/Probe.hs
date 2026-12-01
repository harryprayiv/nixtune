-- | What one file is: its tags, its format, and the identity of its
-- sound.
--
-- THE AUDIO ID. A file's identity in the catalog is the SHA-256 of its
-- audio packets, as ffmpeg's hash muxer computes it from the stream
-- copied without decoding. The tags are not part of it, so retagging a
-- file in Picard leaves its id alone, and two copies of the same rip
-- under different names share one. It does depend on how ffmpeg cuts a
-- file into packets, which a new ffmpeg could do differently for some
-- format; the catalog records which ffmpeg made its ids and says so in
-- the journal when that changes (KnownIssue
-- audio_id_depends_on_ffmpeg). The same recording encoded twice, as a
-- FLAC and an MP3 or as two FLACs at different settings, is two ids:
-- the id says "this encoded sound", and the MusicBrainz recording id is
-- what says "this recording".
--
-- The renaming scripts' checksum of the whole file changes with every
-- tag edit; it is kept beside this (Walk.nameCrc) and is not the key.
--
-- THE TAGS come from ffprobe, every one of them, under whatever names
-- the file uses. The few the catalog has columns for are picked out by
-- a name with its case and punctuation removed, so MUSICBRAINZ_TRACKID,
-- "MusicBrainz Track Id" and musicbrainz_trackid are one tag.
--
-- An MP3 tagged by Picard keeps the MusicBrainz recording id in a UFID
-- frame, which ffprobe does not print. `ufid` reads it from the head of
-- the file.
module Nixtune.Catalog.Probe
  ( Facts (..)
  , Tools (..)
  , probe
  , ffmpegVersion
  , parseFlat
  , factsFrom
  , ufid
  , normal
  , leadingNumber
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Data.Char (isAlphaNum, isDigit, toLower)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text.Encoding (decodeUtf8')
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadMode), hSetBinaryMode, withBinaryFile)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)

-- | The programs the probe runs.
data Tools = Tools
  { ffprobe :: !FilePath
  , ffmpeg :: !FilePath
  }

-- | Everything the catalog keeps about one file's contents. A column is
-- Nothing when the file does not say.
data Facts = Facts
  { audioId :: !ByteString
  , title, artist, albumArtist, album, date, originalDate, genre :: !(Maybe ByteString)
  , disc, track :: !(Maybe Int)
  , durationMs :: !(Maybe Int)
  , codec :: !(Maybe ByteString)
  , sampleRate, bits, channels, bitRate :: !(Maybe Int)
  , mbRecording, mbTrack, mbRelease, mbReleaseGroup, mbArtist, mbAlbumArtist, isrc :: !(Maybe ByteString)
  , tags :: ![(ByteString, ByteString)]
  -- ^ every tag, by normal name
  }
  deriving stock (Eq, Show)

-- | A tag's name with its case and punctuation removed.
normal :: ByteString -> ByteString
normal = B.map toLower . B.filter isAlphaNum

-- | ffprobe's "flat" output as names and values. A line is
-- name=value, where a value in quotes has its quote, backslash and line
-- ends escaped with a backslash.
parseFlat :: ByteString -> [(ByteString, ByteString)]
parseFlat = concatMap line . B.lines
  where
    line l = case B.break (== '=') l of
      (name, rest)
        | not (B.null name), Just ('=', value) <- B.uncons rest -> [ (name, unquote value) ]
      _ -> []
    unquote v = case B.uncons v of
      Just ('"', body) -> B.pack (go (B.unpack (dropLast body)))
      _ -> v
    dropLast b = if not (B.null b) && B.last b == '"' then B.init b else b
    go ('\\' : 'n' : r) = '\n' : go r
    go ('\\' : 'r' : r) = '\r' : go r
    go ('\\' : 't' : r) = '\t' : go r
    go ('\\' : c : r) = c : go r
    go (c : r) = c : go r
    go [] = []

-- | The number a value starts with: "3/12" and "03" are both 3. At most
-- nine digits, which is every bit rate and sample rate there is and
-- always fits the database's integer.
leadingNumber :: ByteString -> Maybe Int
leadingNumber v = case B.span isDigit (B.dropWhile (== ' ') v) of
  (digits, _) | not (B.null digits), B.length digits <= 9 -> Just (read (B.unpack digits))
  _ -> Nothing

-- | The longest tag value kept. A cover picture stored as a tag (Ogg's
-- METADATA_BLOCK_PICTURE) is megabytes of base64 and is not a tag
-- anyone queries.
longestValue :: Int
longestValue = 8192

-- | Facts from ffprobe's output, the audio id, and the recording id
-- from an MP3's UFID frame when there is one.
factsFrom :: ByteString -> Maybe ByteString -> [(ByteString, ByteString)] -> Facts
factsFrom hash fromUfid flat =
  Facts
    { audioId = hash
    , title = tag [ "title" ]
    , artist = tag [ "artist" ]
    , albumArtist = tag [ "albumartist" ]
    , album = tag [ "album" ]
    , date = tag [ "date", "year" ]
    , originalDate = tag [ "originaldate", "tdor", "originalyear" ]
    , genre = tag [ "genre" ]
    , disc = tag [ "disc", "discnumber" ] >>= leadingNumber
    , track = tag [ "track", "tracknumber" ] >>= leadingNumber
    , durationMs = (\s -> round (s * 1000 :: Double)) <$> (format "duration" >>= number)
    , codec = stream "codec_name"
    , sampleRate = stream "sample_rate" >>= leadingNumber
    , bits = listToMaybe (filter (> 0) (concatMap (maybe [] pure . (>>= leadingNumber) . stream) [ "bits_per_raw_sample", "bits_per_sample" ]))
    , channels = stream "channels" >>= leadingNumber
    , bitRate = format "bit_rate" >>= leadingNumber
    , mbRecording = case tag [ "musicbrainztrackid" ] of
        Just v -> Just v
        Nothing -> fromUfid
    , mbTrack = tag [ "musicbrainzreleasetrackid" ]
    , mbRelease = tag [ "musicbrainzalbumid" ]
    , mbReleaseGroup = tag [ "musicbrainzreleasegroupid" ]
    , mbArtist = tag [ "musicbrainzartistid" ]
    , mbAlbumArtist = tag [ "musicbrainzalbumartistid" ]
    , isrc = tag [ "isrc", "tsrc" ]
    , tags = M.toList found
    }
  where
    -- A container's tags first, then the audio stream's, which is where
    -- Ogg and Opus keep theirs. The first value seen for a name stays.
    found =
      M.fromListWith (\_ old -> old)
        [ (normal name, value)
        | (key, value) <- flat
        , Just name <- [ tagName key ]
        , not (B.null value)
        , B.length value <= longestValue
        , not (B.null (normal name))
        , valid value
        ]
    valid v = either (const False) (const True) (decodeUtf8' v)
    tagName key = case B.stripPrefix "format.tags." key of
      Just n -> Just n
      Nothing -> snd . B.breakSubstring ".tags." <$> B.stripPrefix "streams.stream." key >>= B.stripPrefix ".tags."
    tag names = listToMaybe (concatMap (\n -> maybe [] pure (M.lookup n found)) names)
    format name = lookup ("format." <> name) flat
    stream name = listToMaybe [ v | (k, v) <- flat, "streams.stream." `B.isPrefixOf` k, ("." <> name) `B.isSuffixOf` k, v /= "N/A" ]
    number v = case reads (B.unpack v) of
      [ (d, "") ] -> Just d
      _ -> Nothing

-- | The MusicBrainz recording id in an ID3v2 tag's UFID frame, given
-- the head of the file. ID3v2.3 and 2.4, and 2.2's three-letter UFI.
ufid :: ByteString -> Maybe ByteString
ufid head'
  | BS.length head' < 10 || BS.take 3 head' /= "ID3" = Nothing
  | otherwise = frames (BS.take size (BS.drop 10 head'))
  where
    major = BS.index head' 3
    size = synchsafe (BS.take 4 (BS.drop 6 head'))
    synchsafe = BS.foldl' (\n b -> (n `shiftL` 7) .|. fromIntegral (b .&. 0x7f)) 0
    plain = BS.foldl' (\n b -> (n `shiftL` 8) .|. fromIntegral b) 0
    (idLen, sizeLen, flagLen) = if major == 2 then (3, 3, 0) else (4, 4, 2)
    frames body
      | BS.length body < idLen + sizeLen + flagLen = Nothing
      | BS.index body 0 == 0 = Nothing
      | otherwise =
          let name = BS.take idLen body
              rawSize = BS.take sizeLen (BS.drop idLen body)
              len = if major == 4 then synchsafe rawSize else plain rawSize :: Int
              payload = BS.take len (BS.drop (idLen + sizeLen + flagLen) body)
              rest = BS.drop (idLen + sizeLen + flagLen + len) body
           in if name `elem` [ "UFID", "UFI" ]
                then case BS.break (== 0) payload of
                  (owner, value)
                    | "musicbrainz.org" `B.isInfixOf` owner
                    , let v = BS.drop 1 value
                    , BS.length v == 36 ->
                        Just v
                  _ -> frames rest
                else if len <= 0 then Nothing else frames rest

-- | How much of a file's head is read to look for a UFID frame. A tag
-- with a large cover in front of it can be longer; the recording id is
-- then left to the release track id, which ffprobe does print.
headBytes :: Int
headBytes = 4 * 1024 * 1024

-- | Run a program and take what it prints, as bytes. A tag is whatever
-- bytes the file holds, and reading it through the locale would change
-- every letter outside ASCII.
run :: FilePath -> [String] -> IO (Either String ByteString)
run program args = do
  r <- try $ do
    (_, Just out, Just err, ph) <- createProcess (proc program args) { std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe }
    hSetBinaryMode out True
    hSetBinaryMode err True
    said <- newEmptyMVar
    _ <- forkIO (BS.hGetContents err >>= putMVar said)
    printed <- BS.hGetContents out
    complaint <- takeMVar said
    code <- waitForProcess ph
    pure (code, printed, complaint)
  pure $ case r of
    Left (e :: IOException) -> Left (program <> ": " <> show e)
    Right (ExitSuccess, printed, _) -> Right printed
    Right (ExitFailure n, _, complaint) -> Left (program <> " ended with " <> show n <> ": " <> B.unpack (B.take 300 (B.takeWhile (/= '\n') complaint)))

-- | The first line ffmpeg prints about itself, as "ffmpeg version 7.1".
-- The audio id is made from the packets ffmpeg's reader hands over, so
-- which ffmpeg made the ids is written down beside them (Catalog).
ffmpegVersion :: Tools -> IO (Maybe ByteString)
ffmpegVersion tools = do
  r <- run (ffmpeg tools) [ "-version" ]
  pure $ case r of
    Right out | line <- B.unwords (take 3 (B.words (B.takeWhile (/= '\n') out))), not (B.null line) -> Just line
    _ -> Nothing

-- | Probe one file. The programs are told to use one thread, so one
-- probe is one processor's worth of work at most, which is what Pace
-- counts on.
probe :: Tools -> FilePath -> IO (Either String Facts)
probe tools path = do
  flat <-
    run
      (ffprobe tools)
      [ "-v", "error", "-threads", "1", "-select_streams", "a:0"
      , "-show_entries", "format=duration,bit_rate:format_tags:stream=codec_name,sample_rate,channels,bits_per_raw_sample,bits_per_sample:stream_tags"
      , "-of", "flat", "-i", path
      ]
  case flat of
    Left e -> pure (Left e)
    Right text -> do
      hash <- run (ffmpeg tools) [ "-v", "error", "-nostdin", "-threads", "1", "-i", path, "-map", "0:a:0", "-c", "copy", "-f", "hash", "-hash", "sha256", "-" ]
      case hash of
        Left e -> pure (Left e)
        -- ffmpeg prints the hash as SHA256=..., one line.
        Right out -> case B.stripPrefix "sha256=" (B.map toLower (B.takeWhile (/= '\n') out)) of
          Just hex | B.length hex == 64 -> do
            let parsed = parseFlat text
            fromHead <-
              if "mp3" `B.isSuffixOf` B.map toLower (B.pack path)
                then either (\(_ :: IOException) -> Nothing) ufid <$> try (withBinaryFile path ReadMode (`BS.hGet` headBytes))
                else pure Nothing
            pure (Right (factsFrom hex fromHead parsed))
          _ -> pure (Left ("ffmpeg gave no hash: " <> fromMaybe "" (listToMaybe (lines (B.unpack out)))))
