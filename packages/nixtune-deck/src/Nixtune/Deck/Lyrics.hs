-- | What LRCLIB is asked and where its answer is kept. Pure:
-- "Nixtune.Deck.LyricsRun" watches the Conductor and does the asking.
--
-- LRCLIB (lrclib.net) is a free database of lyrics, plain and timed,
-- that needs no key. It is asked for a song by title, artist, album and
-- length, and answers with JSON or with 404.
--
-- The answer is kept as a file beside nothing else: the cache mirrors
-- the library's layout, one file a song, named for the song's file with
-- @.json@ added, the way the cover cache is laid out. nginx serves the
-- cache and the page asks for exactly that one path, so no browser asks
-- LRCLIB anything and a song is looked up once for the house.
module Nixtune.Deck.Lyrics
  ( percent
  , question
  , cacheFile
  , noneMarker
  , isNone
  , Verdict (..)
  , verdict
  ) where

import Data.ByteString.Char8 qualified as B
import Data.Char (isAlphaNum, isAscii, ord)
import Data.Maybe (catMaybes)
import Nixtune.Deck.Scrobble (Song (..), worthSubmitting)
import Numeric (showHex)

-- | A value as it goes in a URL's query: everything but letters, digits
-- and @-._~@ is written as its bytes in hex.
percent :: B.ByteString -> B.ByteString
percent = B.concatMap enc
  where
    enc c
      | isAscii c && (isAlphaNum c || c `elem` ("-._~" :: String)) = B.singleton c
      | otherwise = B.pack ('%' : pad (showHex (ord c) ""))
    pad h = replicate (2 - length h) '0' <> map up h
    up c = if c >= 'a' && c <= 'f' then toEnum (ord c - 32) else c

-- | The query LRCLIB is asked for a song, with or without the album, or
-- nothing for a song that cannot be asked about: a stream, or one with
-- no title or no artist. The album is left out on a second try, since
-- a compilation or a reissue is often filed there under another name.
question :: Bool -> Song -> Maybe B.ByteString
question withAlbum s
  | not (worthSubmitting s) = Nothing
  | otherwise = do
      title <- soTitle s
      artist <- soArtist s
      pure $
        B.intercalate "&" $
          catMaybes
            [ Just ("track_name=" <> percent title)
            , Just ("artist_name=" <> percent artist)
            , if withAlbum then (\a -> "album_name=" <> percent a) <$> soAlbum s else Nothing
            , (\d -> "duration=" <> B.pack (show (round d :: Int))) <$> soDuration s
            ]

-- | Where a song's answer is kept, under the cache: its path in the
-- library with @.json@ added. Nothing for a path that would leave the
-- cache or is not a library path at all.
cacheFile :: B.ByteString -> Maybe FilePath
cacheFile file
  | B.null file = Nothing
  | "/" `B.isPrefixOf` file = Nothing
  | "://" `B.isInfixOf` file = Nothing
  | B.elem '\0' file = Nothing
  | any (`elem` ["..", ".", ""]) (B.split '/' file) = Nothing
  | otherwise = Just (B.unpack file <> ".json")

-- | What is kept for a song LRCLIB does not have, so the page can stop
-- asking and the song is not looked up at every play.
noneMarker :: B.ByteString
noneMarker = "{\"none\":true}\n"

-- | Whether what is kept is that marker.
isNone :: B.ByteString -> Bool
isNone = (== noneMarker)

-- | What an answer from LRCLIB comes to.
data Verdict
  = -- | The lyrics, as LRCLIB's JSON.
    Found
  | -- | LRCLIB has none for this question.
    NotThere
  | -- | No answer worth keeping; ask again later.
    Again
  deriving stock (Eq, Show)

-- | From the HTTP status and the body.
verdict :: Int -> B.ByteString -> Verdict
verdict code body
  | code == 200 && "{" `B.isPrefixOf` B.dropWhile (`elem` (" \r\n\t" :: String)) body = Found
  | code == 404 = NotThere
  | otherwise = Again
