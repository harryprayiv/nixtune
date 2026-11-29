-- | The parts of MPD's text protocol the deck reads and writes, with no
-- input or output of their own.
module Nixtune.Deck.MpdText
  ( PlayState (..)
  , Status (..)
  , emptyStatus
  , parseStatus
  , pairs
  , field
  , isOk
  , isAck
  , isListOk
  , binaryLength
  , commandList
  , showSeconds
  , readSeconds
  ) where

import Data.ByteString.Char8 qualified as B
import Data.Maybe (mapMaybe)
import Nixtune.Deck.Requests (readInt)

data PlayState = Playing | Paused | Stopped
  deriving stock (Eq, Show)

-- | The part of MPD's @status@ the deck reads.
data Status = Status
  { stState :: !PlayState
  , stSongId :: !(Maybe Int)
  , stSong :: !(Maybe Int)
  , stElapsed :: !(Maybe Double)
  , stDuration :: !(Maybe Double)
  , stNextSongId :: !(Maybe Int)
  , stXfade :: !(Maybe Int)
  , stVolume :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

emptyStatus :: Status
emptyStatus = Status Stopped Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | The key: value lines of a reply, without the OK.
pairs :: [B.ByteString] -> [(B.ByteString, B.ByteString)]
pairs = mapMaybe one
  where
    one l = case B.breakSubstring ": " l of
      (k, v) | not (B.null v) -> Just (k, B.drop 2 v)
      _ -> Nothing

field :: B.ByteString -> [(B.ByteString, B.ByteString)] -> Maybe B.ByteString
field = lookup

parseStatus :: [B.ByteString] -> Status
parseStatus ls =
  Status
    { stState = case field "state" ps of
        Just "play" -> Playing
        Just "pause" -> Paused
        _ -> Stopped
    , stSongId = field "songid" ps >>= readInt
    , stSong = field "song" ps >>= readInt
    , stElapsed = field "elapsed" ps >>= readSeconds
    , stDuration = case field "duration" ps >>= readSeconds of
        Just d -> Just d
        Nothing -> field "time" ps >>= readSeconds . B.drop 1 . B.dropWhile (/= ':')
    , stNextSongId = field "nextsongid" ps >>= readInt
    , stXfade = field "xfade" ps >>= readInt
    , stVolume = field "volume" ps >>= readSigned
    }
  where
    ps = pairs ls

readSigned :: B.ByteString -> Maybe Int
readSigned s = case B.readInt s of
  Just (n, rest) | B.null rest -> Just n
  _ -> Nothing

-- | Seconds as MPD writes them: digits with an optional fraction.
readSeconds :: B.ByteString -> Maybe Double
readSeconds s = case B.split '.' s of
  [w] -> fromIntegral <$> readInt w
  [w, f]
    | not (B.null f) && B.all (\c -> c >= '0' && c <= '9') f ->
        case readInt w of
          Just n -> Just (fromIntegral n + fromIntegral (B.foldl' (\a c -> a * 10 + fromEnum c - 48) 0 f) / 10 ^ B.length f)
          Nothing -> Nothing
  _ -> Nothing

-- | Seconds with three decimals, as MPD writes elapsed.
showSeconds :: Double -> B.ByteString
showSeconds x =
  let ms = max 0 (round (x * 1000) :: Int)
      (s, r) = ms `divMod` 1000
      pad n = B.pack (replicate (3 - length (show n)) '0' <> show n)
   in B.pack (show s) <> "." <> pad r

isOk :: B.ByteString -> Bool
isOk l = l == "OK"

isAck :: B.ByteString -> Bool
isAck = B.isPrefixOf "ACK "

isListOk :: B.ByteString -> Bool
isListOk l = l == "list_OK"

-- | The byte count of a @binary: N@ line.
binaryLength :: B.ByteString -> Maybe Int
binaryLength l = B.stripPrefix "binary: " l >>= readInt

-- | Lines sent to MPD as one command list, or as the one line itself.
commandList :: Bool -> [B.ByteString] -> [B.ByteString]
commandList _ [one] = [one]
commandList ok ls = (if ok then "command_list_ok_begin" else "command_list_begin") : ls <> ["command_list_end"]
