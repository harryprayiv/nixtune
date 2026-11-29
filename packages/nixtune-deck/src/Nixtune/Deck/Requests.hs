-- | What a page may say to the deck, one line at a time, and the
-- settings the deck keeps for every page.
--
-- @
-- level N             the level wanted, 0 to 100
-- cut K               the next K lines are MPD commands that change
--                     what is audible, to be run as one change
-- hold                stay silent after the cuts until release (a scrub)
-- release             a hold is over
-- kissaten 0|1        Kissaten mode off or on
-- fade MS             Kissaten mode's fade, 500 to 12000 ms
-- curve ORDER PIVOT   Kissaten mode's fade shape, 1 to 5 and 0 to 100
-- @
--
-- A cut may only carry the commands in 'cutVerbs'. That keeps a page from
-- disturbing the deck's own MPD connection: no idle, no close, no
-- password, nothing that changes the connection's state.
module Nixtune.Deck.Requests
  ( Request (..)
  , Settings (..)
  , defaultSettings
  , settingsLine
  , Framer
  , newFramer
  , frame
  , cutVerbs
  , cutMost
  , fadeLeast
  , fadeMost
  , verbOf
  , readInt
  ) where

import Data.ByteString.Char8 qualified as B

data Request
  = Level Int
  | Cut [B.ByteString]
  | Hold
  | Release
  | Kissaten Bool
  | Fade Int
  | Shape Int Int
  deriving stock (Eq, Show)

-- | What the pages tune, the same for every page: the deck holds it and
-- a page shows what the deck says.
data Settings = Settings
  { kissaten :: !Bool
  , fadeMs :: !Int
  , order :: !Int
  , pivot :: !Int
  }
  deriving stock (Eq, Show)

defaultSettings :: Settings
defaultSettings = Settings False 2500 3 50

settingsLine :: Settings -> B.ByteString
settingsLine Settings {..} =
  B.unwords ["settings", if kissaten then "1" else "0", int fadeMs, int order, int pivot]

int :: Int -> B.ByteString
int = B.pack . show

cutVerbs :: [B.ByteString]
cutVerbs =
  [ "play", "playid", "pause", "stop", "next", "previous", "seek", "seekid"
  , "seekcur", "clear", "add", "addid", "findadd", "searchadd", "load"
  , "delete", "deleteid"
  ]

cutMost :: Int
cutMost = 10000

fadeLeast, fadeMost :: Int
fadeLeast = 500
fadeMost = 12000

-- | A page connection's reading state: whether it is in the middle of a
-- cut, and how many lines that cut still has to come.
data Framer = Framer !Int [B.ByteString]

newFramer :: Framer
newFramer = Framer 0 []

-- | Take one line. Nothing while a cut is still arriving or for a blank
-- line, otherwise the request or why it was refused.
frame :: Framer -> B.ByteString -> (Framer, Maybe (Either B.ByteString Request))
frame (Framer wanted got) raw
  | wanted > 0 =
      let got' = line : got
       in if length got' < wanted
            then (Framer wanted got', Nothing)
            else (newFramer, Just (checkCut (reverse got')))
  | B.null trimmed = (newFramer, Nothing)
  | otherwise = case B.words trimmed of
      ["level", n] -> done (Level <$> number n 0 100)
      ["cut", k] -> case readInt k of
        Just n | n >= 1 && n <= cutMost -> (Framer n [], Nothing)
        _ -> done (Left ("cut takes 1 to " <> int cutMost <> " lines"))
      ["hold"] -> done (Right Hold)
      ["release"] -> done (Right Release)
      ["kissaten", "0"] -> done (Right (Kissaten False))
      ["kissaten", "1"] -> done (Right (Kissaten True))
      ["fade", ms] -> done (Fade <$> number ms fadeLeast fadeMost)
      ["curve", o, p] -> done (Shape <$> number o 1 5 <*> number p 0 100)
      _ -> done (Left "expected: level N, cut K, hold, release, kissaten 0|1, fade MS or curve ORDER PIVOT")
  where
    line = B.filter (\c -> c /= '\r' && c /= '\n') raw
    trimmed = B.strip line
    done r = (newFramer, Just r)

number :: B.ByteString -> Int -> Int -> Either B.ByteString Int
number s least most = case readInt s of
  Just n | n >= least && n <= most -> Right n
  _ -> Left ("not a number from " <> int least <> " to " <> int most <> ": " <> s)

checkCut :: [B.ByteString] -> Either B.ByteString Request
checkCut ls = case filter (\l -> verbOf l `notElem` cutVerbs) ls of
  (bad : _) -> Left ("a cut cannot carry: " <> verbOf bad)
  [] -> Right (Cut ls)

-- | The first word of a command line.
verbOf :: B.ByteString -> B.ByteString
verbOf = B.takeWhile (/= ' ') . B.dropWhile (== ' ')

-- | A whole non-negative decimal number and nothing else.
readInt :: B.ByteString -> Maybe Int
readInt s = case B.readInt s of
  Just (n, rest) | B.null rest && n >= 0 -> Just n
  _ -> Nothing
