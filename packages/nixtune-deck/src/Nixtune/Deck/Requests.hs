-- | The pages' protocol, one line at a time each way, and the settings
-- the deck keeps for every page.
--
-- A page says:
--
-- @
-- level N            the level wanted, 0 to 100
-- cut K              the next K lines are MPD commands that change what
--                    is audible, to be run as one change
-- hold               stay silent after the cuts until release (a scrub)
-- release            a hold is over
-- kissaten 0|1       Kissaten mode off or on
-- fade MS            Kissaten mode's crossfade, 500 to 12000 ms
-- glide NAME         how the level moves in Kissaten mode: sneak,
--                    straight, ease, settle or linger
-- sweep N MS NAME    the level wanted, 0 to 100, reached in exactly MS
--                    milliseconds along the glide NAME, whatever the
--                    mode. The mixer sends it to every room of a preset
--                    it recalls, so the rooms arrive together.
-- @
--
-- The deck says:
--
-- @
-- settings K FADE NAME     Kissaten mode, its crossfade, its glide
-- level T S C              the level asked for, the level sounding, and
--                          1 while a change of what plays is under way
-- voices [ID EL DUR STATE FADE LEFT]...
--                          what the room hears, one group of six per
--                          sound: the song id, how far into it in ms, its
--                          length in ms (-1 when it has none), in, out
--                          or on (fading in, fading out, steady), the
--                          fade's length in ms and the ms of it left
-- err WHY                  a request was refused or failed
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
  , timedMost
  , verbOf
  , readInt
  ) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.Level (Glide, allGlides, defaultGlide, glideName, readGlide)

-- | One thing a page asks for.
data Request
  = -- | The level wanted, 0 to 100.
    Level Int
  | -- | MPD commands to run as one change of what is audible.
    Cut [B.ByteString]
  | -- | Keep what comes after the cuts silent until release.
    Hold
  | -- | The hold is over.
    Release
  | -- | Kissaten mode off or on.
    Kissaten Bool
  | -- | Kissaten mode's crossfade, in milliseconds.
    Fade Int
  | -- | How the level moves in Kissaten mode.
    SetGlide Glide
  | -- | The level wanted, 0 to 100, reached in exactly so many
    -- milliseconds. Only from the Conductor (nixtune_fade); a page has
    -- no line for it.
    LevelOver Int Int
  | -- | The level wanted, 0 to 100, reached in exactly so many
    -- milliseconds along a glide's curve. A page's sweep line.
    LevelShaped Int Int Glide
  | -- | Silence in so many milliseconds, keeping the level to come back
    -- to. Only from the Conductor (nixtune_mute).
    Mute Int
  | -- | Back to the level 'Mute' kept, in so many milliseconds, if the
    -- room is still silent. Only from the Conductor (nixtune_unmute).
    Unmute Int
  deriving stock (Eq, Show)

-- | What the pages tune, the same for every page: the deck holds it and
-- a page shows what the deck says.
data Settings = Settings
  { -- | Kissaten mode.
    kissaten :: !Bool
  , -- | Kissaten mode's crossfade, in milliseconds.
    fadeMs :: !Int
  , -- | How the level moves in Kissaten mode.
    glide :: !Glide
  }
  deriving stock (Eq, Show)

-- | The settings of a deck that has none stored.
defaultSettings :: Settings
defaultSettings = Settings False 2500 defaultGlide

-- | The settings as the line the deck sends the pages.
settingsLine :: Settings -> B.ByteString
settingsLine Settings {..} =
  B.unwords ["settings", if kissaten then "1" else "0", int fadeMs, glideName glide]

int :: Int -> B.ByteString
int = B.pack . show

-- | The commands a cut may carry.
cutVerbs :: [B.ByteString]
cutVerbs =
  [ "play", "playid", "pause", "stop", "next", "previous", "seek", "seekid"
  , "seekcur", "clear", "add", "addid", "findadd", "searchadd", "load"
  , "delete", "deleteid"
  ]

-- | The most lines one cut may carry.
cutMost :: Int
cutMost = 10000

-- | The shortest Kissaten crossfade, in milliseconds.
fadeLeast :: Int
fadeLeast = 500

-- | The longest Kissaten crossfade, in milliseconds.
fadeMost :: Int
fadeMost = 12000

-- | The longest timed change of level a client may ask for, in
-- milliseconds: ten minutes.
timedMost :: Int
timedMost = 600000

-- | A page connection's reading state: whether it is in the middle of a
-- cut, and how many lines that cut still has to come.
data Framer = Framer !Int [B.ByteString]

-- | A connection's state before its first line.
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
      ["glide", n] -> done (maybe (Left ("glide is one of: " <> B.unwords (map glideName allGlides))) (Right . SetGlide) (readGlide n))
      ["sweep", n, ms, g] -> done $ do
        p <- number n 0 100
        t <- number ms 0 timedMost
        maybe (Left ("glide is one of: " <> B.unwords (map glideName allGlides))) (Right . LevelShaped p t) (readGlide g)
      _ -> done (Left "expected: level N, cut K, hold, release, kissaten 0|1, fade MS, glide NAME or sweep N MS NAME")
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
