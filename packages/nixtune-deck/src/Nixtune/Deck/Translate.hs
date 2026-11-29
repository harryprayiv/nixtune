-- | Transport commands, made to mean what the person pressing them
-- means.
--
-- MPD runs ahead of the room. It hands the deck the next few seconds of
-- sound before the room hears them, because that is what lets the deck
-- fade a track out under a skip using the track's own sound. So near the
-- end of a track MPD can already be on the next one while the room still
-- hears the last few seconds of this one, and MPD's position is always a
-- few seconds past what the room hears.
--
-- A person means the track they hear. These rules turn a command about
-- MPD's song into the same command about the song the room is hearing:
--
-- * @next@ while MPD is already on the following track restarts that
--   track: it is the one after the track the room hears.
-- * @previous@ while MPD is already on the following track goes back
--   twice: once to the track the room hears, once more to the one
--   before it.
-- * @seekcur@ is a position in the track the room hears, and a relative
--   one is counted from where the room is, not from where MPD is.
-- * @pause@ remembers where the room was, and the deck puts MPD back
--   there once it has paused, so play resumes from what was last heard
--   and not from a few seconds later.
module Nixtune.Deck.Translate
  ( Heard (..)
  , Translated (..)
  , translate
  ) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.MpdText (PlayState (..), Status (..), readSeconds, showSeconds)
import Nixtune.Deck.Requests (verbOf)

-- | The song the room is hearing, and how far into it.
data Heard = Heard
  { -- | MPD's id for the song.
    heardSongId :: !Int
  , -- | Seconds into it.
    heardElapsed :: !Double
  }
  deriving stock (Eq, Show)

-- | Commands made to mean what the room hears.
data Translated = Translated
  { -- | The commands to send MPD.
    tLines :: [B.ByteString]
  , -- | Where to put a paused MPD afterwards: the song and position the
    -- room was hearing when the pause was asked for.
    tResume :: Maybe (Int, Double)
  }
  deriving stock (Eq, Show)

-- | Make commands mean the song the room hears rather than the one MPD
-- is on, given what the room hears and MPD's status.
translate :: Maybe Heard -> Status -> [B.ByteString] -> Translated
translate heard st ls =
  Translated
    { tLines = concatMap one ls
    , tResume = if any pauses ls then (\h -> (heardSongId h, heardElapsed h)) <$> heard else Nothing
    }
  where
    playing = stState st == Playing
    -- The room hears a different song from the one MPD is on.
    ahead = case (heard, stSongId st) of
      (Just h, Just m) | playing -> if heardSongId h /= m then Just (h, m) else Nothing
      _ -> Nothing

    one l = case (verbOf l, args l) of
      ("next", []) -> case ahead of
        Just (_, m) -> ["seekid " <> showInt m <> " 0"]
        Nothing -> [l]
      ("previous", []) -> case ahead of
        Just _ -> ["previous", "previous"]
        Nothing -> [l]
      ("seekcur", [a]) -> seekcur l a
      _ -> [l]

    seekcur l a = case (B.uncons a, heard) of
      (Just ('+', n), Just h) -> at h (fmap (heardElapsed h +) (readSeconds n))
      (Just ('-', n), Just h) -> at h (fmap (\d -> max 0 (heardElapsed h - d)) (readSeconds n))
      (Just _, Just h) | Just t <- readSeconds a -> at h (Just t)
      _ -> [l]
      where
        at _ Nothing = [l]
        at h (Just t) = case ahead of
          Just _ -> ["seekid " <> showInt (heardSongId h) <> " " <> showSeconds t]
          Nothing -> ["seekcur " <> showSeconds t]

    pauses l = playing && case (verbOf l, args l) of
      ("pause", []) -> True
      ("pause", ["1"]) -> True
      _ -> False

args :: B.ByteString -> [B.ByteString]
args = drop 1 . B.words

showInt :: Int -> B.ByteString
showInt = B.pack . show