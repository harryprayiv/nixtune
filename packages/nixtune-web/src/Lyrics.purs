-- | The lyrics of the track that is playing: when they are asked for,
-- | and what is done with the answer. Reading and parsing them is Lrc;
-- | drawing them is LyricsView.
-- |
-- | The player looks a song up when it starts playing, and the one after
-- | it ahead of time, and keeps the answer as a file the page reads
-- | (`lyricsPath` in the capabilities; null on a host that keeps none).
-- | The file of a song nobody has played before is therefore not there
-- | at the moment the song starts. The page asks, and asks again a few
-- | times with longer waits, and then takes it that there are none.
-- | Nothing waits on the answer and nothing is drawn until there is one.
module Lyrics
  ( refresh
  , said
  , again
  , urlOf
  , waits
  ) where

import Prelude

import Art (escapePath)
import Control.Monad.State (gets)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Flow (Command(..), Flow, Msg(..), change, emit, later)
import Lrc (Got(..), Lyrics)
import Types (isStream)

-- | Where a song's lyrics are on the player: under the base, at the
-- | song's own path with .json added.
urlOf :: String -> String -> String
urlOf base file = base <> "/" <> escapePath file <> ".json"

-- | How long to wait before each further try, in milliseconds. The
-- | player looks every two seconds and LRCLIB answers within a few.
waits :: Array Int
waits = [ 3000, 6000, 12000, 24000 ]

-- | The current track has been read. Ask for its lyrics when it is
-- | another file than the one the page has them for.
refresh :: Flow Unit
refresh = do
  st <- gets _.state
  case st.caps >>= _.lyricsPath, st.current of
    Just base, Just s | not (isStream s.file) ->
      when (map _.file st.lyrics /= Just s.file) do
        change _ { lyrics = Just { file: s.file, got: Waiting 0 } }
        emit (AskLyrics (urlOf base s.file) s.file)
    _, _ -> when (isJust st.lyrics) (change _ { lyrics = Nothing })

-- | The player's answer for a file, or its not having one yet. An
-- | answer for a file that is no longer the one playing is dropped.
said :: String -> Maybe (Maybe Lyrics) -> Flow Unit
said file got = do
  held <- gets _.state.lyrics
  case held of
    Just l | l.file == file -> case got, l.got of
      Just (Just ly), _ -> change _ { lyrics = Just { file, got: Has ly } }
      Just Nothing, _ -> change _ { lyrics = Just { file, got: Without } }
      Nothing, Waiting n -> case Array.index waits n of
        Just ms -> do
          change _ { lyrics = Just { file, got: Waiting (n + 1) } }
          later ms (LyricsAgain file)
        Nothing -> change _ { lyrics = Just { file, got: Without } }
      Nothing, _ -> pure unit
    _ -> pure unit

-- | A wait is over: ask once more, if that file is still the one
-- | playing and still unanswered.
again :: String -> Flow Unit
again file = do
  st <- gets _.state
  case st.caps >>= _.lyricsPath, st.lyrics of
    Just base, Just { file: f, got: Waiting _ } | f == file -> emit (AskLyrics (urlOf base file) file)
    _, _ -> pure unit
