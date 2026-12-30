-- | Lyrics as LRCLIB gives them, and the timed kind as lines with the
-- | second each is sung at.
-- |
-- | The player keeps LRCLIB's answer for a song as a file (the deck's
-- | `lyrics` process, nix/module/lyrics.nix) and nginx serves it; the
-- | page reads that file and never asks LRCLIB itself. The answer is
-- | JSON with `plainLyrics`, `syncedLyrics` and `instrumental`, or the
-- | player's own marker `{"none":true}` for a song LRCLIB does not
-- | have.
-- |
-- | Timed lyrics are LRC: a line a line, each led by one or more times
-- | in square brackets, `[01:23.45]`. A line led by a bracket that is
-- | not a time (`[ar:Nina Simone]`) is a tag of the file and is left
-- | out. A line with two times is sung twice and becomes two lines.
module Lrc
  ( Line
  , Lyrics
  , Got(..)
  , parse
  , lineAt
  , window
  , decode
  , fetch
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as AX
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (decodeJson)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), indexOf, split, trim)
import Data.String as String
import Effect.Aff (Aff)

type Line = { at :: Number, text :: String }

-- | A song's lyrics. `timed` is empty when LRCLIB has only the plain
-- | kind; `plain` is then every line of it.
type Lyrics = { timed :: Array Line, plain :: Array String, instrumental :: Boolean }

-- | What the page has for the song that is playing: still asking (and
-- | how many times it has), the lyrics, or the knowledge there are none.
data Got = Waiting Int | Has Lyrics | Without

derive instance eqGot :: Eq Got

-- | A time as LRC writes it, `mm:ss`, `mm:ss.xx` or `hh:mm:ss`, in
-- | seconds.
stamp :: String -> Maybe Number
stamp s = case split (Pattern ":") s of
  [ m, sec ] -> (\a b -> Int.toNumber a * 60.0 + b) <$> Int.fromString m <*> seconds sec
  [ h, m, sec ] -> (\a b c -> Int.toNumber a * 3600.0 + Int.toNumber b * 60.0 + c) <$> Int.fromString h <*> Int.fromString m <*> seconds sec
  _ -> Nothing
  where
  seconds v = Number.fromString v >>= \n -> if n >= 0.0 && Number.isFinite n then Just n else Nothing

-- | The times leading a line and the words after them. A bracket that
-- | is not a time ends the reading: what is left is the words.
lead :: String -> { times :: Array Number, rest :: String }
lead = go []
  where
  go times s = case String.stripPrefix (Pattern "[") s of
    Just after -> case indexOf (Pattern "]") after of
      Just i -> case stamp (String.take i after) of
        Just t -> go (Array.snoc times t) (String.drop (i + 1) after)
        Nothing -> { times, rest: s }
      Nothing -> { times, rest: s }
    Nothing -> { times, rest: s }

-- | The lines of an LRC text, in order of time.
parse :: String -> Array Line
parse text =
  Array.sortWith _.at do
    raw <- split (Pattern "\n") text
    let l = lead (trim raw)
    t <- l.times
    pure { at: t, text: trim l.rest }

-- | Which line is being sung at a second: the last that has begun.
-- | Nothing before the first.
lineAt :: Number -> Array Line -> Maybe Int
lineAt t = Array.findLastIndex (\l -> l.at <= t)

-- | The lines to show around the one being sung: two before it and
-- | three after, each with whether it is the one. Before the first line
-- | has begun, the first six.
window :: Number -> Array Line -> Array { now :: Boolean, text :: String }
window t ls =
  let
    at = lineAt t ls
    from = max 0 (fromMaybe 0 at - 2)
  in
    Array.mapWithIndex (\i l -> { now: Just (from + i) == at, text: l.text })
      (Array.slice from (from + 6) ls)

-- | What the player's file says: the lyrics, or Nothing for its marker
-- | and for an answer with no words in it that is not an instrumental.
-- | The outer Nothing is a file that is not such JSON at all.
decode :: Json -> Maybe (Maybe Lyrics)
decode json = do
  r :: { none :: Maybe Boolean, instrumental :: Maybe Boolean, plainLyrics :: Maybe String, syncedLyrics :: Maybe String } <- hush (decodeJson json)
  let
    timed = parse (fromMaybe "" r.syncedLyrics)
    plain = Array.dropWhile (_ == "") (map trim (split (Pattern "\n") (fromMaybe "" r.plainLyrics)))
    instrumental = fromMaybe false r.instrumental
  pure
    if fromMaybe false r.none || (Array.null timed && Array.null plain && not instrumental) then Nothing
    else Just { timed, plain, instrumental }

-- | Read a song's file from the player. Nothing when it is not there,
-- | which it is not until the player has looked the song up; Just
-- | Nothing when the player knows there are none.
fetch :: String -> Aff (Maybe (Maybe Lyrics))
fetch url = do
  r <- AX.get ResponseFormat.json url
  pure case r of
    Right res | res.status == StatusCode 200 -> decode res.body
    _ -> Nothing
