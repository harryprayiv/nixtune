-- | Cover images, from the cache the player builds.
-- |
-- | MPD's own albumart and readpicture commands answer with binary, which
-- | a text-mode websocket cannot carry, so the pictures are extracted on
-- | the player instead (nix/module/art.nix) into a tree that mirrors the
-- | library, one cover.jpg per album directory, whether the picture was a
-- | file beside the audio or a frame inside it. That is why there is one
-- | name to ask for here rather than a list of the names a ripper might
-- | have used: the cache settles that question before the page is
-- | involved.
module Art where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String as String
import Types (State, isStream)

-- | The pictures tried for a track, in order, as paths under the cache.
-- |
-- | Everywhere in the library that is one: cover.jpg in the track's
-- | folder, because a folder is an album. The YouTube download folder is
-- | the exception. It is one folder holding many unrelated videos, so one
-- | cover per folder gave every download the picture of whichever file
-- | the scan met first. There the cache holds a picture per file, named
-- | for the file with .jpg added, and that is tried first; the folder's
-- | cover stays as the fallback for a download the scan has not reached
-- | yet. An album with no art still costs a single 404.
candidates :: State -> String -> Array String
candidates st file = case String.lastIndexOf (Pattern "/") file of
  Nothing -> []
  Just i ->
    let
      folder = String.take i file
      own = case st.caps >>= _.youtubeDirectory of
        Just d | folder == d -> [ file <> ".jpg" ]
        _ -> []
    in
      own <> [ folder <> "/cover.jpg" ]

-- | The URL of the cover to try for the current track, or Nothing when
-- | the host serves no art, the track is a stream, or every candidate
-- | has been tried.
artUrl :: State -> Maybe String
artUrl st = do
  base <- st.caps >>= _.artPath
  song <- st.current
  if isStream song.file then Nothing
  else do
    path <- Array.index (candidates st song.file) st.artTry
    pure (base <> "/" <> escapePath path)

-- | A library path as a URL path. The browser percent-encodes spaces and
-- | the rest on its own, but not these three, which change what the URL
-- | means rather than how it looks.
escapePath :: String -> String
escapePath =
  replaceAll (Pattern "%") (Replacement "%25")
    >>> replaceAll (Pattern "#") (Replacement "%23")
    >>> replaceAll (Pattern "?") (Replacement "%3F")
