-- | Saved playlists, as what can be worked out about them without
-- | changing anything: which is open, whether a name will do, what a
-- | `listplaylists` reply holds. The rules that change them are Saved,
-- | a part of the core; PlaylistView draws them.
module Playlists
  ( editing
  , savedOf
  , moved
  , badName
  , exists
  , armedFor
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), contains, indexOf, splitAt)
import Data.String as String
import Types (PlArm, QueuePane(..), SavedPlaylist, State)

-- | The playlist open for editing, if one is.
editing :: State -> Maybe String
editing st = case st.pane of
  PaneEdit n -> Just n
  _ -> Nothing

-- | listplaylists: "playlist: NAME" lines, each followed by its
-- | "Last-Modified:", in the order MPD gave them.
savedOf :: Array String -> Array SavedPlaylist
savedOf = Array.foldl step []
  where
  step acc l = case keyValue l of
    Just { key: "playlist", value } -> Array.snoc acc { name: value, modified: "" }
    Just { key: "Last-Modified", value } -> case Array.unsnoc acc of
      Just { init, last } -> Array.snoc init (last { modified = value })
      Nothing -> acc
    _ -> acc

keyValue :: String -> Maybe { key :: String, value :: String }
keyValue l = case indexOf (Pattern ": ") l of
  Just i ->
    let
      { before, after } = splitAt i l
    in
      Just { key: before, value: String.drop 2 after }
  Nothing -> Nothing

-- | A name MPD will take: not empty, and without the characters it
-- | refuses in a playlist name. Nothing when it will.
badName :: String -> Maybe String
badName n
  | n == "" = Just "Give the playlist a name."
  | contains (Pattern "/") n = Just "A playlist name cannot contain a slash."
  | otherwise = Nothing

exists :: State -> String -> Boolean
exists st n = Array.any (\p -> p.name == n) st.saved

-- | A list with one element taken from one index and put at another.
moved :: forall a. Int -> Int -> Array a -> Array a
moved from to xs = fromMaybe xs do
  x <- Array.index xs from
  rest <- Array.deleteAt from xs
  Array.insertAt to x rest

armedFor :: PlArm -> State -> Boolean
armedFor a st = map _.arm st.plArmed == Just a
