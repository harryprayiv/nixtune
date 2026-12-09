-- | Rows of the queue or of the open playlist, as lists: what a list
-- | looks like with some rows gone, and which rows are still ticked
-- | after the queue has been read again. Rows says where ticked rows
-- | land; Deeds tells MPD and shows the result at once.
module RowOps
  ( shown
  , requeued
  , without
  , renumbered
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Mpd as Mpd
import Playlists as Playlists
import Rows as Rows
import Types (State)

-- | How many rows the reorderable list on screen has: the open
-- | playlist's while one is open, the queue's otherwise. The two are
-- | never on the page at once.
shown :: State -> Int
shown st = case Playlists.editing st of
  Just _ -> Array.length st.plSongs
  Nothing -> Array.length st.queue

-- | The queue was read again: a ticked row stays ticked wherever it now
-- | is, by its song id, and one that has gone is no longer ticked.
requeued :: Array Mpd.Song -> Array Mpd.Song -> Array Int -> Array Int
requeued was now picks =
  if map _.id was == map _.id now then Array.filter (_ < Array.length now) picks
  else Rows.followed (map _.id was) (map _.id now) picks

-- | A list with the rows at these places taken out.
without :: forall a. Array Int -> Array a -> Array a
without picks xs = map _.x (Array.filter (\r -> not (Array.elem r.i picks)) (Array.mapWithIndex (\i x -> { i, x }) xs))

-- | A queue with every row's position set to where it now sits, after
-- | the page has moved or removed one itself.
renumbered :: Array Mpd.Song -> Array Mpd.Song
renumbered = Array.mapWithIndex \i s -> s { pos = Just i }
