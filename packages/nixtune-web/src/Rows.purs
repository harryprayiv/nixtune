-- | Ticked rows of a list, as arithmetic: which rows a click ticks,
-- | where a block of ticked rows lands, and the single moves that put a
-- | list in a new order. Nothing here knows whether the list is the
-- | queue or a saved playlist; RowOps performs it on either.
module Rows
  ( picking
  , placedAt
  , slotFor
  , slotAfterDrag
  , Step
  , steps
  , followed
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)

-- | What a click on row `row` makes of the ticks. A plain click ticks
-- | the row or unticks it and makes it the row a run starts from. A
-- | shift click adds every row from that one to this.
picking :: Boolean -> Maybe Int -> Int -> Array Int -> { picks :: Array Int, anchor :: Maybe Int }
picking shift anchor row picks = case anchor of
  Just a | shift -> { picks: Array.nub (Array.sort (picks <> Array.range (min a row) (max a row))), anchor }
  _
    | Array.elem row picks -> { picks: Array.filter (_ /= row) picks, anchor: Just row }
    | otherwise -> { picks: Array.sort (Array.snoc picks row), anchor: Just row }

-- | The rows of a list of n that are not ticked, in order.
rest :: Int -> Array Int -> Array Int
rest n picks = if n <= 0 then [] else Array.filter (\i -> not (Array.elem i picks)) (Array.range 0 (n - 1))

-- | A list of n rows with the ticked ones gathered into one block, in
-- | their order, put after the first k rows that are not ticked. The
-- | result names each row by where it was.
placedAt :: Int -> Array Int -> Int -> Array Int
placedAt n picks k =
  let
    others = rest n picks
  in
    Array.take k others <> Array.filter (\i -> i >= 0 && i < n) picks <> Array.drop k others

-- | How many rows that are not ticked come before row i.
before :: Int -> Array Int -> Int -> Int
before n picks i = Array.length (Array.filter (_ < i) (rest n picks))

-- | Where a block goes for one of the bulk moves: to the top (-2), up
-- | one (-1), down one (1), to the bottom (2), or to just after the row
-- | that is playing (0), which with nothing playing is the top.
slotFor :: Int -> Maybe Int -> Int -> Array Int -> Int
slotFor code playing n picks =
  let
    others = Array.length (rest n picks)
    first = before n picks (fromMaybe 0 (Array.head picks))
  in
    clamp 0 others case code of
      (-2) -> 0
      (-1) -> first - 1
      1 -> first + 1
      2 -> others
      _ -> case playing of
        Just p -> before n picks (p + 1)
        Nothing -> 0

-- | Where a block goes when one of its rows was dragged from `from` and
-- | let go at `to`, the place a single row would have landed. The
-- | grabbed row itself lands at `to`, with the rest of the block around
-- | it in their order, so the block is put after as many rows as leave
-- | the grabbed row there; near either end of the list, as close to
-- | that as the block fits. With nothing moved (`to` is `from`) the
-- | block gathers around the grabbed row.
slotAfterDrag :: Int -> Int -> Int -> Array Int -> Int
slotAfterDrag from to n picks =
  clamp 0 (max 0 (n - Array.length picks)) (to - Array.length (Array.filter (_ < from) picks))

-- | One row taken from one place and put at another.
type Step = { from :: Int, to :: Int }

-- | The moves, in order, that turn a list into `want`, which names each
-- | row by where it is now. Each move is of one row, which is all MPD
-- | has for a saved playlist; rows already in place cost nothing.
steps :: Array Int -> Array Step
steps want = go 0 (if n <= 0 then [] else Array.range 0 (n - 1)) []
  where
  n = Array.length want
  go i now done
    | i >= n = done
    | otherwise = case Array.index want i >>= \w -> Array.elemIndex w now of
        Just j | j /= i -> go (i + 1) (shift j i now) (Array.snoc done { from: j, to: i })
        _ -> go (i + 1) now done
  shift from to xs = fromMaybe xs do
    x <- Array.index xs from
    without <- Array.deleteAt from xs
    Array.insertAt to x without

-- | The ticks carried from one reading of a list to the next: a ticked
-- | row stays ticked wherever it now is, by the name each row has (the
-- | queue's song ids), and a row that has gone is no longer ticked.
followed :: forall a. Eq a => Array a -> Array a -> Array Int -> Array Int
followed was now picks =
  Array.sort (Array.mapMaybe (\i -> Array.index was i >>= \x -> Array.elemIndex x now) picks)