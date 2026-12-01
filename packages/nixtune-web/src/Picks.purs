-- | What is picked in the track list, as runs of rows.
-- |
-- | The track list draws a screenful and holds a few hundred rows of a
-- | result that can be seventy thousand long. What is picked is about
-- | the whole result and has nothing to do with which rows are held, so
-- | it is kept as row numbers in the result's own numbering: a sorted
-- | list of runs that do not touch. Select all on seventy thousand rows
-- | is one run. A shift click from row 3 to row 41,000 is one run, and
-- | none of the rows in between has to have been fetched.
-- |
-- | Rows are numbered within one listing of one filter. A new listing is
-- | a new numbering, and Tags empties the picks when it starts one.
-- |
-- | Nothing here performs an effect or knows what a track is.
module Picks
  ( Picks
  , Run
  , none
  , isNone
  , count
  , has
  , runs
  , only
  , toggle
  , between
  , addBetween
  , everything
  , isEverything
  , within
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..))

-- | Rows `from` up to but not including `to`.
type Run = { from :: Int, to :: Int }

-- | Sorted by `from`; no run is empty; no two overlap or touch.
newtype Picks = Picks (Array Run)

derive newtype instance eqPicks :: Eq Picks

none :: Picks
none = Picks []

isNone :: Picks -> Boolean
isNone (Picks rs) = Array.null rs

-- | How many rows are picked.
count :: Picks -> Int
count (Picks rs) = sum (map (\r -> r.to - r.from) rs)

has :: Int -> Picks -> Boolean
has row (Picks rs) = Array.any (\r -> row >= r.from && row < r.to) rs

-- | The runs, first to last, which is the order the list shows them.
runs :: Picks -> Array Run
runs (Picks rs) = rs

-- | One row and nothing else.
only :: Int -> Picks
only row = normal [ { from: row, to: row + 1 } ]

-- | Add the row when it is not picked, take it out when it is.
toggle :: Int -> Picks -> Picks
toggle row p@(Picks rs) =
  if has row p then Picks (Array.concatMap without rs)
  else normal (Array.snoc rs { from: row, to: row + 1 })
  where
  without r =
    if row < r.from || row >= r.to then [ r ]
    else Array.filter (\x -> x.to > x.from) [ { from: r.from, to: row }, { from: row + 1, to: r.to } ]

-- | Every row from one to the other, both included, in either order.
between :: Int -> Int -> Picks
between a b = normal [ { from: min a b, to: max a b + 1 } ]

-- | The same run, added to what is already picked.
addBetween :: Int -> Int -> Picks -> Picks
addBetween a b (Picks rs) = normal (Array.snoc rs { from: min a b, to: max a b + 1 })

-- | Every row of a result that many long.
everything :: Int -> Picks
everything total = normal [ { from: 0, to: total } ]

-- | Whether the picks are the whole of a result that many long.
isEverything :: Int -> Picks -> Boolean
isEverything total p = total > 0 && p == everything total

-- | The picks that fall inside a result that many long, for when the
-- | result turns out shorter than it was counted.
within :: Int -> Picks -> Picks
within total (Picks rs) = normal (map (\r -> { from: max 0 r.from, to: min total r.to }) rs)

-- | Put runs in order, drop the empty ones, and join any that overlap
-- | or touch.
normal :: Array Run -> Picks
normal rs = Picks (foldl join [] (Array.sortWith _.from (Array.filter (\r -> r.to > r.from && r.to > 0) (map (\r -> r { from = max 0 r.from }) rs))))
  where
  join acc r = case Array.unsnoc acc of
    Just { init, last } | r.from <= last.to -> Array.snoc init { from: last.from, to: max last.to r.to }
    _ -> Array.snoc acc r