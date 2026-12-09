-- | Which rows of a long queue are drawn in full.
-- |
-- | The queue is drawn again for every change of the page's state, and
-- | while something plays that is several times a second: the clock,
-- | the deck's report of what the room hears, a scan's count. A row is
-- | forty or so elements, so a queue of a thousand rows was forty
-- | thousand elements made and compared each time, and a browser that
-- | takes longer over that than the changes are apart never catches up:
-- | the page stops following the player. Measured 2026-12-08 with 1082
-- | rows, a desktop browser was busy 27 seconds of every 30.
-- |
-- | So in a queue longer than `nearFrom`, only the rows on screen and
-- | `margin` rows either side of them are drawn in full. Every other row
-- | is still a row of the list, with the same ref, and holds its place
-- | with a height (`farPx`, measured from a row that is drawn in full),
-- | but has nothing inside it. A drag still measures every row, because
-- | every row is there. A queue of `nearFrom` rows or fewer is drawn as
-- | it always was.
-- |
-- | The rows on screen are found from where the rows are (a binary
-- | search of their boxes, Main.measureQueue), not reckoned from a
-- | height, so rows of different heights are found as well as rows of
-- | one height. What is done about them is `rowsSeen`, a rule of the
-- | core.
module Near
  ( nearFrom
  , margin
  , slack
  , Window
  , start
  , windowFor
  , covers
  , isFar
  , rowsSeen
  ) where

import Prelude

import Control.Monad.State (gets)
import Data.Array (length)
import Flow (Flow, change)

-- | A queue of this many rows or fewer is drawn whole.
nearFrom :: Int
nearFrom = 200

-- | How many rows beyond the screen, either side, are drawn in full.
margin :: Int
margin = 40

-- | How close to the edge of the rows drawn in full the screen may come
-- | before they are chosen again. Less than `margin`, so a scroll of a
-- | few rows changes nothing.
slack :: Int
slack = 12

-- | The first and last rows drawn in full.
type Window = { first :: Int, last :: Int }

-- | The rows drawn in full by a page that has looked at nothing yet:
-- | the top of the list, which is where a page opens. Types.initial
-- | holds the same.
start :: Window
start = { first: 0, last: 2 * margin }

-- | The rows to draw in full for a screen showing rows `top` to
-- | `bottom` of n.
windowFor :: Int -> Int -> Int -> Window
windowFor n top bottom = { first: max 0 (top - margin), last: min (n - 1) (bottom + margin) }

-- | Whether the rows drawn in full still reach `slack` rows beyond a
-- | screen showing rows `top` to `bottom` of n.
covers :: Window -> Int -> Int -> Int -> Boolean
covers w n top bottom = w.first <= max 0 (top - slack) && w.last >= min (n - 1) (bottom + slack)

-- | Whether row i of a queue of n is drawn as a place only.
isFar :: Window -> Int -> Int -> Boolean
isFar w n i = n > nearFrom && (i < w.first || i > w.last)

-- | Which rows of the queue are on screen, first and last, and the
-- | height of the first, as Main read them off the page (MeasureQueue).
-- | If the rows drawn in full no longer reach far enough past them,
-- | they are chosen again. Does nothing unless the queue is long.
rowsSeen :: Int -> Int -> Number -> Flow Unit
rowsSeen top below height = do
  st <- gets _.state
  let
    n = length st.queue
  when (n > nearFrom) do
    let
      -- With the list scrolled off the page altogether (the forms above
      -- a queue on a small screen), the rows nearest the screen.
      first = min (n - 1) top
      last = max first (min (n - 1) below)
      moved = not (covers st.near n first last)
      -- The height a place is given is that of the first row on screen,
      -- when that row is drawn in full. It is taken once, and again
      -- after the window changes size (Links.resized): rows that wrap
      -- are of several heights, and a height that followed whichever
      -- row is at the top would move every place in the list as the
      -- page scrolled.
      unmeasured = st.farPx == 0.0 && height > 0.0 && not (isFar st.near n first)
    when (moved || unmeasured) $
      change _ { near = if moved then windowFor n first last else st.near, farPx = if unmeasured then height else st.farPx }
