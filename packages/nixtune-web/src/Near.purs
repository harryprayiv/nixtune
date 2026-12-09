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
-- | search of their boxes), not reckoned from a height, so rows of
-- | different heights are found as well as rows of one height.
module Near
  ( nearFrom
  , margin
  , slack
  , Window
  , start
  , windowFor
  , covers
  , isFar
  , seen
  ) where

import Prelude

import Data.Array (length)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Reorder (rowRef)
import Types (M, QueuePane(..), Role(..), View(..), pageRef)
import Web.DOM.Element as Element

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

-- | The first row of n whose box satisfies `ok`, given that every row
-- | after one that does also does; n when none does or a row is not on
-- | the page.
firstWhere :: forall o m. MonadAff m => Int -> ({ top :: Number, bottom :: Number } -> Boolean) -> M o m Int
firstWhere n ok = go 0 n
  where
  go lo hi
    | lo >= hi = pure lo
    | otherwise = do
        let
          mid = (lo + hi) / 2
        el <- H.getRef (rowRef mid)
        case el of
          Nothing -> pure n
          Just e -> do
            r <- liftEffect (Element.getBoundingClientRect e)
            if ok { top: r.top, bottom: r.bottom } then go lo mid else go (mid + 1) hi

-- | Look at which rows of the queue are on screen and, if the rows
-- | drawn in full no longer reach far enough past them, choose them
-- | again. Called when the page scrolls, when the queue has been read
-- | and when the window changes size. Does nothing, and costs one read
-- | of the state, unless the queue is on the page and is long.
seen :: forall o m. MonadAff m => M o m Unit
seen = do
  st <- H.get
  let
    n = length st.queue
    shown = st.view == Queue && (st.role == Guest || st.pane == PaneQueue)
  when (shown && n > nearFrom) do
    page <- H.getRef pageRef
    for_ page \p -> do
      box <- liftEffect (Element.getBoundingClientRect p)
      top <- firstWhere n (\r -> r.bottom >= box.top)
      below <- firstWhere n (\r -> r.top > box.bottom)
      -- With the list scrolled off the page altogether (the forms above
      -- a queue on a small screen), the rows nearest the screen.
      let
        first = min (n - 1) top
        last = max first (min (n - 1) below)
      -- The height a place is given: that of the first row on screen,
      -- when that row is drawn in full.
      px <-
        if isFar st.near n first then pure st.farPx
        else do
          el <- H.getRef (rowRef first)
          case el of
            Just e -> _.height <$> liftEffect (Element.getBoundingClientRect e)
            Nothing -> pure st.farPx
      let
        moved = not (covers st.near n first last)
        -- Taken once, and again after the window changes size
        -- (Main, Measure): rows that wrap are of several heights, and a
        -- height that followed whichever row is at the top would move
        -- every place in the list as the page scrolled.
        unmeasured = st.farPx == 0.0 && px > 0.0
      when (moved || unmeasured) $
        H.modify_ _ { near = if moved then windowFor n first last else st.near, farPx = if unmeasured then px else st.farPx }
