-- | Dragging a queue row.
-- |
-- | The list is never reordered under the finger. The rows are measured
-- | once, when the drag starts, and each row is then drawn offset from
-- | where it actually sits, so the geometry the drag is reckoned against
-- | stays still while the gap appears to open. A ticked row that is
-- | grabbed takes the other ticked rows with it, and they are drawn
-- | travelling with it (`drawn`). One `move` goes to MPD
-- | when the finger lifts, and the real order arrives back through the
-- | idle connection like any other change, which is why nothing here
-- | touches the queue.
module Reorder where

import Prelude

import Data.Array (length)
import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Rows as Rows
import Types (Drag, M)
import Web.HTML.HTMLElement as HTMLElement

-- | The ref every queue row carries, so a drag can measure the list.
rowRef :: Int -> H.RefLabel
rowRef i = H.RefLabel ("queue-row-" <> show i)

-- | The vertical middle of each of the first n queue rows. Measured from
-- | the list's own offset parent rather than the viewport, which costs
-- | nothing here: every comparison below is between two of these numbers
-- | or against a pointer's travel, and both are differences. Short of n
-- | entries when a row is not on the page, which is the signal to leave
-- | the drag alone.
rowMiddles :: forall o m. MonadAff m => Int -> M o m (Array Number)
rowMiddles n =
  if n <= 0 then pure []
  else map Array.catMaybes (traverse one (Array.range 0 (n - 1)))
  where
  one i = do
    el <- H.getHTMLElementRef (rowRef i)
    case el of
      Nothing -> pure Nothing
      Just e -> do
        top <- liftEffect (HTMLElement.offsetTop e)
        height <- liftEffect (HTMLElement.offsetHeight e)
        pure (Just (top + height / 2.0))

-- | How far the dragged row has travelled through the list: the
-- | finger's travel, plus however far the view has scrolled under it
-- | since the grab. A row held at the bottom edge while the list scrolls
-- | up past it has moved down the list without the finger moving at all.
travel :: Drag -> Number
travel d = (d.y - d.startY) + (d.scroll - d.scroll0)

-- | Where the dragged row would land if the finger lifted now: the
-- | place whose middle the dragged row's middle is nearest. So a row
-- | steps aside when the dragged row is half way over it, and the
-- | dragged row is never drawn more than half a row from where it would
-- | land.
dragTarget :: Drag -> Int
dragTarget d =
  let
    here = fromMaybe 0.0 (Array.index d.mids d.from) + travel d
    -- The line between each place and the next: half way between
    -- their middles.
    lines = Array.zipWith (\a b -> (a + b) / 2.0) d.mids (Array.drop 1 d.mids)
  in
    clamp 0 (max 0 (length d.mids - 1)) (length (Array.filter (_ < here) lines))

-- | How close to the top or bottom of the view a held row has to be for
-- | the view to scroll, and how far it scrolls per step at the very
-- | edge. The speed falls off linearly to nothing at the margin's inner
-- | side, so the scroll starts gently and the row can be parked.
edgeMargin :: Number
edgeMargin = 72.0

edgeSpeed :: Number
edgeSpeed = 18.0

-- | How far to scroll this step for a pointer at y in a view from top
-- | to bottom: negative is up, zero is not at all.
edgePull :: Number -> Number -> Number -> Number
edgePull top bottom y
  | y < top + edgeMargin = negate (edgeSpeed * clamp 0.0 1.0 ((top + edgeMargin - y) / edgeMargin))
  | y > bottom - edgeMargin = edgeSpeed * clamp 0.0 1.0 ((y - (bottom - edgeMargin)) / edgeMargin)
  | otherwise = 0.0

-- | The rows that travel with the finger: the row that was grabbed, and
-- | with it every other ticked row when it is one of several ticked. A
-- | row that is not ticked, or the only one that is, travels alone
-- | (Deeds.rowDropped moves the same rows when the finger lifts).
carried :: Drag -> Array Int -> Array Int
carried d picks =
  let
    inList = Array.sort (Array.nub (Array.filter (\i -> i >= 0 && i < length d.mids) picks))
  in
    if length inList > 1 && Array.elem d.from inList then inList else [ d.from ]

-- | The list as drawn during a drag.
-- |
-- |   from    the row that was grabbed
-- |   lifted  the rows that travel with the finger
-- |   shifts  how far each row is drawn from where it sits, by row
type Drawn = { from :: Maybe Int, lifted :: Array Int, shifts :: Array Number }

-- | Nothing is held and every row is where it sits.
still :: Drawn
still = { from: Nothing, lifted: [], shifts: [] }

-- | What a drag looks like, worked out once for the whole list.
-- |
-- | The rows that travel are drawn as one block under the finger, in
-- | their order, the grabbed row exactly where the finger has taken it
-- | and the others stacked against it above and below. The rows left
-- | behind are drawn where they will be when the finger lifts: closed
-- | up over the places the block left, and opened where it would land
-- | (Rows.placedAt, the arithmetic RowOps performs on the drop). So
-- | what is on screen during the drag is the order the list will have.
drawn :: Maybe Drag -> Array Int -> Drawn
drawn Nothing _ = still
drawn (Just d) picks =
  let
    n = length d.mids
    block = carried d picks
    rank = length (Array.filter (_ < d.from) block)
    slot = Rows.slotAfterDrag d.from (dragTarget d) n block
    want = Rows.placedAt n block slot
    mid i = fromMaybe 0.0 (Array.index d.mids i)
    here = mid d.from + travel d
    shiftOf place row =
      if place >= slot && place < slot + length block then here + toNumber (place - slot - rank) * d.advance - mid row
      else mid place - mid row
  in
    { from: Just d.from
    , lifted: block
    , shifts: Array.updateAtIndices (Array.mapWithIndex (\place row -> Tuple row (shiftOf place row)) want) (Array.replicate n 0.0)
    }

-- | Whether row i is travelling with the finger.
lifted :: Drawn -> Int -> Boolean
lifted dr i = Array.elem i dr.lifted

-- | The style of row i during a drag, or none for a row that is where
-- | it sits, which is almost all of them: a pointer event redraws the
-- | whole list, and a long list is then mostly rows with no style to
-- | compare.
-- |
-- | A row that travels is lifted a little as well as moved, which is
-- | what makes it read as picked up; the scale is written here with the
-- | offset because an inline transform replaces the stylesheet's. The
-- | grabbed row has no transition, so it tracks the finger exactly. The
-- | rows that travel with it have a short one, so they are seen to
-- | gather to it when the drag starts and then keep up.
rowStyle :: Drawn -> Int -> Maybe String
rowStyle dr i = case Array.index dr.shifts i of
  Nothing -> Nothing
  Just dy
    | dr.from == Just i -> Just (moved dy <> " scale(1.02)")
    | lifted dr i -> Just (moved dy <> " scale(1.02);transition:transform 110ms ease-out, box-shadow 120ms ease")
    | dy == 0.0 -> Nothing
    | otherwise -> Just (moved dy)
  where
  moved dy = "transform:translateY(" <> show dy <> "px)"