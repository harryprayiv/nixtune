-- | How the page is arranged, and the drags that arrange it: a row of
-- | the queue held and carried, the library's columns shown, hidden,
-- | put in another order and given other widths, the divider under
-- | them, and which properties the track table shows and how wide.
-- | Also the first message of all, with what Main read before anything
-- | was drawn.
-- |
-- | Rules of the core (Flow says what a rule is written with). A drag
-- | is three messages: grabbed, with what Main measured on the page at
-- | that moment; moved, with where the pointer is; let go. The document
-- | listeners that run for the length of a drag are Main's (its
-- | `pointer`), since only the page can hold a listener. Main starts
-- | them when a grab has left a drag in the state.
-- |
-- | The arrangement is this browser's own and is kept in its store
-- | (Layout). A rule that changes it asks for it to be written
-- | (SaveLayout, SaveTable).
module Arranging
  ( began
  , rowGrabbed
  , dragScrolled
  , rowLetGo
  , columnPressed
  , losslessPressed
  , colGrabbed
  , colDragged
  , colLetGo
  , colClickPassed
  , dividerGrabbed
  , dividerDragged
  , dividerLetGo
  , headingPressed
  , propsToggled
  , propToggled
  , propMoved
  , propWidthsReset
  , propGrabbed
  , propDragged
  , propLetGo
  , propClickPassed
  ) where

import Prelude

import Browse (Axis, shiftWidths, shownAxes, minShare)
import Browsing as Browsing
import Control.Monad.State (gets)
import Data.Array (elem, filter, length, snoc)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Deeds as Deeds
import Flow (Command(..), Flow, Msg(..), Start, change, emit, later)
import Links as Links
import Props as Props
import Reorder (dragTarget)
import RowOps (shown)
import Types (Conn(..), Divider(..), Role(..), View(..), colSwapPx, propFloor, stretchFloor)

-- | How long after a drag is let go the browser's own click, which
-- | follows the release, is still ignored.
clickMs :: Int
clickMs = 80

-- ---------------------------------------------------------------------
-- The start

-- | The page has read what it is: what this player can do, whether
-- | this is the host's page, the guest's name, and the arrangement and
-- | the lock this browser kept. Every connection is opened. The host
-- | has no Now playing view, so its page opens on the queue; what that
-- | asks for is held until the command connection has greeted.
began :: Start -> Flow Unit
began s = do
  change _ { caps = Just s.caps, role = s.role, nickname = s.nickname, browser = s.browser, props = s.props, propWidths = s.widths, locked = s.locked }
  emit (Connect Cmd)
  emit (Connect Idle)
  emit (Connect Lib)
  when (isJust s.caps.volumePath) (emit ConnectDeck)
  when (isJust s.caps.youtubePath) (emit ConnectHelper)
  when (s.role == Host) (Links.viewOpened Queue)

-- ---------------------------------------------------------------------
-- A row of the queue, or of the open playlist, held and carried

-- | A row's handle was pressed: the row, where the pointer is, the
-- | vertical middle of every row as Main measured them, and where the
-- | view is scrolled to. Nothing is held unless every row was measured.
rowGrabbed :: Int -> Number -> Array Number -> Number -> Flow Unit
rowGrabbed i y mids scroll = do
  st <- gets _.state
  let
    rows = shown st
    at j = fromMaybe 0.0 (Array.index mids j)
    advance = case Array.index mids (i + 1), Array.index mids (i - 1) of
      Just below, _ -> below - at i
      _, Just above -> at i - above
      _, _ -> 0.0
  when (isNothing st.drag && rows > 1 && length mids == rows) $
    change _ { drag = Just { from: i, startY: y, y, mids, advance, scroll0: scroll, scroll } }

-- | The view scrolled under a held row, because the row was held near
-- | an edge. The row has travelled by the scroll as well as the finger.
dragScrolled :: Number -> Flow Unit
dragScrolled to = change \st -> st { drag = map (_ { scroll = to }) st.drag }

-- | The held row was let go, over whichever place it had reached.
rowLetGo :: Flow Unit
rowLetGo = do
  drag <- gets _.state.drag
  for_ drag \d -> Deeds.rowDropped d.from (dragTarget d)

-- ---------------------------------------------------------------------
-- The library's columns

-- | A column's button pressed: the column in or out. The press that
-- | ends a drag of the button is not one.
columnPressed :: Axis -> Flow Unit
columnPressed axis = do
  moved <- gets _.state.colMoved
  unless moved do
    Browsing.columnToggled axis
    emit SaveLayout

-- | The lossless switch.
losslessPressed :: Flow Unit
losslessPressed = do
  Browsing.losslessToggled
  emit SaveLayout

-- | A column's button was pressed down: which, and where the pointer is.
colGrabbed :: Axis -> Number -> Flow Unit
colGrabbed axis x = do
  held <- gets _.state.colDrag
  when (isNothing held) $
    change _ { colDrag = Just { axis, start: x, dx: 0.0, moved: false } }

-- | The pointer moved with a column's button held. A button dragged
-- | along its row changes places with the button it passes, and the
-- | columns follow.
colDragged :: Number -> Flow Unit
colDragged x = do
  st <- gets _.state
  for_ st.colDrag \d -> do
    let
      dx = x - d.start
      order = st.browser.order
      at = fromMaybe 0 (Array.elemIndex d.axis order)
      swapWith j = fromMaybe order do
        other <- Array.index order j
        Array.updateAt j d.axis order >>= Array.updateAt at other
      moved = d.moved || dx > 6.0 || dx < -6.0
    if dx > colSwapPx && at < length order - 1 then
      change \s -> s { browser = s.browser { order = swapWith (at + 1) }, colDrag = Just d { start = d.start + colSwapPx, dx = dx - colSwapPx, moved = true } }
    else if dx < negate colSwapPx && at > 0 then
      change \s -> s { browser = s.browser { order = swapWith (at - 1) }, colDrag = Just d { start = d.start - colSwapPx, dx = dx + colSwapPx, moved = true } }
    else change _ { colDrag = Just d { dx = dx, moved = moved } }

-- | The button was let go. If it was dragged, every column is asked
-- | for again in the new order, the order is kept, and the click the
-- | browser sends after the release is ignored.
colLetGo :: Flow Unit
colLetGo = do
  held <- gets _.state.colDrag
  for_ held \d -> do
    change _ { colDrag = Nothing, colMoved = d.moved }
    when d.moved do
      Browsing.columnsReordered
      emit SaveLayout
      later clickMs ColClickPassed

colClickPassed :: Flow Unit
colClickPassed = change _ { colMoved = false }

-- ---------------------------------------------------------------------
-- The dividers

-- | A divider was pressed: which, where the pointer is along its axis,
-- | and the size of the box it divides.
dividerGrabbed :: Divider -> Number -> Number -> Flow Unit
dividerGrabbed divider start extent = do
  st <- gets _.state
  when (isNothing st.resize && extent > 0.0) $
    change _ { resize = Just { divider, start, extent, widths: st.browser.widths, split: st.browser.split } }

-- | The pointer moved with a divider held: where it is, across and
-- | down. Reckoned from where the drag started every time, so the
-- | divider is always exactly as far from its start as the pointer is
-- | from its own.
dividerDragged :: Number -> Number -> Flow Unit
dividerDragged x y = do
  held <- gets _.state.resize
  for_ held \r -> case r.divider of
    BetweenColumns left right -> do
      let
        share = (x - r.start) / r.extent
      change \s -> s { browser = s.browser { widths = shiftWidths left right share (shownAxes s.browser) r.widths } }
    UnderColumns -> do
      let
        share = (y - r.start) / r.extent
      change \s -> s { browser = s.browser { split = clamp minShare (1.0 - minShare) (r.split + share) } }
      -- The lists changed height, so what each has to draw changed.
      emit MeasureLists

dividerLetGo :: Flow Unit
dividerLetGo = do
  held <- gets _.state.resize
  for_ held \_ -> do
    change _ { resize = Nothing }
    emit MeasureLists
    emit SaveLayout

-- ---------------------------------------------------------------------
-- The track table's columns

-- | A heading pressed: the list in that order. The press that ends a
-- | drag of a column's edge is not one.
headingPressed :: String -> Flow Unit
headingPressed key = do
  moved <- gets _.state.propMoved
  unless moved (Browsing.sortedBy key)

propsToggled :: Flow Unit
propsToggled = change \s -> s { propsOpen = not s.propsOpen }

-- | A property switched on goes to the end of the shown ones.
propToggled :: String -> Flow Unit
propToggled key = do
  change \s -> s { props = if elem key s.props then filter (_ /= key) s.props else snoc s.props key }
  emit SaveTable

-- | One place earlier or later among the shown properties.
propMoved :: String -> Int -> Flow Unit
propMoved key by = do
  change \s -> s
    { props = fromMaybe s.props do
        at <- Array.elemIndex key s.props
        other <- Array.index s.props (at + by)
        Array.updateAt (at + by) key s.props >>= Array.updateAt at other
    }
  emit SaveTable

propWidthsReset :: Flow Unit
propWidthsReset = do
  change _ { propWidths = [] }
  emit SaveTable

-- | An edge of a property's column was grabbed in the heading row:
-- | the property, where the pointer is, and the width each heading has
-- | on the page at this moment, in the order shown. Every shown column
-- | is first given that width, so the stretching column is the only
-- | thing left that gives and the edge under the pointer moves exactly
-- | as far as the pointer. The stretching column's own edge is not
-- | dragged.
propGrabbed :: String -> Number -> Array Number -> Flow Unit
propGrabbed key x widths = do
  st <- gets _.state
  let
    showing = Props.shown st.props
    keys = map _.key showing
    -- One heading for each shown property, in their order.
    measured = Array.zipWith (\k px -> { key: k, px }) keys widths
    flex = Props.stretch showing
    room = fromMaybe 0.0 (flex >>= Props.widthOf measured)
    -- Before the stretching column the edge is the right one.
    before = fromMaybe false do
      f <- flex
      at <- Array.elemIndex key keys
      mid <- Array.elemIndex f keys
      pure (at < mid)
    kept = filter (\w -> not (elem w.key keys)) st.propWidths
  when (isNothing st.propDrag) $ for_ (Props.widthOf measured key) \width -> when (flex /= Just key) $
    change _
      { propWidths = kept <> measured
      , propDrag = Just
          { key
          , start: x
          , width
          , sign: if before then 1.0 else -1.0
          , most: width + max 0.0 (room - stretchFloor)
          }
      }

propDragged :: Number -> Flow Unit
propDragged x = do
  held <- gets _.state.propDrag
  for_ held \d -> do
    let
      px = clamp propFloor (max propFloor d.most) (d.width + d.sign * (x - d.start))
    change \s -> s { propWidths = map (\w -> if w.key == d.key then w { px = px } else w) s.propWidths }

-- | The edge was let go: the widths are kept, and the click the
-- | browser sends after the release is ignored.
propLetGo :: Flow Unit
propLetGo = do
  held <- gets _.state.propDrag
  for_ held \_ -> do
    change _ { propDrag = Nothing, propMoved = true }
    emit SaveTable
    later clickMs PropClickPassed

propClickPassed :: Flow Unit
propClickPassed = change _ { propMoved = false }
