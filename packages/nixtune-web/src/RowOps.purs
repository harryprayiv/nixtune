-- | Ticked rows of the queue or of the open playlist, performed: a
-- | click that ticks, the ticked rows removed, the ticked rows moved as
-- | one block. Rows says where things land; this module tells MPD and
-- | shows the result at once, as a single row's move and removal do
-- | (Main.DropRow, Playlists.move).
-- |
-- | A block moves as a list of single moves in one MPD command list,
-- | which MPD applies as a unit and reports as one change. For the
-- | queue each is `move FROM TO`; for a saved playlist `playlistmove`.
module RowOps
  ( pick
  , pickAll
  , clear
  , removePicked
  , movePicked
  , dropped
  , requeued
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Mpd (PlayState(..))
import Mpd as Mpd
import Net (queueTouched, sendList, softly)
import Playlists as Playlists
import Rows as Rows
import Types (Conn(..), M, State)
import Web.UIEvent.MouseEvent (MouseEvent)
import Web.UIEvent.MouseEvent as MouseEvent

-- | How many rows the list on screen has.
shown :: State -> Int
shown st = case Playlists.editing st of
  Just _ -> Array.length st.plSongs
  Nothing -> Array.length st.queue

-- | A click on a row's box or its body.
pick :: forall o m. Int -> MouseEvent -> M o m Unit
pick row ev = H.modify_ \st ->
  let
    next = Rows.picking (MouseEvent.shiftKey ev) st.rowAnchor row st.rowPicks
  in
    st { rowPicks = next.picks, rowAnchor = next.anchor }

pickAll :: forall o m. M o m Unit
pickAll = H.modify_ \st -> st { rowPicks = if shown st <= 0 then [] else Array.range 0 (shown st - 1), rowAnchor = Just 0 }

clear :: forall o m. M o m Unit
clear = H.modify_ _ { rowPicks = [], rowAnchor = Nothing }

-- | The queue was read again: a ticked row stays ticked wherever it now
-- | is, by its song id, and one that has gone is no longer ticked.
requeued :: Array Mpd.Song -> Array Mpd.Song -> Array Int -> Array Int
requeued was now picks =
  if map _.id was == map _.id now then Array.filter (_ < Array.length now) picks
  else Rows.followed (map _.id was) (map _.id now) picks

-- | The ticked rows, removed. In the queue each goes by its song id,
-- | which names the same entry whatever has moved; with the lock on,
-- | the row that is playing stays. In a playlist they go by position,
-- | last first, so no removal moves a row still to be removed.
removePicked :: forall o m. MonadAff m => M o m Unit
removePicked = do
  st <- H.get
  case Playlists.editing st of
    Just name -> do
      let
        gone = Array.reverse st.rowPicks
      H.modify_ \s -> s { plSongs = without st.rowPicks s.plSongs }
      Playlists.touched
      sendList Cmd (map (\i -> "playlistdelete " <> Mpd.quote name <> " " <> show i) gone)
    Nothing -> do
      let
        playing i = (Array.index st.queue i >>= _.pos) == st.status.song && st.status.song /= Nothing
        going = Array.filter (\i -> not (st.locked && playing i)) st.rowPicks
        lines = Array.mapMaybe (\i -> Array.index st.queue i >>= _.id <#> \id -> "deleteid " <> show id) going
        cuts = Array.any playing going && st.status.state == Playing
      H.modify_ \s -> s
        { queue = renumbered (without going s.queue)
        , status = s.status { queueLength = max 0 (s.status.queueLength - Array.length going) }
        }
      queueTouched
      -- Removing the track that is playing cuts it off, so that list
      -- goes through the ease (Net.softly).
      if cuts then softly lines else sendList Cmd lines
  clear
  where
  without picks xs = map _.x (Array.filter (\r -> not (Array.elem r.i picks)) (Array.mapWithIndex (\i x -> { i, x }) xs))

-- | The ticked rows moved as one block (Rows.slotFor says where).
movePicked :: forall o m. MonadAff m => Int -> M o m Unit
movePicked code = do
  st <- H.get
  let
    playing = case Playlists.editing st of
      Just _ -> Nothing
      Nothing -> st.status.song
  unless (Array.null st.rowPicks) $
    arrange st (Rows.slotFor code playing (shown st) st.rowPicks)

-- | A row was dragged from one place and let go at another. When it is
-- | one of several ticked rows the whole block goes with it, and this
-- | says so; a row on its own is left to the caller.
dropped :: forall o m. MonadAff m => Int -> Int -> M o m Boolean
dropped from to = do
  st <- H.get
  if Array.length st.rowPicks > 1 && Array.elem from st.rowPicks then do
    arrange st (Rows.slotAfterDrag from to (shown st) st.rowPicks)
    pure true
  else do
    -- A single row moved: the ticks were of places, and the places
    -- have shifted under them.
    when (from /= to && not (Array.null st.rowPicks)) clear
    pure false

-- | Put the block after the first k rows that are not ticked.
arrange :: forall o m. MonadAff m => State -> Int -> M o m Unit
arrange st k = do
  let
    n = shown st
    want = Rows.placedAt n st.rowPicks k
    moves = Rows.steps want
    picks = if Array.null st.rowPicks then [] else Array.range k (k + Array.length st.rowPicks - 1)
    reordered :: forall a. Array a -> Array a
    reordered xs = Array.mapMaybe (\i -> Array.index xs i) want
  unless (Array.null moves) do
    case Playlists.editing st of
      Just name -> do
        H.modify_ \s -> s { plSongs = reordered s.plSongs }
        Playlists.touched
        sendList Cmd (map (\m -> "playlistmove " <> Mpd.quote name <> " " <> show m.from <> " " <> show m.to) moves)
      Nothing -> do
        H.modify_ \s -> s { queue = renumbered (reordered s.queue) }
        queueTouched
        sendList Cmd (map (\m -> "move " <> show m.from <> " " <> show m.to) moves)
    H.modify_ _ { rowPicks = picks, rowAnchor = Array.head picks }

renumbered :: Array Mpd.Song -> Array Mpd.Song
renumbered = Array.mapWithIndex \i s -> s { pos = Just i }
