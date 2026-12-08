-- | The tag browser's behaviour: what a click does, what each column is
-- | asked for, how the replies are read, and where each list is
-- | scrolled to. Browse says what the browser is; this module performs
-- | it. Nothing here draws anything.
module Tags where

import Prelude

import Album as Album
import Canon as Canon
import Browse
  ( Axis(..)
  , Browser
  , Column
  , TagValue
  , Tracks
  , activeAxis
  , cleared
  , columnOf
  , columnValues
  , firstUnder
  , isPlain
  , isShown
  , axisOrder
  , listCommand
  , modifyColumn
  , orElse
  , Part(..)
  , allPicked
  , pickedBy
  , pickedCount
  , pickedHeld
  , pickedParts
  , pinFirst
  , railLetters
  , rightOf
  , rowHeight
  , rowOfValue
  , selectionRow
  , shownAxes
  , spanBetween
  , tagOf
  , toggled
  , topRow
  , topValue
  , trackFilter
  , trackPitch
  , tableWidth
  , trackPage
  , pageOf
  , pageStart
  , pagesToAsk
  , withPage
  , yearOrdered
  )
import Cache as Cache
import Data.Array as Array
import Data.Foldable (for_)
import Data.Traversable (sequence, traverse)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Mpd as Mpd
import Net (busy, linkOf, modifyLink, reopen, send, sendList, softly)
import Picks as Picks
import Types (BrowseMode(..), Conn(..), Dest(..), M, Req(..), State, albumFetchLimit, colRef, tracksRef)
import Web.DOM.Element as Element
import Web.Event.Event (Event, preventDefault, target)
import Web.Socket.WebSocket as WS
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent (MouseEvent)
import Web.UIEvent.MouseEvent as MouseEvent

-- ---------------------------------------------------------------------
-- State access

getBrowser :: forall o m. M o m Browser
getBrowser = H.gets _.browser

modifyBrowser :: forall o m. (Browser -> Browser) -> M o m Unit
modifyBrowser f = H.modify_ \st -> st { browser = f st.browser }

getColumn :: forall o m. Axis -> M o m Column
getColumn axis = H.gets (columnOf axis <<< _.browser)

modifyCol :: forall o m. Axis -> (Column -> Column) -> M o m Unit
modifyCol axis f = modifyBrowser (modifyColumn axis f)

getTracks :: forall o m. M o m Tracks
getTracks = H.gets _.browser.tracks

modifyTracks :: forall o m. (Tracks -> Tracks) -> M o m Unit
modifyTracks f = modifyBrowser \br -> br { tracks = f br.tracks }

-- ---------------------------------------------------------------------
-- Clicks

-- | A click on a value row. Plain replaces the column's selection with
-- | this one row and moves the anchor to it; shift extends from the
-- | anchor; the platform's own modifier adds or removes one row. All
-- | three are what the row would do in the iTunes column browser.
-- |
-- | More than one value in a column is one regular expression in the
-- | filter, so on an MPD without pcre the modifiers are ignored and every
-- | click is a plain one. The page does not fall back to one command per
-- | combination of values: that was the old design, and it could not be
-- | sorted as one list.
-- |
-- | The column that was clicked is not reloaded and not scrolled, so
-- | the row that was clicked stays exactly where it is. Every column to
-- | its right is listed again and keeps what was chosen in it, where
-- | the new list still holds that (narrow).
choose :: forall o m. MonadAff m => Axis -> String -> MouseEvent -> M o m Unit
choose axis v ev = do
  br <- getBrowser
  let
    col = columnOf axis br
    shift = br.regex && MouseEvent.shiftKey ev
    extend = br.regex && (MouseEvent.ctrlKey ev || MouseEvent.metaKey ev)
    selected
      | shift = spanBetween (fromMaybe v col.anchor) v (map _.display col.values)
      | extend = toggled v col.selected
      | otherwise = [ v ]
    anchor = if shift then col.anchor `orElse` Just v else Just v
  modifyCol axis _ { selected = selected, anchor = anchor }
  unless (selected == col.selected) (narrow axis)

-- | The All row, or a chip on a phone: one column back to All. Nothing
-- | else is cleared: what is chosen in the other columns stays chosen.
clearColumn :: forall o m. MonadAff m => Axis -> M o m Unit
clearColumn axis = do
  col <- getColumn axis
  if not (Array.null col.selected) then do
    modifyCol axis _ { selected = [], anchor = Nothing }
    narrow axis
  -- Nothing selected, and the column is still waiting on a list. The
  -- press means "stop that and give me the column", so whatever the
  -- library connection is working through is dropped and the column is
  -- asked for on a clean one.
  else when col.pending do
    cancelLibrary
    loadColumn axis

-- | Drop whatever the library connection is still working on.
-- |
-- | MPD answers one command at a time per connection, in the order they
-- | arrived, and nothing cancels a command it has started. The
-- | whole-library listings take seconds on a library this size, so a
-- | click that lands while they are in flight would wait for all of them
-- | before the player so much as read it. Closing the socket throws that
-- | work away; what the click asks for goes out on a connection with
-- | nothing in front of it, and `send` holds those requests until the new
-- | socket has greeted.
cancelLibrary :: forall o m. MonadAff m => M o m Unit
cancelLibrary = do
  st <- H.get
  when (busy Lib st) do
    dropPending
    reopen Lib

-- | Reload everything one column's selection narrows: the columns to its
-- | right and the track list. What is chosen in those columns is kept.
-- |
-- | Each column to the right is listed again under the new selection and
-- | goes on showing what it has, selection included, until its new list
-- | lands. A chosen value the new list still holds stays chosen; one it
-- | no longer holds is dropped then, and what that column narrows is
-- | reloaded in turn (arrive). So clearing a column clears that column.
-- |
-- | The track list is of every selection at once, so while a column to
-- | the right holds a selection that may be about to be dropped, the
-- | list is not asked for yet: it is asked for once those columns have
-- | landed (settle), with the selections that survived. Asking at once
-- | would show the list for a combination that may not exist, empty,
-- | and then the real one. With nothing chosen to the right there is
-- | nothing to wait for, and the list goes first: it is what the click
-- | was about.
-- |
-- | Whatever the library connection was doing is thrown away first. It
-- | was answering a question about the selection that has just been
-- | replaced.
narrow :: forall o m. MonadAff m => Axis -> M o m Unit
narrow axis = do
  br <- getBrowser
  let
    right = rightOf axis br
    chosen = Array.any (\a -> not (Array.null (columnOf a br).selected)) right
  cancelLibrary
  if chosen then do
    -- Every column to the right is marked as waited for before any is
    -- asked, so one that is answered at once from the browser's store
    -- does not find the others quiet and let the list go early.
    for_ right \a -> modifyCol a _ { pending = true }
    H.modify_ _ { tracksDue = true }
    for_ right loadColumn
    settle
  else do
    loadTracks
    for_ right loadColumn
  -- On a phone the column on screen may just have changed, and a column
  -- that was hidden has no measured height.
  measure

-- | Ask for the track list if it is owed and no column on screen is
-- | still waiting for its list.
settle :: forall o m. MonadAff m => M o m Unit
settle = do
  st <- H.get
  let
    br = st.browser
    waiting = Array.any (\a -> (columnOf a br).pending) (shownAxes br)
  when (st.tracksDue && not waiting) loadTracks

-- | The rail scrolls the column to where that letter starts. Nothing is
-- | filtered and nothing is hidden: the scroll position moves, the
-- | scroll event that follows recomputes the slice, and everything above
-- | and below is still there to scroll to.
jumpTo :: forall o m. MonadAff m => Axis -> String -> M o m Unit
jumpTo axis l = do
  col <- getColumn axis
  for_ (firstUnder (railLetters col) l col) \r -> scrollColumn axis (toNumber r * rowHeight)

-- | One column in or out of the chain. A column that goes takes its
-- | selection with it, so nothing is left narrowed by a column nobody
-- | can see; the other columns keep theirs, and a choice the changed
-- | chain no longer holds is dropped when its column's reply lands, like
-- | any other selection that has gone. Every column on screen is asked
-- | for again, the whole-library lists from the browser's store.
toggleColumn :: forall o m. MonadAff m => Axis -> M o m Unit
toggleColumn axis = do
  modifyBrowser \br ->
    if isShown axis br then modifyColumn axis cleared (br { hidden = Array.snoc br.hidden axis })
    else br { hidden = Array.filter (_ /= axis) br.hidden }
  cancelLibrary
  reload
  sync

-- | The columns in a new order. A column narrows the ones to its right,
-- | so every column is asked for again; what was chosen in each stays
-- | chosen.
reorderColumns :: forall o m. MonadAff m => M o m Unit
reorderColumns = do
  cancelLibrary
  reload
  sync

-- | The lossless switch. It is a term of every filter, so everything is
-- | asked for again.
toggleLossless :: forall o m. MonadAff m => M o m Unit
toggleLossless = do
  modifyBrowser \br -> br { lossless = not br.lossless }
  cancelLibrary
  reload
  sync

-- | Reset: the search emptied, every column back to All and to its top,
-- | nothing picked. What is a way of looking and not a choice stays as
-- | it is: which columns are shown, their widths, the lossless switch.
reset :: forall o m. MonadAff m => M o m Unit
reset = do
  modifyBrowser \br -> Array.foldl (\b a -> modifyColumn a (\c -> c { selected = [], anchor = Nothing, vp = c.vp { top = 0.0 } }) b) (br { query = Nothing }) axisOrder
  H.modify_ _ { libNote = Nothing }
  cancelLibrary
  reload
  sync

-- | A new search text, or none. It narrows every column and the list, so
-- | everything is asked for again; selections are kept, and a selection
-- | the narrowed column no longer holds is dropped when that column's
-- | reply lands, like any other selection that has gone. Typing in the
-- | folder view moves to the tag browser, because that is where a search
-- | shows its result.
commitQuery :: forall o m. MonadAff m => Maybe String -> M o m Unit
commitQuery q = do
  br <- getBrowser
  unless (q == br.query) do
    modifyBrowser _ { query = q }
    H.modify_ _ { mode = Tags }
    cancelLibrary
    reload
    sync

-- ---------------------------------------------------------------------
-- Loading columns

-- | Load every column on screen and the list under them, for whatever is
-- | selected now. A column keeps showing what it has until its new list
-- | is complete; the track list starts over.
-- |
-- | The order is the order they are wanted in, because the player works
-- | through one connection in the order it was asked. The column the
-- | next click will land in goes first; the track list, which with no
-- | selection is the whole library and the most expensive thing here,
-- | goes last.
reload :: forall o m. MonadAff m => M o m Unit
reload = do
  br <- getBrowser
  let
    first = activeAxis br
    rest = Array.filter (_ /= first) (shownAxes br)
  loadColumn first
  for_ rest loadColumn
  loadTracks

-- | Bring the columns and the count up to date without moving anything,
-- | which is what the ten-second tick does while a scan is running. The
-- | browser's store is bypassed: the database stamp does not move until
-- | the scan ends, and the point is to show what has been scanned so far.
recount :: forall o m. MonadAff m => M o m Unit
recount = do
  br <- getBrowser
  for_ (shownAxes br) (load false)
  catalog <- H.gets _.fromCatalog
  unless catalog (for_ (trackFilter br) \f -> send Lib (RTrackCount br.tracks.gen) ("count " <> Mpd.quote f))

loadColumn :: forall o m. MonadAff m => Axis -> M o m Unit
loadColumn = load true

-- | One column, built from the selection to its left and the search.
-- |
-- | A column narrowed by nothing is one of the three whole-library
-- | lists, which is what the browser's store holds, so it is answered
-- | from there when the database has not moved since. Otherwise it is
-- | one `list` command, whatever is selected.
load :: forall o m. MonadAff m => Boolean -> Axis -> M o m Unit
load useCache axis = do
  st <- H.get
  let
    br = st.browser
  hit <-
    if useCache && isPlain axis br then liftEffect (Cache.read (tagOf axis) st.dbStamp)
    else pure Nothing
  case hit of
    Just values | not (Array.null values) -> arrive axis values false
    _ -> do
      let
        gen = (columnOf axis br).gen + 1
      modifyCol axis _ { gen = gen, pending = true, byYear = yearOrdered axis br }
      send Lib (RTagValues axis gen) (listCommand axis br)

-- | A column's reply. A reply from before the last click is thrown away
-- | rather than shown in a column it does not belong to.
tagValues :: forall o m. MonadAff m => Axis -> Int -> Array String -> M o m Unit
tagValues axis gen block = do
  col <- getColumn axis
  when (gen == col.gen && col.pending) $
    arrive axis (columnValues axis col.byYear block) true

-- | A column's new contents are complete, from MPD or from the store.
-- |
-- | Where to put the column afterwards: nowhere, when the list is the
-- | same as before, so a refresh never moves anything under the pointer.
-- | When the list did change and the column holds a selection, the
-- | first selected row goes to the top, which is where the row worth
-- | looking at should be; everything earlier is one scroll back. With no
-- | selection the value that was at the top stays at the top, and a
-- | column that has just lost its selection goes to its top.
-- |
-- | A selection the new contents no longer hold has gone, and what it
-- | was narrowing is asked for again. That happens after a rescan that
-- | removed something, and when a search no longer matches it.
arrive :: forall o m. MonadAff m => Axis -> Array TagValue -> Boolean -> M o m Unit
arrive axis fetched store = do
  st <- H.get
  let
    -- The YouTube row is pinned here rather than in what is stored, so
    -- the store holds the library's own order and a host rebuilt with a
    -- different youtube.artist pins the right row from a warm store.
    values = pinFirst (st.caps >>= _.youtubeArtist) axis fetched
    br = st.browser
    col = columnOf axis br
    held v = Array.any (\x -> x.display == v) values
    kept = Array.filter held col.selected
    anchor = col.anchor >>= \a -> if held a then Just a else Nothing
    next = col { values = values, selected = kept, anchor = anchor, pending = false }
    changed = map _.display values /= map _.display col.values
  modifyCol axis (const next)
  when changed do
    let
      row = selectionRow next `orElse` (topValue col >>= \v -> rowOfValue v next)
    case row of
      Just r -> scrollColumn axis (toNumber r * rowHeight)
      -- A column whose selection has just been dropped was scrolled to
      -- that selection, in a list that may have been far longer. It
      -- goes back to its top, where its All row says nothing is chosen.
      Nothing -> when (kept /= col.selected) (scrollColumn axis 0.0)
  if kept /= col.selected then narrow axis else settle
  -- Only the whole-library lists are what the browser's store is keyed
  -- on; a narrowed or searched one is not that list.
  when (store && isPlain axis br) $
    liftEffect (Cache.write (tagOf axis) st.dbStamp fetched)

-- | The library connection went away, or was dropped to cancel. Replies
-- | to what was outstanding will never come, so nothing may wait for
-- | them; whatever asks next asks again.
dropPending :: forall o m. M o m Unit
dropPending = modifyBrowser \br -> br
  { genre = br.genre { pending = false }
  , artist = br.artist { pending = false }
  , album = br.album { pending = false }
  , tracks = br.tracks { out = [] }
  }

-- ---------------------------------------------------------------------
-- Scrolling and measuring

-- | Put a column at a scroll position, in the state and in the page.
-- | The element is not there when the Library view is not open; the
-- | state keeps the position and `sync` applies it when it is.
-- |
-- | When the element is there, the state takes the position the browser
-- | actually scrolled to, read back after the write. Near the end of a
-- | list the browser clamps the request, and a position the page only
-- | asked for would put the rail's mark on a letter the list never
-- | reached.
scrollColumn :: forall o m. MonadAff m => Axis -> Number -> M o m Unit
scrollColumn axis top = do
  modifyCol axis \c -> c { vp = c.vp { top = top } }
  el <- H.getRef (colRef axis)
  for_ el \e -> do
    liftEffect (Element.setScrollTop top e)
    actual <- liftEffect (Element.scrollTop e)
    modifyCol axis \c -> c { vp = c.vp { top = actual } }

-- | A column was scrolled. Written only when the row under the top edge
-- | or the height moved: a scroll is the one thing that happens sixty
-- | times a second, and the slice drawn only changes once a row.
scrolled :: forall o m. MonadAff m => Axis -> Event -> M o m Unit
scrolled axis ev = for_ (target ev >>= Element.fromEventTarget) \el -> do
  top <- liftEffect (Element.scrollTop el)
  height <- liftEffect (Element.clientHeight el)
  col <- getColumn axis
  when (topRow { top, height } rowHeight /= topRow col.vp rowHeight || height /= col.vp.height) $
    modifyCol axis _ { vp = { top, height } }

-- | The track list was scrolled. Pages in whatever the viewport now
-- | needs.
scrolledTracks :: forall o m. MonadAff m => Event -> M o m Unit
scrolledTracks ev = for_ (target ev >>= Element.fromEventTarget) \el -> do
  top <- liftEffect (Element.scrollTop el)
  height <- liftEffect (Element.clientHeight el)
  t <- getTracks
  pitch <- map trackPitch getBrowser
  when (topRow { top, height } pitch /= topRow t.vp pitch || height /= t.vp.height) do
    modifyTracks _ { vp = { top, height } }
    fetchAround

-- | Read every list's real height and scroll position off the page,
-- | for when the window changed size or a column came on screen.
measure :: forall o m. MonadAff m => M o m Unit
measure = do
  br <- getBrowser
  for_ (shownAxes br) \a -> do
    el <- H.getRef (colRef a)
    for_ el \e -> do
      vp <- read e
      when (vp /= (columnOf a br).vp) (modifyCol a _ { vp = vp })
  el <- H.getRef tracksRef
  for_ el \e -> do
    vp <- read e
    -- Table or two-line rows, by the width the list really has. The row
    -- height follows, and with it what the slice has to cover.
    width <- liftEffect (Element.clientWidth e)
    let
      wide = width >= tableWidth
    when (wide /= br.wide) (modifyBrowser _ { wide = wide })
    when (vp /= br.tracks.vp || wide /= br.wide) do
      modifyTracks _ { vp = vp }
      fetchAround
  where
  read e = do
    top <- liftEffect (Element.scrollTop e)
    height <- liftEffect (Element.clientHeight e)
    pure { top, height }

-- | Put every list where the state says it is, then measure. For when
-- | the Library view has just been drawn: its elements are new and sit
-- | at the top, while the state remembers where each list was.
sync :: forall o m. MonadAff m => M o m Unit
sync = do
  br <- getBrowser
  for_ (shownAxes br) \a -> do
    el <- H.getRef (colRef a)
    for_ el \e -> liftEffect (Element.setScrollTop (columnOf a br).vp.top e)
  el <- H.getRef tracksRef
  for_ el \e -> liftEffect (Element.setScrollTop br.tracks.vp.top e)
  measure
  -- A list that was owed when its connection went is asked for now.
  settle
-- ---------------------------------------------------------------------
-- The track list

-- | Start the track list over for whatever the columns and the search
-- | now narrow to.
-- |
-- | That is one filter, whatever is selected, so it is one `count` for
-- | the scrollbar and one `find` per page. With no filter at all the list
-- | is the whole library, whose size `stats` already gave. The first page
-- | goes out beside the count rather than behind it: row zero exists
-- | whatever the count turns out to be.
loadTracks :: forall o m. MonadAff m => M o m Unit
loadTracks = do
  st <- H.get
  let
    f = trackFilter st.browser
    gen = st.browser.tracks.gen + 1
    -- The catalog's list when this host names a catalog that has been
    -- answering, and MPD's otherwise (Canon). The catalog's reply
    -- carries its own count, so nothing is counted beforehand.
    catalog = useCatalog st
  modifyTracks \t -> t
    { held = []
    , out = []
    , gen = gen
    , total = if isNothing f && not catalog then st.songs else 0
    , counted = isNothing f && not catalog
    , vp = t.vp { top = 0.0 }
    -- The selection belonged to the list that has just been replaced.
    , picked = Picks.none
    , anchor = Nothing
    }
  H.modify_ _ { fromCatalog = catalog, tracksDue = false }
  el <- H.getRef tracksRef
  for_ el \e -> liftEffect (Element.setScrollTop 0.0 e)
  unless catalog (for_ f \e -> send Lib (RTrackCount gen) ("count " <> Mpd.quote e))
  fetchAround

-- | Whether the track list is asked of the catalog: this host names one
-- | and it has not just failed to answer.
useCatalog :: State -> Boolean
useCatalog st = isJust (st.caps >>= _.catalogPath) && not st.catalogDown

-- | What the list is of, as the catalog is asked it: the same choices
-- | the MPD filter is made of (Browse.trackFilter), a column that is
-- | not shown narrowing nothing.
wantedOf :: State -> Int -> Int -> Canon.Wanted
wantedOf st from want =
  { genre: chosen AxGenre
  , artist: chosen AxArtist
  , album: chosen AxAlbum
  , q: br.query
  , lossless: br.lossless && br.regex
  , sort: st.trackSort
  , from
  , want
  }
  where
  br = st.browser
  chosen axis = if isShown axis br then (columnOf axis br).selected else []

-- | A click on a heading: sort by it; again, turn it round; a third
-- | time, back to the library's own order. The list starts over, and
-- | with it the selection, whose rows were rows of the old order.
sortBy :: forall o m. MonadAff m => String -> M o m Unit
sortBy key = do
  H.modify_ \st -> st
    { trackSort = case st.trackSort of
        Just s | s.key == key -> if s.desc then Nothing else Just { key, desc: true }
        _ -> Just { key, desc: false }
    }
  loadTracks

-- | `stats` came in: with no filter, the list is that many songs.
setLibraryCount :: forall o m. Int -> M o m Unit
setLibraryCount n = do
  st <- H.get
  -- The catalog's list counts sounds, not files, and says so itself.
  when (isNothing (trackFilter st.browser) && not st.fromCatalog) $
    modifyTracks _ { total = n, counted = true }

-- | Ask for the pages the viewport wants that are neither held nor
-- | already asked for (Browse.pagesToAsk). Called whenever the viewport
-- | moves and whenever a page lands, so what is asked for next is
-- | always worked out from where the list is now, not from where it was
-- | when the last request went out.
fetchAround :: forall o m. MonadAff m => M o m Unit
fetchAround = do
  br <- getBrowser
  for_ (pagesToAsk br.tracks (trackPitch br)) askPage

-- | One page of tracks. MPD evaluates the filter and hands back the
-- | slice, and the catalog reads the rows out of the result it holds
-- | (packages/nixtune-catalog, Api), so a scroll into the middle of
-- | seventy thousand songs costs one request of two hundred rather than
-- | the lot.
askPage :: forall o m. MonadAff m => Int -> M o m Unit
askPage page = do
  st <- H.get
  let
    br = st.browser
    t = br.tracks
    from = pageStart page
    want = if t.counted then min trackPage (t.total - from) else trackPage
  when (want > 0 || page == 0) do
    modifyTracks \u -> u { out = Array.snoc u.out page }
    let
      w = { gen: t.gen, from, want: max 1 want }
    case st.caps >>= _.catalogPath of
      Just path | st.fromCatalog -> void (H.fork (catalogPage path w))
      _ -> send Lib (RTracks w) (listing (trackFilter br) from (from + w.want))
  where
  -- An empty needle matches every song, which is the only way MPD will
  -- list the whole library through a search.
  listing f a b =
    ( case f of
        Nothing -> "search any \"\""
        Just e -> "find " <> Mpd.quote e
    )
      <> " window "
      <> show a
      <> ":"
      <> show b

-- | How many times running the catalog may fail to answer a page before
-- | the list goes back to being MPD's own.
catalogTries :: Int
catalogTries = 2

-- | One window of the list from the catalog. It runs beside whatever
-- | else the click started, so the columns are not kept waiting on it.
-- |
-- | One page that does not come back is asked for again. A catalog that
-- | fails catalogTries times running is not asked again until the
-- | Library is opened or reset, and the list starts over as MPD's own,
-- | which is the list as it was before there was a catalog. Going back
-- | to MPD's list puts the list at its top, so it is not done for one
-- | slow answer. A reply for a list that has since been replaced is
-- | dropped, like MPD's.
catalogPage :: forall o m. MonadAff m => String -> { gen :: Int, from :: Int, want :: Int } -> M o m Unit
catalogPage path w = do
  st <- H.get
  got <- H.liftAff (Canon.query path (wantedOf st w.from w.want))
  t <- getTracks
  when (w.gen == t.gen) case got of
    Just page -> do
      H.modify_ _ { catalogMisses = 0 }
      landed w page.songs (Just page)
    Nothing -> do
      misses <- H.gets _.catalogMisses
      if misses + 1 >= catalogTries then do
        H.modify_ _ { catalogDown = true, catalogMisses = 0 }
        loadTracks
      else do
        H.modify_ _ { catalogMisses = misses + 1 }
        modifyTracks \u -> u { out = Array.filter (_ /= pageOf w.from) u.out }
        fetchAround

-- | How many tracks the filter matches.
trackCount :: forall o m. MonadAff m => Int -> Array String -> M o m Unit
trackCount gen block = do
  t <- getTracks
  catalog <- H.gets _.fromCatalog
  when (gen == t.gen && not catalog) do
    modifyTracks _ { total = Mpd.parseCount block, counted = true }
    fetchAround

-- | One page of tracks from MPD. A page for a selection that has since
-- | changed answers a request nobody is asking any more.
tracks :: forall o m. MonadAff m => { gen :: Int, from :: Int, want :: Int } -> Array String -> M o m Unit
tracks w block = landed w (Mpd.parseSongs block) Nothing

-- | A page of tracks has arrived, from MPD or from the catalog, and is
-- | held (Browse.withPage). The catalog's comes with what it knows of
-- | each row beyond a Song, kept one for one with the rows, and with
-- | the size of the whole result, which MPD's needed a `count` for.
-- |
-- | A page from MPD shorter than it was asked for says where the result
-- | really ends, and the total is corrected to match. `find` is the
-- | truth and `count` was the estimate; without this a count that
-- | overstates by a row would have the list asking for that row for
-- | ever. The catalog's total is the size of the result it is holding,
-- | which does not change between its pages, so it is taken as it is.
landed :: forall o m. MonadAff m => { gen :: Int, from :: Int, want :: Int } -> Array Mpd.Song -> Maybe Canon.Page -> M o m Unit
landed w page catalog = do
  br <- getBrowser
  let
    t = br.tracks
  when (w.gen == t.gen) do
    let
      got = Array.length page
      reached = w.from + got
      short = got < w.want
      sheet = { page: pageOf w.from, rows: page, facts: maybe [] _.facts catalog }
    modifyTracks \u ->
      let
        total = case catalog of
          Just c -> c.total
          Nothing -> if short then reached else max reached u.total
      in
        (withPage (trackPitch br) sheet u)
          { total = total
          , counted = u.counted || short || isJust catalog
          -- A result that ends sooner than it was counted has no rows
          -- past its end to be picked.
          , picked = if total < u.total then Picks.within total u.picked else u.picked
          }
    fetchAround

-- | A click on a track row. Plain picks that row, the platform's
-- | modifier adds or removes it, shift takes the run from the last row
-- | picked, and shift with the modifier adds that run. The row's own
-- | plus still queues it on its own: this is for gathering tracks and
-- | queueing them together.
chooseTrack :: forall o m. MonadAff m => Int -> MouseEvent -> M o m Unit
chooseTrack row ev = modifyTracks \t -> t
  { picked = pickedBy t row (MouseEvent.shiftKey ev) (MouseEvent.ctrlKey ev || MouseEvent.metaKey ev)
  , anchor = if MouseEvent.shiftKey ev then t.anchor `orElse` Just row else Just row
  }

clearPicked :: forall o m. M o m Unit
clearPicked = modifyTracks _ { picked = Picks.none, anchor = Nothing }

-- | Pick every track the list is of, fetched or not. It is one run of
-- | rows, so it costs the same for ten tracks and for seventy thousand.
pickAll :: forall o m. M o m Unit
pickAll = modifyTracks \t -> if t.total > 0 then t { picked = Picks.everything t.total, anchor = Just 0 } else t

-- | A key pressed with the track list in focus: the platform's modifier
-- | and A picks everything, Escape picks nothing.
trackKey :: forall o m. MonadAff m => KeyboardEvent -> M o m Unit
trackKey ev
  | (KE.ctrlKey ev || KE.metaKey ev) && (KE.key ev == "a" || KE.key ev == "A") = do
      liftEffect (preventDefault (KE.toEvent ev))
      pickAll
  | KE.key ev == "Escape" = clearPicked
  | otherwise = pure unit

-- | The command that lists the tracks of a filter, and the one that
-- | queues them. With no filter the list is the whole library, which
-- | MPD only gives through a search for an empty needle. The two of a
-- | pair walk the database the same way, so row N of the listing is row
-- | N of the add: `find` with `findadd`, `search` with `searchadd`.
finder :: Maybe String -> String
finder = case _ of
  Nothing -> "search any \"\""
  Just e -> "find " <> Mpd.quote e

adder :: Maybe String -> String
adder = case _ of
  Nothing -> "searchadd any \"\""
  Just e -> "findadd " <> Mpd.quote e

rowsOf :: Picks.Run -> String
rowsOf r = " window " <> show r.from <> ":" <> show r.to

-- | Send what the buttons above the list act on to where adds are
-- | going: the tracks picked in the list when any are, and otherwise
-- | everything the columns and the search narrow to.
-- |
-- | WHAT IS PICKED IS ROWS, NOT WHAT IS HELD. The page holds a few
-- | hundred rows of the result. The picks are rows of the whole result
-- | (Picks), and this is where they are turned into tracks:
-- |
-- |   every row picked    the same as nothing picked with a filter: one
-- |                       command for the whole filter
-- |   to the queue        each run of rows is one `findadd ... window`,
-- |                       which the player works out from the filter the
-- |                       list was made with; a short run the page holds
-- |                       goes by URI. All of it is one command list.
-- |   to a playlist, or   the tracks themselves are needed, so the runs
-- |   in album mode       the page does not hold are fetched first, on
-- |                       the library connection, and sent when the
-- |                       reply lands (albumReply). MPD has no exact
-- |                       add to a playlist by filter and row, and album
-- |                       mode has to see the tracks to order them.
-- |
-- | Without album mode a whole filter is one `findadd`, so four artists
-- | with thirty albums between them is one command and not nine hundred.
-- | For a playlist it is `searchaddpl`.
-- |
-- | With album mode the tracks are needed to choose between copies and
-- | to order what is left (Album). More than albumFetchLimit of them is
-- | refused with the reason, because nobody means "put my whole library
-- | in album order" by one press. The same limit holds for picked rows
-- | that have to be fetched for a playlist.
-- |
-- | A LIBRARY SCAN MOVES ROWS. While MPD is scanning, tracks it adds or
-- | drops shift every row after them, so a row the page has not fetched
-- | can be a different track by the time the player counts to it. Rows
-- | the page holds are sent by URI where that is possible and are not
-- | affected.
filterCommand :: forall o m. MonadAff m => Boolean -> M o m Unit
filterCommand play = do
  st <- H.get
  let
    br = st.browser
    t = br.tracks
    f = trackFilter br
    n = pickedCount t
    whole = n == 0 || allPicked t
  if st.fromCatalog then catalogCommand st play
  else if whole then wholeFilter st play (n > 0)
  else if st.albumMode then gather st play true
  else case st.dest of
    ToPlaylist _ -> gather st play false
    ToQueue -> do
      let
        lines = Array.concatMap
          ( case _ of
              Held songs -> map (\s -> "add " <> Mpd.quote s.file) songs
              Rows r -> [ adder f <> rowsOf r ]
          )
          (pickedParts t)
      if play then softly ([ "clear" ] <> lines <> [ "play" ]) else sendList Cmd lines
      note (said st.dest play (tally n))

-- | The same press while the list is the catalog's. Its rows are in the
-- | catalog's order, with one row for each sound, so MPD cannot be told
-- | "rows forty to ninety of this filter": its rows are other rows. The
-- | tracks are fetched from the catalog and sent by URI, in the order
-- | the list shows them.
-- |
-- |   picked rows the page holds   sent at once
-- |   anything else, up to         fetched first, then sent; Kissaten
-- |   albumFetchLimit tracks       mode orders them as it does MPD's
-- |   the whole list, when it is   the filter is given to MPD in one
-- |   more than that               command, as before there was a
-- |                                catalog, and the note says what that
-- |                                means: MPD's order, every copy
-- |   picked rows, or Kissaten     refused with the reason, as before
-- |   mode, over the limit
catalogCommand :: forall o m. MonadAff m => State -> Boolean -> M o m Unit
catalogCommand st play = do
  let
    t = st.browser.tracks
    n = pickedCount t
    whole = n == 0 || allPicked t
    count = if whole then t.total else n
    runs = if whole then [ { from: 0, to: t.total } ] else Picks.runs t.picked
  -- Nothing picked and nothing narrowing is the entire library, which
  -- the buttons are not offered for; see Library.statusStrip.
  unless (n == 0 && isNothing (trackFilter st.browser)) do
    case (if whole then Nothing else pickedHeld t), st.caps >>= _.catalogPath of
      Just songs, _ -> pickedSongs st.dest play st.albumMode songs
      Nothing, Just path
        | count <= albumFetchLimit -> unless (st.albumBusy || count == 0) do
            H.modify_ _ { albumBusy = true, libNote = Just ("Fetching " <> tally count <> ".") }
            pages <- traverse (\r -> H.liftAff (Canon.query path (wantedOf st r.from (r.to - r.from)))) runs
            H.modify_ _ { albumBusy = false }
            now <- getTracks
            if now.gen /= t.gen then note "The selection changed before the tracks came back, so nothing was added."
            else case sequence pages of
              Just got -> pickedSongs st.dest play st.albumMode (Array.concatMap _.songs got)
              Nothing -> note "The catalog did not answer, so nothing was added."
        | whole && not st.albumMode -> do
            wholeFilter st play (n > 0)
            note ("Sent everything this matches to " <> (if st.dest == ToQueue then "the queue" else "the playlist") <> ". It is more than " <> show albumFetchLimit <> " tracks, so it went in the library's own order with every copy.")
        | otherwise -> tooMany (if st.albumMode then "Kissaten mode orders" else "A selection sends") count
      Nothing, Nothing -> note "The catalog is not named on this player, so nothing was added."

-- | Everything the list is of. `asked` says the person picked every row,
-- | which is the only way to act on the whole library with no filter.
wholeFilter :: forall o m. MonadAff m => State -> Boolean -> Boolean -> M o m Unit
wholeFilter st play asked = do
  let
    br = st.browser
    t = br.tracks
    f = trackFilter br
  unless (isNothing f && not asked) do
    if st.albumMode then
      if t.total > albumFetchLimit then tooMany "Kissaten mode orders" t.total
      else unless st.albumBusy do
        H.modify_ _ { albumBusy = true, libNote = Just "Putting the albums in order." }
        send Lib (RAlbum { play, dest: st.dest, gen: t.gen, albums: true }) (finder f <> " window 0:" <> show albumFetchLimit)
    else do
      case st.dest of
        -- Replacing what is playing goes through the ease (Net.softly);
        -- adding to the end changes nothing anyone can hear.
        ToQueue ->
          if play then softly [ "clear", adder f, "play" ]
          else send Cmd RFire (adder f)
        ToPlaylist name -> send Cmd RFire ("searchaddpl " <> Mpd.quote name <> " " <> maybe "any \"\"" Mpd.quote f)
      note (said st.dest play (tally t.total))

-- | Picked rows whose tracks are needed here: for a playlist, or for
-- | album mode. When the page holds them all they are sent at once.
-- | Otherwise every picked run is asked for by its rows, in one command
-- | list, whose reply is the picked tracks in list order.
gather :: forall o m. MonadAff m => State -> Boolean -> Boolean -> M o m Unit
gather st play albums = do
  let
    t = st.browser.tracks
    f = trackFilter st.browser
    n = pickedCount t
  case pickedHeld t of
    Just songs -> pickedSongs st.dest play albums songs
    Nothing
      | n > albumFetchLimit -> tooMany (if albums then "Kissaten mode orders" else "A playlist takes") n
      | otherwise -> unless st.albumBusy do
          let
            lines = map (\r -> finder f <> rowsOf r) (Picks.runs t.picked)
            req = RAlbum { play, dest: st.dest, gen: t.gen, albums }
          case linkOf Lib st of
            Just k | k.ready -> do
              H.modify_ _ { albumBusy = true, libNote = Just ("Fetching the " <> tally n <> " selected.") }
              case lines of
                [ one ] -> send Lib req one
                _ -> do
                  liftEffect do
                    WS.sendString k.socket "command_list_begin"
                    Array.foldM (\_ l -> WS.sendString k.socket l) unit lines
                    WS.sendString k.socket "command_list_end"
                  modifyLink Lib \l -> l { asked = Array.snoc l.asked req }
            _ -> note "The player is not connected, so nothing was added."

tooMany :: forall o m. String -> Int -> M o m Unit
tooMany what n =
  note (what <> " at most " <> show albumFetchLimit <> " tracks at once, and this is " <> show n <> ". Narrow it, or send it to the queue with Kissaten mode off, which has no limit.")

pickedSongs :: forall o m. MonadAff m => Dest -> Boolean -> Boolean -> Array Mpd.Song -> M o m Unit
pickedSongs dest play albums songs =
  if albums then deliverAlbums dest play songs
  else do
    deliver dest play (map _.file songs)
    note (said dest play (tally (Array.length songs)))

-- | The tracks a press was waiting for came back: a whole filter for
-- | album mode, or the picked rows. A reply for a list that has since
-- | been replaced answers a press on a list that is no longer there.
albumReply :: forall o m. MonadAff m => { play :: Boolean, dest :: Dest, gen :: Int, albums :: Boolean } -> Array String -> M o m Unit
albumReply w block = do
  H.modify_ _ { albumBusy = false }
  t <- getTracks
  if w.gen /= t.gen then note "The selection changed before the tracks came back, so nothing was added."
  else pickedSongs w.dest w.play w.albums (Mpd.parseSongs block)

-- | The fetch failed, or its connection went away.
albumFailed :: forall o m. M o m Unit
albumFailed = H.modify_ \st -> if st.albumBusy then st { albumBusy = false, libNote = Just "The player did not answer, so nothing was added." } else st

deliverAlbums :: forall o m. MonadAff m => Dest -> Boolean -> Array Mpd.Song -> M o m Unit
deliverAlbums dest play songs = do
  -- The catalog first, where this host names one: which release group,
  -- release and recording each file is (Canon). The wait is bounded by
  -- the host's nginx, and the buttons are held meanwhile. With no
  -- catalog, or no answer, the albums are ordered from tags alone.
  path <- H.gets \st -> st.caps >>= _.catalogPath
  when (isJust path) (H.modify_ _ { albumBusy = true, libNote = Just "Asking the catalog which releases these are." })
  answer <- H.liftAff (Canon.ask path (map _.file songs))
  H.modify_ _ { albumBusy = false }
  let
    a = case answer of
      Canon.Known rows -> Album.assembleWith (Canon.idsOf rows) songs
      _ -> Album.assemble songs
    total = Array.length songs
  deliver dest play (map _.file a.songs)
  note
    ( said dest play (tally (Array.length a.songs))
        <> " "
        <> (if a.albums == 1 then "One album" else show a.albums <> " albums")
        <> ", in playing order"
        <> (if a.dropped > 0 then ", with " <> show a.dropped <> (if a.dropped == 1 then " copy" else " copies") <> " left out." else ".")
        <> case answer of
          Canon.NoCatalog -> ""
          Canon.Silent -> " The catalog did not answer, so this went by tags alone."
          Canon.Known _
            | a.matched == total -> " Every track was placed by its release."
            | a.matched == 0 -> " The catalog has no release for any of these, so this went by tags alone."
            | otherwise -> " " <> show a.matched <> " of " <> show total <> " were placed by their release, the rest by tags."
    )

-- | Tracks, by URI, to the queue or onto the end of a playlist. More
-- | than one goes as one command list, which MPD applies as a unit and
-- | reports as one change.
deliver :: forall o m. MonadAff m => Dest -> Boolean -> Array String -> M o m Unit
deliver dest play uris = unless (Array.null uris) $ case dest of
  ToQueue ->
    if play then softly ([ "clear" ] <> map (\u -> "add " <> Mpd.quote u) uris <> [ "play" ])
    else sendList Cmd (map (\u -> "add " <> Mpd.quote u) uris)
  ToPlaylist n -> sendList Cmd (map (\u -> "playlistadd " <> Mpd.quote n <> " " <> Mpd.quote u) uris)

tally :: Int -> String
tally n = if n == 1 then "1 track" else show n <> " tracks"

-- | "Added 12 tracks to the queue."
said :: Dest -> Boolean -> String -> String
said dest play what = case dest of
  ToPlaylist n -> "Added " <> what <> " to the playlist " <> n <> "."
  ToQueue -> if play then "Playing " <> what <> "." else "Added " <> what <> " to the queue."

note :: forall o m. String -> M o m Unit
note n = H.modify_ _ { libNote = Just n }