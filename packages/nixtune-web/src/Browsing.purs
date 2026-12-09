-- | The tag browser's behaviour: what a click does, what each column is
-- | asked for, how the replies are read, and where each list is
-- | scrolled to. Browse says what the browser is; these are the rules
-- | that work it, each a rule of Core.step (Flow says what a rule is
-- | written with). Nothing here draws anything, reads the page or
-- | touches a socket.
-- |
-- | These were Tags.purs, where each ran as it read the page and the
-- | browser's store. Three things a rule cannot do itself are commands
-- | whose answer comes back as a message:
-- |
-- |   the browser's store   ReadStore, answered by StoreSaid
-- |   where a list is       PlaceColumn (ColumnAt), MeasureLists
-- |                         (ListsMeasured)
-- |   the catalog           AskCatalog, answered by CatalogSaid
-- |
-- | THE ORDER THINGS ARE ASKED IN MATTERS, because MPD answers one
-- | connection in the order it was asked. Where a rule used to do one
-- | thing after another and each depended on what the last found out,
-- | it now asks for a message to be given next (`now`): one column
-- | wanted, then the next, then the list. Main gives them in order,
-- | each after the commands of the one before, so a column answered
-- | from the store has landed before the next column is thought about,
-- | as it had when this was one handler.
module Browsing
  ( valueChosen
  , columnCleared
  , letterJumped
  , columnToggled
  , columnsReordered
  , losslessToggled
  , libraryReset
  , queryTyped
  , queryPaused
  , queryEntered
  , queryCleared
  , sortedBy
  , trackChosen
  , tracksUnpicked
  , allTracksPicked
  , columnSeen
  , tracksSeen
  , columnAt
  , listsMeasured
  , tagsShown
  , columnsWanted
  , columnWanted
  , tracksWanted
  , settle
  , storeSaid
  , catalogSaid
  , libraryDropped
  , tagValues
  , trackCount
  , tracks
  , regexFound
  , recount
  , libraryCount
  , useCatalog
  , wantedOf
  , typedQuery
  , catalogTries
  ) where

import Prelude

import Browse (Axis(..), Browser, Column, TagValue, Tracks, activeAxis, axisOrder, cleared, columnOf, columnValues, firstUnder, isPlain, isShown, listCommand, modifyColumn, orElse, pageOf, pageStart, pagesToAsk, pickedBy, pinFirst, railLetters, rightOf, rowHeight, rowOfValue, selectionRow, shownAxes, spanBetween, tableWidth, tagOf, toggled, topRow, topValue, trackFilter, trackPage, trackPitch, withPage, yearOrdered)
import Canon as Canon
import Control.Monad.State (gets)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (trim)
import Data.String.CodeUnits (toCharArray)
import Flow (Command(..), Flow, Msg(..), change, emit, later, now, send)
import Mpd as Mpd
import Net (busy)
import Picks as Picks
import Types (BrowseMode(..), Conn(..), Req(..), searchMinChars, searchPauseMs)
import Types as T

-- ---------------------------------------------------------------------
-- The state, by its parts

browser :: Flow Browser
browser = gets _.state.browser

changeBrowser :: (Browser -> Browser) -> Flow Unit
changeBrowser f = change \st -> st { browser = f st.browser }

column :: Axis -> Flow Column
column axis = map (columnOf axis) browser

changeCol :: Axis -> (Column -> Column) -> Flow Unit
changeCol axis f = changeBrowser (modifyColumn axis f)

changeTracks :: (Tracks -> Tracks) -> Flow Unit
changeTracks f = changeBrowser \br -> br { tracks = f br.tracks }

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
valueChosen :: Axis -> String -> Boolean -> Boolean -> Flow Unit
valueChosen axis v shiftKey modKey = do
  br <- browser
  let
    col = columnOf axis br
    shift = br.regex && shiftKey
    extend = br.regex && modKey
    selected
      | shift = spanBetween (fromMaybe v col.anchor) v (map _.display col.values)
      | extend = toggled v col.selected
      | otherwise = [ v ]
    anchor = if shift then col.anchor `orElse` Just v else Just v
  changeCol axis _ { selected = selected, anchor = anchor }
  unless (selected == col.selected) (narrow axis)

-- | The All row, or a chip on a phone: one column back to All. Nothing
-- | else is cleared: what is chosen in the other columns stays chosen.
columnCleared :: Axis -> Flow Unit
columnCleared axis = do
  col <- column axis
  if not (Array.null col.selected) then do
    changeCol axis _ { selected = [], anchor = Nothing }
    narrow axis
  -- Nothing selected, and the column is still waiting on a list. The
  -- press means "stop that and give me the column", so whatever the
  -- library connection is working through is dropped and the column is
  -- asked for on a clean one.
  else when col.pending do
    cancelLibrary
    now (ColumnWanted true axis)

-- | Drop whatever the library connection is still working on.
-- |
-- | MPD answers one command at a time per connection, in the order they
-- | arrived, and nothing cancels a command it has started. The
-- | whole-library listings take seconds on a library this size, so a
-- | click that lands while they are in flight would wait for all of them
-- | before the player so much as read it. Closing the socket throws that
-- | work away; what the click asks for goes out on a connection with
-- | nothing in front of it, and Net.send holds those requests until the
-- | new socket has greeted.
cancelLibrary :: Flow Unit
cancelLibrary = do
  st <- gets _.state
  when (busy Lib st) do
    libraryDropped
    emit (Reopen Lib)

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
narrow :: Axis -> Flow Unit
narrow axis = do
  br <- browser
  let
    right = rightOf axis br
    chosen = Array.any (\a -> not (Array.null (columnOf a br).selected)) right
  cancelLibrary
  if chosen then do
    -- Every column to the right is marked as waited for before any is
    -- asked, so one that is answered at once from the browser's store
    -- does not find the others quiet and let the list go early.
    for_ right \a -> changeCol a _ { pending = true }
    change _ { tracksDue = true }
    for_ right \a -> now (ColumnWanted true a)
    now Settle
  else do
    loadTracks
    for_ right \a -> now (ColumnWanted true a)
  -- On a phone the column on screen may just have changed, and a column
  -- that was hidden has no measured height.
  emit MeasureLists

-- | Ask for the track list if it is owed and no column on screen is
-- | still waiting for its list.
settle :: Flow Unit
settle = do
  st <- gets _.state
  let
    br = st.browser
    waiting = Array.any (\a -> (columnOf a br).pending) (shownAxes br)
  when (st.tracksDue && not waiting) loadTracks

-- | The rail scrolls the column to where that letter starts. Nothing is
-- | filtered and nothing is hidden: the scroll position moves, the
-- | scroll event that follows recomputes the slice, and everything above
-- | and below is still there to scroll to.
letterJumped :: Axis -> String -> Flow Unit
letterJumped axis l = do
  col <- column axis
  for_ (firstUnder (railLetters col) l col) \r -> scrollColumn axis (toNumber r * rowHeight)

-- | One column in or out of the chain. A column that goes takes its
-- | selection with it, so nothing is left narrowed by a column nobody
-- | can see; the other columns keep theirs, and a choice the changed
-- | chain no longer holds is dropped when its column's reply lands, like
-- | any other selection that has gone. Every column on screen is asked
-- | for again, the whole-library lists from the browser's store.
columnToggled :: Axis -> Flow Unit
columnToggled axis = do
  changeBrowser \br ->
    if isShown axis br then modifyColumn axis cleared (br { hidden = Array.snoc br.hidden axis })
    else br { hidden = Array.filter (_ /= axis) br.hidden }
  again

-- | The columns in a new order. A column narrows the ones to its right,
-- | so every column is asked for again; what was chosen in each stays
-- | chosen.
columnsReordered :: Flow Unit
columnsReordered = again

-- | The lossless switch. It is a term of every filter, so everything is
-- | asked for again.
losslessToggled :: Flow Unit
losslessToggled = do
  changeBrowser \br -> br { lossless = not br.lossless }
  again

-- | Reset: the search emptied, every column back to All and to its top,
-- | nothing picked. What is a way of looking and not a choice stays as
-- | it is: which columns are shown, their widths, the lossless switch.
-- | It also asks the catalog again, if it had stopped answering.
libraryReset :: Flow Unit
libraryReset = do
  change \s -> s { query = "", queryTick = s.queryTick + 1, catalogDown = false, libNote = Nothing }
  changeBrowser \br -> Array.foldl (\b a -> modifyColumn a (\c -> c { selected = [], anchor = Nothing, vp = c.vp { top = 0.0 } }) b) (br { query = Nothing }) axisOrder
  again

-- | Everything is asked for again, on a connection with nothing in
-- | front of it, and the lists are put where the state says they are.
again :: Flow Unit
again = do
  cancelLibrary
  reload
  sync

-- ---------------------------------------------------------------------
-- The search box

-- | The search narrows the columns and the list as it is typed, once
-- | typing pauses. Each keystroke takes a number; a pause applies the
-- | search only if no keystroke came after the one it was waiting on.
queryTyped :: String -> Flow Unit
queryTyped q = do
  change \s -> s { query = q, queryTick = s.queryTick + 1 }
  tick <- gets _.state.queryTick
  later (round searchPauseMs) (QueryPaused tick)

queryPaused :: Int -> Flow Unit
queryPaused tick = do
  st <- gets _.state
  when (tick == st.queryTick) (commitQuery (typedQuery false st.query))

-- | Enter applies whatever is there, however short, at once.
queryEntered :: Flow Unit
queryEntered = do
  change \s -> s { queryTick = s.queryTick + 1 }
  q <- gets _.state.query
  commitQuery (typedQuery true q)

queryCleared :: Flow Unit
queryCleared = do
  change \s -> s { query = "", queryTick = s.queryTick + 1 }
  commitQuery Nothing

-- | What the search box holds, as a search: trimmed, and Nothing when it
-- | is empty or, unless Enter was pressed, shorter than searchMinChars.
typedQuery :: Boolean -> String -> Maybe String
typedQuery enter raw =
  let
    q = trim raw
  in
    if q == "" then Nothing
    else if enter || Array.length (toCharArray q) >= searchMinChars then Just q
    else Nothing

-- | A new search text, or none. It narrows every column and the list, so
-- | everything is asked for again; selections are kept, and a selection
-- | the narrowed column no longer holds is dropped when that column's
-- | reply lands, like any other selection that has gone. Typing in the
-- | folder view moves to the tag browser, because that is where a search
-- | shows its result.
commitQuery :: Maybe String -> Flow Unit
commitQuery q = do
  br <- browser
  unless (q == br.query) do
    changeBrowser _ { query = q }
    change _ { mode = Tags }
    again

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
reload :: Flow Unit
reload = do
  br <- browser
  let
    first = activeAxis br
    rest = Array.filter (_ /= first) (shownAxes br)
  now (ColumnWanted true first)
  for_ rest \a -> now (ColumnWanted true a)
  now TracksWanted

columnsWanted :: Flow Unit
columnsWanted = reload

tracksWanted :: Flow Unit
tracksWanted = loadTracks

-- | Bring the columns and the count up to date without moving anything,
-- | which is what the ten-second tick does while a scan is running. The
-- | browser's store is bypassed: the database stamp does not move until
-- | the scan ends, and the point is to show what has been scanned so far.
recount :: Flow Unit
recount = do
  br <- browser
  for_ (shownAxes br) \a -> now (ColumnWanted false a)
  catalog <- gets _.state.fromCatalog
  unless catalog (for_ (trackFilter br) \f -> send Lib (RTrackCount br.tracks.gen) ("count " <> Mpd.quote f))

-- | One column, built from the selection to its left and the search.
-- |
-- | A column narrowed by nothing is one of the three whole-library
-- | lists, which is what the browser's store holds, so the store is
-- | asked first (StoreSaid) when the database has not moved since.
-- | Otherwise it is one `list` command, whatever is selected.
columnWanted :: Boolean -> Axis -> Flow Unit
columnWanted useStore axis = do
  st <- gets _.state
  if useStore && isPlain axis st.browser then emit (ReadStore axis (tagOf axis) st.dbStamp)
  else askColumn axis

-- | What the store holds of a column: shown at once, or the column is
-- | asked of MPD.
storeSaid :: Axis -> Maybe (Array TagValue) -> Flow Unit
storeSaid axis = case _ of
  Just values | not (Array.null values) -> arrive axis values false
  _ -> askColumn axis

askColumn :: Axis -> Flow Unit
askColumn axis = do
  br <- browser
  let
    gen = (columnOf axis br).gen + 1
  changeCol axis _ { gen = gen, pending = true, byYear = yearOrdered axis br }
  send Lib (RTagValues axis gen) (listCommand axis br)

-- | A column's reply. A reply from before the last click is thrown away
-- | rather than shown in a column it does not belong to.
tagValues :: Axis -> Int -> Array String -> Flow Unit
tagValues axis gen block = do
  col <- column axis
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
arrive :: Axis -> Array TagValue -> Boolean -> Flow Unit
arrive axis fetched store = do
  st <- gets _.state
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
  changeCol axis (const next)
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
    emit (WriteStore (tagOf axis) st.dbStamp fetched)

-- | The library connection went away, or was dropped to cancel. Replies
-- | to what was outstanding will never come, so nothing may wait for
-- | them; whatever asks next asks again.
libraryDropped :: Flow Unit
libraryDropped = changeBrowser \br -> br
  { genre = br.genre { pending = false }
  , artist = br.artist { pending = false }
  , album = br.album { pending = false }
  , tracks = br.tracks { out = [] }
  }

-- | The player answered the probe for regular expressions: it has them.
regexFound :: Flow Unit
regexFound = changeBrowser _ { regex = true }

-- ---------------------------------------------------------------------
-- Scrolling and measuring

-- | Put a column at a scroll position, in the state and on the page.
-- | The element is not there when the Library view is not open; the
-- | state keeps the position and `sync` applies it when it is.
-- |
-- | When the element is there, the state takes the position the browser
-- | actually scrolled to, read back after the write (ColumnAt). Near
-- | the end of a list the browser clamps the request, and a position
-- | the page only asked for would put the rail's mark on a letter the
-- | list never reached.
scrollColumn :: Axis -> Number -> Flow Unit
scrollColumn axis top = do
  changeCol axis \c -> c { vp = c.vp { top = top } }
  emit (PlaceColumn axis top)

columnAt :: Axis -> Number -> Flow Unit
columnAt axis actual = do
  col <- column axis
  when (col.vp.top /= actual) (changeCol axis \c -> c { vp = c.vp { top = actual } })

-- | A column was scrolled. Written only when the row under the top edge
-- | or the height moved: a scroll is the one thing that happens sixty
-- | times a second, and the slice drawn only changes once a row.
columnSeen :: Axis -> Number -> Number -> Flow Unit
columnSeen axis top height = do
  col <- column axis
  when (topRow { top, height } rowHeight /= topRow col.vp rowHeight || height /= col.vp.height) $
    changeCol axis _ { vp = { top, height } }

-- | The track list was scrolled. Pages in whatever the viewport now
-- | needs.
tracksSeen :: Number -> Number -> Flow Unit
tracksSeen top height = do
  br <- browser
  let
    pitch = trackPitch br
  when (topRow { top, height } pitch /= topRow br.tracks.vp pitch || height /= br.tracks.vp.height) do
    changeTracks _ { vp = { top, height } }
    fetchAround

-- | Every list's real height and scroll position, read off the page:
-- | the window changed size, or a column came on screen.
listsMeasured :: Array { axis :: Axis, top :: Number, height :: Number } -> Maybe { top :: Number, height :: Number, width :: Number } -> Flow Unit
listsMeasured cols list = do
  br <- browser
  for_ cols \c -> when (isShown c.axis br) do
    let
      vp = { top: c.top, height: c.height }
    when (vp /= (columnOf c.axis br).vp) (changeCol c.axis _ { vp = vp })
  for_ list \l -> do
    let
      vp = { top: l.top, height: l.height }
      -- Table or two-line rows, by the width the list really has. The
      -- row height follows, and with it what the slice has to cover.
      wide = l.width >= tableWidth
    when (wide /= br.wide) (changeBrowser _ { wide = wide })
    when (vp /= br.tracks.vp || wide /= br.wide) do
      changeTracks _ { vp = vp }
      fetchAround

-- | Put every list where the state says it is, then measure. For when
-- | the Library view has just been drawn: its elements are new and sit
-- | at the top, while the state remembers where each list was. A list
-- | that was owed when its connection went is asked for after that.
sync :: Flow Unit
sync = do
  br <- browser
  for_ (shownAxes br) \a -> emit (PlaceColumn a (columnOf a br).vp.top)
  emit (PlaceTracks br.tracks.vp.top)
  emit MeasureLists
  now Settle

-- | The tag browser has just come on screen. Its columns were fetched at
-- | startup, so this usually asks for nothing; a page whose fetch never
-- | happened (the library connection came up after the stamp) asks now.
-- | Either way the new elements are put where the state says they were
-- | and measured.
tagsShown :: Flow Unit
tagsShown = do
  br <- browser
  when (Array.null br.artist.values && not br.artist.pending) reload
  sync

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
loadTracks :: Flow Unit
loadTracks = do
  st <- gets _.state
  let
    f = trackFilter st.browser
    gen = st.browser.tracks.gen + 1
    -- The catalog's list when this host names a catalog that has been
    -- answering, and MPD's otherwise (Canon). The catalog's reply
    -- carries its own count, so nothing is counted beforehand.
    catalog = useCatalog st
  changeTracks \t -> t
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
  change _ { fromCatalog = catalog, tracksDue = false }
  emit (PlaceTracks 0.0)
  unless catalog (for_ f \e -> send Lib (RTrackCount gen) ("count " <> Mpd.quote e))
  fetchAround

-- | Whether the track list is asked of the catalog: this host names one
-- | and it has not just failed to answer.
useCatalog :: T.State -> Boolean
useCatalog st = isJust (st.caps >>= _.catalogPath) && not st.catalogDown

-- | What the list is of, as the catalog is asked it: the same choices
-- | the MPD filter is made of (Browse.trackFilter), a column that is
-- | not shown narrowing nothing.
wantedOf :: T.State -> Int -> Int -> Canon.Wanted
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
sortedBy :: String -> Flow Unit
sortedBy key = do
  change \st -> st
    { trackSort = case st.trackSort of
        Just s | s.key == key -> if s.desc then Nothing else Just { key, desc: true }
        _ -> Just { key, desc: false }
    }
  loadTracks

-- | `stats` came in: with no filter, the list is that many songs.
libraryCount :: Int -> Flow Unit
libraryCount n = do
  st <- gets _.state
  -- The catalog's list counts sounds, not files, and says so itself.
  when (isNothing (trackFilter st.browser) && not st.fromCatalog) $
    changeTracks _ { total = n, counted = true }

-- | Ask for the pages the viewport wants that are neither held nor
-- | already asked for (Browse.pagesToAsk). Called whenever the viewport
-- | moves and whenever a page lands, so what is asked for next is
-- | always worked out from where the list is now, not from where it was
-- | when the last request went out.
fetchAround :: Flow Unit
fetchAround = do
  br <- browser
  for_ (pagesToAsk br.tracks (trackPitch br)) askPage

-- | One page of tracks. MPD evaluates the filter and hands back the
-- | slice, and the catalog reads the rows out of the result it holds
-- | (packages/nixtune-catalog, Api), so a scroll into the middle of
-- | seventy thousand songs costs one request of two hundred rather than
-- | the lot.
askPage :: Int -> Flow Unit
askPage page = do
  st <- gets _.state
  let
    br = st.browser
    t = br.tracks
    from = pageStart page
    want = if t.counted then min trackPage (t.total - from) else trackPage
  when (want > 0 || page == 0) do
    changeTracks \u -> u { out = Array.snoc u.out page }
    let
      w = { gen: t.gen, from, want: max 1 want }
    case st.caps >>= _.catalogPath of
      -- It runs beside whatever else the click started, so the columns
      -- are not kept waiting on it.
      Just path | st.fromCatalog -> emit (AskCatalog path (wantedOf st w.from w.want) w)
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

-- | One window of the list from the catalog, or its silence.
-- |
-- | One page that does not come back is asked for again. A catalog that
-- | fails catalogTries times running is not asked again until the
-- | Library is opened or reset, and the list starts over as MPD's own,
-- | which is the list as it was before there was a catalog. Going back
-- | to MPD's list puts the list at its top, so it is not done for one
-- | slow answer. A reply for a list that has since been replaced is
-- | dropped, like MPD's.
catalogSaid :: { gen :: Int, from :: Int, want :: Int } -> Maybe Canon.Page -> Flow Unit
catalogSaid w got = do
  st <- gets _.state
  when (w.gen == st.browser.tracks.gen) case got of
    Just page -> do
      when (st.catalogMisses /= 0) (change _ { catalogMisses = 0 })
      landed w page.songs (Just page)
    Nothing ->
      if st.catalogMisses + 1 >= catalogTries then do
        change _ { catalogDown = true, catalogMisses = 0 }
        loadTracks
      else do
        change _ { catalogMisses = st.catalogMisses + 1 }
        changeTracks \u -> u { out = Array.filter (_ /= pageOf w.from) u.out }
        fetchAround

-- | How many tracks the filter matches.
trackCount :: Int -> Array String -> Flow Unit
trackCount gen block = do
  st <- gets _.state
  when (gen == st.browser.tracks.gen && not st.fromCatalog) do
    changeTracks _ { total = Mpd.parseCount block, counted = true }
    fetchAround

-- | One page of tracks from MPD. A page for a selection that has since
-- | changed answers a request nobody is asking any more.
tracks :: { gen :: Int, from :: Int, want :: Int } -> Array String -> Flow Unit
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
landed :: { gen :: Int, from :: Int, want :: Int } -> Array Mpd.Song -> Maybe Canon.Page -> Flow Unit
landed w page catalog = do
  br <- browser
  let
    t = br.tracks
  when (w.gen == t.gen) do
    let
      got = Array.length page
      reached = w.from + got
      short = got < w.want
      sheet = { page: pageOf w.from, rows: page, facts: maybe [] _.facts catalog }
    changeTracks \u ->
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
trackChosen :: Int -> Boolean -> Boolean -> Flow Unit
trackChosen row shift modKey = changeTracks \t -> t
  { picked = pickedBy t row shift modKey
  , anchor = if shift then t.anchor `orElse` Just row else Just row
  }

tracksUnpicked :: Flow Unit
tracksUnpicked = changeTracks _ { picked = Picks.none, anchor = Nothing }

-- | Pick every track the list is of, fetched or not. It is one run of
-- | rows, so it costs the same for ten tracks and for seventy thousand.
allTracksPicked :: Flow Unit
allTracksPicked = changeTracks \t -> if t.total > 0 then t { picked = Picks.everything t.total, anchor = Just 0 } else t
