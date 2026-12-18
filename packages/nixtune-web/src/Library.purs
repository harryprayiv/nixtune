-- | The Library view: the search box, the tag browser, its track list,
-- | and the folder tree. Like Page, state in and markup out, with every
-- | control naming an Action for Main to handle.
module Library
  ( libraryView
  ) where

import Prelude

import Browse
  ( Axis
  , ColRow(..)
  , Tracks
  , activeAxis
  , allPicked
  , axisLabel
  , columnOf
  , hasRail
  , awaiting
  , factAt
  , trackAt
  , isNarrowed
  , isPicked
  , isShown
  , rowAlias
  , rowLabel
  , widthOf
  , letterAt
  , lettersPresent
  , pickedCount
  , pluralOf
  , railLetters
  , rowAt
  , rowCount
  , rowHeight
  , shownAxes
  , sliceFor
  , tagOf
  , trackFilter
  , trackPitch
  , trackScope
  )
import Data.Array (elem, length, null, take, (:))
import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), joinWith, split)
import Data.Tuple (Tuple(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Mpd (Entry(..), Song)
import Mpd as Mpd
import Props as Props
import Types (Action(..), BrowseMode(..), Dest(..), Divider(..), Role(..), State, browserRef, colRef, columnsRef, headRef, tracksRef)
import Ui (classes, cls, gradeBadge, iconSized, placeMarks)
import Web.Event.Event (EventType(..))

-- | Everything above the browser is one strip, `libtop`: the search,
-- | the switches, and for the tag browser what the library is showing
-- | and what can be done with it (statusBar). On a wide screen it is one
-- | line. On a phone its controls are laid out as two lines (layout.css,
-- | THE LIBRARY'S TOP ON A PHONE), so the browser under it gets the
-- | height.
-- |
-- | The search box filters: as it is typed, every column and the track
-- | list narrow to what matches, and browsing carries on inside the
-- | result. It is applied after a pause in typing, or at once on Enter.
-- |
-- | Reset is always there, in the same place, whatever state the library
-- | is in. It empties the search and puts every column back to All and
-- | to its top, in one press. It replaces the Clear button that appeared
-- | beside the search only while there was text in it.
libraryView :: forall m. State -> Array (H.ComponentHTML Action () m)
libraryView st =
  [ HH.div [ cls "libtop lib" ]
      ( [ HH.form [ cls "search", HE.onSubmit Search ]
          [ HH.input
              [ HP.type_ HP.InputSearch
              , HP.placeholder "Filter by artist, album, title"
              , HP.value st.query
              , HE.onValueInput SetQuery
              ]
          , HH.button
              [ HP.type_ HP.ButtonButton
              , classes ([ "withicon", "reset" ] <> (if st.query /= "" || isNarrowed st.browser then [ "live" ] else []))
              , HP.title "Reset: empty the search and put every column back to All"
              , HE.onClick \_ -> ResetLibrary
              ]
              [ iconSized "sm" "reset" ]
          ]
        , modeSwitch st
        ]
          <> case st.mode of
            Tags -> [ statusBar st ]
            Folders -> []
      )
  , scanBanner st
  ]
    <> case st.mode of
      Tags -> [ statusNote st ] <> tagBrowser st
      Folders -> folderView st

-- | How the library is being looked at.
-- |
-- | Artists or Folders, then, for the tag browser, one button of three
-- | parts: genre, artist, album. Each part shows or hides its column, so
-- | the row of columns is whatever is useful at the moment: all three,
-- | albums alone, or none and the track list at full height. Genre starts
-- | hidden: this library has seven hundred and sixty five distinct genre
-- | strings, most of them spellings of each other, and it is there for
-- | when the question really is "what reggae do I have".
-- |
-- | Lossless narrows everything, columns included, to the files that
-- | keep every sample. It is one regular expression in the filter, so it
-- | is only offered on an MPD that takes them.
modeSwitch :: forall m. State -> H.ComponentHTML Action () m
modeSwitch st =
  HH.div [ cls "modeswitch" ]
    ( [ HH.div [ cls "seg" ]
          [ seg Tags "Artists"
          , seg Folders "Folders"
          ]
      ]
        <>
          ( case st.mode of
              Tags ->
                [ HH.div [ cls "seg cols", HP.title "Show or hide each column" ] (map colToggle br.order) ]
                  <>
                    ( if br.regex then
                        [ HH.button
                            [ classes ([ "mode", "withicon", "lossless" ] <> (if br.lossless then [ "on" ] else []))
                            , HP.title (if br.lossless then "Showing lossless files only. Press to show everything." else "Show lossless files only")
                            , HE.onClick \_ -> ToggleLossless
                            ]
                            [ iconSized "sm" "lossless" ]
                        ]
                      else []
                    )
              Folders -> []
          )
        <>
          [ HH.div [ cls "grow-space" ] []
          , if st.role == Host then
              HH.button
                [ classes ([ "ghost", "rescan" ] <> (if st.status.updating then [ "busy" ] else []))
                , HP.disabled st.status.updating
                , HP.title (if st.status.updating then "Scanning the library" else "Rescan the library for new and changed files")
                , HE.onClick \_ -> UpdateLibrary
                ]
                [ iconSized "sm" "scan" ]
            else HH.text ""
          ]
    )
  where
  br = st.browser
  held axis = map _.axis st.colDrag == Just axis
  seg m label =
    HH.button
      [ classes ([ "segbtn" ] <> (if st.mode == m then [ "on" ] else []))
      , HE.onClick \_ -> SetMode m
      ]
      [ HH.text label ]
  -- A press shows or hides the column. A drag along the row moves the
  -- button past its neighbours, and the columns take the same order.
  colToggle axis =
    HH.button
      ( [ classes ([ "segbtn" ] <> (if isShown axis br then [ "on" ] else []) <> (if held axis then [ "held" ] else []))
        , HP.title ((if isShown axis br then "Hide the " else "Show the ") <> pluralOf axis <> " column. Drag to reorder the columns.")
        , HE.handler (EventType "pointerdown") (GrabCol axis)
        , HE.onClick \_ -> ToggleColumn axis
        ]
          <> case st.colDrag of
            Just d | d.axis == axis -> [ HP.style ("transform:translateX(" <> show d.dx <> "px)") ]
            _ -> []
      )
      [ iconSized "sm" (tagOf axis) ]

-- | The folder tree, which is what MPD indexes.
folderView :: forall m. State -> Array (H.ComponentHTML Action () m)
folderView st =
  [ HH.div [ cls "crumbs" ] (crumb "" "Library" : Array.mapWithIndex part parts)
  , if st.path == "" then HH.text ""
    else HH.div [ cls "row-actions" ]
      ( [ HH.button [ HE.onClick \_ -> AddPath st.path ] [ HH.text "Add all" ] ]
          <>
            ( if st.role == Host then
                [ HH.button [ cls "primary", HE.onClick \_ -> PlayPath st.path ] [ HH.text "Play all" ] ]
              else []
            )
      )
  , if null st.entries then HH.p [ cls "empty" ] [ HH.text emptyText ]
    else HH.ul [ cls "list" ] (map entryRow st.entries)
  ]
  where
  parts = if st.path == "" then [] else split (Pattern "/") st.path
  part i name = crumb (joinWith "/" (take (i + 1) parts)) name
  crumb target label =
    HH.button [ cls "crumb", HE.onClick \_ -> Browse target ] [ HH.text label ]
  emptyText =
    if st.status.updating then "Nothing here yet. The library is still being scanned."
    else "Nothing here. If the library is empty, the NAS may not be mounted yet."

entryRow :: forall m. Entry -> H.ComponentHTML Action () m
entryRow = case _ of
  Dir d ->
    HH.li [ cls "dir" ]
      [ HH.button [ cls "grow", HE.onClick \_ -> Browse d ]
          [ HH.span [ cls "rowicon" ] [ iconSized "sm" "folder" ], HH.text (Mpd.basename d) ]
      , HH.button [ cls "ghost icon-btn", HP.title "Add this folder", HE.onClick \_ -> AddPath d ] [ iconSized "sm" "plus" ]
      ]
  -- A playlist file found in the library: written by some other program
  -- years ago, naming paths that were true for that program. MPD indexes
  -- them because the m3u plugin is on for nixtune's own playlists (see
  -- database.nix), and the page leaves them out. The playlists worth
  -- loading are the saved ones, on the Queue view.
  Playlist _ -> HH.text ""
  File s -> songRow s

-- | One track in a folder listing.
-- |
-- | Both roles get the same thing: a plus, which appends. There is no
-- | play button on a track row for either of them. This list is the
-- | quickest way to build up a queue, and a control that throws away
-- | what has been built so far does not belong in it. The row itself
-- | appends too, so the whole width is the target.
songRow :: forall m. Song -> H.ComponentHTML Action () m
songRow s =
  HH.li [ cls "song" ]
    [ HH.button [ cls "grow", HP.title "Add to the queue", HE.onClick \_ -> AddPath s.file ]
        [ HH.div [ cls "title" ] [ HH.text (Mpd.songTitle s) ]
        , HH.div [ cls "line" ] [ HH.text (Mpd.songLine s) ]
        ]
    , gradeBadge s
    , HH.span [ cls "time" ] [ HH.text (if s.duration > 0.0 then Mpd.clock s.duration else "") ]
    , HH.button
        [ cls "ghost icon-btn"
        , HP.title "Add to the queue"
        , HE.onClick \_ -> AddPath s.file
        ]
        [ iconSized "sm" "plus" ]
    ]

-- | The tag browser: a chain of columns, each one narrowed by the
-- | selection to its left, with the tracks they narrow to underneath.
-- | One flex column so the columns and the list below them divide the
-- | height that is actually there, rather than each stopping at a figure
-- | picked in advance.
-- |
-- | THE DIVIDERS. Between two columns that sit side by side there is a
-- | divider to drag, and under the columns another. Dragging one moves
-- | space between the two things it separates and leaves everything else
-- | as it was (Browse.shiftWidths, Arranging.dividerDragged). The sizes are flex
-- | weights set inline from the state, so the stylesheet still decides
-- | what a narrow screen does: stacked, the weights of columns that are
-- | not drawn count for nothing.
-- |
-- | The columns are KEYED by axis, and the dividers by the column to
-- | their left. Without keys the renderer patches children by position,
-- | so showing the genre column turns the element that was the artist
-- | column into the genre column, and the renderer never re-registers a
-- | ref whose label changed on a patched element. Every scroll aimed at
-- | the artist column then lands on the genre column.
tagBrowser :: forall m. State -> Array (H.ComponentHTML Action () m)
tagBrowser st =
  [ HH.div [ cls "browser", HP.ref browserRef ]
      ( [ tagCrumbs st ]
          <>
            ( if null axes then []
              else
                [ HK.div
                    [ cls "columns"
                    , HP.ref columnsRef
                    -- --fit is the height the longest column's rows come
                    -- to, and the stylesheet stops the columns there:
                    -- columns of three values are three rows tall and
                    -- the track list has the rest.
                    , HP.style ("flex-grow:" <> show (br.split * 100.0) <> ";--fit:" <> show fit <> "px")
                    ]
                    (Array.concat (Array.mapWithIndex column axes))
                , HH.div
                    [ classes ([ "divider", "across" ] <> (if dragging then [ "held" ] else []))
                    , HP.title "Drag to give the columns or the track list more height"
                    , HE.handler (EventType "pointerdown") (GrabDivider UnderColumns)
                    ]
                    []
                ]
            )
          <> trackList st
      )
  ]
  where
  br = st.browser
  axes = shownAxes br
  dragging = isJust st.resize
  fit = 34.0 + rowHeight * toNumber (1 + Array.foldl max (length (columnOf (activeAxis br) br).values) (map (\a -> length (columnOf a br).values) axes))
  column i a =
    ( case Array.index axes (i - 1) of
        Just left ->
          [ Tuple ("divider-" <> tagOf left)
              ( HH.div
                  [ classes ([ "divider", "upright" ] <> (if dragging then [ "held" ] else []))
                  , HP.title "Drag to resize the columns"
                  , HE.handler (EventType "pointerdown") (GrabDivider (BetweenColumns left a))
                  ]
                  []
              )
          ]
        Nothing -> []
    )
      <> [ Tuple (tagOf a) (tagColumn st a) ]

-- | The choices already made, as chips that clear them. Drawn only when
-- | the columns are stacked, because side by side each column shows its
-- | own selection and this would say it twice.
tagCrumbs :: forall m. State -> H.ComponentHTML Action () m
tagCrumbs st =
  if null chips then HH.text ""
  else HH.div [ cls "tagcrumbs" ] chips
  where
  chips = Array.mapMaybe chip (shownAxes st.browser)
  chip axis = case (columnOf axis st.browser).selected of
    [] -> Nothing
    [ v ] -> Just (button axis v)
    vs -> Just (button axis (show (length vs) <> " " <> pluralOf axis))
  button axis label =
    HH.button
      [ cls "crumb"
      , HP.title ("Back to all " <> pluralOf axis)
      , HE.onClick \_ -> ClearColumn axis
      ]
      [ HH.text ("‹ " <> label) ]

-- | One column: its name and count in the head, the All row and the
-- | values in a scroller, and a letter rail beside a long list.
tagColumn :: forall m. State -> Axis -> H.ComponentHTML Action () m
tagColumn st axis =
  HH.div
    [ classes ([ "col" ] <> (if activeAxis br == axis then [ "cur" ] else []))
    , HP.style ("flex-grow:" <> show (widthOf axis br.widths))
    ]
    [ HH.div [ cls "colhead" ]
        [ HH.span [ cls "colname" ] [ HH.text (axisLabel axis) ]
        , if col.pending && not (null col.values) then HH.span [ cls "spin" ] [] else HH.text ""
        , HH.span [ cls "count" ] [ HH.text countText ]
        -- The column's own clear, at the top of its scrollbar. With a
        -- selection it puts the column back to All. With none and a
        -- list still on its way it drops that request and asks again on
        -- a clean connection (Browsing.columnCleared), so it never leaves a
        -- person waiting on something they have given up on.
        , HH.button
            [ classes ([ "colclear" ] <> (if null col.selected && not col.pending then [ "idle" ] else []))
            , HP.title ("Clear the " <> pluralOf axis <> " column")
            , HE.onClick \_ -> ClearColumn axis
            ]
            [ iconSized "sm" "x" ]
        ]
    , HH.div [ cls "colbody" ]
        [ HH.ul
            [ cls "vals"
            , HP.ref (colRef axis)
            -- The row height the slice arithmetic uses, handed to the
            -- stylesheet, so a row is drawn exactly as tall as it is
            -- counted.
            , HP.style (rowVar rowHeight)
            -- Every scroll says where the column is now; Tags turns
            -- that into the slice below and nothing else happens
            -- unless the slice actually moved.
            , HE.handler (EventType "scroll") (Scrolled axis)
            ]
            body
        , if hasRail col then rail else HH.text ""
        ]
    ]
  where
  br = st.browser
  col = columnOf axis br
  total = rowCount col
  -- The slice that is on screen. The whole column is still there as far
  -- as the scrollbar and the scroll position are concerned: the rows
  -- that are not drawn are stood in for by two blank rows of exactly
  -- their height, one above and one below. Both are always present,
  -- even at zero height, so every row keeps its place among the
  -- element's children from one render to the next.
  slice = sliceFor col.vp rowHeight total
  rows = if slice.count <= 0 then [] else Array.mapMaybe (rowAt col) (Array.range slice.first (slice.first + slice.count - 1))
  spacer n =
    HH.li [ cls "spacer", HP.style ("height:" <> show (toNumber (max 0 n) * rowHeight) <> "px") ] []

  -- The count says how many of how many once some are picked, because
  -- the number that matters then is the size of the selection.
  countText = case length col.selected of
    0 -> show (length col.values)
    n -> show n <> " of " <> show (length col.values)
  body
    | null col.values && col.pending = [ HH.li [ cls "val empty" ] [ HH.span [ cls "spin" ] [], HH.text " Loading" ] ]
    | null col.values = [ HH.li [ cls "val empty" ] [ HH.text "Nothing here" ] ]
    | otherwise = [ spacer slice.first ] <> map row rows <> [ spacer (total - slice.first - length rows) ]
  -- The All row is selected exactly when nothing else is, which is what
  -- the iTunes browser shows and the reason the column is never without
  -- a highlighted row.
  row AllRow =
    HH.li [ classes ([ "val", "all" ] <> (if null col.selected then [ "on" ] else [])) ]
      [ HH.button
          [ cls "grow"
          , HP.title ("Every " <> axisLabel axis)
          , HE.onClick \_ -> ClearColumn axis
          ]
          [ HH.text ("All (" <> show (length col.values) <> " " <> pluralOf axis <> ")") ]
      ]
  row (ValueRow v) =
    HH.li [ classes ([ "val" ] <> (if elem v.display col.selected then [ "on" ] else [])) ]
      [ HH.button
          [ cls "grow"
          -- A row is one line of a fixed height, which is what the slice
          -- arithmetic above depends on, so a long name is cut and kept
          -- here in full.
          , HP.title (v.display <> (if rowLabel axis v /= v.display then " (filed as " <> rowLabel axis v <> ")" else "") <> maybe "" (\y -> " (" <> show y <> ")") v.year)
          -- Shift extends from the anchor, the platform's modifier adds
          -- or removes one row, a plain click replaces the selection.
          , HE.onClick (Choose axis v.display)
          ]
          ( case v.year of
              Just y | col.byYear -> [ HH.span [ cls "year" ] [ HH.text (show y) ], HH.text (" " <> v.display) ]
              -- An artist is shown by the name the column is ordered
              -- by, with the name as tagged beside it when that is in
              -- another script (Browse.rowLabel, Browse.rowAlias).
              _ -> [ HH.text (rowLabel axis v) ]
                <> maybe [] (\a -> [ HH.span [ cls "alias" ] [ HH.text a ] ]) (rowAlias axis v)
          )
      ]
  -- The letter the column is sitting on, which is the one the rail
  -- marks. It follows the scroll rather than being a thing you set.
  atLetter = letterAt shownLetters col
  present = lettersPresent shownLetters col
  -- As many letters as the column's measured height has room for, and
  -- their count handed to the stylesheet so the type is sized to share
  -- the height between exactly those.
  shownLetters = railLetters col
  rail =
    HH.div [ cls "rail", HP.style ("--letters:" <> show (length shownLetters)) ]
      (map letterButton shownLetters)
  letterButton l =
    HH.button
      [ classes (if atLetter == Just l then [ "on" ] else [])
      , HP.disabled (not (elem l present))
      , HP.title ("Scroll to " <> l)
      -- The rail scrolls the column. Nothing is filtered and nothing is
      -- hidden: the whole list is there to scroll through, and this is
      -- the shortcut for not doing that over ten thousand names.
      , HE.onClick \_ -> JumpTo axis l
      ]
      [ HH.text l ]

-- | One track in the tag browser's list, where a row is a thing to pick
-- | as well as a thing to queue.
-- |
-- | Where the list is wide enough it is a table: one line a track, and
-- | a column for each property that is switched on (Props), in the
-- | order they were put in, under a row of headings. The number, the
-- | title, the file badge and the length are properties like the rest.
-- | Where it is not wide enough the row is two lines, as it always was:
-- | the number, the title over the artist and album, the badge and the
-- | length, and no choice of columns.
-- | Every cell comes from the file's tags and is blank when the tag is
-- | missing.
-- |
-- | The body of the row selects: plain picks it alone, the platform's
-- | modifier adds or removes it, shift takes the run from the last row
-- | picked, whether or not the rows in between have been scrolled past.
-- | The plus at the end sends that one track wherever adds are
-- | going, so the quickest path is unchanged and the slower path of
-- | gathering a few tracks and adding them together exists beside it.
trackRow :: forall m. State -> Tracks -> Int -> Song -> H.ComponentHTML Action () m
trackRow st t row s =
  HH.li [ classes ([ "song" ] <> (if on then [ "picked" ] else [])) ]
    ( if st.browser.wide then [ body (gridOf st) (map cell (Props.shown st.props)), plus ]
      else
        [ HH.span [ cls "num" ] [ HH.text (maybe "" show s.track) ]
        , body ""
            [ HH.span [ cls "c-title" ] (placeMarks fact <> [ HH.text (Mpd.songTitle s) ] <> unidentified)
            , HH.span [ cls "c-line" ] [ HH.text (Mpd.songLine s) ]
            ]
        , HH.span [ cls "c-fmt" ] [ gradeBadge s ]
        , HH.span [ cls "time" ] [ HH.text (if s.duration > 0.0 then Mpd.clock s.duration else "") ]
        , plus
        ]
    )
  where
  on = isPicked t row
  -- One button holds every cell, so the whole width of the row selects.
  body style inner =
    HH.button
      [ cls "grow cells"
      , HP.title "Click to select, ctrl or cmd click to add to the selection, shift click for a run, ctrl or cmd A for all"
      , HP.style style
      , HE.onClick (ChooseTrack row)
      ]
      inner
  plus =
    HH.button
      [ cls "ghost icon-btn"
      , HP.title ("Add this track to " <> destWords st)
      , HP.style (if st.browser.wide then "flex:none;width:2.1rem" else "")
      , HE.onClick \_ -> AddPath s.file
      ]
      [ iconSized "sm" "plus" ]
  cell p = HH.span [ cls (cellClass p), HP.style (cellStyle p) ] case p.key of
    "title" -> placeMarks fact <> [ HH.text (Mpd.songTitle s) ] <> unidentified
    "format" -> [ gradeBadge s ]
    _ -> [ HH.text (Props.cell p s fact) ]
  -- What the catalog knows of this row, while the list is the
  -- catalog's (Types.State.facts).
  fact = if st.fromCatalog then factAt t row else Nothing
  -- A small dot after the title of a file with no MusicBrainz recording
  -- id: Kissaten mode places such a file by its tags.
  unidentified = case fact of
    Just f | not f.identified ->
      [ HH.span
          [ HP.title "This file has no MusicBrainz recording id"
          , HP.style "display:inline-block;width:.36rem;height:.36rem;border-radius:50%;margin-left:.45rem;vertical-align:middle;background:currentColor;opacity:.45"
          ]
          []
      ]
    _ -> []

-- | The class a property's cell takes. The stylesheet already has one
-- | each for the number, the title, the badge and the length, one for a
-- | name and one for a figure.
cellClass :: Props.Prop -> String
cellClass p = case p.key of
  "num" -> "num"
  "title" -> "c-title"
  "format" -> "c-fmt"
  "time" -> "time"
  _ -> if p.figures then "c-year" else "c-album"

-- | A cell's own style in the table. The stylesheet gives the number,
-- | the badge and the length fixed widths for the row they used to
-- | stand in; here the grid's track is the width, so those are undone.
-- | Half a rem of padding each side keeps words apart and is where a
-- | heading's resize handle sits.
cellStyle :: Props.Prop -> String
cellStyle p =
  "display:block;width:auto;min-width:0;padding:0 .5rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis"
    <> (if Array.elem p.key [ "num", "time", "format" ] then ";text-align:right" else ";text-align:left")

-- | The grid a row's cells and the headings are laid out on. The row
-- | and the heading row are given the same padding here, so a column
-- | is in the same place in both.
gridOf :: State -> String
gridOf st = "column-gap:0;padding-left:.3rem;padding-right:.3rem;grid-template-columns:" <> Props.gridColumns st.propWidths (Props.shown st.props)

-- | The headings over the table. Same cells, same widths, as a row.
-- |
-- | While the list is the catalog's, a heading is a button: a click
-- | sorts the whole result by it, a second turns the order round, and a
-- | third goes back to the library's own order (Browsing.sortedBy). The
-- | heading in force carries an arrow. While the list is MPD's own
-- | nothing sorts, because MPD cannot.
-- |
-- | An edge of every heading but one is a handle: dragged, it sizes
-- | that column (Arranging.propGrabbed). The one without is the column that
-- | stretches (Props.stretch). A column before it has its handle on the
-- | right and a column after it on the left, so the edge stays under
-- | the pointer.
-- |
-- | At the end of the row is the column settings: every property the
-- | table can show (Props), each with a box to show it, and for the
-- | shown ones two arrows that move it earlier or later in the row. All
-- | of it is kept in the browser.
trackHead :: forall m. State -> H.ComponentHTML Action () m
trackHead st =
  HH.div [ cls "trackcols", HP.style "position:relative" ]
    ( [ HH.div [ cls "grow cells", HP.ref headRef, HP.style (gridOf st) ] (Array.mapWithIndex heading shown)
      , HH.button
          [ classes ([ "ghost", "icon-btn" ] <> (if st.propsOpen then [ "on" ] else []))
          , HP.title "Choose which columns the list shows, and their order"
          , HP.style "flex:none;width:2.1rem;padding:0;display:flex;align-items:center;justify-content:center"
          , HE.onClick \_ -> ToggleProps
          ]
          [ iconSized "sm" "sliders" ]
      ]
        <> (if st.propsOpen then [ settings ] else [])
    )
  where
  shown = Props.shown st.props
  flexAt = Props.stretch shown >>= \k -> Array.findIndex (\p -> p.key == k) shown
  heading i p =
    HH.span
      ( [ cls (cellClass p), HP.style ("position:relative;" <> cellStyle p <> (if st.fromCatalog then ";cursor:pointer" else "")) ]
          <> (if st.fromCatalog then [ HP.title ("Sort by " <> p.label), HE.onClick \_ -> SortBy p.sort ] else [])
      )
      ( [ HH.text p.label ]
          <>
            ( case st.trackSort of
                Just o | st.fromCatalog && o.key == p.sort -> [ iconSized "sm" (if o.desc then "down" else "up") ]
                _ -> []
            )
          <> case flexAt of
            Just f | i < f -> [ handle p "right" ]
            Just f | i > f -> [ handle p "left" ]
            _ -> []
      )
  -- The handle is the padding at one edge of its heading, with a line
  -- down that edge.
  handle p side =
    HH.span
      [ HP.title ("Drag to resize the " <> p.label <> " column")
      , HP.style
          ( "position:absolute;" <> side <> ":0;top:-.3rem;bottom:-.3rem;width:.5rem;cursor:col-resize;touch-action:none;border-" <> side <> ":1px solid "
              <> (if map _.key st.propDrag == Just p.key then "currentColor" else "var(--line)")
          )
      , HE.handler (EventType "pointerdown") (GrabProp p.key)
      ]
      []
  settings =
    HH.div
      [ HP.style "position:absolute;right:.25rem;top:100%;z-index:30;display:flex;flex-direction:column;gap:.15rem;padding:.6rem .7rem;border-radius:10px;border:1px solid var(--line);background:var(--tui-face, var(--panel));box-shadow:0 10px 30px rgb(0 0 0 / .35);text-transform:none;letter-spacing:0;font-size:.82rem;color:var(--tui-ink, inherit)" ]
      ( map option (Props.listed st.props)
          <>
            [ HH.button
                [ cls "ghost"
                , HP.disabled (null st.propWidths)
                , HP.title "Forget the widths the columns were dragged to"
                , HP.style "margin-top:.4rem;font-size:.78rem"
                , HE.onClick \_ -> ResetPropWidths
                ]
                [ HH.text "Reset widths" ]
            ]
      )
  option p =
    HH.div [ HP.style "display:flex;align-items:center;gap:.5rem;white-space:nowrap" ]
      ( [ HH.label [ HP.style "display:flex;align-items:center;gap:.4rem;cursor:pointer;flex:1" ]
            [ HH.input
                [ HP.type_ HP.InputCheckbox
                , HP.checked (elem p.key st.props)
                , HE.onChecked \_ -> ToggleProp p.key
                ]
            , HH.text p.label
            ]
        ]
          <>
            ( if elem p.key st.props then
                [ mover p (-1) "up" "earlier" (Array.head st.props == Just p.key)
                , mover p 1 "down" "later" (Array.last st.props == Just p.key)
                ]
              else []
            )
      )
  mover p by icon word atEnd =
    HH.button
      [ cls "ghost"
      , HP.disabled atEnd
      , HP.title ("Move " <> p.label <> " " <> word)
      , HP.style "padding:.1rem .3rem;min-width:0;display:flex;align-items:center"
      , HE.onClick \_ -> MoveProp p.key by
      ]
      [ iconSized "sm" icon ]

-- | Where adds are going, in words.
destWords :: State -> String
destWords st = case st.dest of
  ToPlaylist n | st.role == Host -> "the playlist " <> n
  _ -> "the queue"

-- | The last thing an add reported, under the strip. Always an element
-- | here, empty and not drawn when there is nothing to say. If it came
-- | and went, the browser after it would change position among its
-- | siblings, the renderer would build a new browser, and the new track
-- | list would sit at its top while the state still said where the old
-- | one was scrolled to: the first add after scrolling left the list
-- | showing blank space.
statusNote :: forall m. State -> H.ComponentHTML Action () m
statusNote st =
  HH.p
    ([ cls "note libnote" ] <> (if isJust st.libNote then [] else [ HP.style "display:none" ]))
    [ HH.text (fromMaybe "" st.libNote) ]

-- | What the library is showing and what can be done with it, in the
-- | strip above the columns: the filter in words, how many songs it
-- | comes to, whether Kissaten mode is shaping adds, where adds go, and
-- | the two buttons that add or play the lot. It stays in the same
-- | place whatever is chosen below it.
statusBar :: forall m. State -> H.ComponentHTML Action () m
statusBar st =
  HH.div [ cls "row-actions trackhead status" ]
      ( [ HH.span [ cls "crumb-static", HP.title (trackScope br) ] [ HH.text (trackScope br) ]
        , -- The last word is not drawn on a phone, where the strip is
          -- two short lines (layout.css).
          HH.span [ cls "count" ]
            ( if picked > 0 && allPicked t then [ HH.text ("All " <> show total), HH.span [ cls "said" ] [ HH.text " selected" ] ]
              else if picked > 0 then [ HH.text (show picked <> " of " <> show total), HH.span [ cls "said" ] [ HH.text " selected" ] ]
              else [ HH.text (show total <> " songs") ]
            )
        , HH.div [ cls "grow-space" ] []
        ]
          <> (if st.albumMode then [ HH.span [ cls "savedchip albumchip", HP.title "Kissaten mode is on (the disc in the bar below): adds go in as whole albums, each track once, its best copy, in playing order" ] [ iconSized "sm" "album" ] ] else [])
          <> pickAll
          <> destSelect
          <> bulk
      )
  where
  br = st.browser
  t = br.tracks
  total = t.total
  toQueue = case st.dest of
    ToPlaylist _ | st.role == Host -> false
    _ -> true

  destSelect =
    if st.role /= Host then []
    else
      [ HH.label [ classes ([ "dest" ] <> (if toQueue then [] else [ "pl" ])) ]
          [ HH.select [ HP.title "Where adds go", HE.onValueChange SetDest ]
              ( [ HH.option [ HP.value "", HP.selected toQueue ] [ HH.text "Queue" ] ]
                  <> map (\n -> HH.option [ HP.value n, HP.selected (st.dest == ToPlaylist n) ] [ HH.text ("Playlist: " <> n) ]) names
              )
          ]
      ]
  -- The saved playlists, and the chosen one even if it has just been
  -- deleted from another page, so the select never shows a choice other
  -- than the one in force.
  names = case st.dest of
    ToPlaylist n | not (elem n saved) -> Array.snoc saved n
    _ -> saved
  saved = map _.name st.saved

  -- Select all picks every track the list is of, however few of them
  -- have been fetched (Picks). It is not offered once they all are.
  pickAll =
    if total == 0 || allPicked t then []
    else
      [ HH.button
          [ cls "ghost"
          , HP.title ("Select all " <> show total <> " (ctrl or cmd A in the list)")
          , HE.onClick \_ -> PickAllTracks
          ]
          [ iconSized "sm" "check" ]
      ]

  -- With rows picked the buttons act on exactly those, fetched or not
  -- (Sending.sendPressed). With none they act on the whole filter, so
  -- adding four artists does not stop at two hundred tracks. With
  -- nothing picked and no filter they would mean "the entire library",
  -- which nobody wants by accident, so they are not offered at all:
  -- select all first.
  picked = pickedCount t
  bulk
    | picked > 0 =
        [ HH.button [ cls "ghost", HP.title "Clear the selection", HE.onClick \_ -> ClearTracks ] [ iconSized "sm" "x" ]
        , HH.button [ cls "glyph", HP.disabled st.albumBusy, HP.title ("Add the " <> show picked <> " selected"), HE.onClick \_ -> AddFilter ] [ iconSized "sm" "plus" ]
        ]
          <> play ("Replace the queue with the " <> show picked <> " selected and play")
    | total == 0 || not (isJust (trackFilter br)) = []
    | otherwise =
        [ HH.button [ cls "glyph", HP.disabled st.albumBusy, HP.title "Add all of these", HE.onClick \_ -> AddFilter ] [ iconSized "sm" "plus" ] ]
          <> play "Replace the queue with these and play"
  play label =
    if st.role == Host && toQueue then
      [ HH.button [ cls "primary glyph", HP.disabled st.albumBusy, HP.title label, HE.onClick \_ -> PlayFilter ] [ iconSized "sm" "play" ] ]
    else []

-- | The tracks the columns and the search narrow to. With nothing chosen
-- | that is the whole library, so this is a filter and never a gate: the
-- | list is always there and each choice only makes it smaller.
-- |
-- | Only the pages that have been scrolled to are held, and only the
-- | rows in view are drawn, so seventy thousand songs cost one request
-- | of two hundred and a screenful of elements.
-- |
-- | ADD TO. The host chooses where adds from this list go: the queue, or
-- | straight onto the end of a saved playlist. That is how a playlist is
-- | built without first filling the queue with it and then copying the
-- | queue across. Play is offered only for the queue, since a playlist
-- | is not a thing that plays until it is loaded.
trackList :: forall m. State -> Array (H.ComponentHTML Action () m)
trackList st =
  -- The headings are always an element here, empty and not drawn when
  -- the list is not a table. If they came and went, the list after
  -- them would change position among its siblings, the renderer would
  -- build a new list and drop the old one, and dropping the old one
  -- takes the list's ref with it: nothing could measure the list again
  -- and it would stay in whichever layout it had.
  [ if br.wide then trackHead st else HH.div [ cls "trackcols off" ] [] ]
    <>
      [ HH.ul
          [ classes ([ "list", "tracks" ] <> (if br.wide then [ "table" ] else []))
          , HP.ref tracksRef
          , HP.style (rowVar pitch <> ";flex-grow:" <> show ((1.0 - br.split) * 100.0))
          , HE.handler (EventType "scroll") ScrolledTracks
          -- The rows are buttons, so a click in the list puts the focus
          -- inside it and the keys pressed after that arrive here.
          , HE.onKeyDown TrackKey
          ]
          body
      ]
  where
  br = st.browser
  t = br.tracks
  total = t.total
  pitch = trackPitch br
  -- The window of rows to draw, in the whole result's numbering. A
  -- row whose page is held is drawn; a run of rows whose pages are not
  -- is one blank block of exactly their height, so a scrollbar dragged
  -- ahead of the fetch shows empty space of the right size and never
  -- the wrong rows, and every drawn row is where its number puts it.
  slice = sliceFor t.vp pitch total
  spacer n =
    HH.li [ cls "spacer", HP.style ("height:" <> show (toNumber (max 0 n) * pitch) <> "px") ] []
  -- The drawn window as runs: tracks, or a count of rows not held.
  drawnRows = Array.foldl step { done: [], gap: 0 } (Array.range slice.first (slice.first + slice.count - 1))
  step acc row = case trackAt t row of
    Just s -> { done: acc.done <> (if acc.gap > 0 then [ spacer acc.gap ] else []) <> [ trackRow st t row s ], gap: 0 }
    Nothing -> acc { gap = acc.gap + 1 }
  window =
    if slice.count <= 0 then []
    else drawnRows.done <> (if drawnRows.gap > 0 then [ spacer drawnRows.gap ] else [])

  body
    | total == 0 && awaiting t =
        [ HH.li [ cls "val empty" ] [ HH.span [ cls "spin" ] [], HH.text " Loading" ] ]
    | total == 0 =
        [ HH.li [ cls "val empty" ] [ HH.text emptyText ] ]
    | otherwise =
        [ spacer slice.first ]
          <> window
          -- The gap below stands in for everything past the window, so
          -- the scrollbar is the real length of the result from the
          -- start.
          <> [ spacer (total - slice.first - max 0 slice.count) ]
  emptyText =
    if st.status.updating then "Nothing yet. The library is still being scanned."
    else if br.lossless && br.regex then "Nothing matches with Lossless on."
    else "Nothing matches."

-- | A list's row height as the CSS custom property its rows are sized
-- | by. The constants live in Browse, where the slice arithmetic reads
-- | them; index.html only ever says var(--row).
rowVar :: Number -> String
rowVar h = "--row:" <> show h <> "px"

-- | What the library is doing, said plainly above the listing.
scanBanner :: forall w i. State -> HH.HTML w i
scanBanner st =
  if st.status.updating then
    HH.div [ cls "scan" ]
      [ HH.span [ cls "spin" ] []
      , HH.span_ [ HH.text ("Scanning the library: " <> show st.songs <> " songs so far. Everything already read is browsable below; the counts refresh every ten seconds.") ]
      ]
  else if st.songs == 0 then
    HH.div [ cls "scan idle" ]
      [ HH.span_ [ HH.text ("The library has not been scanned. The first scan starts two minutes after boot; if the NAS was down then, the host can start it with Rescan.") ]
      ]
  else HH.text ""