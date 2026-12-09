-- | The player's page, in two roles from one bundle.
-- |
-- | Three websockets to MPD, each bridged by websocat to the MPD port,
-- | where nixtune-deck's Conductor stands in front of MPD on a host with
-- | a sound output. One carries commands and their replies, in order, so the page
-- | keeps a queue of what it asked and reads each reply against the head
-- | of that queue. One sits in MPD's `idle` command and is told what
-- | changed; the page then asks the first connection for the new status.
-- | One is the library's own, so a browse is never behind a queue fetch.
-- | Nothing is polled.
-- |
-- | A fourth websocket goes to nixtune-deck on the player, when the host
-- | has a sound output. The level and every command that changes what is
-- | audible (a skip, a pause, a seek, a new queue) go there and not to
-- | MPD: the deck crossfades into the new sound in equal power, or fades
-- | to silence for a pause, and it holds Kissaten mode, its crossfade and
-- | its glide for every page (Flow.soft, nix/module/volume.nix). It also
-- | says what the room hears, sound by sound (Types.Voice), which is what
-- | draws the queue's playheads and times the player's change of track.
-- |
-- | What the page may show is read once from capabilities.json, which Nix
-- | wrote when the host was built. The ROLE is read from the path the page
-- | was opened at: capabilities.hostPath opens the host page (everything,
-- | plus the QR code); any other path opens the guest page, which shows
-- | now playing and lets a guest browse the library and append to the
-- | queue, and nothing else. The limit is the page's: both roles reach the
-- | same websocket, and there is no component on the player that knows
-- | which page a socket belongs to.
-- |
-- | A guest is named by a nickname this page generates on first visit and
-- | keeps in the browser's localStorage. When a guest appends a track the
-- | page also sets an MPD sticker on it, nixtune.added_by, which the host
-- | page reads back beside each queue entry.
-- |
-- | This module is the component: the state machine and the protocol. The
-- | rest is beside it.
-- |
-- |   Types.purs    the state, the actions, the constants
-- |   Browse.purs   the tag browser as data, and its arithmetic
-- |   Net.purs      the sockets and the requests
-- |   Core.purs     what the page does, as a function of a message and
-- |                 the state: Flow (what a rule is written with), Heard
-- |                 (what the player and deck say), Deeds (what the
-- |                 listener does). This module carries its steps out.
-- |   Reorder.purs  dragging a queue row
-- |   Art.purs      cover images from the library
-- |   Nick.purs     the role and the guest nickname
-- |   Cache.purs    the library index, kept between visits
-- |   Page.purs     everything drawn but the Library view
-- |   Library.purs  the Library view: search, tag browser, folders
-- |   Filter.purs   MPD filter expressions and their escaping
-- |   Youtube.purs  queueing a track from a YouTube link
-- |   Playlists.purs      saved playlists: what can be told of them
-- |   PlaylistView.purs   saved playlists: the Queue view's panes
-- |   Player.purs   the bar under every host view: what is playing, the
-- |                 transport, the switches, the level
-- |   Led.purs      the player's LED display and its change of track
-- |   Glides.purs   how the level moves in Kissaten mode, as drawn
-- |   Album.purs    album mode: one copy of each track, in playing order
-- |   Canon.purs    the catalog: which release a file is from, and the
-- |                 track list asked of it
-- |   Props.purs    the track table's columns
-- |   Rows.purs     ticked rows of the queue or a playlist, as arithmetic
-- |   RowOps.purs   ticked rows, performed: remove, move as a block
-- |   RowView.purs  what those rows share: tick box, marks, the bulk bar
-- |   Marks.purs    each playlist's colour, rule and files
-- |   Lock.purs     the lock on what is playing
-- |   Rule.purs     a smart playlist's rule, as data
-- |   SmartView.purs      the smart playlist builder
-- |   Rooms.purs          multiroom: the coordinators' sockets and requests
-- |   RoomsView.purs      multiroom: the Rooms view
-- |   Wheel.purs    the Camelot wheel as arithmetic: keys, how two
-- |                 keys sit against each other, patterns of keys
-- |   WheelView.purs      the wheel as drawn, and a key's chip
-- |   Facts.purs    what the catalog knows of the queue's tracks
-- |   NowView.purs  everything known about what is playing, beside
-- |                 the queue
-- |   Layout.purs   the library's layout, kept between visits
-- |   Ui.purs       class attributes, glyphs, the format badge
-- |   Mpd.purs      the protocol's text, parsed
-- |   Caps.purs     capabilities.json
module Main (main) where

import Prelude

import Browse (Browser, axisOrder, emptyBrowser, minShare, shiftWidths, shownAxes)
import Cache as Cache
import Canon as Canon
import Caps as Caps
import Data.Array (elem, filter, length, snoc, uncons)
import Data.Array as Array
import Control.Monad.Except (runExcept)
import Data.Either (Either(..), hush)
import Foreign (readString)
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (trim)
import Data.String as String
import Data.Traversable (sequence, traverse)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Effect.Timer (setInterval)
import Halogen as H
import Halogen.Aff as HA
import Halogen.Query.Event as HQE
import Halogen.Subscription as HS
import Halogen.VDom.Driver (runUI)
import Mpd as Mpd
import Core as Core
import Near as Near
import Layout as Layout
import Lock as Lock
import Net (connect, connectDeck, connectYoutube, deckSend, linkOf, liveLink, modifyLink, pushLine, reopen, send, sendList, setLink, socketUrl, takeBlock, takeLines)
import Nick (nicknameFor, roleFromPath)
import Page (render)
import Reorder (dragTarget, edgePull, rowMiddles, rowRef)
import Rooms as Rooms
import RowOps as RowOps
import Types
  ( Action(..)
  , Conn(..)
  , Divider(..)
  , M
  , QueuePane(..)
  , Req(..)
  , Role(..)
  , View(..)
  , browserRef
  , colSwapPx
  , columnsRef
  , headRef
  , keepaliveMs
  , colRef
  , pageRef
  , tracksRef
  , propFloor
  , idleCommand
  , initial
  , isQuiet
  , stretchFloor
  )
import Props as Props
import Web.DOM.Element as Element
import Web.DOM.HTMLCollection as HTMLCollection
import Web.DOM.ParentNode as ParentNode
import Web.Event.Event (EventType(..), preventDefault, target)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window (document, innerHeight)
import Web.HTML.Window as Window
import Web.HTML.Location as Location
import Web.Socket.Event.EventTypes as WSE
import Web.Socket.Event.MessageEvent as ME
import Web.Socket.WebSocket as WS
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent as MouseEvent

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  void (runUI component unit body)

component :: forall q i o m. MonadAff m => H.Component q i o m
component =
  H.mkComponent
    { initialState: const initial
    , render
    , eval: H.mkEval H.defaultEval { handleAction = handle, initialize = Just Init }
    }

-- | Every action comes through here. With the lock on, the ones that
-- | would change what is playing go no further (Lock).
handle :: forall o m. MonadAff m => Action -> M o m Unit
handle action = do
  st <- H.get
  unless (st.locked && Lock.blocks st action) (perform action)

perform :: forall o m. MonadAff m => Action -> M o m Unit
perform = case _ of
  Init -> do
    r <- H.liftAff Caps.fetch
    case r of
      Left e -> drive (Core.Standing ("capabilities.json could not be read: " <> e))
      Right caps -> do
        role <- liftEffect (roleFromPath caps.hostPath)
        nick <- liftEffect nicknameFor
        win <- liftEffect window
        -- The lists are measured once they are on the page; until then
        -- the window's height is the guess, so nothing is drawn short.
        height <- liftEffect (innerHeight win)
        -- The library's layout is this browser's own, kept between
        -- visits. Kissaten mode is the deck's, and arrives from it.
        browser <- liftEffect (Layout.restore (emptyBrowser (toNumber height)))
        table <- liftEffect (Layout.restoreProps { shown: Props.defaults, widths: [] })
        locked <- liftEffect Lock.restore
        H.modify_ _ { caps = Just caps, role = role, nickname = nick, browser = browser, props = table.shown, propWidths = table.widths, locked = locked }
        connect Cmd
        connect Idle
        connect Lib
        for_ caps.volumePath connectDeck
        for_ caps.youtubePath connectYoutube
        { emitter, listener } <- liftEffect HS.create
        _ <- liftEffect (setInterval 1000 (HS.notify listener Tick))
        _ <- liftEffect (setInterval keepaliveMs (HS.notify listener Keepalive))
        void (H.subscribe emitter)
        -- The host has no Now playing view; what it showed is in the
        -- bar. The host's page opens on the queue. The requests this
        -- makes are held until the command connection has greeted.
        when (role == Host) (drive (Core.ViewOpened Queue))
        void (H.subscribe (HQE.eventListener (EventType "resize") (Window.toEventTarget win) (const (Just Measure))))
  Opened _ _ -> pure unit
  -- Only the socket the connection is actually using closing means the
  -- player went away. A socket dropped on purpose to cancel stale work
  -- closes too, moments after its replacement is live, and that is not
  -- an outage and must not take the new socket down with it.
  Closed conn serial -> do
    st <- H.get
    when (isJust (liveLink conn serial st)) do
      setLink conn Nothing
      drive (Core.Dropped conn)
  LinkCheck conn -> drive (Core.LinkChecked conn)
  -- The notice pressed away, or its time up. A timer for a notice that
  -- a later one has replaced does nothing.
  DismissError -> drive Core.NoticeDismissed
  ErrorExpire tick -> drive (Core.NoticeDue tick)
  Keepalive -> drive Core.KeptAlive
  -- One message off the wire. Everything here that is not the end of a
  -- reply happens in Refs, through liftEffect, and touches no component
  -- state: Halogen renders the whole page on every state update, and a
  -- ten thousand line reply collected through the state rendered the
  -- page ten thousand times, which is what made opening the Library take
  -- most of a minute against a player that answered in under a second.
  Chunk conn serial raw -> do
    st <- H.get
    for_ (liveLink conn serial st) \k -> do
      lines <- liftEffect (takeLines k raw)
      for_ lines \line ->
        if Mpd.isGreeting line || Mpd.isEnd line then finished conn line
        else liftEffect (pushLine k line)
  Tick -> drive Core.Second
  Open v -> drive (Core.ViewOpened v)
  Measure -> drive Core.Resized
  PageScrolled -> measureQueue
  -- What the listener does on the transport, the level, the seek bar
  -- and the rows is a message to the core (Deeds). A handler here reads
  -- what it needs out of the browser's event and passes plain values on.
  Command c -> drive (Core.Line c)
  Transport c -> drive (Core.Transported c)
  SetKissFade raw -> drive (Core.FadeStop raw)
  CycleGlide -> drive Core.GlideStepped
  MorphDone key -> drive (Core.TurnOver key)
  -- What the deck said: the settings, the level, what the room hears, or
  -- why it refused.
  DeckChunk raw ->
    for_ (String.split (String.Pattern "\n") raw) \l ->
      drive (Core.Deck (Array.filter (_ /= "") (String.split (String.Pattern " ") (trim l))))
  SetVolume raw -> drive (Core.LevelNamed raw)
  Nudge by -> drive (Core.LevelNudged by)
  VolumeFocus -> drive Core.LevelFocused
  VolumeText t -> drive (Core.LevelTyped t)
  -- Committed on Enter and on leaving the field, not on the change event:
  -- Halogen writes the value property on every render, which clears the
  -- browser's dirty flag, and an input the browser thinks is unmodified
  -- never fires change. Typing a level and pressing Done would have been
  -- silently dropped.
  CommitVolume -> drive Core.LevelCommitted
  VolumeKey k -> when (k == "Enter") (drive Core.LevelCommitted)
  GrabRow i ev -> do
    st <- H.get
    let
      -- The queue's rows, or the open playlist's: the two are never on
      -- the page at once, and both carry the same row refs.
      rows = RowOps.shown st
    -- A pointer event is a mouse event, so one pair of handlers covers a
    -- mouse, a finger and a stylus. preventDefault stops the drag being
    -- read as a text selection; touch-action on the handle stops it
    -- being read as a scroll.
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.drag && rows > 1) do
      liftEffect (preventDefault ev)
      mids <- rowMiddles rows
      when (length mids == rows) do
        doc <- liftEffect (window >>= document)
        let
          target = HTMLDocument.toEventTarget doc
          y = toNumber (MouseEvent.clientY me)
          at j = fromMaybe 0.0 (Array.index mids j)
          advance = case Array.index mids (i + 1), Array.index mids (i - 1) of
            Just below, _ -> below - at i
            _, Just above -> at i - above
            _, _ -> 0.0
        -- Listened for on the document, not the row: a finger that
        -- outruns the row still steers the drag, and a pointer released
        -- anywhere at all ends it.
        move <- H.subscribe (HQE.eventListener (EventType "pointermove") target (Just <<< DragRow))
        up <- H.subscribe (HQE.eventListener (EventType "pointerup") target (const (Just DropRow)))
        off <- H.subscribe (HQE.eventListener (EventType "pointercancel") target (const (Just DropRow)))
        scroll <- viewScroll
        H.modify_ _ { drag = Just { from: i, startY: y, y, mids, advance, subs: [ move, up, off ], scroll0: scroll, scroll } }
        void (H.fork edgeScroll)
  DragRow ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.DragMoved (toNumber (MouseEvent.clientY me)))
  -- Let go. The listeners go here, because only the page holds them;
  -- where the row lands and what MPD is told is the core's.
  DropRow -> do
    st <- H.get
    for_ st.drag \d -> do
      for_ d.subs H.unsubscribe
      drive (Core.RowDropped d.from (dragTarget d))
  GripKey pos ev -> do
    rows <- H.gets RowOps.shown
    let
      to = case KE.key ev of
        "ArrowUp" -> Just (pos - 1)
        "ArrowDown" -> Just (pos + 1)
        _ -> Nothing
    for_ to \t -> when (t >= 0 && t < rows) do
      liftEffect (preventDefault (KE.toEvent ev))
      drive (Core.RowStepped pos t)
  ToggleMute -> drive Core.MuteToggled
  DeckOpened -> drive Core.DeckUp
  DeckClosed -> drive Core.DeckDown
  ArtMissing -> drive Core.ArtMissed
  DragSeek raw -> drive (Core.SeekDragged raw)
  CommitSeek raw -> drive (Core.SeekCommitted raw)
  Browse p -> drive (Core.FolderOpened p)
  SetMode m -> drive (Core.ModeSet m)
  -- The press that ends a drag of the button is not a toggle.
  ToggleColumn axis -> do
    moved <- H.gets _.colMoved
    unless moved (drive (Core.ColumnToggled axis) *> saveLayout)
  -- A column button dragged along its row changes places with the
  -- button it passes, and the columns follow.
  GrabCol axis ev -> do
    st <- H.get
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.colDrag) do
      doc <- liftEffect (window >>= document)
      let
        target = HTMLDocument.toEventTarget doc
      move <- H.subscribe (HQE.eventListener (EventType "pointermove") target (Just <<< DragCol))
      up <- H.subscribe (HQE.eventListener (EventType "pointerup") target (const (Just DropCol)))
      off <- H.subscribe (HQE.eventListener (EventType "pointercancel") target (const (Just DropCol)))
      H.modify_ _ { colDrag = Just { axis, start: toNumber (MouseEvent.clientX me), dx: 0.0, moved: false, subs: [ move, up, off ] } }
  DragCol ev -> do
    st <- H.get
    for_ st.colDrag \d -> for_ (MouseEvent.fromEvent ev) \me -> do
      let
        dx = toNumber (MouseEvent.clientX me) - d.start
        order = st.browser.order
        at = fromMaybe 0 (Array.elemIndex d.axis order)
        swapWith j = fromMaybe order do
          other <- Array.index order j
          Array.updateAt j d.axis order >>= Array.updateAt at other
        moved = d.moved || dx > 6.0 || dx < -6.0
      if dx > colSwapPx && at < Array.length order - 1 then do
        modifyBrowser _ { order = swapWith (at + 1) }
        H.modify_ _ { colDrag = Just d { start = d.start + colSwapPx, dx = dx - colSwapPx, moved = true } }
      else if dx < negate colSwapPx && at > 0 then do
        modifyBrowser _ { order = swapWith (at - 1) }
        H.modify_ _ { colDrag = Just d { start = d.start - colSwapPx, dx = dx + colSwapPx, moved = true } }
      else H.modify_ _ { colDrag = Just d { dx = dx, moved = moved } }
  DropCol -> do
    st <- H.get
    for_ st.colDrag \d -> do
      for_ d.subs H.unsubscribe
      H.modify_ _ { colDrag = Nothing, colMoved = d.moved }
      when d.moved do
        drive Core.ColumnsReordered
        saveLayout
        -- The browser sends a click after the release; by now it has.
        H.liftAff (delay (Milliseconds 80.0))
        H.modify_ _ { colMoved = false }
  ToggleLossless -> drive Core.LosslessToggled *> saveLayout
  ResetLibrary -> drive Core.LibraryReset
  GrabDivider divider ev -> do
    st <- H.get
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.resize) do
      liftEffect (preventDefault ev)
      box <- H.getRef case divider of
        BetweenColumns _ _ -> columnsRef
        UnderColumns -> browserRef
      for_ box \el -> do
        extent <- liftEffect case divider of
          BetweenColumns _ _ -> Element.clientWidth el
          UnderColumns -> Element.clientHeight el
        doc <- liftEffect (window >>= document)
        let
          target = HTMLDocument.toEventTarget doc
          start = toNumber case divider of
            BetweenColumns _ _ -> MouseEvent.clientX me
            UnderColumns -> MouseEvent.clientY me
        move <- H.subscribe (HQE.eventListener (EventType "pointermove") target (Just <<< DragDivider))
        up <- H.subscribe (HQE.eventListener (EventType "pointerup") target (const (Just DropDivider)))
        off <- H.subscribe (HQE.eventListener (EventType "pointercancel") target (const (Just DropDivider)))
        when (extent > 0.0) $
          H.modify_ _ { resize = Just { divider, start, extent, widths: st.browser.widths, split: st.browser.split, subs: [ move, up, off ] } }
  -- Reckoned from where the drag started every time, so the divider is
  -- always exactly as far from its start as the pointer is from its own.
  DragDivider ev -> do
    st <- H.get
    for_ st.resize \r -> for_ (MouseEvent.fromEvent ev) \me -> case r.divider of
      BetweenColumns left right -> do
        let
          share = (toNumber (MouseEvent.clientX me) - r.start) / r.extent
        modifyBrowser \br -> br { widths = shiftWidths left right share (shownAxes br) r.widths }
      UnderColumns -> do
        let
          share = (toNumber (MouseEvent.clientY me) - r.start) / r.extent
        modifyBrowser _ { split = clamp minShare (1.0 - minShare) (r.split + share) }
        -- The lists changed height, so what each has to draw changed.
        measureLists
  DropDivider -> do
    st <- H.get
    for_ st.resize \r -> do
      for_ r.subs H.unsubscribe
      H.modify_ _ { resize = Nothing }
      measureLists
      saveLayout
  -- The library's columns, track list and search are the core's
  -- (Browsing). What is read here is what only an event or the page
  -- can say: which keys were down, and where a list has scrolled to.
  Choose axis v ev -> drive (Core.ValueChosen axis v (MouseEvent.shiftKey ev) (MouseEvent.ctrlKey ev || MouseEvent.metaKey ev))
  ClearColumn axis -> drive (Core.ColumnCleared axis)
  JumpTo axis l -> drive (Core.LetterJumped axis l)
  ChooseTrack row ev -> drive (Core.TrackChosen row (MouseEvent.shiftKey ev) (MouseEvent.ctrlKey ev || MouseEvent.metaKey ev))
  ClearTracks -> drive Core.TracksUnpicked
  PickAllTracks -> drive Core.AllTracksPicked
  -- A key pressed with the track list in focus: the platform's modifier
  -- and A picks everything, Escape picks nothing.
  TrackKey ev
    | (KE.ctrlKey ev || KE.metaKey ev) && (KE.key ev == "a" || KE.key ev == "A") -> do
        liftEffect (preventDefault (KE.toEvent ev))
        drive Core.AllTracksPicked
    | KE.key ev == "Escape" -> drive Core.TracksUnpicked
    | otherwise -> pure unit
  Scrolled axis ev -> for_ (target ev >>= Element.fromEventTarget) \el -> do
    top <- liftEffect (Element.scrollTop el)
    height <- liftEffect (Element.clientHeight el)
    drive (Core.ColumnSeen axis top height)
  ScrolledTracks ev -> for_ (target ev >>= Element.fromEventTarget) \el -> do
    top <- liftEffect (Element.scrollTop el)
    height <- liftEffect (Element.clientHeight el)
    drive (Core.TracksSeen top height)
  -- The press that ends a drag of a column's edge is not a sort.
  SortBy key -> do
    moved <- H.gets _.propMoved
    unless moved (drive (Core.SortedBy key))
  ToggleProps -> H.modify_ \s -> s { propsOpen = not s.propsOpen }
  -- A property switched on goes to the end of the shown ones.
  ToggleProp key -> do
    H.modify_ \s -> s { props = if elem key s.props then filter (_ /= key) s.props else snoc s.props key }
    saveTable
  -- One place earlier or later among the shown properties.
  MoveProp key by -> do
    H.modify_ \s -> s
      { props = fromMaybe s.props do
          at <- Array.elemIndex key s.props
          other <- Array.index s.props (at + by)
          Array.updateAt (at + by) key s.props >>= Array.updateAt at other
      }
    saveTable
  ResetPropWidths -> do
    H.modify_ _ { propWidths = [] }
    saveTable
  -- An edge of a property's column, grabbed in the heading row. Every
  -- shown column is first given the width it has on the page at this
  -- moment, so the stretching column is the only thing left that gives
  -- and the edge under the pointer moves exactly as far as the pointer.
  GrabProp key ev -> do
    st <- H.get
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.propDrag) do
      liftEffect (preventDefault ev)
      box <- H.getRef headRef
      for_ box \el -> do
        cells <- liftEffect (ParentNode.children (Element.toParentNode el) >>= HTMLCollection.toArray)
        rects <- liftEffect (traverse Element.getBoundingClientRect cells)
        let
          shown = Props.shown st.props
          keys = map _.key shown
          -- One heading for each shown property, in their order.
          measured = Array.zipWith (\k r -> { key: k, px: r.width }) keys rects
          flex = Props.stretch shown
          room = fromMaybe 0.0 (flex >>= Props.widthOf measured)
          -- Before the stretching column the edge is the right one.
          before = fromMaybe false do
            f <- flex
            at <- Array.elemIndex key keys
            mid <- Array.elemIndex f keys
            pure (at < mid)
        for_ (Props.widthOf measured key) \width -> when (flex /= Just key) do
          doc <- liftEffect (window >>= document)
          let
            target = HTMLDocument.toEventTarget doc
            kept = filter (\w -> not (elem w.key keys)) st.propWidths
          move <- H.subscribe (HQE.eventListener (EventType "pointermove") target (Just <<< DragProp))
          up <- H.subscribe (HQE.eventListener (EventType "pointerup") target (const (Just DropProp)))
          off <- H.subscribe (HQE.eventListener (EventType "pointercancel") target (const (Just DropProp)))
          H.modify_ _
            { propWidths = kept <> measured
            , propDrag = Just
                { key
                , start: toNumber (MouseEvent.clientX me)
                , width
                , sign: if before then 1.0 else -1.0
                , most: width + max 0.0 (room - stretchFloor)
                , subs: [ move, up, off ]
                }
            }
  DragProp ev -> do
    st <- H.get
    for_ st.propDrag \d -> for_ (MouseEvent.fromEvent ev) \me -> do
      let
        px = clamp propFloor (max propFloor d.most) (d.width + d.sign * (toNumber (MouseEvent.clientX me) - d.start))
      H.modify_ \s -> s { propWidths = map (\w -> if w.key == d.key then w { px = px } else w) s.propWidths }
  DropProp -> do
    st <- H.get
    for_ st.propDrag \d -> do
      for_ d.subs H.unsubscribe
      H.modify_ _ { propDrag = Nothing, propMoved = true }
      saveTable
      -- The browser sends a click after the release; by now it has.
      H.liftAff (delay (Milliseconds 80.0))
      H.modify_ _ { propMoved = false }
  AddFilter -> drive (Core.SendPressed false)
  PlayFilter -> drive (Core.SendPressed true)
  -- One browser, one vote, per track. The tally is an MPD sticker on the
  -- track's URI, so every page sees the same number without anything on
  -- the player keeping score. Whoever casts the deciding vote is the one
  -- that removes the track, by id rather than by position so a racing
  -- removal cannot take the wrong one, and clears the tally so the track
  -- does not arrive pre-vetoed if somebody queues it again.
  Veto uri songId -> drive (Core.Voted uri songId)
  -- The search box (Browsing). Enter's own default, a form submitted,
  -- is stopped here, because only the event can stop it.
  SetQuery q -> drive (Core.QueryTyped q)
  QueryPaused tick -> drive (Core.QueryPaused tick)
  Search ev -> do
    liftEffect (preventDefault ev)
    drive Core.QueryEntered
  ClearQuery -> drive Core.QueryCleared
  PlayStation s -> drive (Core.StationPlayed s.url)
  AddPath p -> drive (Core.PathAdded p)
  PlayPath p -> drive (Core.PathPlayed p)
  PlayPos n -> drive (Core.RowPlayed n)
  DeletePos i -> drive (Core.RowRemoved i)
  ClearQueue -> drive Core.ClearPressed
  ClearDisarm press -> drive (Core.ClearDue press)
  UpdateLibrary -> drive (Core.Line "update")
  YtOpened -> drive Core.YtUp
  YtClosed -> drive Core.YtDown
  YtChunk raw -> drive (Core.YtSaid raw)
  YtText t -> drive (Core.YtTyped t)
  YtSubmit ev -> liftEffect (preventDefault ev) *> drive Core.YtSubmitted
  -- The saved playlists (Saved). A form submitted is stopped here,
  -- because only the event can stop it.
  SetPane p -> drive (Core.PaneSet p)
  PlNameText t -> drive (Core.SaveNameTyped t)
  SaveQueue ev -> liftEffect (preventDefault ev) *> drive Core.QueueSaved
  PlayPlaylist n -> drive (Core.PlaylistPlayed n)
  AddPlaylist n -> drive (Core.PlaylistAdded n)
  AppendQueueTo n -> drive (Core.QueueAppendedTo n)
  DeletePlaylist n -> drive (Core.PlaylistDeleted n)
  RenameText t -> drive (Core.RenameTyped t)
  RenamePlaylist ev -> liftEffect (preventDefault ev) *> drive Core.PlaylistRenamed
  PlRemove i -> drive (Core.PlaylistRowRemoved i)
  PlPlayFrom name row -> drive (Core.PlaylistPlayedFrom name row)
  PickRow row ev -> drive (Core.RowTicked row (MouseEvent.shiftKey ev))
  PickAllRows -> drive Core.AllTicked
  ClearRows -> drive Core.TicksCleared
  RemovePicked -> drive Core.TickedRemoved
  MovePicked code -> drive (Core.TickedMoved code)
  ToggleLock -> drive Core.LockToggled
  -- The smart playlist builder (Builder).
  SmartSet field v -> drive (Core.RuleSet field v)
  SmartFlip field -> drive (Core.RuleFlipped field)
  SmartKey k -> drive (Core.KeyPressed k)
  SmartShape id -> drive (Core.ShapeLaid id)
  SmartKeysClear -> drive Core.KeysCleared
  SmartPaused tick -> drive (Core.RulePaused tick)
  SmartRun -> drive Core.RuleRun
  SmartName v -> drive (Core.RuleNamed v)
  SmartSave ev -> liftEffect (preventDefault ev) *> drive Core.RuleSaved
  SmartQueue play -> drive (Core.RuleQueued play)
  SmartOpen name -> drive (Core.RuleOpened name)
  SmartRebuild name -> drive (Core.RuleRebuilt name)
  -- Previous or next held down scrubs, and a short press skips (Deeds).
  HoldStart dir -> drive (Core.HoldBegan dir)
  HoldEnd -> drive Core.HoldEnded
  SkipClick dir -> drive (Core.SkipPressed dir)
  SetBarTab t -> drive (Core.BarTabSet t)
  ToggleAlbumMode -> drive Core.ModeToggled
  SetDest raw -> drive (Core.DestSet raw)
  RoomOpened name serial -> drive (Core.RoomUp name serial)
  RoomClosed name serial -> drive (Core.RoomDown name serial)
  RoomChunk name serial raw -> drive (Core.RoomSaid name serial raw)
  RoomAsk name line -> drive (Core.RoomAsked name line)
  RoomBring origin -> drive (Core.RoomBrought origin)
  RoomSilence name -> drive (Core.RoomSilenced name)
  RoomEverywhere -> drive Core.RoomsEverywhere
-- | The tag browser's layout, changed by a drag (the widths, the
-- | split, the order). Not a rule of the core: a drag reads the page as
-- | it goes.
modifyBrowser :: forall o m. (Browser -> Browser) -> M o m Unit
modifyBrowser f = H.modify_ \st -> st { browser = f st.browser }

-- | Say that one request was refused or failed (Flow.fault).
fault :: forall o m. MonadAff m => String -> M o m Unit
fault = drive <<< Core.Faulted

-- | Carry out one step of the core: write the state it gives, once, which
-- | is one drawing of the page, and then run its commands in order. This
-- | is the only place a message from the player reaches the state.
drive :: forall o m. MonadAff m => Core.Msg -> M o m Unit
drive msg = do
  st <- H.get
  let
    r = Core.step msg st
  when r.changed (H.put r.state)
  for_ r.commands run

-- | One command of the core's.
run :: forall o m. MonadAff m => Core.Command -> M o m Unit
run = case _ of
  Core.Send conn req line -> send conn req line
  Core.SendList conn lines -> sendList conn lines
  Core.ToDeck line -> deckSend line
  -- A wait is a message that comes back: the core asks to be told
  -- again, and nothing here sleeps on its behalf in the meantime.
  Core.Later ms msg -> void $ H.fork do
    H.liftAff (delay (Milliseconds (toNumber ms)))
    drive msg
  Core.Now msg -> drive msg
  Core.Reopen conn -> reopen conn
  -- The browser's store, and the page's own lists: what is found is
  -- given back to the core as a message.
  Core.ReadStore axis tag stamp -> do
    hit <- liftEffect (Cache.read tag stamp)
    drive (Core.StoreSaid axis hit)
  Core.WriteStore tag stamp values -> liftEffect (Cache.write tag stamp values)
  Core.PlaceColumn axis top -> do
    el <- H.getRef (colRef axis)
    for_ el \e -> do
      liftEffect (Element.setScrollTop top e)
      actual <- liftEffect (Element.scrollTop e)
      drive (Core.ColumnAt axis actual)
  Core.PlaceTracks top -> do
    el <- H.getRef tracksRef
    for_ el \e -> liftEffect (Element.setScrollTop top e)
  Core.MeasureLists -> measureLists
  -- Beside whatever else is going on: the catalog may take seconds.
  Core.AskCatalog path wanted w -> void $ H.fork do
    got <- H.liftAff (Canon.query path wanted)
    drive (Core.CatalogSaid w got)
  Core.AskCatalogRuns path wanted w -> void $ H.fork do
    pages <- traverse (H.liftAff <<< Canon.query path) wanted
    drive (Core.CatalogTracks w (sequence pages))
  Core.AskReleases path w songs -> void $ H.fork do
    answer <- H.liftAff (Canon.ask (Just path) (map _.file songs))
    drive (Core.ReleasesSaid w songs answer)
  Core.AskRule path body what -> void $ H.fork do
    got <- H.liftAff (Canon.queryRaw path body)
    drive (Core.RuleSaid what got)
  -- One command list, whose one reply answers the request. Written
  -- straight to the socket, as a list has to be, and only when the
  -- connection has greeted; the rule that asked has checked that too.
  Core.SendBatch conn req ok lines -> do
    st <- H.get
    for_ (linkOf conn st) \k -> when k.ready do
      liftEffect do
        WS.sendString k.socket (if ok then "command_list_ok_begin" else "command_list_begin")
        for_ lines (WS.sendString k.socket)
        WS.sendString k.socket "command_list_end"
      modifyLink conn \l -> l { asked = snoc l.asked req }
  Core.RollHues names -> do
    rolls <- liftEffect (traverse (\name -> { name, tries: _ } <$> traverse (\_ -> randomInt 0 359) (Array.range 1 12)) names)
    drive (Core.HuesRolled rolls)
  Core.AskAbout path files sign -> void $ H.fork do
    got <- H.liftAff (Canon.about path files)
    drive (Core.FactsSaid sign got)
  Core.MeasureQueue -> measureQueue
  Core.Connect conn -> connect conn
  Core.ConnectDeck -> do
    path <- H.gets (\st -> st.caps >>= _.volumePath)
    for_ path connectDeck
  Core.ConnectHelper -> do
    path <- H.gets (\st -> st.caps >>= _.youtubePath)
    for_ path connectYoutube
  Core.OpenRoom name -> openRoom name
  Core.CloseRooms -> do
    rooms <- H.gets _.rooms
    for_ rooms \k -> liftEffect (WS.close k.socket)
  Core.ToHelper line -> do
    link <- H.gets _.ytLink
    for_ link \k -> when k.ready (liftEffect (WS.sendString k.socket line))
  Core.ToRoom name line -> do
    st <- H.get
    for_ (Rooms.linkOf name st) \k -> when k.ready (liftEffect (WS.sendString k.socket line))
  Core.SaveLock on -> liftEffect (Lock.save on)

-- | Open a socket to one room's coordinator. This room is reached at
-- | the address the page itself came from, so the panel works however
-- | the page was opened. The others are reached at the host and port
-- | they are declared with, which is how this room's own coordinator
-- | reaches them.
openRoom :: forall o m. MonadAff m => String -> M o m Unit
openRoom name = do
  st <- H.modify \s -> s { sockets = s.sockets + 1 }
  let
    serial = st.sockets
    peer = st.caps >>= _.multiroom >>= \mr -> Array.find (\p -> p.name == name) mr.peers
  for_ peer \p -> do
    url <-
      if Rooms.here st == Just name then liftEffect (socketUrl "/room")
      else liftEffect do
        proto <- window >>= Window.location >>= Location.protocol
        pure ((if proto == "https:" then "wss://" else "ws://") <> p.host <> ":" <> show p.port <> "/room")
    socket <- liftEffect (WS.create url [])
    let
      from = WS.toEventTarget socket
    void $ H.subscribe $ HQE.eventListener WSE.onOpen from (const (Just (RoomOpened name serial)))
    void $ H.subscribe $ HQE.eventListener WSE.onClose from (const (Just (RoomClosed name serial)))
    void $ H.subscribe $ HQE.eventListener WSE.onMessage from \ev -> do
      me <- ME.fromEvent ev
      text <- hush (runExcept (readString (ME.data_ me)))
      pure (RoomChunk name serial text)
    H.modify_ \s -> s
      { rooms = Array.snoc (Array.filter (\k -> k.name /= name) s.rooms)
          { name, socket, serial, ready: false, status: Nothing, note: Nothing }
      }

-- | Read which rows of the queue are on screen and tell the core
-- | (Core.RowsSeen): the first row whose box reaches the top of the
-- | page's scroller, the first that starts below its bottom, and the
-- | height of the first. A binary search of the rows' own boxes, so it
-- | is a dozen reads for a thousand rows. Nothing is read unless the
-- | queue is on the page and is long.
measureQueue :: forall o m. MonadAff m => M o m Unit
measureQueue = do
  st <- H.get
  let
    n = length st.queue
    shown = st.view == Queue && (st.role == Guest || st.pane == PaneQueue)
  when (shown && n > Near.nearFrom) do
    page <- H.getRef pageRef
    for_ page \p -> do
      box <- liftEffect (Element.getBoundingClientRect p)
      top <- firstWhere n (\r -> r.bottom >= box.top)
      below <- firstWhere n (\r -> r.top > box.bottom)
      el <- H.getRef (rowRef (min (n - 1) top))
      height <- case el of
        Just e -> _.height <$> liftEffect (Element.getBoundingClientRect e)
        Nothing -> pure 0.0
      drive (Core.RowsSeen top below height)
  where
  -- The first row of n whose box satisfies `ok`, given that every row
  -- after one that does also does; n when none does or a row is not on
  -- the page.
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

-- | Write the library's layout to the browser's store.
saveLayout :: forall o m. MonadAff m => M o m Unit
saveLayout = H.gets _.browser >>= (liftEffect <<< Layout.save)

-- | Write which properties the track table shows, and their widths, to
-- | the browser's store.
saveTable :: forall o m. MonadAff m => M o m Unit
saveTable = do
  st <- H.get
  liftEffect (Layout.saveProps { shown: st.props, widths: st.propWidths })

-- | Where the scrolling view is scrolled to.
viewScroll :: forall o m. MonadAff m => M o m Number
viewScroll = do
  el <- H.getRef pageRef
  case el of
    Just e -> liftEffect (Element.scrollTop e)
    Nothing -> pure 0.0

-- | While a row is held: scroll the view when the row is near its top
-- | or bottom edge, so a row can be carried further than one screen.
-- | Runs for the length of the drag and ends with it.
edgeScroll :: forall o m. MonadAff m => M o m Unit
edgeScroll = do
  H.liftAff (delay (Milliseconds 24.0))
  st <- H.get
  for_ st.drag \d -> do
    el <- H.getRef pageRef
    for_ el \e -> do
      top <- liftEffect (Element.getBoundingClientRect e)
      let
        pull = edgePull top.top top.bottom d.y
      when (pull /= 0.0) do
        before <- liftEffect (Element.scrollTop e)
        liftEffect (Element.setScrollTop (before + pull) e)
        after <- liftEffect (Element.scrollTop e)
        -- Written only when the view really moved, and only if the same
        -- drag is still under way.
        when (after /= d.scroll) $
          H.modify_ \s -> s { drag = map (\x -> if x.startY == d.startY && x.from == d.from then x { scroll = after } else x) s.drag }
    edgeScroll

-- | Read every list of the Library view off the page and tell the core
-- | (Core.ListsMeasured): each column's scroll position and height, and
-- | the track list's with its width. A list that is not on the page is
-- | left out.
measureLists :: forall o m. MonadAff m => M o m Unit
measureLists = do
  cols <- traverse readColumn axisOrder
  list <- H.getRef tracksRef >>= traverse \e -> liftEffect do
    top <- Element.scrollTop e
    height <- Element.clientHeight e
    width <- Element.clientWidth e
    pure { top, height, width }
  drive (Core.ListsMeasured (Array.catMaybes cols) list)
  where
  readColumn axis = H.getRef (colRef axis) >>= traverse \e -> liftEffect do
    top <- Element.scrollTop e
    height <- Element.clientHeight e
    pure { axis, top, height }

-- | A greeting, or the line that ends a reply. These are the only two
-- | lines off the wire that change anything the page draws.
finished :: forall o m. MonadAff m => Conn -> String -> M o m Unit
finished conn l
  | Mpd.isGreeting l = do
      modifyLink conn _ { ready = true }
      held <- H.gets (maybe [] _.queued <<< linkOf conn)
      modifyLink conn _ { queued = [] }
      for_ held \h -> send conn h.req h.line
      drive (Core.Greeted conn (Array.null held))
  | otherwise = do
      st <- H.get
      block <- case linkOf conn st of
        Just k -> liftEffect (takeBlock k)
        Nothing -> pure []
      case conn of
        Idle -> do
          drive (Core.Told block)
          send Idle RFire (idleCommand (isJust (st.caps >>= _.volumePath)))
        _ -> case uncons (maybe [] _.asked (linkOf conn st)) of
          Nothing -> pure unit
          Just { head: req, tail } -> do
            modifyLink conn _ { asked = tail }
            -- A missing sticker is reported by MPD as an error; it is
            -- the normal state of a track nobody attributed.
            when (Mpd.isError l && not (isQuiet req)) (fault l)
            drive (if Mpd.isError l then Core.Refused req else Core.Answered req block)
