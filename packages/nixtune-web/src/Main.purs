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
-- | its glide for every page (Net.softly, nix/module/volume.nix). It also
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
-- |   Tags.purs     the tag browser's behaviour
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
-- |   Playlists.purs      saved playlists: the commands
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
-- |   Smart.purs    smart playlists: run a rule, save it as a playlist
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

import Browse (axisOrder, emptyBrowser, minShare, shiftWidths, shownAxes)
import Cache as Cache
import Canon as Canon
import Caps as Caps
import Data.Array (elem, filter, length, null, snoc, uncons)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (trim)
import Data.String as String
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Timer (setInterval)
import Halogen as H
import Halogen.Aff as HA
import Halogen.Query.Event as HQE
import Halogen.Subscription as HS
import Halogen.VDom.Driver (runUI)
import Mpd as Mpd
import Core as Core
import Facts as Facts
import Near as Near
import Layout as Layout
import Lock as Lock
import Marks as Marks
import Net (askQueue, askStatus, browse, connect, connectDeck, connectYoutube, deckSend, linkOf, liveLink, modifyLink, pushLine, refreshAll, reopen, send, sendList, setLink, takeBlock, takeLines)
import Nick (nicknameFor, roleFromPath)
import Page (render)
import Reorder (dragTarget, edgePull, rowMiddles)
import Rooms as Rooms
import RowOps as RowOps
import Smart as Smart
import Tags as Tags
import Types
  ( Action(..)
  , BrowseMode(..)
  , Conn(..)
  , Divider(..)
  , M
  , Req(..)
  , Role(..)
  , State
  , View(..)
  , browserRef
  , colSwapPx
  , faultMs
  , columnsRef
  , headRef
  , keepaliveMs
  , offlineNoticeMs
  , colRef
  , pageRef
  , tracksRef
  , propFloor
  , quietAsk
  , idleCommand
  , initial
  , isQuiet
  , smartPauseMs
  , stickerFind
  , stretchFloor
  , vetoFind
  )
import Youtube as Youtube
import Playlists as Playlists
import Props as Props
import Web.DOM.Element as Element
import Web.DOM.HTMLCollection as HTMLCollection
import Web.DOM.ParentNode as ParentNode
import Web.Event.Event (EventType(..), preventDefault, target)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window (document, innerHeight)
import Web.HTML.Window as Window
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
      Left e -> standing ("capabilities.json could not be read: " <> e)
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
        when (role == Host) (handle (Open Queue))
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
      when (conn == Lib) do
        drive Core.LibraryDropped
        Tags.albumFailed
      -- Replies to what was outstanding will never come.
      when (conn == Cmd) (H.modify_ _ { statusAsk = quietAsk, currentAsk = quietAsk, queueAsk = quietAsk, plAsk = quietAsk })
      -- Nothing is said yet. A phone that was asleep, a wifi roam and a
      -- player restarting all look like this and are all over within a
      -- second or two; the dot in the corner shows it meanwhile. The
      -- page says so only if the connection is still down after
      -- offlineNoticeMs (LinkCheck).
      void $ H.fork do
        H.liftAff (delay (Milliseconds offlineNoticeMs))
        handle (LinkCheck conn)
      H.liftAff (delay (Milliseconds 1500.0))
      connect conn
  LinkCheck conn -> do
    st <- H.get
    unless (maybe false _.ready (linkOf conn st)) $
      standing "The player is not answering. Still trying."
  -- The notice pressed away, or its time up. A timer for a notice that
  -- a later one has replaced does nothing.
  DismissError -> H.modify_ _ { error = Nothing }
  ErrorExpire tick -> do
    now <- H.gets _.errorTick
    when (tick == now) (H.modify_ _ { error = Nothing })
  -- A ping on each connection that has nothing outstanding, so MPD's
  -- connection_timeout never finds one silent (Types.keepaliveMs). The
  -- idle connection is exempt on MPD's side and is left alone.
  Keepalive -> do
    st <- H.get
    for_ [ Cmd, Lib ] \conn -> for_ (linkOf conn st) \k ->
      when (k.ready && null k.asked) (send conn RFire "ping")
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
  Open v -> do
    before <- H.gets _.view
    H.modify_ _ { view = v }
    -- The rooms' sockets are held only while their view is open.
    when (before == Rooms && v /= Rooms) Rooms.close
    when (v == Rooms) Rooms.open
    -- The clock stops advancing while another view is up (see Tick), so
    -- it is resynced on the way back rather than kept warm the whole
    -- time at the cost of a re-render a second.
    when (v == NowPlaying) askStatus
    -- The queue is fetched when the Queue view opens and not before. On
    -- a few hundred entries that reply is the most expensive thing the
    -- page asks for, and every other view needs only its length, which
    -- `status` already carries.
    when (v == Queue) do
      -- The catalog may have analysed more since the view was last
      -- open, so it is asked about the queue's files again.
      Facts.forget
      askQueue
      send Cmd RStickers stickerFind
      send Cmd RVetoes vetoFind
      st <- H.get
      when (st.role == Host) Playlists.refresh
    when (v == Library) do
      -- A catalog that did not answer is asked again from here on.
      st <- H.modify _ { catalogDown = false }
      case st.mode of
        Folders -> browse st.path
        Tags -> drive Core.TagsShown
      -- The "Add to" select lists the saved playlists.
      when (st.role == Host) Playlists.refresh
  -- The rows of a long queue are a different height in a window of a
  -- different width, so the height of a place is taken again (Near).
  Measure -> do
    measureLists
    H.modify_ _ { farPx = 0.0 }
    Near.seen
  PageScrolled -> Near.seen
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
  Browse p -> do
    H.modify_ _ { mode = Folders }
    browse p
  SetMode m -> do
    H.modify_ _ { mode = m }
    st <- H.get
    case m of
      Folders -> browse st.path
      Tags -> drive Core.TagsShown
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
        Tags.modifyBrowser _ { order = swapWith (at + 1) }
        H.modify_ _ { colDrag = Just d { start = d.start + colSwapPx, dx = dx - colSwapPx, moved = true } }
      else if dx < negate colSwapPx && at > 0 then do
        Tags.modifyBrowser _ { order = swapWith (at - 1) }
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
        Tags.modifyBrowser \br -> br { widths = shiftWidths left right share (shownAxes br) r.widths }
      UnderColumns -> do
        let
          share = (toNumber (MouseEvent.clientY me) - r.start) / r.extent
        Tags.modifyBrowser _ { split = clamp minShare (1.0 - minShare) (r.split + share) }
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
  AddFilter -> Tags.filterCommand false
  PlayFilter -> Tags.filterCommand true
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
  YtOpened -> Youtube.opened
  YtClosed -> Youtube.closed
  YtChunk raw -> Youtube.received raw
  YtText t -> H.modify_ _ { ytText = t }
  YtSubmit ev -> Youtube.submit ev
  SetPane p -> Playlists.setPane p
  PlNameText t -> H.modify_ _ { plName = t, plArmed = Nothing }
  SaveQueue ev -> Playlists.saveQueue ev
  PlayPlaylist n -> Playlists.play n
  AddPlaylist n -> Playlists.append n
  AppendQueueTo n -> Playlists.appendQueue n
  DeletePlaylist n -> Playlists.delete n
  RenameText t -> H.modify_ _ { plRename = t }
  RenamePlaylist ev -> Playlists.rename ev
  PlRemove i -> drive Core.TicksCleared *> Playlists.remove i
  PlPlayFrom name row -> Playlists.playFrom name row
  PickRow row ev -> drive (Core.RowTicked row (MouseEvent.shiftKey ev))
  PickAllRows -> drive Core.AllTicked
  ClearRows -> drive Core.TicksCleared
  RemovePicked -> drive Core.TickedRemoved
  MovePicked code -> drive (Core.TickedMoved code)
  ToggleLock -> drive Core.LockToggled
  -- A change to the rule, and then what it finds once the changes
  -- pause. The file a rule is like is set from a row and runs at once
  -- (Smart.set), so it is not waited on.
  SmartSet field v -> do
    Smart.set field v
    unless (field == "like" && v /= "") smartSoon
  SmartFlip field -> Smart.flip field *> smartSoon
  SmartKey k -> Smart.key k *> smartSoon
  SmartShape id -> Smart.shape id *> smartSoon
  SmartKeysClear -> Smart.clearKeys *> smartSoon
  SmartPaused tick -> do
    now <- H.gets _.smartTick
    when (tick == now) Smart.run
  SmartRun -> Smart.run
  SmartName v -> H.modify_ _ { smartName = v, plArmed = Nothing }
  SmartSave ev -> Smart.save ev
  SmartQueue play -> Smart.toQueue play
  SmartOpen name -> Smart.open name
  SmartRebuild name -> Smart.rebuild name
  -- Previous or next held down scrubs, and a short press skips (Deeds).
  HoldStart dir -> drive (Core.HoldBegan dir)
  HoldEnd -> drive Core.HoldEnded
  SkipClick dir -> drive (Core.SkipPressed dir)
  SetBarTab t -> drive (Core.BarTabSet t)
  ToggleAlbumMode -> drive Core.ModeToggled
  SetDest raw -> drive (Core.DestSet raw)
  RoomOpened name serial -> Rooms.opened name serial
  RoomClosed name serial -> Rooms.closed name serial
  RoomChunk name serial raw -> Rooms.received name serial raw
  RoomAsk name line -> Rooms.ask name line
  RoomBring origin -> Rooms.bring origin
  RoomSilence name -> Rooms.silence name
  RoomEverywhere -> Rooms.everywhere
-- | Say that one request was refused or failed, at the foot of the
-- | page, for faultMs.
-- |
-- | The notice used to stay until the page was loaded again. Nothing
-- | took it away but a new connection's greeting, so one refused command
-- | left its complaint over a player that had gone on working, and the
-- | only way to be rid of it was to reload. It now goes by itself, and a
-- | press on it takes it away at once (DismissError).
fault :: forall o m. MonadAff m => String -> M o m Unit
fault why = do
  st <- H.modify \s -> s { error = Just why, errorTick = s.errorTick + 1 }
  let
    tick = st.errorTick
  void $ H.fork do
    H.liftAff (delay (Milliseconds faultMs))
    handle (ErrorExpire tick)

-- | Say something that is so until it stops being so: the player is not
-- | answering. It is taken away by the greeting of the connection that
-- | comes back (finished), not by a timer.
standing :: forall o m. String -> M o m Unit
standing why = H.modify_ \s -> s { error = Just why, errorTick = s.errorTick + 1 }

-- | Ask what the smart playlist's rule finds, once it has gone
-- | smartPauseMs without another change.
smartSoon :: forall o m. MonadAff m => M o m Unit
smartSoon = do
  tick <- H.gets _.smartTick
  void $ H.fork do
    H.liftAff (delay (Milliseconds smartPauseMs))
    handle (SmartPaused tick)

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
  Core.Hand chore -> case chore of
    Core.AskFacts -> Facts.refresh
    Core.LookNear -> Near.seen
    Core.RefreshPlaylists -> Playlists.refresh
    Core.RefreshMarks -> Marks.refresh
    Core.Fault text -> fault text
    Core.SaveLock on -> liftEffect (Lock.save on)
    Core.ConnectDeck -> do
      path <- H.gets (\st -> st.caps >>= _.volumePath)
      for_ path connectDeck
    Core.Reply req block -> reply req block
    Core.Refusal req -> failed req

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
      st0 <- H.get
      modifyLink conn _ { ready = true }
      H.modify_ _ { error = Nothing }
      held <- H.gets (maybe [] _.queued <<< linkOf conn)
      modifyLink conn _ { queued = [] }
      for_ held \h -> send conn h.req h.line
      case conn of
        Cmd -> do
          refreshAll
          -- A connection that came back has missed whatever changed
          -- while it was away, so what the open view shows is read
          -- again.
          st <- H.get
          when (st.view == Queue) do
            askQueue
            send Cmd RStickers stickerFind
            send Cmd RVetoes vetoFind
          when (st.role == Host && (st.view == Queue || st.view == Library)) Playlists.refresh
        Idle -> send Idle RFire (idleCommand (withDeck st0))
        -- The library connection asks for nothing until a view wants
        -- something from it, and a socket opened to cancel stale work
        -- already carries what the click asked for in `queued`. Only a
        -- connection that came back with nothing waiting on it has to
        -- ask again.
        Lib -> when (Array.null held) do
          st <- H.get
          when (st.view == Library) $ case st.mode of
            Folders -> browse st.path
            Tags -> drive Core.ColumnsWanted
  | otherwise = do
      st <- H.get
      block <- case linkOf conn st of
        Just k -> liftEffect (takeBlock k)
        Nothing -> pure []
      case conn of
        Idle -> do
          drive (Core.Told block)
          send Idle RFire (idleCommand (withDeck st))
        _ -> case uncons (maybe [] _.asked (linkOf conn st)) of
          Nothing -> pure unit
          Just { head: req, tail } -> do
            modifyLink conn _ { asked = tail }
            -- A missing sticker is reported by MPD as an error; it is
            -- the normal state of a track nobody attributed.
            when (Mpd.isError l && not (isQuiet req)) (fault l)
            drive (if Mpd.isError l then Core.Refused req else Core.Answered req block)

-- | A refusal of a request that belongs to a part of the page the core
-- | does not hold yet (Core.Refusal).
failed :: forall o m. MonadAff m => Req -> M o m Unit
failed = case _ of
  RSaved -> Playlists.settle
  RPlaylistSongs _ -> Playlists.settle
  RAlbum _ -> Tags.albumFailed
  -- A player that keeps no stickers on playlists (MPD before 0.24).
  RHues -> Marks.huesRefused
  _ -> pure unit

-- | Whether this host has a deck: a sound output whose level and
-- | transitions nixtune-deck owns.
withDeck :: State -> Boolean
withDeck st = isJust (st.caps >>= _.volumePath)

-- | A reply that belongs to a part of the page the core does not hold
-- | yet (Core.Reply): the library's columns, the playlists and their
-- | marks.
reply :: forall o m. MonadAff m => Req -> Array String -> M o m Unit
reply req block = case req of
  RSaved -> Playlists.savedReply block
  RPlaylistSongs n -> Playlists.songsReply n block
  RAlbum w -> Tags.albumReply w block
  RHues -> Marks.huesReply block
  RRules -> Marks.rulesReply block
  RFiles names -> Marks.filesReply names block
  _ -> pure unit
