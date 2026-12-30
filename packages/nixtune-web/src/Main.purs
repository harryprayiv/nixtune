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
-- |                 listener does), and the rest Core.purs lists. This
-- |                 module carries its steps out, and writes the state
-- |                 itself only for what it alone holds: the sockets
-- |                 and the listeners of a drag.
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

import Browse (axisOrder, emptyBrowser)
import Cache as Cache
import Bucket as Bucket
import Canon as Canon
import Lrc as Lrc
import Caps as Caps
import Data.Array (length, uncons)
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
import Data.JSDate as JSDate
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
import Flow (linkOf)
import Net (connect, connectDeck, connectYoutube, core, deckSend, drop, helperSend, liveWire, modifyLink, modifyWires, pushLine, reopen, send, sendBatch, sendList, socketUrl, takeBlock, takeLines, wireOf)
import Nick (nicknameFor, roleFromPath)
import Page (render)
import Reorder (edgePull, rowMiddles, rowRef)
import Rooms as Rooms
import RowOps as RowOps
import Types
  ( Action(..)
  , asksKey
  , boostsKey
  , Conn(..)
  , Divider(..)
  , M
  , QueuePane(..)
  , Req(..)
  , Role(..)
  , State
  , View(..)
  , browserRef
  , columnsRef
  , headRef
  , keepaliveMs
  , colRef
  , pageRef
  , tracksRef
  , idleCommand
  , initial
  , noWires
  , isQuiet
  , kissStop
  , roomLink
  )
import Props as Props
import Web.DOM.Element as Element
import Web.DOM.HTMLCollection as HTMLCollection
import Web.DOM.ParentNode (QuerySelector(..))
import Web.DOM.ParentNode as ParentNode
import Web.Event.Event (Event, EventType(..), currentTarget, preventDefault, target)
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
import Web.UIEvent.WheelEvent as WheelEvent

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  void (runUI component unit body)

component :: forall q i o m. MonadAff m => H.Component q i o m
component =
  H.mkComponent
    { initialState: const { core: initial, wires: noWires }
    , render: \w -> render w.core
    , eval: H.mkEval H.defaultEval { handleAction = handle, initialize = Just Init }
    }

-- | Every action comes through here. With the lock on, the ones that
-- | would change what is playing go no further (Lock).
handle :: forall o m. MonadAff m => Action -> M o m Unit
handle action = do
  st <- core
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
        { emitter, listener } <- liftEffect HS.create
        _ <- liftEffect (setInterval 1000 (HS.notify listener Tick))
        _ <- liftEffect (setInterval keepaliveMs (HS.notify listener Keepalive))
        void (H.subscribe emitter)
        drive (Core.Began { caps, role, nickname: nick, browser, props: table.shown, widths: table.widths, locked })
        asks <- liftEffect (Bucket.restore asksKey)
        boosts <- liftEffect (Bucket.restore boostsKey)
        drive (Core.AllowancesRestored asks boosts)
        void (H.subscribe (HQE.eventListener (EventType "resize") (Window.toEventTarget win) (const (Just Measure))))
  Opened _ _ -> pure unit
  -- Only the socket the connection is actually using closing means the
  -- player went away. A socket dropped on purpose to cancel stale work
  -- closes too, moments after its replacement is live, and that is not
  -- an outage and must not take the new socket down with it.
  Closed conn serial -> do
    wires <- H.gets _.wires
    when (isJust (liveWire conn serial wires)) do
      drop conn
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
    wires <- H.gets _.wires
    for_ (liveWire conn serial wires) \k -> do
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
  StepLoop -> drive Core.LoopStepped
  MorphDone key -> drive (Core.TurnOver key)
  -- What the deck said: the settings, the level, what the room hears, or
  -- why it refused.
  DeckChunk raw ->
    for_ (String.split (String.Pattern "\n") raw) \l ->
      drive (Core.Deck (Array.filter (_ /= "") (String.split (String.Pattern " ") (trim l))))
  -- The level's fader (Fader). A press reads where the pointer is and
  -- how wide the fader is, and listens on the document for the rest of
  -- the drag, so the level goes on following a pointer that has left
  -- the fader. Nothing is named by the press itself.
  GrabFader ev -> do
    st <- core
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.fader) do
      liftEffect (preventDefault ev)
      -- The travel is the wedge's width, which is the slot's less the
      -- cap's reach at either end, so the cap stays under the pointer.
      for_ (currentTarget ev >>= Element.fromEventTarget) \el -> do
        wedge <- liftEffect (ParentNode.querySelector (QuerySelector ".wedge") (Element.toParentNode el))
        box <- liftEffect (Element.getBoundingClientRect (fromMaybe el wedge))
        drive (Core.FaderGrabbed (toNumber (MouseEvent.clientX me)) box.width)
        held <- map _.fader core
        when (isJust held) (listen DragFader DropFader)
  DragFader ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.FaderMoved (toNumber (MouseEvent.clientX me)) (MouseEvent.shiftKey me))
  DropFader -> unlisten *> drive Core.FaderLetGo
  -- A wheel or a trackpad over the fader, in pixels whatever unit the
  -- browser reported it in, up positive. The page under it does not
  -- scroll.
  FaderWheel ev -> for_ (WheelEvent.fromEvent ev) \we -> do
    liftEffect (preventDefault ev)
    let
      unit' = case WheelEvent.deltaModeIndex we of
        1 -> 33.0
        2 -> 600.0
        _ -> 1.0
    drive (Core.FaderWheeled (negate (WheelEvent.deltaY we) * unit'))
  FaderKey ev -> for_ (faderStep (KE.key ev)) \dir -> do
    liftEffect (preventDefault (KE.toEvent ev))
    drive (Core.FaderStepped dir)
  -- Kissaten mode's fade window: a press that does not move steps the
  -- glide, a drag sideways steps the crossfade (Deeds).
  GrabCurve ev -> do
    st <- core
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.curve) do
      liftEffect (preventDefault ev)
      drive (Core.CurveGrabbed (toNumber (MouseEvent.clientX me)))
      listen DragCurve DropCurve
  DragCurve ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.CurveMoved (toNumber (MouseEvent.clientX me)))
  DropCurve -> unlisten *> drive Core.CurveLetGo
  CurveKey ev -> do
    stop <- map (\st -> kissStop st.kiss.fade) core
    case KE.key ev of
      "ArrowLeft" -> liftEffect (preventDefault (KE.toEvent ev)) *> drive (Core.FadeStop (stop - 1))
      "ArrowRight" -> liftEffect (preventDefault (KE.toEvent ev)) *> drive (Core.FadeStop (stop + 1))
      "Enter" -> liftEffect (preventDefault (KE.toEvent ev)) *> drive Core.GlideStepped
      " " -> liftEffect (preventDefault (KE.toEvent ev)) *> drive Core.GlideStepped
      _ -> pure unit
  -- The drags (Arranging). A handler here reads what only the page can
  -- say (where the pointer is, how big a box is, where the rows are)
  -- and, when the core has taken the grab, listens on the document for
  -- the rest of it: a finger that outruns what it holds still steers
  -- the drag, and a pointer released anywhere at all ends it. A pointer
  -- event is a mouse event, so one pair of handlers covers a mouse, a
  -- finger and a stylus. preventDefault stops a drag being read as a
  -- text selection; touch-action on a handle stops it being read as a
  -- scroll.
  GrabRow i ev -> do
    st <- core
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.drag && RowOps.shown st > 1) do
      liftEffect (preventDefault ev)
      mids <- rowMiddles (RowOps.shown st)
      scroll <- viewScroll
      drive (Core.RowGrabbed i (toNumber (MouseEvent.clientY me)) mids scroll)
      held <- map _.drag core
      when (isJust held) do
        listen DragRow DropRow
        void (H.fork edgeScroll)
  DragRow ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.DragMoved (toNumber (MouseEvent.clientY me)))
  -- Let go. The listeners go here, because only the page holds them;
  -- where the row lands and what MPD is told is the core's.
  DropRow -> unlisten *> drive Core.RowLetGo
  GripKey pos ev -> do
    rows <- map RowOps.shown core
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
  ToggleColumn axis -> drive (Core.ColumnToggled axis)
  GrabCol axis ev -> do
    st <- core
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.colDrag) do
      drive (Core.ColGrabbed axis (toNumber (MouseEvent.clientX me)))
      listen DragCol DropCol
  DragCol ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.ColDragged (toNumber (MouseEvent.clientX me)))
  DropCol -> unlisten *> drive Core.ColLetGo
  ToggleLossless -> drive Core.LosslessToggled
  ResetLibrary -> drive Core.LibraryReset
  GrabDivider divider ev -> do
    st <- core
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.resize) do
      liftEffect (preventDefault ev)
      box <- H.getRef case divider of
        BetweenColumns _ _ -> columnsRef
        UnderColumns -> browserRef
      for_ box \el -> do
        extent <- liftEffect case divider of
          BetweenColumns _ _ -> Element.clientWidth el
          UnderColumns -> Element.clientHeight el
        let
          start = toNumber case divider of
            BetweenColumns _ _ -> MouseEvent.clientX me
            UnderColumns -> MouseEvent.clientY me
        when (extent > 0.0) do
          drive (Core.DividerGrabbed divider start extent)
          listen DragDivider DropDivider
  DragDivider ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.DividerDragged (toNumber (MouseEvent.clientX me)) (toNumber (MouseEvent.clientY me)))
  DropDivider -> unlisten *> drive Core.DividerLetGo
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
  SortBy key -> drive (Core.SortedBy key)
  ToggleProps -> drive Core.PropsToggled
  ToggleProp key -> drive (Core.PropToggled key)
  MoveProp key by -> drive (Core.PropMoved key by)
  ResetPropWidths -> drive Core.PropWidthsReset
  -- An edge of a property's column, grabbed in the heading row: the
  -- width every heading has on the page at this moment goes with it.
  GrabProp key ev -> do
    st <- core
    for_ (MouseEvent.fromEvent ev) \me -> when (isNothing st.propDrag) do
      liftEffect (preventDefault ev)
      box <- H.getRef headRef
      for_ box \el -> do
        cells <- liftEffect (ParentNode.children (Element.toParentNode el) >>= HTMLCollection.toArray)
        rects <- liftEffect (traverse Element.getBoundingClientRect cells)
        drive (Core.PropGrabbed key (toNumber (MouseEvent.clientX me)) (map _.width rects))
        held <- map _.propDrag core
        when (isJust held) (listen DragProp DropProp)
  DragProp ev -> for_ (MouseEvent.fromEvent ev) \me ->
    drive (Core.PropDragged (toNumber (MouseEvent.clientX me)))
  DropProp -> unlisten *> drive Core.PropLetGo
  AddFilter -> drive (Core.SendPressed false)
  PlayFilter -> drive (Core.SendPressed true)
  -- One browser, one vote, per track. The tally is an MPD sticker on the
  -- track's URI, so every page sees the same number without anything on
  -- the player keeping score. Whoever casts the deciding vote is the one
  -- that removes the track, by id rather than by position so a racing
  -- removal cannot take the wrong one, and clears the tally so the track
  -- does not arrive pre-vetoed if somebody queues it again.
  Veto uri songId -> drive (Core.Voted uri songId)
  Boost uri songId -> do
    t <- clockMs
    drive (Core.ClockRead t)
    drive (Core.Boosted uri songId)
  -- The search box (Browsing). Enter's own default, a form submitted,
  -- is stopped here, because only the event can stop it.
  SetQuery q -> drive (Core.QueryTyped q)
  QueryPaused tick -> drive (Core.QueryPaused tick)
  Search ev -> do
    liftEffect (preventDefault ev)
    drive Core.QueryEntered
  ClearQuery -> drive Core.QueryCleared
  PlayStation s -> drive (Core.StationPlayed s.url)
  AddPath p -> do
    t <- clockMs
    drive (Core.ClockRead t)
    drive (Core.PathAdded p)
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
  -- The view only: the row that is playing, put in the middle of the
  -- page's scroller. A row of a long queue far from the screen is drawn
  -- as its place (Near), so the rows round where the view lands are
  -- measured and drawn in full, and the row is put in the middle once
  -- more against their real heights.
  ShowPlaying -> do
    st <- core
    for_ (playingRow st) \i -> do
      centreRow i
      measureQueue
      centreRow i
      measureQueue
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
  -- A coordinator's answer to `clock` goes to the core with when it was
  -- asked and when it came, which only this side can read.
  RoomChunk name serial raw ->
    if String.take 6 raw == "clock " then do
      got <- clockMs
      asked <- H.gets \w -> map _.at (Array.find (\a -> a.name == name) w.wires.clockAsked)
      drive (Core.RoomClock name serial (fromMaybe got asked) got raw)
    else drive (Core.RoomSaid name serial raw)
  RoomAsk name line -> drive (Core.RoomAsked name line)
  RoomBring origin -> drive (Core.RoomBrought origin)
  RoomSilence name -> drive (Core.RoomSilenced name)
  RoomEverywhere -> drive Core.RoomsEverywhere
  RoomZoneLeave name -> drive (Core.RoomZoneLeft name)
  RoomZoneMaster zone raw -> drive (Core.RoomZoneMasterMoved zone raw)
  RoomDeckOpened name serial -> drive (Core.RoomDeckUp name serial)
  RoomDeckClosed name serial -> drive (Core.RoomDeckDown name serial)
  RoomDeckChunk name serial raw -> drive (Core.RoomDeckSaid name serial raw)
  RoomLevel name raw -> drive (Core.RoomLevelMoved name raw)
  RoomLevelDone name -> drive (Core.RoomLevelSettled name)
  RoomCalStart other -> clockMs >>= \at -> drive (Core.RoomCalBegan other at)
  RoomCalTravel raw -> clockMs >>= \at -> drive (Core.RoomCalMoved raw at)
  RoomCalNudge by -> clockMs >>= \at -> drive (Core.RoomCalNudged by at)
  RoomCalStop -> drive Core.RoomCalEnded
  RoomMaster raw -> drive (Core.RoomMasterMoved raw)
  RoomMasterDone -> drive Core.RoomMasterSettled
  RoomTiming name by -> drive (Core.RoomTimingNudged name by)
  RoomPresetName name -> drive (Core.RoomPresetNamed name)
  RoomPresetSave -> drive Core.RoomPresetSaved
  RoomPresetRecall declared name -> drive (Core.RoomPresetRecalled declared name)
  RoomPresetDrop name -> drive (Core.RoomPresetDropped name)
  RoomPresetShow name -> drive (Core.RoomPresetShown name)

-- | The row of the queue that is playing, by its place on the page.
playingRow :: State -> Maybe Int
playingRow st = do
  song <- st.status.song
  Array.findIndex (\r -> r.at == song) (Array.mapWithIndex (\i s -> { at: fromMaybe i s.pos }) st.queue)

-- | Scroll the page so a row of the queue sits in the middle of it.
centreRow :: forall o m. MonadAff m => Int -> M o m Unit
centreRow i = do
  page <- H.getRef pageRef
  row <- H.getRef (rowRef i)
  for_ page \p -> for_ row \r -> liftEffect do
    box <- Element.getBoundingClientRect p
    at <- Element.getBoundingClientRect r
    top <- Element.scrollTop p
    Element.setScrollTop (top + at.top - box.top - (box.height - at.height) / 2.0) p

-- | Which way a key steps the fader, if it is one that does.
faderStep :: String -> Maybe Int
faderStep = case _ of
  "ArrowUp" -> Just 1
  "ArrowRight" -> Just 1
  "ArrowDown" -> Just (-1)
  "ArrowLeft" -> Just (-1)
  _ -> Nothing

-- | Say that one request was refused or failed (Flow.fault).
fault :: forall o m. MonadAff m => String -> M o m Unit
fault = drive <<< Core.Faulted

-- | Carry out one step of the core: write the state it gives, once, which
-- | is one drawing of the page, and then run its commands in order. This
-- | is the only place a message from the player reaches the state.
drive :: forall o m. MonadAff m => Core.Msg -> M o m Unit
drive msg = do
  st <- core
  let
    r = Core.step msg st
  when r.changed (H.modify_ _ { core = r.state })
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
  Core.SendBatch conn req ok lines -> sendBatch conn req ok lines
  Core.RollHues names -> do
    rolls <- liftEffect (traverse (\name -> { name, tries: _ } <$> traverse (\_ -> randomInt 0 359) (Array.range 1 12)) names)
    drive (Core.HuesRolled rolls)
  Core.AskAbout path files sign -> void $ H.fork do
    got <- H.liftAff (Canon.about path files)
    drive (Core.FactsSaid sign got)
  Core.AskLyrics url file -> void $ H.fork do
    got <- H.liftAff (Lrc.fetch url)
    drive (Core.LyricsSaid file got)
  Core.MeasureQueue -> measureQueue
  Core.Connect conn -> connect conn
  Core.ConnectDeck -> do
    path <- map (\st -> st.caps >>= _.volumePath) core
    for_ path connectDeck
  Core.ConnectHelper -> do
    path <- map (\st -> st.caps >>= _.youtubePath) core
    for_ path connectYoutube
  Core.OpenRoom name -> openRoom name
  Core.OpenRoomDeck name -> openRoomDeck name
  Core.CloseRooms -> do
    rooms <- H.gets _.wires.rooms
    for_ rooms \k -> liftEffect (WS.close k.socket)
    decks <- H.gets _.wires.roomDecks
    for_ decks \k -> liftEffect (WS.close k.socket)
    modifyWires _ { rooms = [], roomDecks = [], clockAsked = [] }
  -- To the room's deck, once its socket has opened.
  Core.ToRoomDeck name line -> do
    w <- H.get
    for_ (Rooms.linkOf name w.core) \k -> when k.deckReady $
      for_ (Array.find (\r -> r.name == name && r.serial == k.deckSerial) w.wires.roomDecks) \r ->
        liftEffect (WS.sendString r.socket line)
  -- The room's coordinator is asked for its clock, and when is kept, for
  -- the answer to be placed between the asking and the answer.
  Core.AskClock name -> do
    w <- H.get
    for_ (Rooms.linkOf name w.core) \k -> when k.ready $
      for_ (Array.find (\r -> r.name == name && r.serial == k.serial) w.wires.rooms) \r -> do
        at <- clockMs
        modifyWires \x -> x { clockAsked = Array.snoc (Array.filter (\a -> a.name /= name) x.clockAsked) { name, at } }
        liftEffect (WS.sendString r.socket "clock")
  Core.ToHelper line -> helperSend line
  -- To the room's present socket, once it has opened.
  Core.ToRoom name line -> do
    w <- H.get
    for_ (Rooms.linkOf name w.core) \k -> when k.ready $
      for_ (Array.find (\r -> r.name == name && r.serial == k.serial) w.wires.rooms) \r ->
        liftEffect (WS.sendString r.socket line)
  Core.SaveLock on -> liftEffect (Lock.save on)
  Core.SaveAllowances asks boosts -> liftEffect do
    Bucket.save asksKey asks
    Bucket.save boostsKey boosts
  Core.SaveLayout -> map _.browser core >>= (liftEffect <<< Layout.save)
  Core.LoadPresets -> liftEffect Layout.restorePresets >>= \ps -> drive (Core.RoomPresetsRead ps)
  Core.SavePresets ps -> liftEffect (Layout.savePresets ps)
  Core.SaveTable -> do
    st <- core
    liftEffect (Layout.saveProps { shown: st.props, widths: st.propWidths })

-- | Open a socket to one room's coordinator. This room is reached at
-- | the address the page itself came from, so the panel works however
-- | the page was opened. The others are reached at the host and port
-- | they are declared with, which is how this room's own coordinator
-- | reaches them.
openRoom :: forall o m. MonadAff m => String -> M o m Unit
openRoom name = do
  w <- H.modify \w -> w { wires = w.wires { opened = w.wires.opened + 1 } }
  let
    st = w.core
    serial = w.wires.opened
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
    -- The room's row in the state and its socket in the wires, under
    -- one serial. A room tried again keeps what its deck has said.
    H.modify_ \x -> x
      { core = x.core
          { rooms = case Array.find (\k -> k.name == name) x.core.rooms of
              Just _ -> map (\k -> if k.name == name then k { serial = serial, ready = false, status = Nothing, note = Nothing } else k) x.core.rooms
              Nothing -> Array.snoc x.core.rooms (roomLink name serial)
          }
      , wires = x.wires { rooms = Array.snoc (Array.filter (\k -> k.name /= name) x.wires.rooms) { name, serial, socket } }
      }

-- | Open a socket to one room's deck, for its level: this room's at the
-- | address the page came from, another room's at the host and port it
-- | is declared with, where its nginx serves its deck at /volume.
openRoomDeck :: forall o m. MonadAff m => String -> M o m Unit
openRoomDeck name = do
  w <- H.modify \w -> w { wires = w.wires { opened = w.wires.opened + 1 } }
  let
    st = w.core
    serial = w.wires.opened
    peer = st.caps >>= _.multiroom >>= \mr -> Array.find (\p -> p.name == name) mr.peers
  for_ peer \p -> when (isJust (Rooms.linkOf name st)) do
    url <-
      if Rooms.here st == Just name then liftEffect (socketUrl (fromMaybe "/volume" (st.caps >>= _.volumePath)))
      else liftEffect do
        proto <- window >>= Window.location >>= Location.protocol
        pure ((if proto == "https:" then "wss://" else "ws://") <> p.host <> ":" <> show p.port <> "/volume")
    socket <- liftEffect (WS.create url [])
    let
      from = WS.toEventTarget socket
    void $ H.subscribe $ HQE.eventListener WSE.onOpen from (const (Just (RoomDeckOpened name serial)))
    void $ H.subscribe $ HQE.eventListener WSE.onClose from (const (Just (RoomDeckClosed name serial)))
    void $ H.subscribe $ HQE.eventListener WSE.onMessage from \ev -> do
      me <- ME.fromEvent ev
      text <- hush (runExcept (readString (ME.data_ me)))
      pure (RoomDeckChunk name serial text)
    H.modify_ \x -> x
      { core = x.core { rooms = map (\k -> if k.name == name then k { deckSerial = serial, deckReady = false } else k) x.core.rooms }
      , wires = x.wires { roomDecks = Array.snoc (Array.filter (\k -> k.name /= name) x.wires.roomDecks) { name, serial, socket } }
      }

-- | This page's clock, in milliseconds. Only differences of it are used.
clockMs :: forall o m. MonadAff m => M o m Number
clockMs = liftEffect (JSDate.getTime <$> JSDate.now)

-- | Read which rows of the queue are on screen and tell the core
-- | (Core.RowsSeen): the first row whose box reaches the top of the
-- | page's scroller, the first that starts below its bottom, and the
-- | height of the first. A binary search of the rows' own boxes, so it
-- | is a dozen reads for a thousand rows. Nothing is read unless the
-- | queue is on the page and is long.
measureQueue :: forall o m. MonadAff m => M o m Unit
measureQueue = do
  st <- core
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

-- | Listen on the document for the rest of a drag: every move of the
-- | pointer, and its release or its loss, which both end the drag.
listen :: forall o m. MonadAff m => (Event -> Action) -> Action -> M o m Unit
listen moved ended = do
  doc <- liftEffect (window >>= document)
  let
    target = HTMLDocument.toEventTarget doc
  move <- H.subscribe (HQE.eventListener (EventType "pointermove") target (Just <<< moved))
  up <- H.subscribe (HQE.eventListener (EventType "pointerup") target (const (Just ended)))
  off <- H.subscribe (HQE.eventListener (EventType "pointercancel") target (const (Just ended)))
  modifyWires _ { pointer = [ move, up, off ] }

-- | Stop listening: the drag is over.
unlisten :: forall o m. MonadAff m => M o m Unit
unlisten = do
  subs <- H.gets _.wires.pointer
  for_ subs H.unsubscribe
  modifyWires _ { pointer = [] }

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
  st <- core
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
        when (after /= d.scroll) do
          now <- map _.drag core
          when (map (\x -> { y: x.startY, from: x.from }) now == Just { y: d.startY, from: d.from }) (drive (Core.DragScrolled after))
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
      held <- map (maybe [] _.queued <<< linkOf conn) core
      modifyLink conn _ { queued = [] }
      for_ held \h -> send conn h.req h.line
      drive (Core.Greeted conn (Array.null held))
  | otherwise = do
      w <- H.get
      let
        st = w.core
      block <- case wireOf conn w.wires of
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