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
-- |   Volume.purs   the level asked for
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

import Browse (emptyBrowser, minShare, shiftWidths, shownAxes)
import Caps as Caps
import Data.Array (any, elem, filter, head, length, null, snoc, uncons, (:))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (fromString, toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as Number
import Data.String (joinWith, trim)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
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
import Mpd (PlayState(..))
import Mpd as Mpd
import Facts as Facts
import Layout as Layout
import Lock as Lock
import Marks as Marks
import Net (askCurrent, askQueue, askStatus, browse, connect, connectDeck, connectYoutube, deckSend, linkOf, liveLink, modifyLink, pushLine, queueTouched, refreshAll, send, setLink, softly, takeBlock, takeLines)
import Nick (nicknameFor, roleFromPath)
import Page (render)
import Reorder (dragTarget, edgePull, rowMiddles)
import Rooms as Rooms
import RowOps as RowOps
import Smart as Smart
import Tags as Tags
import Types
  ( Action(..)
  , BarTab(..)
  , BrowseMode(..)
  , Conn(..)
  , Dest(..)
  , Divider(..)
  , M
  , Req(..)
  , Role(..)
  , State
  , View(..)
  , VoiceState(..)
  , Voice
  , arrived
  , browserRef
  , clearConfirmMs
  , colSwapPx
  , faultMs
  , kissFades
  , morphDefaultMs
  , columnsRef
  , headRef
  , holdDelayMs
  , holdEveryMs
  , holdFastAfter
  , holdMostSteps
  , holdStep
  , holdStepFast
  , keepaliveMs
  , offlineNoticeMs
  , pageRef
  , propFloor
  , quietAsk
  , idleCommand
  , initial
  , isQuiet
  , maxVolumeOf
  , searchMinChars
  , searchPauseMs
  , smartPauseMs
  , shownVolume
  , stickerFind
  , stickerName
  , stretchFloor
  , unmuteFloor
  , vetoFind
  , vetoLimit
  , vetoName
  , volumeFloor
  , votersAgainst
  )
import Volume (setVolume)
import Art (artUrl)
import Glides (nextGlide)
import Youtube as Youtube
import Playlists as Playlists
import Props as Props
import Web.DOM.Element as Element
import Web.DOM.HTMLCollection as HTMLCollection
import Web.DOM.ParentNode as ParentNode
import Web.Event.Event (EventType(..), preventDefault)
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
        Tags.dropPending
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
  Tick -> do
    before <- H.get
    let
      -- The host's clock is in the player bar, on every view; a guest's
      -- is on the Now playing card only, so a guest's page does not
      -- re-render once a second for a clock nobody is looking at. Every
      -- list on the page is drawn a slice at a time, so a render is a
      -- few hundred nodes whatever the library holds. Open NowPlaying
      -- asks for `status`, so a guest's clock is right again the moment
      -- it is visible.
      running =
        (before.role == Host || before.view == NowPlaying)
          && before.status.state == Playing
          && isNothing before.seekDraft
          && before.status.duration > 0.0
          && before.status.elapsed < before.status.duration
    when running $
      H.modify_ \st -> st { status = st.status { elapsed = st.status.elapsed + 1.0 } }
    -- What the room hears moves on with the clock until the deck says
    -- otherwise, which it does at least once a second.
    unless (null before.voices) $
      H.modify_ \st -> st { voices = map (\v -> v { elapsed = v.elapsed + 1.0, left = max 0.0 (v.left - 1.0) }) st.voices }
    -- A scan that runs for days changes the "database" subsystem only at
    -- its end, so the count is asked for every ten seconds while it runs.
    -- The counter only turns while a scan is running, which keeps an
    -- idle page from re-rendering on a timer at all.
    when before.status.updating do
      H.modify_ \st -> st { ticks = st.ticks + 1 }
      st <- H.get
      when (st.ticks `mod` 10 == 0) do
        send Cmd RStats "stats"
        when (st.view == Library) $ case st.mode of
          Folders -> browse st.path
          Tags -> Tags.recount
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
        Tags -> showTags
      -- The "Add to" select lists the saved playlists.
      when (st.role == Host) Playlists.refresh
  Measure -> Tags.measure
  Command c -> send Cmd RFire c
  -- Play, pause and anything else that changes what is audible: a cut,
  -- which the deck runs in silence (Net.softly).
  Transport c -> softly [ c ]
  -- Kissaten mode's crossfade knob. A turn is sent to the deck as it is
  -- made, so the next crossfade already has it. The deck keeps it and
  -- tells every page. The knob reports which of its stops it is on.
  SetKissFade raw -> for_ (fromString raw >>= Array.index kissFades) \v -> do
    H.modify_ \s -> s { kiss = s.kiss { fade = v } }
    deckSend ("fade " <> show v)
  -- The key in the middle of the knob steps to the next glide, and round
  -- to the first.
  CycleGlide -> do
    st <- H.modify \s -> s { kiss = s.kiss { glide = nextGlide s.kiss.glide } }
    deckSend ("glide " <> st.kiss.glide)
  -- The change of track is over, unless a later one has replaced it.
  MorphDone key -> H.modify_ \st -> if map _.key st.morph == Just key then st { morph = Nothing } else st
  -- What the deck said: the settings, the level, what the room hears, or
  -- why it refused.
  DeckChunk raw ->
    for_ (String.split (String.Pattern "\n") raw) \l ->
      heard (Array.filter (_ /= "") (String.split (String.Pattern " ") (trim l)))
  SetVolume raw -> for_ (fromString raw) \v -> do
    top <- H.gets maxVolumeOf
    H.modify_ _ { volBeforeMute = Nothing }
    setVolume (clamp volumeFloor top v)
  Nudge by -> do
    st <- H.get
    for_ (shownVolume st) \now -> do
      -- Floored like the bar, so a stepper can never silence the player.
      let
        v = clamp volumeFloor (maxVolumeOf st) (now + by)
      when (v /= now) do
        H.modify_ _ { volBeforeMute = Nothing }
        setVolume v
  VolumeFocus -> do
    st <- H.get
    H.modify_ _ { volText = Just (maybe "" show (shownVolume st)) }
  VolumeText t -> H.modify_ _ { volText = Just t }
  -- Committed on Enter and on leaving the field, not on the change event:
  -- Halogen writes the value property on every render, which clears the
  -- browser's dirty flag, and an input the browser thinks is unmodified
  -- never fires change. Typing a level and pressing Done would have been
  -- silently dropped.
  CommitVolume -> do
    st <- H.get
    H.modify_ _ { volText = Nothing }
    for_ (st.volText >>= (fromString <<< trim)) \typed -> do
      -- A typed zero is a deliberate silence, so it is allowed where the
      -- bar's floor forbids it, and it remembers where to come back to.
      if typed <= 0 then do
        for_ (shownVolume st) \now -> when (now > 0) (H.modify_ _ { volBeforeMute = Just now })
        setVolume 0
      else do
        H.modify_ _ { volBeforeMute = Nothing }
        setVolume (clamp volumeFloor (maxVolumeOf st) typed)
  VolumeKey k -> when (k == "Enter") (handle CommitVolume)
  GrabRow i ev -> do
    st <- H.get
    let
      -- The queue's rows, or the open playlist's: the two are never on
      -- the page at once, and both carry the same row refs.
      rows = shownRows st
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
  DragRow ev -> do
    st <- H.get
    for_ st.drag \d -> for_ (MouseEvent.fromEvent ev) \me ->
      H.modify_ _ { drag = Just (d { y = toNumber (MouseEvent.clientY me) }) }
  DropRow -> do
    st <- H.get
    for_ st.drag \d -> do
      for_ d.subs H.unsubscribe
      H.modify_ _ { drag = Nothing }
      let
        to = dragTarget d
        at j = fromMaybe j (Array.index st.queue j >>= _.pos)
      -- A ticked row takes the other ticked rows with it (RowOps).
      block <- RowOps.dropped d.from to
      unless block case Playlists.editing st of
        Just _ -> Playlists.move d.from to
        Nothing -> when (to /= d.from) do
          -- Shown moved at once, so the row stays where it was dropped
          -- and does not spring back for the moment MPD takes to report
          -- the new order. MPD's own order then replaces the page's.
          H.modify_ \s -> s { queue = renumbered (Playlists.moved d.from to s.queue) }
          queueTouched
          send Cmd RFire ("move " <> show (at d.from) <> " " <> show (at to))
  GripKey pos ev -> do
    st <- H.get
    let
      lastPos = shownRows st - 1
      step to = case Playlists.editing st of
        Just _ -> Playlists.move pos to
        Nothing -> send Cmd RFire ("move " <> show pos <> " " <> show to)
    case KE.key ev of
      "ArrowUp" -> when (pos > 0) do
        liftEffect (preventDefault (KE.toEvent ev))
        RowOps.clear
        step (pos - 1)
      "ArrowDown" -> when (pos < lastPos) do
        liftEffect (preventDefault (KE.toEvent ev))
        RowOps.clear
        step (pos + 1)
      _ -> pure unit
  ToggleMute -> do
    st <- H.get
    for_ (shownVolume st) \now ->
      if now > 0 then do
        H.modify_ _ { volBeforeMute = Just now }
        setVolume 0
      else do
        -- Always restores to something audible. A player left silent with
        -- no earlier level remembered comes back at unmuteFloor rather
        -- than leaving the button doing nothing, which is the dead state
        -- the first version of this had.
        let
          back = clamp volumeFloor (maxVolumeOf st) (fromMaybe unmuteFloor st.volBeforeMute)
        H.modify_ _ { volBeforeMute = Nothing }
        setVolume back
  -- The deck says its settings and the level as soon as a page connects.
  DeckOpened -> H.modify_ \st -> st { deck = map (_ { ready = true }) st.deck }
  -- systemd restarts a deck that stops, within a second; the page tries
  -- again after two.
  DeckClosed -> do
    H.modify_ _ { deck = Nothing, deckLevel = Nothing }
    H.liftAff (delay (Milliseconds 2000.0))
    path <- H.gets (\st -> st.caps >>= _.volumePath)
    for_ path connectDeck
  ArtMissing -> H.modify_ \st -> st { artTry = st.artTry + 1 }
  DragSeek raw -> for_ (Number.fromString raw) \t ->
    H.modify_ _ { seekDraft = Just t }
  CommitSeek raw -> for_ (Number.fromString raw) \t -> do
    H.modify_ \st -> st { seekDraft = Nothing, status = st.status { elapsed = t } }
    -- A seek is a cut from one place in the waveform to another.
    softly [ "seekcur " <> show t ]
  Browse p -> do
    H.modify_ _ { mode = Folders }
    browse p
  SetMode m -> do
    H.modify_ _ { mode = m }
    st <- H.get
    case m of
      Folders -> browse st.path
      Tags -> showTags
  -- The press that ends a drag of the button is not a toggle.
  ToggleColumn axis -> do
    moved <- H.gets _.colMoved
    unless moved (Tags.toggleColumn axis *> saveLayout)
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
        Tags.reorderColumns
        saveLayout
        -- The browser sends a click after the release; by now it has.
        H.liftAff (delay (Milliseconds 80.0))
        H.modify_ _ { colMoved = false }
  ToggleLossless -> Tags.toggleLossless *> saveLayout
  ResetLibrary -> do
    -- Reset also asks the catalog again, if it had stopped answering.
    H.modify_ \s -> s { query = "", queryTick = s.queryTick + 1, catalogDown = false }
    Tags.reset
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
        Tags.measure
  DropDivider -> do
    st <- H.get
    for_ st.resize \r -> do
      for_ r.subs H.unsubscribe
      H.modify_ _ { resize = Nothing }
      Tags.measure
      saveLayout
  Choose axis v ev -> Tags.choose axis v ev
  ClearColumn axis -> Tags.clearColumn axis
  JumpTo axis l -> Tags.jumpTo axis l
  ChooseTrack row ev -> Tags.chooseTrack row ev
  ClearTracks -> Tags.clearPicked
  PickAllTracks -> Tags.pickAll
  TrackKey ev -> Tags.trackKey ev
  Scrolled axis ev -> Tags.scrolled axis ev
  ScrolledTracks ev -> Tags.scrolledTracks ev
  -- The press that ends a drag of a column's edge is not a sort.
  SortBy key -> do
    moved <- H.gets _.propMoved
    unless moved (Tags.sortBy key)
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
  Veto uri songId -> do
    st <- H.get
    let
      voters = votersAgainst st uri
      me = st.nickname
      updated = if elem me voters then voters else snoc voters me
    when (not (elem me voters)) do
      send Cmd RFire ("sticker set song " <> Mpd.quote uri <> " " <> vetoName <> " " <> Mpd.quote (joinWith "," updated))
      H.modify_ \s -> s { vetoes = (Tuple uri (joinWith "," updated)) : filter (\(Tuple u _) -> u /= uri) s.vetoes }
    when (length updated >= vetoLimit st) do
      -- Every copy of this track goes, because the tally is per URI and
      -- leaving a second copy queued would make the vote meaningless.
      for_ (filter (\q -> q.file == uri) st.queue) \q ->
        for_ q.id \i -> send Cmd RFire ("deleteid " <> show i)
      for_ songId \i -> when (not (any (\q -> q.file == uri) st.queue)) (send Cmd RFire ("deleteid " <> show i))
      send Cmd RFire ("sticker delete song " <> Mpd.quote uri <> " " <> vetoName)
      H.modify_ \s -> s { vetoes = filter (\(Tuple u _) -> u /= uri) s.vetoes }
  -- The search narrows the columns and the list as it is typed, once
  -- typing pauses. Each keystroke takes a number; a pause applies the
  -- search only if no keystroke came after the one it was waiting on.
  SetQuery q -> do
    st <- H.modify \s -> s { query = q, queryTick = s.queryTick + 1 }
    let
      tick = st.queryTick
    void $ H.fork do
      H.liftAff (delay (Milliseconds searchPauseMs))
      handle (QueryPaused tick)
  QueryPaused tick -> do
    st <- H.get
    when (tick == st.queryTick) (Tags.commitQuery (typedQuery false st.query))
  -- Enter applies whatever is there, however short, at once.
  Search ev -> do
    liftEffect (preventDefault ev)
    st <- H.modify \s -> s { queryTick = s.queryTick + 1 }
    Tags.commitQuery (typedQuery true st.query)
  ClearQuery -> do
    H.modify_ \s -> s { query = "", queryTick = s.queryTick + 1 }
    Tags.commitQuery Nothing
  PlayStation s -> softly [ "clear", "add " <> Mpd.quote s.url, "play" ]
  AddPath p -> do
    st <- H.get
    case st.dest of
      -- Host only: a guest has no "Add to" select and no playlists.
      ToPlaylist n | st.role == Host -> do
        send Cmd RFire ("playlistadd " <> Mpd.quote n <> " " <> Mpd.quote p)
        H.modify_ _ { libNote = Just ("Added " <> Mpd.basename p <> " to the playlist " <> n <> ".") }
      _ -> send Cmd RFire ("add " <> Mpd.quote p)
    when (st.role == Guest) do
      -- Attribution, on the file itself. For a folder MPD has no single
      -- URI to sticker, so a folder appended by a guest is unattributed.
      send Cmd RFire ("sticker set song " <> Mpd.quote p <> " " <> stickerName <> " " <> Mpd.quote st.nickname)
      H.modify_ \s -> s { addedBy = (Tuple p st.nickname) : s.addedBy }
      -- The one transport command a guest can cause: a silent player
      -- starts when a guest adds something to it.
      when (st.status.state == Stopped) (softly [ "play" ])
  PlayPath p -> softly [ "clear", "add " <> Mpd.quote p, "play" ]
  PlayPos n -> softly [ "play " <> show n ]
  -- By the row's index on the page. The row leaves the page at once and
  -- MPD is told to delete that song by its id, which names the same
  -- queue entry whatever has moved since the page last read the queue.
  -- Deleting by position was a count taken from a list that the delete
  -- before it had already shortened.
  DeletePos i -> do
    st <- H.get
    -- The ticks were of places, and every place after this one moves.
    RowOps.clear
    for_ (Array.index st.queue i) \song -> do
      H.modify_ \s -> s
        { queue = renumbered (fromMaybe s.queue (Array.deleteAt i s.queue))
        , status = s.status { queueLength = max 0 (s.status.queueLength - 1) }
        }
      queueTouched
      let
        line = case song.id of
          Just id -> "deleteid " <> show id
          Nothing -> "delete " <> show (fromMaybe i song.pos)
      -- Removing the track that is playing cuts it off, so that one
      -- removal is eased. The rest change nothing anyone can hear.
      if song.pos == st.status.song && st.status.state == Playing then softly [ line ]
      else send Cmd RFire line
  ClearQueue -> do
    st <- H.get
    case st.clearArmed of
      Just _ -> do
        H.modify_ _ { clearArmed = Nothing }
        softly [ "clear" ]
      Nothing -> do
        let
          press = st.clearTick + 1
        H.modify_ _ { clearArmed = Just press, clearTick = press }
        void $ H.fork do
          H.liftAff (delay (Milliseconds clearConfirmMs))
          handle (ClearDisarm press)
  ClearDisarm press -> do
    armed <- H.gets _.clearArmed
    when (armed == Just press) (H.modify_ _ { clearArmed = Nothing })
  UpdateLibrary -> send Cmd RFire "update"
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
  PlRemove i -> RowOps.clear *> Playlists.remove i
  PlPlayFrom name row -> Playlists.playFrom name row
  PickRow row ev -> RowOps.pick row ev
  PickAllRows -> RowOps.pickAll
  ClearRows -> RowOps.clear
  RemovePicked -> RowOps.removePicked
  MovePicked code -> RowOps.movePicked code
  ToggleLock -> do
    st <- H.modify \s -> s { locked = not s.locked }
    liftEffect (Lock.save st.locked)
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
  -- Previous or next, pressed. Nothing happens yet: a release inside
  -- holdDelayMs is a skip (SkipClick), and a press that lasts longer
  -- starts to scrub.
  HoldStart dir -> do
    st <- H.modify \s -> s
      { holdTick = s.holdTick + 1
      , hold = Just { dir, press: s.holdTick + 1, seeking: false, steps: 0 }
      , swallow = false
      }
    let
      press = st.holdTick
    void $ H.fork do
      H.liftAff (delay (Milliseconds holdDelayMs))
      scrub press
  -- Released, or the pointer left the button. The release of a press
  -- that scrubbed is followed by a click, which must not also skip.
  HoldEnd -> do
    st <- H.get
    H.modify_ \s -> case s.hold of
      Just h -> s { hold = Nothing, swallow = h.seeking }
      Nothing -> s
    -- The scrub was silent (scrub, below). Land where it stopped, and
    -- let the deck bring the level back once MPD is playing from there.
    for_ st.hold \h -> when h.seeking do
      softly [ "seekcur " <> show st.status.elapsed ]
      deckSend "release"
  SkipClick dir -> do
    st <- H.get
    if st.swallow then H.modify_ _ { swallow = false }
    else softly [ if dir < 0 then "previous" else "next" ]
  SetBarTab t -> H.modify_ _ { barTab = t }
  -- The deck holds the mode, so the switch asks it and the bar changes
  -- when the deck says so, on every page at once. A host with no deck
  -- (the null output) has nothing to fade, and the switch changes only
  -- how this page adds from the library.
  ToggleAlbumMode -> do
    st <- H.get
    case st.deck of
      Just k | k.ready -> deckSend ("kissaten " <> (if st.albumMode then "0" else "1"))
      _ -> modeShown (not st.albumMode)
  SetDest raw -> H.modify_ _ { dest = if raw == "" then ToQueue else ToPlaylist raw, libNote = Nothing }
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

-- | A queue with every row's position set to where it now sits, after
-- | the page has moved or removed one itself.
renumbered :: Array Mpd.Song -> Array Mpd.Song
renumbered = Array.mapWithIndex \i s -> s { pos = Just i }

-- | One line from the deck, as its words (nix/module/volume.nix lists
-- | them).
heard :: forall o m. MonadAff m => Array String -> M o m Unit
heard = case _ of
  [ "settings", on, fade, glide ] ->
    case fromString on, fromString fade of
      Just k, Just f -> do
        H.modify_ _ { kiss = { fade: f, glide } }
        modeShown (k == 1)
      _, _ -> pure unit
  words | Array.head words == Just "voices" ->
    H.modify_ _ { voices = voicesOf (Array.drop 1 words) }
  [ "level", target, sounding, cutting ] ->
    case fromString target, fromString sounding of
      Just t, Just s -> H.modify_ \st ->
        let
          -- The cap stays where the hand put it until the deck has
          -- taken that level as its target.
          done = not st.volSending && arrived st.volDraft (Just t)
        in
          st
            { deckLevel = Just { target: t, sounding: s, cutting: cutting == "1" }
            , volDraft = if done then Nothing else st.volDraft
            , volSent = if done then Nothing else st.volSent
            }
      _, _ -> pure unit
  -- A cut MPD refused, or one the deck could not run. MPD's own refusal
  -- reads as it would have on the command connection.
  words | Array.head words == Just "err" ->
    fault (joinWith " " (Array.drop 1 words))
  _ -> pure unit

-- | The deck's voices line, after its first word: six words to a sound
-- | (packages/nixtune-deck, Requests.hs).
voicesOf :: Array String -> Array Voice
voicesOf ws = case Array.take 6 ws of
  [ i, el, dur, st, fade, left ] ->
    case fromString i, fromString el, fromString dur, stateOf st, fromString fade, fromString left of
      Just id, Just e, Just d, Just state, Just f, Just l ->
        { id, elapsed: ms e, duration: if d < 0 then 0.0 else ms d, state, fade: ms f, left: ms l } : voicesOf (Array.drop 6 ws)
      _, _, _, _, _, _ -> []
  _ -> []
  where
  ms n = toNumber n / 1000.0
  stateOf = case _ of
    "in" -> Just Coming
    "out" -> Just Going
    "on" -> Just Steady
    _ -> Nothing

-- | How long the player's change to a new track takes: as long as the
-- | crossfade still has to run, as the deck says it (the longer of what
-- | is left of the new track's fade in and the old one's fade out), or a
-- | short default when it has said nothing.
morphMs :: State -> Int -> Int
morphMs st id =
  let
    coming = map _.left (filter (\v -> v.id == id && v.state == Coming) st.voices)
    going = map _.left (filter (\v -> v.id /= id && v.state == Going) st.voices)
    longest = Array.foldl max 0.0 (coming <> going)
  in
    if longest > 0.0 then clamp 300 12000 (Int.round (longest * 1000.0)) else morphDefaultMs

-- | Kissaten mode on or off, as shown. The bar's third tab holds the fade
-- | controls and goes with them.
modeShown :: forall o m. MonadAff m => Boolean -> M o m Unit
modeShown on = do
  st <- H.modify _ { albumMode = on }
  when (not on && st.barTab == TabKiss) (H.modify_ _ { barTab = TabVolume })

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

-- | One step of a scrub, and the next one after it, for as long as the
-- | press that started it is still down.
scrub :: forall o m. MonadAff m => Int -> M o m Unit
scrub press = do
  st <- H.get
  for_ st.hold \h -> when (h.press == press) do
    let
      seekable = st.status.duration > 0.0 && st.status.state /= Stopped
      by = (if h.steps >= holdFastAfter then holdStepFast else holdStep) * toNumber h.dir
      last = max 0.0 (st.status.duration - 1.0)
      to = clamp 0.0 last (st.status.elapsed + by)
      -- A scrub that has reached the end it is heading for has nowhere
      -- to go, and one that has gone on for holdMostSteps is one whose
      -- release was lost (a phone that dropped the touch). Either ends
      -- as a release would, so a scrub always ends.
      atEnd = if h.dir > 0 then st.status.elapsed >= last else st.status.elapsed <= 0.0
      over = atEnd || h.steps >= holdMostSteps
    if seekable && not over then do
      H.modify_ \s -> s
        { hold = Just (h { seeking = true, steps = h.steps + 1 })
        , status = s.status { elapsed = to }
        }
      -- A scrub is a run of cuts, several a second. It is done in
      -- silence: the first step tells the deck to hold the level down
      -- after its cuts, every step is a cut, and the release lets the
      -- level come back (HoldEnd).
      when (h.steps == 0) (deckSend "hold")
      softly [ "seekcur " <> show to ]
      H.liftAff (delay (Milliseconds holdEveryMs))
      scrub press
    else when h.seeking (handle HoldEnd)

-- | How many rows the reorderable list on screen has: the open
-- | playlist's while one is open, the queue's otherwise.
shownRows :: State -> Int
shownRows st = case Playlists.editing st of
  Just _ -> length st.plSongs
  Nothing -> length st.queue

-- | The tag browser has just come on screen. Its columns were fetched at
-- | startup, so this usually asks for nothing; a page whose fetch never
-- | happened (the library connection came up after the stamp) asks now.
-- | Either way the new elements are put where the state says they were
-- | and measured.
showTags :: forall o m. MonadAff m => M o m Unit
showTags = do
  st <- H.get
  when (null st.browser.artist.values && not st.browser.artist.pending) Tags.reload
  Tags.sync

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
            Tags -> Tags.reload
  | otherwise = do
      st <- H.get
      block <- case linkOf conn st of
        Just k -> liftEffect (takeBlock k)
        Nothing -> pure []
      case conn of
        Idle -> do
          changed block
          send Idle RFire (idleCommand (withDeck st))
        _ -> case uncons (maybe [] _.asked (linkOf conn st)) of
          Nothing -> pure unit
          Just { head: req, tail } -> do
            modifyLink conn _ { asked = tail }
            -- A missing sticker is reported by MPD as an error; it is
            -- the normal state of a track nobody attributed.
            when (Mpd.isError l && not (isQuiet req)) (fault l)
            if Mpd.isError l then failed req else reply req block

-- | A request MPD refused. Whatever was waiting on its reply stops
-- | waiting.
failed :: forall o m. MonadAff m => Req -> M o m Unit
failed = case _ of
  RStatus -> H.modify_ _ { statusAsk = quietAsk }
  RCurrent -> H.modify_ _ { currentAsk = quietAsk }
  RQueue -> H.modify_ _ { queueAsk = quietAsk }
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

-- | The idle connection's reply: which subsystems changed. `status` is
-- | read after every report and the current song after a change of the
-- | player or the queue, each one read in flight at a time, so a burst of
-- | reports costs two reads and not two per report.
changed :: forall o m. MonadAff m => Array String -> M o m Unit
changed block = do
  askStatus
  when (elem "changed: player" block || elem "changed: playlist" block) askCurrent
  st <- H.get
  when (elem "changed: playlist" block && st.view == Queue) askQueue
  when (elem "changed: sticker" block && st.view == Queue) do
    send Cmd RStickers stickerFind
    send Cmd RVetoes vetoFind
  -- A vote removes a track, so a guest watching the queue needs the
  -- playlist back even though the page's own tab is what gates the
  -- fetch above.
  when (elem "changed: playlist" block && st.view == Queue) (send Cmd RVetoes vetoFind)
  -- A playlist's colour or rule is a sticker, and another page may
  -- have just set one.
  when (elem "changed: sticker" block && st.role == Host && (st.view == Queue || st.view == Library)) Marks.refresh
  -- Every stored playlist command raises this, from this page or any
  -- other, so the saved list and the open playlist are only ever what
  -- MPD has on disk.
  when (elem "changed: stored_playlist" block && (st.view == Queue || st.view == Library) && st.role == Host) Playlists.refresh
  when (elem "changed: database" block || elem "changed: update" block) do
    -- Only the folder tree is refreshed here. The tag columns follow
    -- the database stamp that this `stats` carries, so reloading them
    -- here as well would fetch the artist list twice for one rescan.
    send Cmd RStats "stats"
    when (st.view == Library && st.mode == Folders) (browse st.path)

-- | A command connection's reply, read against what was asked.
reply :: forall o m. MonadAff m => Req -> Array String -> M o m Unit
reply req block = case req of
  -- A status that something has overtaken is still shown: it is a true
  -- picture a moment old, and the read that follows replaces it.
  RStatus -> do
    let
      status = Mpd.parseStatus block
      -- On a host with no deck the draft is cleared when MPD reports the
      -- level asked for, once the sender has stopped. With a deck the
      -- deck's own report clears it (Main.heard).
      done st = isNothing st.deck && not st.volSending && arrived st.volDraft status.volume
    again <- H.gets _.statusAsk.again
    H.modify_ \st ->
      st
        { status = status
        , volDraft = if done st then Nothing else st.volDraft
        , volSent = if done st then Nothing else st.volSent
        , statusAsk = quietAsk
        }
    when again askStatus
  RCurrent -> do
    let
      cur = head (Mpd.parseSongs block)
    before <- H.get
    again <- H.gets _.currentAsk.again
    H.modify_ \st ->
      st
        { current = cur
        , artTry = if map _.file cur == map _.file st.current then st.artTry else 0
        , currentAsk = quietAsk
        }
    -- A new track: the player turns from the old one to it, in the time
    -- the crossfade into it takes.
    case before.current, cur of
      Just old, Just new | old.file /= new.file || old.id /= new.id -> do
        let
          ms = morphMs before (fromMaybe 0 new.id)
          key = before.morphTick + 1
          sweep =
            if before.status.duration > 0.0 then clamp 0.0 1.0 (before.status.elapsed / before.status.duration)
            else 0.0
        H.modify_ _
          { morph = Just { title: Mpd.songTitle old, line: Mpd.songLine old, art: artUrl before, sweep, ms, key }
          , morphTick = key
          }
        void $ H.fork do
          H.liftAff (delay (Milliseconds (toNumber (ms + 200))))
          handle (MorphDone key)
      _, _ -> pure unit
    when again askCurrent
    queueOpen <- H.gets \st -> st.view == Queue
    when queueOpen Facts.refresh
  -- A reply that something has overtaken is not shown: the read that
  -- follows it is already owed, and showing this one would put back a
  -- row the page has just removed until that read took it out again.
  RQueue -> do
    again <- H.gets _.queueAsk.again
    H.modify_ \st ->
      let
        queue = if again then st.queue else Mpd.parseSongs block
      in
        st
          { queue = queue
          -- A ticked row stays ticked wherever it now is.
          , rowPicks = if isJust (Playlists.editing st) then st.rowPicks else RowOps.requeued st.queue queue st.rowPicks
          , queueAsk = quietAsk
          }
    when again askQueue
    -- The tempo and key of whatever is queued now (Facts).
    unless again Facts.refresh
  RStats -> do
    before <- H.gets _.dbStamp
    let
      stats = Mpd.parseStats block
    H.modify_ _ { songs = stats.songs, dbStamp = stats.stamp }
    Tags.setLibraryCount stats.songs
    -- The index is fetched as soon as the stamp is known, not when the
    -- Library tab is first opened, so the column is already there when
    -- it is. On a warm cache this costs nothing at all.
    when (stats.stamp /= before) do
      mode <- H.gets _.mode
      when (mode == Tags) Tags.reload
  RBrowse p -> H.modify_ _ { path = p, entries = Mpd.parseEntries block }
  RStickers -> H.modify_ _ { addedBy = Mpd.parseStickers block }
  RVetoes -> H.modify_ _ { vetoes = Mpd.parseStickers block }
  RTagValues axis gen -> Tags.tagValues axis gen block
  RTrackCount gen -> Tags.trackCount gen block
  RTracks w -> Tags.tracks w block
  -- An OK is the answer; the reply's rows do not matter.
  RProbe -> Tags.modifyBrowser _ { regex = true }
  RSaved -> Playlists.savedReply block
  RPlaylistSongs n -> Playlists.songsReply n block
  RAlbum w -> Tags.albumReply w block
  RHues -> Marks.huesReply block
  RRules -> Marks.rulesReply block
  RFiles names -> Marks.filesReply names block
  RQuietly -> pure unit
  RFire -> pure unit

-- | What the search box holds, as a search: trimmed, and Nothing when it
-- | is empty or, unless Enter was pressed, shorter than searchMinChars.
typedQuery :: Boolean -> String -> Maybe String
typedQuery enter raw =
  let
    q = trim raw
  in
    if q == "" then Nothing
    else if enter || length (toCharArray q) >= searchMinChars then Just q
    else Nothing