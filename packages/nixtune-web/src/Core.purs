-- | What the page does, as a function.
-- |
-- | `step` takes one message and the page's state and gives back the next
-- | state and a list of commands. It reads no clock, touches no socket
-- | and no element, and starts nothing. Main.drive is the one place that
-- | carries a step out: it writes the state once, which is one drawing of
-- | the page, and then runs the commands in order.
-- |
-- | Before this the same rules were written inside the Halogen handlers,
-- | where reading the state, writing it, sending to MPD and waiting were
-- | interleaved. A rule could only be tried by running a browser against
-- | a player, so most never were, and one reply wrote the state two or
-- | three times and drew the page as often. Here each rule is a function
-- | named for the message it answers, and test/CoreSpec.purs tries each
-- | one with no browser and no player.
-- |
-- |   Flow    the messages, the commands, and what a rule is written with
-- |   Heard   what the player and the deck say, and the second's tick
-- |   Deeds   what the listener does: the transport, the level, the seek
-- |           bar, a held skip button, rows of the queue and a playlist
-- |   Browsing  the library: its columns, its track list, its search
-- |   Sending   the library's tracks sent to the queue or a playlist
-- |   Saved     the saved playlists, their colours, rules and files
-- |   Builder   the smart playlist builder
-- |
-- |   Links     connections greeting and going, and what a view reads
-- |             when it opens
-- |   Facts     what the catalog knows of the queue's tracks
-- |   Near      which rows of a long queue are drawn in full
-- |   Youtube   the YouTube box
-- |   Rooms     the rooms
-- |   Arranging the start; a row carried; the library's columns, their
-- |             order and widths; the dividers; the track table's
-- |             columns
-- |
-- | Not here, and not meant to be: what only a browser can do. Main
-- | opens the sockets and reads replies off them (Net), reads the page
-- | (where a list has scrolled to, how tall a row is, where the pointer
-- | is), listens on the document for the length of a drag, and writes
-- | the arrangement to the browser's store when asked. Each of those
-- | either gives the core a message or runs one of its commands.
module Core
  ( module Flow
  , module Heard
  , step
  ) where

import Prelude

import Browsing as Browsing
import Builder as Builder
import Control.Monad.State (execState, gets, modify_)
import Data.Maybe (Maybe(..))
import Deeds as Deeds
import Facts as Facts
import Arranging as Arranging
import Flow (Command(..), Fetch, Flow, Msg(..), RuleFor(..), Step, change, fault)
import Heard (morphMs, voicesOf)
import Links as Links
import Lyrics as Lyrics
import Near as Near
import Rooms as Rooms
import Saved as Saved
import Sending as Sending
import Youtube as Youtube
import Heard (answered, deck, deckDown, deckRetry, deckUp, refused, second, told) as H
import Types as T

-- | One message, carried through.
step :: Msg -> T.State -> Step
step msg st0 = execState (rule msg) { state: st0, changed: false, commands: [] }

-- | The rule for each message.
rule :: Msg -> Flow Unit
rule = case _ of
  Told block -> H.told block
  Answered req block -> H.answered req block
  Refused req -> H.refused req
  Deck ws -> H.deck ws
  Second -> H.second
  DeckUp -> H.deckUp
  DeckDown -> H.deckDown
  DeckRetry -> H.deckRetry
  Line l -> Deeds.line l
  Transported c -> Deeds.transported c
  StationPlayed url -> Deeds.stationPlayed url
  PathPlayed p -> Deeds.pathPlayed p
  RowPlayed n -> Deeds.rowPlayed n
  PathAdded p -> Deeds.pathAdded p
  RowRemoved i -> Deeds.rowRemoved i
  ClearPressed -> Deeds.clearPressed
  ClearDue press -> Deeds.clearDue press
  Voted uri id -> Deeds.voted uri id
  LoopStepped -> Deeds.loopStepped
  FadeStop stop -> Deeds.fadeStop stop
  GlideStepped -> Deeds.glideStepped
  CurveGrabbed x -> Deeds.curveGrabbed x
  CurveMoved x -> Deeds.curveMoved x
  CurveLetGo -> Deeds.curveLetGo
  ModeToggled -> Deeds.modeToggled
  TurnOver key -> Deeds.turnOver key
  FaderGrabbed x width -> Deeds.faderGrabbed x width
  FaderMoved x fine -> Deeds.faderMoved x fine
  FaderLetGo -> Deeds.faderLetGo
  FaderStepped dir -> Deeds.faderStepped dir
  FaderWheeled px -> Deeds.faderWheeled px
  MuteToggled -> Deeds.muteToggled
  LevelDue -> Deeds.levelDue
  SeekDragged raw -> Deeds.seekDragged raw
  SeekCommitted raw -> Deeds.seekCommitted raw
  HoldBegan dir -> Deeds.holdBegan dir
  ScrubDue press -> Deeds.scrubDue press
  HoldEnded -> Deeds.holdEnded
  SkipPressed dir -> Deeds.skipPressed dir
  RowTicked row shift -> Deeds.rowTicked row shift
  AllTicked -> Deeds.allTicked
  TicksCleared -> Deeds.ticksCleared
  TickedRemoved -> Deeds.tickedRemoved
  TickedMoved code -> Deeds.tickedMoved code
  RowGrabbed i y mids scroll -> Arranging.rowGrabbed i y mids scroll
  DragMoved y -> Deeds.dragMoved y
  DragScrolled to -> Arranging.dragScrolled to
  RowLetGo -> Arranging.rowLetGo
  RowDropped from to -> Deeds.rowDropped from to
  RowStepped pos to -> Deeds.rowStepped pos to
  LockToggled -> Deeds.lockToggled
  BarTabSet t -> Deeds.barTabSet t
  DestSet raw -> Deeds.destSet raw
  ArtMissed -> Deeds.artMissed
  ValueChosen axis v shift extend -> Browsing.valueChosen axis v shift extend
  ColumnCleared axis -> Browsing.columnCleared axis
  LetterJumped axis l -> Browsing.letterJumped axis l
  ColumnToggled axis -> Arranging.columnPressed axis
  ColumnsReordered -> Browsing.columnsReordered
  LosslessToggled -> Arranging.losslessPressed
  LibraryReset -> Browsing.libraryReset
  QueryTyped q -> Browsing.queryTyped q
  QueryPaused tick -> Browsing.queryPaused tick
  QueryEntered -> Browsing.queryEntered
  QueryCleared -> Browsing.queryCleared
  SortedBy key -> Arranging.headingPressed key
  TrackChosen row shift extend -> Browsing.trackChosen row shift extend
  TracksUnpicked -> Browsing.tracksUnpicked
  AllTracksPicked -> Browsing.allTracksPicked
  ColumnSeen axis top height -> Browsing.columnSeen axis top height
  TracksSeen top height -> Browsing.tracksSeen top height
  ColumnAt axis top -> Browsing.columnAt axis top
  ListsMeasured cols list -> Browsing.listsMeasured cols list
  TagsShown -> Browsing.tagsShown
  ColumnsWanted -> Browsing.columnsWanted
  ColumnWanted store axis -> Browsing.columnWanted store axis
  TracksWanted -> Browsing.tracksWanted
  Settle -> Browsing.settle
  StoreSaid axis hit -> Browsing.storeSaid axis hit
  CatalogSaid w got -> Browsing.catalogSaid w got
  LibraryDropped -> Browsing.libraryDropped
  SendPressed play -> Sending.sendPressed play
  CatalogTracks w got -> Sending.catalogTracks w got
  ReleasesSaid w songs answer -> Sending.releasesSaid w songs answer
  FetchFailed -> Sending.fetchFailed
  PaneSet p -> Saved.paneSet p
  PlaylistsWanted -> Saved.refresh
  SaveNameTyped t -> Saved.saveNameTyped t
  QueueSaved -> Saved.queueSaved
  RenameTyped t -> Saved.renameTyped t
  PlaylistRenamed -> Saved.renamed
  PlaylistPlayed n -> Saved.played n
  PlaylistAdded n -> Saved.added n
  QueueAppendedTo n -> Saved.queueAppendedTo n
  PlaylistDeleted n -> Saved.deleted n
  PlaylistRowRemoved i -> Saved.rowRemoved i
  PlaylistPlayedFrom n row -> Saved.playedFrom n row
  ArmDue press -> Saved.armDue press
  HuesRolled rolls -> Saved.huesRolled rolls
  RuleSet field v -> Builder.ruleSet field v
  RuleFlipped field -> Builder.ruleFlipped field
  KeyPressed k -> Builder.keyPressed k
  ShapeLaid id -> Builder.shapeLaid id
  KeysCleared -> Builder.keysCleared
  RulePaused tick -> Builder.rulePaused tick
  RuleRun -> Builder.ruleRun
  RuleNamed v -> Builder.ruleNamed v
  RuleSaved -> Builder.ruleSaved
  RuleQueued play -> Builder.ruleQueued play
  RuleOpened n -> Builder.ruleOpened n
  RuleRebuilt n -> Builder.ruleRebuilt n
  RuleSaid what got -> Builder.ruleSaid what got
  Faulted why -> fault why
  -- So until it stops being so: taken away by the greeting of the
  -- connection that comes back (Main.finished), not by a timer.
  Standing why -> change \s -> s { error = Just why, errorTick = s.errorTick + 1 }
  NoticeDismissed -> change _ { error = Nothing }
  -- A timer for a notice that a later one has replaced does nothing.
  NoticeDue tick -> do
    now <- gets _.state.errorTick
    when (tick == now) (change _ { error = Nothing })
  Greeted conn idle -> Links.greeted conn idle
  Dropped conn -> Links.dropped conn
  LinkChecked conn -> Links.linkChecked conn
  Reconnect conn -> Links.reconnect conn
  KeptAlive -> Links.keptAlive
  ViewOpened v -> Links.viewOpened v
  FolderOpened p -> Links.folderOpened p
  ModeSet m -> Links.modeSet m
  Resized -> Links.resized
  FactsSaid sign got -> Facts.said sign got
  LyricsSaid file got -> Lyrics.said file got
  LyricsAgain file -> Lyrics.again file
  ClockRead t -> modify_ \r -> r { state = r.state { nowMs = t } }
  AllowancesRestored asks boosts -> change _ { asks = asks, boosts = boosts }
  Boosted file id -> Deeds.boosted file id
  RowsSeen first last height -> Near.rowsSeen first last height
  Began s -> Arranging.began s
  ColGrabbed axis x -> Arranging.colGrabbed axis x
  ColDragged x -> Arranging.colDragged x
  ColLetGo -> Arranging.colLetGo
  ColClickPassed -> Arranging.colClickPassed
  DividerGrabbed d start extent -> Arranging.dividerGrabbed d start extent
  DividerDragged x y -> Arranging.dividerDragged x y
  DividerLetGo -> Arranging.dividerLetGo
  PropsToggled -> Arranging.propsToggled
  PropToggled key -> Arranging.propToggled key
  PropMoved key by -> Arranging.propMoved key by
  PropWidthsReset -> Arranging.propWidthsReset
  PropGrabbed key x widths -> Arranging.propGrabbed key x widths
  PropDragged x -> Arranging.propDragged x
  PropLetGo -> Arranging.propLetGo
  PropClickPassed -> Arranging.propClickPassed
  YtTyped t -> Youtube.typed t
  YtSubmitted -> Youtube.submitted
  YtUp -> Youtube.up
  YtDown -> Youtube.down
  YtSaid raw -> Youtube.said raw
  HelperRetry -> Youtube.retry
  RoomUp name serial -> Rooms.up name serial
  RoomDown name serial -> Rooms.down name serial
  RoomRetry name serial -> Rooms.retry name serial
  RoomSaid name serial raw -> Rooms.said name serial raw
  RoomAsked name line -> Rooms.asked name line
  RoomBrought origin -> Rooms.brought origin
  BringDue origin source -> Rooms.bringDue origin source
  RoomSilenced name -> Rooms.silenced name
  RoomArmDue press -> Rooms.armDue press
  RoomsEverywhere -> Rooms.everywhere
  RoomZoneLeft name -> Rooms.zoneLeft name
  RoomZoneMasterMoved zone raw -> Rooms.zoneMasterMoved zone raw
  RoomsForgotten -> Rooms.forgotten
  RoomDeckUp name serial -> Rooms.deckUp name serial
  RoomDeckDown name serial -> Rooms.deckDown name serial
  RoomDeckRetry name serial -> Rooms.deckRetry name serial
  RoomDeckSaid name serial raw -> Rooms.deckSaid name serial raw
  RoomLevelMoved name raw -> Rooms.levelMoved name raw
  RoomLevelSettled name -> Rooms.levelSettled name
  RoomCalBegan other at -> Rooms.calBegan other at
  RoomCalMoved raw at -> Rooms.calMoved raw at
  RoomCalNudged by at -> Rooms.calNudged by at
  RoomCalEnded -> Rooms.calEnded
  RoomCalBeat beat -> Rooms.calBeat beat
  RoomClock name serial asked got raw -> Rooms.clock name serial asked got raw
  RoomMasterMoved raw -> Rooms.masterMoved raw
  RoomMasterSettled -> Rooms.masterSettled
  RoomTimingNudged name by -> Rooms.timingNudged name by
  RoomPresetsRead ps -> Rooms.presetsRead ps
  RoomPresetNamed name -> Rooms.presetNamed name
  RoomPresetSaved -> Rooms.presetSaved
  RoomPresetRecalled declared name -> Rooms.presetRecalled declared name
  RoomPresetDropped name -> Rooms.presetDropped name
  RoomPresetShown name -> Rooms.presetShown name
