-- | What a step of the core is made of: the messages it takes, the
-- | commands it gives back, and the few words every rule is written in.
-- |
-- | `Core.step` takes one message and the page's state and gives back
-- | the next state and a list of commands. It reads no clock, touches no
-- | socket and no element, and starts nothing. The rules themselves are
-- | in Heard (what the player and the deck say), Deeds (what the
-- | listener does to the player and the queue) and Browsing (the
-- | library); this module is what they are written with.
-- |
-- | A rule is a `Flow`: it reads the state, changes it with `change`
-- | and asks for things to be done with `emit`. Nothing here can do
-- | anything, which is what lets test/CoreSpec.purs try every rule with
-- | no browser and no player.
-- |
-- | The state a rule is given holds no socket, no buffer and no
-- | listener. Those are the component's wires (Types.Wires), which Main
-- | and Net hold. What a rule knows of a connection is its Link: which
-- | socket it is on, whether it has greeted, what is waiting on it.
module Flow
  ( Msg(..)
  , Start
  , Fetch
  , RuleFor(..)
  , Command(..)
  , Step
  , Flow
  , change
  , emit
  , send
  , sendList
  , toDeck
  , soft
  , later
  , now
  , touchQueue
  , touchPlaylist
  , showMode
  , fault
  , askStatus
  , askCurrent
  , askQueue
  , browse
  , linkOf
  , busy
  ) where

import Prelude

import Control.Monad.State (State, gets, modify_)
import Browse (Axis, Browser, TagValue)
import Caps (Caps, Preset)
import Props as Props
import Bucket (Bucket)
import Canon as Canon
import Lrc as Lrc
import Data.Array (length, null, snoc)
import Data.Foldable (for_)
import Data.Int (round)
import Data.Maybe (Maybe(..))
import Mpd as Mpd
import Types (Ask, BarTab(..), BrowseMode, Conn(..), Dest, Divider, Link, QueuePane, Req(..), Role, View, faultMs)
import Types as T

-- | What Main read before anything was drawn (Arranging.began).
type Start =
  { caps :: Caps
  , role :: Role
  , nickname :: String
  , browser :: Browser
  , props :: Array String
  , widths :: Array Props.Sized
  , locked :: Boolean
  }

-- | Something that happened: the player or the deck said something, a
-- | time came, or the listener did something. A message carries plain
-- | values only. A press, a drag or a key arrives here already read out
-- | of its browser event by Main, so that a rule never holds one.
data Msg
  -- ---- what the player and the deck say (Heard) ----
  -- The idle connection's report: the lines that name what changed.
  = Told (Array String)
  -- A command connection's reply, with the request it answers.
  | Answered Req (Array String)
  -- A request MPD refused.
  | Refused Req
  -- A line from the deck, in words.
  | Deck (Array String)
  -- A second has passed.
  | Second
  -- The deck's socket opened; it closed; it is time to try it again.
  | DeckUp
  | DeckDown
  | DeckRetry
  -- ---- what the listener does (Deeds) ----
  -- One line for MPD that changes nothing anyone can hear.
  | Line String
  -- Play, pause, stop, next, previous: a command that does.
  | Transported String
  -- A station, a folder or file, or a row of the queue, played.
  | StationPlayed String
  | PathPlayed String
  | RowPlayed Int
  -- A folder or file added to wherever additions go.
  | PathAdded String
  -- A row of the queue removed, by its place on the page.
  | RowRemoved Int
  -- Clear pressed; and its wait for the confirming press is over.
  | ClearPressed
  | ClearDue Int
  -- A vote against a track: its file, and its song id if it is playing.
  | Voted String (Maybe Int)
  -- ---- party mode's allowances (Party) ----
  -- The time, read just before a request or a boost. What this browser
  -- kept of its allowances. A queued track boosted: its file and id.
  | ClockRead Number
  | AllowancesRestored Bucket Bucket
  | Boosted String Int
  -- The loop button pressed (Loop).
  | LoopStepped
  -- Kissaten mode's crossfade put on a stop; the glide stepped on. The
  -- fade window: pressed (the pointer across), dragged, let go.
  | FadeStop Int
  | GlideStepped
  | CurveGrabbed Number
  | CurveMoved Number
  | CurveLetGo
  -- The switch that turns Kissaten mode on and off.
  | ModeToggled
  -- The change of track on the player is over.
  | TurnOver Int
  -- The level's fader: pressed (the pointer across, the fader's
  -- width), dragged (the pointer across, and whether the drag is fine),
  -- let go, stepped one notch up (1) or down (-1) by a key, and scrolled
  -- over by a wheel or a trackpad (pixels, up positive). Muted or
  -- unmuted; and the sender's turn has come round.
  | FaderGrabbed Number Number
  | FaderMoved Number Boolean
  | FaderLetGo
  | FaderStepped Int
  | FaderWheeled Number
  | MuteToggled
  | LevelDue
  -- The seek bar dragged, and let go.
  | SeekDragged String
  | SeekCommitted String
  -- Previous or next pressed down, a scrub's next step, the release,
  -- and the click that follows a release.
  | HoldBegan Int
  | ScrubDue Int
  | HoldEnded
  | SkipPressed Int
  -- A row's box or body clicked, with whether shift was down; every
  -- row ticked; none; the ticked rows removed, or moved as a block.
  | RowTicked Int Boolean
  | AllTicked
  | TicksCleared
  | TickedRemoved
  | TickedMoved Int
  -- A drag of a row: where the pointer is now, and where it let go.
  | RowGrabbed Int Number (Array Number) Number
  | DragMoved Number
  | DragScrolled Number
  | RowLetGo
  | RowDropped Int Int
  -- A row stepped one place by an arrow key on its handle.
  | RowStepped Int Int
  -- The lock, the bar's tab, where additions go, cover art not found.
  | LockToggled
  | BarTabSet BarTab
  | DestSet String
  | ArtMissed
  -- ---- the library's columns, track list and search (Browsing) ----
  -- A value row clicked, with whether shift was down and whether the
  -- platform's add-one modifier was; a column's All row; a letter on a
  -- column's rail.
  | ValueChosen Axis String Boolean Boolean
  | ColumnCleared Axis
  | LetterJumped Axis String
  -- A column put in or out of the chain; the columns put in a new
  -- order; the lossless switch; Reset.
  | ColumnToggled Axis
  | ColumnsReordered
  | LosslessToggled
  | LibraryReset
  -- The search box: typed in, the pause after a keystroke over, Enter,
  -- and its clear button.
  | QueryTyped String
  | QueryPaused Int
  | QueryEntered
  | QueryCleared
  -- A heading of the track table clicked.
  | SortedBy String
  -- A track row clicked (shift, add-one modifier); none picked; all.
  | TrackChosen Int Boolean Boolean
  | TracksUnpicked
  | AllTracksPicked
  -- Where a list is, as read off the page: a column or the track list
  -- scrolled (top, height); where a column really went after it was
  -- put somewhere; every list measured (the track list with its width).
  | ColumnSeen Axis Number Number
  | TracksSeen Number Number
  | ColumnAt Axis Number
  | ListsMeasured (Array { axis :: Axis, top :: Number, height :: Number }) (Maybe { top :: Number, height :: Number, width :: Number })
  -- The tag browser has come on screen.
  | TagsShown
  -- Every column and the list are wanted again; one column is (from
  -- the browser's store if it may be); the list is; the list is, if it
  -- is owed and nothing is waited for.
  | ColumnsWanted
  | ColumnWanted Boolean Axis
  | TracksWanted
  | Settle
  -- What the browser's store holds of a column, if anything.
  | StoreSaid Axis (Maybe (Array TagValue))
  -- A window of the track list from the catalog, or its silence.
  | CatalogSaid { gen :: Int, from :: Int, want :: Int } (Maybe Canon.Page)
  -- The library connection went away: nothing it owed will come.
  | LibraryDropped
  -- ---- sending the library's tracks somewhere (Sending) ----
  -- Add or Play above the track list (true is Play).
  | SendPressed Boolean
  -- The tracks a press was waiting for, from the catalog, or its
  -- silence; which releases those tracks are; a fetch that will never
  -- be answered.
  | CatalogTracks Fetch (Maybe (Array Canon.Page))
  | ReleasesSaid { dest :: Dest, play :: Boolean } (Array Mpd.Song) Canon.Answer
  | FetchFailed
  -- ---- the saved playlists and what they carry (Saved) ----
  -- Another pane of the Queue view.
  | PaneSet QueuePane
  -- The saved list and the open playlist are wanted again.
  | PlaylistsWanted
  -- The save-as field typed in and submitted; the rename field typed
  -- in and submitted.
  | SaveNameTyped String
  | QueueSaved
  | RenameTyped String
  | PlaylistRenamed
  -- A playlist played, added to the queue, the queue added to it,
  -- deleted; a row of the open one removed; the open one played from
  -- a row.
  | PlaylistPlayed String
  | PlaylistAdded String
  | QueueAppendedTo String
  | PlaylistDeleted String
  | PlaylistRowRemoved Int
  | PlaylistPlayedFrom String Int
  -- The wait for a confirming press is over.
  | ArmDue Int
  -- A dozen hues at random for each playlist that has no colour.
  | HuesRolled (Array { name :: String, tries :: Array Int })
  -- ---- the smart playlist builder (Builder) ----
  -- A field of the rule set; a switch flipped; a key pressed on the
  -- wheel; a pattern laid; no key.
  | RuleSet String String
  | RuleFlipped String
  | KeyPressed String
  | ShapeLaid String
  | KeysCleared
  -- The pause after a change is over; run it now.
  | RulePaused Int
  | RuleRun
  -- The builder's save field typed in and submitted; what the rule
  -- finds sent to the queue (true plays it); a playlist's rule opened;
  -- a playlist made again from its rule.
  | RuleNamed String
  | RuleSaved
  | RuleQueued Boolean
  | RuleOpened String
  | RuleRebuilt String
  -- What the catalog says a rule finds, or its silence.
  | RuleSaid RuleFor (Maybe Canon.Page)
  -- ---- notices ----
  -- Something was refused or failed; something is so until it stops
  -- being so; the notice pressed away; its time is up.
  | Faulted String
  | Standing String
  | NoticeDismissed
  | NoticeDue Int
  -- ---- connections and views (Links) ----
  -- A connection to MPD greeted, with whether nothing had been waiting
  -- to go out on it; it went away; it is time to see whether it came
  -- back, and to open it again; the keepalive's turn.
  | Greeted Conn Boolean
  | Dropped Conn
  | LinkChecked Conn
  | Reconnect Conn
  | KeptAlive
  -- A view opened; a folder of the library opened; the library looked
  -- at as folders or as tags.
  | ViewOpened View
  | FolderOpened String
  | ModeSet BrowseMode
  -- The window changed size.
  | Resized
  -- ---- what the catalog knows of the queue (Facts) ----
  -- Its answer about the files it was asked about, named by the
  -- question, or its silence.
  | FactsSaid String (Maybe (Array { file :: String, fact :: Canon.Fact }))
  -- ---- the lyrics of what is playing (Lyrics) ----
  -- What the player has for a file: nothing yet, its lyrics, or the
  -- knowledge there are none. And a wait before asking once more.
  | LyricsSaid String (Maybe (Maybe Lrc.Lyrics))
  | LyricsAgain String
  -- ---- a long queue (Near) ----
  -- Which rows of the queue are on screen, first and last, and the
  -- height of the first, as read off the page.
  | RowsSeen Int Int Number
  -- ---- how the page is arranged (Arranging) ----
  -- What Main read before anything was drawn.
  | Began Start
  -- A column's button dragged along its row: pressed (which, and the
  -- pointer across), moved, let go, and the browser's click after the
  -- release gone by.
  | ColGrabbed Axis Number
  | ColDragged Number
  | ColLetGo
  | ColClickPassed
  -- A divider: pressed (which, the pointer along its axis, the size of
  -- the box it divides), moved (the pointer across and down), let go.
  | DividerGrabbed Divider Number Number
  | DividerDragged Number Number
  | DividerLetGo
  -- The track table's columns: the settings opened or shut; a
  -- property on or off; one place earlier or later; widths forgotten;
  -- a column's edge pressed (which, the pointer across, each heading's
  -- width), moved, let go, and the click after the release gone by.
  | PropsToggled
  | PropToggled String
  | PropMoved String Int
  | PropWidthsReset
  | PropGrabbed String Number (Array Number)
  | PropDragged Number
  | PropLetGo
  | PropClickPassed
  -- ---- the YouTube box (Youtube) ----
  -- The field typed in and submitted; the helper's socket opened and
  -- closed; what the helper said; time to open its socket again.
  | YtTyped String
  | YtSubmitted
  | YtUp
  | YtDown
  | YtSaid String
  | HelperRetry
  -- ---- the rooms (Rooms) ----
  -- A room's socket opened, closed, and is due to be tried again, each
  -- with the serial of the socket it is about; what a room said.
  | RoomUp String Int
  | RoomDown String Int
  | RoomRetry String Int
  | RoomSaid String Int String
  -- One request of one room; another room's music brought here, and
  -- the wait for this room to join it over; a room silenced, and the
  -- wait for the confirming press over; every room following this one.
  | RoomAsked String String
  | RoomBrought String
  | BringDue String String
  | RoomSilenced String
  | RoomArmDue Int
  | RoomsEverywhere
  -- A room asked to stand apart from its zone, which takes two presses
  -- like a silence; and a zone's fader moved to a value.
  | RoomZoneLeft String
  | RoomZoneMasterMoved String String
  -- The rooms' sockets have been closed: what they said goes too.
  | RoomsForgotten
  -- A room's deck: its socket opened, closed, is due to be tried again,
  -- and what it said. A room's fader moved to a value, and let go.
  | RoomDeckUp String Int
  | RoomDeckDown String Int
  | RoomDeckRetry String Int
  | RoomDeckSaid String Int String
  | RoomLevelMoved String String
  | RoomLevelSettled String
  -- Calibration. Begun with another room; its slider moved or nudged,
  -- and ended; each of the first three with this page's clock, in ms,
  -- as Main read it. Its keep-alive's turn. A room's answer to `clock`:
  -- when it was asked and when the answer came, on this page's clock in
  -- ms, and the answer.
  | RoomCalBegan String Number
  | RoomCalMoved String Number
  | RoomCalNudged Int Number
  | RoomCalEnded
  | RoomCalBeat Int
  | RoomClock String Int Number Number String
  -- The mixer. The master moved, and was let go. A channel's timing
  -- nudged by so many ms. The presets: what the browser's store held,
  -- the name typed, the mix saved, one recalled (true for one declared
  -- in Nix), one dropped, one's declaration shown.
  | RoomMasterMoved String
  | RoomMasterSettled
  | RoomTimingNudged String Int
  | RoomPresetsRead (Array Preset)
  | RoomPresetNamed String
  | RoomPresetSaved
  | RoomPresetRecalled Boolean String
  | RoomPresetDropped String
  | RoomPresetShown String

-- | A press that is waiting for tracks: whether it plays, where they
-- | go, which list they are of, and whether Kissaten mode orders them.
type Fetch = { play :: Boolean, dest :: Dest, gen :: Int, albums :: Boolean }

-- | What a rule's answer from the catalog is for.
data RuleFor
  -- The start of what it finds, shown in the builder; for the rule as
  -- it was at this count of changes.
  = ForPreview Int
  -- Saved as a playlist: over one of that name or not, the name, and
  -- the rule as the text kept on the playlist.
  | ForSave Boolean String String
  -- Onto the queue, or in place of it and played.
  | ForQueue Boolean
  -- A playlist made again from its rule.
  | ForRebuild String

-- | Something for Main.drive to do, after the state is written.
data Command
  -- One line to MPD on a connection, with the request its reply answers.
  = Send Conn Req String
  -- Several lines to MPD as one command list.
  | SendList Conn (Array String)
  -- One line to the deck, if it is there to hear it.
  | ToDeck String
  -- Give the core this message after this many milliseconds.
  | Later Int Msg
  -- Give the core this message now, after the commands before this one
  -- have run. A rule that depends on what an earlier command finds out
  -- (what the browser's store holds, where a list really scrolled to)
  -- is a message given this way, so it reads the state as that command
  -- left it.
  | Now Msg
  -- Close a connection and open it again, which is the only way to
  -- cancel what MPD is working through on it.
  | Reopen Conn
  -- Ask the browser's store for a whole-library column (StoreSaid),
  -- and put one there.
  | ReadStore Axis String Int
  | WriteStore String Int (Array TagValue)
  -- Scroll a column to a position and say where it went (ColumnAt);
  -- scroll the track list; read every list off the page (ListsMeasured).
  | PlaceColumn Axis Number
  | PlaceTracks Number
  | MeasureLists
  -- Ask the catalog for a window of the track list (CatalogSaid).
  | AskCatalog String Canon.Wanted { gen :: Int, from :: Int, want :: Int }
  -- Several lines to MPD as one command list with one reply, which
  -- answers the request; with true, as a list whose parts each end in
  -- list_OK.
  | SendBatch Conn Req Boolean (Array String)
  -- Ask the catalog for several windows, one after another
  -- (CatalogTracks); which releases some files are (ReleasesSaid);
  -- what a rule finds (RuleSaid).
  | AskCatalogRuns String (Array Canon.Wanted) Fetch
  | AskReleases String { dest :: Dest, play :: Boolean } (Array Mpd.Song)
  | AskRule String String RuleFor
  -- A dozen random hues for each of these playlists (HuesRolled).
  | RollHues (Array String)
  -- What the catalog knows of these files, the question named so its
  -- answer can be told from an older one's (FactsSaid).
  | AskAbout String (Array String) String
  -- Read a file's lyrics from the player, at this URL (LyricsSaid).
  | AskLyrics String String
  -- Read which rows of the queue are on screen (RowsSeen).
  | MeasureQueue
  -- Open a connection to MPD, the deck's socket, the YouTube helper's,
  -- and one room's; close every room's.
  | Connect Conn
  | ConnectDeck
  | ConnectHelper
  | OpenRoom String
  | CloseRooms
  -- A room's deck's socket, for its level.
  | OpenRoomDeck String
  -- One line to the YouTube helper; one to a room's coordinator; one to
  -- a room's deck. Ask a room's coordinator for its clock, noting when.
  | ToHelper String
  | ToRoom String String
  | ToRoomDeck String String
  | AskClock String
  -- Keep the lock between visits (the browser's store).
  | SaveLock Boolean
  -- Keep what is left of this browser's requests and boosts.
  | SaveAllowances Bucket Bucket
  -- Write the library's arrangement, or the track table's, to the
  -- browser's store, as the state now has it.
  | SaveLayout
  | SaveTable
  -- Read the mixes saved in the browser's store (answered with
  -- RoomPresetsRead), and write them.
  | LoadPresets
  | SavePresets (Array Preset)

-- | The next state, whether it differs from the last, and what to do.
-- | `changed` is false when the message altered nothing, so Main.drive
-- | does not write a state that is the same and draw the page for it.
type Step = { state :: T.State, changed :: Boolean, commands :: Array Command }

type Flow = State Step

change :: (T.State -> T.State) -> Flow Unit
change f = modify_ \r -> r { state = f r.state, changed = true }

emit :: Command -> Flow Unit
emit c = modify_ \r -> r { commands = snoc r.commands c }

send :: Conn -> Req -> String -> Flow Unit
send c r l = emit (Send c r l)

-- | Several lines as one MPD command list (Net.sendList).
sendList :: Conn -> Array String -> Flow Unit
sendList c ls = unless (null ls) (emit (SendList c ls))

toDeck :: String -> Flow Unit
toDeck = emit <<< ToDeck

later :: Int -> Msg -> Flow Unit
later ms m = emit (Later ms m)

now :: Msg -> Flow Unit
now = emit <<< Now

-- | Commands that change what is audible. MPD cuts: a skip, a pause, a
-- | seek and a new queue each end the sound mid-waveform and begin the
-- | next at full level. So these do not go to MPD from the page. They go
-- | to the deck as a cut, which fades the level down, runs them on its
-- | own connection to MPD, waits until MPD is seen playing the new
-- | sound, and fades back up. The page runs no timer for any of it.
-- | Three skips in a second are one silence, run in the order they
-- | were pressed.
-- |
-- | One message a line, after `cut K`. websocat makes each message one
-- | line on the deck's side and turns a newline inside a message into a
-- | space, so a cut sent as one message would arrive as one line. The
-- | deck counts the lines, and a socket delivers in order.
-- |
-- | A host with no deck (the null output) has nothing to fade and gets
-- | the commands as they are. So does a page whose connection to the
-- | deck is down, for the second systemd takes to restart it.
soft :: Array String -> Flow Unit
soft lines = unless (null lines) do
  st <- gets _.state
  case st.deck of
    Just k | k.ready -> do
      toDeck ("cut " <> show (length lines))
      for_ lines toDeck
    _ -> sendList Cmd lines

-- | The page has just changed its own copy of the queue, or of the open
-- | playlist, ahead of MPD. A read already out was answered before that
-- | change, so it is marked stale: its reply is not shown and one more
-- | read follows.
touchQueue :: Flow Unit
touchQueue = do
  a <- gets _.state.queueAsk
  when a.out (change _ { queueAsk = a { again = true } })

touchPlaylist :: Flow Unit
touchPlaylist = do
  a <- gets _.state.plAsk
  when a.out (change _ { plAsk = a { again = true } })

-- | Kissaten mode on or off, as shown. The bar's third tab holds the
-- | fade controls and goes with them.
showMode :: Boolean -> Flow Unit
showMode on = change \st ->
  st
    { albumMode = on
    , barTab = if not on && st.barTab == TabKiss then TabVolume else st.barTab
    }

-- | One of the three reads that follow every change (Types.Ask): sent if
-- | none is out, and otherwise the one that is out is marked stale, so
-- | one more follows its reply. A burst of reports costs two reads, not
-- | one a report.
ask :: (T.State -> Ask) -> (Ask -> T.State -> T.State) -> Req -> String -> Flow Unit
ask which put req line = do
  a <- gets (which <<< _.state)
  if a.out then change (put a { again = true })
  else do
    change (put { out: true, again: false })
    send Cmd req line

askStatus :: Flow Unit
askStatus = ask _.statusAsk (\a st -> st { statusAsk = a }) RStatus "status"

askCurrent :: Flow Unit
askCurrent = ask _.currentAsk (\a st -> st { currentAsk = a }) RCurrent "currentsong"

askQueue :: Flow Unit
askQueue = ask _.queueAsk (\a st -> st { queueAsk = a }) RQueue "playlistinfo"

browse :: String -> Flow Unit
browse p = send Lib (RBrowse p) ("lsinfo " <> Mpd.quote p)

-- | Say that one request was refused or failed, at the foot of the
-- | page, for faultMs.
-- |
-- | The notice used to stay until the page was loaded again. Nothing
-- | took it away but a new connection's greeting, so one refused command
-- | left its complaint over a player that had gone on working, and the
-- | only way to be rid of it was to reload. It now goes by itself, and a
-- | press on it takes it away at once.
fault :: String -> Flow Unit
fault why = do
  change \s -> s { error = Just why, errorTick = s.errorTick + 1 }
  tick <- gets _.state.errorTick
  later (round faultMs) (NoticeDue tick)

-- | One of the three connections to MPD, as the state holds it.
linkOf :: Conn -> T.State -> Maybe Link
linkOf = case _ of
  Cmd -> _.cmd
  Idle -> _.idle
  Lib -> _.lib

-- | Is this connection waiting on anything. A click only has to cancel
-- | when there is something to cancel.
busy :: Conn -> T.State -> Boolean
busy conn st = case linkOf conn st of
  Just k -> not (null k.asked) || not (null k.queued)
  Nothing -> false
