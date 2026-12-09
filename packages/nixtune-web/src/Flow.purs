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
module Flow
  ( Msg(..)
  , Command(..)
  , Chore(..)
  , Step
  , Flow
  , change
  , emit
  , send
  , sendList
  , toDeck
  , soft
  , later
  , hand
  , now
  , touchQueue
  , touchPlaylist
  , showMode
  , askStatus
  , askCurrent
  , askQueue
  , browse
  ) where

import Prelude

import Control.Monad.State (State, gets, modify_)
import Browse (Axis, TagValue)
import Canon as Canon
import Data.Array (length, null, snoc)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Mpd as Mpd
import Types (Ask, BarTab(..), Conn(..), Req(..))
import Types as T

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
  -- Kissaten mode's fade knob turned to a stop; its glide key pressed.
  | FadeStop String
  | GlideStepped
  -- The switch that turns Kissaten mode on and off.
  | ModeToggled
  -- The change of track on the player is over.
  | TurnOver Int
  -- The level: named by the bar, stepped, its field entered, typed in,
  -- committed, muted or unmuted; and the sender's turn has come round.
  | LevelNamed String
  | LevelNudged Int
  | LevelFocused
  | LevelTyped String
  | LevelCommitted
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
  | DragMoved Number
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
  -- Work the Halogen handlers still own.
  | Hand Chore

-- | The work not yet moved into `step`, by name. Each is a part of the
-- | page still in the handlers, or something only a browser can do.
data Chore
  -- Ask the catalog about the files in the queue (Facts.refresh).
  = AskFacts
  -- Look at which rows of a long queue are on screen (Near.seen).
  | LookNear
  -- The saved playlists, and what they carry besides their tracks.
  | RefreshPlaylists
  | RefreshMarks
  -- A notice for the listener.
  | Fault String
  -- Keep the lock between visits (the browser's store).
  | SaveLock Boolean
  -- Open the deck's socket again.
  | ConnectDeck
  -- A reply or a refusal that belongs to a part of the page not moved
  -- here yet: the library's columns, the playlists and their marks.
  | Reply Req (Array String)
  | Refusal Req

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

hand :: Chore -> Flow Unit
hand = emit <<< Hand

-- | Commands that change what is audible. MPD cuts: a skip, a pause, a
-- | seek and a new queue each end the sound mid-waveform and begin the
-- | next at full level. So these do not go to MPD from the page. They go
-- | to the deck as a cut, which fades the level down, runs them on its
-- | own connection to MPD, waits until MPD is seen playing the new
-- | sound, and fades back up. One message a line, after `cut K`: the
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
