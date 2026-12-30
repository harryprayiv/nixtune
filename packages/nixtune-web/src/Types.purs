-- | What the page is, as data: the two roles, the three connections, the
-- | state the component carries, and every constant the rest of the
-- | modules agree on. Nothing here does anything; it is the vocabulary
-- | the other modules are written in, so it depends on none of them
-- | except Browse, which is the tag browser's own vocabulary, and Canon
-- | and Props, which are the catalog's and the track table's, and Rule,
-- | which is what a smart playlist is made from.
module Types where

import Prelude

import Browse (Axis, Browser, Widths, emptyBrowser, tagOf)
import Bucket (Bucket)
import Bucket as Bucket
import Canon (Fact, Sort)
import Lrc as Lrc
import Caps (Caps, Preset, Station)
import Data.Array as Array
import Control.Alt ((<|>))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Foldable (lookup)
import Data.String (Pattern(..), indexOf, split, trim)
import Data.Tuple (Tuple)
import Effect.Ref (Ref)
import Halogen as H
import Mpd (Entry, Song, Status)
import Mpd as Mpd
import Props as Props
import Rule (Rule)
import Rule as Rule
import Web.Event.Event (Event)
import Web.UIEvent.MouseEvent (MouseEvent)
import Web.Socket.WebSocket (WebSocket)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)

-- | Which page this is. The host page has the transport, the queue, the
-- | volume and the QR code; the guest page has now playing and the
-- | library. Both reach the same websocket, so this is what the page
-- | offers, not what the player enforces.
data Role = Host | Guest

derive instance eqRole :: Eq Role

-- | The views. The host has no Now playing view: everything it showed
-- | is in the player bar under every view (Player). A guest has no bar,
-- | so a guest keeps the card. Rooms is the host's, on a host built with
-- | multiroom.
data View = NowPlaying | Queue | Library | Radio | Rooms | Qr

derive instance eqView :: Eq View

-- | Where an add from the library goes: the queue, or straight onto the
-- | end of a saved playlist, which is how a playlist is built without
-- | passing its tracks through the queue first.
data Dest = ToQueue | ToPlaylist String

derive instance eqDest :: Eq Dest

-- | Which of the bar's folding groups a narrow screen shows: the level,
-- | the playback switches, or, in Kissaten mode, the fade window. A wide
-- | screen shows them all.
data BarTab = TabVolume | TabModes | TabKiss

derive instance eqBarTab :: Eq BarTab

-- | Previous or next being held down. A short press skips; a press that
-- | outlasts holdDelayMs scrubs instead, a step every holdEveryMs for as
-- | long as it is held, and the release then skips nothing.
-- |
-- |   dir      -1 for previous, 1 for next
-- |   press    names this press, so a timer from an earlier one stops
-- |   seeking  whether the hold has become a scrub
-- |   steps    how many steps it has taken, which is what speeds it up
type Hold = { dir :: Int, press :: Int, seeking :: Boolean, steps :: Int }

-- | The level as nixtune-deck last reported it (nix/module/volume.nix):
-- |
-- |   target    where the level is going, on MPD's 0 to 100
-- |   sounding  where it is now
-- |   cutting   whether a skip, a pause, a seek or a new queue is under
-- |             way, or a track is still fading out
type DeckLevel = { target :: Int, sounding :: Int, cutting :: Boolean }

-- | The level's fader being dragged (Fader): where the pointer was
-- | last, how far along the fader the drag has taken it, 0 to 1, and
-- | how wide the fader is, measured at the press.
type FaderDrag = { x :: Number, at :: Number, width :: Number }

-- | The fade window being pressed or dragged: where the pointer went
-- | down, the crossfade's stop at that moment, and whether it has moved
-- | far enough to be a drag. A press that never moves is a click, which
-- | steps the glide.
type CurveDrag = { x :: Number, from :: Int, moved :: Boolean }

-- | Which way a sound the room hears is going.
data VoiceState = Coming | Going | Steady

derive instance eqVoiceState :: Eq VoiceState

-- | One sound the room hears, as nixtune-deck last reported it (its
-- | voices line), and moved on by the page's one-second tick since:
-- |
-- |   id        MPD's song id
-- |   elapsed   seconds into the song, as the room hears it
-- |   duration  the song's length in seconds, 0 for a stream
-- |   state     fading in, fading out, or steady
-- |   fade      the fade's length in seconds, 0 when steady
-- |   left      seconds of the fade left, as the room will hear it
-- |
-- | Two of them at once are a crossfade: the queue draws a playhead in
-- | each song, and the player's display turns from one to the other in
-- | the time the crossfade takes.
type Voice =
  { id :: Int
  , elapsed :: Number
  , duration :: Number
  , state :: VoiceState
  , fade :: Number
  , left :: Number
  }

-- | The player changing from one track to the next, in time with the
-- | crossfade: what the display and the record said before (the title;
-- | the artist and album as the bar's one line, and each on its own for
-- | the lines beside the queue; the cover; and how far round the blur
-- | had swept, 0 to 1), how long the change takes, and a number naming
-- | it, so the timer that ends it can tell whether a later change has
-- | replaced it.
type Morph =
  { title :: String
  , line :: String
  , artist :: String
  , album :: String
  , art :: Maybe String
  , sweep :: Number
  , ms :: Int
  , key :: Int
  }

-- | A divider in the library: between two columns that sit side by
-- | side, or under the columns, above the track list.
data Divider = BetweenColumns Axis Axis | UnderColumns

-- | A divider being dragged.
-- |
-- |   start    where the pointer went down, along the divider's axis
-- |   extent   the size of the box being divided, measured at the grab
-- |   widths   the columns' weights and
-- |   split    the columns' share of the height, both as they were at
-- |            the grab, so the drag is reckoned from a fixed start
-- | A column button being dragged along its row to change the order of
-- | the columns: where the pointer went down, how far it has moved since
-- | the last swap, and whether it has moved far enough to be a drag and
-- | not a press.
type ColDrag =
  { axis :: Axis
  , start :: Number
  , dx :: Number
  , moved :: Boolean
  }

-- | Kissaten mode's settings: how long a crossfade takes, in
-- | milliseconds, and how the level moves when it is changed, by the
-- | glide's name (Glides). The deck holds them, the same for every page;
-- | the page shows what the deck last said.
type Kiss = { fade :: Int, glide :: String }

-- | An edge of a column being dragged in the track table's heading
-- | row. One shown column stretches (Props.stretch). A column before
-- | it stands against the left of the row and is sized by its right
-- | edge; a column after it stands against the right and is sized by
-- | its left edge. Either way the edge under the pointer moves with it,
-- | and the stretching column pays.
-- |
-- |   key     the property
-- |   start   where the pointer went down
-- |   width   the column's width at the grab, in pixels
-- |   sign    1 when the edge is the column's right, -1 when its left
-- |   most    the widest it may go, which leaves the stretching column
-- |           stretchFloor
type PropDrag =
  { key :: String
  , start :: Number
  , width :: Number
  , sign :: Number
  , most :: Number
  }

type Resize =
  { divider :: Divider
  , start :: Number
  , extent :: Number
  , widths :: Widths
  , split :: Number
  }

-- | A read that is asked for again every time something changes, kept to
-- | one request in flight. `out` says one is; `again` says a change
-- | arrived while it was, so its reply is already stale and is not shown.
-- | Ten rows deleted in a second then cost two reads of the list, not
-- | ten, and the page never works through a backlog of replies that
-- | describe states the list has already left.
type Ask = { out :: Boolean, again :: Boolean }

quietAsk :: Ask
quietAsk = { out: false, again: false }

-- | A room's status, as its coordinator pushes it (nixtune-room's
-- | Wire.renderStatus).
type RoomStatus =
  { room :: String
  , intent :: String
  , source :: Maybe String
  , audience :: Array String
  , suspended :: Array String
  , path :: String
  , interruptedBy :: Maybe String
  , focus :: Maybe String
  -- A calibration running on this room's server: the room the listener
  -- stands in, the other room, and how many milliseconds before the
  -- first room's click the other's leaves its speakers.
  , calibrating :: Maybe { focus :: String, room :: String, travel :: Int }
  -- On a room that leads: each room of its group and the travel time in
  -- force from it to the focus, in ms, declared or set from a mixer.
  , travel :: Array { room :: String, ms :: Int }
  -- Whether the room stands apart from the zone it is declared in. Said
  -- by a zone's leader, it means the zone is split.
  , apart :: Boolean
  -- The renderer playing to this room's group, if one is ("airplay"):
  -- its sound is on the room's stream in the place of the room's own.
  , rendering :: Maybe String
  }

-- | What a first press on the Rooms view is waiting to be confirmed as:
-- | a room silenced, or a room taken out of its zone. Both stop music
-- | somebody may be listening to.
data Armed = ToSilence | ToLeave

derive instance eqArmed :: Eq Armed

-- | One room, as the Rooms view holds it: which socket its coordinator
-- | is on (the sockets are in Wires), the last status it pushed, and
-- | the last thing it said to a request; and its deck's socket, the
-- | level the deck last said the room is at, and the level a hand on
-- | this page's fader for it is asking for meanwhile.
type RoomLink =
  { name :: String
  , serial :: Int
  , ready :: Boolean
  , status :: Maybe RoomStatus
  , note :: Maybe String
  , deckSerial :: Int
  , deckReady :: Boolean
  , level :: Maybe Int
  , wanted :: Maybe Int
  }

-- | A room nothing has been heard from yet.
roomLink :: String -> Int -> RoomLink
roomLink name serial = { name, serial, ready: false, status: Nothing, note: Nothing, deckSerial: 0, deckReady: false, level: Nothing, wanted: Nothing }

-- | A calibration this page is running: the other room, the travel time
-- | being tried, and what is known of the leader's clock.
-- |
-- |   offset   this page's clock minus the leader's, in ms, from the
-- |            exchange that took the least time; Nothing until one has
-- |            come back
-- |   took     how long that exchange took, in ms
-- |   stamp    when the balls were last set going, on this page's clock;
-- |            each is set going afresh, in step, when this moves
-- |   beat     which keep-alive this is, so an old one's turn is ignored
-- |   seen     whether the leader has said it is calibrating; once it
-- |            has, its saying it no longer is ends this
type RoomCal =
  { other :: String
  , travel :: Int
  , offset :: Maybe Number
  , took :: Number
  , stamp :: Number
  , beat :: Int
  , seen :: Boolean
  }

-- | The click track's period in ms (nixtune-room's clickPeriod).
clickMs :: Number
clickMs = 750.0

-- | The travel times a calibration's slider covers, in ms. Under zero is
-- | for a room whose own chain is the late one (a television on HDMI).
calLeast :: Int
calLeast = -150

calMost :: Int
calMost = 300

-- | What the host's Queue view shows: the queue itself, the playlists
-- | saved on the player, one of them open for editing, by name, or the
-- | smart playlist builder.
data QueuePane = PaneQueue | PaneSaved | PaneEdit String | PaneSmart

derive instance eqQueuePane :: Eq QueuePane

-- | One playlist saved on the player: MPD's stored playlists, in its
-- | playlist directory, which outlives the queue and a reboot.
type SavedPlaylist = { name :: String, modified :: String }

-- | A playlist action waiting for the press that confirms it: replacing
-- | a saved playlist with the queue, or deleting one. Both are
-- | irreversible, like clearing the queue.
data PlArm = ArmReplace String | ArmDelete String

derive instance eqPlArm :: Eq PlArm

-- | How the library is being looked at. The folder tree is what MPD
-- | indexes; the tag browser is what a person actually chooses music by.
data BrowseMode = Tags | Folders

derive instance eqBrowseMode :: Eq BrowseMode

-- | The three connections to MPD.
-- |
-- |   Cmd    transport, the queue, status, attribution
-- |   Idle   parked in MPD's idle command, told what changed
-- |   Lib    the library: browsing, the tag columns, search
-- |
-- | MPD answers one command at a time per connection, in order. Lib
-- | exists because of that: queueing a track makes MPD report a playlist
-- | change, the page answers by refetching the queue, and on a queue of
-- | a few hundred that reply is large. With one connection the next
-- | click on an artist waits behind it and the page looks dead, which
-- | invites a second click and a third. On its own connection a library
-- | query is never behind anything but another library query.
data Conn = Cmd | Idle | Lib

derive instance eqConn :: Eq Conn

-- | What a reply on a connection is for.
data Req
  = RStatus
  | RCurrent
  | RQueue
  | RStats
  | RBrowse String
  | RStickers
  | RVetoes
  -- A column's reply, with the generation it was asked at. A column is
  -- one `list` command whatever is selected, so one reply builds it.
  | RTagValues Axis Int
  -- A window of the track list:
  --
  --   gen     the selection it belongs to
  --   from    the row it starts at
  --   want    how many rows were asked for, so a short reply is visible
  | RTracks { gen :: Int, from :: Int, want :: Int }
  -- How many tracks the list's filter matches, at a generation.
  | RTrackCount Int
  -- Whether MPD takes regular expression filters, asked once per
  -- command connection. An ACK means it was built without pcre.
  | RProbe
  -- The playlists saved on the player, and one playlist's tracks by its
  -- name, so a reply for a playlist that is no longer open is dropped.
  | RSaved
  | RPlaylistSongs String
  -- Tracks a press on Add or Play is waiting for: every track a filter
  -- matches, for album mode to put in order, or the rows picked in the
  -- track list that the page did not hold. What to do with the result,
  -- the listing it belongs to, and whether album mode orders it.
  | RAlbum { play :: Boolean, dest :: Dest, gen :: Int, albums :: Boolean }
  -- What the saved playlists carry besides their tracks (Marks): the
  -- colour of each, the rule of each that was made from one, and the
  -- files of each, asked for by name in one command list.
  | RHues
  | RRules
  | RFiles (Array String)
  -- A command whose refusal means nothing: a sticker written to a
  -- playlist on a player too old to keep one, or deleted where there
  -- was none.
  | RQuietly
  | RFire

-- | One connection to MPD, as the page knows it: which socket it is on,
-- | whether MPD has greeted on it, and what is waiting on it. The socket
-- | itself and its two buffers are a Wire, which only Main and Net hold.
-- |
-- | `asked` is this connection's own queue of outstanding requests, in
-- | the order they were sent, so a reply is read against the right one.
-- | `queued` is what was asked for before MPD had greeted on this
-- | connection. The three sockets open together and greet whenever they
-- | greet, so a request made in the reply to one of them can arrive
-- | before another is ready; without this it was dropped silently, and
-- | the column it was for simply never loaded.
-- |
-- | `serial` is which socket this is. A socket the page drops on purpose
-- | to cancel stale work goes on firing its close and message events
-- | after its replacement is live; every event carries the serial of the
-- | socket it came from, and one from a socket that is no longer the
-- | connection is ignored rather than mistaken for the player going
-- | away.
type Link =
  { serial :: Int
  , ready :: Boolean
  , asked :: Array Req
  , queued :: Array { req :: Req, line :: String }
  }

-- | A connection's socket and its two buffers. `partial` is the
-- | unfinished tail of the last message, because websocat frames by TCP
-- | read and not by line, and `block` is the reply being collected.
-- | Both are Refs, and Net says at length why: Halogen renders the page
-- | on every state update, and a reply of ten thousand lines collected
-- | through the state is ten thousand renders of the whole page.
type Wire =
  { socket :: WebSocket
  , serial :: Int
  , partial :: Ref String
  , block :: Ref String
  }

-- | What only the browser can hold, and so what only Main and Net
-- | touch: the sockets, and the document listeners that run for the
-- | length of whichever drag is under way. No rule of the core is given
-- | any of it. A connection's Wire is there exactly when its Link is.
-- |
-- |   opened   how many sockets have been opened, which names the next
type Wires =
  { cmd :: Maybe Wire
  , idle :: Maybe Wire
  , lib :: Maybe Wire
  , deck :: Maybe WebSocket
  , helper :: Maybe WebSocket
  , rooms :: Array { name :: String, serial :: Int, socket :: WebSocket }
  -- Each room's deck, for its level, and when each room was last asked
  -- for its clock, on this page's clock in ms.
  , roomDecks :: Array { name :: String, serial :: Int, socket :: WebSocket }
  , clockAsked :: Array { name :: String, at :: Number }
  , pointer :: Array H.SubscriptionId
  , opened :: Int
  }

noWires :: Wires
noWires = { cmd: Nothing, idle: Nothing, lib: Nothing, deck: Nothing, helper: Nothing, rooms: [], roomDecks: [], clockAsked: [], pointer: [], opened: 0 }

-- | What the component holds: the page's state, which the core's step
-- | takes and gives back and every view is drawn from, and the wires.
type Whole = { core :: State, wires :: Wires }

-- | A queue row being dragged.
-- |
-- | The rows are measured once, when the drag starts, and not again: the
-- | list is not reordered under the finger, it is only drawn as though it
-- | had been, so the geometry the drag is reckoned against stays still.
-- | One `move` goes to MPD when the finger lifts, and the real order
-- | arrives back through the idle connection like any other change.
-- |
-- |   from     the row the drag started on, by index
-- |   startY   where the pointer went down, and where it is now
-- |   mids     the vertical middle of every row, at the moment of grabbing
-- |   advance  how far a displaced row moves: one row plus the gap
-- |   scroll0  where the view was scrolled to at the grab, and where it is
-- |   scroll   now: a drag held near an edge scrolls the view, and the
-- |            row has then travelled by the scroll as well as the finger
type Drag =
  { from :: Int
  , startY :: Number
  , y :: Number
  , mids :: Array Number
  , advance :: Number
  , scroll0 :: Number
  , scroll :: Number
  }

type State =
  { caps :: Maybe Caps
  , role :: Role
  , nickname :: String
  , view :: View
  , cmd :: Maybe Link
  , idle :: Maybe Link
  , lib :: Maybe Link
  , status :: Status
  , current :: Maybe Song
  , queue :: Array Song
  , songs :: Int
  -- MPD's db_update: the unix time of the last database update, and
  -- the key the browser's copy of the library index is stored under.
  , dbStamp :: Int
  , path :: String
  -- What is in the search box. The committed search is the browser's
  -- own (Browse.Browser.query); this is the text being typed, and
  -- queryTick names the latest keystroke so a pause can tell whether
  -- another came after it.
  , query :: String
  , queryTick :: Int
  , entries :: Array Entry
  , addedBy :: Array (Tuple String String)
  -- Who has voted against what, read from the nixtune.vetoes sticker.
  -- The value is the voters' nicknames, comma separated, so the count
  -- is distinct browsers rather than taps.
  , vetoes :: Array (Tuple String String)
  -- The notice at the foot of the page, and a number naming it, so the
  -- timer that takes a notice away can tell whether a later one has
  -- replaced it (Main.fault).
  , error :: Maybe String
  , errorTick :: Int
  , ticks :: Int
  -- Where the bar is being held. Shown immediately and kept until MPD
  -- reports that level back, so the thumb does not snap to a stale value
  -- between the command and the report.
  , volDraft :: Maybe Int
  -- The last level asked of the player, and whether the sender is
  -- running. A drag produces an event per pixel; the sender passes the
  -- newest on at most every volumeSendMs, and always the last.
  , volSent :: Maybe Int
  , volSending :: Boolean
  -- The level to return to when unmuting. MPD has no mute of its own.
  , volBeforeMute :: Maybe Int
  -- The fader being dragged, and the fade window (Fader). How far a
  -- mouse wheel or a trackpad has scrolled over the fader since its
  -- last step, in pixels.
  , fader :: Maybe FaderDrag
  , curve :: Maybe CurveDrag
  , wheelPx :: Number
  -- The connection to nixtune-deck, when the host has one, and the level it
  -- last reported. Null in capabilities.json (the null output) means
  -- there is no deck: levels go to MPD as setvol and cuts go as they are.
  , deck :: Maybe { ready :: Boolean }
  , deckLevel :: Maybe DeckLevel
  -- Where the seek bar is being held. While this is set the one-second
  -- tick leaves elapsed alone, so the thumb does not fight the clock.
  , seekDraft :: Maybe Number
  -- Which cover file name is being tried for the current track. A
  -- library names them several ways and none of them is guaranteed, so
  -- the page walks the list as each one fails to load and shows nothing
  -- once the list runs out.
  , artTry :: Int
  -- The YouTube helper's connection, when the host has one; what is in the
  -- link field; whether a request is under way; which video of how many
  -- the helper is on, which is one of one for a video link; and the last
  -- thing the helper said, shown under the field.
  , ytLink :: Maybe { ready :: Boolean }
  , ytText :: String
  , ytBusy :: Boolean
  , ytCount :: { at :: Int, total :: Int }
  , ytNote :: Maybe String
  -- The Clear button has been pressed once and is waiting for the
  -- second press that confirms it. The number names the press, so the
  -- timer that disarms it can tell whether a later press re-armed it.
  , clearArmed :: Maybe Int
  , clearTick :: Int
  -- The queue row under the finger, while one is being dragged. In an
  -- open playlist the same drag moves that playlist's rows.
  , drag :: Maybe Drag
  -- The host's Queue view: which pane is up, the playlists saved on the
  -- player, the tracks of the open one, the save-as and rename fields,
  -- a replace or delete waiting for its second press (numbered like
  -- clearArmed), and the last word about a playlist action.
  , pane :: QueuePane
  , saved :: Array SavedPlaylist
  , plSongs :: Array Song
  , plName :: String
  , plRename :: String
  , plArmed :: Maybe { arm :: PlArm, press :: Int }
  , plTick :: Int
  , plNote :: Maybe String
  -- The rows ticked in the list on screen, the queue's or the open
  -- playlist's, by their place in it, in order; and the row a shift
  -- click runs from (Rows, RowOps).
  , rowPicks :: Array Int
  , rowAnchor :: Maybe Int
  -- The lock: while it is on, nothing on this page changes what is
  -- playing (Lock). Kept in this browser.
  , locked :: Boolean
  -- What the saved playlists carry besides their tracks (Marks):
  --
  --   hues       each playlist's colour, as a hue, from its sticker
  --   huesKnown  whether the player keeps stickers on playlists; where
  --              it does not, a colour is worked out from the name
  --   rules      the rule of each playlist that was made from one
  --   members    every file that is in a saved playlist, in order of
  --              file, with the playlists it is in
  , hues :: Array (Tuple String Int)
  , huesKnown :: Boolean
  , rules :: Array (Tuple String String)
  , members :: Array (Tuple String (Array String))
  -- The smart playlist builder (Smart): the rule being written, the
  -- name to save it under, what it last found, and the last word.
  --
  --   smartHits    the start of what the rule finds, with what the
  --                catalog knows of each track (its tempo and key)
  --   smartTick    counts the changes to the rule, so an answer to the
  --                rule as it was can be told from one to the rule as
  --                it is, and a pause after a change from a pause
  --                another change has since ended
  --   smartAsks    how many answers are on their way
  --   smartAnchor  the key last pressed on the wheel, which the
  --                patterns of keys are laid around (Wheel.shapes)
  , smart :: Rule
  , smartName :: String
  , smartHits :: Maybe { total :: Int, songs :: Array Song, facts :: Array Fact }
  , smartBusy :: Boolean
  , smartNote :: Maybe String
  , smartTick :: Int
  , smartAsks :: Int
  , smartAnchor :: Maybe String
  -- The tag browser or the folder tree.
  , mode :: BrowseMode
  -- The tag browser: its columns, their selections and the track list.
  , browser :: Browser
  -- The track list as the catalog gives it (Canon, Browsing.loadTracks).
  --
  --   fromCatalog  whether the rows now held came from the catalog. When
  --                they did not, the list is MPD's, as it was before
  --                there was a catalog. What the catalog knows of each
  --                row beyond a Song is held with the rows
  --                (Browse.Sheet).
  --   catalogDown  the catalog did not answer, so it is not asked again
  --                until the Library is opened or reset
  --   catalogMisses  how many pages running the catalog has not
  --                answered (Browsing.catalogSaid)
  --   tracksDue    the track list is owed: a selection changed, and the
  --                list waits for the columns to its right to land
  --                before it is asked for (Browsing.narrow, Browsing.settle)
  --   trackSort    the order a heading asked for; Nothing is the
  --                library's own
  --   props        which properties the table shows, in order (Props)
  --   propWidths   the widths columns were dragged to
  --   propsOpen    whether the column settings are open
  --   propDrag     a column's edge being dragged in the heading row
  --   propMoved    the click that follows such a drag is still to be
  --                ignored, so letting go over a heading does not sort
  , fromCatalog :: Boolean
  , catalogDown :: Boolean
  , catalogMisses :: Int
  , tracksDue :: Boolean
  , trackSort :: Maybe Sort
  , props :: Array String
  , propWidths :: Array Props.Sized
  , propsOpen :: Boolean
  , propDrag :: Maybe PropDrag
  , propMoved :: Boolean
  -- What the catalog knows of the files in the queue and of the one
  -- that is playing (Facts), in order of file, and the files it was
  -- last asked about, as one text, so the same question is not asked
  -- twice.
  , known :: Array { file :: String, fact :: Fact }
  , knownFor :: String
  -- The lyrics of the track that is playing, by its file, as far as
  -- they have come (Lyrics); Nothing for a stream, with nothing
  -- playing, and on a host that keeps none.
  , lyrics :: Maybe { file :: String, got :: Lrc.Got }
  -- Party mode's allowances, this browser's own: what is left of its
  -- requests and of its boosts (Party, Bucket). And the time, in
  -- milliseconds since 1970, as last read before one was used.
  , asks :: Bucket
  , boosts :: Bucket
  , nowMs :: Number
  -- The rows of a long queue that are drawn in full, first and last,
  -- and the height given to the place of each of the others, in
  -- pixels; 0 until a row has been measured (Near).
  , near :: { first :: Int, last :: Int }
  , farPx :: Number
  -- The reads that follow every change, one in flight each (Ask).
  , statusAsk :: Ask
  , currentAsk :: Ask
  , queueAsk :: Ask
  , plAsk :: Ask
  -- Previous or next held down, the number of the last press, and
  -- whether the click that follows a release is to be ignored because
  -- the press was a scrub.
  , hold :: Maybe Hold
  , holdTick :: Int
  , swallow :: Boolean
  -- Which folding group of the bar a narrow screen shows.
  , barTab :: BarTab
  -- Kissaten mode (the code's albumMode): adds from the library are put
  -- in album order, one copy of each track, the best one (Album); the
  -- level follows the fader slowly; a change of what is playing fades
  -- out and in. The deck holds it, the same for every page. And where
  -- adds go.
  , albumMode :: Boolean
  , albumBusy :: Boolean
  , dest :: Dest
  -- The last word about an add from the library, under the list's
  -- heading.
  , libNote :: Maybe String
  -- A divider being dragged.
  , resize :: Maybe Resize
  -- A column button being dragged to reorder the columns, and whether
  -- the press that ends a drag is still to be ignored as a toggle.
  , colDrag :: Maybe ColDrag
  , colMoved :: Boolean
  -- Kissaten mode's crossfade and glide, as the deck last said.
  , kiss :: Kiss
  -- What the room hears, as the deck last said (Voice), and the change
  -- of track the player is showing, if one is under way.
  , voices :: Array Voice
  , morph :: Maybe Morph
  , morphTick :: Int
  -- The Rooms view: one socket per declared room while it is open, a
  -- "bring it here" waiting for this room to join before the other one
  -- is silenced, and a Silence waiting for its second press.
  , rooms :: Array RoomLink
  , roomBring :: Maybe { origin :: String, source :: String }
  , roomArmed :: Maybe { room :: String, press :: Int, what :: Armed }
  , roomTick :: Int
  -- A calibration this page is running, if one is.
  , roomCal :: Maybe RoomCal
  -- The mixer's master while a hand is on it: where the loudest room
  -- was when it was taken hold of, and where every room of the group
  -- was, so the rooms keep their distances however far it is moved.
  , roomMaster :: Maybe { from :: Int, rooms :: Array { name :: String, level :: Int } }
  -- The presets saved in this browser, the name being typed for a new
  -- one, and the preset whose declaration is shown.
  , roomPresets :: Array Preset
  , roomPresetName :: String
  , roomPresetShown :: Maybe String
  }

initial :: State
initial =
  { caps: Nothing
  , role: Guest
  , nickname: ""
  , view: NowPlaying
  , cmd: Nothing
  , idle: Nothing
  , lib: Nothing
  , status: Mpd.emptyStatus
  , current: Nothing
  , queue: []
  , songs: 0
  , dbStamp: 0
  , path: ""
  , query: ""
  , queryTick: 0
  , entries: []
  , addedBy: []
  , vetoes: []
  , error: Nothing
  , errorTick: 0
  , ticks: 0
  , volDraft: Nothing
  , volSent: Nothing
  , volSending: false
  , volBeforeMute: Nothing
  , fader: Nothing
  , curve: Nothing
  , wheelPx: 0.0
  , seekDraft: Nothing
  , deck: Nothing
  , deckLevel: Nothing
  , artTry: 0
  , ytLink: Nothing
  , ytText: ""
  , ytBusy: false
  , ytCount: { at: 0, total: 0 }
  , ytNote: Nothing
  , clearArmed: Nothing
  , clearTick: 0
  , drag: Nothing
  , pane: PaneQueue
  , saved: []
  , plSongs: []
  , plName: ""
  , plRename: ""
  , plArmed: Nothing
  , plTick: 0
  , plNote: Nothing
  , rowPicks: []
  , rowAnchor: Nothing
  , locked: false
  , hues: []
  , huesKnown: false
  , rules: []
  , members: []
  , smart: Rule.blank
  , smartName: ""
  , smartHits: Nothing
  , smartBusy: false
  , smartNote: Nothing
  , smartTick: 0
  , smartAsks: 0
  , smartAnchor: Nothing
  , mode: Tags
  , browser: emptyBrowser 800.0
  , fromCatalog: false
  , catalogDown: false
  , catalogMisses: 0
  , tracksDue: false
  , trackSort: Nothing
  , props: Props.defaults
  , propWidths: []
  , propsOpen: false
  , propDrag: Nothing
  , propMoved: false
  , known: []
  , knownFor: ""
  , lyrics: Nothing
  , asks: Bucket.full
  , boosts: Bucket.full
  , nowMs: 0.0
  -- The top of the list, which is where a page opens (Near.start).
  , near: { first: 0, last: 80 }
  , farPx: 0.0
  , statusAsk: quietAsk
  , currentAsk: quietAsk
  , queueAsk: quietAsk
  , plAsk: quietAsk
  , hold: Nothing
  , holdTick: 0
  , swallow: false
  , barTab: TabVolume
  , albumMode: false
  , albumBusy: false
  , dest: ToQueue
  , libNote: Nothing
  , resize: Nothing
  , colDrag: Nothing
  , colMoved: false
  , kiss: kissDefault
  , voices: []
  , morph: Nothing
  , morphTick: 0
  , rooms: []
  , roomBring: Nothing
  , roomArmed: Nothing
  , roomTick: 0
  , roomCal: Nothing
  , roomMaster: Nothing
  , roomPresets: []
  , roomPresetName: ""
  , roomPresetShown: Nothing
  }

data Action
  = Init
  | Opened Conn Int
  | Closed Conn Int
  | Chunk Conn Int String
  | Tick
  | Open View
  | Command String
  -- The loop button: the next of off, the queue, this track, and stop
  -- after this track (Loop).
  | StepLoop
  -- The level's fader: pressed, dragged, let go, a notch of a mouse
  -- wheel, a key (Fader). Mute.
  | GrabFader Event
  | DragFader Event
  | DropFader
  | FaderWheel Event
  | FaderKey KeyboardEvent
  | ToggleMute
  | GrabRow Int Event
  | DragRow Event
  | DropRow
  | GripKey Int KeyboardEvent
  | DeckOpened
  | DeckClosed
  | ArtMissing
  | DragSeek String
  | CommitSeek String
  | Browse String
  | SetMode BrowseMode
  -- One column in or out of the chain, the lossless switch, and Reset:
  -- the search emptied and every column back to All and to its top.
  | ToggleColumn Axis
  | ToggleLossless
  | ResetLibrary
  -- A divider between columns or under them: grabbed, dragged, let go.
  | GrabDivider Divider Event
  | DragDivider Event
  | DropDivider
  -- A click on a value row: plain, shift or with the platform's
  -- modifier, which the handler reads off the event.
  | Choose Axis String MouseEvent
  -- The All row, or a chip on a phone: clear one column's selection.
  | ClearColumn Axis
  | JumpTo Axis String
  -- A click on a track row: plain picks one, the platform's modifier
  -- adds or removes one, shift extends from the last row picked.
  | ChooseTrack Int MouseEvent
  | ClearTracks
  -- Pick every track the list is of, and a key pressed in the list:
  -- the platform's modifier with A does the same, Escape clears.
  | PickAllTracks
  | TrackKey KeyboardEvent
  | Scrolled Axis Event
  | ScrolledTracks Event
  -- A click on a heading of the track table, by the catalog's name for
  -- the order: sort by it, turn it round, and the third click goes back
  -- to the library's own order. The column settings opened or shut, and
  -- one property switched on or off.
  | SortBy String
  | ToggleProps
  | ToggleProp String
  -- In the column settings: a shown property moved one place earlier
  -- (-1) or later (1), and every dragged width forgotten. In the heading
  -- row: an edge of a property's column grabbed, dragged, let go.
  | MoveProp String Int
  | ResetPropWidths
  | GrabProp String Event
  | DragProp Event
  | DropProp
  -- The window changed size, or a view with lists in it was opened:
  -- measure the lists again.
  | Measure
  -- The page scrolled: a long queue may have new rows on screen (Near).
  | PageScrolled
  | Veto String (Maybe Int)
  -- A guest's boost of a queued track: its file and its song id.
  | Boost String Int
  | AddFilter
  | PlayFilter
  -- A keystroke in the search box, a pause after one, Enter, and the
  -- clear button.
  | SetQuery String
  | QueryPaused Int
  | Search Event
  | ClearQuery
  | PlayStation Station
  | AddPath String
  | PlayPath String
  | PlayPos Int
  | DeletePos Int
  -- Clearing the queue takes two presses: the first arms the button, the
  -- second within clearConfirmMs clears. The timer's disarm names the
  -- press it belongs to.
  | ClearQueue
  | ClearDisarm Int
  -- The YouTube helper: its socket opening and closing, a message off it,
  -- the link field, and the button that sends the link.
  | YtOpened
  | YtClosed
  | YtChunk String
  | YtText String
  | YtSubmit Event
  -- Saved playlists, on the host's Queue view: switching panes, the
  -- save-as field and its submit, play (replace the queue), add (append
  -- to it), append the queue to a playlist, delete, the rename field and
  -- its submit, and removing one row of the open playlist.
  | SetPane QueuePane
  | PlNameText String
  | SaveQueue Event
  | PlayPlaylist String
  | AddPlaylist String
  | AppendQueueTo String
  | DeletePlaylist String
  | RenameText String
  | RenamePlaylist Event
  | PlRemove Int
  -- A row of the open playlist played: the queue becomes that playlist
  -- and starts at that row.
  | PlPlayFrom String Int
  -- Rows of the queue or of the open playlist, ticked: a click on a
  -- row's box or body (shift takes the run from the last one), all of
  -- them, none of them; the ticked rows removed; the ticked rows moved
  -- as one block, to the top (-2), up one (-1), down one (1), to the
  -- bottom (2), or to just after what is playing (0).
  | PickRow Int MouseEvent
  | PickAllRows
  | ClearRows
  | RemovePicked
  | MovePicked Int
  -- The lock on what is playing, on or off.
  | ToggleLock
  -- Scroll the queue to the row that is playing.
  | ShowPlaying
  -- The smart playlist builder: a field typed in, a switch flipped, the
  -- rule run, the name typed, the result saved as a playlist, the
  -- result sent to the queue (true to play it), the builder opened on a
  -- playlist's own rule, and a playlist made again from its rule.
  --
  -- Every change to the rule is followed, once the changes pause, by
  -- what the rule now finds (SmartPaused, by the number of the change
  -- it waited on). On the wheel: a key pressed, a pattern of keys laid
  -- around the key last pressed, and every key cleared.
  | SmartSet String String
  | SmartFlip String
  | SmartPaused Int
  | SmartKey String
  | SmartShape String
  | SmartKeysClear
  | SmartRun
  | SmartName String
  | SmartSave Event
  | SmartQueue Boolean
  | SmartOpen String
  | SmartRebuild String
  | UpdateLibrary
  -- Twice a minute, a ping on each quiet connection (keepaliveMs says
  -- why), and the check that follows a lost connection after
  -- offlineNoticeMs.
  | Keepalive
  | LinkCheck Conn
  -- The notice at the foot of the page: pressed away, and timed out,
  -- by its number.
  | DismissError
  | ErrorExpire Int
  -- Previous (-1) or next (1): pressed, released, and the click that
  -- follows a release.
  | HoldStart Int
  | HoldEnd
  | SkipClick Int
  | SetBarTab BarTab
  -- A transport command: one that changes what is audible, and so goes
  -- to the deck as a cut. Command is for the ones that do not.
  | Transport String
  -- Kissaten mode's fade window: pressed, dragged sideways to change
  -- the crossfade, let go (a press that did not move steps the glide),
  -- and a key on it.
  | GrabCurve Event
  | DragCurve Event
  | DropCurve
  | CurveKey KeyboardEvent
  -- The change of track the player is showing is over, by its key.
  | MorphDone Int
  | GrabCol Axis Event
  | DragCol Event
  | DropCol
  -- What the deck said.
  | DeckChunk String
  | ToggleAlbumMode
  -- The "Add to" select: "" for the queue, a playlist's name otherwise.
  | SetDest String
  -- The Rooms view: a coordinator's socket opening and closing, a line
  -- off it, a request to one room's coordinator, and the three things
  -- that take more than one request.
  | RoomOpened String Int
  | RoomClosed String Int
  | RoomChunk String Int String
  | RoomAsk String String
  | RoomBring String
  | RoomSilence String
  | RoomEverywhere
  -- A zone: a room asked to stand apart from its zone (two presses; of
  -- the zone's leader it splits the zone), and the zone's own fader
  -- moved, which moves every room standing in it together. Rejoining
  -- is one request (RoomAsk), and the fader is let go as the master is
  -- (RoomMasterDone).
  | RoomZoneLeave String
  | RoomZoneMaster String String
  -- A room's deck: its socket opening and closing, a line off it; a
  -- room's fader on this page moved, and let go.
  | RoomDeckOpened String Int
  | RoomDeckClosed String Int
  | RoomDeckChunk String Int String
  | RoomLevel String String
  | RoomLevelDone String
  -- Calibration: begun with another room, its slider moved, a nudge of
  -- so many milliseconds, and ended.
  | RoomCalStart String
  | RoomCalTravel String
  | RoomCalNudge Int
  | RoomCalStop
  -- The mixer: the master moved and let go, a channel's timing nudged
  -- by so many milliseconds, and the presets: the name typed, the mix
  -- as it stands saved under it, one recalled (true for one declared in
  -- Nix), one of this browser's dropped, and one's declaration shown.
  | RoomMaster String
  | RoomMasterDone
  | RoomTiming String Int
  | RoomPresetName String
  | RoomPresetSave
  | RoomPresetRecall Boolean String
  | RoomPresetDrop String
  | RoomPresetShow String

-- | The monad every handler and helper runs in.
type M o m = H.HalogenM Whole Action () o m

-- | What the idle connection waits for. With a deck the page does not
-- | wait for "mixer": the deck moves the card every 10 ms of every fade,
-- | MPD reports each of those writes as a mixer change, and the page that
-- | read `status` for every one of them was flooded through every
-- | transition (that is what made the redesign branch stop answering).
-- | The deck reports the level itself, at most ten times a second.
idleCommand :: Boolean -> String
idleCommand withDeck =
  "idle player"
    <> (if withDeck then "" else " mixer")
    <> " playlist stored_playlist options database update sticker"

stickerName :: String
stickerName = "nixtune.added_by"

vetoName :: String
vetoName = "nixtune.vetoes"

nicknameKey :: String
nicknameKey = "nixtune.nickname"

-- | How long a smart playlist's rule has to go unchanged before the
-- | builder asks what it now finds, in milliseconds. Long enough that a
-- | name being typed is not asked about letter by letter, short enough
-- | that a key pressed on the wheel is answered before the next press.
smartPauseMs :: Number
smartPauseMs = 320.0

-- | How long typing has to pause before the search is applied, and how
-- | many characters it needs. Enter applies any length at once.
searchPauseMs :: Number
searchPauseMs = 250.0

searchMinChars :: Int
searchMinChars = 2

-- | How long previous or next has to be held before it scrubs, how often
-- | a scrub steps, and how far: holdStep seconds for the first few
-- | steps, then holdStepFast, so a short hold nudges and a long one
-- | crosses a side of a record.
holdDelayMs :: Number
holdDelayMs = 380.0

holdEveryMs :: Number
holdEveryMs = 220.0

holdStep :: Number
holdStep = 4.0

holdStepFast :: Number
holdStepFast = 12.0

holdFastAfter :: Int
holdFastAfter = 12

-- | The most steps a scrub takes before it ends as though released: a
-- | little over a minute, past which a press still held is a release
-- | that never arrived.
holdMostSteps :: Int
holdMostSteps = 300

-- | How often a quiet connection is pinged. MPD closes a connection that
-- | has sent nothing for connection_timeout, sixty seconds unless
-- | configured, and only a connection parked in `idle` is exempt. The
-- | command and library connections are silent whenever nobody is
-- | pressing anything, so without this they were dropped and reopened
-- | once a minute each, for as long as the page was open.
keepaliveMs :: Int
keepaliveMs = 25000

-- | How long a notice about one refused or failed request stays at the
-- | foot of the page before it goes by itself, in milliseconds. The
-- | notice that the player is not answering is not one of these: it
-- | stays for as long as that is so.
faultMs :: Number
faultMs = 9000.0

-- | How long a connection has to stay down before the page says so. A
-- | reconnect that succeeds inside this is not worth a word: the dot in
-- | the corner shows it and nothing the person was doing was lost.
offlineNoticeMs :: Number
offlineNoticeMs = 8000.0

-- | The most tracks album mode will fetch to put in order. Past this the
-- | add is refused with a reason, because a reply that size is not
-- | bounded by anything the person chose.
albumFetchLimit :: Int
albumFetchLimit = 4000

-- | How long the Clear button waits for the press that confirms it.
clearConfirmMs :: Number
clearConfirmMs = 3000.0

-- | Where unmute lands when no earlier level is remembered.
unmuteFloor :: Int
unmuteFloor = 20

-- | A press or a drag names a level, and the deck moves there by itself,
-- | promptly, or along the glide chosen in Kissaten mode
-- | (packages/nixtune-deck). The page only says where to go, so it passes
-- | a drag on at most this often, in milliseconds. The last level named
-- | is always sent.
volumeSendMs :: Number
volumeSendMs = 60.0

-- | What the bar shows of Kissaten mode before the deck has said
-- | anything: the deck's own defaults.
kissDefault :: Kiss
kissDefault = { fade: 2500, glide: "sneak" }

-- | How long the player's change of track takes when the deck has not
-- | said how long the crossfade is (no deck, or MPD's own cut).
morphDefaultMs :: Int
morphDefaultMs = 700

-- | The crossfade's stops, in milliseconds. A drag across the fade
-- | window steps from one to the next and rests nowhere between. They
-- | are closer together at the short end, where a quarter of a second
-- | is heard, and further apart at the long end, where it is not.
kissFades :: Array Int
kissFades = [ 500, 750, 1000, 1500, 2000, 2500, 3000, 4000, 5000, 6000, 8000, 10000, 12000, 16000, 18000, 20000, 25000, 30000, 40000, 50000, 60000 ]

-- | The stop a crossfade time is on: the last stop not above it.
kissStop :: Int -> Int
kissStop ms = max 0 (Array.length (Array.filter (_ <= ms) kissFades) - 1)

-- | How far a column button is dragged before it changes places with
-- | its neighbour, in pixels: about one button.
colSwapPx :: Number
colSwapPx = 42.0

maxVolumeOf :: State -> Int
maxVolumeOf st = maybe 100 _.maxVolume st.caps

-- | The level to show: the press just made, else where the deck says the
-- | level is going, else (with no deck) what MPD last reported.
shownVolume :: State -> Maybe Int
shownVolume st = case st.volDraft, st.deckLevel of
  Just v, _ -> Just v
  Nothing, Just l -> Just l.target
  Nothing, Nothing -> st.status.volume

-- | The level that is sounding now: the deck's report of where the level
-- | is, or MPD's on a host with no deck. The bar lights its wedge and
-- | counts its figures from this while the cap sits where it was put, so
-- | the level is seen trailing the hand and catching up. During a change
-- | of track the bar shows the level the deck is holding to.
soundingVolume :: State -> Maybe Int
soundingVolume st = case st.deckLevel of
  Just l -> Just (if l.cutting then l.target else l.sounding)
  Nothing -> case st.status.volume of
    Just v -> Just v
    Nothing -> st.volDraft

-- | Has the level the page asked for been reported back, give or take a
-- | step.
arrived :: Maybe Int -> Maybe Int -> Boolean
arrived want got = case want, got of
  Just a, Just b -> a - b <= 1 && b - a <= 1
  _, _ -> false

-- | A request whose failure is not worth a banner. A player whose
-- | sticker database is missing answers a sticker request with an error,
-- | and the only consequence is that nobody's name appears beside a queue
-- | entry. The regex probe failing is its answer, not a fault.
isQuiet :: Req -> Boolean
isQuiet = case _ of
  RStickers -> true
  RVetoes -> true
  RProbe -> true
  -- A playlist deleted from another page between the click that opened
  -- it and the reply: the editor says so from the saved list instead.
  RPlaylistSongs _ -> true
  RHues -> true
  RRules -> true
  RFiles _ -> true
  RQuietly -> true
  _ -> false

-- | The browser's store key for what the page remembers between visits
-- | besides the library index: the layout of the library.
layoutKey :: String
layoutKey = "nixtune.layout"

-- | The key for the lock on what is playing.
lockKey :: String
lockKey = "nixtune.lock"

-- | Where this browser keeps what is left of its party requests and of
-- | its boosts.
asksKey :: String
asksKey = "nixtune.party.asks"

boostsKey :: String
boostsKey = "nixtune.party.boosts"

-- | The stickers a saved playlist carries: its colour, and its rule if
-- | it was made from one.
hueSticker :: String
hueSticker = "nixtune.color"

ruleSticker :: String
ruleSticker = "nixtune.rule"

-- | And the key for which properties the track table shows.
propsKey :: String
propsKey = "nixtune.props"

-- | The key for the mixes saved from the Rooms view.
presetsKey :: String
presetsKey = "nixtune.presets"

-- | The narrowest a dragged column goes, and what a drag leaves the
-- | column that stretches, in pixels. The second is the 7rem of
-- | Props.gridColumns.
propFloor :: Number
propFloor = 36.0

stretchFloor :: Number
stretchFloor = 112.0

-- | Every attribution in the database, in one command.
stickerFind :: String
stickerFind = "sticker find song \"\" " <> stickerName

-- | Every vote in the database, likewise.
vetoFind :: String
vetoFind = "sticker find song \"\" " <> vetoName

-- | Who has voted against a track. The sticker holds nicknames
-- | separated by commas; a nickname is two words from the page's own
-- | lists and can never contain one.
votersAgainst :: State -> String -> Array String
votersAgainst st uri = case lookup uri st.vetoes of
  Nothing -> []
  Just raw -> Array.filter (_ /= "") (map trim (split (Pattern ",") raw))

-- | How many votes it takes.
vetoLimit :: State -> Int
vetoLimit st = maybe 3 _.vetoes st.caps

partyOn :: State -> Boolean
partyOn st = maybe false _.party st.caps

isStream :: String -> Boolean
isStream uri = isJust (indexOf (Pattern "://") uri)

-- | Who a track is by, for a line of its own: its artist, else its
-- | album artist, else nothing.
artistOf :: Song -> String
artistOf s = fromMaybe "" (s.artist <|> s.albumArtist)

-- | The scroll element of one column and of the track list, so a
-- | handler can move them and measure them.
colRef :: Axis -> H.RefLabel
colRef axis = H.RefLabel ("col-" <> tagOf axis)

tracksRef :: H.RefLabel
tracksRef = H.RefLabel "tracks"

-- | The scrolling view, the row of columns and the browser box, for the
-- | things that measure them: a row drag near an edge, and the dividers.
pageRef :: H.RefLabel
pageRef = H.RefLabel "page"

columnsRef :: H.RefLabel
columnsRef = H.RefLabel "columns"

browserRef :: H.RefLabel
browserRef = H.RefLabel "browser"

-- | The cells of the track table's heading row, which a drag of a
-- | column's edge measures.
headRef :: H.RefLabel
headRef = H.RefLabel "trackhead"