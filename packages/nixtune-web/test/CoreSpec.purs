-- | The rules of Core.step, each tried with no browser and no player.
-- |
-- | `main` runs every case and throws, naming each one that failed, if
-- | any did. The page's build runs it (default.nix), so a build that
-- | finishes has passed them.
module CoreSpec (main) where

import Prelude

import Core (Command(..), Msg(..), RuleFor(..), Step, step)
import Data.Array (catMaybes, filter, foldl, head, index, length, null, range, snoc, take, uncons)
import Data.Argonaut.Parser (jsonParser)
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), contains, joinWith, split)
import Effect (Effect)
import Effect.Exception (throw)
import Mpd (PlayState(..))
import Mpd as Mpd
import Fader as Fader
import Browse (Axis(..), TagValue, columnOf)
import Album as Album
import Bucket as Bucket
import Canon as Canon
import Party as Party
import Lrc (Got(..))
import Lrc as Lrc
import Lyrics as Lyrics
import Data.Array as Array
import Rule as Rule
import Data.Tuple (Tuple(..), fst)
import Rooms (ballDelay, linkOf, parseStatus)
import Rooms as Rooms
import Types (Divider(..), Link, BarTab(..), BrowseMode(..), Conn(..), Dest(..), QueuePane(..), Req(..), Role(..), State, View(..), VoiceState(..), initial, roomLink)

-- | A case: its name, and whether it held.
type Case = { name :: String, held :: Boolean }

check :: String -> Boolean -> Case
check name held = { name, held }

-- | The lines a step sends to MPD on the command connection, in order.
sent :: Step -> Array String
sent r = catMaybes (map line r.commands)
  where
  line = case _ of
    Send Cmd _ l -> Just l
    _ -> Nothing

count :: String -> Step -> Int
count l r = length (filter (_ == l) (sent r))

-- | What a step asks the browser for besides sending lines, by name
-- | and in order: the catalog about the queue, the rows on screen, the
-- | lock kept, a socket opened.
handed :: Step -> Array String
handed r = catMaybes (map name r.commands)
  where
  name = case _ of
    AskAbout _ _ _ -> Just "facts"
    AskLyrics url _ -> Just ("lyrics " <> url)
    MeasureQueue -> Just "near"
    SaveLock on -> Just (if on then "lock on" else "lock off")
    ConnectDeck -> Just "connect deck"
    ConnectHelper -> Just "connect helper"
    Connect Cmd -> Just "connect cmd"
    Connect Lib -> Just "connect lib"
    Connect Idle -> Just "connect idle"
    OpenRoom n -> Just ("open " <> n)
    OpenRoomDeck n -> Just ("open deck " <> n)
    CloseRooms -> Just "close rooms"
    ToRoom n l -> Just (n <> ": " <> l)
    ToRoomDeck n l -> Just (n <> " deck: " <> l)
    AskClock n -> Just (n <> ": clock?")
    ToHelper l -> Just ("helper: " <> l)
    MeasureLists -> Just "lists"
    SaveLayout -> Just "save layout"
    SaveTable -> Just "save table"
    LoadPresets -> Just "load presets"
    SavePresets ps -> Just ("save presets: " <> joinWith "," (map _.name ps))
    _ -> Nothing

-- | The delays a step starts, each with the morph it ends, if it ends one.
delays :: Step -> Array { ms :: Int, morph :: Maybe Int }
delays r = catMaybes (map one r.commands)
  where
  one = case _ of
    Later ms (TurnOver k) -> Just { ms, morph: Just k }
    Later ms _ -> Just { ms, morph: Nothing }
    _ -> Nothing

-- | The lines a step sends to the deck, in order.
toDeck :: Step -> Array String
toDeck r = catMaybes (map one r.commands)
  where
  one = case _ of
    ToDeck l -> Just l
    _ -> Nothing

-- | The command lists a step sends to MPD, in order.
lists :: Step -> Array (Array String)
lists r = catMaybes (map one r.commands)
  where
  one = case _ of
    SendList Cmd ls -> Just ls
    _ -> Nothing

-- | How many messages a step asks to be given later, and after how long.
waits :: Step -> Array Int
waits r = catMaybes (map one r.commands)
  where
  one = case _ of
    Later ms _ -> Just ms
    _ -> Nothing

-- | A step, and then every message it asked to be given later, and
-- | theirs, until none is left or `most` have been given: a sender or a
-- | scrub run to its end with no clock.
settle :: Int -> Step -> Step
settle most r0 = go most r0 (due r0)
  where
  due r = catMaybes (map one r.commands)
  one = case _ of
    Later _ m -> Just m
    _ -> Nothing
  go n acc pending = case uncons pending of
    Just { head: m, tail } | n > 0 ->
      let
        r = step m acc.state
      in
        go (n - 1) { state: r.state, changed: true, commands: acc.commands <> r.commands } (tail <> due r)
    _ -> acc

-- | What a step asks to be given next, by name: each column and the list.
wanted :: Step -> Array String
wanted r = catMaybes (map one r.commands)
  where
  one = case _ of
    Now (ColumnWanted _ AxGenre) -> Just "genre"
    Now (ColumnWanted _ AxArtist) -> Just "artist"
    Now (ColumnWanted _ AxAlbum) -> Just "album"
    Now TracksWanted -> Just "list"
    _ -> Nothing

-- | A message carried out the way Main.drive carries it out, with no
-- | page and no player: every command in order, a message given `Now`
-- | stepped at once, the browser's store answered from `store`. What
-- | comes back is the last state and what would have gone out: the
-- | lines to MPD on the library connection, how often that connection
-- | was reopened, the windows asked of the catalog, where lists were
-- | put, and which columns were written to the store.
type Played =
  { state :: State
  , lib :: Array String
  , reopened :: Int
  , catalog :: Array { gen :: Int, from :: Int, want :: Int }
  , placed :: Array String
  , stored :: Array String
  -- Lines on the command connection, one at a time and as lists; lines
  -- to the deck; command lists with one reply; what was asked of the
  -- catalog besides the list; playlists a hue was rolled for.
  , cmd :: Array String
  , lists :: Array (Array String)
  , deck :: Array String
  , batches :: Array (Array String)
  , runs :: Int
  , releases :: Int
  , rules :: Array RuleFor
  , rolled :: Array String
  }

play :: (String -> Maybe (Array TagValue)) -> Array Msg -> State -> Played
play store msgs st0 = go (map Now msgs) { state: st0, lib: [], reopened: 0, catalog: [], placed: [], stored: [], cmd: [], lists: [], deck: [], batches: [], runs: 0, releases: 0, rules: [], rolled: [] }
  where
  go cmds acc = case uncons cmds of
    Nothing -> acc
    Just { head: c, tail } -> case c of
      Now m ->
        let
          r = step m acc.state
        in
          go (r.commands <> tail) acc { state = r.state }
      ReadStore axis tag _ -> go ([ Now (StoreSaid axis (store tag)) ] <> tail) acc
      Send Lib _ l -> go tail acc { lib = snoc acc.lib l }
      Reopen Lib -> go tail acc { reopened = acc.reopened + 1 }
      AskCatalog _ _ w -> go tail acc { catalog = snoc acc.catalog w }
      PlaceColumn axis top -> go tail acc { placed = snoc acc.placed (nameOf axis <> " " <> show top) }
      PlaceTracks top -> go tail acc { placed = snoc acc.placed ("list " <> show top) }
      WriteStore tag _ _ -> go tail acc { stored = snoc acc.stored tag }
      Send Cmd _ l -> go tail acc { cmd = snoc acc.cmd l }
      SendList Cmd ls -> go tail acc { lists = snoc acc.lists ls }
      ToDeck l -> go tail acc { deck = snoc acc.deck l }
      SendBatch _ _ _ ls -> go tail acc { batches = snoc acc.batches ls }
      AskCatalogRuns _ _ _ -> go tail acc { runs = acc.runs + 1 }
      AskReleases _ _ _ -> go tail acc { releases = acc.releases + 1 }
      AskRule _ _ what -> go tail acc { rules = snoc acc.rules what }
      RollHues names -> go tail acc { rolled = acc.rolled <> names }
      _ -> go tail acc
  nameOf = case _ of
    AxGenre -> "genre"
    AxArtist -> "artist"
    AxAlbum -> "album"

noStore :: String -> Maybe (Array TagValue)
noStore _ = Nothing

named :: Array String -> Array TagValue
named = map \n -> { display: n, key: n, year: Nothing }

-- | A store that holds the two whole-library columns a page shows.
warm :: String -> Maybe (Array TagValue)
warm = case _ of
  "artist" -> Just (named [ "Bill Evans", "Miles Davis", "Nina Simone" ])
  "album" -> Just (named [ "Blue Train", "Kind of Blue", "Pastel Blues" ])
  _ -> Nothing

-- | A store that holds the artists and not the albums.
artistOnly :: String -> Maybe (Array TagValue)
artistOnly tag = if tag == "artist" then warm tag else Nothing

-- | The Library view open on a host, the database read, the player
-- | known to have regular expressions, nothing loaded yet.
lib0 :: State
lib0 = host { view = Library, mode = Tags, songs = 5000, dbStamp = 7, browser = host.browser { regex = true } }

-- | The same with both columns in from the store and the list asked for.
loaded :: State
loaded = (play warm [ ColumnsWanted ] lib0).state

-- | The same with one artist and one of that artist's albums chosen,
-- | and everything those asked for answered.
chosen :: State
chosen = c.state
  where
  a = play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded
  b = play warm [ albumsReply a.state [ "Kind of Blue", "Milestones" ] ] a.state
  c = play warm [ ValueChosen AxAlbum "Kind of Blue" false false ] b.state

-- | MPD's reply to the album column's request that is out, holding these.
albumsReply :: State -> Array String -> Msg
albumsReply st names = Answered (RTagValues AxAlbum (columnOf AxAlbum st.browser).gen) (map ("Album: " <> _) names)

has :: String -> Array String -> Boolean
has needle = not <<< null <<< filter (contains (Pattern needle))

words :: String -> Array String
words = split (Pattern " ")

-- | A message carried out with nothing in the browser's store.
did :: Array Msg -> State -> Played
did = play noStore

-- | One artist chosen, MPD's list counted at two tracks and both held.
twoHeld :: State
twoHeld = c.state
  where
  a = play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded
  gen = a.state.browser.tracks.gen
  b = play warm [ Answered (RTrackCount gen) [ "songs: 2" ] ] a.state
  c = play warm [ Answered (RTracks { gen, from: 0, want: 2 }) (song 1 "so-what.flac" <> song 2 "blue-in-green.flac") ] b.state

-- | The same list as the catalog's, of 300 tracks, none of them held.
fromCatalog :: State
fromCatalog = b.state
  where
  a = play warm [ ValueChosen AxArtist "Miles Davis" false false ] (withCatalog loaded)
  b = play warm [ CatalogSaid { gen: a.state.browser.tracks.gen, from: 0, want: 200 } (Just (page 300)) ] a.state

pageOf :: Array String -> Canon.Page
pageOf names = { total: length names, songs: Mpd.parseSongs (join (map (\n -> [ "file: " <> n ]) names)), facts: [] }

-- | Two saved playlists, and a host that keeps stickers on them.
shelved :: State
shelved = (did [ Answered RSaved [ "playlist: Late", "Last-Modified: x", "playlist: Early", "Last-Modified: y" ], Answered RHues [ "playlist: Late", "sticker: nixtune.color=200" ] ] onQueue { plAsk = { out: true, again: false } }).state

-- | A connection that has greeted, with these requests outstanding.
linked :: Array Req -> Maybe Link
linked asked = Just { serial: 1, ready: true, asked, queued: [] }

isSendLib :: Command -> Boolean
isSendLib = case _ of
  Send Lib _ _ -> true
  _ -> false

about :: Number -> Number -> Boolean
about a b = a - b < 0.0001 && b - a < 0.0001

-- | The lines a step sends on the idle connection.
idleSent :: Step -> Array String
idleSent r = catMaybes (map one r.commands)
  where
  one = case _ of
    Send Idle _ l -> Just l
    _ -> Nothing

-- | A host built with multiroom: this room is the kitchen, and the lab
-- | is the other.
housed :: State
housed = (withCatalog host) { caps = map (_ { multiroom = Just { room: "kitchen", peers: [ { name: "kitchen", host: "nixtune.lan", port: 80 }, { name: "lab", host: "labtunes.lan", port: 80 } ], presets: [ { name: "quiet", levels: [ { room: "kitchen", level: 12 }, { room: "lab", level: 9 } ], travel: [ { focus: "kitchen", room: "lab", ms: 28 } ] } ], zones: [] } }) (withCatalog host).caps, view = Rooms }

-- | The same with a socket open to each room, both ready.
inRooms :: State
inRooms = housed { rooms = [ room "kitchen" 1 11, room "lab" 2 12 ] }
  where
  room name serial deckSerial = (roomLink name serial) { ready = true, deckSerial = deckSerial, deckReady = true }

-- | The same with the kitchen leading the lab: the kitchen's own speaker
-- | on its own stream, and the lab in its audience.
grouped :: State
grouped =
  ( did
      [ RoomSaid "kitchen" 1 "status room=kitchen intent=own source=- audience=lab suspended=- moved-to=- path=own-server interrupted-by=- focus=kitchen calibrating=-"
      , RoomSaid "lab" 2 "status room=lab intent=following source=kitchen audience=- suspended=- moved-to=- path=peer-server interrupted-by=- focus=- calibrating=-"
      ]
      inRooms
  ).state

-- | A home of three rooms with a zone, the house, which the lab leads
-- | and the kitchen is the other room of; the den is in no zone. Seen
-- | from the room named, with a socket open to each room and each
-- | having said what it is: the zone whole, the kitchen following the
-- | lab, the den alone.
zoned :: String -> State
zoned me =
  ( did
      [ RoomSaid "kitchen" 1 "status room=kitchen intent=following source=lab audience=- suspended=- moved-to=- path=peer-server interrupted-by=- focus=- calibrating=- travel=- apart=no rendering=-"
      , RoomSaid "lab" 2 "status room=lab intent=own source=- audience=kitchen suspended=- moved-to=- path=own-server interrupted-by=- focus=lab calibrating=- travel=- apart=no rendering=-"
      , RoomSaid "den" 3 "status room=den intent=own source=- audience=- suspended=- moved-to=- path=direct interrupted-by=- focus=- calibrating=- travel=- apart=no rendering=-"
      ]
      ( housed
          { caps = map
              ( _
                  { multiroom = Just
                      { room: me
                      , peers: [ { name: "kitchen", host: "nixtune.lan", port: 80 }, { name: "lab", host: "labtunes.lan", port: 80 }, { name: "den", host: "dentunes.lan", port: 80 } ]
                      , presets: []
                      , zones: [ { name: "house", title: "House", leader: "lab", rooms: [ "kitchen", "lab" ], airplay: Just "House" } ]
                      }
                  }
              )
              housed.caps
          , rooms = [ room "kitchen" 1 11, room "lab" 2 12, room "den" 3 13 ]
          }
      )
  ).state
  where
  room name serial deckSerial = (roomLink name serial) { ready = true, deckSerial = deckSerial, deckReady = true }

-- | What a room of that home says once it has been asked to stand
-- | apart from its zone: on its own, and saying so.
apartLine :: String -> String
apartLine name = "status room=" <> name <> " intent=own source=- audience=- suspended=- moved-to=- path=direct interrupted-by=- focus=- calibrating=- travel=- apart=yes rendering=-"

levelOf :: String -> State -> Maybe Int
levelOf name st = join (map _.level (head (filter (\k -> k.name == name) st.rooms)))

wantedOf :: String -> State -> Maybe Int
wantedOf name st = join (map _.wanted (head (filter (\k -> k.name == name) st.rooms)))

noteOf :: String -> State -> Maybe String
noteOf name st = join (map _.note (head (filter (\k -> k.name == name) st.rooms)))

isPreview :: RuleFor -> Boolean
isPreview = case _ of
  ForPreview _ -> true
  _ -> false

-- | A host that names a catalog. Only catalogPath matters to the core.
withCatalog :: State -> State
withCatalog st = st
  { caps = Just
      { hostname: "t"
      , hardware: { profile: "null", output: "null", card: Nothing, mixer: Nothing }
      , modules: []
      , library: true
      , stations: []
      , websocketPath: "/ws"
      , volumePath: Nothing
      , artPath: Nothing
      , youtubePath: Nothing
      , youtubeArtist: Nothing
      , youtubeDirectory: Nothing
      , catalogPath: Just "/catalog"
      , lyricsPath: Nothing
      , multiroom: Nothing
      , maxVolume: 100
      , publicUrl: "http://t/"
      , hostPath: "/host"
      , party: false
      , requestsNext: false
      , requestLimit: 0
      , requestRefill: 2
      , boostLimit: 0
      , boostRefill: 20
      , vetoes: 3
      }
  }

-- | A host that keeps lyrics as well.
withLyrics :: State -> State
withLyrics st = (withCatalog st) { caps = map (_ { lyricsPath = Just "/lyrics" }) (withCatalog st).caps }

-- | The lyrics asked for, by URL, in order.
lyricsAsked :: Step -> Array String
lyricsAsked r = catMaybes (map url r.commands)
  where
  url = case _ of
    AskLyrics u _ -> Just u
    _ -> Nothing

sung :: Lrc.Lyrics
sung = { timed: [ { at: 1.0, text: "one" } ], plain: [], instrumental: false }

page :: Int -> Canon.Page
page total = { total, songs: [], facts: [] }

-- | Several messages one after another: the last state, every command.
run :: Array Msg -> State -> Step
run msgs st0 = foldl next { state: st0, changed: false, commands: [] } msgs
  where
  next acc m =
    let
      r = step m acc.state
    in
      { state: r.state, changed: acc.changed || r.changed, commands: acc.commands <> r.commands }

host :: State
host = initial { role = Host }

onQueue :: State
onQueue = host { view = Queue }

playing :: State
playing = host { status = host.status { state = Playing, elapsed = 10.0, duration = 200.0 } }

song :: Int -> String -> Array String
song id file = [ "file: " <> file, "Title: " <> file, "Pos: 0", "Id: " <> show id ]

-- | A host whose deck is connected.
withDeck :: State -> State
withDeck st = st { deck = Just { ready: true } }

-- | A host with no deck at all (the null output): no volumePath.
-- | `initial` has no capabilities read yet, which is the same to the
-- | core.
bare :: State
bare = host

-- | A queue of n tracks, a.flac onward, with ids 10, 11, ... in order.
queued :: Int -> State -> State
queued n st = (step (Answered RQueue block) st { queueAsk = { out: true, again: false } }).state
  where
  block = join (map row (upTo n))
  row i = [ "file: " <> name i <> ".flac", "Title: " <> name i, "Pos: " <> show i, "Id: " <> show (10 + i) ]
  name i = fromMaybe "z" (index [ "a", "b", "c", "d", "e", "f", "g", "h" ] i)
  upTo k = if k <= 0 then [] else range 0 (k - 1)

files :: State -> Array String
files st = map _.file st.queue

cases :: Array Case
cases =
  [ let
      r = step (Told [ "changed: player" ]) host
    in
      check "a change of the player reads the status and the current song" (sent r == [ "status", "currentsong" ] && r.state.statusAsk.out && r.state.currentAsk.out)
  , let
      r = run [ Told [ "changed: player" ], Told [ "changed: player" ], Told [ "changed: player" ] ] host
    in
      check "three reports in a burst cost one read of each, and mark it stale" (count "status" r == 1 && count "currentsong" r == 1 && r.state.statusAsk.again && r.state.currentAsk.again)
  , let
      burst = run [ Told [ "changed: mixer" ], Told [ "changed: mixer" ] ] host
      first = step (Answered RStatus [ "state: play" ]) burst.state
      second = step (Answered RStatus [ "state: play" ]) first.state
    in
      check "a stale status is followed by exactly one more read" (sent first == [ "status" ] && null (sent second) && not second.state.statusAsk.out)
  , let
      r = step (Told [ "changed: playlist", "changed: player" ]) onQueue
    in
      check "the end of a track with consume on, Queue view open: four reads, one change of state" (count "status" r == 1 && count "currentsong" r == 1 && count "playlistinfo" r == 1 && length (sent r) == 4)
  , let
      r = step (Told [ "changed: playlist" ]) host
    in
      check "the queue is not read while no view shows it" (count "playlistinfo" r == 0)
  , let
      asked = step (Told [ "changed: playlist" ]) onQueue
      touched = asked.state { queueAsk = asked.state.queueAsk { again = true }, queue = [] }
      r = step (Answered RQueue (song 1 "a.flac")) touched
    in
      check "a queue reply that was overtaken is not shown, and the queue is read again" (null r.state.queue && sent r == [ "playlistinfo" ] && null (handed r))
  , let
      asked = step (Told [ "changed: playlist" ]) (withCatalog onQueue)
      r = step (Answered RQueue (song 1 "a.flac" <> song 2 "b.flac")) asked.state
    in
      check "a fresh queue reply is shown, then the catalog and the rows on screen are looked at" (length r.state.queue == 2 && handed r == [ "facts", "near" ] && not r.state.queueAsk.out)
  , let
      before = host { current = head (Mpd.parseSongs (song 1 "a.flac")) }
      r = step (Answered RCurrent (song 2 "b.flac")) before
    in
      check "a new track turns the player, and the turn is ended after its time" (isJust r.state.morph && r.state.morphTick == before.morphTick + 1 && map _.morph (delays r) == [ Just (before.morphTick + 1) ])
  , let
      before = host { current = head (Mpd.parseSongs (song 1 "a.flac")) }
      r = step (Answered RCurrent (song 1 "a.flac")) before
    in
      check "the same track read again turns nothing" (isNothing r.state.morph && null (delays r))
  , let
      before = host { current = head (Mpd.parseSongs (song 1 "a.flac")), voices = [ { id: 2, elapsed: 0.0, duration: 200.0, state: Coming, fade: 12.0, left: 11.998 }, { id: 1, elapsed: 190.0, duration: 200.0, state: Going, fade: 12.0, left: 11.0 } ] }
      r = step (Answered RCurrent (song 2 "b.flac")) before
    in
      check "the turn takes as long as the crossfade the deck reports has left" (map _.ms (delays r) == [ 11998 + 200 ])
  , let
      before = host { current = head (Mpd.parseSongs (song 1 "a.flac")), voices = [ { id: 2, elapsed: 0.0, duration: 200.0, state: Coming, fade: 30.0, left: 30.0 } ] }
      r = step (Answered RCurrent (song 2 "b.flac")) before
    in
      check "and never longer than twelve seconds" (map _.ms (delays r) == [ 12000 + 200 ])
  , let
      r = step (Answered RCurrent (song 2 "b.flac")) (withCatalog onQueue)
      away = step (Answered RCurrent (song 2 "b.flac")) (withCatalog host)
    in
      check "the catalog is asked about a new current track only while the Queue view is open" (handed r == [ "facts" ] && null (handed away))
  , let
      asked = step (Told [ "changed: player" ]) host
      r = run [ Refused RStatus, Told [ "changed: player" ] ] asked.state
    in
      check "a refused status stops the wait, so the next change reads it again" (count "status" r == 1)
  , let
      r = step Second playing
    in
      check "a second moves a playing host's clock on by one, in one change" (r.changed && r.state.status.elapsed == 11.0 && null r.commands)
  , let
      r = step Second host
    in
      check "a second changes nothing on a page that is not playing" (not r.changed && null r.commands)
  , let
      r = step Second (playing { role = Guest, view = Queue })
    in
      check "a guest's clock does not run off the Now playing view" (not r.changed)
  , let
      r = step Second (playing { seekDraft = Just 50.0 })
    in
      check "the clock holds still while the playhead is being dragged" (not r.changed)
  , let
      r = step Second (host { voices = [ { id: 1, elapsed: 5.0, duration: 200.0, state: Steady, fade: 0.0, left: 0.4 } ] })
    in
      check "what the room hears moves on with the second, and what is left never goes below nothing" (map _.elapsed r.state.voices == [ 6.0 ] && map _.left r.state.voices == [ 0.0 ])
  , let
      scanning = host { status = host.status { updating = true }, ticks = 9 }
      r = step Second scanning
      early = step Second (scanning { ticks = 3 })
    in
      check "a running scan has its count asked for every tenth second only" (sent r == [ "stats" ] && r.state.ticks == 10 && null (sent early) && early.state.ticks == 4)
  , let
      r = step (Deck [ "voices", "7", "1500", "200000", "on", "0", "0", "8", "0", "180000", "in", "12000", "11000" ]) host
    in
      check "the deck's voices line is read six words to a sound" (map _.id r.state.voices == [ 7, 8 ] && map _.elapsed r.state.voices == [ 1.5, 0.0 ] && map _.left r.state.voices == [ 0.0, 11.0 ])
  , let
      r = step (Deck [ "level", "40", "38", "0" ]) (host { volDraft = Just 40, volSent = Just 40 })
      moving = step (Deck [ "level", "40", "38", "0" ]) (host { volDraft = Just 40, volSending = true })
    in
      check "the volume cap is let go when the deck has taken its level, and not while the hand is still sending" (isNothing r.state.volDraft && isNothing r.state.volSent && moving.state.volDraft == Just 40)
  , let
      r = step (Deck [ "err", "ACK", "no", "such", "song" ]) host
    in
      check "a cut the deck could not run is a notice that goes by itself" (r.state.error == Just "ACK no such song" && waits r == [ 9000 ] && isNothing (step (NoticeDue r.state.errorTick) r.state).state.error)
  , let
      r = step (Deck [ "something", "new" ]) host
    in
      check "a deck line the page does not know changes nothing" (not r.changed && null r.commands)
  , let
      r = step (Deck [ "settings", "1", "2500", "ease" ]) host
    in
      check "the deck's settings set the fade and show the mode" (r.state.kiss == { fade: 2500, glide: "ease" } && r.state.albumMode)
  , let
      r = step (Told [ "changed: database" ]) (host { view = Library, mode = Folders, path = "Jazz" })
    in
      check "a rescan reads the count, and the open folder again" (sent r == [ "status", "stats" ] && length r.commands == 3)
  , let
      r = step (Answered RStats [ "songs: 12", "db_update: 99" ]) (host { dbStamp = 1 })
      same = step (Answered RStats [ "songs: 12", "db_update: 99" ]) r.state
    in
      check "a new database stamp asks for every column again, once" (r.state.songs == 12 && wanted r == [ "artist", "album", "list" ] && null (wanted same))
  , let
      r = step (Told [ "changed: stored_playlist", "changed: sticker" ]) onQueue
      guest = step (Told [ "changed: stored_playlist", "changed: sticker" ]) (onQueue { role = Guest })
    in
      check "saved playlists and their marks are a host's, not a guest's" (has "sticker find playlist" (sent r) && has "listplaylists" (sent r) && not (has "sticker find playlist" (sent guest)) && not (has "listplaylists" (sent guest)))
  -- ---- what the listener does (Deeds) ----
  , let
      r = step (Transported "pause") (withDeck playing)
    in
      check "with a deck, a transport command is a cut sent to the deck and nothing to MPD" (toDeck r == [ "cut 1", "pause" ] && null (sent r) && null (lists r))
  , let
      r = step (Transported "pause") playing
    in
      check "with no deck, it goes to MPD as it is" (sent r == [] && lists r == [ [ "pause" ] ])
  , let
      r = step (PathPlayed "Jazz/Kind of Blue") (withDeck host)
    in
      check "playing a folder is one cut of three lines, in order" (toDeck r == [ "cut 3", "clear", "add \"Jazz/Kind of Blue\"", "play" ])
  , let
      r = step (PathAdded "a.flac") (host { dest = ToPlaylist "Late", role = Host })
      g = step (PathAdded "a.flac") (host { dest = ToPlaylist "Late", role = Guest, nickname = "calm otter" })
    in
      check "a host adds to the chosen playlist; a guest only ever to the queue, signed, and starts a silent player" (sent r == [ "playlistadd \"Late\" \"a.flac\"" ] && isJust r.state.libNote && head (sent g) == Just "add \"a.flac\"" && length (sent g) == 2 && lists g == [ [ "play" ] ])
  , let
      st = (queued 4 onQueue) { status = onQueue.status { state = Playing, song = Just 1, queueLength = 4 } }
      quiet = step (RowRemoved 2) st
      loud = step (RowRemoved 1) (withDeck st)
    in
      check "a removed row leaves the page at once and goes by its id; the playing row's removal is a cut" (files quiet.state == [ "a.flac", "b.flac", "d.flac" ] && sent quiet == [ "deleteid 12" ] && quiet.state.status.queueLength == 3 && toDeck loud == [ "cut 1", "deleteid 11" ] && null (sent loud))
  , let
      st = (queued 3 onQueue) { queueAsk = { out: true, again: false } }
      r = step (RowRemoved 0) st
      late = step (Answered RQueue (song 10 "a.flac")) r.state
    in
      check "a queue read that was out when a row was removed is not shown, and one more follows" (r.state.queueAsk.again && files late.state == [ "b.flac", "c.flac" ] && sent late == [ "playlistinfo" ])
  , let
      first = step ClearPressed (withDeck host)
      second' = step ClearPressed first.state
      lapsed = step (ClearDue 1) first.state
      stale = step (ClearDue 1) (step ClearPressed (step ClearPressed first.state).state).state
    in
      check "clear takes two presses, and the first lapses unless a later press armed it again" (null (toDeck first) && isJust first.state.clearArmed && waits first == [ 3000 ] && toDeck second' == [ "cut 1", "clear" ] && isNothing lapsed.state.clearArmed && stale.state.clearArmed == Just 2)
  , let
      st = (queued 3 onQueue) { nickname = "calm otter", vetoes = [] }
      one = step (Voted "b.flac" Nothing) st
      again = step (Voted "b.flac" Nothing) one.state
    in
      check "a vote is counted once a listener" (length (sent one) == 1 && null (sent again))
  , let
      r = step (FadeStop 3) (withDeck host)
      off = step (FadeStop 99) (withDeck host)
      same = step (FadeStop 5) (withDeck host)
    in
      check "a crossfade stop is a time, told to the deck; a stop it does not have, or the one it is on, is nothing" (r.state.kiss.fade == 1500 && toDeck r == [ "fade 1500" ] && not off.changed && null (toDeck off) && null (toDeck same))
  , let
      st = withDeck host
      click = run [ CurveGrabbed 100.0, CurveMoved 104.0, CurveLetGo ] st
      drag = run [ CurveGrabbed 100.0, CurveMoved 112.0, CurveMoved 124.0, CurveMoved 136.0, CurveLetGo ] st
      back = run [ CurveGrabbed 100.0, CurveMoved 76.0, CurveMoved 52.0, CurveMoved (-400.0), CurveLetGo ] st
    in
      check "the fade window: a press that does not move steps the glide; a drag steps the crossfade by how far it went, and stops at the ends" (toDeck click == [ "glide straight" ] && toDeck drag == [ "fade 3000", "fade 4000", "fade 5000" ] && toDeck back == [ "fade 1500", "fade 750", "fade 500" ] && isNothing drag.state.curve && drag.state.kiss.glide == "sneak")
  , let
      st = host { status = host.status { repeat = false, single = Mpd.SingleOff } }
      off = step LoopStepped st
      all = step LoopStepped st { status = st.status { repeat = true } }
      one = step LoopStepped st { status = st.status { repeat = true, single = Mpd.SingleOn } }
      stop = step LoopStepped st { status = st.status { single = Mpd.SingleOnce } }
      left = step LoopStepped st { status = st.status { single = Mpd.SingleOn } }
    in
      check "the loop steps off, the queue, this track, stop after this track, off; both switches go together; single left on by another client reads as stop" (lists off == [ [ "repeat 1", "single 0" ] ] && lists all == [ [ "repeat 1", "single 1" ] ] && lists one == [ [ "repeat 0", "single oneshot" ] ] && lists stop == [ [ "repeat 0", "single 0" ] ] && lists left == [ [ "repeat 0", "single 0" ] ])
  , check "MPD's single reads as three settings, oneshot among them" ((Mpd.parseStatus [ "single: oneshot" ]).single == Mpd.SingleOnce && (Mpd.parseStatus [ "single: 1" ]).single == Mpd.SingleOn && (Mpd.parseStatus [ "single: 0" ]).single == Mpd.SingleOff)
  , let
      r = step ModeToggled (withDeck host)
      alone = step ModeToggled (bare { albumMode = true, barTab = TabKiss })
    in
      check "the mode switch asks the deck and waits; with no deck it turns, and the fade tab goes with it" (toDeck r == [ "kissaten 1" ] && not r.state.albumMode && not alone.state.albumMode && alone.state.barTab == TabVolume)
  , let
      st = (withDeck host) { deckLevel = Just { target: 20, sounding: 20, cutting: false } }
      at = Fader.positionOf 100 20
      r = run [ FaderGrabbed 0.0 600.0, FaderMoved 30.0 false, FaderMoved 60.0 false, FaderMoved 300.0 false, FaderLetGo ] st
      done = settle 10 r
      want = Fader.levelAt 100 (at + 0.5)
    in
      check "a drag of the fader moves the level by how far it went, sending the first level and then the last, not every one between" (toDeck r == [ "level " <> show (Fader.levelAt 100 (at + 0.05)) ] && toDeck done == [ "level " <> show (Fader.levelAt 100 (at + 0.05)), "level " <> show want ] && not done.state.volSending && done.state.volDraft == Just want && isNothing done.state.fader)
  , let
      st = (withDeck host) { deckLevel = Just { target: 20, sounding: 20, cutting: false } }
      r = settle 10 (run [ FaderGrabbed 450.0 600.0, FaderLetGo ] st)
    in
      check "a press on the fader, wherever it lands, changes nothing" (null (toDeck r) && isNothing r.state.volDraft)
  , let
      st = (withDeck host) { deckLevel = Just { target: 20, sounding: 20, cutting: false } }
      down = settle 10 (run [ FaderGrabbed 300.0 600.0, FaderMoved (-5000.0) false ] st)
      up = settle 10 (run [ FaderGrabbed 300.0 600.0, FaderMoved 5000.0 false ] st)
      ceiling = withCatalog st
      capped = settle 10 (run [ FaderGrabbed 300.0 600.0, FaderMoved 5000.0 false ] ceiling { caps = map (_ { maxVolume = 45 }) ceiling.caps })
    in
      check "the fader cannot reach silence, nor go past the ceiling" (toDeck down == [ "level " <> show (Fader.floorOf 100) ] && Fader.floorOf 100 == 10 && toDeck up == [ "level 100" ] && toDeck capped == [ "level 45" ])
  , let
      st = (withDeck host) { deckLevel = Just { target: 20, sounding: 20, cutting: false } }
      coarse = settle 10 (run [ FaderGrabbed 0.0 600.0, FaderMoved 60.0 false ] st)
      fine = settle 10 (run [ FaderGrabbed 0.0 600.0, FaderMoved 60.0 true ] st)
    in
      check "shift makes a drag a quarter as far" (coarse.state.volDraft == Just (Fader.levelAt 100 (Fader.positionOf 100 20 + 0.1)) && fine.state.volDraft == Just (Fader.levelAt 100 (Fader.positionOf 100 20 + 0.025)))
  , let
      st = (withDeck host) { deckLevel = Just { target: 20, sounding: 20, cutting: false } }
      key = settle 10 (step (FaderStepped 1) st)
      small = step (FaderWheeled 40.0) st
      notch = settle 10 (run [ FaderWheeled 40.0, FaderWheeled 70.0 ] st)
      flick = settle 10 (step (FaderWheeled (-350.0)) st)
    in
      check "a key or a notch steps the level; a trackpad's small scrolls add up to a step, and a long flick is a few steps, not dozens" (toDeck key == [ "level " <> show (Fader.stepped 100 1 20) ] && null (toDeck small) && small.state.wheelPx == 40.0 && toDeck notch == [ "level " <> show (Fader.stepped 100 1 20) ] && notch.state.wheelPx == 10.0 && flick.state.volDraft == Just (Fader.stepped 100 (-1) (Fader.stepped 100 (-1) (Fader.stepped 100 (-1) 20))) && flick.state.wheelPx == -50.0)
  , check "the fader's travel is decibels: a room that sits at 20 under a ceiling of 45 is two thirds along, and the marks are evenly spaced" (Fader.positionOf 45 20 > 0.6 && Fader.positionOf 45 20 < 0.7 && Fader.levelAt 45 (Fader.positionOf 45 20) == 20 && Fader.levelAt 100 1.0 == 100 && Fader.levelAt 100 0.0 == 10 && map _.at (take 3 Fader.marks) == [ 1.0, 0.9, 0.8 ])
  , let
      st = (withDeck host) { deckLevel = Just { target: 60, sounding: 60, cutting: false } }
      mute = settle 10 (step MuteToggled st)
      heard = step (Deck [ "level", "0", "0", "0" ]) mute.state
      back = settle 10 (step MuteToggled heard.state)
    in
      check "mute goes to silence and remembers; unmute comes back to where it was" (toDeck mute == [ "level 0" ] && mute.state.volBeforeMute == Just 60 && isNothing heard.state.volDraft && toDeck back == [ "level 60" ] && isNothing back.state.volBeforeMute)
  , let
      st = (withDeck host) { deckLevel = Just { target: 0, sounding: 0, cutting: false } }
      back = settle 10 (step MuteToggled st)
    in
      check "a player found silent with nothing remembered comes back audible" (toDeck back == [ "level 20" ])
  , let
      st = bare { status = bare.status { volume = Just 20 } }
      r = settle 10 (step (FaderStepped 1) st)
    in
      check "a host with no deck sets MPD's own level" (sent r == [ "setvol " <> show (Fader.stepped 100 1 20) ] && null (toDeck r))
  , let
      st = (withDeck host) { deckLevel = Just { target: 0, sounding: 0, cutting: false } }
      up = settle 10 (step (FaderStepped 1) st)
      down = step (FaderStepped (-1)) st
    in
      check "from silence a step up is the fader's floor, and a step down is nothing" (toDeck up == [ "level 10" ] && not down.changed)
  , let
      r = step (SeekCommitted "42.5") (withDeck (playing { seekDraft = Just 40.0 }))
    in
      check "a seek shows where it went at once and is a cut" (r.state.status.elapsed == 42.5 && isNothing r.state.seekDraft && toDeck r == [ "cut 1", "seekcur 42.5" ])
  , let
      down = step (HoldBegan 1) (withDeck playing)
      r = run [ HoldEnded, SkipPressed 1 ] down.state
    in
      check "a short press of next skips" (waits down == [ 380 ] && toDeck r == [ "cut 1", "next" ])
  , let
      down = step (HoldBegan 1) (withDeck playing)
      one = step (ScrubDue 1) down.state
      two = step (ScrubDue 1) one.state
      up = run [ HoldEnded, SkipPressed 1 ] two.state
    in
      check "a held press scrubs in silence, lands where it stopped, and the click after it skips nothing" (toDeck one == [ "hold", "cut 1", "seekcur 14.0" ] && toDeck two == [ "cut 1", "seekcur 18.0" ] && toDeck up == [ "cut 1", "seekcur 18.0", "release" ] && not up.state.swallow && isNothing up.state.hold)
  , let
      down = step (HoldBegan 1) (withDeck playing)
      stale = step (ScrubDue 7) down.state
      r = settle 400 down
    in
      check "a scrub belongs to its own press, and one never released ends by itself at the end of the track" (not stale.changed && isNothing r.state.hold && r.state.status.elapsed == 199.0 && head (filter (_ == "release") (toDeck r)) == Just "release")
  , let
      st = queued 5 onQueue
      r = step (RowDropped 0 3) st
    in
      check "a dropped row is shown where it landed at once, and MPD is told by position" (files r.state == [ "b.flac", "c.flac", "d.flac", "a.flac", "e.flac" ] && sent r == [ "move 0 3" ] && isNothing r.state.drag)
  , let
      st = (queued 5 onQueue) { rowPicks = [ 0, 1 ], rowAnchor = Just 0 }
      r = step (RowDropped 0 4) st
    in
      check "a ticked row dropped takes the other ticked rows with it, as one command list, and they stay ticked" (files r.state == [ "c.flac", "d.flac", "e.flac", "a.flac", "b.flac" ] && length (lists r) == 1 && null (sent r) && r.state.rowPicks == [ 3, 4 ])
  , let
      st = (queued 5 onQueue) { rowPicks = [ 3 ], rowAnchor = Just 3 }
      r = step (RowDropped 0 2) st
      same = step (RowDropped 2 2) st
    in
      check "a single row moved clears the ticks, which were of places; a row put back where it was changes nothing else" (null r.state.rowPicks && same.state.rowPicks == [ 3 ] && null (sent same))
  , let
      st = (queued 5 onQueue) { rowPicks = [ 1, 3 ], status = onQueue.status { state = Playing, song = Just 1, queueLength = 5 }, locked = true }
      r = step TickedRemoved (withDeck st)
    in
      check "with the lock on, removing the ticked rows leaves the one that is playing" (files r.state == [ "a.flac", "b.flac", "c.flac", "e.flac" ] && lists r == [ [ "deleteid 13" ] ] && null (toDeck r) && null r.state.rowPicks)
  , let
      st = (queued 3 onQueue) { pane = PaneEdit "Late", plSongs = (queued 4 onQueue).queue, rowPicks = [ 0, 2 ] }
      r = step TickedRemoved st
    in
      check "in an open playlist the ticked rows go by position, last first, and the queue is left alone" (map _.file r.state.plSongs == [ "b.flac", "d.flac" ] && lists r == [ [ "playlistdelete \"Late\" 2", "playlistdelete \"Late\" 0" ] ] && length r.state.queue == 3)
  , let
      st = queued 3 onQueue
      up = step (RowStepped 0 (-1)) st
      down = step (RowStepped 0 1) st
    in
      check "an arrow key steps a row one place, and does nothing off the end" (not up.changed && null (sent up) && sent down == [ "move 0 1" ])
  , let
      a = step (RowTicked 1 false) (queued 5 onQueue)
      b = step (RowTicked 3 true) a.state
      c = step AllTicked b.state
    in
      check "a click ticks a row, a shift click ticks through to it, and all is all" (a.state.rowPicks == [ 1 ] && b.state.rowPicks == [ 1, 2, 3 ] && length c.state.rowPicks == 5)
  , let
      r = step LockToggled host
    in
      check "the lock turns, and the browser is asked to keep it" (r.state.locked && handed r == [ "lock on" ])
  , let
      r = step DeckDown (withDeck host { deckLevel = Just { target: 5, sounding: 5, cutting: false } })
      again = settle 1 r
    in
      check "a deck that has gone is forgotten, and tried again after two seconds" (isNothing r.state.deck && isNothing r.state.deckLevel && waits r == [ 2000 ] && handed again == [ "connect deck" ])
  -- ---- the library (Browsing) ----
  , let
      r = play noStore [ ColumnsWanted ] lib0
    in
      check "with nothing in the store, the column the next click lands in is asked first and the list last" (map (take 1 <<< words) r.lib == [ [ "list" ], [ "list" ], [ "search" ] ] && has "albumartist" (take 1 r.lib) && r.state.browser.artist.pending && r.state.browser.album.pending)
  , let
      r = play warm [ ColumnsWanted ] lib0
    in
      check "a whole-library column the store holds is shown from it and MPD is not asked" (r.lib == [ "search any \"\" window 0:200" ] && length r.state.browser.artist.values == 3 && not r.state.browser.artist.pending && r.state.browser.tracks.total == 5000 && r.state.browser.tracks.counted)
  , let
      r = play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded
    in
      check "a click on an artist asks for the list first and then the albums, and leaves the artist column alone" (map (take 1 <<< words) r.lib == [ [ "count" ], [ "find" ], [ "list" ] ] && has "Miles Davis" r.lib && r.state.browser.artist.selected == [ "Miles Davis" ] && not r.state.browser.artist.pending && r.state.browser.album.pending && has "list 0.0" r.placed)
  , let
      same = play warm [ ValueChosen AxArtist "Miles Davis" false false ] (play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded).state
    in
      check "the same value clicked again asks for nothing" (null same.lib)
  , let
      a = play warm [ ValueChosen AxArtist "Bill Evans" false false, ValueChosen AxArtist "Nina Simone" true false ] loaded
      b = play warm [ ValueChosen AxArtist "Bill Evans" false false, ValueChosen AxArtist "Nina Simone" false true ] loaded
      plain = play warm [ ValueChosen AxArtist "Bill Evans" false false, ValueChosen AxArtist "Nina Simone" true false ] loaded { browser = loaded.browser { regex = false } }
    in
      check "shift takes the run and the modifier adds one, and a player with no regular expressions gets plain clicks" (length a.state.browser.artist.selected == 3 && b.state.browser.artist.selected == [ "Bill Evans", "Nina Simone" ] && plain.state.browser.artist.selected == [ "Nina Simone" ])
  , let
      r = play artistOnly [ ColumnCleared AxArtist ] chosen
      kept = play artistOnly [ albumsReply r.state [ "Blue Train", "Kind of Blue" ] ] r.state
    in
      check "an artist put back to All keeps the album chosen, and the list waits for the album column to say it still holds it" (null r.state.browser.artist.selected && r.state.browser.album.selected == [ "Kind of Blue" ] && r.state.tracksDue && not (has "find" r.lib) && not (has "search" r.lib) && kept.state.browser.album.selected == [ "Kind of Blue" ] && has "Kind of Blue" (filter (contains (Pattern "find")) kept.lib) && not kept.state.tracksDue)
  , let
      r = play artistOnly [ ColumnCleared AxArtist ] chosen
      gone = play artistOnly [ albumsReply r.state [ "Blue Train", "Pastel Blues" ] ] r.state
    in
      check "a chosen album the new list no longer holds is dropped, the column goes to its top, and the list is of what is left" (null gone.state.browser.album.selected && has "album 0.0" gone.placed && has "search any" gone.lib && not (has "Kind of Blue" gone.lib))
  , let
      r = play warm [ ColumnCleared AxArtist ] chosen
    in
      check "when the store holds the album column, putting the artist back to All waits for nothing" (r.state.browser.album.selected == [ "Kind of Blue" ] && not r.state.tracksDue && has "Kind of Blue" (filter (contains (Pattern "find")) r.lib) && not (has "list" (map (joinWith "" <<< take 1 <<< words) r.lib)))
  , let
      a = play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded
      stale = step (Answered (RTagValues AxAlbum ((columnOf AxAlbum a.state.browser).gen - 1)) [ "Album: Wrong" ]) a.state
    in
      check "a column's reply from before the last click is thrown away" (not stale.changed)
  , let
      busyLib = loaded { lib = Just { serial: 1, ready: true, asked: [ RFire ], queued: [] } }
      r = play warm [ ValueChosen AxArtist "Miles Davis" false false ] busyLib
      idle = play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded
    in
      check "a click while the library connection is working reopens it once; an idle one is left alone" (r.reopened == 1 && idle.reopened == 0)
  , let
      typed = step (QueryTyped "mi") loaded
      early = play warm [ QueryPaused 0 ] typed.state
      due = play warm [ QueryPaused typed.state.queryTick ] typed.state
    in
      check "a search is applied when typing pauses, and only by the pause after the last keystroke" (waits typed == [ 250 ] && null early.lib && due.state.browser.query == Just "mi" && has "mi" due.lib)
  , let
      one = play warm [ QueryTyped "m", QueryPaused 1 ] loaded
      enter = play warm [ QueryTyped "m", QueryEntered ] loaded
      cleared = play warm [ QueryCleared ] enter.state
    in
      check "one letter is not a search until Enter, and clearing the box asks again without it" (isNothing one.state.browser.query && null one.lib && enter.state.browser.query == Just "m" && isNothing cleared.state.browser.query && cleared.state.query == "" && not (null cleared.lib))
  , let
      r = play warm [ QueryTyped "blue", QueryEntered ] (loaded { mode = Folders })
    in
      check "a search typed in the folder view moves to the tag browser" (r.state.mode == Tags)
  , let
      r = play warm [ LibraryReset ] (chosen { query = "x", catalogDown = true })
    in
      check "reset empties the search and every column, and asks the catalog again" (r.state.query == "" && null r.state.browser.artist.selected && null r.state.browser.album.selected && not r.state.catalogDown && has "search any" r.lib)
  , let
      st = loaded { browser = loaded.browser { tracks = loaded.browser.tracks { vp = { top: 0.0, height: 600.0 } } } }
      far = play warm [ TracksSeen (44.0 * 3000.0) 600.0 ] st
      near = play warm [ TracksSeen 10.0 600.0 ] st
    in
      check "a scroll into the middle of the list asks for the pages there, and a scroll within a row asks for nothing" (has "window 3000:3200" far.lib && not (has "window 200:400" far.lib) && null near.lib && near.state.browser.tracks.vp.top == 0.0)
  , let
      a = play warm [ ValueChosen AxArtist "Miles Davis" false false ] loaded
      gen = a.state.browser.tracks.gen
      counted = play warm [ Answered (RTrackCount gen) [ "songs: 500" ] ] a.state
      short = play warm [ Answered (RTracks { gen, from: 0, want: 200 }) (song 1 "a.flac") ] counted.state
      old = step (Answered (RTracks { gen: gen - 1, from: 0, want: 200 }) (song 1 "a.flac")) counted.state
    in
      check "a page shorter than asked says where the list ends; a page for a list since replaced is dropped" (counted.state.browser.tracks.total == 500 && short.state.browser.tracks.total == 1 && length short.state.browser.tracks.held == 1 && not old.changed)
  , let
      r = play warm [ ColumnsWanted ] (withCatalog lib0)
    in
      check "on a host with a catalog the list is asked of it, and MPD is asked for no tracks" (map _.from r.catalog == [ 0 ] && null r.lib && r.state.fromCatalog)
  , let
      a = play warm [ ColumnsWanted ] (withCatalog lib0)
      w = { gen: a.state.browser.tracks.gen, from: 0, want: 200 }
      got = play warm [ CatalogSaid w (Just (page 1234)) ] a.state
      once = play warm [ CatalogSaid w Nothing ] a.state
      twice = play warm [ CatalogSaid (w { gen = once.state.browser.tracks.gen }) Nothing ] once.state
    in
      check "a catalog page gives the list its size; one silence is asked again; two running go back to MPD's list" (got.state.browser.tracks.total == 1234 && map _.from once.catalog == [ 0 ] && not once.state.catalogDown && twice.state.catalogDown && not twice.state.fromCatalog && has "search any" twice.lib)
  , let
      r = play warm [ SortedBy "year", SortedBy "year" ] (withCatalog loaded)
      third = play warm [ SortedBy "year" ] r.state
    in
      check "a heading sorts, then turns round, then goes back to the library's order" (map _.desc r.state.trackSort == Just true && isNothing third.state.trackSort)
  , let
      a = play warm [ ColumnToggled AxAlbum ] chosen
    in
      check "a column taken out of the chain takes its selection with it and narrows nothing" (null a.state.browser.album.selected && a.state.browser.artist.selected == [ "Miles Davis" ] && not (has "Kind of Blue" a.lib))
  , let
      r = step (ColumnSeen AxArtist 5.0 800.0) loaded
      row = step (ColumnSeen AxArtist 40.0 800.0) loaded
    in
      check "a column scrolled within one row draws nothing again; past a row it does" (not r.changed && row.changed)
  , let
      r = play warm [ ListsMeasured [ { axis: AxArtist, top: 0.0, height: 300.0 } ] (Just { top: 0.0, height: 500.0, width: 2000.0 }) ] loaded
    in
      check "a measured list takes its real height, and a wide one becomes a table" (r.state.browser.artist.vp.height == 300.0 && r.state.browser.tracks.vp.height == 500.0 && r.state.browser.wide)
  , let
      a = play warm [ TrackChosen 3 false false, TrackChosen 6 true false ] loaded
      all = play warm [ AllTracksPicked ] loaded
      none = play warm [ TracksUnpicked ] all.state
    in
      check "tracks are picked by row: one, a run with shift, all, none" (a.state.browser.tracks.anchor == Just 3 && all.state.browser.tracks.anchor == Just 0 && isNothing none.state.browser.tracks.anchor)
  , let
      r = play noStore [ ColumnsWanted, Answered (RTagValues AxArtist 1) [ "AlbumArtistSort: Davis, Miles", "AlbumArtist: Miles Davis" ] ] lib0
    in
      check "a whole-library column that came from MPD is put in the store" (r.stored == [ "artist" ] && map _.display r.state.browser.artist.values == [ "Miles Davis" ])
  , let
      r = play warm [ LibraryDropped ] (play noStore [ ColumnsWanted ] lib0).state
    in
      check "when the library connection goes, nothing is waited for" (not r.state.browser.artist.pending && not r.state.browser.album.pending && null r.state.browser.tracks.out)
  -- ---- sending the library's tracks (Sending) ----
  , let
      add = did [ SendPressed false ] twoHeld
      playIt = did [ SendPressed true ] (withDeck twoHeld)
    in
      check "with nothing picked, Add is one findadd of the filter and Play is one cut of three lines" (length add.cmd == 1 && has "findadd" add.cmd && has "Miles Davis" add.cmd && take 2 playIt.deck == [ "cut 3", "clear" ] && isJust add.state.libNote)
  , let
      r = did [ SendPressed false ] loaded
    in
      check "with nothing picked and nothing narrowing, the buttons do nothing: that is the whole library" (null r.cmd && null r.lists && null r.lib)
  , let
      r = did [ TrackChosen 1 false false, SendPressed false ] twoHeld
    in
      check "a picked row the page holds goes by its file" (r.lists == [ [ "add \"blue-in-green.flac\"" ] ] && null r.cmd)
  , let
      r = did [ SendPressed false ] (twoHeld { dest = ToPlaylist "Late" })
    in
      check "a whole filter to a playlist is one searchaddpl" (length r.cmd == 1 && has "searchaddpl \"Late\"" r.cmd)
  , let
      asked = did [ SendPressed false ] (twoHeld { albumMode = true })
      again = did [ SendPressed false ] asked.state
      gen = asked.state.browser.tracks.gen
      back = did [ Answered (RAlbum { play: false, dest: ToQueue, gen, albums: true }) (song 1 "so-what.flac" <> song 2 "blue-in-green.flac") ] asked.state
    in
      check "in Kissaten mode the tracks are fetched first and the buttons held; they are then sent in album order and it says so" (has "find" asked.lib && asked.state.albumBusy && null asked.cmd && null again.lib && not back.state.albumBusy && length (join back.lists) + length back.cmd == 2 && map (contains (Pattern "in playing order")) back.state.libNote == Just true)
  , let
      asked = did [ SendPressed false ] (twoHeld { albumMode = true })
      late = did [ Answered (RAlbum { play: false, dest: ToQueue, gen: asked.state.browser.tracks.gen - 1, albums: true }) (song 1 "so-what.flac") ] asked.state
      failed = did [ FetchFailed ] asked.state
    in
      check "tracks that come back for a list since replaced are not added, and a fetch that fails lets go of the buttons" (null late.cmd && null late.lists && not late.state.albumBusy && not failed.state.albumBusy && isJust failed.state.libNote)
  , let
      asked = did [ SendPressed false ] fromCatalog
      w = { play: false, dest: ToQueue, gen: asked.state.browser.tracks.gen, albums: false }
      back = did [ CatalogTracks w (Just [ pageOf [ "a.flac", "b.flac" ] ]) ] asked.state
      silent = did [ CatalogTracks w Nothing ] asked.state
    in
      check "the catalog's list is sent by file, in its order, once the catalog has given the tracks; its silence adds nothing" (asked.runs == 1 && null asked.cmd && asked.state.albumBusy && back.lists == [ [ "add \"a.flac\"", "add \"b.flac\"" ] ] && null silent.lists && not silent.state.albumBusy)
  , let
      big = fromCatalog { browser = fromCatalog.browser { tracks = fromCatalog.browser.tracks { total = 5000 } }, albumMode = true }
      r = did [ SendPressed false ] big
      plain = did [ SendPressed false ] (big { albumMode = false })
    in
      check "more than the limit is refused in Kissaten mode with the reason, and otherwise goes to MPD as the filter" (r.runs == 0 && null r.cmd && map (contains (Pattern "at most 4000")) r.state.libNote == Just true && has "findadd" plain.cmd)
  , let
      asked = did [ TrackChosen 0 false false, SendPressed true ] (withCatalog twoHeld { albumMode = true })
      back = did [ ReleasesSaid { dest: ToQueue, play: true } (Mpd.parseSongs (song 1 "so-what.flac")) Canon.Silent ] asked.state
    in
      check "on a host with a catalog, Kissaten mode asks which releases the tracks are, and goes by tags if it is not told" (asked.releases == 1 && asked.state.albumBusy && not back.state.albumBusy && map (contains (Pattern "did not answer")) back.state.libNote == Just true && length back.lists == 1)
  , let
      three = Mpd.parseSongs (song 1 "so-what.flac" <> song 2 "so-what-live.flac" <> song 3 "blue-in-green.flac")
      from = (withCatalog twoHeld { albumMode = true }) { albumBusy = true }
      some = did [ ReleasesSaid { dest: ToQueue, play: false } three (Canon.Known [] { misheard: [ "so-what-live.flac" ], lengthOnly: [] } [] [] []) ] from
      every = did [ ReleasesSaid { dest: ToQueue, play: false } three (Canon.Known [] { misheard: [ "blue-in-green.flac", "so-what-live.flac", "so-what.flac" ], lengthOnly: [] } [] [] []) ] from
      none = did [ ReleasesSaid { dest: ToQueue, play: false } three (Canon.Known [] { misheard: [], lengthOnly: [] } [] [] []) ] from
      adds r = Array.sort (Array.concat r.lists)
    in
      check "Kissaten mode leaves out the files the catalog doubts are the recordings their tags say, and says how many"
        ( adds some == [ "add \"blue-in-green.flac\"", "add \"so-what.flac\"" ]
            && map (contains (Pattern "1 file was left out: by its sound it is not the recording its tags say.")) some.state.libNote == Just true
            && null every.lists && null every.cmd
            && map (contains (Pattern "Nothing was added: by their sound none of these 3 files is the recording its tags say.")) every.state.libNote == Just true
            && Array.length (adds none) == 3
            && map (contains (Pattern "left out: the catalog")) none.state.libNote == Just false
        )
  , let
      filed file disc track = { file, ids: { audio: file, group: Just "abbey", release: Just ("r" <> show disc), recording: Nothing, disc: Just disc, track: Just track } }
      songs = Mpd.parseSongs (song 1 "cd/1.flac" <> song 2 "cd/2.flac" <> song 3 "box/take-5.flac" <> song 4 "box/demo.flac")
      rows = Array.sortWith _.file [ filed "cd/1.flac" 1 1, filed "cd/2.flac" 1 2, filed "box/take-5.flac" 2 1, filed "box/demo.flac" 2 2 ]
      from = (withCatalog twoHeld { albumMode = true }) { albumBusy = true }
      album = did [ ReleasesSaid { dest: ToQueue, play: false } songs (Canon.Known rows { misheard: [], lengthOnly: [] } [ "box/demo.flac", "box/take-5.flac" ] [] []) ] from
      takes = did [ ReleasesSaid { dest: ToQueue, play: false } (Mpd.parseSongs (song 3 "box/take-5.flac" <> song 4 "box/demo.flac")) (Canon.Known rows { misheard: [], lengthOnly: [] } [ "box/demo.flac", "box/take-5.flac" ] [] []) ] from
      adds r = Array.sort (Array.concat r.lists)
    in
      check "Kissaten mode plays an album as it first came out, and keeps a box's takes only when nothing else of the album was asked for"
        ( adds album == [ "add \"cd/1.flac\"", "add \"cd/2.flac\"" ]
            && map (contains (Pattern "2 tracks were left out as not on the album when it first came out.")) album.state.libNote == Just true
            && Array.length (adds takes) == 2
            && map (contains (Pattern "left out as not on the album")) takes.state.libNote == Just false
        )
  , check "the catalog's list of doubted files is read a path a line, sorted, and looked up in"
      ( Canon.parseDoubted "b/two.flac\na\\tb/one.flac\n\nc\tx\n" == [ "a\tb/one.flac", "b/two.flac" ]
          && Canon.parseDoubted "" == []
          && Canon.isDoubted [ "a.flac", "c.flac", "e.flac" ] "c.flac"
          && Canon.isDoubted [ "a.flac", "c.flac", "e.flac" ] "e.flac"
          && not (Canon.isDoubted [ "a.flac", "c.flac", "e.flac" ] "d.flac")
          && not (Canon.isDoubted [] "a.flac")
      )
  , check "a smart playlist asks for no file the catalog doubts, whatever else the rule says"
      ( Array.elem "sure\t1" (split (Pattern "\n") (Rule.body Rule.blank 50))
          && Array.elem "sure\t1" (split (Pattern "\n") (Rule.body (Rule.blank { who = "Metallica", once = true }) 50))
      )
  -- ---- the saved playlists (Saved) ----
  , let
      st = shelved { status = shelved.status { queueLength = 3 }, plName = " New " }
      r = did [ QueueSaved ] st
      empty = did [ QueueSaved ] (st { status = st.status { queueLength = 0 } })
      slash = did [ QueueSaved ] (st { plName = "a/b" })
    in
      check "a new name saves the queue at once; an empty queue or a name with a slash saves nothing and says why" (r.cmd == [ "save \"New\"" ] && r.state.plName == "" && null empty.cmd && isJust empty.state.plNote && null slash.cmd && isJust slash.state.plNote)
  , let
      st = shelved { status = shelved.status { queueLength = 3 }, plName = "Late" }
      first = did [ QueueSaved ] st
      second' = did [ QueueSaved ] first.state
      lapsed = did [ ArmDue first.state.plTick, QueueSaved ] first.state
      typed = did [ SaveNameTyped "Late", QueueSaved ] first.state
    in
      check "a name already saved takes a second press to replace, and the first lapses or is undone by typing" (null first.cmd && isJust first.state.plArmed && second'.cmd == [ "save \"Late\" replace" ] && null lapsed.cmd && null typed.cmd)
  , let
      first = did [ PlaylistDeleted "Late" ] (shelved { pane = PaneEdit "Late" })
      second' = did [ PlaylistDeleted "Late" ] first.state
    in
      check "a playlist is deleted on the second press, with its colour and rule, and its pane closes" (null first.cmd && take 1 second'.cmd == [ "rm \"Late\"" ] && length (filter (contains (Pattern "sticker delete playlist \"Late\"")) second'.cmd) == 2 && second'.state.pane == PaneSaved && null second'.state.hues)
  , let
      r = did [ RenameTyped "Later", PlaylistRenamed ] (shelved { pane = PaneEdit "Late" })
      taken = did [ RenameTyped "Early", PlaylistRenamed ] (shelved { pane = PaneEdit "Late" })
    in
      check "a renamed playlist takes its colour with it, and a name already saved is refused" (take 1 r.cmd == [ "rename \"Late\" \"Later\"" ] && has "sticker set playlist \"Later\" nixtune.color \"200\"" r.cmd && r.state.pane == PaneEdit "Later" && null taken.cmd && isJust taken.state.plNote)
  , let
      st = onQueue { pane = PaneEdit "Late" }
      one = did [ PlaylistsWanted ] st
      two = did [ PlaylistsWanted ] one.state
      done = did [ Answered RSaved [ "playlist: Late" ], Answered (RPlaylistSongs "Late") (song 1 "a.flac") ] two.state
    in
      check "the saved list and the open playlist are read one pair at a time, and a change during a read is read again after it" (one.cmd == [ "listplaylists", "listplaylistinfo \"Late\"" ] && null two.cmd && two.state.plAsk.again && null done.state.plSongs && has "listplaylistinfo \"Late\"" done.cmd && done.state.plAsk.out)
  , let
      st = (did [ Answered (RPlaylistSongs "Late") (song 1 "a.flac" <> song 2 "b.flac" <> song 3 "c.flac") ] (onQueue { pane = PaneEdit "Late", plAsk = { out: true, again: false }, rowPicks = [ 2 ] })).state
      r = did [ PlaylistRowRemoved 1 ] (st { plAsk = { out: true, again: false }, rowPicks = [ 2 ] })
    in
      check "a row removed from an open playlist leaves at once by its position, and a read that was out is not shown" (map _.file r.state.plSongs == [ "a.flac", "c.flac" ] && r.cmd == [ "playlistdelete \"Late\" 1" ] && null r.state.rowPicks && r.state.plAsk.again)
  , let
      r = did [ PaneSet (PaneEdit "Early") ] (shelved { pane = PaneEdit "Late", plSongs = Mpd.parseSongs (song 1 "a.flac"), rowPicks = [ 0 ], plAsk = { out: false, again: false } })
    in
      check "opening a playlist starts its rows empty and its rename field at its name" (null r.state.plSongs && r.state.plRename == "Early" && null r.state.rowPicks && has "listplaylistinfo \"Early\"" r.cmd)
  , let
      host' = did [ Answered RHues [ "playlist: Late", "sticker: nixtune.color=200" ] ] (shelved { hues = [] })
      guest = did [ Answered RHues [] ] (shelved { role = Guest })
      rolled = did [ HuesRolled [ { name: "Early", tries: [ 190, 210, 20 ] } ] ] host'.state
    in
      check "the host gives a colour to a playlist that has none, the one of its tries furthest from those taken; a guest gives none" (host'.rolled == [ "Early" ] && null guest.rolled && rolled.cmd == [ "sticker set playlist \"Early\" nixtune.color 20" ])
  , let
      ready = shelved { cmd = Just { serial: 1, ready: true, asked: [], queued: [] } }
      r = did [ Told [ "changed: sticker" ] ] ready
      down = did [ Told [ "changed: sticker" ] ] (shelved { members = [ Tuple "a.flac" [ "Late" ] ] })
    in
      check "which files are in which playlist is asked as one command list, and with no connection nothing is claimed" (r.batches == [ [ "listplaylist \"Early\"", "listplaylist \"Late\"" ] ] && null down.batches && null down.state.members)
  , let
      r = did [ Answered (RFiles [ "Early", "Late" ]) [ "file: b.flac", "list_OK", "file: a.flac", "file: b.flac", "list_OK" ] ] shelved
    in
      check "the files of the playlists are kept in order of file, each with the playlists it is in" (r.state.members == [ Tuple "a.flac" [ "Late" ], Tuple "b.flac" [ "Early", "Late" ] ])
  , let
      r = did [ PlaylistPlayed "Late" ] (withDeck shelved { pane = PaneSaved })
    in
      check "playing a playlist is one cut and goes back to the queue" (r.deck == [ "cut 3", "clear", "load \"Late\"", "play" ] && r.state.pane == PaneQueue)
  -- ---- the smart playlist builder (Builder) ----
  , let
      typed = step (RuleSet "who" "miles") (withCatalog shelved)
      early = did [ RulePaused 0 ] typed.state
      due = did [ RulePaused typed.state.smartTick ] typed.state
      none = did [ RulePaused typed.state.smartTick ] (typed.state { caps = Nothing })
    in
      check "a change to the rule is run when the changes pause, by the pause after the last; a player with no catalog says so" (waits typed == [ 320 ] && typed.state.smart.who == "miles" && null early.rules && map isPreview due.rules == [ true ] && due.state.smartBusy && null none.rules && isJust none.state.smartNote)
  , let
      a = did [ RuleSet "who" "miles", RuleRun ] (withCatalog shelved)
      tick = a.state.smartTick
      b = did [ RuleSet "who" "miles d", RuleRun ] a.state
      old = did [ RuleSaid (ForPreview tick) (Just (pageOf [ "old.flac" ])) ] b.state
      new = did [ RuleSaid (ForPreview b.state.smartTick) (Just (pageOf [ "new.flac" ])) ] old.state
    in
      check "an answer to a rule since changed is dropped, and the builder is busy until the last answer is in" (isNothing old.state.smartHits && old.state.smartBusy && map _.total new.state.smartHits == Just 1 && not new.state.smartBusy)
  , let
      r = did [ KeyPressed "8A", ShapeLaid "relative" ] (withCatalog shelved)
      off = did [ KeysCleared ] r.state
    in
      check "a key pressed on the wheel is the key a pattern is laid around" (r.state.smartAnchor == Just "8A" && r.state.smart.keys == "8A; 8B" && off.state.smart.keys == "" && isNothing off.state.smartAnchor)
  , let
      asked = did [ RuleNamed "Blue", RuleSaved ] (withCatalog shelved)
      saved = did [ RuleSaid (ForSave false "Blue" "the rule") (Just (pageOf [ "a.flac", "b.flac" ])) ] asked.state
      empty = did [ RuleSaid (ForSave false "Blue" "the rule") (Just (pageOf [])) ] asked.state
    in
      check "a rule saved under a new name is written as one command list, and the rule is kept on the playlist" (length asked.rules == 1 && saved.lists == [ [ "playlistadd \"Blue\" \"a.flac\"", "playlistadd \"Blue\" \"b.flac\"" ] ] && has "nixtune.rule" saved.cmd && null empty.lists && isJust empty.state.smartNote)
  , let
      first = did [ RuleNamed "Late", RuleSaved ] (withCatalog shelved)
      second' = did [ RuleSaved ] first.state
      over = did [ RuleSaid (ForSave true "Late" "r") (Just (pageOf [ "a.flac" ])) ] second'.state
    in
      check "a rule saved over a playlist takes a second press, and then clears it first" (null first.rules && length second'.rules == 1 && map (take 1) over.lists == [ [ "playlistclear \"Late\"" ] ])
  , let
      r = did [ RuleSaid (ForQueue true) (Just (pageOf [ "a.flac" ])) ] (withDeck (withCatalog shelved) { smartAsks = 1, smartBusy = true })
      silent = did [ RuleSaid (ForQueue true) Nothing ] (withCatalog shelved { smartAsks = 1, smartBusy = true })
    in
      check "what a rule finds is played as one cut, and a silent catalog plays nothing and says so" (r.deck == [ "cut 3", "clear", "add \"a.flac\"", "play" ] && null silent.deck && null silent.lists && silent.state.smartNote == Just "The catalog did not answer.")
  , let
      r = did [ RuleSet "like" "a.flac" ] (withCatalog shelved)
    in
      check "a rule for what mixes with a file opens the builder and runs at once" (r.state.pane == PaneSmart && r.state.smart.like == "a.flac" && map isPreview r.rules == [ true ] && null (waits (step (RuleSet "like" "a.flac") (withCatalog shelved))))
  -- ---- notices ----
  , let
      a = step (Faulted "one") host
      b = step (Faulted "two") a.state
      old = step (NoticeDue a.state.errorTick) b.state
      due = step (NoticeDue b.state.errorTick) b.state
      stood = step (Standing "not answering") host
      away = step NoticeDismissed stood.state
    in
      check "a notice goes after nine seconds unless a later one replaced it; a standing one has no timer; a press takes either away" (waits a == [ 9000 ] && old.state.error == Just "two" && isNothing due.state.error && null (waits stood) && stood.state.error == Just "not answering" && isNothing away.state.error)
  -- ---- connections and views (Links) ----
  , let
      r = step (Greeted Cmd true) (onQueue { error = Just "The player is not answering. Still trying." })
      lib = step (Greeted Cmd true) (host { view = Library })
    in
      check "a command connection that greets reads what every view needs and what the open view shows, and the notice goes" (isNothing r.state.error && take 4 (sent r) == [ "status", "currentsong", "stats", "find \"(title =~ '^$')\" window 0:1" ] && has "playlistinfo" (sent r) && has "listplaylists" (sent r) && not (has "playlistinfo" (sent lib)) && has "listplaylists" (sent lib))
  , let
      back = play warm [ Greeted Lib true ] lib0
      cancel = play warm [ Greeted Lib false ] lib0
      elsewhere = play warm [ Greeted Lib true ] (lib0 { view = Queue })
    in
      check "a library connection that came back with nothing waiting asks for the columns again; one opened to cancel does not" (not (null back.lib) && null cancel.lib && null elsewhere.lib)
  , let
      r = step (Greeted Idle true) host
      decked = step (Greeted Idle true) (withCatalog host) { caps = map (_ { volumePath = Just "/volume" }) (withCatalog host).caps }
    in
      check "the idle connection is told what to watch, and the mixer only on a host with no deck" (map (contains (Pattern "mixer")) (idleSent r) == [ true ] && map (contains (Pattern "mixer")) (idleSent decked) == [ false ])
  , let
      r = step (Dropped Cmd) (onQueue { statusAsk = { out: true, again: true }, plAsk = { out: true, again: false } })
      still = step (LinkChecked Cmd) r.state
      back = step (LinkChecked Cmd) (r.state { cmd = linked [] })
      again = step (Reconnect Cmd) r.state
    in
      check "a connection that goes is opened again after a second and a half, and the page says so only if it is still down after eight" (not r.state.statusAsk.out && not r.state.plAsk.out && waits r == [ 8000, 1500 ] && isNothing r.state.error && isJust still.state.error && isNothing back.state.error && handed again == [ "connect cmd" ])
  , let
      r = step (Dropped Lib) ((play noStore [ ColumnsWanted ] lib0).state { albumBusy = true })
    in
      check "when the library connection goes nothing waits on it, and a fetch for the buttons is let go" (not r.state.browser.artist.pending && not r.state.albumBusy)
  , let
      quiet = step KeptAlive (host { cmd = linked [], lib = linked [ RFire ] })
    in
      check "a connection with nothing outstanding is pinged, and one that is waiting on a reply is not" (sent quiet == [ "ping" ] && length (filter isSendLib quiet.commands) == 0)
  , let
      r = step (ViewOpened Queue) (host { knownFor = "x" })
      guest = step (ViewOpened Queue) (host { role = Guest })
      lib = play warm [ ViewOpened Library ] (lib0 { view = Queue, catalogDown = true })
    in
      check "the Queue view reads the queue when it opens, a host's reads the playlists too, and the Library asks the catalog again" (r.state.view == Queue && has "playlistinfo" (sent r) && has "listplaylists" (sent r) && r.state.knownFor == "" && not (has "listplaylists" (sent guest)) && not lib.state.catalogDown && has "listplaylists" lib.cmd)
  , let
      r = step Resized (onQueue { farPx = 48.0 })
    in
      check "a window that changes size has every list measured again, and a far row's height taken again" (handed r == [ "lists", "near" ] && r.state.farPx == 0.0)
  , let
      r = step (FolderOpened "Jazz") lib0
      back = play warm [ ModeSet Tags ] r.state
    in
      check "a folder opened is listed on the library connection, and going back to tags shows the columns" (r.state.mode == Folders && length (filter isSendLib r.commands) == 1 && back.state.mode == Tags && not (null back.lib))
  -- ---- what the catalog knows of the queue (Facts) ----
  , let
      st = withCatalog onQueue
      first = step (Answered RQueue (song 1 "a.flac" <> song 2 "b.flac")) st { queueAsk = { out: true, again: false } }
      fewer = step (Answered RQueue (song 2 "b.flac")) first.state { queueAsk = { out: true, again: false } }
      more = step (Answered RQueue (song 2 "b.flac" <> song 3 "c.flac")) fewer.state { queueAsk = { out: true, again: false } }
    in
      check "the catalog is asked about the queue's files when one is new, and not when consume has only taken one away" (take 1 (handed first) == [ "facts" ] && not (has "facts" (handed fewer)) && has "facts" (handed more))
  , let
      st = (withCatalog onQueue) { knownFor = "b.flac" }
      old = step (FactsSaid "a.flac" (Just [])) st
      silent = step (FactsSaid "b.flac" Nothing) st
    in
      check "an answer about files since changed is dropped, and a silence is asked again next time" (not old.changed && silent.state.knownFor == "")
  -- ---- party mode's requests (Party) ----
  , let
      party st = (withCatalog st) { caps = map (_ { party = true, requestsNext = true }) (withCatalog st).caps, role = Guest, nickname = "calm otter" }
      q = Mpd.parseSongs (song 1 "a.flac" <> song 2 "b.flac" <> song 3 "c.flac" <> song 4 "d.flac")
      at1 = (party host) { queue = q, status = host.status { state = Playing, song = Just 1 }, addedBy = [ Tuple "c.flac" "shy heron" ] }
      first = step (PathAdded "x.flac") at1 { addedBy = [] }
      behind = step (PathAdded "x.flac") at1
      shuffled = step (PathAdded "x.flac") at1 { status = at1.status { random = true } }
      twice = step (PathAdded "d.flac") at1
      played = step (PathAdded "a.flac") at1
      idle = step (PathAdded "x.flac") at1 { status = host.status }
      hostAdd = step (PathAdded "x.flac") at1 { role = Host }
      off = step (PathAdded "x.flac") at1 { caps = map (_ { requestsNext = false }) at1.caps }
    in
      check "in party mode a guest's request goes after the playing track and behind the requests waiting, with a priority when random is on, never twice, and nobody else's add changes"
        ( lists first == [ [ "add \"x.flac\" 2" ] ]
            && lists behind == [ [ "add \"x.flac\" 3" ] ]
            && has "sticker set song \"x.flac\"" (sent behind)
            && lists shuffled == [ [ "add \"x.flac\" 3", "prio 10 3:4" ] ]
            && null (lists twice) && null (sent twice) && isJust twice.state.libNote
            && lists played == [ [ "add \"a.flac\" 3" ] ]
            && head (sent idle) == Just "add \"x.flac\"" && lists idle == [ [ "play" ] ]
            && sent hostAdd == [ "add \"x.flac\"" ] && null (lists hostAdd)
            && head (sent off) == Just "add \"x.flac\"" && null (lists off)
        )
  , let
      party st = (withCatalog st) { caps = map (_ { party = true, requestsNext = true, requestLimit = 2, requestRefill = 2, boostLimit = 1, boostRefill = 20 }) (withCatalog st).caps, role = Guest, nickname = "calm otter" }
      q = Mpd.parseSongs (song 1 "a.flac" <> song 2 "b.flac" <> song 3 "c.flac" <> song 4 "d.flac")
      st0 = (party host) { queue = q, status = host.status { state = Playing, song = Just 0 }, nowMs = 1000000.0 }
      one = step (PathAdded "x.flac") st0
      two = step (PathAdded "y.flac") one.state
      three = step (PathAdded "z.flac") two.state
      later' = step (PathAdded "z.flac") two.state { nowMs = 1000000.0 + 120000.0 }
      dup = step (PathAdded "d.flac") st0
      saved r = catMaybes (map (case _ of
        SaveAllowances a _ -> Just a.left
        _ -> Nothing) r.commands)
    in
      check "a guest's requests come out of an allowance that is kept, a request refused or not made costs nothing, and one comes back with time"
        ( saved one == [ 1.0 ] && saved two == [ 0.0 ]
            && null (sent three) && null (lists three) && null (saved three) && isJust three.state.libNote
            && lists later' == [ [ "add \"z.flac\" 1" ] ] && saved later' == [ 0.0 ]
            && null (saved dup) && dup.state.asks == st0.asks
        )
  , let
      party st = (withCatalog st) { caps = map (_ { party = true, requestsNext = true, boostLimit = 1, boostRefill = 20 }) (withCatalog st).caps, role = Guest, nickname = "calm otter" }
      st0 = (party host) { status = host.status { state = Playing, song = Just 0 }, nowMs = 1000000.0 }
      first = step (Boosted "c.flac" 3) st0
      again = step (Boosted "d.flac" 4) first.state
      shuffled = step (Boosted "c.flac" 3) st0 { status = st0.status { random = true } }
      refilled = step (Boosted "d.flac" 4) first.state { nowMs = 1000000.0 + 1200000.0 }
      off = step (Boosted "c.flac" 3) st0 { caps = map (_ { boostLimit = 0 }) st0.caps }
      asHost = step (Boosted "c.flac" 3) st0 { role = Host }
    in
      check "a boost moves the track to play next by its id, signs it, takes the higher priority when random is on, and there is one until it comes back"
        ( lists first == [ [ "moveid 3 +0" ] ]
            && has "sticker set song \"c.flac\"" (sent first)
            && map fst first.state.addedBy == [ "c.flac" ]
            && null (lists again) && null (sent again) && isJust again.state.error
            && lists shuffled == [ [ "moveid 3 +0", "prioid 20 3" ] ]
            && lists refilled == [ [ "moveid 4 +0" ] ]
            && null (lists off) && null (sent off)
            && null (lists asHost) && null (sent asHost)
        )
  , check "an allowance gives back one go every so many minutes up to its limit, and nothing for a clock gone backwards"
      ( Bucket.available 10 2 0.0 Bucket.full == 10.0
          && map _.left (Bucket.spend 10 2 0.0 Bucket.full) == Just 9.0
          && Bucket.available 10 2 120000.0 { left: 0.0, at: 0.0 } == 1.0
          && Bucket.available 10 2 9.0e9 { left: 0.0, at: 0.0 } == 10.0
          && Bucket.available 10 2 0.0 { left: 3.0, at: 500000.0 } == 3.0
          && isNothing (Bucket.spend 1 20 60000.0 { left: 0.0, at: 0.0 })
          && Bucket.waitMs 1 20 60000.0 { left: 0.0, at: 0.0 } == 1140000.0
          && Bucket.waitMs 1 20 0.0 Bucket.full == 0.0
          && (Bucket.decode (Bucket.encode { left: 2.5, at: 1798650000000.0 })) == Just { left: 2.5, at: 1798650000000.0 }
          && isNothing (Bucket.decode "junk") && isNothing (Bucket.decode "-1.0 5.0")
          && Party.minutes 1.0 == "1 minute" && Party.minutes 61000.0 == "2 minutes"
      )
  -- ---- the lyrics of what is playing (Lyrics, Lrc) ----
  , let
      r = step (Answered RCurrent (song 2 "Music/A B/01 c#d?.flac")) (withLyrics host)
      same = step (Answered RCurrent (song 2 "Music/A B/01 c#d?.flac")) r.state
      none = step (Answered RCurrent (song 2 "a.flac")) (withCatalog host)
    in
      check "a new current track's lyrics are asked for at its own path, once, and not on a host that keeps none"
        ( lyricsAsked r == [ "/lyrics/Music/A B/01 c%23d%3F.flac.json" ]
            && map _.got r.state.lyrics == Just (Waiting 0)
            && null (lyricsAsked same)
            && null (lyricsAsked none)
            && isNothing none.state.lyrics
        )
  , let
      r = step (Answered RCurrent [ "file: http://example.org/radio", "Id: 3" ]) (withLyrics host) { lyrics = Just { file: "a.flac", got: Has sung } }
    in
      check "a stream has no lyrics, and the last track's are put away" (null (lyricsAsked r) && isNothing r.state.lyrics)
  , let
      st = (withLyrics host) { lyrics = Just { file: "a.flac", got: Waiting 0 } }
      got = step (LyricsSaid "a.flac" (Just (Just sung))) st
      none = step (LyricsSaid "a.flac" (Just Nothing)) st
      stale = step (LyricsSaid "b.flac" (Just (Just sung))) st
    in
      check "the player's answer is kept, its marker means none, and an answer for a track no longer playing is dropped"
        ( map _.got got.state.lyrics == Just (Has sung)
            && map _.got none.state.lyrics == Just Without
            && null (delays none)
            && not stale.changed
        )
  , let
      st = (withLyrics host) { lyrics = Just { file: "a.flac", got: Waiting 0 } }
      tries = Array.foldl (\acc _ -> acc <> [ step (LyricsSaid "a.flac" Nothing) (fromMaybe st (map _.state (Array.last acc))) ]) [] (range 0 4)
      waited = Array.concatMap (map _.ms <<< delays) tries
      gaveUp = map (_.state.lyrics >>> map _.got) (Array.last tries)
      asks = step (LyricsAgain "a.flac") st
      moved = step (LyricsAgain "b.flac") st
      done = step (LyricsAgain "a.flac") st { lyrics = Just { file: "a.flac", got: Has sung } }
    in
      check "a file not there yet is asked for again after longer and longer waits, four times, and then there are none"
        ( waited == Lyrics.waits
            && gaveUp == Just (Just Without)
            && lyricsAsked asks == [ "/lyrics/a.flac.json" ]
            && null (lyricsAsked moved)
            && null (lyricsAsked done)
        )
  , check "timed lyrics are read a line a time, a line with two times twice, tags left out, in order of time"
      ( Lrc.parse "[ar:Nina Simone]\n[00:12.50]Be my husband\n[01:02.00][00:05]Daddy\n\n[00:20.00]\nnot a line"
          == [ { at: 5.0, text: "Daddy" }, { at: 12.5, text: "Be my husband" }, { at: 20.0, text: "" }, { at: 62.0, text: "Daddy" } ]
      )
  , let
      ls = map (\i -> { at: Int.toNumber (i * 10), text: show i }) (range 1 9)
    in
      check "the line being sung is the last that has begun, shown with two before it and three after"
        ( isNothing (Lrc.lineAt 9.9 ls)
            && Lrc.lineAt 10.0 ls == Just 0
            && Lrc.lineAt 55.0 ls == Just 4
            && map _.text (Lrc.window 55.0 ls) == [ "3", "4", "5", "6", "7", "8" ]
            && map _.now (Lrc.window 55.0 ls) == [ false, false, true, false, false, false ]
            && map _.text (Lrc.window 0.0 ls) == [ "1", "2", "3", "4", "5", "6" ]
            && not (Array.any _.now (Lrc.window 0.0 ls))
            && map _.text (Lrc.window 500.0 ls) == [ "7", "8", "9" ]
        )
  , let
      read t = (hush (jsonParser t) >>= Lrc.decode)
    in
      check "the player's file is read: timed, plain, an instrumental, its marker for none, and an answer with no words"
        ( map (map _.timed) (read "{\"syncedLyrics\":\"[00:01.00]one\",\"plainLyrics\":\"one\",\"instrumental\":false}") == Just (Just [ { at: 1.0, text: "one" } ])
            && map (map _.plain) (read "{\"syncedLyrics\":null,\"plainLyrics\":\"\\n one \\ntwo\"}") == Just (Just [ "one", "two" ])
            && map (map _.instrumental) (read "{\"instrumental\":true,\"plainLyrics\":null,\"syncedLyrics\":null}") == Just (Just true)
            && read "{\"none\":true}" == Just Nothing
            && read "{\"plainLyrics\":\"\",\"syncedLyrics\":\"\"}" == Just Nothing
            && isNothing (read "[1,2]")
        )
  -- ---- a long queue (Near) ----
  , let
      long = queued 300 onQueue
      top = step (RowsSeen 0 15 48.0) long
      r = step (RowsSeen 100 115 60.0) top.state
      nudge = step (RowsSeen 104 119 60.0) r.state
      far = step (RowsSeen 200 215 60.0) r.state
      short = step (RowsSeen 2 5 48.0) (queued 8 onQueue)
    in
      check "in a long queue the rows drawn in full follow the screen, a few rows at a time, and a far row's height is taken once" (top.state.farPx == 48.0 && top.state.near == { first: 0, last: 80 } && r.state.near == { first: 60, last: 155 } && r.state.farPx == 48.0 && not nudge.changed && far.state.near == { first: 160, last: 255 } && far.state.farPx == 48.0 && not short.changed)
  -- ---- the YouTube box (Youtube) ----
  , let
      none = step YtSubmitted (host { ytText = " https://youtu.be/x " })
      ready = host { ytText = " https://youtu.be/x ", ytLink = Just { ready: true } }
      r = step YtSubmitted ready
      twice = step YtSubmitted r.state
    in
      check "a link goes to the helper once, trimmed, and with no helper the box says so" (null (handed none) && isJust none.state.ytNote && handed r == [ "helper: get https://youtu.be/x" ] && r.state.ytBusy && null (handed twice))
  , let
      busy = host { ytBusy = true, ytText = "x" }
      r = run [ YtSaid "playlist 3\nfetching abc 1/3", YtSaid "added YouTube/one.flac", YtSaid "skip def too long", YtSaid "done 2/3" ] busy
      failed = step (YtSaid "err not a link") busy
    in
      check "what the helper says is shown as it goes, and the field is freed when it is done" (not r.state.ytBusy && r.state.ytText == "" && r.state.ytNote == Just "Queued 2 of 3 from the playlist." && failed.state.ytNote == Just "Not queued: not a link" && not failed.state.ytBusy && failed.state.ytText == "x")
  , let
      r = step YtDown (host { ytBusy = true, ytLink = Just { ready: true } })
      again = step HelperRetry r.state
    in
      check "a helper that goes frees the field, says the tracks still arrive, and is tried again after two seconds" (not r.state.ytBusy && isNothing r.state.ytLink && isJust r.state.ytNote && waits r == [ 2000 ] && handed again == [ "connect helper" ])
  -- ---- the rooms (Rooms) ----
  , let
      r = step (ViewOpened Rooms) (housed { view = Queue })
      away = did [ ViewOpened Queue ] inRooms
    in
      check "the Rooms view opens a socket to every declared room and to its deck, and closes them, and forgets what they said, when it is left" (handed r == [ "open kitchen", "open deck kitchen", "open lab", "open deck lab", "load presets" ] && null away.state.rooms && away.state.view == Queue)
  , let
      fresh = housed { rooms = [ roomLink "lab" 2 ] }
      r = step (RoomUp "lab" 2) fresh
      stale = step (RoomUp "lab" 1) fresh
    in
      check "a room whose socket opens is subscribed to; an event from a socket since replaced is ignored" (handed r == [ "lab: subscribe" ] && not stale.changed)
  , let
      r = step (RoomSaid "lab" 2 "status room=lab intent=following source=kitchen audience=- suspended=- path=stream") inRooms
      refused = step (RoomSaid "lab" 2 "refused self") inRooms
    in
      check "a room's status line is its row, and a refusal is said in words" (map (map _.source) (map _.status (filter (\k -> k.name == "lab") r.state.rooms)) == [ Just (Just "kitchen") ] && noteOf "lab" refused.state == Just "A room cannot follow itself.")
  , let
      first = step (RoomSilenced "lab") inRooms
      second' = step (RoomSilenced "lab") first.state
      lapsed = step (RoomSilenced "lab") (step (RoomArmDue first.state.roomTick) first.state).state
    in
      check "a room is silenced on the second press, and the first lapses" (null (handed first) && handed second' == [ "lab: silence" ] && null (handed lapsed))
  , let
      st = (step (RoomSaid "lab" 2 "status room=lab intent=own source=- audience=lab suspended=- path=direct") inRooms).state
      asked = step (RoomBrought "lab") st
      joined = step (RoomSaid "lab" 2 "status room=lab intent=own source=- audience=lab,kitchen suspended=- path=stream") asked.state
      notYet = step (RoomSaid "lab" 2 "status room=lab intent=own source=- audience=lab suspended=- path=stream") asked.state
      never = step (BringDue "lab" "lab") asked.state
    in
      check "bringing a room's music here joins it first and silences it only once this room is hearing it; if it never joins, the other room is left playing" (handed asked == [ "kitchen: follow lab" ] && waits asked == [ 20000 ] && null (handed notYet) && isJust notYet.state.roomBring && handed joined == [ "lab: silence" ] && isNothing joined.state.roomBring && null (handed never) && isJust (noteOf "kitchen" never.state))
  , let
      r = step (RoomDown "lab" 2) inRooms
      again = step (RoomRetry "lab" 2) r.state
      left = step (RoomRetry "lab" 2) (r.state { view = Queue })
      unreachable = step (RoomAsked "lab" "own") r.state
    in
      check "a room that goes is tried again after five seconds while the view is open, and a request of it says it was not sent" (waits r == [ 5000 ] && handed again == [ "open lab" ] && null (handed left) && null (handed unreachable) && isJust (noteOf "lab" unreachable.state))
  , let
      r = step RoomsEverywhere inRooms
    in
      check "everywhere asks every other room to follow this one" (handed r == [ "lab: follow kitchen" ])
  -- ---- zones (Rooms) ----
  , let
      old = parseStatus "status room=lab intent=own source=- audience=- suspended=- moved-to=- path=direct interrupted-by=- focus=- calibrating=- travel=-"
      new = parseStatus "status room=lab intent=own source=- audience=kitchen suspended=- moved-to=- path=own-server interrupted-by=- focus=lab calibrating=- travel=- apart=yes rendering=airplay"
    in
      check "a status says whether the room stands apart from its zone and what renderer is playing to its group; a room built before zones says neither" (map _.apart old == Just false && map _.rendering old == Just Nothing && map _.apart new == Just true && map _.rendering new == Just (Just "airplay"))
  , let
      whole = zoned "kitchen"
      house = Rooms.zoneOf "kitchen" whole
      kitchenOut = (step (RoomSaid "kitchen" 1 (apartLine "kitchen")) whole).state
      split = (step (RoomSaid "lab" 2 (apartLine "lab")) whole).state
      standing st = map (\z -> Rooms.standingOf z st) house
    in
      check "a room's speaker is its zone's while neither it nor its zone's leader stands apart, and what would move it is asked of its leader; the leader, a room standing apart and a room in no zone are asked themselves" (map _.name house == Just "house" && isNothing (Rooms.zoneOf "den" whole) && Rooms.atHome "kitchen" whole && not (Rooms.atHome "lab" whole) && not (Rooms.atHome "den" whole) && Rooms.headOf "kitchen" whole == "lab" && Rooms.headOf "lab" whole == "lab" && Rooms.headOf "den" whole == "den" && standing whole == Just [ "kitchen", "lab" ] && not (Rooms.atHome "kitchen" kitchenOut) && Rooms.headOf "kitchen" kitchenOut == "kitchen" && standing kitchenOut == Just [ "lab" ] && not (Rooms.atHome "kitchen" split) && Rooms.headOf "kitchen" split == "kitchen" && standing split == Just [])
  , let
      whole = zoned "kitchen"
      first = step (RoomZoneLeft "kitchen") whole
      second' = step (RoomZoneLeft "kitchen") first.state
      lapsed = step (RoomZoneLeft "kitchen") (step (RoomArmDue first.state.roomTick) first.state).state
      other = step (RoomSilenced "kitchen") first.state
      splitting = step (RoomZoneLeft "lab") (step (RoomZoneLeft "lab") whole).state
      back = step (RoomAsked "kitchen" "zone rejoin") whole
    in
      check "a room is taken out of its zone on the second press, the first lapses, and a press for something else does not confirm it; the zone's leader is asked the same to split the zone; rejoining is one press" (null (handed first) && handed second' == [ "kitchen: zone leave" ] && null (handed lapsed) && null (handed other) && handed splitting == [ "lab: zone leave" ] && handed back == [ "kitchen: zone rejoin" ])
  , let
      levels = did [ RoomDeckSaid "kitchen" 11 "level 20 20 0", RoomDeckSaid "lab" 12 "level 40 40 0", RoomDeckSaid "den" 13 "level 60 60 0" ] (zoned "den")
      house = Rooms.zoneOf "lab" levels.state
      up' = step (RoomZoneMasterMoved "house" "80") levels.state
      down' = step (RoomZoneMasterMoved "house" "20") up'.state
      gone = step RoomMasterSettled down'.state
      kitchenOut = step (RoomSaid "kitchen" 1 (apartLine "kitchen")) levels.state
      fewer = step (RoomZoneMasterMoved "house" "80") kitchenOut.state
      nowhere = step (RoomZoneMasterMoved "attic" "80") levels.state
    in
      check "a zone's fader is the loudest room standing in the zone, and moving it moves those rooms in the same ratio and no other room, whichever room the page is in; a room standing apart is not moved" ((house >>= \z -> Rooms.zoneMasterOf z levels.state) == Just 40 && handed up' == [ "kitchen deck: level 40", "lab deck: level 80" ] && handed down' == [ "kitchen deck: level 10", "lab deck: level 20" ] && isNothing gone.state.roomMaster && isNothing (wantedOf "lab" gone.state) && levelOf "den" down'.state == Just 60 && handed fewer == [ "lab deck: level 80" ] && null (handed nowhere))
  , let
      fromFollower = step RoomsEverywhere (zoned "kitchen")
      fromOutside = step RoomsEverywhere (zoned "den")
      fromLeader = step RoomsEverywhere (zoned "lab")
      brought = step (RoomBrought "den") (zoned "kitchen")
    in
      check "a zone goes where its leader goes: everywhere asks a zone's leader once and never a room whose speaker is the zone's, and a room of a zone brings another room's music to its zone by asking its leader" (handed fromFollower == [ "lab: follow kitchen", "den: follow kitchen" ] && handed fromOutside == [ "lab: follow den" ] && handed fromLeader == [ "den: follow lab" ] && handed brought == [ "lab: follow den" ])
  , let
      inZone = step (RoomSaid "kitchen" 1 "refused in-zone") (zoned "kitchen")
      noZone = step (RoomSaid "den" 3 "refused no-zone") (zoned "kitchen")
      rendering = step (RoomSaid "lab" 2 "refused renderer-playing") (zoned "kitchen")
      says name r = fromMaybe "" (noteOf name r.state)
    in
      check "what a zone refuses is said in words: a room whose speaker is its zone's, a room in no zone, and a leader AirPlay is playing through" (contains (Pattern "zone's leader") (says "kitchen" inZone) && contains (Pattern "not declared in any zone") (says "den" noZone) && contains (Pattern "AirPlay is playing") (says "lab" rendering))
  , let
      unreachable = step (RoomSaid "lab" 2 "refused player-unreachable") inRooms
      unpaired = step (RoomSaid "lab" 2 "refused player-unpaired") inRooms
      notReady = step (RoomSaid "lab" 2 "refused player-not-ready") inRooms
      says r = fromMaybe "" (noteOf "lab" r.state)
    in
      check "a hold that came to nothing says which of three things was wrong, each in its own words" (contains (Pattern "player port") (says unreachable) && contains (Pattern "secrets do not match") (says unpaired) && contains (Pattern "never said it was ready") (says notReady))
  -- ---- a room's own level (Rooms) ----
  , let
      heard = step (RoomDeckSaid "lab" 12 "settings 1 2500 ease\nlevel 35 31 0\nvoices") inRooms
      stale = step (RoomDeckSaid "lab" 99 "level 80 80 0") inRooms
      moved = step (RoomLevelMoved "lab" "52") heard.state
      echoed = step (RoomDeckSaid "lab" 12 "level 52 40 0") moved.state
      settled = step (RoomLevelSettled "lab") echoed.state
      wild = step (RoomLevelMoved "lab" "140") heard.state
    in
      check "a room's fader shows the level its own deck last said, asks that deck for a level when moved, and shows what the hand asks for until it lets go" (levelOf "lab" heard.state == Just 35 && not stale.changed && handed moved == [ "lab deck: level 52" ] && wantedOf "lab" moved.state == Just 52 && levelOf "lab" echoed.state == Just 52 && wantedOf "lab" echoed.state == Just 52 && isNothing (wantedOf "lab" settled.state) && handed wild == [ "lab deck: level 100" ])
  , let
      heard = step (RoomDeckSaid "lab" 12 "level 35 31 0") inRooms
      gone = step (RoomDeckDown "lab" 12) heard.state
      mute = step (RoomLevelMoved "lab" "20") gone.state
      again = step (RoomDeckRetry "lab" 12) gone.state
      left = step (RoomDeckRetry "lab" 12) (gone.state { view = Queue })
      back = step (RoomDeckUp "lab" 12) gone.state
    in
      check "a room whose deck goes loses its fader, sends that deck nothing, and is tried again after five seconds while the view is open" (isNothing (levelOf "lab" gone.state) && waits gone == [ 5000 ] && null (handed mute) && handed again == [ "open deck lab" ] && null (handed left) && map _.deckReady (head (filter (\k -> k.name == "lab") back.state.rooms)) == Just true)
  -- ---- the mixer: the master, a channel's timing, the mixes (Rooms) ----
  , let
      levels = did [ RoomDeckSaid "kitchen" 11 "level 20 20 0", RoomDeckSaid "lab" 12 "level 40 40 0" ] grouped
      up' = step (RoomMasterMoved "80") levels.state
      down' = step (RoomMasterMoved "20") up'.state
      floor' = step (RoomMasterMoved "1") down'.state
      back = step (RoomMasterMoved "40") floor'.state
      same = step (RoomMasterMoved "40") back.state
      gone = step RoomMasterSettled back.state
    in
      check "the master is the group's loudest room, and moving it moves every room of the group in the same ratio, reckoned from where they were when it was taken hold of" (Rooms.masterOf levels.state == Just 40 && handed up' == [ "kitchen deck: level 40", "lab deck: level 80" ] && Rooms.masterOf up'.state == Just 80 && handed down' == [ "kitchen deck: level 10", "lab deck: level 20" ] && handed floor' == [ "kitchen deck: level 1", "lab deck: level 1" ] && handed back == [ "kitchen deck: level 20", "lab deck: level 40" ] && null (handed same) && isNothing gone.state.roomMaster && isNothing (wantedOf "kitchen" gone.state))
  , let
      alone = did [ RoomDeckSaid "kitchen" 11 "level 20 20 0", RoomDeckSaid "lab" 12 "level 40 40 0" ] inRooms
      moved = step (RoomMasterMoved "30") alone.state
      silent = did [ RoomDeckSaid "kitchen" 11 "level 0 0 0", RoomDeckSaid "lab" 12 "level 0 0 0" ] grouped
      raised = step (RoomMasterMoved "15") silent.state
      zero = step (RoomMasterMoved "0") (did [ RoomDeckSaid "kitchen" 11 "level 20 20 0", RoomDeckSaid "lab" 12 "level 40 40 0" ] grouped).state
    in
      check "the master of a room alone is that room's own level; a silent group comes up together; and the master at nothing is every room at nothing" (Rooms.masterOf alone.state == Just 20 && handed moved == [ "kitchen deck: level 30" ] && handed raised == [ "kitchen deck: level 15", "lab deck: level 15" ] && handed zero == [ "kitchen deck: level 0", "lab deck: level 0" ])
  , let
      timed = step (RoomSaid "kitchen" 1 "status room=kitchen intent=own source=- audience=lab suspended=- moved-to=- path=own-server interrupted-by=- focus=kitchen calibrating=- travel=kitchen:0,lab:31") grouped
      more = step (RoomTimingNudged "lab" 1) timed.state
      again = step (RoomTimingNudged "lab" 1) more.state
      focus = step (RoomTimingNudged "kitchen" 1) timed.state
      least = step (RoomTimingNudged "lab" (-50)) timed.state
    in
      check "a channel's timing is the travel time the leader has in force; a nudge tells every room the new one, two quick nudges count as two, and the focus room has none to nudge" (map _.travel (linkOf "kitchen" timed.state >>= _.status) == Just [ { room: "kitchen", ms: 0 }, { room: "lab", ms: 31 } ] && handed more == [ "kitchen: travel kitchen lab 32", "lab: travel kitchen lab 32" ] && handed again == [ "kitchen: travel kitchen lab 33", "lab: travel kitchen lab 33" ] && null (handed focus) && handed least == [ "kitchen: travel kitchen lab 0", "lab: travel kitchen lab 0" ])
  , let
      mixed = did
        [ RoomSaid "kitchen" 1 "status room=kitchen intent=own source=- audience=lab suspended=- moved-to=- path=own-server interrupted-by=- focus=kitchen calibrating=- travel=kitchen:0,lab:31"
        , RoomDeckSaid "kitchen" 11 "level 20 20 0"
        , RoomDeckSaid "lab" 12 "level 40 40 0"
        ]
        grouped
      unnamed = step RoomPresetSaved mixed.state
      saved = step RoomPresetSaved (step (RoomPresetNamed " late ") mixed.state).state
      kept = saved.state.roomPresets
      recalled = step (RoomPresetRecalled false "late") (saved.state { kiss = { fade: 3000, glide: "ease" } })
      declared = step (RoomPresetRecalled true "quiet") (mixed.state { kiss = { fade: 3000, glide: "ease" } })
      dropped = step (RoomPresetDropped "late") saved.state
      read = step (RoomPresetsRead kept) mixed.state
    in
      check "a mix is every room's level and the group's timings under a name, kept in the browser; recalling one sends every room to its level over Kissaten's fade along its glide and puts its timings in force; one declared in Nix is recalled the same way" (null (handed unnamed) && kept == [ { name: "late", levels: [ { room: "kitchen", level: 20 }, { room: "lab", level: 40 } ], travel: [ { focus: "kitchen", room: "lab", ms: 31 } ] } ] && handed saved == [ "save presets: late" ] && handed recalled == [ "kitchen deck: sweep 20 3000 ease", "lab deck: sweep 40 3000 ease", "kitchen: travel kitchen lab 31", "lab: travel kitchen lab 31" ] && handed declared == [ "kitchen deck: sweep 12 3000 ease", "lab deck: sweep 9 3000 ease", "kitchen: travel kitchen lab 28", "lab: travel kitchen lab 28" ] && null dropped.state.roomPresets && handed dropped == [ "save presets: " ] && read.state.roomPresets == kept && contains (Pattern "levels = { kitchen = 20; lab = 40; };") (Rooms.presetNix { name: "late", levels: [ { room: "kitchen", level: 20 }, { room: "lab", level: 40 } ], travel: [ { focus: "kitchen", room: "lab", ms: 31 } ] }) && contains (Pattern "acoustics = { kitchen.lab = 31; };") (fromMaybe "" (map Rooms.presetNix (head kept))))
  , let
      started = step (RoomCalBegan "lab" 1000.0) grouped
      seen = step (RoomSaid "kitchen" 1 "status room=kitchen intent=own source=- audience=lab suspended=- moved-to=- path=own-server interrupted-by=- focus=kitchen calibrating=kitchen:lab:0 travel=-") started.state
      moved = step (RoomCalMoved "24" 2000.0) seen.state
      done = step RoomCalEnded moved.state
      under = step RoomCalEnded (step (RoomCalMoved "-10" 2000.0) seen.state).state
    in
      check "Done puts the time a calibration found in force on every room at once, and a time under zero in force nowhere" (handed done == [ "kitchen: travel kitchen lab 24", "lab: travel kitchen lab 24", "kitchen: calibrate off" ] && handed under == [ "kitchen: calibrate off" ])
  -- ---- calibration (Rooms) ----
  , let
      started = step (RoomCalBegan "lab" 1000.0) grouped
      alone = step (RoomCalBegan "lab" 1000.0) inRooms
    in
      check "a calibration is asked of the group's leader, with this room as the room the listener stands in, and the leader's clock is asked for; alone there is no leader to ask" (handed started == [ "kitchen: calibrate kitchen lab 0", "kitchen: clock?" ] && waits started == [ 4000 ] && map _.other started.state.roomCal == Just "lab" && null (handed alone) && isNothing alone.state.roomCal)
  , let
      started = step (RoomCalBegan "lab" 1000.0) grouped
      moved = step (RoomCalMoved "12" 1500.0) started.state
      nudged = step (RoomCalNudged (-1) 1600.0) moved.state
      far = step (RoomCalMoved "9000" 1700.0) nudged.state
      same = step (RoomCalMoved "11" 1800.0) nudged.state
    in
      check "the slider and the nudges move the other room's clicks at once, within the slider's range, and set the balls going afresh" (handed moved == [ "kitchen: calibrate kitchen lab 12" ] && handed nudged == [ "kitchen: calibrate kitchen lab 11" ] && map _.stamp nudged.state.roomCal == Just 1600.0 && handed far == [ "kitchen: calibrate kitchen lab 300" ] && null (handed same))
  , let
      started = step (RoomCalBegan "lab" 1000.0) grouped
      beat = fromMaybe 0 (map _.beat started.state.roomCal)
      kept = step (RoomCalBeat beat) started.state
      old = step (RoomCalBeat (beat - 1)) started.state
      ended = step RoomCalEnded started.state
      late = step (RoomCalBeat beat) ended.state
      left = did [ ViewOpened Queue ] started.state
    in
      check "a calibration is asked for again every four seconds while it runs, and ended by Done or by leaving the view" (handed kept == [ "kitchen: calibrate kitchen lab 0", "kitchen: clock?" ] && waits kept == [ 4000 ] && null (handed old) && handed ended == [ "kitchen: calibrate off" ] && isNothing ended.state.roomCal && null (handed late) && isNothing left.state.roomCal)
  , let
      started = step (RoomCalBegan "lab" 1000.0) grouped
      -- Asked at 1000, answered at 1010 with 5 000 000 us: the leader's
      -- 5000 ms was this page's 1005, so this page is 3995 ms behind.
      first = step (RoomClock "kitchen" 1 1000.0 1010.0 "clock 5000000") started.state
      slower = step (RoomClock "kitchen" 1 2000.0 2060.0 "clock 6020000") first.state
      quicker = step (RoomClock "kitchen" 1 3000.0 3004.0 "clock 7015000") first.state
      other = step (RoomClock "lab" 2 1000.0 1010.0 "clock 1") started.state
    in
      check "the leader's clock is placed half way through the quickest exchange, and a slower one does not move it" (map _.offset first.state.roomCal == Just (Just (-3995.0)) && map _.offset slower.state.roomCal == Just (Just (-3995.0)) && map _.offset quicker.state.roomCal == Just (Just (-4013.0)) && map _.stamp quicker.state.roomCal == Just 3004.0 && not other.changed)
  , let
      started = (step (RoomCalBegan "lab" 1000.0) grouped).state
      on = "status room=kitchen intent=own source=- audience=lab suspended=- moved-to=- path=own-server interrupted-by=- focus=kitchen calibrating=kitchen:lab:0"
      off = "status room=kitchen intent=own source=- audience=lab suspended=- moved-to=- path=own-server interrupted-by=- focus=kitchen calibrating=-"
      early = step (RoomSaid "kitchen" 1 off) started
      running = step (RoomSaid "kitchen" 1 on) started
      over = step (RoomSaid "kitchen" 1 off) running.state
      refused = step (RoomSaid "kitchen" 1 "refused not-in-group") started
    in
      check "a calibration ends here when the leader, having said it is calibrating, says it no longer is, or refuses to begin; a status from before it began does not end it" (isJust early.state.roomCal && map _.seen running.state.roomCal == Just true && isNothing over.state.roomCal && isNothing refused.state.roomCal && isJust (noteOf "kitchen" refused.state))
  , let
      -- This page's clock is 3995 ms behind the leader's. A ball set
      -- going at 1010 here is at 5005 there: 505 ms into a period of 750
      -- that began at 4500, so it starts 505 ms into its bounce. A room
      -- 12 ms ahead is 517 ms in.
      near = ballDelay 1010.0 (-3995.0) 0.0
      ahead = ballDelay 1010.0 (-3995.0) 12.0
      behind = ballDelay 1010.0 (-3995.0) (-10.0)
      exact = ballDelay 500.0 (-4000.0) 0.0
    in
      check "a ball starts as far into its bounce as its room's last click is behind it, so it lands with the next" (near == -505.0 && ahead == -517.0 && behind == -495.0 && exact == 0.0)
  , case parseStatus "status room=lab intent=own source=- audience=kitchen suspended=- moved-to=- path=own-server interrupted-by=- focus=lab calibrating=lab:kitchen:-7", parseStatus "status room=lab intent=own source=- audience=- suspended=- path=direct" of
      Just s, Just old -> check "a status says what is being calibrated, under zero too, and one from a room built before calibration reads as none" (map _.travel s.calibrating == Just (-7) && map _.room s.calibrating == Just "kitchen" && isNothing old.calibrating)
      _, _ -> check "a status with a calibration reads" false
  -- ---- how the page is arranged, and the drags (Arranging) ----
  , case (withCatalog host).caps of
      Nothing -> check "the fixture has capabilities" false
      Just caps ->
        let
          start role = { caps: caps { volumePath = Just "/volume" }, role, nickname: "ann", browser: initial.browser { split = 0.4 }, props: [ "title" ], widths: [], locked: true }
          h = step (Began (start Host)) initial
          g = step (Began (start Guest)) initial
        in
          check "the page begins by opening every connection, the deck's only where there is one, and the host's opens on the queue" (take 4 (handed h) == [ "connect cmd", "connect idle", "connect lib", "connect deck" ] && h.state.view == Queue && has "playlistinfo" (sent h) && h.state.locked && h.state.browser.split == 0.4 && h.state.props == [ "title" ] && handed g == [ "connect cmd", "connect idle", "connect lib", "connect deck" ] && g.state.nickname == "ann" && null (sent g))
  , let
      st = queued 4 onQueue
      held = step (RowGrabbed 1 100.0 [ 50.0, 100.0, 150.0, 200.0 ] 0.0) st
      carried = run [ DragMoved 160.0, RowLetGo ] held.state
      short = step (RowGrabbed 1 100.0 [ 50.0, 100.0 ] 0.0) st
      second' = step (RowGrabbed 2 150.0 [ 50.0, 100.0, 150.0, 200.0 ] 0.0) held.state
    in
      check "a row grabbed with every row measured is held, carried a row and a bit and let go it moves one place, and a second grab is ignored" (map _.advance held.state.drag == Just 50.0 && sent carried == [ "move 1 2" ] && isNothing carried.state.drag && isNothing short.state.drag && map _.from second'.state.drag == Just 1)
  , let
      st = queued 4 onQueue
      held = step (RowGrabbed 1 100.0 [ 50.0, 100.0, 150.0, 200.0 ] 20.0) st
      r = run [ DragScrolled 130.0, RowLetGo ] held.state
    in
      check "a held row the view scrolls under has travelled by the scroll" (sent r == [ "move 1 3" ])
  , let
      r = step (ColumnToggled AxGenre) lib0
      after = step (ColumnToggled AxGenre) (lib0 { colMoved = true })
      loss = step LosslessToggled lib0
    in
      check "a column's button shows or hides it and the arrangement is kept, but the press that ends a drag of the button does nothing" (r.state.browser.hidden /= lib0.browser.hidden && has "save layout" (handed r) && after.state.browser.hidden == lib0.browser.hidden && null (handed after) && loss.state.browser.lossless && has "save layout" (handed loss))
  , let
      held = step (ColGrabbed AxArtist 100.0) lib0
      over = step (ColDragged 150.0) held.state
      let' = step ColLetGo over.state
      passed = step ColClickPassed let'.state
      wiggle = run [ ColGrabbed AxArtist 100.0, ColDragged 103.0, ColLetGo ] lib0
    in
      check "a column's button dragged past its neighbour changes places with it; the order is kept and the click after the release ignored; a press that barely moved is still a press" (over.state.browser.order == [ AxGenre, AxAlbum, AxArtist ] && let'.state.colMoved && isNothing let'.state.colDrag && has "save layout" (handed let') && waits let' == [ 80 ] && not passed.state.colMoved && not wiggle.state.colMoved && null (handed wiggle) && wiggle.state.browser.order == lib0.browser.order)
  , let
      held = step (DividerGrabbed UnderColumns 300.0 600.0) lib0
      down = step (DividerDragged 0.0 360.0) held.state
      far = step (DividerDragged 0.0 3000.0) held.state
      let' = step DividerLetGo down.state
      none = step (DividerGrabbed UnderColumns 300.0 0.0) lib0
    in
      check "the divider under the columns moves as far as the pointer, within its limits, the lists are measured as it goes and the split is kept at the end" (about (down.state.browser.split - lib0.browser.split) 0.1 && handed down == [ "lists" ] && about far.state.browser.split 0.85 && isNothing let'.state.resize && handed let' == [ "lists", "save layout" ] && isNothing none.state.resize)
  , let
      held = step (DividerGrabbed (BetweenColumns AxArtist AxAlbum) 400.0 800.0) (lib0 { browser = lib0.browser { hidden = [] } })
      r = step (DividerDragged 480.0 0.0) held.state
      w = r.state.browser.widths
    in
      check "a divider between two columns gives to one what it takes from the other" (w.artist > 1.0 && w.album < 1.0 && about (w.artist + w.album) 2.0 && w.genre == 1.0)
  , let
      on = step (PropToggled "bpm") host
      off = step (PropToggled "bpm") on.state
      moved = step (PropMoved "title" 1) host
      edge = step (PropMoved "num" (-1)) host
      reset = step PropWidthsReset (host { propWidths = [ { key: "year", px: 90.0 } ] })
    in
      check "a property switched on goes to the end, one moved changes places with its neighbour, and each change is kept" (on.state.props == snoc host.props "bpm" && handed on == [ "save table" ] && off.state.props == host.props && take 3 moved.state.props == [ "num", "artist", "title" ] && edge.state.props == host.props && null reset.state.propWidths && handed reset == [ "save table" ])
  , let
      widths = [ 40.0, 300.0, 200.0, 250.0, 60.0, 120.0, 60.0 ]
      held = step (PropGrabbed "artist" 500.0 widths) host
      wider = step (PropDragged 450.0) held.state
      most = step (PropDragged 0.0) held.state
      least = step (PropDragged 5000.0) held.state
      before = step (PropGrabbed "num" 40.0 widths) host
      flex = step (PropGrabbed "title" 340.0 widths) host
      px k st = map _.px (head (filter (\w -> w.key == k) st.propWidths))
    in
      check "a column's edge moves with the pointer, the stretching column pays down to its floor, and the stretching column's own edge is not dragged" (map _.sign held.state.propDrag == Just (-1.0) && length held.state.propWidths == 7 && px "artist" wider.state == Just 250.0 && px "artist" most.state == Just 388.0 && px "artist" least.state == Just 36.0 && map _.sign before.state.propDrag == Just 1.0 && isNothing flex.state.propDrag)
  , let
      widths = [ 40.0, 300.0, 200.0, 250.0, 60.0, 120.0, 60.0 ]
      held = step (PropGrabbed "artist" 500.0 widths) lib0
      let' = step PropLetGo held.state
      ignored = step (SortedBy "artist") let'.state
      passed = step PropClickPassed let'.state
      sorted = step (SortedBy "artist") passed.state
    in
      check "an edge let go keeps the widths, and the click after the release does not sort" (isNothing let'.state.propDrag && handed let' == [ "save table" ] && waits let' == [ 80 ] && isNothing ignored.state.trackSort && map _.key sorted.state.trackSort == Just "artist")
  , let
      from = (withCatalog twoHeld { albumMode = true }) { albumBusy = true }
      songs = Mpd.parseSongs (song 1 "cd/one.flac" <> song 2 "cd/two.flac" <> song 3 "box/take-5.flac")
      told answer = did [ ReleasesSaid { dest: ToQueue, play: false } songs answer ] from
      lost = told (Canon.Known [] { misheard: [], lengthOnly: [] } [] [ "box/take-5.flac", "cd/one.flac", "cd/two.flac" ] [])
      some = told (Canon.Known [] { misheard: [], lengthOnly: [] } [] [ "box/take-5.flac" ] [])
      placed = told (Canon.Known [] { misheard: [], lengthOnly: [] } [] [] [])
      notes needle r = map (contains (Pattern needle)) r.state.libNote == Just true
      adds r = Array.concat r.lists
    in
      check "tracks the catalog cannot place are all sent, and the note says they were not checked for extras"
        ( notes "NOT CHECKED FOR EXTRAS" lost && notes "the album of these tracks first came out" lost
            && notes "the album of 1 of these tracks first came out" some
            && not (notes "NOT CHECKED" placed)
            && Array.length (adds lost) == 3
        )
  , let
      tagged folder ext format n = [ "file: " <> folder <> "/" <> show n <> "." <> ext, "Title: Track " <> show n, "Album: Justice", "AlbumArtist: Metallica", "Track: " <> show n ] <> format
      rip folder ext format ns = Mpd.parseSongs (join (map (tagged folder ext format) ns))
      mp3 = rip "mp3" "mp3" [] (Array.range 1 9)
      fourFlac = rip "flac" "flac" [ "Format: 44100:16:2" ] (Array.range 1 4)
      cd = rip "cd" "flac" [ "Format: 44100:16:2" ] (Array.range 1 9)
      twoHiRes = rip "hi" "flac" [ "Format: 96000:24:2" ] (Array.range 1 2)
      pair n how = { a: "flac/" <> show n <> ".flac", b: "mp3/" <> show n <> ".mp3", how, better: Nothing }
      -- Track 1 and 2 are the same master, 3 is another, 4 has no
      -- loudness yet, and nothing is said of any other two.
      said = Canon.likenessOf [ pair 1 Canon.SameMaster, pair 2 Canon.SameMaster, pair 3 Canon.OtherMaster, pair 4 Canon.Unmeasured ]
      with songs = Album.assembleWith (const Nothing) said (\_ _ -> Nothing) songs
      played r = map _.file r.songs
      vouched = with (mp3 <> fourFlac)
      blind = Album.assemble (mp3 <> fourFlac)
      allCd = map (\n -> "cd/" <> show n <> ".flac") (Array.range 1 9)
    in
      check "a lossless copy stands in for a lossy one only where the catalog calls the two one master, and the rest are counted by reason"
        ( played vouched == [ "flac/1.flac", "flac/2.flac", "mp3/3.mp3", "mp3/4.mp3", "mp3/5.mp3", "mp3/6.mp3", "mp3/7.mp3", "mp3/8.mp3", "mp3/9.mp3" ]
            && played (with (fourFlac <> mp3)) == played vouched
            && vouched.upgraded == 2 && vouched.passedOver == { otherMaster: 1, unmeasured: 1, uncompared: 0 } && vouched.dropped == 4
            -- With no catalog nothing stands in, and all four are uncompared.
            && played blind == map (\n -> "mp3/" <> show n <> ".mp3") (Array.range 1 9)
            && blind.upgraded == 0 && blind.passedOver == { otherMaster: 0, unmeasured: 0, uncompared: 4 }
            -- A whole lossless edition is the edition, and nothing is counted.
            && played (with (mp3 <> cd)) == allCd && (with (mp3 <> cd)).upgraded == 0 && (with (mp3 <> cd)).passedOver.uncompared == 0
            -- Two lossless editions are not interleaved.
            && played (with (cd <> twoHiRes)) == allCd
        )
  , check "the catalog's word on two copies is read in either order, and a line it cannot read is left out"
      ( Canon.parseAlike "a.flac\tb.mp3\tsame\nc.flac\td.mp3\tdiffers\ne.flac\tf.mp3\tunmeasured\ng.flac\th.mp3\tmaybe\nonly\n"
          == [ { a: "a.flac", b: "b.mp3", how: Canon.SameMaster, better: Nothing }, { a: "c.flac", b: "d.mp3", how: Canon.OtherMaster, better: Nothing }, { a: "e.flac", b: "f.mp3", how: Canon.Unmeasured, better: Nothing } ]
          && map _.better (Canon.parseAlike "a.flac\tb.flac\tdiffers\tb.flac\nc.flac\td.flac\tdiffers\t\\N\ne.flac\tf.flac\tdiffers\tz.flac\n") == [ Just "b.flac", Nothing, Nothing ]
          && Canon.betterOf (Canon.parseAlike "a.flac\tb.flac\tdiffers\tb.flac\n") "b.flac" "a.flac" == Just "b.flac"
          && Canon.likenessOf (Canon.parseAlike "a.flac\tb.mp3\tsame\n") "b.mp3" "a.flac" == Just Canon.SameMaster
          && Canon.likenessOf [] "a" "b" == Nothing
      )
  , let
      from = (withCatalog twoHeld { albumMode = true }) { albumBusy = true }
      tagged folder ext n = [ "file: " <> folder <> "/" <> show n <> "." <> ext, "Title: Track " <> show n, "Album: Justice", "AlbumArtist: Metallica", "Track: " <> show n ]
      songs = Mpd.parseSongs (join (map (tagged "mp3" "mp3") (Array.range 1 4)) <> join (map (tagged "flac" "flac") (Array.range 1 3)))
      pairs = [ { a: "flac/1.flac", b: "mp3/1.mp3", how: Canon.SameMaster, better: Nothing }, { a: "flac/2.flac", b: "mp3/2.mp3", how: Canon.OtherMaster, better: Nothing } ]
      r = did [ ReleasesSaid { dest: ToQueue, play: false } songs (Canon.Known [] { misheard: [], lengthOnly: [] } [] [] pairs) ] from
      notes needle = map (contains (Pattern needle)) r.state.libNote == Just true
    in
      check "the note says how many tracks came from a lossless copy, and why the other lossless copies were not used"
        ( notes "1 track is from a lossless copy of the same master in place of the lossy one."
            && notes "2 lossless copies were not used: 1 of another master (length or loudness differs), 1 the catalog has not compared with the copy played."
            && Array.sort (Array.concat r.lists) == [ "add \"flac/1.flac\"", "add \"mp3/2.mp3\"", "add \"mp3/3.mp3\"", "add \"mp3/4.mp3\"" ]
        )
  , let
      tagged folder ext format date n = [ "file: " <> folder <> "/" <> show n <> "." <> ext, "Title: Track " <> show n, "Album: Justice", "AlbumArtist: Metallica", "Track: " <> show n, "Date: " <> date ] <> format
      rip folder ext format date = Mpd.parseSongs (join (map (tagged folder ext format date) (Array.range 1 3)))
      cd = rip "cd" "flac" [ "Format: 44100:16:2" ] "1988"
      remaster = rip "re" "flac" [ "Format: 96000:24:2" ] "2018"
      mp3 = rip "mp3" "mp3" [] "1988"
      -- The catalog calls the CD the better copy of tracks 1 and 2 and
      -- the remaster the better of 3.
      word x y = Array.find (\p -> (p.a == x && p.b == y) || (p.a == y && p.b == x)) [ { a: "cd/1.flac", b: "re/1.flac", w: "cd/1.flac" }, { a: "cd/2.flac", b: "re/2.flac", w: "cd/2.flac" }, { a: "cd/3.flac", b: "re/3.flac", w: "re/3.flac" }, { a: "mp3/1.mp3", b: "cd/1.flac", w: "mp3/1.mp3" }, { a: "mp3/2.mp3", b: "cd/2.flac", w: "mp3/2.mp3" } ] <#> _.w
      with songs = Album.assembleWith (const Nothing) (\_ _ -> Nothing) word songs
      played r = map _.file r.songs
      fromCd = [ "cd/1.flac", "cd/2.flac", "cd/3.flac" ]
    in
      check "of two editions as whole and as lossless the better master is played, before the higher resolution; a lossy edition is not, whatever its master"
        ( played (with (cd <> remaster)) == fromCd && played (with (remaster <> cd)) == fromCd
            && (with (cd <> remaster)).byMaster == 1
            -- With nothing said, the higher resolution wins as before.
            && played (Album.assemble (cd <> remaster)) == [ "re/1.flac", "re/2.flac", "re/3.flac" ] && (Album.assemble (cd <> remaster)).byMaster == 0
            -- A lossy edition called the better master does not beat a lossless one.
            && played (with (mp3 <> cd)) == fromCd && (with (mp3 <> cd)).byMaster == 0
        )
  , let
      from = (withCatalog twoHeld { albumMode = true }) { albumBusy = true }
      songs = Mpd.parseSongs (song 1 "sym/1.flac" <> song 2 "sym/2.flac" <> song 3 "sym/3.flac" <> song 4 "sym/live.flac")
      r = did [ ReleasesSaid { dest: ToQueue, play: false } songs (Canon.Known [] { misheard: [ "sym/live.flac" ], lengthOnly: [ "sym/2.flac", "sym/3.flac" ] } [] [] []) ] from
      notes needle = map (contains (Pattern needle)) r.state.libNote == Just true
      adds = Array.sort (Array.concat r.lists)
    in
      check "Kissaten mode keeps a file doubted only for its length and leaves out one whose sound is against its tags, and says both"
        ( adds == [ "add \"sym/1.flac\"", "add \"sym/2.flac\"", "add \"sym/3.flac\"" ]
            && notes "1 file was left out: by its sound it is not the recording its tags say."
            && notes "2 tracks were kept that run longer or shorter than the recording they are tagged as; they have a red question mark."
        )
  , check "the catalog's grounds for doubting a file are read apart, and a line with another word is left out"
      ( Canon.parseDoubts "b.flac\tlength\na.flac\tsound\nc.flac\tlength\nd.flac\tmaybe\ne.flac\n"
          == { misheard: [ "a.flac" ], lengthOnly: [ "b.flac", "c.flac" ] }
          && Canon.parseDoubts "" == Canon.noDoubts
      )
  , let
      row more = joinWith "\t" ([ "a/one.flac", "x", "One", "Artist", "Artist", "Album", "1969", "1969", "Jazz", "1", "1", "60000", "flac", "44100", "16", "x", "900", "1000", "1700000000", "1", "\\N", "1", "1" ] <> more)
      factsOf more = (Canon.parseQuery (row more <> "\n")).facts
      marksOf more = map (\f -> { doubted: f.doubted, extra: f.extra, firstYear: f.firstYear, bpm: f.bpm }) (factsOf more)
      none = { doubted: false, extra: Nothing, firstYear: Nothing, bpm: Nothing }
    in
      check "a row's marks are read after its sound or without it, and a row of another length is left out"
        ( marksOf [] == [ none ]
            && marksOf [ "120", "8A" ] == [ none { bpm = Just 120.0 } ]
            && marksOf [ "suspect", "extra", "1969" ] == [ { doubted: true, extra: Just true, firstYear: Just 1969, bpm: Nothing } ]
            && marksOf [ "120", "8A", "verified", "album", "1969" ] == [ { doubted: false, extra: Just false, firstYear: Just 1969, bpm: Just 120.0 } ]
            && marksOf [ "\\N", "\\N", "\\N", "\\N", "\\N" ] == [ none ]
            && marksOf [ "120" ] == []
            && marksOf [ "120", "8A", "verified", "album" ] == []
        )
  ]

main :: Effect Unit
main = case filter (not <<< _.held) cases of
  [] -> pure unit
  failed -> throw ("Core: " <> show (length failed) <> " of " <> show (length cases) <> " cases failed:\n  " <> joinWith "\n  " (map _.name failed))
