-- | The rules of Core.step, each tried with no browser and no player.
-- |
-- | `main` runs every case and throws, naming each one that failed, if
-- | any did. The page's build runs it (default.nix), so a build that
-- | finishes has passed them.
module CoreSpec (main) where

import Prelude

import Core (Chore(..), Command(..), Msg(..), Step, step)
import Data.Array (catMaybes, filter, foldl, head, index, length, null, range, snoc, take, uncons)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), contains, joinWith, split)
import Effect (Effect)
import Effect.Exception (throw)
import Mpd (PlayState(..))
import Mpd as Mpd
import Browse (Axis(..), TagValue, columnOf)
import Canon as Canon
import Types (BarTab(..), BrowseMode(..), Conn(..), Dest(..), QueuePane(..), Req(..), Role(..), State, View(..), VoiceState(..), initial)
import Unsafe.Coerce (unsafeCoerce)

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

-- | The names of the chores a step hands to the handlers, in order.
handed :: Step -> Array String
handed r = catMaybes (map name r.commands)
  where
  name = case _ of
    Hand AskFacts -> Just "facts"
    Hand LookNear -> Just "near"
    Hand RefreshPlaylists -> Just "playlists"
    Hand RefreshMarks -> Just "marks"
    Hand (Fault t) -> Just ("fault " <> t)
    Hand (SaveLock on) -> Just (if on then "lock on" else "lock off")
    Hand ConnectDeck -> Just "connect deck"
    Hand (Reply _ _) -> Just "reply"
    Hand (Refusal _) -> Just "refusal"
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
  }

play :: (String -> Maybe (Array TagValue)) -> Array Msg -> State -> Played
play store msgs st0 = go (map Now msgs) { state: st0, lib: [], reopened: 0, catalog: [], placed: [], stored: [] }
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
      , multiroom: Nothing
      , maxVolume: 100
      , publicUrl: "http://t/"
      , hostPath: "/host"
      , party: false
      , vetoes: 3
      }
  }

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

-- | A host whose deck is connected. The state still holds the deck's
-- | socket itself (Types.State.deck), which no test can make, so this
-- | one is a stand-in that nothing here ever touches: the core only
-- | reads `ready`. It goes when the state is split and the socket moves
-- | out of what the core sees.
withDeck :: State -> State
withDeck st = st { deck = Just { socket: unsafeCoerce unit, ready: true } }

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
      asked = step (Told [ "changed: playlist" ]) onQueue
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
      r = step (Answered RCurrent (song 2 "b.flac")) onQueue
      away = step (Answered RCurrent (song 2 "b.flac")) host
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
      check "a cut the deck could not run is a notice" (handed r == [ "fault ACK no such song" ] && not r.changed)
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
      check "saved playlists and their marks are a host's, not a guest's" (handed r == [ "marks", "playlists" ] && null (handed guest))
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
      r = step (FadeStop "3") (withDeck host)
      off = step (FadeStop "99") (withDeck host)
    in
      check "the fade knob's stop is a time, told to the deck; a stop it does not have is nothing" (r.state.kiss.fade == 1500 && toDeck r == [ "fade 1500" ] && not off.changed && null (toDeck off))
  , let
      r = step ModeToggled (withDeck host)
      alone = step ModeToggled (bare { albumMode = true, barTab = TabKiss })
    in
      check "the mode switch asks the deck and waits; with no deck it turns, and the fade tab goes with it" (toDeck r == [ "kissaten 1" ] && not r.state.albumMode && not alone.state.albumMode && alone.state.barTab == TabVolume)
  , let
      st = withDeck host
      r = run [ LevelNamed "40", LevelNamed "41", LevelNamed "55" ] st
      done = settle 10 r
    in
      check "a drag of the level sends the first level named and then the last, not every one between" (toDeck r == [ "level 40" ] && toDeck done == [ "level 40", "level 55" ] && not done.state.volSending && done.state.volDraft == Just 55)
  , let
      r = settle 10 (step (LevelNamed "0") (withDeck host))
      top = settle 10 (step (LevelNamed "140") (withDeck host))
    in
      check "the bar cannot name silence, nor more than the most allowed" (toDeck r == [ "level 1" ] && toDeck top == [ "level 100" ])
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
      st = (withDeck host) { deckLevel = Just { target: 60, sounding: 60, cutting: false } }
      r = settle 10 (run [ LevelFocused, LevelTyped " 0 ", LevelCommitted ] st)
    in
      check "a typed zero is a deliberate silence, and remembers where to come back to" (toDeck r == [ "level 0" ] && r.state.volBeforeMute == Just 60 && isNothing r.state.volText)
  , let
      r = settle 10 (step (LevelNamed "30") bare)
    in
      check "a host with no deck sets MPD's own level" (sent r == [ "setvol 30" ] && null (toDeck r))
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
      busyLib = loaded { lib = Just { socket: unsafeCoerce unit, serial: 1, ready: true, asked: [ RFire ], queued: [], partial: unsafeCoerce unit, block: unsafeCoerce unit } }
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
  ]

main :: Effect Unit
main = case filter (not <<< _.held) cases of
  [] -> pure unit
  failed -> throw ("Core: " <> show (length failed) <> " of " <> show (length cases) <> " cases failed:\n  " <> joinWith "\n  " (map _.name failed))
