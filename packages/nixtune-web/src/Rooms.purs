-- | The Rooms view's behaviour: a socket to every declared room's
-- | coordinator and one to its deck while the view is open, what each
-- | says, and the requests the view's buttons, faders and calibration
-- | send. RoomsView draws it.
-- |
-- | A room's coordinator is nixtune-room, reached through that room's
-- | own nginx at /room. It speaks one line per websocket message
-- | (nixtune-room's Wire module is the reference):
-- |
-- |   subscribe            a status line now, then one per change
-- |   follow <room>        this room's speaker plays that room's music
-- |   own                  this room's speaker plays this room's music
-- |   silence              this room's speaker plays nothing
-- |   pin <room> | unpin   where the group's timing is centred
-- |   calibrate <focus> <room> <ms> | calibrate off
-- |                        the click track to two rooms of a group
-- |   clock                the leader's clock, which the clicks are on
-- |
-- | and answers `ok`, `refused <reason>` or `error <text>`. There is no
-- | controller: grouping two rooms is a request to one of them, and the
-- | page can make it of any room because it holds a socket to each.
-- | Nothing here keeps a model of the house. Every row is the last status
-- | its own room pushed.
-- |
-- | A ROOM'S LEVEL is its own deck's, alone or in a group, so each row's
-- | fader talks to that room's deck (nixtune-deck, at that room's
-- | /volume): `level N` out, and `level T S C` back, which is what the
-- | fader shows. While a hand is on a fader it shows what the hand asks
-- | for, so the deck's echo does not pull it about.
-- |
-- | CALIBRATION is asked of the group's leader, with this room as the
-- | room the listener stands in. The leader sends this room and one
-- | other a click track, the other's clicks leaving its speakers the
-- | slider's milliseconds before this room's, and the listener moves the
-- | slider until the two are heard as one. The clicks are laid on the
-- | leader's clock, at its whole multiples of the period, so a page that
-- | knows how far its own clock is from the leader's (the `clock`
-- | exchange that took the least time) can draw each room's click as it
-- | sounds: the bouncing balls. It is asked for again every few seconds
-- | for as long as it is wanted, and the leader ends it by itself when
-- | the asking stops.
-- |
-- | Not offered, because the coordinator's wire does not carry it yet:
-- | moving a queue to another room.
-- |
-- | Rules of the core (Flow says what a rule is written with). The
-- | sockets themselves are opened and closed by Main (OpenRoom,
-- | OpenRoomDeck, CloseRooms), and a line to a room is a command (ToRoom,
-- | ToRoomDeck). Main reads the clock; no rule does.
module Rooms
  ( shown
  , hidden
  , forgotten
  , up
  , down
  , retry
  , said
  , asked
  , brought
  , bringDue
  , silenced
  , armDue
  , everywhere
  , deckUp
  , deckDown
  , deckRetry
  , deckSaid
  , levelMoved
  , levelSettled
  , calBegan
  , calMoved
  , calNudged
  , calEnded
  , calBeat
  , clock
  , here
  , linkOf
  , sourceOf
  , leaderOf
  , groupOf
  , ballDelay
  , parseStatus
  ) where

import Prelude

import Control.Monad.State (gets)
import Data.Array as Array
import Data.Foldable (for_, lookup)
import Data.Int (fromString, round) as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Number (abs, floor, fromString) as Number
import Data.String (Pattern(..), indexOf, split, trim)
import Data.String as String
import Data.Tuple (Tuple(..))
import Flow (Command(..), Flow, Msg(..), change, emit, later, now)
import Types (RoomCal, RoomLink, RoomStatus, State, View(..), calLeast, calMost, clearConfirmMs, clickMs)

-- | This room's name, on a host built with multiroom.
here :: State -> Maybe String
here st = st.caps >>= _.multiroom <#> _.room

linkOf :: String -> State -> Maybe RoomLink
linkOf name st = Array.find (\k -> k.name == name) st.rooms

-- | The room whose music a room is playing: the one it follows, or
-- | itself.
sourceOf :: RoomStatus -> String
sourceOf s = if s.intent == "following" then fromMaybe s.room s.source else s.room

-- | The leader of the group this room is playing in: the room it
-- | follows, or itself.
leaderOf :: State -> Maybe String
leaderOf st = here st >>= \me -> linkOf me st >>= _.status <#> sourceOf

-- | The rooms sounding in this room's group, this room among them: the
-- | leader when its own speaker plays its stream, and everyone it feeds.
-- | Empty when this room plays alone.
groupOf :: State -> Array String
groupOf st = case leaderOf st >>= \g -> linkOf g st >>= _.status of
  Just s | not (Array.null s.audience) -> (if s.path == "own-server" then [ s.room ] else []) <> s.audience
  _ -> []

-- | The view opened: a socket to every declared room's coordinator, and
-- | one to its deck.
shown :: Flow Unit
shown = do
  st <- gets _.state
  for_ (st.caps >>= _.multiroom) \mr ->
    for_ mr.peers \p -> when (isNothing (linkOf p.name st)) do
      emit (OpenRoom p.name)
      emit (OpenRoomDeck p.name)

-- | The view closed: a calibration this page was running is ended, the
-- | sockets go, which is Main's to do since it holds them, and then
-- | whatever they said.
hidden :: Flow Unit
hidden = do
  st <- gets _.state
  when (isJust st.roomCal) (for_ (leaderOf st) \g -> tell g "calibrate off")
  emit CloseRooms
  now RoomsForgotten

forgotten :: Flow Unit
forgotten = change _ { rooms = [], roomBring = Nothing, roomArmed = Nothing, roomCal = Nothing }

changeRoom :: String -> (RoomLink -> RoomLink) -> Flow Unit
changeRoom name f = change \st -> st { rooms = map (\k -> if k.name == name then f k else k) st.rooms }

-- | The room's link, when the event came from the socket that link is
-- | using and not from one that was replaced.
live :: String -> Int -> State -> Maybe RoomLink
live name serial st = case linkOf name st of
  Just k | k.serial == serial -> Just k
  _ -> Nothing

up :: String -> Int -> Flow Unit
up name serial = do
  st <- gets _.state
  for_ (live name serial st) \_ -> do
    changeRoom name _ { ready = true, note = Nothing }
    emit (ToRoom name "subscribe")

-- | A room went away, or was never there. Its row says so, and it is
-- | tried again after five seconds for as long as the view is open.
down :: String -> Int -> Flow Unit
down name serial = do
  st <- gets _.state
  for_ (live name serial st) \_ -> do
    changeRoom name _ { ready = false, status = Nothing }
    -- A calibration cannot outlive the leader it was asked of.
    when (leaderOf st == Just name || here st == Just name) (change _ { roomCal = Nothing })
    later 5000 (RoomRetry name serial)

retry :: String -> Int -> Flow Unit
retry name serial = do
  st <- gets _.state
  when (st.view == Rooms && map _.serial (linkOf name st) == Just serial) (emit (OpenRoom name))

-- | One message from a coordinator: a status, or the answer to the last
-- | request made of it.
said :: String -> Int -> String -> Flow Unit
said name serial raw = do
  st <- gets _.state
  for_ (live name serial st) \_ ->
    for_ (Array.filter (_ /= "") (map trim (split (Pattern "\n") raw))) \line ->
      case parseStatus line of
        Just status -> do
          changeRoom name _ { status = Just status }
          settleBring
          settleCal name status
        Nothing -> case String.split (Pattern " ") line of
          [ "ok" ] -> changeRoom name _ { note = Nothing }
          [ "refused", why ] -> do
            changeRoom name _ { note = Just (refusal why) }
            -- A calibration the leader would not start is not running.
            cur <- gets _.state
            when (leaderOf cur == Just name && map _.seen cur.roomCal == Just false) (change _ { roomCal = Nothing })
          _ -> changeRoom name _ { note = Just line }

-- | The leader's status against the calibration this page is running:
-- | once the leader has said it is calibrating, its saying it no longer
-- | is (a room left, or the leader ended it) ends it here as well.
settleCal :: String -> RoomStatus -> Flow Unit
settleCal name status = do
  st <- gets _.state
  when (leaderOf st == Just name) $ for_ st.roomCal \c ->
    case status.calibrating of
      Just _ -> unless c.seen (change _ { roomCal = Just c { seen = true } })
      Nothing -> when c.seen (change _ { roomCal = Nothing })

-- | A status line: "status room=kitchen intent=own source=- ...". A dash
-- | is an absent room or an empty list.
parseStatus :: String -> Maybe RoomStatus
parseStatus line = case Array.uncons (String.split (Pattern " ") line) of
  Just { head: "status", tail } -> do
    let
      kv = Array.mapMaybe field tail
      one k = lookup k kv >>= \v -> if v == "-" then Nothing else Just v
      many k = case lookup k kv of
        Just v | v /= "-" -> split (Pattern ",") v
        _ -> []
    room <- lookup "room" kv
    intent <- lookup "intent" kv
    path <- lookup "path" kv
    pure
      { room
      , intent
      , source: one "source"
      , audience: many "audience"
      , suspended: many "suspended"
      , path
      , interruptedBy: one "interrupted-by"
      , focus: one "focus"
      , calibrating: one "calibrating" >>= calibration
      }
  _ -> Nothing
  where
  -- "kitchen:lab:12", and under zero when the room named first is the
  -- late one.
  calibration v = case split (Pattern ":") v of
    [ focus, room, ms ] -> Int.fromString ms <#> \travel -> { focus, room, travel }
    _ -> Nothing
  field f = case indexOf (Pattern "=") f of
    Just i -> Just (Tuple (String.take i f) (String.drop (i + 1) f))
    Nothing -> Nothing

-- | Why a coordinator said no, in words.
refusal :: String -> String
refusal = case _ of
  "unknown-room" -> "That room is not one this room knows."
  "self" -> "A room cannot follow itself."
  "interrupted" -> "Something else has this room's speaker right now (AirPlay or UPnP). Try again when it stops."
  "busy" -> "The room is in the middle of another change. Try again in a moment."
  "player-not-ready" -> "The leader reached this room's player, and the player never said it was ready to play."
  "player-unreachable" -> "Nothing answers on this room's player port. Its nixtune-player service is not running, or is still waiting for its sound card."
  "player-unpaired" -> "This room's player turned the leader's keys away. The two rooms' multiroom secrets do not match."
  "not-in-group" -> "Both rooms have to be playing in this group before they can be calibrated."
  "source-unreachable" -> "The room it would follow cannot be reached."
  other -> "Refused: " <> other

-- | One request to one room's coordinator.
asked :: String -> String -> Flow Unit
asked name line = do
  st <- gets _.state
  case linkOf name st of
    Just k | k.ready -> do
      changeRoom name _ { note = Nothing }
      emit (ToRoom name line)
    _ -> changeRoom name _ { note = Just "This room is not reachable, so nothing was sent." }

-- | Bring another room's music here: this room joins what that room is
-- | listening to, and once this room is in the audience that room goes
-- | silent. In that order, so the music is playing here before it stops
-- | there. If this room has not joined after twenty seconds, the other
-- | room is left as it was (bringDue).
brought :: String -> Flow Unit
brought origin = do
  st <- gets _.state
  for_ (here st) \me -> for_ (linkOf origin st >>= _.status) \s -> do
    let
      source = sourceOf s
    change _ { roomBring = Just { origin, source } }
    asked me ("follow " <> source)
    later 20000 (BringDue origin source)

bringDue :: String -> String -> Flow Unit
bringDue origin source = do
  st <- gets _.state
  when (st.roomBring == Just { origin, source }) do
    change _ { roomBring = Nothing }
    for_ (here st) \me ->
      changeRoom me _ { note = Just ("This room did not join " <> source <> " in time, so " <> origin <> " was left playing.") }

-- | A status arrived. If a bring is waiting and this room is now in the
-- | source's audience, finish it.
settleBring :: Flow Unit
settleBring = do
  st <- gets _.state
  for_ st.roomBring \b -> for_ (here st) \me ->
    for_ (linkOf b.source st >>= _.status) \s ->
      when (Array.elem me s.audience) do
        change _ { roomBring = Nothing }
        asked b.origin "silence"

-- | A line to a room's coordinator that is no button's request: sent if
-- | the room can hear it, and the row's note left as it is.
tell :: String -> String -> Flow Unit
tell name line = do
  st <- gets _.state
  when (map _.ready (linkOf name st) == Just true) (emit (ToRoom name line))

-- ---------------------------------------------------------------------
-- A room's level
-- ---------------------------------------------------------------------

-- | The room's link, when the event came from the deck socket that link
-- | is using.
liveDeck :: String -> Int -> State -> Maybe RoomLink
liveDeck name serial st = case linkOf name st of
  Just k | k.deckSerial == serial -> Just k
  _ -> Nothing

deckUp :: String -> Int -> Flow Unit
deckUp name serial = do
  st <- gets _.state
  for_ (liveDeck name serial st) \_ -> changeRoom name _ { deckReady = true }

-- | A room's deck went away, or the room has none. Its fader goes, and
-- | it is tried again after five seconds for as long as the view is open.
deckDown :: String -> Int -> Flow Unit
deckDown name serial = do
  st <- gets _.state
  for_ (liveDeck name serial st) \_ -> do
    changeRoom name _ { deckReady = false, level = Nothing, wanted = Nothing }
    later 5000 (RoomDeckRetry name serial)

deckRetry :: String -> Int -> Flow Unit
deckRetry name serial = do
  st <- gets _.state
  when (st.view == Rooms && map _.deckSerial (linkOf name st) == Just serial) (emit (OpenRoomDeck name))

-- | What a room's deck said. Only its level is this view's: the level
-- | asked for, which is where the room is going.
deckSaid :: String -> Int -> String -> Flow Unit
deckSaid name serial raw = do
  st <- gets _.state
  for_ (liveDeck name serial st) \_ ->
    for_ (map trim (split (Pattern "\n") raw)) \line ->
      case String.split (Pattern " ") line of
        [ "level", target, _, _ ] -> for_ (Int.fromString target) \t -> changeRoom name _ { level = Just t }
        _ -> pure unit

-- | A room's fader moved under a hand: that room's deck is asked for the
-- | level, and the fader shows what was asked for until it is let go.
levelMoved :: String -> String -> Flow Unit
levelMoved name raw = do
  st <- gets _.state
  for_ (linkOf name st) \k -> for_ (Int.fromString raw) \v -> do
    let
      n = max 0 (min 100 v)
    changeRoom name _ { wanted = Just n }
    when k.deckReady (emit (ToRoomDeck name ("level " <> show n)))

levelSettled :: String -> Flow Unit
levelSettled name = changeRoom name _ { wanted = Nothing }

-- ---------------------------------------------------------------------
-- Calibration
-- ---------------------------------------------------------------------

-- | How often a running calibration is asked for again. The leader ends
-- | one that has not been asked for in twenty seconds.
calBeatMs :: Int
calBeatMs = 4000

calLine :: String -> RoomCal -> String
calLine me c = "calibrate " <> me <> " " <> c.other <> " " <> show c.travel

-- | Begin, with this room as the room the listener stands in. If the
-- | leader is already calibrating these two rooms (another page began
-- | it), its travel time is taken up; otherwise the slider starts at 0.
calBegan :: String -> Number -> Flow Unit
calBegan other at = do
  st <- gets _.state
  for_ (here st) \me -> for_ (leaderOf st) \g -> do
    let
      running = linkOf g st >>= _.status >>= _.calibrating
      travel = case running of
        Just r | r.focus == me && r.room == other -> r.travel
        _ -> 0
      beat = st.roomTick + 1
      c = { other, travel, offset: Nothing, took: 0.0, stamp: at, beat, seen: false }
    change _ { roomCal = Just c, roomTick = beat }
    asked g (calLine me c)
    emit (AskClock g)
    later calBeatMs (RoomCalBeat beat)

-- | The slider moved, or was nudged: the other room's clicks move at the
-- | next click, and the balls are set going afresh with them.
calMoved :: String -> Number -> Flow Unit
calMoved raw at = for_ (Int.fromString raw) \v -> calTo (const v) at

calNudged :: Int -> Number -> Flow Unit
calNudged by at = calTo (_ + by) at

calTo :: (Int -> Int) -> Number -> Flow Unit
calTo f at = do
  st <- gets _.state
  for_ st.roomCal \c0 -> for_ (here st) \me -> for_ (leaderOf st) \g -> do
    let
      c = c0 { travel = max calLeast (min calMost (f c0.travel)), stamp = at }
    when (c.travel /= c0.travel) do
      change _ { roomCal = Just c }
      tell g (calLine me c)

calEnded :: Flow Unit
calEnded = do
  st <- gets _.state
  when (isJust st.roomCal) do
    change _ { roomCal = Nothing }
    for_ (leaderOf st) \g -> tell g "calibrate off"

-- | The keep-alive's turn: ask again, and ask the clock again, since two
-- | clocks drift. An exchange counts for a little less each time, so a
-- | later one as quick as the best replaces it.
calBeat :: Int -> Flow Unit
calBeat beat = do
  st <- gets _.state
  for_ st.roomCal \c -> when (c.beat == beat) $ for_ (here st) \me -> for_ (leaderOf st) \g -> do
    change _ { roomCal = Just c { took = c.took + 2.0 } }
    tell g (calLine me c)
    emit (AskClock g)
    later calBeatMs (RoomCalBeat beat)

-- | The leader's clock: asked at one moment on this page's clock and
-- | answered at another, both in ms, with the leader's own reading in
-- | microseconds. The reading was taken about half way between, so that
-- | is where it is placed; the quicker the exchange, the less that can
-- | be wrong by, so the quickest one is kept. The balls are set going
-- | afresh only when what is known moved by more than a frame or so.
clock :: String -> Int -> Number -> Number -> String -> Flow Unit
clock name serial askedAt gotAt raw = do
  st <- gets _.state
  for_ (live name serial st) \_ -> when (leaderOf st == Just name) $ for_ st.roomCal \c ->
    case String.split (Pattern " ") (trim raw) of
      [ "clock", micros ] -> for_ (Number.fromString micros) \m -> do
        let
          took = gotAt - askedAt
          offset = (askedAt + gotAt) / 2.0 - m / 1000.0
          better = isNothing c.offset || took <= c.took
          moved = case c.offset of
            Just o -> Number.abs (o - offset) > 4.0
            Nothing -> true
        when (took >= 0.0 && better) do
          if moved then change _ { roomCal = Just c { offset = Just offset, took = took, stamp = gotAt } }
          else change _ { roomCal = Just c { took = took } }
      _ -> pure unit

-- | The delay to give a ball's animation so that it lands with its
-- | room's click: under zero, which starts the animation part of the way
-- | through. A click leaves the listener's room's speakers at the
-- | leader's whole multiples of the period, and another room's `lead`
-- | ms before that. `stamp` is when the ball is set going and `offset`
-- | is this page's clock minus the leader's, both in ms.
ballDelay :: Number -> Number -> Number -> Number
ballDelay stamp offset lead = negate (a - clickMs * Number.floor (a / clickMs))
  where
  a = stamp - offset + lead

-- | Silence a room, in two presses, like every other press on this page
-- | that stops music somebody may be listening to.
silenced :: String -> Flow Unit
silenced name = do
  st <- gets _.state
  if map _.room st.roomArmed == Just name then do
    change _ { roomArmed = Nothing }
    asked name "silence"
  else do
    let
      press = st.roomTick + 1
    change _ { roomArmed = Just { room: name, press }, roomTick = press }
    later (Int.round clearConfirmMs) (RoomArmDue press)

armDue :: Int -> Flow Unit
armDue press = change \s -> if map _.press s.roomArmed == Just press then s { roomArmed = Nothing } else s

-- | Every other room follows this one.
everywhere :: Flow Unit
everywhere = do
  st <- gets _.state
  for_ (here st) \me ->
    for_ (Array.filter (\k -> k.name /= me) st.rooms) \k -> asked k.name ("follow " <> me)
