-- | The Rooms view's behaviour: a socket to every declared room's
-- | coordinator while the view is open, what each one says, and the
-- | requests the view's buttons send. RoomsView draws it.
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
-- |
-- | and answers `ok`, `refused <reason>` or `error <text>`. There is no
-- | controller: grouping two rooms is a request to one of them, and the
-- | page can make it of any room because it holds a socket to each.
-- | Nothing here keeps a model of the house. Every row is the last status
-- | its own room pushed.
-- |
-- | Not offered, because the coordinator's wire does not carry them yet:
-- | moving a queue to another room, group volume, and calibration.
-- |
-- | Rules of the core (Flow says what a rule is written with). The
-- | sockets themselves are opened and closed by Main (OpenRoom,
-- | CloseRooms), and a line to a room is a command (ToRoom).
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
  , here
  , linkOf
  , sourceOf
  , parseStatus
  ) where

import Prelude

import Control.Monad.State (gets)
import Data.Array as Array
import Data.Foldable (for_, lookup)
import Data.Int (round)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String (Pattern(..), indexOf, split, trim)
import Data.String as String
import Data.Tuple (Tuple(..))
import Flow (Command(..), Flow, Msg(..), change, emit, later, now)
import Types (RoomLink, RoomStatus, State, View(..), clearConfirmMs)

-- | This room's name, on a host built with multiroom.
here :: State -> Maybe String
here st = st.caps >>= _.multiroom <#> _.room

linkOf :: String -> State -> Maybe RoomLink
linkOf name st = Array.find (\k -> k.name == name) st.rooms

-- | The room whose music a room is playing: the one it follows, or
-- | itself.
sourceOf :: RoomStatus -> String
sourceOf s = if s.intent == "following" then fromMaybe s.room s.source else s.room

-- | The view opened: one socket per declared room.
shown :: Flow Unit
shown = do
  st <- gets _.state
  for_ (st.caps >>= _.multiroom) \mr ->
    for_ mr.peers \p -> when (isNothing (linkOf p.name st)) (emit (OpenRoom p.name))

-- | The view closed: the sockets go, and then whatever they said. In
-- | that order, because the sockets to close are found in the state.
hidden :: Flow Unit
hidden = do
  emit CloseRooms
  now RoomsForgotten

forgotten :: Flow Unit
forgotten = change _ { rooms = [], roomBring = Nothing, roomArmed = Nothing }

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
        Nothing -> case String.split (Pattern " ") line of
          [ "ok" ] -> changeRoom name _ { note = Nothing }
          [ "refused", why ] -> changeRoom name _ { note = Just (refusal why) }
          _ -> changeRoom name _ { note = Just line }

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
      }
  _ -> Nothing
  where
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
  "player-not-ready" -> "The room's player did not come up in time."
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
    later (round clearConfirmMs) (RoomArmDue press)

armDue :: Int -> Flow Unit
armDue press = change \s -> if map _.press s.roomArmed == Just press then s { roomArmed = Nothing } else s

-- | Every other room follows this one.
everywhere :: Flow Unit
everywhere = do
  st <- gets _.state
  for_ (here st) \me ->
    for_ (Array.filter (\k -> k.name /= me) st.rooms) \k -> asked k.name ("follow " <> me)
