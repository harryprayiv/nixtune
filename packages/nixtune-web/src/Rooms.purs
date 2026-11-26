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
module Rooms
  ( open
  , close
  , opened
  , closed
  , received
  , ask
  , bring
  , silence
  , everywhere
  , here
  , linkOf
  , sourceOf
  , parseStatus
  ) where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_, lookup)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String (Pattern(..), indexOf, split, trim)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Foreign (readString)
import Halogen as H
import Halogen.Query.Event as HQE
import Net (socketUrl)
import Types (Action(..), M, RoomLink, RoomStatus, State, View(..), clearConfirmMs)
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window (location)
import Web.Socket.Event.EventTypes as WSE
import Web.Socket.Event.MessageEvent as ME
import Web.Socket.WebSocket as WS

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
open :: forall o m. MonadAff m => M o m Unit
open = do
  st <- H.get
  for_ (st.caps >>= _.multiroom) \mr ->
    for_ mr.peers \p -> when (isNothing (linkOf p.name st)) (connect p.name)

-- | The view closed: the sockets go, and so does whatever they said.
close :: forall o m. MonadAff m => M o m Unit
close = do
  st <- H.get
  for_ st.rooms \k -> liftEffect (WS.close k.socket)
  H.modify_ _ { rooms = [], roomBring = Nothing, roomArmed = Nothing }

-- | This room is reached at the address the page itself came from, so
-- | the panel works however the page was opened. The others are reached
-- | at the host and port they are declared with, which is how this
-- | room's own coordinator reaches them.
connect :: forall o m. MonadAff m => String -> M o m Unit
connect name = do
  st <- H.modify \s -> s { sockets = s.sockets + 1 }
  let
    serial = st.sockets
    peer = st.caps >>= _.multiroom >>= \mr -> Array.find (\p -> p.name == name) mr.peers
  for_ peer \p -> do
    url <-
      if here st == Just name then liftEffect (socketUrl "/room")
      else liftEffect do
        proto <- window >>= location >>= Location.protocol
        pure ((if proto == "https:" then "wss://" else "ws://") <> p.host <> ":" <> show p.port <> "/room")
    socket <- liftEffect (WS.create url [])
    let
      target = WS.toEventTarget socket
    void $ H.subscribe $ HQE.eventListener WSE.onOpen target (const (Just (RoomOpened name serial)))
    void $ H.subscribe $ HQE.eventListener WSE.onClose target (const (Just (RoomClosed name serial)))
    void $ H.subscribe $ HQE.eventListener WSE.onMessage target \ev -> do
      me <- ME.fromEvent ev
      s <- hush (runExcept (readString (ME.data_ me)))
      pure (RoomChunk name serial s)
    H.modify_ \s -> s
      { rooms = Array.snoc (Array.filter (\k -> k.name /= name) s.rooms)
          { name, socket, serial, ready: false, status: Nothing, note: Nothing }
      }

modifyRoom :: forall o m. String -> (RoomLink -> RoomLink) -> M o m Unit
modifyRoom name f = H.modify_ \st -> st { rooms = map (\k -> if k.name == name then f k else k) st.rooms }

-- | The room's link, when the event came from the socket that link is
-- | using and not from one that was replaced.
live :: String -> Int -> State -> Maybe RoomLink
live name serial st = case linkOf name st of
  Just k | k.serial == serial -> Just k
  _ -> Nothing

opened :: forall o m. MonadAff m => String -> Int -> M o m Unit
opened name serial = do
  st <- H.get
  for_ (live name serial st) \k -> do
    modifyRoom name _ { ready = true, note = Nothing }
    liftEffect (WS.sendString k.socket "subscribe")

-- | A room went away, or was never there. Its row says so, and it is
-- | tried again for as long as the view is open.
closed :: forall o m. MonadAff m => String -> Int -> M o m Unit
closed name serial = do
  st <- H.get
  for_ (live name serial st) \_ -> do
    modifyRoom name _ { ready = false, status = Nothing }
    H.liftAff (delay (Milliseconds 5000.0))
    after <- H.get
    when (after.view == Rooms && map _.serial (linkOf name after) == Just serial) (connect name)

-- | One message from a coordinator: a status, or the answer to the last
-- | request made of it.
received :: forall o m. MonadAff m => String -> Int -> String -> M o m Unit
received name serial raw = do
  st <- H.get
  for_ (live name serial st) \_ ->
    for_ (Array.filter (_ /= "") (map trim (split (Pattern "\n") raw))) \line ->
      case parseStatus line of
        Just status -> do
          modifyRoom name _ { status = Just status }
          settleBring
        Nothing -> case String.split (Pattern " ") line of
          [ "ok" ] -> modifyRoom name _ { note = Nothing }
          [ "refused", why ] -> modifyRoom name _ { note = Just (refusal why) }
          _ -> modifyRoom name _ { note = Just line }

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
ask :: forall o m. MonadAff m => String -> String -> M o m Unit
ask name line = do
  st <- H.get
  case linkOf name st of
    Just k | k.ready -> do
      modifyRoom name _ { note = Nothing }
      liftEffect (WS.sendString k.socket line)
    _ -> modifyRoom name _ { note = Just "This room is not reachable, so nothing was sent." }

-- | Bring another room's music here: this room joins what that room is
-- | listening to, and once this room is in the audience that room goes
-- | silent. In that order, so the music is playing here before it stops
-- | there. If this room never joins, the other room is left as it was.
bring :: forall o m. MonadAff m => String -> M o m Unit
bring origin = do
  st <- H.get
  for_ (here st) \me -> for_ (linkOf origin st >>= _.status) \s -> do
    let
      source = sourceOf s
    H.modify_ _ { roomBring = Just { origin, source } }
    ask me ("follow " <> source)
    void $ H.fork do
      H.liftAff (delay (Milliseconds 20000.0))
      waiting <- H.gets _.roomBring
      when (waiting == Just { origin, source }) do
        H.modify_ _ { roomBring = Nothing }
        modifyRoom me _ { note = Just ("This room did not join " <> source <> " in time, so " <> origin <> " was left playing.") }

-- | A status arrived. If a bring is waiting and this room is now in the
-- | source's audience, finish it.
settleBring :: forall o m. MonadAff m => M o m Unit
settleBring = do
  st <- H.get
  for_ st.roomBring \b -> for_ (here st) \me ->
    for_ (linkOf b.source st >>= _.status) \s ->
      when (Array.elem me s.audience) do
        H.modify_ _ { roomBring = Nothing }
        ask b.origin "silence"

-- | Silence a room, in two presses, like every other press on this page
-- | that stops music somebody may be listening to.
silence :: forall o m. MonadAff m => String -> M o m Unit
silence name = do
  st <- H.get
  if map _.room st.roomArmed == Just name then do
    H.modify_ _ { roomArmed = Nothing }
    ask name "silence"
  else do
    let
      press = st.roomTick + 1
    H.modify_ _ { roomArmed = Just { room: name, press }, roomTick = press }
    void $ H.fork do
      H.liftAff (delay (Milliseconds clearConfirmMs))
      H.modify_ \s -> if map _.press s.roomArmed == Just press then s { roomArmed = Nothing } else s

-- | Every other room follows this one.
everywhere :: forall o m. MonadAff m => M o m Unit
everywhere = do
  st <- H.get
  for_ (here st) \me ->
    for_ (Array.filter (\k -> k.name /= me) st.rooms) \k -> ask k.name ("follow " <> me)
