-- | The sockets. Three to MPD through websocat, one to nixtune-deck when
-- | the host has one, and one to the YouTube helper. Opening them,
-- | buffering what arrives on them, and remembering what was asked.
-- |
-- | A connection is two records. Its Link is in the page's state: which
-- | socket it is on, whether MPD has greeted, what is waiting. Its Wire
-- | is in the component's wires: the socket and the buffers. This module
-- | is where the two are kept in step; the core reads a Link and never
-- | sees a Wire.
-- |
-- | THE BUFFER IS NOT COMPONENT STATE, and that is the single most
-- | important thing in this module. Halogen renders the whole page
-- | synchronously on every state update whose result is a new value
-- | (Halogen.Aff.Driver.Eval, the State case). A reply to `list artist`
-- | on this library is around ten thousand lines; accumulating those
-- | through the state meant ten thousand renders for one reply, and
-- | opening the Library took the best part of a minute with the player
-- | answering in under a second. The partial tail and the lines of the
-- | reply being collected therefore live in Refs, which are written
-- | through liftEffect and never through modify_, so a whole reply costs
-- | exactly one render: the one that shows the result.
module Net
  ( socketUrl
  , core
  , connect
  , reopen
  , drop
  , liveWire
  , wireOf
  , modifyLink
  , modifyWires
  , connectDeck
  , deckSend
  , connectYoutube
  , helperSend
  , takeLines
  , pushLine
  , takeBlock
  , send
  , sendList
  , sendBatch
  ) where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array (snoc)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), split, stripSuffix)
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Flow (linkOf)
import Foreign (readString)
import Halogen as H
import Halogen.Query.Event as HQE
import Types (Action(..), Conn(..), Link, M, Req(..), State, Wire, Wires)
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window (location)
import Web.Socket.Event.EventTypes as WSE
import Web.Socket.Event.MessageEvent as ME
import Web.Socket.WebSocket as WS

-- | A path on this host as a websocket URL, with the scheme the page was
-- | served over.
socketUrl :: String -> Effect String
socketUrl path = do
  loc <- window >>= location
  proto <- Location.protocol loc
  host <- Location.host loc
  pure ((if proto == "https:" then "wss://" else "ws://") <> host <> path)

-- | The page's state, as it now is.
core :: forall o m. M o m State
core = H.gets _.core

modifyCore :: forall o m. (State -> State) -> M o m Unit
modifyCore f = H.modify_ \w -> w { core = f w.core }

modifyWires :: forall o m. (Wires -> Wires) -> M o m Unit
modifyWires f = H.modify_ \w -> w { wires = f w.wires }

wireOf :: Conn -> Wires -> Maybe Wire
wireOf = case _ of
  Cmd -> _.cmd
  Idle -> _.idle
  Lib -> _.lib

-- | A connection's Link and its Wire, set or cleared together.
setBoth :: forall o m. Conn -> Maybe Link -> Maybe Wire -> M o m Unit
setBoth conn l k = H.modify_ \w -> case conn of
  Cmd -> w { core = w.core { cmd = l }, wires = w.wires { cmd = k } }
  Idle -> w { core = w.core { idle = l }, wires = w.wires { idle = k } }
  Lib -> w { core = w.core { lib = l }, wires = w.wires { lib = k } }

modifyLink :: forall o m. Conn -> (Link -> Link) -> M o m Unit
modifyLink conn f = modifyCore case conn of
  Cmd -> \st -> st { cmd = map f st.cmd }
  Idle -> \st -> st { idle = map f st.idle }
  Lib -> \st -> st { lib = map f st.lib }

connect :: forall o m. MonadAff m => Conn -> M o m Unit
connect conn = do
  w <- H.modify \w -> w { wires = w.wires { opened = w.wires.opened + 1 } }
  let
    serial = w.wires.opened
    path = maybe "/ws" _.websocketPath w.core.caps
  url <- liftEffect (socketUrl path)
  socket <- liftEffect (WS.create url [])
  partial <- liftEffect (Ref.new "")
  block <- liftEffect (Ref.new "")
  let
    target = WS.toEventTarget socket
  void $ H.subscribe $ HQE.eventListener WSE.onOpen target (const (Just (Opened conn serial)))
  void $ H.subscribe $ HQE.eventListener WSE.onClose target (const (Just (Closed conn serial)))
  void $ H.subscribe $ HQE.eventListener WSE.onMessage target \ev -> do
    me <- ME.fromEvent ev
    s <- hush (runExcept (readString (ME.data_ me)))
    pure (Chunk conn serial s)
  setBoth conn (Just { serial, ready: false, asked: [], queued: [] }) (Just { socket, serial, partial, block })

-- | This connection's socket and buffers, when the event that arrived
-- | came from the socket the connection is actually using.
liveWire :: Conn -> Int -> Wires -> Maybe Wire
liveWire conn serial wires = case wireOf conn wires of
  Just k | k.serial == serial -> Just k
  _ -> Nothing

-- | Forget a connection whose socket has closed.
drop :: forall o m. Conn -> M o m Unit
drop conn = setBoth conn Nothing Nothing

-- | Drop a connection and open another in its place.
-- |
-- | MPD has no way to cancel a command it has started, and it answers one
-- | command at a time per connection in the order they arrived. So a
-- | click that lands while a large listing is in flight waits for that
-- | listing, and then for everything queued behind it, before the player
-- | even reads what the click asked for. Closing the socket is the
-- | cancel: the replies to the work nobody wants any more are never
-- | delivered, and what the click asked for goes out on a connection with
-- | nothing in front of it. Requests made before the new socket has
-- | greeted are held by `send` and flushed by the greeting, so nothing is
-- | lost in the gap.
reopen :: forall o m. MonadAff m => Conn -> M o m Unit
reopen conn = do
  wires <- H.gets _.wires
  for_ (wireOf conn wires) \k -> liftEffect (WS.close k.socket)
  drop conn
  connect conn

-- | The deck's socket (nix/module/volume.nix, packages/nixtune-deck).
-- | The page says what it wants on it: a level, a cut, a hold, Kissaten
-- | mode's settings. The deck says where the level is and what the
-- | settings are, to every page, and that is what the bar shows.
connectDeck :: forall o m. MonadAff m => String -> M o m Unit
connectDeck path = do
  url <- liftEffect (socketUrl path)
  socket <- liftEffect (WS.create url [])
  let
    target = WS.toEventTarget socket
  void $ H.subscribe $ HQE.eventListener WSE.onOpen target (const (Just DeckOpened))
  void $ H.subscribe $ HQE.eventListener WSE.onClose target (const (Just DeckClosed))
  void $ H.subscribe $ HQE.eventListener WSE.onMessage target \ev -> do
    me <- ME.fromEvent ev
    s <- hush (runExcept (readString (ME.data_ me)))
    pure (DeckChunk s)
  H.modify_ \w -> w { core = w.core { deck = Just { ready: false } }, wires = w.wires { deck = Just socket } }

-- | One line to the deck, when it is there to hear it.
deckSend :: forall o m. MonadAff m => String -> M o m Unit
deckSend line = do
  w <- H.get
  for_ w.wires.deck \socket -> when (maybe false _.ready w.core.deck) (liftEffect (WS.sendString socket line))

-- | The YouTube helper's socket. The helper says when a fetch starts,
-- | when the track is in the queue, and why when it is not.
connectYoutube :: forall o m. MonadAff m => String -> M o m Unit
connectYoutube path = do
  url <- liftEffect (socketUrl path)
  socket <- liftEffect (WS.create url [])
  let
    target = WS.toEventTarget socket
  void $ H.subscribe $ HQE.eventListener WSE.onOpen target (const (Just YtOpened))
  void $ H.subscribe $ HQE.eventListener WSE.onClose target (const (Just YtClosed))
  void $ H.subscribe $ HQE.eventListener WSE.onMessage target \ev -> do
    me <- ME.fromEvent ev
    s <- hush (runExcept (readString (ME.data_ me)))
    pure (YtChunk s)
  H.modify_ \w -> w { core = w.core { ytLink = Just { ready: false } }, wires = w.wires { helper = Just socket } }

-- | One line to the helper, when it is there to hear it.
helperSend :: forall o m. MonadAff m => String -> M o m Unit
helperSend line = do
  w <- H.get
  for_ w.wires.helper \socket -> when (maybe false _.ready w.core.ytLink) (liftEffect (WS.sendString socket line))

-- | What one message off the wire turns into: the complete lines it
-- | finished, with the unfinished tail left in the Ref for the next one.
-- |
-- | websocat frames by TCP read and not by line, so a message may carry
-- | several lines, part of one, or the end of one and the start of
-- | another. Only the tail is ever re-split, so this stays linear in the
-- | size of the reply however it is chopped up.
takeLines :: Wire -> String -> Effect (Array String)
takeLines k raw = do
  held <- Ref.read k.partial
  let
    pieces = split (Pattern "\n") (held <> raw)
    complete = fromMaybe [] (Array.init pieces)
  Ref.write (fromMaybe "" (Array.last pieces)) k.partial
  pure (Array.filter (_ /= "") (map (\l -> fromMaybe l (stripSuffix (Pattern "\r") l)) complete))

-- | Add one line to the reply being collected. A string grows in place in
-- | every engine this runs on, where an array would be copied whole for
-- | every line of a ten thousand line reply.
pushLine :: Wire -> String -> Effect Unit
pushLine k l = Ref.modify_ (_ <> l <> "\n") k.block

-- | The reply that just ended, as its lines, and the buffer emptied ready
-- | for the next one.
takeBlock :: Wire -> Effect (Array String)
takeBlock k = do
  text <- Ref.read k.block
  Ref.write "" k.block
  pure (Array.filter (_ /= "") (split (Pattern "\n") text))

-- | A connection's Link and Wire, when it has both.
both :: forall o m. Conn -> M o m (Maybe { link :: Link, wire :: Wire })
both conn = do
  w <- H.get
  pure ({ link: _, wire: _ } <$> linkOf conn w.core <*> wireOf conn w.wires)

-- | One line to MPD, on the connection that owns that kind of work. The
-- | request joins that connection's own queue, so its reply is read
-- | against it and not against something another connection asked for.
-- | The idle connection sends only `idle` and keeps no queue.
send :: forall o m. MonadAff m => Conn -> Req -> String -> M o m Unit
send conn req line = do
  got <- both conn
  for_ got \k ->
    -- Not greeted yet: hold it, and the greeting flushes what has
    -- piled up.
    if not k.link.ready then modifyLink conn \l -> l { queued = snoc l.queued { req, line } }
    else do
      liftEffect (WS.sendString k.wire.socket line)
      when (conn /= Idle) (modifyLink conn \l -> l { asked = snoc l.asked req })

-- | Several commands as one MPD command list: applied in order as a
-- | unit, answered with one OK or the first ACK, and reported to every
-- | listener as one change. Queueing an album a track at a time made MPD
-- | announce a new queue once per track, and every page watching the
-- | queue read it back that many times.
-- |
-- | One request joins the connection's queue for the whole list, which
-- | is what MPD answers. A connection that has not greeted yet gets the
-- | commands singly through `send`, which holds them; the list is an
-- | economy and not a different meaning.
sendList :: forall o m. MonadAff m => Conn -> Array String -> M o m Unit
sendList conn lines = case lines of
  [] -> pure unit
  [ one ] -> send conn RFire one
  _ -> do
    got <- both conn
    case got of
      Just k | k.link.ready -> do
        liftEffect do
          WS.sendString k.wire.socket "command_list_begin"
          for_ lines (WS.sendString k.wire.socket)
          WS.sendString k.wire.socket "command_list_end"
        modifyLink conn \l -> l { asked = snoc l.asked RFire }
      _ -> for_ lines (send conn RFire)

-- | One command list whose one reply answers a request, with each
-- | command's reply marked off (`ok`) or not. Written only when the
-- | connection has greeted; the rule that asked has checked that too.
sendBatch :: forall o m. MonadAff m => Conn -> Req -> Boolean -> Array String -> M o m Unit
sendBatch conn req ok lines = do
  got <- both conn
  for_ got \k -> when k.link.ready do
    liftEffect do
      WS.sendString k.wire.socket (if ok then "command_list_ok_begin" else "command_list_begin")
      for_ lines (WS.sendString k.wire.socket)
      WS.sendString k.wire.socket "command_list_end"
    modifyLink conn \l -> l { asked = snoc l.asked req }
