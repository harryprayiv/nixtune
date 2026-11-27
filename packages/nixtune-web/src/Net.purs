-- | The sockets. Three to MPD through websocat, and one to the volume
-- | helper when the host has one. Opening them, buffering what arrives on
-- | them, remembering what was asked, and the handful of requests the
-- | rest of the page sends by name.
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
module Net where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array (snoc)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), split, stripSuffix)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Foreign (readString)
import Halogen as H
import Halogen.Query.Event as HQE
import Mpd as Mpd
import Types (Action(..), Conn(..), Link, M, Req(..), SoftPhase(..), State, softAckFor, softHoldFor, softRiseMs)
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

connect :: forall o m. MonadAff m => Conn -> M o m Unit
connect conn = do
  st <- H.modify \s -> s { sockets = s.sockets + 1 }
  let
    serial = st.sockets
    path = maybe "/ws" _.websocketPath st.caps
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
  setLink conn (Just { socket, serial, ready: false, asked: [], queued: [], partial, block })

-- | This connection's socket, when the event that arrived came from the
-- | socket the connection is actually using.
liveLink :: Conn -> Int -> State -> Maybe Link
liveLink conn serial st = case linkOf conn st of
  Just k | k.serial == serial -> Just k
  _ -> Nothing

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
  st <- H.get
  for_ (linkOf conn st) \k -> liftEffect (WS.close k.socket)
  setLink conn Nothing
  connect conn
  where
  for_ m f = maybe (pure unit) f m

-- | Is this connection waiting on anything. A click only has to cancel
-- | when there is something to cancel.
busy :: Conn -> State -> Boolean
busy conn st = case linkOf conn st of
  Just k -> not (Array.null k.asked) || not (Array.null k.queued)
  Nothing -> false

-- | The volume socket. It carries one line per change of level, and the
-- | requests that ease the level around a change of what is playing
-- | (softly, below). The level the page SHOWS still comes from MPD, which
-- | reports the mixer whoever moved it; what is read off this socket is
-- | only the helper saying an ease has finished.
connectVolume :: forall o m. MonadAff m => String -> M o m Unit
connectVolume path = do
  url <- liftEffect (socketUrl path)
  socket <- liftEffect (WS.create url [])
  let
    target = WS.toEventTarget socket
  void $ H.subscribe $ HQE.eventListener WSE.onOpen target (const (Just VolOpened))
  void $ H.subscribe $ HQE.eventListener WSE.onClose target (const (Just VolClosed))
  void $ H.subscribe $ HQE.eventListener WSE.onMessage target \ev -> do
    me <- ME.fromEvent ev
    s <- hush (runExcept (readString (ME.data_ me)))
    pure (VolChunk s)
  H.modify_ _ { volLink = Just { socket, ready: false } }

-- ---------------------------------------------------------------------
-- Nothing starts or stops at full level
--
-- MPD cuts. A skip, a pause, a seek and a new queue each end the sound
-- mid-waveform and begin the next at full level, and it has no fade for
-- any of them. So a command that changes what is audible is not sent
-- bare. The page asks the helper on the player to ease the level down
-- (nix/module/volume.nix), sends the command into the silence, and asks
-- for the level back when MPD reports the player has changed:
--
--   softly lines   phase Dipping   "dip", or "hush" when nothing is
--                                  playing and the level can simply be
--                                  put down
--   the helper says "ok dip", or softAckMs passes
--   softGo         phase Dipped    the lines, as one command list
--   MPD reports `player`, or softRiseMs passes
--   softRise       phase Level     "rise"
--
-- The eases themselves run on the player, so a phone that locks half way
-- through one cannot leave the room silent: the helper brings the level
-- back by itself when a page that dipped goes quiet or goes away.
--
-- More requests while one is under way join it. While dipping they wait
-- with the first; while dipped they are sent at once, into the same
-- silence, and the rise waits again. Three skips in a second are one dip
-- and one rise.
--
-- A host with no helper (the null output) gets the commands as they are.

-- | Send commands that change what is audible, eased.
softly :: forall o m. MonadAff m => Array String -> M o m Unit
softly lines = do
  st <- H.get
  case st.volLink of
    Just k | k.ready -> do
      let
        token = st.soft.token + 1
        level = case st.soft.level of
          Just l -> Just l
          Nothing -> st.status.volume
      case st.soft.phase of
        Dipped -> do
          H.modify_ _ { soft = st.soft { token = token } }
          -- Said again so the helper knows this page is still there: it
          -- brings the level back by itself when a page that dipped has
          -- been silent for a few seconds, and a long scrub is longer.
          liftEffect (WS.sendString k.socket "dip")
          sendList Cmd lines
          softTimer softRiseMs token softRise
        _ -> do
          H.modify_ _ { soft = { phase: Dipping, waiting: Array.snoc st.soft.waiting lines, token, level } }
          when (st.soft.phase == Level) $
            liftEffect (WS.sendString k.socket (if st.status.state == Mpd.Playing then "dip" else "hush"))
          softTimer (softAckFor st) token softGo
    _ -> sendList Cmd lines

-- | The level is down, or has had long enough to be.
softGo :: forall o m. MonadAff m => M o m Unit
softGo = do
  st <- H.get
  when (st.soft.phase == Dipping) do
    H.modify_ _ { soft = st.soft { phase = Dipped, waiting = [] } }
    Array.foldM (\_ ls -> sendList Cmd ls) unit st.soft.waiting
    softTimer softRiseMs st.soft.token softRise

-- | MPD has reported the player changed, or has had long enough to. The
-- | level comes back. The bar keeps showing the level it is coming back
-- | to until the ease is over (softDone).
softRise :: forall o m. MonadAff m => M o m Unit
softRise = do
  st <- H.get
  when (st.soft.phase == Dipped) do
    H.modify_ _ { soft = st.soft { phase = Level } }
    for_ st.volLink \k -> when k.ready (liftEffect (WS.sendString k.socket "rise"))
    softTimer (softHoldFor st) st.soft.token softDone

softDone :: forall o m. MonadAff m => M o m Unit
softDone = H.modify_ \st ->
  if st.soft.phase == Level then st { soft = st.soft { level = Nothing } } else st

-- | The helper's socket went away mid-ease. The helper brings the level
-- | back on its own; the page sends what was waiting and stops holding.
softAbandon :: forall o m. MonadAff m => M o m Unit
softAbandon = do
  st <- H.get
  H.modify_ _ { soft = { phase: Level, waiting: [], token: st.soft.token + 1, level: Nothing } }
  Array.foldM (\_ ls -> sendList Cmd ls) unit st.soft.waiting

-- | Run a step after a while, unless a newer request has taken over in
-- | the meantime.
softTimer :: forall o m. MonadAff m => Number -> Int -> M o m Unit -> M o m Unit
softTimer ms token step = void $ H.fork do
  H.liftAff (delay (Milliseconds ms))
  now <- H.gets _.soft.token
  when (now == token) step

-- | The YouTube helper's socket. Unlike the volume socket its replies
-- | are read: the helper says when a fetch starts, when the track is in
-- | the queue, and why when it is not.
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
  H.modify_ _ { ytLink = Just { socket, ready: false } }

linkOf :: Conn -> State -> Maybe Link
linkOf = case _ of
  Cmd -> _.cmd
  Idle -> _.idle
  Lib -> _.lib

setLink :: forall o m. Conn -> Maybe Link -> M o m Unit
setLink conn l = H.modify_ $ case conn of
  Cmd -> _ { cmd = l }
  Idle -> _ { idle = l }
  Lib -> _ { lib = l }

modifyLink :: forall o m. Conn -> (Link -> Link) -> M o m Unit
modifyLink conn f = H.modify_ $ case conn of
  Cmd -> \st -> st { cmd = map f st.cmd }
  Idle -> \st -> st { idle = map f st.idle }
  Lib -> \st -> st { lib = map f st.lib }

-- | What one message off the wire turns into: the complete lines it
-- | finished, with the unfinished tail left in the Ref for the next one.
-- |
-- | websocat frames by TCP read and not by line, so a message may carry
-- | several lines, part of one, or the end of one and the start of
-- | another. Only the tail is ever re-split, so this stays linear in the
-- | size of the reply however it is chopped up.
takeLines :: Link -> String -> Effect (Array String)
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
pushLine :: Link -> String -> Effect Unit
pushLine k l = Ref.modify_ (_ <> l <> "\n") k.block

-- | The reply that just ended, as its lines, and the buffer emptied ready
-- | for the next one.
takeBlock :: Link -> Effect (Array String)
takeBlock k = do
  text <- Ref.read k.block
  Ref.write "" k.block
  pure (Array.filter (_ /= "") (split (Pattern "\n") text))

-- | One line to MPD, on the connection that owns that kind of work. The
-- | request joins that connection's own queue, so its reply is read
-- | against it and not against something another connection asked for.
-- | The idle connection sends only `idle` and keeps no queue.
send :: forall o m. MonadAff m => Conn -> Req -> String -> M o m Unit
send conn req line = do
  st <- H.get
  case linkOf conn st of
    -- Not greeted yet: hold it rather than drop it, and the greeting
    -- flushes what has piled up.
    Just k | not k.ready -> modifyLink conn \l -> l { queued = snoc l.queued { req, line } }
    Just k -> do
      liftEffect (WS.sendString k.socket line)
      when (conn /= Idle) (modifyLink conn \l -> l { asked = snoc l.asked req })
    _ -> pure unit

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
    st <- H.get
    case linkOf conn st of
      Just k | k.ready -> do
        liftEffect do
          WS.sendString k.socket "command_list_begin"
          Array.foldM (\_ l -> WS.sendString k.socket l) unit lines
          WS.sendString k.socket "command_list_end"
        modifyLink conn \l -> l { asked = snoc l.asked RFire }
      _ -> Array.foldM (\_ l -> send conn RFire l) unit lines

-- | Read the queue, one request in flight at a time (Types.Ask). Called
-- | for every change MPD reports while the Queue view is open.
askQueue :: forall o m. MonadAff m => M o m Unit
askQueue = do
  a <- H.gets _.queueAsk
  if a.out then H.modify_ _ { queueAsk = a { again = true } }
  else do
    H.modify_ _ { queueAsk = { out: true, again: false } }
    send Cmd RQueue "playlistinfo"

-- | The page has just changed its own copy of the queue, ahead of MPD:
-- | a row removed or dropped somewhere new. A read that is already in
-- | flight was answered before that change and would undo it on screen,
-- | so it is marked stale. Its reply is then not shown and one more read
-- | follows, which MPD answers after the command, because both went down
-- | the one connection in order.
queueTouched :: forall o m. M o m Unit
queueTouched = H.modify_ \st -> if st.queueAsk.out then st { queueAsk = st.queueAsk { again = true } } else st

-- | What the page asks for the moment the command connection comes up.
-- | The queue itself is NOT here: `status` carries its length, which is
-- | all any view but the Queue needs, and fetching a few hundred entries
-- | nobody is looking at is what made browsing stall after queueing a
-- | track.
refreshAll :: forall o m. MonadAff m => M o m Unit
refreshAll = do
  send Cmd RStatus "status"
  send Cmd RCurrent "currentsong"
  send Cmd RStats "stats"
  -- Whether MPD can match a regular expression. Multi-value selections
  -- in the tag browser depend on it; the answer changes only with a
  -- different MPD build, so it is asked once per connection.
  send Cmd RProbe "find \"(title =~ '^$')\" window 0:1"

browse :: forall o m. MonadAff m => String -> M o m Unit
browse p = send Lib (RBrowse p) ("lsinfo " <> Mpd.quote p)