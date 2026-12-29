-- | The coordinator's line protocol, as the Coordinator contract in
-- nixtune-multiroom.allium describes it: one request per line, one reply
-- per line, plus pushed status lines for subscribers.
--
-- > follow lab               ok | refused <reason>
-- > own | silence            ok | refused <reason>
-- > hold <room>              ok | refused <reason>
-- > release <room>           ok
-- > suspend <room>           ok | refused <reason>
-- > pin <room> | unpin       ok | refused <reason>
-- > interruption-starts <by> ok | refused <reason>
-- > interruption-ends <by>   ok
-- > calibrate <focus> <room> <ms>   ok | refused <reason>
-- > calibrate off            ok
-- > travel <focus> <room> <ms|declared>   ok | refused <reason>
-- > zone leave | zone rejoin ok | refused <reason>
-- > renderer-starts <by>     ok | refused <reason>   (control socket only)
-- > renderer-ends <by>       ok                      (control socket only)
-- > clock                    clock <microseconds on the server's clock>
-- > status                   status room=... intent=... ...
-- > subscribe                status ... now, then one per change
--
-- @clock@ is for a page drawing a calibration: the click track is laid
-- on the server's clock ('Nixtune.Sendspin.Audio.clickPeriod'), and a
-- page that knows how far its own clock is from the server's can draw
-- each click as it sounds.
--
-- Every token is a room name, a fixed word, or a comma-separated list of
-- room names, so a line never needs quoting.
module Nixtune.Room.Wire
  ( Command (..)
  , parseCommand
  , renderCommand
  , renderRequest
  , renderReply
  , parseReply
  , WireStatus (..)
  , renderStatus
  , parseStatus
  , refusalWord
  , interrupterWord
  )
where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Nixtune.Room.Clock (Millis (..))
import Nixtune.Room.Name (RoomName, mkRoomName, roomNameText)
import Text.Read (readMaybe)
import Nixtune.Room.Protocol (Interrupter (..), Refusal (..), Request (..))

data Command
  = CmdRequest Request
  | CmdStatus
  | CmdSubscribe
  | -- | From this room's player, on the control socket only: True when it
    -- is about to open the DAC, False once it has closed it.
    CmdPlayerOutput Bool
  | -- | The server's clock, now.
    CmdClock
  deriving stock (Eq, Show)

-- | A room's status as it travels: what pages draw and what a follower's
-- reconcile reads ('PeerView' is built from it).
data WireStatus = WireStatus
  { wsRoom :: RoomName
  , wsIntent :: Text
  -- ^ own, following or silent
  , wsSource :: Maybe RoomName
  , wsAudience :: Set RoomName
  , wsSuspended :: Set RoomName
  , wsMovedTo :: Maybe RoomName
  , wsPath :: Text
  -- ^ direct, own-server, peer-server, off or interrupted
  , wsInterruptedBy :: Maybe Interrupter
  , wsFocus :: Maybe RoomName
  , wsCalibrating :: Maybe (RoomName, RoomName, Millis)
  -- ^ The focus room, the other room, and how many milliseconds before
  -- the focus room's click the other's leaves its speakers.
  , wsTravel :: [(RoomName, Millis)]
  -- ^ For a room that leads: each room of its group and the travel time
  -- in force from that room to the focus, declared or set.
  , wsApart :: Bool
  -- ^ Whether the room stands apart from the zone it is declared in.
  -- From a zone's leader it means the zone is split.
  , wsRendering :: Maybe Interrupter
  -- ^ The renderer playing to this room's group, if one is: its sound
  -- is on the room's stream in the place of the room's own music.
  }
  deriving stock (Eq, Show)

interrupterWord :: Interrupter -> Text
interrupterWord = \case
  AirPlay -> "airplay"
  Upnp -> "upnp"
  ForeignSendspin -> "foreign-sendspin"

refusalWord :: Refusal -> Text
refusalWord = \case
  UnknownRoom -> "unknown-room"
  IsSelf -> "self"
  RoomInterrupted -> "interrupted"
  Busy -> "busy"
  PlayerNotReady -> "player-not-ready"
  SourceUnreachable -> "source-unreachable"
  PlayerUnreachable -> "player-unreachable"
  PlayerUnpaired -> "player-unpaired"
  NotInGroup -> "not-in-group"
  InZone -> "in-zone"
  NoZone -> "no-zone"
  RendererPlaying -> "renderer-playing"

inverse :: (Enum a, Bounded a) => (a -> Text) -> Text -> Maybe a
inverse f w = find ((== w) . f) [minBound .. maxBound]

parseCommand :: Text -> Either Text Command
parseCommand line = case Text.words line of
  ["status"] -> Right CmdStatus
  ["subscribe"] -> Right CmdSubscribe
  ["own"] -> req ReqOwn
  ["silence"] -> req ReqSilence
  ["unpin"] -> req ReqUnpin
  ["follow", r] -> req . ReqFollow =<< room r
  ["hold", r] -> req . ReqHold =<< room r
  ["release", r] -> req . ReqRelease =<< room r
  ["suspend", r] -> req . ReqSuspend =<< room r
  ["pin", r] -> req . ReqPin =<< room r
  ["interruption-starts", w] -> req . ReqInterruptionStarts =<< interrupter w
  ["interruption-ends", w] -> req . ReqInterruptionEnds =<< interrupter w
  ["player-output", "opening"] -> Right (CmdPlayerOutput True)
  ["player-output", "closed"] -> Right (CmdPlayerOutput False)
  ["clock"] -> Right CmdClock
  ["zone", "leave"] -> req ReqZoneLeave
  ["zone", "rejoin"] -> req ReqZoneRejoin
  ["renderer-starts", w] -> req . ReqRendererStarts =<< interrupter w
  ["renderer-ends", w] -> req . ReqRendererEnds =<< interrupter w
  ["calibrate", "off"] -> req ReqCalibrateOff
  ["travel", f, o, "declared"] -> do
    focus <- room f
    other <- room o
    req (ReqTravel focus other Nothing)
  ["travel", f, o, ms] -> do
    focus <- room f
    other <- room o
    travel <- millis ms
    req (ReqTravel focus other (Just travel))
  ["calibrate", f, o, ms] -> do
    focus <- room f
    other <- room o
    travel <- millis ms
    req (ReqCalibrate focus other travel)
  _ -> Left ("unknown command: " <> Text.take 80 line)
  where
    millis ms = case readMaybe (Text.unpack ms) of
      Just n | n >= 0 && n <= 5000 && Text.all (`elem` ['0' .. '9']) ms -> Right (Millis n)
      _ -> Left ("not a time from 0 to 5000 ms: " <> Text.take 40 ms)
    req = Right . CmdRequest
    room r = maybe (Left ("bad room name: " <> Text.take 40 r)) Right (mkRoomName r)
    interrupter w = maybe (Left ("unknown interrupter: " <> Text.take 40 w)) Right (inverse interrupterWord w)

renderRequest :: Request -> Text
renderRequest = \case
  ReqFollow r -> "follow " <> roomNameText r
  ReqOwn -> "own"
  ReqSilence -> "silence"
  ReqHold r -> "hold " <> roomNameText r
  ReqRelease r -> "release " <> roomNameText r
  ReqSuspend r -> "suspend " <> roomNameText r
  ReqPin r -> "pin " <> roomNameText r
  ReqUnpin -> "unpin"
  ReqInterruptionStarts w -> "interruption-starts " <> interrupterWord w
  ReqInterruptionEnds w -> "interruption-ends " <> interrupterWord w
  ReqCalibrate f o (Millis ms) -> Text.unwords ["calibrate", roomNameText f, roomNameText o, Text.pack (show ms)]
  ReqCalibrateOff -> "calibrate off"
  ReqTravel f o t -> Text.unwords ["travel", roomNameText f, roomNameText o, maybe "declared" (\(Millis ms) -> Text.pack (show ms)) t]
  ReqZoneLeave -> "zone leave"
  ReqZoneRejoin -> "zone rejoin"
  ReqRendererStarts w -> "renderer-starts " <> interrupterWord w
  ReqRendererEnds w -> "renderer-ends " <> interrupterWord w

renderCommand :: Command -> Text
renderCommand = \case
  CmdRequest r -> renderRequest r
  CmdStatus -> "status"
  CmdSubscribe -> "subscribe"
  CmdPlayerOutput True -> "player-output opening"
  CmdPlayerOutput False -> "player-output closed"
  CmdClock -> "clock"

renderReply :: Either Refusal () -> Text
renderReply = \case
  Right () -> "ok"
  Left why -> "refused " <> refusalWord why

parseReply :: Text -> Either Text (Either Refusal ())
parseReply line = case Text.words line of
  ["ok"] -> Right (Right ())
  ["refused", w] -> maybe (Left ("unknown refusal: " <> w)) (Right . Left) (inverse refusalWord w)
  _ -> Left ("not a reply: " <> Text.take 80 line)

renderStatus :: WireStatus -> Text
renderStatus s =
  Text.unwords
    [ "status"
    , "room=" <> roomNameText (wsRoom s)
    , "intent=" <> wsIntent s
    , "source=" <> one (wsSource s)
    , "audience=" <> many (wsAudience s)
    , "suspended=" <> many (wsSuspended s)
    , "moved-to=" <> one (wsMovedTo s)
    , "path=" <> wsPath s
    , "interrupted-by=" <> maybe "-" interrupterWord (wsInterruptedBy s)
    , "focus=" <> one (wsFocus s)
    , "calibrating=" <> maybe "-" (\(f, o, Millis ms) -> Text.intercalate ":" [roomNameText f, roomNameText o, Text.pack (show ms)]) (wsCalibrating s)
    , "travel=" <> (if null (wsTravel s) then "-" else Text.intercalate "," [roomNameText r <> ":" <> Text.pack (show ms) | (r, Millis ms) <- wsTravel s])
    , "apart=" <> (if wsApart s then "yes" else "no")
    , "rendering=" <> maybe "-" interrupterWord (wsRendering s)
    ]
  where
    one = maybe "-" roomNameText
    many xs
      | Set.null xs = "-"
      | otherwise = Text.intercalate "," (map roomNameText (Set.toAscList xs))

parseStatus :: Text -> Either Text WireStatus
parseStatus line = case Text.words line of
  ("status" : fields) -> do
    kv <- Map.fromList <$> traverse field fields
    let get k = maybe (Left ("status without " <> k)) Right (Map.lookup k kv)
    wsRoom <- room =<< get "room"
    wsIntent <- word ["own", "following", "silent"] =<< get "intent"
    wsSource <- optional room =<< get "source"
    wsAudience <- rooms =<< get "audience"
    wsSuspended <- rooms =<< get "suspended"
    wsMovedTo <- optional room =<< get "moved-to"
    wsPath <- word ["direct", "own-server", "peer-server", "off", "interrupted"] =<< get "path"
    wsInterruptedBy <- optional interrupter =<< get "interrupted-by"
    wsFocus <- optional room =<< get "focus"
    -- Absent from a room still running the build before calibration.
    wsCalibrating <- maybe (Right Nothing) (optional calibrating) (Map.lookup "calibrating" kv)
    -- Absent from a room still running the build before the mixer.
    wsTravel <- case Map.lookup "travel" kv of
      Nothing -> Right []
      Just "-" -> Right []
      Just v -> traverse travelOf (Text.splitOn "," v)
    -- Both absent from a room still running the build before zones.
    wsApart <- case Map.lookup "apart" kv of
      Nothing -> Right False
      Just "yes" -> Right True
      Just "no" -> Right False
      Just v -> Left ("apart is yes or no, not " <> Text.take 40 v)
    wsRendering <- maybe (Right Nothing) (optional interrupter) (Map.lookup "rendering" kv)
    pure WireStatus {..}
  _ -> Left ("not a status line: " <> Text.take 80 line)
  where
    field f = case Text.breakOn "=" f of
      (k, v) | not (Text.null v) -> Right (k, Text.drop 1 v)
      _ -> Left ("bad field: " <> Text.take 40 f)
    room r = maybe (Left ("bad room name: " <> Text.take 40 r)) Right (mkRoomName r)
    optional p v = if v == "-" then Right Nothing else Just <$> p v
    rooms v
      | v == "-" = Right Set.empty
      | otherwise = Set.fromList <$> traverse room (Text.splitOn "," v)
    word ws v = if v `elem` ws then Right v else Left ("unexpected value: " <> v)
    travelOf v = case Text.splitOn ":" v of
      [o, ms] | Just n <- readMaybe (Text.unpack ms), n >= 0 -> (,) <$> room o <*> pure (Millis n)
      _ -> Left ("bad travel: " <> Text.take 60 v)
    calibrating v = case Text.splitOn ":" v of
      [f, o, ms] | Just n <- readMaybe (Text.unpack ms), n >= 0 -> (,,) <$> room f <*> room o <*> pure (Millis n)
      _ -> Left ("bad calibration: " <> Text.take 60 v)
    interrupter w = maybe (Left ("unknown interrupter: " <> w)) Right (inverse interrupterWord w)