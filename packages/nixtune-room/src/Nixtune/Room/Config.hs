-- | room.json: everything nixtune-room needs, written by the NixOS module
-- from services.nixtune.multiroom.* and read once at start. Unknown keys
-- are an error, so a typo in the module shows up as a refusal to start.
module Nixtune.Room.Config
  ( RoomConfig (..)
  , PeerConfig (..)
  , Timing (..)
  , Listen (..)
  , MpdConfig (..)
  , Secrets (..)
  , SendspinConfig (..)
  , RendererConfig (..)
  , loadConfig
  , decodeConfig
  , coordinatorConfig
  , peerOf
  )
where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy qualified as Lazy
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Nixtune.Room.Clock (Millis (..), milliseconds, seconds)
import Nixtune.Room.Coordinator (Config (..))
import Nixtune.Room.Name (RoomName, mkRoomName)
import Nixtune.Room.Outputs (Routing (..))
import Nixtune.Room.Zone (Zone, mkZone, mkZoneName, zoneRooms)
import Nixtune.Sendspin.Audio (Container (..), StreamFormat, parseStreamFormat)

data PeerConfig = PeerConfig
  { peerHost :: Text
  , peerPort :: Int
  , peerPath :: Text
  , peerOutputDelay :: Millis
  , peerServerKey :: Text
  -- ^ base64url Curve25519 public key: the Sendspin server_id.
  , peerPlayerKey :: Text
  -- ^ base64url Curve25519 public key: the Sendspin client_id.
  }
  deriving stock (Eq, Show)

data Timing = Timing
  { audienceGraceMs :: Int64
  , orphanTimeoutMs :: Int64
  , playerReadyTimeoutMs :: Int64
  , maxSuspensionMs :: Int64
  , reconcileIntervalMs :: Int64
  , peerTimeoutMs :: Int64
  }
  deriving stock (Eq, Show)

data Listen = Listen
  { websocketHost :: Text
  , websocketPort :: Int
  , controlSocket :: FilePath
  }
  deriving stock (Eq, Show)

data MpdConfig = MpdConfig
  { mpdHost :: Text
  , mpdPort :: Int
  , alsaOutput :: Text
  -- ^ The name of MPD's ALSA output.
  , fifoOutput :: Text
  -- ^ The name of MPD's multiroom fifo output.
  , mpdPeerPort :: Int
  -- ^ The port the other rooms' Conductors listen on: where this room's
  -- deck connects a client at the room's port while this room follows
  -- one of them. This room's own port unless room.json says otherwise.
  , mpdRouting :: Routing
  -- ^ "conductor" on a room whose deck carries the sound: the deck is
  -- asked for the card and the stream, and the two output names are not
  -- used. "outputs" where MPD writes the card itself.
  }
  deriving stock (Eq, Show)

-- | Paths to sops-nix secret files. Each holds one base64url value.
data Secrets = Secrets
  { serverKeyFile :: FilePath
  , playerKeyFile :: FilePath
  , serverPskFiles :: Map RoomName FilePath
  -- ^ For each player room: the PSK this room's server shares with it.
  , playerPskFiles :: Map RoomName FilePath
  -- ^ For each server room: the PSK this room's player shares with it.
  }
  deriving stock (Eq, Show)

-- | The room's Sendspin server: where it finds players and the room's
-- stream, and the format written there: by the deck, or by MPD's
-- multiroom fifo output on a room without one in the sample path.
data SendspinConfig = SendspinConfig
  { playerPort :: Int
  , playerPath :: Text
  , fifoPath :: FilePath
  , streamFormat :: StreamFormat
  , container :: Container
  -- ^ How a 24-bit sample sits in its four bytes: "s32" from the deck,
  -- "s24in32" from MPD.
  , renderer :: Maybe RendererConfig
  -- ^ Present on a room with a renderer that plays to its group: a
  -- zone's leader with the zone's AirPlay receiver.
  }
  deriving stock (Eq, Show)

-- | Where a renderer for the group writes its sound, and how early. The
-- sound is in the stream's own format, a 24-bit sample as a full-scale
-- 32-bit one, which is what shairport-sync's pipe back end is set to
-- write (nix/module/zone-airplay.nix).
data RendererConfig = RendererConfig
  { rendererFifo :: FilePath
  , rendererLeadMs :: Int64
  -- ^ How long before a sample is to be heard the renderer writes it:
  -- shairport-sync's audio_backend_buffer_desired_length. The server
  -- plays each sample this long after it arrives, so what a sender
  -- shows on its screen and what the rooms play stay together.
  }
  deriving stock (Eq, Show)

data RoomConfig = RoomConfig
  { room :: RoomName
  , peerConfigs :: Map RoomName PeerConfig
  , acousticsMs :: Map RoomName (Map RoomName Millis)
  , timing :: Timing
  , listen :: Listen
  , mpd :: MpdConfig
  , secrets :: Secrets
  , sendspin :: SendspinConfig
  , roomZone :: Maybe Zone
  -- ^ The zone this room is declared in (multiroom.zones), if any.
  , stateDir :: Maybe FilePath
  -- ^ Where the one thing a room keeps across restarts is kept: whether
  -- it stands apart from its zone. Nothing where nothing is to be kept.
  }
  deriving stock (Eq, Show)

strict :: [Key] -> Object -> Parser ()
strict allowed o = case filter (`notElem` allowed) (KeyMap.keys o) of
  [] -> pure ()
  extra -> fail ("unknown keys: " <> show (map Key.toString extra))

roomKey :: Text -> Parser RoomName
roomKey t = maybe (fail ("bad room name: " <> Text.unpack t)) pure (mkRoomName t)

roomMap :: (Value -> Parser a) -> Value -> Parser (Map RoomName a)
roomMap p = withObject "rooms" $ \o ->
  Map.fromList <$> traverse (\(k, v) -> (,) <$> roomKey (Key.toText k) <*> p v) (KeyMap.toList o)

instance FromJSON PeerConfig where
  parseJSON = withObject "peer" $ \o -> do
    strict ["host", "port", "path", "outputDelayMs", "serverKey", "playerKey"] o
    PeerConfig
      <$> o .: "host"
      <*> o .: "port"
      <*> o .: "path"
      <*> (Millis <$> o .: "outputDelayMs")
      <*> o .: "serverKey"
      <*> o .: "playerKey"

instance FromJSON Timing where
  parseJSON = withObject "timing" $ \o -> do
    strict ["audienceGraceMs", "orphanTimeoutMs", "playerReadyTimeoutMs", "maxSuspensionMs", "reconcileIntervalMs", "peerTimeoutMs"] o
    Timing
      <$> o .: "audienceGraceMs"
      <*> o .: "orphanTimeoutMs"
      <*> o .: "playerReadyTimeoutMs"
      <*> o .: "maxSuspensionMs"
      <*> o .: "reconcileIntervalMs"
      <*> o .: "peerTimeoutMs"

instance FromJSON Listen where
  parseJSON = withObject "listen" $ \o -> do
    strict ["websocketHost", "websocketPort", "controlSocket"] o
    Listen <$> o .: "websocketHost" <*> o .: "websocketPort" <*> o .: "controlSocket"

instance FromJSON MpdConfig where
  parseJSON = withObject "mpd" $ \o -> do
    strict ["host", "port", "peerPort", "alsaOutput", "fifoOutput", "routing"] o
    how <- o .: "routing" >>= \case
      ("conductor" :: Text) -> pure ByConductor
      "outputs" -> pure ByOutputs
      other -> fail ("mpd.routing is conductor or outputs, not " <> Text.unpack other)
    port <- o .: "port"
    far <- o .:? "peerPort" .!= port
    unless (far > 0 && far < 65536) (fail "mpd.peerPort is not a port")
    MpdConfig <$> o .: "host" <*> pure port <*> o .: "alsaOutput" <*> o .: "fifoOutput" <*> pure far <*> pure how

instance FromJSON Secrets where
  parseJSON = withObject "secrets" $ \o -> do
    strict ["serverKey", "playerKey", "serverPsks", "playerPsks"] o
    Secrets
      <$> o .: "serverKey"
      <*> o .: "playerKey"
      <*> (roomMap parseJSON =<< o .: "serverPsks")
      <*> (roomMap parseJSON =<< o .: "playerPsks")

instance FromJSON SendspinConfig where
  parseJSON = withObject "sendspin" $ \o -> do
    strict ["playerPort", "playerPath", "fifo", "format", "container", "renderer"] o
    fmt <- either fail pure . parseStreamFormat =<< o .: "format"
    box <- o .: "container" >>= \case
      ("s32" :: Text) -> pure FullScale32
      "s24in32" -> pure Low24In32
      other -> fail ("sendspin.container is s32 or s24in32, not " <> Text.unpack other)
    SendspinConfig <$> o .: "playerPort" <*> o .: "playerPath" <*> o .: "fifo" <*> pure fmt <*> pure box <*> o .: "renderer"

instance FromJSON RendererConfig where
  parseJSON = withObject "renderer" $ \o -> do
    strict ["fifo", "leadMs"] o
    lead <- o .: "leadMs"
    if lead >= 0 && lead <= 2000
      then RendererConfig <$> o .: "fifo" <*> pure lead
      else fail "sendspin.renderer.leadMs is 0 to 2000"

-- | This room's zone, as the module writes it: its name, its leader and
-- its rooms.
zoneOf :: Value -> Parser Zone
zoneOf = withObject "zone" $ \o -> do
  strict ["name", "leader", "rooms"] o
  name <- o .: "name" >>= \t -> maybe (fail ("bad zone name: " <> Text.unpack t)) pure (mkZoneName t)
  leader <- roomKey =<< o .: "leader"
  rooms <- traverse roomKey =<< o .: "rooms"
  either fail pure (mkZone name leader (Set.fromList rooms))

instance FromJSON RoomConfig where
  parseJSON = withObject "room.json" $ \o -> do
    strict ["room", "peers", "acoustics", "timing", "listen", "mpd", "secrets", "sendspin", "zone", "stateDir"] o
    r <- roomKey =<< o .: "room"
    ps <- roomMap parseJSON =<< o .: "peers"
    ac <- roomMap (roomMap (fmap Millis . parseJSON)) =<< o .: "acoustics"
    z <- traverse zoneOf =<< o .: "zone"
    cfg <-
      RoomConfig r ps ac
        <$> o .: "timing"
        <*> o .: "listen"
        <*> o .: "mpd"
        <*> o .: "secrets"
        <*> o .: "sendspin"
        <*> pure z
        <*> o .: "stateDir"
    case z of
      _ | not (Map.member r ps) -> fail "peers must include this room"
      Just zn
        | not (r `Set.member` zoneRooms zn) -> fail "zone must be this room's own: it does not list this room"
        | not (zoneRooms zn `Set.isSubsetOf` Map.keysSet ps) -> fail "zone names a room that is not in peers"
      _ -> pure cfg

decodeConfig :: Lazy.ByteString -> Either String RoomConfig
decodeConfig = eitherDecode

loadConfig :: FilePath -> IO (Either String RoomConfig)
loadConfig path = decodeConfig <$> Lazy.readFile path

coordinatorConfig :: RoomConfig -> Config
coordinatorConfig c =
  Config
    { peers = Map.map peerOutputDelay (peerConfigs c)
    , acoustics = acousticsMs c
    , audienceGrace = milliseconds (audienceGraceMs t)
    , orphanTimeout = milliseconds (orphanTimeoutMs t)
    , playerReadyTimeout = milliseconds (playerReadyTimeoutMs t)
    , maxSuspension = milliseconds (maxSuspensionMs t)
    , routing = mpdRouting (mpd c)
    , calibrationPatience = seconds 20
    , zone = roomZone c
    }
  where
    t = timing c

peerOf :: RoomConfig -> RoomName -> Maybe PeerConfig
peerOf c r = Map.lookup r (peerConfigs c)