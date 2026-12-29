-- | What pages, peers and hooks ask a coordinator, and how it answers.
-- These are the requests of the Coordinator contract in
-- nixtune-multiroom.allium; the wire encoding comes in a later stage.
module Nixtune.Room.Protocol
  ( ReplyTo (..)
  , Request (..)
  , Refusal (..)
  , Interrupter (..)
  , PlayerFault (..)
  )
where

import Nixtune.Room.Clock (Millis)
import Nixtune.Room.Name (RoomName)

-- | Identifies the connection and request a reply belongs to. The shell
-- assigns these; the core only hands them back.
newtype ReplyTo = ReplyTo Int
  deriving stock (Eq, Ord, Show)

-- | What can take a room's speaker away from its group for a while, or,
-- as a zone's renderer, play to the whole of a room's group.
data Interrupter
  = AirPlay
  | Upnp
  | ForeignSendspin
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data Request
  = -- | This room's speaker should play that room's server.
    ReqFollow RoomName
  | -- | This room's speaker should play this room's MPD.
    ReqOwn
  | -- | This room's speaker should play nothing.
    ReqSilence
  | -- | A peer asks this room's server to hold its player.
    ReqHold RoomName
  | -- | A peer asks this room's server to let its player go.
    ReqRelease RoomName
  | -- | A peer that follows this room has been interrupted; keep its
    -- place in the audience.
    ReqSuspend RoomName
  | -- | Pin the acoustic focus of this room's group to a room.
    ReqPin RoomName
  | ReqUnpin
  | ReqInterruptionStarts Interrupter
  | ReqInterruptionEnds Interrupter
  | -- | Asked of a group's source: play the click track to the focus
    -- room and one other room of the group, with the other room's
    -- clicks leaving its speakers this many milliseconds before the
    -- focus room's. Asked again with another number to move it, and at
    -- least every 'calibrationPatience' to keep it going.
    ReqCalibrate RoomName RoomName Millis
  | -- | Calibration is over: back to the music and the declared numbers.
    ReqCalibrateOff
  | -- | Set, while the room runs, the travel time from a room's speakers
    -- to the listening spot in a focus room, over the declared one; or
    -- with Nothing, go back to the declared one. The mixer's timing for
    -- a channel, and what a preset recalls.
    ReqTravel RoomName RoomName (Maybe Millis)
  | -- | This room stands apart from the zone it is declared in, until it
    -- is asked to rejoin. Asked of a zone's leader, it splits the zone:
    -- a zone has no music without the room that leads it. Kept across
    -- restarts.
    ReqZoneLeave
  | -- | This room is part of its declared zone again.
    ReqZoneRejoin
  | -- | A renderer that plays to this room's group (a zone's AirPlay
    -- receiver) is about to send sound: the room's own music is cut at
    -- once and the room's stream carries the renderer's sound instead,
    -- to its own speaker and to every room it feeds. From the
    -- renderer's hook, on the control socket only.
    ReqRendererStarts Interrupter
  | -- | That renderer has stopped: the room's own music comes back
    -- where it was cut, if it was playing.
    ReqRendererEnds Interrupter
  deriving stock (Eq, Show)

-- | Why a room's player cannot be held, as far as the server that tried
-- can tell. It decides what a refused hold says, so the page can name
-- the cause and not only that time ran out.
data PlayerFault
  = -- | Nothing accepts a connection on the room's player port: its
    -- player is not running, or is still waiting for its sound card.
    FaultUnreachable
  | -- | The player answered and the handshake failed: the two rooms'
    -- keys or pairing secrets do not match.
    FaultUnpaired
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data Refusal
  = UnknownRoom
  | IsSelf
  | RoomInterrupted
  | Busy
  | PlayerNotReady
  | SourceUnreachable
  | -- | The source could not connect to the room's player at all.
    PlayerUnreachable
  | -- | The room's player refused the source's keys.
    PlayerUnpaired
  | -- | A calibration names a room that is not playing in this group.
    NotInGroup
  | -- | The room's speaker is its zone's: it follows its zone's leader
    -- and cannot be sent anywhere else until it leaves the zone.
    InZone
  | -- | The room is not declared in any zone.
    NoZone
  | -- | A renderer is playing to this room's group, and the room stays
    -- where it is until the renderer stops.
    RendererPlaying
  deriving stock (Eq, Ord, Show, Enum, Bounded)
