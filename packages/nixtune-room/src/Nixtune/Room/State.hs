-- | One room's state, and everything derived from it.
--
-- The coordinator stores only facts it owns or has observed: its intent,
-- the members of its audience, whether it is interrupted, its pin, and
-- what MPD last said. The audio path, the MPD output switches and who
-- holds the player are functions of those facts ('path', 'outputs'), not
-- fields, so they cannot disagree with them. That is how the Room
-- entity's invariants in nixtune-multiroom.allium (AlsaOutputOnlyWhenDirect,
-- HeldByMatchesPath, SourceOnlyWhenFollowing) hold by construction.
--
-- A ZONE adds two facts and no more. The zone itself is a declaration
-- ("Nixtune.Room.Zone"), in the coordinator's 'Config' and not here.
-- What a room keeps is whether it stands apart from its zone ('apart',
-- the one fact here that outlasts a restart), and what its zone's
-- leader last said of itself ('leaderApart'). That the room's speaker
-- is its zone's follows from those and the declaration, in
-- "Nixtune.Room.Coordinator".
module Nixtune.Room.State
  ( Intent (..)
  , Member (..)
  , Resumption (..)
  , Interruption (..)
  , PendingFollow (..)
  , Rendering (..)
  , RoomState (..)
  , Path (..)
  , Holder (..)
  , Outputs (..)
  , CardOwner (..)
  , Calibration (..)
  , route
  , initialState
  , path
  , outputs
  , streaming
  , heldMembers
  , currentSource
  , heardFrom
  , isInterrupted
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Nixtune.Room.Clock (Instant, Millis)
import Nixtune.Room.Name (RoomName)
import Nixtune.Room.Protocol (Interrupter (..), PlayerFault, ReplyTo)

-- | The one fact a room's coordinator writes about its own speaker. A
-- following room names its source inside the constructor, so a source
-- exists exactly when the room is following.
data Intent
  = Own
  | Following RoomName
  | Silent
  deriving stock (Eq, Show)

-- | A peer in this room's audience.
data Member
  = -- | Asked to be held; its player has not reported available yet. The
    -- reply goes out when it does, or a refusal at the deadline.
    Joining Instant ReplyTo
  | Held
  | -- | Interrupted in its own room since the instant given, and coming
    -- back. It keeps the source streaming but takes no part in focus.
    Suspended Instant
  deriving stock (Eq, Show)

-- | What an interruption saved, to put back when it ends.
data Resumption = Resumption
  { resumeIntent :: Intent
  , resumeMpdPlaying :: Bool
  -- ^ Only ever True for a room that was playing alone, which is the
  -- only case where the interruption paused MPD.
  }
  deriving stock (Eq, Show)

data Interruption = Interruption
  { interruptedBy :: Interrupter
  , resumption :: Resumption
  }
  deriving stock (Eq, Show)

-- | A follow whose source has not answered yet.
data PendingFollow = PendingFollow
  { pendingReply :: Maybe ReplyTo
  -- ^ Who is owed the answer: a page or a peer that asked, or nobody
  -- when the room set out by itself, to follow its zone.
  , pendingTarget :: RoomName
  , pendingPrevious :: Intent
  }
  deriving stock (Eq, Show)

-- | A calibration under way on this room's server: the click track to
-- the focus room and one other, the other's clicks leaving its speakers
-- 'calTravel' before the focus room's.
data Calibration = Calibration
  { calFocus :: RoomName
  , calRoom :: RoomName
  , calTravel :: Millis
  , calUntil :: Instant
  -- ^ When it ends unless asked for again: a page that went away must
  -- not leave the house clicking.
  , calResume :: Bool
  -- ^ Whether MPD was playing when it began, to play again after.
  }
  deriving stock (Eq, Show)

-- | A renderer playing to this room's group: its sound is on the room's
-- stream in place of the room's own music.
data Rendering = Rendering
  { renderedBy :: Interrupter
  , renderResume :: Bool
  -- ^ Whether the room's own music was playing when the renderer cut
  -- it, to play again when the renderer stops.
  }
  deriving stock (Eq, Show)

data RoomState = RoomState
  { self :: RoomName
  , intent :: Intent
  , members :: Map RoomName Member
  , audienceEmptySince :: Maybe Instant
  -- ^ Set when the last member leaves; while set, the room keeps
  -- streaming for the audience grace period.
  , interruption :: Maybe Interruption
  , pin :: Maybe RoomName
  , mpdPlaying :: Bool
  -- ^ As MPD last reported it. MPD is the truth.
  , sourceUnreachableSince :: Maybe Instant
  , pendingFollow :: Maybe PendingFollow
  , appliedDelays :: Map RoomName Millis
  -- ^ The output delays this room's server last sent its players.
  , faults :: Map RoomName PlayerFault
  -- ^ What this room's server last found wrong with a member's player
  -- while trying to hold it.
  , calibration :: Maybe Calibration
  , travelInForce :: Map RoomName Millis
  -- ^ While this room leads: each room of its group and the travel time
  -- in force from it to the focus. What the mixer shows on a channel.
  , trims :: Map RoomName (Map RoomName Millis)
  -- ^ trims.<focus>.<room>: travel times set while the room runs, from
  -- the mixer, laid over the declared acoustics. Gone at a restart: the
  -- declaration is what lasts.
  , apart :: Bool
  -- ^ The room stands apart from the zone it is declared in, by
  -- request. The one fact a coordinator keeps across restarts: a zone
  -- that was split stays split through a reboot, and one that was not
  -- comes back together by itself.
  , leaderApart :: Bool
  -- ^ As this room's zone leader last said of itself: it stands apart,
  -- so the zone is split and this room is on its own until the leader
  -- is back.
  , rendering :: Maybe Rendering
  }
  deriving stock (Eq, Show)

-- | RoomBoots.
initialState :: RoomName -> RoomState
initialState name =
  RoomState
    { self = name
    , intent = Own
    , members = Map.empty
    , audienceEmptySince = Nothing
    , interruption = Nothing
    , pin = Nothing
    , mpdPlaying = False
    , sourceUnreachableSince = Nothing
    , pendingFollow = Nothing
    , appliedDelays = Map.empty
    , faults = Map.empty
    , calibration = Nothing
    , trims = Map.empty
    , travelInForce = Map.empty
    , apart = False
    , leaderApart = False
    , rendering = Nothing
    }

-- | What feeds the DAC.
data Path
  = -- | MPD's ALSA output, bit-perfect, as nixtune does with multiroom off.
    Direct
  | -- | This room's player, held by this room's own server.
    OwnServer
  | -- | This room's player, held by the named room's server.
    PeerServer RoomName
  | -- | Nothing; this room's MPD still feeds its audience.
    Off
  | Interrupted Interrupter
  deriving stock (Eq, Show)

-- | Whether this room's server is feeding anyone, or is within the grace
-- period after the last member left, or carries a renderer's sound,
-- which the room's own speaker plays from the stream like any other
-- room of the group.
streaming :: RoomState -> Bool
streaming st = not (Map.null (members st)) || isJust (audienceEmptySince st) || isJust (rendering st)

isInterrupted :: RoomState -> Bool
isInterrupted = isJust . interruption

currentSource :: RoomState -> Maybe RoomName
currentSource st = case intent st of
  Following r -> Just r
  _ -> Nothing

-- | The room whose queue this room is hearing, when that is not its
-- own: the room it follows, unless something has interrupted it in its
-- own room (AirPlay), when what it hears is nobody's queue. This is what
-- the deck's Conductor is told, so that a client at the room's port is
-- answered by the room that is playing.
heardFrom :: RoomState -> Maybe RoomName
heardFrom st
  | isInterrupted st = Nothing
  | otherwise = currentSource st

-- | Members whose players this room's server holds right now.
heldMembers :: RoomState -> Set RoomName
heldMembers = Map.keysSet . Map.filter (== Held) . members

path :: RoomState -> Path
path st = case interruption st of
  Just i -> Interrupted (interruptedBy i)
  Nothing -> case intent st of
    Own
      | streaming st -> OwnServer
      | otherwise -> Direct
    Following r -> PeerServer r
    Silent -> Off

-- | Who holds this room's player.
data Holder
  = BySelf
  | ByPeer RoomName
  | -- | A declared foreign Sendspin server, which took it on its own.
    ByInterrupter
  deriving stock (Eq, Show)

-- | The switches the shell makes true: MPD's ALSA output, MPD's
-- multiroom fifo output, and the holder of this room's player.
data Outputs = Outputs
  { alsaOutput :: Bool
  , fifoOutput :: Bool
  , player :: Maybe Holder
  }
  deriving stock (Eq, Show)

-- | Whose the card is, as the deck is told (nixtune-deck's
-- nixtune_group).
data CardOwner
  = -- | The deck's: the room plays its own MPD alone.
    CardDeck
  | -- | The room's Sendspin player's: the room plays a group's stream.
    CardPlayer
  | -- | An interrupting renderer's, or nobody's.
    CardAway
  deriving stock (Eq, Show)

-- | What the room's deck is asked for: whose the card is, and whether
-- its mix goes to the room's stream. The same facts as 'Outputs', for a
-- room whose deck carries the sound and whose MPD outputs never change.
route :: Outputs -> (CardOwner, Bool)
route o = (owner, fifoOutput o)
  where
    owner
      | alsaOutput o = CardDeck
      | otherwise = case player o of
          Just _ -> CardPlayer
          Nothing -> CardAway

outputs :: RoomState -> Outputs
outputs st =
  Outputs
    { alsaOutput = p == Direct
    , fifoOutput = streaming st
    , player = case p of
        OwnServer -> Just BySelf
        PeerServer r -> Just (ByPeer r)
        Interrupted ForeignSendspin -> Just ByInterrupter
        Interrupted _ -> Nothing
        Direct -> Nothing
        Off -> Nothing
    }
  where
    p = path st
