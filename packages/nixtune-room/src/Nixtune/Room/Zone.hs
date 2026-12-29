-- | A zone: a set of rooms that are declared to play together, one of
-- them the leader, as services.nixtune.multiroom.zones.<name> declares
-- it. The same declaration is on every room. A room is in at most one
-- zone, and room.json carries only the room's own.
--
-- A zone is not a group that somebody formed and somebody else might
-- have changed: it is a declaration, so no room stores it and no two
-- rooms can disagree about it (M2 in nixtune-multiroom.allium still
-- holds). What a room does keep is one fact about itself, whether it
-- stands apart from its zone, which only its own coordinator writes.
module Nixtune.Room.Zone
  ( ZoneName
  , mkZoneName
  , zoneNameText
  , Zone
  , zoneName
  , zoneLeader
  , zoneRooms
  , mkZone
  , smallestZone
  , largestZone
  )
where

import Data.Char (isAsciiLower, isDigit)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Nixtune.Room.Name (RoomName, roomNameText)

-- | A zone's name, of the same shape as a room's:
-- strMatching "[a-z][a-z0-9-]*".
newtype ZoneName = ZoneName Text
  deriving stock (Eq, Ord, Show)

mkZoneName :: Text -> Maybe ZoneName
mkZoneName t = case Text.uncons t of
  Just (c, rest)
    | isAsciiLower c && Text.all allowed rest -> Just (ZoneName t)
  _ -> Nothing
  where
    allowed x = isAsciiLower x || isDigit x || x == '-'

zoneNameText :: ZoneName -> Text
zoneNameText (ZoneName t) = t

-- | Made only by 'mkZone', so every zone a coordinator holds has its
-- leader among its rooms and a size a zone may have.
data Zone = Zone
  { zoneName :: ZoneName
  , zoneLeader :: RoomName
  -- ^ The room whose queue, and whose AirPlay receiver for the zone,
  -- the zone plays. The other rooms follow it.
  , zoneRooms :: Set RoomName
  -- ^ Every room of the zone, the leader among them.
  }
  deriving stock (Eq, Show)

-- | The fewest and the most rooms a zone has.
smallestZone, largestZone :: Int
smallestZone = 2
largestZone = 16

mkZone :: ZoneName -> RoomName -> Set RoomName -> Either String Zone
mkZone name leader rooms
  | not (leader `Set.member` rooms) =
      Left ("zone " <> shown <> ": its leader, " <> Text.unpack (roomNameText leader) <> ", is not one of its rooms")
  | Set.size rooms < smallestZone || Set.size rooms > largestZone =
      Left ("zone " <> shown <> ": a zone has " <> show smallestZone <> " to " <> show largestZone <> " rooms, not " <> show (Set.size rooms))
  | otherwise = Right (Zone name leader rooms)
  where
    shown = Text.unpack (zoneNameText name)
