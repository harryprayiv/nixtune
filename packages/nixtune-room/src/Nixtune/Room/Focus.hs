-- | Acoustic alignment for a focus room (M14 in nixtune-multiroom.allium).
--
-- For focus f, member r gets the output delay
--
-- > outputDelay r + (travel f r - B)
--
-- where travel f r is the time sound takes from r's speakers to the
-- listening spot in f, and B is the smallest travel f x over the
-- members, which is the focus room's own unless it was declared larger
-- than another's.
--
-- WHICH WAY THE NUMBER GOES. A Sendspin player's output_delay_ms is the
-- time between its samples leaving the card and the sound being heard,
-- which the player makes up for by playing that much EARLIER
-- (sendspin-cli's audio worker: "delay increased, audio should play
-- earlier"). A far room's sound takes travel f r to reach the listener,
-- so it is the far room that must play earlier, by exactly that: its
-- travel is added to its output delay. The focus room, nearest the
-- listener, is advanced least, which is the same as saying it waits
-- longest for the others' sound to arrive. Until 2026-12-14 this module
-- added the largest travel to the focus room instead, which advanced the
-- focus room and made the far rooms' sound arrive later still: twice the
-- travel time out, where it should have been none. No acoustics had been
-- declared yet, so no room was ever played that way.
--
-- A room with no declared travel from f is treated as if it were f.
module Nixtune.Room.Focus
  ( Acoustics
  , chooseFocus
  , alignedDelays
  , maxOutputDelay
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Nixtune.Room.Clock (Millis (..))
import Nixtune.Room.Name (RoomName)

-- | acoustics.<focus>.<room>, in milliseconds, as declared in Nix.
type Acoustics = Map RoomName (Map RoomName Millis)

-- | Sendspin's limit on output_delay_ms.
maxOutputDelay :: Millis
maxOutputDelay = Millis 5000

-- | The pinned room when it is a member; otherwise this room when it is
-- listening to its own server; otherwise the first member by name.
chooseFocus :: RoomName -> Maybe RoomName -> Set RoomName -> Maybe RoomName
chooseFocus selfName pinned ms
  | Just p <- pinned, p `Set.member` ms = Just p
  | selfName `Set.member` ms = Just selfName
  | otherwise = Set.lookupMin ms

alignedDelays ::
  -- | Each room's declared outputDelay.
  Map RoomName Millis ->
  Acoustics ->
  RoomName ->
  Set RoomName ->
  Map RoomName Millis
alignedDelays base acoustics focus ms = Map.fromSet delay ms
  where
    fromFocus = Map.findWithDefault Map.empty focus acoustics
    ownTravel = Map.findWithDefault (Millis 0) focus fromFocus
    travel r = Map.findWithDefault ownTravel r fromFocus
    shortest = case map travel (Set.toList ms) of
      [] -> Millis 0
      ts -> minimum ts
    delay r =
      let Millis b = Map.findWithDefault (Millis 0) r base
          Millis a = shortest
          Millis t = travel r
       in clamp (Millis (b + t - a))
    clamp (Millis n) = let Millis hi = maxOutputDelay in Millis (max 0 (min hi n))
