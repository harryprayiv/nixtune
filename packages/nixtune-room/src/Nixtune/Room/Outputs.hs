-- | The order in which the shell changes a room's outputs.
--
-- TWO WAYS OF SWITCHING, by how the room is built ('Routing').
--
-- BY THE CONDUCTOR, on a room whose deck carries the sound (the default,
-- services.nixtune.seamless). MPD's one output is the deck and never
-- changes. The coordinator asks the deck's Conductor whose the card is
-- and whether the deck's mix goes to the room's stream ('Route'), and
-- the Conductor answers once that is so, which for a card that is no
-- longer the deck's is once the card is free. So a change that takes
-- the card from the deck asks the Conductor before any player is held,
-- and a change that gives it back lets the player go first.
--
-- A player that is let go stops where it is, in the middle of the
-- music. So before one is, the Conductor is asked for a hush ('Hush'):
-- it takes the card's control down to silence and answers when it is
-- there. Not for an interruption (AirPlay), which cuts in at once.
--
-- BY MPD'S OUTPUTS, on a room where MPD writes the card itself
-- (seamless off, bit-perfect):
--
-- MPD cannot release the DAC while its ALSA output is enabled and
-- playing, and the player cannot open the DAC until MPD has. So every
-- change that takes the DAC away from MPD disables the ALSA output before
-- any player is held, and every change that gives it back releases the
-- player before the ALSA output is enabled. 'plan' produces that order;
-- the shell runs the actions one at a time and waits for each.
module Nixtune.Room.Outputs
  ( Action (..)
  , Routing (..)
  , plan
  )
where

import Nixtune.Room.Name (RoomName)
import Nixtune.Room.State (CardOwner (..), Holder (..), Outputs (..), Path (..), route)

-- | How this room's sound is switched.
data Routing
  = -- | MPD's ALSA and fifo outputs are turned on and off.
    ByOutputs
  | -- | The deck's Conductor is asked for the card and the stream.
    ByConductor
  deriving stock (Eq, Show)

data Action
  = EnableFifo
  | DisableFifo
  | EnableAlsa
  | DisableAlsa
  | -- | This room's server holds this room's player.
    HoldOwnPlayer
  | -- | This room's server lets this room's player go.
    ReleaseOwnPlayer
  | -- | Ask the named room's server to hold this room's player.
    AskHold RoomName
  | -- | Ask the named room's server to let this room's player go.
    AskRelease RoomName
  | -- | Tell the named room's server that this room is interrupted: it
    -- lets the player go but keeps this room in its audience.
    AskSuspend RoomName
  | -- | Ask this room's deck: whose the card is, and whether its mix goes
    -- to the room's stream.
    Route CardOwner Bool
  | -- | Ask this room's deck to take the card's control down to silence,
    -- ahead of letting the room's player go.
    Hush
  deriving stock (Eq, Show)

-- | From the outputs a room has to the outputs it should have.
plan :: Routing -> (Path, Outputs) -> (Path, Outputs) -> [Action]
plan routing (_oldPath, old) (newPath, new) = case routing of
  ByOutputs ->
    concat
      [ [EnableFifo | fifoOutput new, not (fifoOutput old)]
      , [DisableAlsa | alsaOutput old, not (alsaOutput new)]
      , releaseOld
      , acquireNew
      , [EnableAlsa | alsaOutput new, not (alsaOutput old)]
      , [DisableFifo | fifoOutput old, not (fifoOutput new)]
      ]
  ByConductor ->
    let (card, stream) = route new
        ask = [Route card stream | route new /= route old]
     in concat
          [ [Hush | fst (route old) == CardPlayer, not (null releaseOld), not interrupted]
          , [a | a <- ask, card /= CardDeck]
          , releaseOld
          , acquireNew
          , [a | a <- ask, card == CardDeck]
          ]
  where
    interrupted = case newPath of
      Interrupted _ -> True
      _ -> False

    changed = player old /= player new

    -- A new holder displaces the old one by Sendspin's multiple-server
    -- rule, so an explicit release is needed only when nothing of ours
    -- takes the player, or when a source must be told this room is
    -- interrupted rather than gone.
    releaseOld
      | not changed = []
      | otherwise = case (player old, player new) of
          (Just (ByPeer r), _) | interrupted -> [AskSuspend r]
          (Just (ByPeer r), Nothing) -> [AskRelease r]
          (Just BySelf, Nothing) -> [ReleaseOwnPlayer]
          _ -> []

    acquireNew
      | not changed = []
      | otherwise = case player new of
          Just BySelf -> [HoldOwnPlayer]
          Just (ByPeer r) -> [AskHold r]
          Just ByInterrupter -> []
          Nothing -> []
