-- | The level: how a change is applied. The bar that asks for one is in
-- | Player.
-- |
-- | A press or a drag sets a target and the level is eased to it, never
-- | jumped. Where each write goes depends on the
-- | host: a socket to the amixer helper when capabilities.json names one,
-- | MPD's own setvol otherwise. The level the page SHOWS always comes
-- | back from MPD, which reports the mixer whoever moved it, so AirPlay
-- | and a knob on the amplifier show up here too.
module Volume where

import Prelude

import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Net (send)
import Types (Conn(..), M, Req(..), volumeEaseMax, volumeEaseMin, volumeEaseMs)
import Web.Socket.WebSocket as WS

-- | Ask for a level. The bar reports every pixel of a drag, so the value
-- | is held in the state and the sender below decides what is written.
-- | During an eased change of what is playing the level being held for
-- | the rise moves with it, so the bar shows what was just asked for.
setVolume :: forall o m. MonadAff m => Int -> M o m Unit
setVolume v = do
  H.modify_ \st -> st
    { volDraft = Just v
    , soft = st.soft { level = map (const v) st.soft.level }
    }
  busy <- H.gets _.volSending
  unless busy do
    H.modify_ _ { volSending = true }
    void (H.fork sendVolume)

-- | Ease the level to the target. No change of level is a jump: a tap at
-- | the far end of the slider, a typed number, mute and unmute all travel
-- | there along x*x*(3-2x), which leaves slowly and arrives slowly. The
-- | number of steps grows with the distance, so a nudge is quick and a
-- | move across the whole range takes about a second.
-- |
-- | A drag is a stream of targets a unit or two apart. Each one starts a
-- | new ease from wherever the level is, a few steps long, so the level
-- | follows the finger closely and still never steps.
-- |
-- | The draft is not cleared here: it stands until MPD reports the level
-- | back (see reply RStatus), so the thumb never falls back for a frame.
sendVolume :: forall o m. MonadAff m => M o m Unit
sendVolume = do
  st <- H.get
  case st.volDraft of
    Nothing -> H.modify_ _ { volSending = false, volPlan = Nothing }
    Just target -> do
      let
        known = case st.soft.level of
          Just l -> Just l
          Nothing -> st.status.volume
        now = fromMaybe (fromMaybe target known) st.volSent
      if now == target then H.modify_ _ { volSending = false, volPlan = Nothing }
      else do
        let
          gap = if target > now then target - now else now - target
          plan = case st.volPlan of
            Just p | p.to == target -> p
            _ -> { from: now, to: target, i: 0, n: clamp volumeEaseMin volumeEaseMax (gap * 2 / 3) }
          i = plan.i + 1
          x = toNumber i / toNumber plan.n
          eased = x * x * (3.0 - 2.0 * x)
          next =
            if i >= plan.n then target
            else plan.from + round (toNumber (plan.to - plan.from) * eased)
        when (next /= now) (writeVolume next)
        H.modify_ _ { volSent = Just next, volPlan = Just (plan { i = i }) }
        H.liftAff (delay (Milliseconds volumeEaseMs))
        sendVolume

-- | One level, to whichever thing on this host can actually apply it.
writeVolume :: forall o m. MonadAff m => Int -> M o m Unit
writeVolume v = do
  st <- H.get
  case st.volLink of
    Just k | k.ready -> liftEffect (WS.sendString k.socket ("set " <> show v))
    _ -> case st.caps >>= _.volumePath of
      -- A host with a helper and no connection to it says so and writes
      -- nothing. Falling back to setvol here would mute the card, which
      -- is the whole reason the helper exists.
      Just _ -> H.modify_ _ { error = Just "The volume control is not reachable; the level was not changed." }
      Nothing -> send Cmd RFire ("setvol " <> show v)