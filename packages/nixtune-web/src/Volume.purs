-- | The level: how a change is asked for. The bar that asks is in Player.
-- |
-- | The page does not move the level. A press or a drag names where the
-- | level should be, and the player moves there by itself: in the card's
-- | own decibel steps, with the motion of a weight, so that a fast or
-- | erratic hand produces a slow and even change in the room
-- | (nix/module/volume-helper.sh). Doing it on the player means the
-- | motion does not depend on this page's timers or on the wifi, and it
-- | finishes if the phone is locked half way.
-- |
-- | What the page shows is two things. The cap is where the hand put it.
-- | The lit part of the wedge and the figures are the level MPD reports,
-- | which follows the card whoever moved it, so AirPlay and a knob on
-- | the amplifier show up here too.
module Volume where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Net (send)
import Types (Conn(..), M, Req(..), volumeSendMs)
import Web.Socket.WebSocket as WS

-- | Name a level. The bar reports every pixel of a drag, so the value is
-- | held in the state and the sender below decides what is passed on.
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
    H.modify_ _ { volSending = true, volSent = Nothing }
    void (H.fork sendVolume)

-- | Pass the newest level on, wait, and look again. It stops once the
-- | level last sent is the level last named, so the final position of a
-- | drag is always the one the player is left with.
-- |
-- | The draft is not cleared here: it stands until MPD reports that
-- | level back (see reply RStatus).
sendVolume :: forall o m. MonadAff m => M o m Unit
sendVolume = do
  st <- H.get
  case st.volDraft of
    Just target | st.volSent /= Just target -> do
      writeVolume target
      H.modify_ _ { volSent = Just target }
      H.liftAff (delay (Milliseconds volumeSendMs))
      sendVolume
    _ -> H.modify_ _ { volSending = false }

-- | One level, to whichever thing on this host can apply it.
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
      -- No helper means no sound output on this host (the null
      -- profile), so there is nothing in the room to protect.
      Nothing -> send Cmd RFire ("setvol " <> show v)