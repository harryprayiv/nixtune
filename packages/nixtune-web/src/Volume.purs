-- | The level: how a change is asked for. The bar that asks is in Player.
-- |
-- | The page does not move the level. A press or a drag names where the
-- | level should be, and the deck on the player moves there by itself:
-- | promptly, or in Kissaten mode along the glide chosen on the bar
-- | (sneak, straight, ease, settle, linger; Glides), so that a fast or
-- | erratic hand produces the change in the room that was chosen
-- | (packages/nixtune-deck). Doing it on the player means the motion does
-- | not depend on this page's timers or on the wifi, and it finishes if
-- | the phone is locked half way. A level set from Home Assistant or any
-- | other MPD client moves the same way, through the deck's Conductor.
-- |
-- | What the page shows is two things. The cap is where the hand put it.
-- | The lit part of the wedge and the figures are where the deck says the
-- | level is, so the light is seen trailing the cap and catching up. The
-- | deck adopts a level somebody else set (AirPlay, a knob) once it is
-- | still, so that shows up here too.
module Volume where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Net (deckSend, send)
import Types (Conn(..), M, Req(..), volumeSendMs)

-- | Name a level. The bar reports every pixel of a drag, so the value is
-- | held in the state and the sender below decides what is passed on.
setVolume :: forall o m. MonadAff m => Int -> M o m Unit
setVolume v = do
  H.modify_ _ { volDraft = Just v }
  busy <- H.gets _.volSending
  unless busy do
    H.modify_ _ { volSending = true, volSent = Nothing }
    void (H.fork sendVolume)

-- | Pass the newest level on, wait, and look again. It stops once the
-- | level last sent is the level last named, so the final position of a
-- | drag is always the one the player is left with.
-- |
-- | The draft is not cleared here: it stands until the level is reported
-- | back (Main, DeckChunk and the RStatus reply).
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
  case st.deck of
    Just k | k.ready -> deckSend ("level " <> show v)
    _ -> case st.caps >>= _.volumePath of
      -- A host with a deck and no connection to it says so and writes
      -- nothing. Falling back to setvol here would mute the card, which
      -- is one of the reasons the deck exists (nixtune.allium decision
      -- 14).
      Just _ -> H.modify_ _ { error = Just "The player's level control is not reachable; the level was not changed." }
      -- No deck means no sound output on this host (the null profile),
      -- so there is nothing in the room to protect.
      Nothing -> send Cmd RFire ("setvol " <> show v)