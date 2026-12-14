-- | The DAC is never claimed twice. Every step of every random run is
-- replayed action by action against a model of the room's outputs.
module OutputsSpec (spec) where

import Generators
import Nixtune.Room.Coordinator (Effect (..))
import Nixtune.Room.Outputs (Action (..))
import Nixtune.Room.State (CardOwner (..), Holder (..), Outputs (..), outputs)
import Test.Hspec
import Test.QuickCheck

-- | What the shell has switched: MPD's ALSA output, MPD's fifo output, and
-- which of nixtune's servers holds this room's player (an interrupter
-- holding it is outside nixtune's actions, so it shows as Nothing).
data Sim = Sim
  { simAlsa :: Bool
  , simFifo :: Bool
  , simHolder :: Maybe Holder
  }
  deriving stock (Eq, Show)

ours :: Maybe Holder -> Maybe Holder
ours (Just ByInterrupter) = Nothing
ours h = h

fromOutputs :: Outputs -> Sim
fromOutputs o = Sim (alsaOutput o) (fifoOutput o) (ours (player o))

apply :: Sim -> Action -> Either String Sim
apply s a = case a of
  EnableFifo -> Right s {simFifo = True}
  DisableFifo
    | simHolder s == Just BySelf -> Left "fifo disabled while own server holds own player"
    | otherwise -> Right s {simFifo = False}
  EnableAlsa
    | simHolder s /= Nothing -> Left "ALSA enabled while a player is held"
    | otherwise -> Right s {simAlsa = True}
  DisableAlsa -> Right s {simAlsa = False}
  HoldOwnPlayer
    | simAlsa s -> Left "own player held while ALSA enabled"
    | not (simFifo s) -> Left "own player held with fifo off"
    | otherwise -> Right s {simHolder = Just BySelf}
  ReleaseOwnPlayer -> Right s {simHolder = Nothing}
  AskHold r
    | simAlsa s -> Left "peer asked to hold while ALSA enabled"
    | otherwise -> Right s {simHolder = Just (ByPeer r)}
  AskRelease _ -> Right s {simHolder = Nothing}
  AskSuspend _ -> Right s {simHolder = Nothing}
  Route _ _ -> Left "the Conductor asked on a room that switches MPD's outputs"
  Hush -> Left "a hush asked on a room that switches MPD's outputs"

-- | The same for a room whose deck carries the sound. What the deck was
-- last asked for stands for MPD's two outputs: the card is the deck's
-- where the ALSA output would be on, and the stream is on where the fifo
-- output would be.
applyRoute :: Sim -> Action -> Either String Sim
applyRoute s a = case a of
  Route card stream
    | card == CardDeck && simHolder s /= Nothing -> Left "the card given to the deck while a player is held"
    | not stream && simHolder s == Just BySelf -> Left "the stream turned off while own server holds own player"
    | otherwise -> Right s {simAlsa = card == CardDeck, simFifo = stream}
  HoldOwnPlayer
    | simAlsa s -> Left "own player held while the card is the deck's"
    | not (simFifo s) -> Left "own player held with the stream off"
    | otherwise -> Right s {simHolder = Just BySelf}
  ReleaseOwnPlayer -> Right s {simHolder = Nothing}
  AskHold r
    | simAlsa s -> Left "peer asked to hold while the card is the deck's"
    | otherwise -> Right s {simHolder = Just (ByPeer r)}
  AskRelease _ -> Right s {simHolder = Nothing}
  AskSuspend _ -> Right s {simHolder = Nothing}
  -- A hush is only ever asked while the room's player is held and the
  -- card is not the deck's: there is a player sounding to take down.
  Hush
    | simAlsa s -> Left "a hush asked while the card is the deck's"
    | simHolder s == Nothing -> Left "a hush asked with no player held"
    | otherwise -> Right s
  _ -> Left ("MPD's outputs switched on a room whose deck carries the sound: " <> show a)

actionsOf :: [Effect] -> [Action]
actionsOf es = [a | Act a <- es]

-- | Replays one step's actions. A foreign Sendspin server takes the
-- player by itself, displacing whichever of nixtune's servers held it, and
-- the player opens the DAC only after the start hook (which is this plan)
-- has returned; so that takeover is applied after the actions.
replayStep :: Stepped -> Either String Sim
replayStep = replayWith apply

replayWith :: (Sim -> Action -> Either String Sim) -> Stepped -> Either String Sim
replayWith how s = takeover <$> foldl (\acc a -> acc >>= (`how` a)) (Right (fromOutputs (outputs (before' s)))) (actionsOf (effects s))
  where
    takeover sim
      | player (outputs (after' s)) == Just ByInterrupter = sim {simHolder = Nothing}
      | otherwise = sim

spec :: Spec
spec = describe "output switching" $ do
  it "never has MPD's ALSA output and a held player at once" $
    property $
      forAll genRun $ \r ->
        conjoin
          [ counterexample (show s) $ case replayStep s of
              Left why -> counterexample why False
              Right _ -> property True
          | s <- runEvents r
          ]
  it "ends every step with the outputs the new state asks for" $
    property $
      forAll genRun $ \r ->
        conjoin
          [ counterexample (show s) (replayStep s === Right (fromOutputs (outputs (after' s))))
          | s <- runEvents r
          ]
  it "by the Conductor: never has the card the deck's and a held player at once" $
    property $
      forAll genRun $ \r ->
        conjoin
          [ counterexample (show s) $ case replayWith applyRoute s of
              Left why -> counterexample why False
              Right _ -> property True
          | s <- runEventsWith conductorConfig r
          ]
  it "by the Conductor: ends every step with the card and the stream the new state asks for" $
    property $
      forAll genRun $ \r ->
        conjoin
          [ counterexample (show s) (replayWith applyRoute s === Right (fromOutputs (outputs (after' s))))
          | s <- runEventsWith conductorConfig r
          ]
