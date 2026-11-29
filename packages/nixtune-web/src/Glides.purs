-- | How the level moves in Kissaten mode, as the page shows it: the
-- | glides the deck offers, in the order the key steps through them, and
-- | the shape of each, for the curve's window and the light behind the
-- | fader. The deck does the moving (packages/nixtune-deck, Level.hs);
-- | this only draws what it will do.
-- |
-- |   sneak     drifts to the new level too slowly to notice: an S-curve
-- |             in decibels, about 1 dB a second, 2 to 20 seconds
-- |   straight  gain in a straight line
-- |   ease      eases out of the old level and into the new
-- |   settle    most of the way at once, then settles
-- |   linger    holds back, then goes most of the way late
-- |
-- | Crossfades between tracks never follow any of these. The deck always
-- | crossfades in equal power and fades to and from silence with even
-- | loudness, whatever is chosen here.
module Glides
  ( glides
  , defaultGlide
  , nextGlide
  , glideShape
  , glideTitle
  , glidePoints
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number

-- | The glides, as the deck names them, in the order the key steps.
glides :: Array String
glides = [ "sneak", "straight", "ease", "settle", "linger" ]

-- | What the bar shows before the deck has said anything.
defaultGlide :: String
defaultGlide = "sneak"

-- | The glide after this one, and round to the first.
nextGlide :: String -> String
nextGlide g = case Array.elemIndex g glides of
  Just i -> fromMaybe defaultGlide (Array.index glides ((i + 1) `mod` Array.length glides))
  Nothing -> defaultGlide

-- | The glide's shape, progress against time, both 0 to 1.
glideShape :: String -> Number -> Number
glideShape g t0 =
  let
    t = clamp 0.0 1.0 t0
  in
    case g of
      "straight" -> t
      "settle" -> Number.sqrt t
      "linger" -> t * t
      -- sneak and ease are both S-curves; sneak's is in decibels and
      -- slow, which the window says in words.
      _ -> (1.0 - Number.cos (Number.pi * t)) / 2.0

-- | What the key and the window say about a glide.
glideTitle :: String -> String
glideTitle = case _ of
  "sneak" -> "sneak: the level drifts there too slowly to notice"
  "straight" -> "straight: the gain moves in a straight line"
  "ease" -> "ease: out of the old level and into the new"
  "settle" -> "settle: most of the way at once, then settles"
  "linger" -> "linger: holds back, then goes most of the way late"
  other -> other

-- | Forty-nine points along a glide, 0 to 1 each way.
glidePoints :: String -> Array { x :: Number, y :: Number }
glidePoints g = map (\i -> let x = toNumber i / 48.0 in { x, y: glideShape g x }) (Array.range 0 48)
