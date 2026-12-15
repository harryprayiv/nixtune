-- | The volume: the mapping between the percentage a page shows and
-- decibels, and how the level travels from where it is to where a person
-- put it.
--
-- A change of level is a MOTION: from one level to another over a time,
-- along a curve from "Nixtune.Deck.Curves". In Kissaten mode the curve is
-- the person's choice, a 'Glide', and this is the one place the deck lets
-- a curve with a character of its own be heard. Outside Kissaten mode the
-- level moves 'Promptly'. Fades between tracks never use any of this;
-- they follow "Nixtune.Deck.Fades".
--
-- THE GLIDES, named for what they do:
--
-- @
-- sneak     the level drifts to its new place too slowly and smoothly to
--           notice: an S-curve in decibels at about 1 dB a second, 2 to
--           20 seconds (the table's slow fade, done so it is gradual)
-- straight  gain in a straight line (the table's linear)
-- ease      eases out of the old level and into the new (the S-curve)
-- settle    most of the way at once, then settles (power, k = 0.5)
-- linger    holds back, then goes most of the way late (power, k = 2)
-- @
--
-- straight, ease, settle and linger move the gain itself, at about 10 dB
-- a second, between 0.6 and 4 seconds. A gain curve has a character an
-- ear can follow (straight rushes the start of a rise from quiet); that
-- is the point of choosing one.
--
-- PROMPTLY, outside Kissaten mode, is an S-curve in decibels at about
-- 24 dB a second, between 0.15 and 2.5 seconds: quick, and never faster
-- than half a decibel in 10 ms, the step a leveling deck writes the card
-- in.
--
-- TIMED, in either mode, is the S-curve in decibels of sneak, over
-- exactly the time asked for and no other. It is what a client asks for
-- through the Conductor when the time is set somewhere else, such as a
-- Home Assistant scene whose lights fade over the same time, so the
-- room's sound and its lights arrive together. A fade to silence goes
-- through the floor like any other motion in decibels.
--
-- A NEW TARGET WHILE MOVING, as every step of a drag is, keeps the motion
-- going: in the same direction the motion carries on from where it is on
-- its curve, so a hand on the fader never stalls the level at the slow
-- start of a curve. A turn back or a different pace starts afresh from
-- where the level is. The level never jumps either way. A timed motion
-- always starts afresh, so it takes the time it was given.
module Nixtune.Deck.Level
  ( -- * Decibels and the page's percentage
    muteDb
  , floorDb
  , isMute
  , percentToDb
  , dbToPercent
  , dbToAmp
  , ampToDb

    -- * Glides
  , Glide (..)
  , allGlides
  , glideName
  , readGlide
  , defaultGlide
  , Pace (..)

    -- * Motion
  , Motion (..)
  , moveTo
  , levelAt
  , motionDone
  , motionEnd
  , durationFor
  ) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.Curves (linear, powerCurve, sCurve)

-- ---------------------------------------------------------------------
-- Decibels
-- ---------------------------------------------------------------------

-- | Where 0% is: far enough under everything else to be silence, and a
-- finite number so the arithmetic stays finite.
muteDb :: Double
muteDb = -200

-- | Under this the room hears nothing over what was playing. A motion in
-- decibels to silence goes to here and then the rest of the way, and one
-- up from silence starts here.
floorDb :: Double
floorDb = -72

-- | Whether a level is silence.
isMute :: Double -> Bool
isMute d = d <= muteDb + 1

-- | The page's percentage as decibels under full: the mapping alsamixer
-- uses for a control wider than 24 dB, percent = 10^(dB/60). 0% is
-- silence.
percentToDb :: Int -> Double
percentToDb p
  | p <= 0 = muteDb
  | p >= 100 = 0
  | otherwise = 60 * logBase 10 (fromIntegral p / 100)

-- | Decibels as the page's percentage, the nearest whole one.
dbToPercent :: Double -> Int
dbToPercent d
  | isMute d = 0
  | otherwise = max 0 (min 100 (round (100 * 10 ** (d / 60) :: Double)))

-- | The factor applied to the samples.
dbToAmp :: Double -> Double
dbToAmp d
  | isMute d = 0
  | otherwise = 10 ** (d / 20)

-- | A factor as decibels; nothing at all is 'muteDb'.
ampToDb :: Double -> Double
ampToDb a
  | a <= 1.0e-10 = muteDb
  | otherwise = max muteDb (20 * logBase 10 a)

-- ---------------------------------------------------------------------
-- Glides
-- ---------------------------------------------------------------------

-- | How the level moves in Kissaten mode, chosen on the page.
data Glide = Sneak | Straight | Ease | Settle | Linger
  deriving stock (Eq, Show, Enum, Bounded)

-- | Every glide, in the order the page steps through them.
allGlides :: [Glide]
allGlides = [minBound .. maxBound]

-- | The glide's name, as the pages say it.
glideName :: Glide -> B.ByteString
glideName = \case
  Sneak -> "sneak"
  Straight -> "straight"
  Ease -> "ease"
  Settle -> "settle"
  Linger -> "linger"

-- | A glide by its name.
readGlide :: B.ByteString -> Maybe Glide
readGlide n = lookup n [(glideName g, g) | g <- allGlides]

-- | The glide a deck starts with.
defaultGlide :: Glide
defaultGlide = Sneak

-- | How a motion is paced: along a glide (Kissaten mode), promptly,
-- over a time in seconds that somebody else chose, or along a glide's
-- curve over a time somebody else chose (a preset recalled from the
-- mixer, which moves several rooms and has them arrive together).
data Pace = Gliding !Glide | Promptly | Timed !Double | Shaped !Glide !Double
  deriving stock (Eq, Show)

data Domain = Decibels | Gain

-- | A pace's curve, what it moves, its speed in dB a second, and its
-- shortest and longest time in seconds.
data Plan = Plan Domain (Double -> Double) Double Double Double

planOf :: Pace -> Plan
planOf = \case
  Gliding Sneak -> Plan Decibels sCurve 1 2 20
  Gliding Straight -> Plan Gain linear 10 0.6 4
  Gliding Ease -> Plan Gain sCurve 10 0.6 4
  Gliding Settle -> Plan Gain (powerCurve 0.5) 10 0.6 4
  Gliding Linger -> Plan Gain (powerCurve 2) 10 0.6 4
  Promptly -> Plan Decibels sCurve 24 0.15 2.5
  -- The speed and the bounds are unused: 'durationFor' takes the time.
  Timed s -> Plan Decibels sCurve 1 s s
  Shaped g s -> let Plan domain curve _ _ _ = planOf (Gliding g) in Plan domain curve 1 s s

-- ---------------------------------------------------------------------
-- Motion
-- ---------------------------------------------------------------------

-- | The level on its way from one place to another. Times are seconds
-- on whatever clock the caller keeps.
data Motion = Motion
  { -- | How it moves.
    mvPace :: !Pace
  , -- | Where it started, in dB.
    mvFrom :: !Double
  , -- | Where it is going, in dB.
    mvTo :: !Double
  , -- | When it started.
    mvStart :: !Double
  , -- | How long it takes.
    mvLength :: !Double
  , -- | How far along its curve it already was when it started: 0 for a
    -- fresh motion, more for one carried on from an earlier one.
    mvFromU :: !Double
  }
  deriving stock (Eq, Show)

-- | A level above the floor, for arithmetic in decibels.
floored :: Double -> Double
floored = max floorDb

-- | How long a pace takes between two levels, in seconds.
durationFor :: Pace -> Double -> Double -> Double
durationFor (Timed s) _ _ = max 0 s
durationFor (Shaped _ s) _ _ = max 0 s
durationFor pace a b =
  let Plan _ _ speed shortest longest = planOf pace
   in max shortest (min longest (abs (floored b - floored a) / speed))

-- | When a motion ends.
motionEnd :: Motion -> Double
motionEnd m = mvStart m + mvLength m

-- | Whether a motion is over at a time.
motionDone :: Motion -> Double -> Bool
motionDone m t = t >= motionEnd m

-- | How far along its curve a motion is at a time, 0 to 1.
progress :: Motion -> Double -> Double
progress m t =
  let u0 = mvFromU m
      x = if mvLength m <= 0 then 1 else max 0 (min 1 ((t - mvStart m) / mvLength m))
   in u0 + (1 - u0) * x

-- | The level at a time, in dB. Exactly the target from the end on.
levelAt :: Motion -> Double -> Double
levelAt m t
  | motionDone m t = mvTo m
  | otherwise =
      let Plan domain shape _ _ _ = planOf (mvPace m)
          g0 = shape (mvFromU m)
          g = shape (progress m t)
          frac = if 1 - g0 < 1.0e-9 then 1 else (g - g0) / (1 - g0)
       in case domain of
            Decibels ->
              let a = floored (mvFrom m)
                  b = floored (mvTo m)
               in a + (b - a) * frac
            Gain ->
              let a = dbToAmp (mvFrom m)
                  b = dbToAmp (mvTo m)
               in ampToDb (a + (b - a) * frac)

-- | The motion that takes the level from where it is (pos, at time now)
-- to a target, given the motion it is in, if any. Nothing when the level
-- is already there.
moveTo :: Pace -> Maybe Motion -> Double -> Double -> Double -> Maybe Motion
moveTo pace current pos now target
  | here = Nothing
  | otherwise = Just $ case current of
      Just m
        | not (motionDone m now)
        , not (timed pace)
        , mvPace m == pace
        , signum (target - pos) == signum (mvTo m - mvFrom m) ->
            Motion pace pos target now (durationFor pace pos target) (progress m now)
      _ -> Motion pace pos target now (durationFor pace pos target) 0
  where
    here = target == pos || (isMute target && isMute pos)
    timed = \case
      Timed _ -> True
      Shaped _ _ -> True
      _ -> False
