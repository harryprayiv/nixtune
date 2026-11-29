-- | How sound gets louder and quieter: the fade curves, the power
-- envelopes a fade is made of, the weighted level, and the mapping
-- between the percentage a page shows and decibels.
--
-- Two kinds of motion live here, and they answer different questions.
--
-- A FADE takes a known time: a track fading out under a skip, the next
-- one fading in. Its shape is a 'Curve' over that time, and it moves
-- POWER, not amplitude, so two fades that cross keep the sum of their
-- powers constant. That is an equal-power crossfade: the room's
-- loudness holds steady while one track gives way to the other.
--
-- The LEVEL is where a person put the volume. It moves like a weight on
-- a critically damped spring, in decibels, with speed limits up and
-- down, so a frantic hand on the fader turns into a smooth, unhurried
-- change and never a jump.
module Nixtune.Deck.Shape
  ( -- * Curves
    Curve (..)
  , plainCurve
  , curveFromSettings
  , curveAt

    -- * Power envelopes
  , Envelope (..)
  , steady
  , powerAt
  , envelopeEnd
  , envelopeDone

    -- * The level
  , Spring (..)
  , springFor
  , springStep
  , muteDb
  , floorDb
  , isMute
  , percentToDb
  , dbToPercent
  , dbToAmp
  , upSpeed
  , downSpeed
  ) where

-- ---------------------------------------------------------------------
-- Curves
-- ---------------------------------------------------------------------

-- | A fade's shape: a power curve of the given order on each side of a
-- pivot, meeting at (pivot, pivot). Order 1 is a straight line; higher
-- orders ease in and out more. The pivot moves the steep part earlier
-- or later.
data Curve = Curve
  { curveOrder :: !Int
  , curvePivot :: !Double
  }
  deriving stock (Eq, Show)

-- | The curve outside Kissaten mode.
plainCurve :: Curve
plainCurve = Curve 3 0.5

-- | The curve the page's knob chose: order 1 to 5, pivot 0 to 100.
curveFromSettings :: Int -> Int -> Curve
curveFromSettings o p = Curve (max 1 (min 5 o)) (fromIntegral (max 0 (min 100 p)) / 100)

-- | The curve at x, from 0 at 0 to 1 at 1, never falling.
curveAt :: Curve -> Double -> Double
curveAt (Curve n p) x
  | x <= 0 = 0
  | x >= 1 = 1
  | p <= 0 = 1 - (1 - x) ^ n
  | p >= 1 = x ^ n
  | x < p = p * (x / p) ^ n
  | otherwise = 1 - (1 - p) * ((1 - x) / (1 - p)) ^ n

-- ---------------------------------------------------------------------
-- Power envelopes
-- ---------------------------------------------------------------------

-- | A source's power over the output's sample clock: from one power to
-- another along a curve, starting at a frame and lasting some frames.
-- Power 1 is the source at full level; the amplitude applied to its
-- samples is the square root.
data Envelope = Envelope
  { envFrom :: !Double
  , envTo :: !Double
  , envStart :: !Int
  , envLength :: !Int
  , envCurve :: !Curve
  }
  deriving stock (Eq, Show)

-- | Full power from the beginning of time.
steady :: Envelope
steady = Envelope 1 1 0 1 plainCurve

-- | The power at a frame of the output clock.
powerAt :: Envelope -> Int -> Double
powerAt Envelope {..} f
  | envLength <= 0 = envTo
  | otherwise =
      let x = fromIntegral (f - envStart) / fromIntegral envLength
       in envFrom + (envTo - envFrom) * curveAt envCurve x

-- | The frame the envelope reaches its end.
envelopeEnd :: Envelope -> Int
envelopeEnd e = envStart e + max 0 (envLength e)

-- | Whether the envelope has reached its end by the given frame.
envelopeDone :: Envelope -> Int -> Bool
envelopeDone e f = f >= envelopeEnd e

-- ---------------------------------------------------------------------
-- The level
-- ---------------------------------------------------------------------

-- | Where 0% is: far enough under everything else to be silence, and a
-- finite number so the spring's arithmetic stays finite.
muteDb :: Double
muteDb = -200

-- | Under this the room hears nothing over what was playing; a level
-- going down that reaches it goes the rest of the way at once, and a
-- level coming up from under it starts here.
floorDb :: Double
floorDb = -72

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

dbToPercent :: Double -> Int
dbToPercent d
  | isMute d = 0
  | otherwise = max 0 (min 100 (round (100 * 10 ** (d / 60) :: Double)))

-- | The factor applied to the samples.
dbToAmp :: Double -> Double
dbToAmp d
  | isMute d = 0
  | otherwise = 10 ** (d / 20)

-- | The fastest the level rises and falls, in dB per second.
upSpeed, downSpeed :: Double
upSpeed = 24
downSpeed = 60

-- | A critically damped spring with speed limits.
data Spring = Spring
  { springOmega :: !Double
  , springUp :: !Double
  , springDown :: !Double
  }
  deriving stock (Eq, Show)

-- | The spring whose damper covers 95% of a move in the given
-- milliseconds.
springFor :: Int -> Spring
springFor damperMs = Spring (4.74 / (fromIntegral (max 200 damperMs) / 1000)) upSpeed downSpeed

-- | One step of the spring: position and velocity in dB and dB/s, the
-- goal, and the step in seconds. Returns the new position and velocity
-- and whether it has arrived, which it does exactly, never past the
-- goal.
springStep :: Spring -> Double -> Double -> Double -> Double -> (Double, Double, Bool)
springStep (Spring w up down) pos vel goal dt =
  let d = goal - pos
      acc0 = w * w * d - 2 * w * vel
      acc1 = if acc0 > 0 && vel >= 0 && acc0 > 2 * up then 2 * up else acc0
      acc = if acc1 < 0 && vel <= 0 && acc1 < -2 * down then -2 * down else acc1
      vel' = max (-down) (min up (vel + acc * dt))
      next = pos + vel' * dt
      passed = (d > 0 && next > goal) || (d < 0 && next < goal)
   in if passed || (abs (goal - next) < 0.15 && abs vel' < 0.5)
        then (goal, 0, True)
        else (next, vel', False)
