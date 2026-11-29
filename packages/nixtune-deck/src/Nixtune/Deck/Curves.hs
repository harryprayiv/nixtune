-- | The curves sound can get louder or quieter along, as functions on
-- [0, 1]. This is the table nixtune works from. Which curve is used where
-- is decided by the two modules that use them: "Nixtune.Deck.Fades" for
-- what plays when one sound gives way to another, and
-- "Nixtune.Deck.Level" for the volume.
--
-- Each curve is a gain (an amplitude factor) against the fraction of
-- the change done. A rising curve goes from 0 at 0 to 1 at 1. Where the
-- table gives a pair, the falling half is listed beside it.
--
-- @
-- curve           gain at the middle   what it suits
-- linear          0.500  (-6.0 dB)     correlated sound, short mechanical cuts
-- equal power     0.707  (-3.0 dB)     crossfading two unrelated tracks
-- S-curve         0.500  (-6.0 dB)     smooth acceleration and deceleration
-- power, k < 1    0.5^k                fast at first, trailing off slowly
-- power, k > 1    0.5^k                slow at first, fast at the end
-- dipped          0.250 (-12.0 dB)     a deliberate dip in the middle
-- equal gain      0.707  (-3.0 dB)     splices of a millisecond or two
-- slow fade       0.707  (-3.0 dB)     see 'slowFadeOut'
-- @
--
-- Two of them carry the deck's crossfades and fades. A crossfade
-- between two unrelated tracks keeps the room's loudness steady when the
-- two powers add up to one, and equal power does that with no corner at
-- either end ('equalPowerIn', 'equalPowerOut'). Equal gain also adds up
-- to one, but its gain leaves zero with an infinite slope, so a long fade
-- with it starts with a jump; it is only right for a splice too short to
-- hear as a fade. A fade with nothing under it, to silence or up from it,
-- is heard as even when its LOUDNESS changes evenly, which is what
-- 'loudnessIn' does.
--
-- The others are offered for the volume, where an audible shape is a
-- choice and not a fault.
module Nixtune.Deck.Curves
  ( -- * Rising curves
    linear
  , sCurve
  , powerCurve
  , loudnessIn
  , loudnessExponent

    -- * Pairs
  , equalPowerIn
  , equalPowerOut
  , equalGainIn
  , equalGainOut
  , dippedIn
  , dippedOut

    -- * The slow fade
  , slowFadeOut

    -- * Inverses
  , equalPowerPosition
  , loudnessPosition
  ) where

-- | The fraction, kept to [0, 1].
unit :: Double -> Double
unit = max 0 . min 1

-- | g(t) = t.
linear :: Double -> Double
linear = unit

-- | The raised cosine: g(t) = (1 - cos(pi t)) / 2. Flat at both ends.
sCurve :: Double -> Double
sCurve t = (1 - cos (pi * unit t)) / 2

-- | g(t) = t^k. Under 1 it moves most of the way early and trails off;
-- over 1 it holds back and moves most of the way late.
powerCurve :: Double -> Double -> Double
powerCurve k t = unit t ** max 0.05 k

-- | The exponent that makes loudness move evenly. Loudness grows as
-- about the 0.6th power of amplitude (Stevens' power law: 0.3 of
-- intensity, which is amplitude squared), so a gain of t^(1/0.6) is heard
-- as loudness rising in a straight line.
loudnessExponent :: Double
loudnessExponent = 5 / 3

-- | A fade heard as even: loudness from nothing to full in a straight
-- line. Half way through, the gain is 0.315 (-10 dB), which is half as
-- loud. It leaves zero with no slope, so it has no corner at either end.
loudnessIn :: Double -> Double
loudnessIn t = unit t ** loudnessExponent

-- | Equal power, rising: sin(pi t / 2).
equalPowerIn :: Double -> Double
equalPowerIn t = sin (pi / 2 * unit t)

-- | Equal power, falling: cos(pi t / 2). The squares of the pair add up
-- to one at every t.
equalPowerOut :: Double -> Double
equalPowerOut t = cos (pi / 2 * unit t)

-- | Equal gain, rising: sqrt t. The powers (t and 1 - t) add up to one.
equalGainIn :: Double -> Double
equalGainIn t = sqrt (unit t)

-- | Equal gain, falling: sqrt (1 - t).
equalGainOut :: Double -> Double
equalGainOut t = sqrt (1 - unit t)

-- | Dipped, rising: t^2.
dippedIn :: Double -> Double
dippedIn t = unit t ^ (2 :: Int)

-- | Dipped, falling: (1 - t)^2. Each is a quarter at the middle, so the
-- pair dips 12 dB there.
dippedOut :: Double -> Double
dippedOut t = (1 - unit t) ^ (2 :: Int)

-- | The slow fade as the table gives it: cos(pi/4 ((2t - 1)^3 + 1)),
-- falling from 1 to 0. It is 0.707 at the middle, not the 0.5 the table
-- says, and its slope is zero at the start and at the middle and steepest
-- at the very end (-4.7, three times equal power's -1.57). It is kept
-- here as the table has it, and used nowhere: a fade that is steepest in
-- its last moment is not gradual. The level's sneak glide does what the
-- table wanted from it.
slowFadeOut :: Double -> Double
slowFadeOut t = cos (pi / 4 * ((2 * unit t - 1) ^ (3 :: Int) + 1))

-- | Where along equal power a gain is: the t with 'equalPowerIn' t = a.
equalPowerPosition :: Double -> Double
equalPowerPosition a = asin (unit a) / (pi / 2)

-- | Where along 'loudnessIn' a gain is.
loudnessPosition :: Double -> Double
loudnessPosition a = unit a ** (1 / loudnessExponent)
