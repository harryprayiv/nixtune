-- | How one sound gives way to another: the laws a fade follows, chosen
-- by what the fade is for, and the envelope that carries a source's gain
-- along the output's sample clock.
--
-- THE CONTEXT DECIDES THE LAW. There are two, and nothing else is used
-- for a change of what plays.
--
-- * 'Crossfade': two sounds overlap, one going and one coming. Each
--   follows equal power ("Nixtune.Deck.Curves"), so their powers add up
--   to one and the room's loudness holds steady from the first moment of
--   the overlap to the last. A skip, a seek, a new queue, the end of one
--   track running into the next.
--
-- * 'Solo': one sound against silence, going (a pause, a stop) or coming
--   (playing from silence, a resume). Its loudness moves in a straight
--   line ('Nixtune.Deck.Curves.loudnessIn'), which is what an ear hears
--   as an even fade.
--
-- A source keeps the gain it has when the law or the direction changes:
-- an envelope starts from the position along its law that gives the gain
-- the source has at that moment, so a fade that is turned around never
-- jumps.
module Nixtune.Deck.Fades
  ( Law (..)
  , lawGain
  , lawPosition
  , Envelope (..)
  , steady
  , fadeTo
  , gainAt
  , envelopeEnd
  , envelopeDone
  , envelopeRises
  , envelopeFalls
  ) where

import Nixtune.Deck.Curves (equalPowerIn, equalPowerPosition, loudnessIn, loudnessPosition)

-- | Which of the two laws a fade follows.
data Law
  = -- | Equal power: for two sounds overlapping.
    Crossfade
  | -- | Even loudness: for one sound against silence.
    Solo
  deriving stock (Eq, Show)

-- | The gain at a position along a law, 0 (silent) to 1 (full).
lawGain :: Law -> Double -> Double
lawGain Crossfade = equalPowerIn
lawGain Solo = loudnessIn

-- | The position along a law that gives a gain.
lawPosition :: Law -> Double -> Double
lawPosition Crossfade = equalPowerPosition
lawPosition Solo = loudnessPosition

-- | A source's gain over the output's sample clock: along a law, from
-- one position to another, starting at a frame and lasting some frames.
-- Gain 1 is the source at full level, before the volume is applied.
data Envelope = Envelope
  { -- | The law the fade follows.
    envLaw :: !Law
  , -- | The position along the law at the start, 0 to 1.
    envFrom :: !Double
  , -- | The position at the end: 1 for a fade in, 0 for a fade out.
    envTo :: !Double
  , -- | The frame of the output clock the fade starts at.
    envStart :: !Int
  , -- | How many frames it takes.
    envLength :: !Int
  }
  deriving stock (Eq, Show)

-- | Full gain from the beginning of time.
steady :: Envelope
steady = Envelope Crossfade 1 1 0 0

-- | A fade from the gain a source has now to full (1) or silence (0),
-- along a law, starting at a frame and lasting some frames.
fadeTo :: Law -> Double -> Double -> Int -> Int -> Envelope
fadeTo law gainNow target start len = Envelope law (lawPosition law gainNow) target start len

-- | The gain at a frame of the output clock.
gainAt :: Envelope -> Int -> Double
gainAt Envelope {..}
  | envLength <= 0 = const (lawGain envLaw envTo)
  | otherwise = \f ->
      let u = max 0 (min 1 (fromIntegral (f - envStart) / fromIntegral envLength))
       in lawGain envLaw (envFrom + (envTo - envFrom) * u)

-- | The frame the envelope reaches its end.
envelopeEnd :: Envelope -> Int
envelopeEnd e = envStart e + max 0 (envLength e)

-- | Whether the envelope has reached its end by the given frame.
envelopeDone :: Envelope -> Int -> Bool
envelopeDone e f = f >= envelopeEnd e

-- | Whether the envelope is a fade in, not yet over at the given frame.
envelopeRises :: Envelope -> Int -> Bool
envelopeRises e f = envTo e > envFrom e && not (envelopeDone e f)

-- | Whether the envelope fades to silence (over or not).
envelopeFalls :: Envelope -> Bool
envelopeFalls e = envTo e <= 0
