-- | The level's fader and the fade window, as arithmetic. Nothing here
-- | draws (Player) or performs anything (Deeds).
-- |
-- | THE FADER'S TRAVEL IS IN DECIBELS. The deck reads MPD's level as
-- | percent = 10^(dB/60) (packages/nixtune-deck, Level.hs), so equal
-- | steps of the old slider were nowhere near equal steps of loudness:
-- | 100 to 50 is 18 dB, 50 to 25 is 18 dB more, and a room that sits at
-- | 20 (-42 dB) had all of its useful range in the first fifth of the
-- | slider and the other four fifths were too loud to use. Here the
-- | travel is a straight line in dB, rangeDb long, ending at the host's
-- | ceiling (services.nixtune.mpd.maxVolume, Caps.maxVolume). A room
-- | whose ceiling is 45 has -81 dB to -21 dB across its whole width, so
-- | a level of 20 sits about two thirds of the way along.
-- |
-- | Everything below the fader's floor is silence as far as a room is
-- | concerned, and silence is the mute button's.
-- |
-- | THE FADER MOVES BY HOW FAR IT IS DRAGGED, never to where it is
-- | touched. A press anywhere on it changes nothing; the level follows
-- | the movement from there, and goes on following it if the pointer
-- | leaves the fader. So a thumb landing on it, a stray click, or a
-- | drag begun at the wrong end can never jump the room to a new level.
-- | With shift held a mouse drag moves a quarter as far, for fine work.
-- |
-- | THE FADE WINDOW is dragged the same way: sideways across it steps
-- | Kissaten mode's crossfade through its stops (Types.kissFades), one
-- | stop for every stopPx of movement.
module Fader
  ( rangeDb
  , stepDb
  , fineShare
  , dbOf
  , levelOf
  , floorOf
  , positionOf
  , levelAt
  , dragged
  , stepped
  , marks
  , wheelPx
  , stopPx
  , stopAfter
  ) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Number as Number

-- | How many decibels the fader's travel spans, from its top down.
rangeDb :: Number
rangeDb = 60.0

-- | One notch of a mouse wheel or one arrow key, in decibels.
stepDb :: Number
stepDb = 1.5

-- | How far a drag with shift held moves, as a share of an ordinary one.
fineShare :: Number
fineShare = 0.25

-- | A level on MPD's 0 to 100, in decibels below full. 0 is silence,
-- | which has no figure; it is read as 1.
dbOf :: Int -> Number
dbOf p = 60.0 * Number.log (toNumber (max 1 p) / 100.0) / Number.ln10

-- | A figure in decibels as a level on MPD's 0 to 100.
levelOf :: Number -> Int
levelOf d = clamp 0 100 (round (100.0 * Number.pow 10.0 (d / 60.0)))

-- | The lowest level the fader reaches under a ceiling: rangeDb below
-- | it, and never 0.
floorOf :: Int -> Int
floorOf top = max 1 (levelOf (dbOf top - rangeDb))

-- | How far along the fader a level is, 0 to 1, under a ceiling.
positionOf :: Int -> Int -> Number
positionOf top v
  | v <= 0 = 0.0
  | otherwise = clamp 0.0 1.0 ((dbOf v - (dbOf top - rangeDb)) / rangeDb)

-- | The level at a place along the fader, under a ceiling.
levelAt :: Int -> Number -> Int
levelAt top p = clamp (floorOf top) top (levelOf (dbOf top - rangeDb + clamp 0.0 1.0 p * rangeDb))

-- | Where a drag has taken the fader: from where it was, by a movement
-- | of the pointer across a fader this wide, fine or not.
dragged :: Number -> Number -> Number -> Boolean -> Number
dragged at dx width fine
  | width <= 0.0 = at
  | otherwise = clamp 0.0 1.0 (at + dx / width * (if fine then fineShare else 1.0))

-- | One step up (1) or down (-1) from a level, under a ceiling: stepDb,
-- | and never less than one point of MPD's scale, which near the floor
-- | is more than stepDb.
stepped :: Int -> Int -> Int -> Int
stepped top dir v =
  let
    w = levelAt top (positionOf top v + toNumber dir * stepDb / rangeDb)
    lowest = floorOf top
  in
    if dir > 0 then clamp lowest top (max w (v + 1))
    else clamp lowest top (min w (v - 1))

-- | The ruler under the fader: a mark every 6 dB below the ceiling, as
-- | places along it, with every other one major. With the travel in
-- | decibels they are evenly spaced, so the marks are the scale.
marks :: Array { at :: Number, major :: Boolean }
marks =
  map (\k -> { at: 1.0 - toNumber k * 6.0 / rangeDb, major: k `mod` 2 == 0 })
    (Array.range 0 (round (rangeDb / 6.0)))

-- | How far a wheel or a trackpad scrolls over the fader for one step,
-- | in pixels: one notch of a mouse wheel, as browsers report it.
wheelPx :: Number
wheelPx = 100.0

-- | How far the fade window is dragged for one stop of the crossfade,
-- | in pixels.
stopPx :: Number
stopPx = 12.0

-- | The stop a drag of the fade window has reached: from the stop it
-- | was on at the press, by a movement across, among this many stops.
stopAfter :: Int -> Number -> Int -> Int
stopAfter from dx count = clamp 0 (max 0 (count - 1)) (from + round (dx / stopPx))
