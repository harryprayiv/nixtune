-- | The loop button: one button for what MPD keeps as two switches,
-- | repeat and single. A press steps to the next of four settings and
-- | round to the first:
-- |
-- |   off     the queue plays to its end and stops
-- |   all     the queue plays round and round      repeat 1, single 0
-- |   one     the track that is playing, again     repeat 1, single 1
-- |   stop    stop at the end of this track        repeat 0, single oneshot
-- |
-- | Stop uses MPD's oneshot single, which stops after the track that is
-- | playing and then turns itself off, so the next play is an ordinary
-- | one and the button is back at off without anybody pressing it. MPD
-- | can also be left with single on and repeat off by another client
-- | (Home Assistant, mpc), which stops after every track; the button
-- | shows that as stop too, and the next press turns it off.
-- |
-- | Arithmetic only: what the setting is, which comes next, and the
-- | lines that set it (Deeds.loopStepped sends them).
module Loop
  ( Loop(..)
  , loopOf
  , next
  , commands
  , glyph
  , title
  ) where

import Prelude

import Mpd (Single(..), Status)

data Loop = LoopOff | LoopAll | LoopOne | LoopStop

derive instance eqLoop :: Eq Loop

-- | The setting MPD's two switches add up to.
loopOf :: Status -> Loop
loopOf s
  | s.repeat && s.single /= SingleOff = LoopOne
  | s.repeat = LoopAll
  | s.single /= SingleOff = LoopStop
  | otherwise = LoopOff

next :: Loop -> Loop
next = case _ of
  LoopOff -> LoopAll
  LoopAll -> LoopOne
  LoopOne -> LoopStop
  LoopStop -> LoopOff

-- | Both switches, every time, so the setting arrives whole whatever
-- | another client left them at.
commands :: Loop -> Array String
commands = case _ of
  LoopOff -> [ "repeat 0", "single 0" ]
  LoopAll -> [ "repeat 1", "single 0" ]
  LoopOne -> [ "repeat 1", "single 1" ]
  LoopStop -> [ "repeat 0", "single oneshot" ]

-- | The glyph each setting is drawn with (index.html, ICONS).
glyph :: Loop -> String
glyph = case _ of
  LoopOff -> "repeat"
  LoopAll -> "repeat"
  LoopOne -> "single"
  LoopStop -> "stopafter"

title :: Loop -> String
title = case _ of
  LoopOff -> "Loop: off. Press to repeat the queue."
  LoopAll -> "Loop: the queue repeats. Press to repeat this track."
  LoopOne -> "Loop: this track repeats. Press to stop after this track."
  LoopStop -> "Loop: stopping after this track. Press to turn looping off."
