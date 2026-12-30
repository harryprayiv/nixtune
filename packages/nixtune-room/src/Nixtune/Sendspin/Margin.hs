-- | How long a room's link has lately taken, and the send-ahead that
-- covers it. Pure: the server times its own keep-alives to each player
-- ("Nixtune.Sendspin.Connection") and asks here what margin that needs.
--
-- WHY. A chunk is stamped to play a fixed time after it is sent: the
-- group's send-ahead, which was the player's own figure (about 200 ms)
-- and nothing else. On a wired link that is ample. A wifi link that
-- stalls for 300 ms now and then delivers chunks after their time; the
-- player falls behind a little with each, the rooms drift apart, and at
-- half a second it jumps. Measured on the kitchen on 2026-12-30: 100
-- pings, 1 to 3 lost, the worst 324 and 370 ms.
--
-- WHAT. The round trip of each keep-alive is kept for two minutes. The
-- margin a link needs is one and a half times the worst of them plus 50
-- ms, in steps of 100 ms, and never more than two seconds. A link whose
-- worst is under 100 ms needs none: such a group keeps the send-ahead
-- it always had, so only a group with a slow link in it is held back,
-- and only by what that link has shown it needs.
--
-- The margin rises as soon as a slow round trip is seen, and a
-- keep-alive not yet answered counts as one that has taken this long so
-- far, so a stalled link raises it without waiting for the answer. It
-- falls when the slow ones are two minutes old. A fall changes nothing
-- that is playing: the stream keeps the lead it has until it next
-- starts afresh, at a pause or a skip ("Nixtune.Sendspin.Audio".stamp).
module Nixtune.Sendspin.Margin
  ( Link
  , noLink
  , sample
  , worst
  , margin
  , window
  , most
  , calm
  )
where

import Data.Int (Int64)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq

-- | The round trips seen on one room's link: when, and how long, both
-- in microseconds on the server's monotonic clock. Oldest first.
newtype Link = Link (Seq (Int64, Int64))
  deriving stock (Eq, Show)

-- | Nothing seen yet.
noLink :: Link
noLink = Link Seq.empty

-- | How long a round trip is remembered: two minutes.
window :: Int64
window = 120000000

-- | The most a link's margin ever is: two seconds.
most :: Int64
most = 2000000

-- | A worst round trip under this needs no margin: 100 ms.
calm :: Int64
calm = 100000

-- | A round trip seen at a time. What is older than the window goes.
-- A time earlier than the last one seen is taken as that one, a
-- negative round trip as none, and one longer than ten times the cap as
-- that long, so nothing a clock does can undo what was seen or carry
-- the arithmetic out of range.
sample :: Int64 -> Int64 -> Link -> Link
sample at trip (Link s) = Link (Seq.dropWhileL (\(t, _) -> t < at' - window) s |> (at', max 0 (min (10 * most) trip)))
  where
    at' = case Seq.viewr s of
      _ Seq.:> (lastAt, _) -> max at lastAt
      Seq.EmptyR -> at

-- | The longest round trip within the window before a time.
worst :: Int64 -> Link -> Int64
worst now (Link s) = maximum (0 : [trip | (t, trip) <- foldr (:) [] s, t >= now - window])

-- | The send-ahead a link needs at a time, in microseconds: none when
-- its worst is calm, else one and a half times the worst plus 50 ms,
-- rounded up to a tenth of a second, at most two seconds.
margin :: Int64 -> Link -> Int64
margin now l
  | w < calm = 0
  | otherwise = min most (roundUp (w + w `div` 2 + 50000))
  where
    w = worst now l
    step = 100000
    roundUp v = ((v + step - 1) `div` step) * step
