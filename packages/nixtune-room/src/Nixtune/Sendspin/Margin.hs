-- | How long a room's link has lately taken, the send-ahead that covers
-- it, and when a group that is playing may be moved onto a longer one.
-- Pure: the server times its own keep-alives to each player
-- ("Nixtune.Sendspin.Connection") and asks here.
--
-- Specified in .inference/nixtune-multiroom.allium: entity GroupStream,
-- rules LinkTimed, TimelineStarts, TimelineRaisedForALink, and the
-- invariants NoUnannouncedMove and RaisesAreRare.
--
-- WHY. A chunk is stamped to play a fixed time after it is sent. That
-- time was the player's own figure, about 250 ms. A wifi link that
-- stalls for longer delivers chunks after their time, and the player
-- plays silence for each: stutter, with nothing in its journal.
-- Measured from the lab to the kitchen on 2026-12-30: round trips of
-- 290, 321, 525 and 644 ms.
--
-- WHAT A LINK NEEDS. The round trip of each keep-alive is kept for
-- thirty minutes. The need is one and a half times the worst of them
-- plus 50 ms, in steps of 100 ms, at most two seconds; none while the
-- worst is under 100 ms, so a wired group is sent as it always was.
--
-- WHEN IT IS ACTED ON. A first version raised the send-ahead whenever
-- the need rose. On the rooms that moved the timeline seven times in
-- twelve minutes, unannounced, and each player was left to find its
-- place by itself. So:
--
--   * When a timeline starts (the first chunk, or after a stop), the
--     send-ahead held for the links is twice the need at that moment,
--     at most two seconds. Twice, so that a link has to get twice as
--     bad as it has been before anything is done again.
--   * While a timeline plays, what is held changes only when the need
--     has grown past it, and then at most once in two minutes. The
--     server restarts the timeline for every player at once, with a
--     clear, which is a short dropout in every room together.
--   * It never falls while a timeline plays.
module Nixtune.Sendspin.Margin
  ( Link
  , noLink
  , sample
  , worst
  , margin
  , window
  , most
  , calm
  , Held (..)
  , noneHeld
  , boost
  , cooldown
  , Moment (..)
  , decide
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

-- | How long a round trip is remembered: thirty minutes, so a room
-- that leaves a group and comes back the same evening starts with what
-- its link showed.
window :: Int64
window = 1800000000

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

-- | What is held for the links of a group while its timeline plays:
-- the send-ahead, and when it was last raised under a playing timeline.
data Held = Held
  { hAhead :: Int64
  , hRaisedAt :: Maybe Int64
  }
  deriving stock (Eq, Show)

-- | Nothing held: no timeline has started yet.
noneHeld :: Held
noneHeld = Held 0 Nothing

-- | What is held for a need: twice it, at most the cap.
boost :: Int64 -> Int64
boost need = min most (2 * max 0 need)

-- | The least time between two raises under a playing timeline: two
-- minutes.
cooldown :: Int64
cooldown = 120000000

-- | Where the timeline is when a chunk is about to be stamped.
data Moment
  = -- | There is no timeline: the stream is starting.
    Fresh
  | -- | There is one and it is being abandoned because the chunk came
    -- too late for it (after a stop, or a join that asks for more).
    Late
  | -- | There is one and it goes on.
    Playing
  deriving stock (Eq, Show)

-- | What to hold now, and whether the playing timeline has to be
-- restarted for it. Given the time, the need the links of the rooms
-- streaming have now, where the timeline is, and what is held.
--
-- Fresh: hold twice the need, whatever was held. Late: the same, but
-- never less than was held, since the players stay on. Neither asks
-- for a restart, since one is happening. Playing: a raise, and a
-- restart, only when the need has grown past what is held and the last
-- raise is two minutes old or there was none.
decide :: Int64 -> Int64 -> Moment -> Held -> (Held, Bool)
decide now need moment held = case moment of
  Fresh -> (Held (boost need) Nothing, False)
  Late -> (Held (max (hAhead held) (boost need)) (hRaisedAt held), False)
  Playing
    | need > hAhead held && rested -> (Held (boost need) (Just now), True)
    | otherwise -> (held, False)
  where
    rested = maybe True (\t -> now - t >= cooldown) (hRaisedAt held)
