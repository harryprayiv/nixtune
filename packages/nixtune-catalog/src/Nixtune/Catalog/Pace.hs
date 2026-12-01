-- | How hard the catalog may work, and when. Arithmetic only: nothing
-- here reads a clock, a file or the machine. Machine reads the numbers
-- and Catalog acts on what this module works out.
--
-- THE RULES (nixtune-catalog.allium, rules Hours, Quiet, Purse, Crew, Rest)
--
--   Hours  Outside the hours it is allowed, the catalog does nothing.
--   Quiet  The machine is quiet when everything on it except the catalog
--          has used less than `idleBelow` percent of the processors for
--          `idleFor` seconds without a break. Quiet, the catalog works
--          at `whenIdle` percent of the machine; otherwise at `steady`.
--          One busy sample ends the quiet at once.
--   Purse  The share is kept by counting, not by guessing. The catalog
--          earns processor time at its share of the machine for every
--          second that passes, and spends what it and its children are
--          measured to have used. A worker starts a piece of work only
--          while the purse holds something. Measured on two processors,
--          resting in proportion to how long each piece of work took
--          let a 10 percent share use 14, because ffmpeg uses more
--          processor time than the wall clock shows.
--   Crew   A share of the machine becomes a number of workers.
--   Rest   After a piece of work a worker rests long enough that what
--          it read stays under the reading limit, if one is set.
module Nixtune.Catalog.Pace
  ( Limits (..)
  , Sample (..)
  , Watch
  , Mode (..)
  , watching
  , observe
  , othersBusy
  , inHours
  , Purse
  , purse
  , earn
  , waitFor
  , crew
  , restFor
  , parseHours
  ) where

import Data.Char (isDigit)

-- | What the person configured.
--
--   steady     percent of the whole machine while it is in use, 0 to 100.
--              0 means the catalog only works when the machine is quiet.
--   whenIdle   percent of the whole machine while it is quiet
--   idleBelow  the others' use of the processors, in percent, under
--              which the machine counts as quiet
--   idleFor    seconds it has to stay that way
--   hours      the minutes of the day it may work between, start and
--              end; the end may be earlier than the start, which is a
--              stretch across midnight. Nothing is any time.
--   maxRead    bytes a second it may read from the library, on average
data Limits = Limits
  { steady :: !Int
  , whenIdle :: !Int
  , idleBelow :: !Int
  , idleFor :: !Int
  , hours :: !(Maybe (Int, Int))
  , maxRead :: !(Maybe Double)
  }
  deriving stock (Eq, Show)

-- | The processors' time at one moment, in seconds: the wall clock, all
-- time on all processors, the part of it that was idle, and the part
-- the catalog and its children used.
data Sample = Sample
  { sAt :: !Double
  , sTotal :: !Double
  , sIdle :: !Double
  , sOwn :: !Double
  }
  deriving stock (Eq, Show)

-- | The last sample and since when the machine has been quiet.
data Watch = Watch !(Maybe Sample) !(Maybe Double)
  deriving stock (Eq, Show)

-- | What the catalog may do now: nothing, or work at a percent of the
-- whole machine.
data Mode = Closed | Paced !Int
  deriving stock (Eq, Show)

watching :: Watch
watching = Watch Nothing Nothing

-- | The part of the processors' time between two samples that something
-- other than the catalog used, 0 to 1.
othersBusy :: Sample -> Sample -> Double
othersBusy a b
  | total <= 0 = 0
  | otherwise = max 0 (min 1 ((busy - own) / total))
  where
    total = sTotal b - sTotal a
    busy = total - (sIdle b - sIdle a)
    own = max 0 (sOwn b - sOwn a)

-- | Whether a minute of the day is inside the hours.
inHours :: Maybe (Int, Int) -> Int -> Bool
inHours Nothing _ = True
inHours (Just (from, to)) m
  | from == to = True
  | from < to = m >= from && m < to
  | otherwise = m >= from || m < to

-- | Take one more sample: the watch afterwards, and what the catalog may
-- do until the next one. The first sample has nothing to be compared
-- with, so the machine is taken to be in use.
observe :: Limits -> Int -> Sample -> Watch -> (Watch, Mode)
observe l minute s (Watch before quietSince) = (Watch (Just s) since, mode)
  where
    quietNow = case before of
      Nothing -> False
      Just b -> othersBusy b s * 100 < fromIntegral (idleBelow l)
    since
      | not quietNow = Nothing
      | otherwise = Just (maybe (sAt s) id quietSince)
    quiet = maybe False (\t -> sAt s - t >= fromIntegral (idleFor l)) since
    share = if quiet then max (steady l) (whenIdle l) else steady l
    mode
      | not (inHours (hours l) minute) = Closed
      | share <= 0 = Closed
      | otherwise = Paced (min 100 share)

-- | Processor time the catalog may still use, in seconds, with the
-- moment and the catalog's own measured use when it was last counted.
-- It can go below nothing, by as much as one piece of work overran.
data Purse = Purse !Double !Double !Double
  deriving stock (Eq, Show)

-- | An empty purse at a moment, with the catalog's use so far.
purse :: Double -> Double -> Purse
purse = Purse 0

-- | The share as processor seconds earned each second.
rateOf :: Int -> Int -> Double
rateOf percent cores = fromIntegral (max 0 (min 100 percent)) / 100 * fromIntegral (max 1 cores)

-- | Count again at a later moment: add what the share earned since,
-- take away what was used since. The purse never holds more than two
-- seconds' earnings, so time spent with nothing to do is not saved up
-- and spent in a burst.
earn :: Int -> Int -> Double -> Double -> Purse -> Purse
earn percent cores now own (Purse held at used) = Purse (min (2 * rate) (held + gained - spent)) now own
  where
    rate = rateOf percent cores
    gained = max 0 (now - at) * rate
    spent = max 0 (own - used)

-- | How long until the purse holds something: nothing when it does
-- already, and never more than five seconds, so a change of mode is
-- noticed.
waitFor :: Int -> Int -> Purse -> Double
waitFor percent cores (Purse held _ _)
  | held > 0 = 0
  | rate <= 0 = 5
  | otherwise = min 5 (0.02 - held / rate)
  where
    rate = rateOf percent cores

-- | How many workers a percent of a machine of so many processors is,
-- with at most `cap`. Workers are whole, so a share under one
-- processor is one worker, which the purse then holds back.
crew :: Int -> Int -> Int -> Int
crew percent cores cap = max 1 (min (max 1 cap) (floor (rateOf percent cores)))

-- | How long a worker rests after work that took `took` seconds and
-- read `bytes`, to keep reading under the limit. Never more than ten
-- minutes.
restFor :: Maybe Double -> Double -> Integer -> Double
restFor limit took bytes = case limit of
  Just perSecond | perSecond > 0 -> max 0 (min 600 (fromIntegral bytes / perSecond - took))
  _ -> 0

-- | "01:30-06:00" as minutes of the day.
parseHours :: String -> Maybe (Int, Int)
parseHours s = case break (== '-') s of
  (a, '-' : b) -> (,) <$> clock a <*> clock b
  _ -> Nothing
  where
    clock t = case break (== ':') t of
      (h, ':' : m)
        | ok h && ok m, let hh = read h, let mm = read m, hh < 24, mm < 60 -> Just (hh * 60 + mm :: Int)
      _ -> Nothing
    ok x = not (null x) && length x <= 2 && all isDigit x
