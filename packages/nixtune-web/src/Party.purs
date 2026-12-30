-- | Party mode's requests: where in the queue a guest's track goes.
-- |
-- | Without this a guest's track goes to the end of the queue, and at
-- | the end of a queue of three thousand tracks it is never heard. With
-- | `party.requestsNext` (nix/module/default.nix) it goes straight after
-- | the track that is playing, behind the requests already waiting
-- | there, so requests play in the order they were asked for and the
-- | host's queue carries on after the last of them.
-- |
-- | A request is known by the sticker a guest's add already leaves on
-- | the file (Types.stickerName, "added by"). The requests waiting are
-- | the unbroken run of such tracks after the one playing. Nothing on
-- | the player keeps a list.
-- |
-- | With MPD's random on, a place in the queue decides nothing, so the
-- | request is also given a priority: MPD plays tracks of higher
-- | priority first in random order. Requests then come before the rest
-- | of the queue, though not in the order they were asked for.
-- |
-- | A track that is already waiting to be played is not added a second
-- | time.
module Party
  ( requestsNext
  , place
  , comingUp
  , commands
  , priority
  , limited
  , askWait
  , boostOn
  , boostWait
  , boostCommands
  , boostPriority
  , minutes
  ) where

import Prelude

import Bucket as Bucket
import Data.Array as Array
import Data.Int as Int
import Data.Foldable (lookup)
import Data.Maybe (Maybe(..), isJust, maybe)
import Mpd as Mpd
import Types (Role(..), State, partyOn)

-- | Whether this page's adds are requests: a guest's, in party mode, on
-- | a host that puts requests next.
requestsNext :: State -> Boolean
requestsNext st = st.role == Guest && partyOn st && maybe false _.requestsNext st.caps

-- | The queue position a request takes: after the track that is
-- | playing and after the run of requests that follows it. Nothing when
-- | no track is current, and the request then goes to the end as any
-- | add does.
place :: State -> Maybe Int
place st = do
  cur <- st.status.song
  let waiting = Array.takeWhile (\s -> isJust (lookup s.file st.addedBy)) (Array.drop (cur + 1) st.queue)
  pure (cur + 1 + Array.length waiting)

-- | Whether a file is already waiting to be played: in the queue after
-- | the track that is playing.
comingUp :: State -> String -> Boolean
comingUp st file = case st.status.song of
  Just cur -> Array.any (\s -> s.file == file) (Array.drop (cur + 1) st.queue)
  Nothing -> false

-- | The priority a request is given while random is on. MPD's run from
-- | 0, which every other track has, to 255.
priority :: Int
priority = 10

-- | What MPD is sent to put a request at a position: the add, and with
-- | random on the priority of the track now at that position. One
-- | command list, so an add MPD refuses leaves no other track with the
-- | priority.
commands :: State -> String -> Int -> Array String
commands st file at =
  [ "add " <> Mpd.quote file <> " " <> show at ]
    <> (if st.status.random then [ "prio " <> show priority <> " " <> show at <> ":" <> show (at + 1) ] else [])

-- | Whether this page's adds come out of an allowance: a guest's, in
-- | party mode, on a host that sets a limit.
limited :: State -> Boolean
limited st = st.role == Guest && partyOn st && maybe 0 _.requestLimit st.caps > 0

-- | How long until this browser may ask for another track, in
-- | milliseconds; 0 when it may now.
askWait :: State -> Number
askWait st = case st.caps of
  Just c | limited st -> Bucket.waitMs c.requestLimit c.requestRefill st.nowMs st.asks
  _ -> 0.0

-- | Whether a guest is offered boosts at all.
boostOn :: State -> Boolean
boostOn st = st.role == Guest && partyOn st && maybe 0 _.boostLimit st.caps > 0

-- | How long until this browser may boost again; 0 when it may now.
boostWait :: State -> Number
boostWait st = case st.caps of
  Just c | boostOn st -> Bucket.waitMs c.boostLimit c.boostRefill st.nowMs st.boosts
  _ -> 0.0

-- | The priority a boosted track is given while random is on: above a
-- | request's.
boostPriority :: Int
boostPriority = 20

-- | What MPD is sent to boost a queued track: moved to straight after
-- | the one playing (MPD's "+0"), and with random on given the higher
-- | priority. By song id, so it is the same entry whatever has moved.
boostCommands :: State -> Int -> Array String
boostCommands st id =
  [ "moveid " <> show id <> " +0" ]
    <> (if st.status.random then [ "prioid " <> show boostPriority <> " " <> show id ] else [])

-- | A wait in whole minutes, rounded up, for a note.
minutes :: Number -> String
minutes ms =
  let
    n = max 1 (Int.ceil (ms / 60000.0))
  in
    show n <> (if n == 1 then " minute" else " minutes")
