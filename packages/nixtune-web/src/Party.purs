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
  ) where

import Prelude

import Data.Array as Array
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
