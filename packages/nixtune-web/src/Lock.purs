-- | The lock on what is playing. While it is on, nothing done on this
-- | page changes which track is playing or where in it the player is:
-- | no row starts a track, the skip buttons and the seek bar do nothing,
-- | the queue is not replaced or cleared, and the playing row cannot be
-- | removed. Building goes on as usual: adding, ticking, moving and
-- | removing other rows, saving. Pause and the level are left alone.
-- |
-- | It is this browser's own and is kept between visits, because it is
-- | a guard against this hand on this screen.
module Lock
  ( blocks
  , save
  , restore
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (try)
import Types (Action(..), State, lockKey)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage as Storage

-- | Whether the lock stops this action.
blocks :: State -> Action -> Boolean
blocks st = case _ of
  PlayPos _ -> true
  PlayPath _ -> true
  PlayFilter -> true
  PlayStation _ -> true
  PlayPlaylist _ -> true
  PlPlayFrom _ _ -> true
  SmartQueue play -> play
  SkipClick _ -> true
  HoldStart _ -> true
  DragSeek _ -> true
  CommitSeek _ -> true
  ClearQueue -> true
  Transport c -> c == "stop" || c == "next" || c == "previous"
  -- The row that is playing stays; any other row may go.
  DeletePos i -> (Array.index st.queue i >>= _.pos) == st.status.song && st.status.song /= Nothing
  _ -> false

save :: Boolean -> Effect Unit
save on = void $ try do
  s <- window >>= localStorage
  Storage.setItem lockKey (if on then "1" else "0") s

restore :: Effect Boolean
restore = do
  r <- try do
    s <- window >>= localStorage
    Storage.getItem lockKey s
  pure case r of
    Right (Just "1") -> true
    _ -> false
