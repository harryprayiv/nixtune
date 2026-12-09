-- | The connections to the player and the views of the page: what is
-- | asked for when a connection greets, what stops being waited for
-- | when one goes, and what each view reads when it opens. Rules of the
-- | core (Flow says what a rule is written with).
-- |
-- | Net owns the sockets: it opens them, holds what is sent before a
-- | greeting, and matches each reply to its request. Main tells the
-- | core when a connection has greeted or gone (Greeted, Dropped), and
-- | these rules say what follows.
module Links
  ( greeted
  , dropped
  , linkChecked
  , reconnect
  , keptAlive
  , viewOpened
  , folderOpened
  , modeSet
  , resized
  ) where

import Prelude

import Browsing as Browsing
import Control.Monad.State (gets)
import Data.Array (null)
import Data.Foldable (for_)
import Data.Int (round)
import Data.Maybe (Maybe(..), isJust, maybe)
import Facts as Facts
import Flow (Command(..), Flow, Msg(..), askCurrent, askQueue, askStatus, browse, change, emit, later, send)
import Net (linkOf)
import Rooms as Rooms
import Saved as Saved
import Sending as Sending
import Types (BrowseMode(..), Conn(..), Req(..), Role(..), View(..), idleCommand, offlineNoticeMs, quietAsk, stickerFind, vetoFind)
import Types as T

-- | Whether this host has a deck: a sound output whose level and
-- | transitions nixtune-deck owns.
withDeck :: T.State -> Boolean
withDeck st = isJust (st.caps >>= _.volumePath)

-- | A connection greeted: it is ready, and whatever was held for it has
-- | gone out (Main.finished). `idle` says nothing had been waiting.
-- |
-- | A greeting takes away a notice that the player is not answering.
greeted :: Conn -> Boolean -> Flow Unit
greeted conn idle = do
  change _ { error = Nothing }
  st <- gets _.state
  case conn of
    Cmd -> do
      -- What every view needs, and nothing a view that is not open
      -- would have to wait behind.
      askStatus
      askCurrent
      send Cmd RStats "stats"
      -- Whether MPD can match a regular expression. Multi-value
      -- selections in the tag browser depend on it; the answer changes
      -- only with a different MPD build, so it is asked once per
      -- connection.
      send Cmd RProbe "find \"(title =~ '^$')\" window 0:1"
      -- A connection that came back has missed whatever changed while
      -- it was away, so what the open view shows is read again.
      when (st.view == Queue) do
        askQueue
        send Cmd RStickers stickerFind
        send Cmd RVetoes vetoFind
      when (st.role == Host && (st.view == Queue || st.view == Library)) Saved.refresh
    Idle -> send Idle RFire (idleCommand (withDeck st))
    -- The library connection asks for nothing until a view wants
    -- something from it, and a socket opened to cancel stale work
    -- already carried what the click asked for. Only a connection that
    -- came back with nothing waiting on it has to ask again.
    Lib -> when (idle && st.view == Library) case st.mode of
      Folders -> browse st.path
      Tags -> Browsing.columnsWanted

-- | The socket a connection was using closed: the player went away.
-- |
-- | Nothing is said yet. A phone that was asleep, a wifi roam and a
-- | player restarting all look like this and are all over within a
-- | second or two; the dot in the corner shows it meanwhile. The page
-- | says so only if the connection is still down after offlineNoticeMs.
-- | It is opened again after a second and a half.
dropped :: Conn -> Flow Unit
dropped conn = do
  when (conn == Lib) do
    Browsing.libraryDropped
    Sending.fetchFailed
  -- Replies to what was outstanding will never come.
  when (conn == Cmd) (change _ { statusAsk = quietAsk, currentAsk = quietAsk, queueAsk = quietAsk, plAsk = quietAsk })
  later (round offlineNoticeMs) (LinkChecked conn)
  later 1500 (Reconnect conn)

linkChecked :: Conn -> Flow Unit
linkChecked conn = do
  st <- gets _.state
  unless (maybe false _.ready (linkOf conn st)) $
    change \s -> s { error = Just "The player is not answering. Still trying.", errorTick = s.errorTick + 1 }

reconnect :: Conn -> Flow Unit
reconnect = emit <<< Connect

-- | A ping on each connection that has nothing outstanding, so MPD's
-- | connection_timeout never finds one silent (Types.keepaliveMs). The
-- | idle connection is exempt on MPD's side and is left alone.
keptAlive :: Flow Unit
keptAlive = do
  st <- gets _.state
  for_ [ Cmd, Lib ] \conn -> for_ (linkOf conn st) \k ->
    when (k.ready && null k.asked) (send conn RFire "ping")

-- | A view opened, and what it reads.
viewOpened :: View -> Flow Unit
viewOpened v = do
  before <- gets _.state.view
  change _ { view = v }
  -- The rooms' sockets are held only while their view is open.
  when (before == Rooms && v /= Rooms) Rooms.hidden
  when (v == Rooms) Rooms.shown
  -- The clock stops advancing while another view is up (Heard.second),
  -- so it is resynced on the way back rather than kept warm the whole
  -- time at the cost of a drawing a second.
  when (v == NowPlaying) askStatus
  -- The queue is fetched when the Queue view opens and not before. On
  -- a few hundred entries that reply is the most expensive thing the
  -- page asks for, and every other view needs only its length, which
  -- `status` already carries.
  when (v == Queue) do
    -- The catalog may have analysed more since the view was last open,
    -- so it is asked about the queue's files again.
    Facts.forget
    askQueue
    send Cmd RStickers stickerFind
    send Cmd RVetoes vetoFind
    role <- gets _.state.role
    when (role == Host) Saved.refresh
  when (v == Library) do
    -- A catalog that did not answer is asked again from here on.
    change _ { catalogDown = false }
    st <- gets _.state
    case st.mode of
      Folders -> browse st.path
      Tags -> Browsing.tagsShown
    -- The "Add to" select lists the saved playlists.
    when (st.role == Host) Saved.refresh

-- | A folder of the library opened.
folderOpened :: String -> Flow Unit
folderOpened p = do
  change _ { mode = Folders }
  browse p

-- | The library looked at as folders, or as tags.
modeSet :: BrowseMode -> Flow Unit
modeSet m = do
  change _ { mode = m }
  st <- gets _.state
  case m of
    Folders -> browse st.path
    Tags -> Browsing.tagsShown

-- | The window changed size: every list is measured again. The rows of
-- | a long queue are a different height in a window of a different
-- | width, so the height of a place is taken again (Near).
resized :: Flow Unit
resized = do
  emit MeasureLists
  change _ { farPx = 0.0 }
  emit MeasureQueue
