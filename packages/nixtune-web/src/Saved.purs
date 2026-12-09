-- | The saved playlists, and what they carry besides their tracks: the
-- | rules of the core for MPD's stored playlists, made and edited from
-- | the host's Queue view (Flow says what a rule is written with).
-- | PlaylistView draws them; Playlists and Marks hold what is worked
-- | out from the state without changing it.
-- |
-- | A stored playlist is a file in MPD's playlist directory, which is in
-- | its state directory and outlives the queue, a restart and a reboot.
-- | Every change here is one MPD command against that file, and nothing
-- | but a row moved or removed is shown changed until MPD says it is:
-- | the commands that write a stored playlist raise the stored_playlist
-- | idle event, and the answer to it (Heard.told) asks for the list and
-- | the open playlist again. That keeps two pages open on the same
-- | playlist in step, which a copy edited in the page would not.
-- |
-- |   save NAME [replace|append]   the queue as a playlist
-- |   load NAME                    a playlist onto the end of the queue
-- |   playlistmove NAME FROM TO    reorder one row
-- |   playlistdelete NAME POS      remove one row
-- |   rename OLD NEW, rm NAME      the playlist itself
-- |
-- | load and listplaylistinfo go through MPD's playlist plugins, which
-- | is why database.nix turns m3u and extm3u back on.
-- |
-- | THE COLOUR. A playlist is given a colour at random when it is first
-- | seen without one, and keeps it: the hue is an MPD sticker on the
-- | playlist, so every page shows the same colour (Marks). The dozen
-- | random hues to choose among are asked for (RollHues) and come back
-- | as a message, because a rule cannot roll a die.
module Saved
  ( refresh
  , paneSet
  , savedReply
  , songsReply
  , settle
  , saveNameTyped
  , queueSaved
  , renameTyped
  , renamed
  , played
  , added
  , queueAppendedTo
  , deleted
  , rowRemoved
  , playedFrom
  , arm
  , armDue
  , marksWanted
  , huesReply
  , huesRefused
  , huesRolled
  , rulesReply
  , filesReply
  , keepRule
  ) where

import Prelude

import Control.Monad.State (gets)
import Data.Array as Array
import Data.Foldable (for_, minimum)
import Data.Int (round)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (abs)
import Data.String (trim)
import Data.String.Common (localeCompare)
import Data.Tuple (Tuple(..), fst, snd)
import Flow (Command(..), Flow, Msg(..), change, emit, later, send, soft, touchPlaylist)
import Marks (filesOf, hueIn, ruleOf, stickers)
import Mpd as Mpd
import Net (linkOf)
import Playlists (armedFor, badName, editing, exists, savedOf)
import Types (Conn(..), PlArm(..), QueuePane(..), Req(..), Role(..), clearConfirmMs, hueSticker, ruleSticker)

fire :: String -> Flow Unit
fire = send Cmd RFire

quietly :: String -> Flow Unit
quietly = send Cmd RQuietly

note :: String -> Flow Unit
note s = change _ { plNote = Just s }

-- | Ask for the saved list, and for the open playlist's tracks, one
-- | pair of requests in flight at a time (Types.Ask). Every edit to a
-- | stored playlist makes MPD report a change, and the answer to each
-- | used to be a fresh read of the whole playlist: a dozen rows removed
-- | quickly left a dozen of those reads to work through, each showing a
-- | state the list had already left.
refresh :: Flow Unit
refresh = do
  st <- gets _.state
  if st.plAsk.out then change _ { plAsk = st.plAsk { again = true } }
  else do
    change _ { plAsk = { out: true, again: false } }
    send Cmd RSaved "listplaylists"
    for_ (editing st) \n -> send Cmd (RPlaylistSongs n) ("listplaylistinfo " <> Mpd.quote n)

-- | The last reply of a refresh has been read, or will never come. If
-- | something changed while it was out, read again.
settle :: Flow Unit
settle = do
  again <- gets _.state.plAsk.again
  change _ { plAsk = { out: false, again: false } }
  when again refresh

-- | Another pane. Opening a playlist starts its rename field at its
-- | name and its rows empty, so the previous playlist's rows are never
-- | shown under this one's name while the reply is on its way.
paneSet :: QueuePane -> Flow Unit
paneSet p = do
  change \st -> st
    { pane = p
    -- The ticks were of rows of the list that was on screen.
    , rowPicks = []
    , rowAnchor = Nothing
    , plArmed = Nothing
    , plNote = Nothing
    , plSongs = if p == st.pane then st.plSongs else []
    , plRename = case p of
        PaneEdit n -> n
        _ -> st.plRename
    }
  refresh

-- | listplaylists. Ordered by name the way the library columns are.
savedReply :: Array String -> Flow Unit
savedReply block = do
  change _ { saved = Array.sortBy (\a b -> localeCompare a.name b.name) (savedOf block) }
  -- With a playlist open its tracks are the second reply and that one
  -- settles; with none open this is the only reply.
  open <- gets (editing <<< _.state)
  when (open == Nothing) settle
  -- What the playlists carry besides their tracks follows the list of
  -- them: colours, rules, and which files are in which.
  marksWanted

-- | One playlist's tracks, kept only while that playlist is the one
-- | open, and only when nothing changed while the reply was on its way:
-- | a stale reply would put back a row that has just been removed, until
-- | the next reply took it out again.
songsReply :: String -> Array String -> Flow Unit
songsReply name block = do
  change \st ->
    if editing st == Just name && not st.plAsk.again then
      let
        songs = Mpd.parseSongs block
      in
        -- A playlist that changed under the ticks, from another page,
        -- has rows the ticks no longer name.
        st { plSongs = songs, rowPicks = if map _.file songs == map _.file st.plSongs then st.rowPicks else [] }
    else st
  settle

saveNameTyped :: String -> Flow Unit
saveNameTyped t = change _ { plName = t, plArmed = Nothing }

-- | The save-as field was submitted. A new name saves at once. A name
-- | already saved arms the button, and only a second press within a few
-- | seconds replaces that playlist with the queue.
queueSaved :: Flow Unit
queueSaved = do
  st <- gets _.state
  let
    name = trim st.plName
  case badName name of
    Just why -> note why
    Nothing
      | st.status.queueLength == 0 -> note "The queue is empty, so there is nothing to save."
      | exists st name ->
          if armedFor (ArmReplace name) st then do
            fire ("save " <> Mpd.quote name <> " replace")
            change _ { plArmed = Nothing, plName = "", plNote = Just ("Replaced " <> name <> " with the queue.") }
          else do
            arm (ArmReplace name)
            note ("A playlist called " <> name <> " is already saved. Press Save again to replace it with the queue.")
      | otherwise -> do
          fire ("save " <> Mpd.quote name)
          change _ { plName = "", plNote = Just ("Saved the queue as " <> name <> ".") }

-- | Replace the queue with a playlist and start it.
played :: String -> Flow Unit
played name = do
  soft [ "clear", "load " <> Mpd.quote name, "play" ]
  change _ { pane = PaneQueue, plArmed = Nothing, plNote = Just ("Playing " <> name <> ".") }

-- | The queue becomes a playlist and starts at one of its rows.
playedFrom :: String -> Int -> Flow Unit
playedFrom name row = soft [ "clear", "load " <> Mpd.quote name, "play " <> show row ]

-- | A playlist onto the end of the queue.
added :: String -> Flow Unit
added name = do
  fire ("load " <> Mpd.quote name)
  note ("Added " <> name <> " to the end of the queue.")

-- | The queue onto the end of a playlist, which is how tracks get into
-- | one that already exists: queue them, then append.
queueAppendedTo :: String -> Flow Unit
queueAppendedTo name = do
  st <- gets _.state
  if st.status.queueLength == 0 then note "The queue is empty, so there is nothing to add."
  else do
    fire ("save " <> Mpd.quote name <> " append")
    note ("Added the queue's tracks to the end of " <> name <> ". Saved.")

-- | Delete a playlist, in two presses. The tracks are not touched; only
-- | the list of them goes.
deleted :: String -> Flow Unit
deleted name = do
  st <- gets _.state
  if armedFor (ArmDelete name) st then do
    fire ("rm " <> Mpd.quote name)
    marksDropped name
    change \s -> s
      { plArmed = Nothing
      , pane = if editing s == Just name then PaneSaved else s.pane
      , plNote = Just ("Deleted " <> name <> ".")
      }
  else arm (ArmDelete name)

renameTyped :: String -> Flow Unit
renameTyped t = change _ { plRename = t }

-- | The rename field of the open playlist was submitted.
renamed :: Flow Unit
renamed = do
  st <- gets _.state
  for_ (editing st) \old -> do
    let
      new = trim st.plRename
    case badName new of
      Just why -> note why
      Nothing
        | new == old -> pure unit
        | exists st new -> note ("A playlist called " <> new <> " is already saved.")
        | otherwise -> do
            fire ("rename " <> Mpd.quote old <> " " <> Mpd.quote new)
            marksRenamed old new
            change _ { pane = PaneEdit new, plRename = new, plArmed = Nothing, plNote = Just ("Renamed " <> old <> " to " <> new <> ".") }

-- | One row out of the open playlist. The row leaves the page at once
-- | and MPD is told in the same step. The commands go down one
-- | connection in order, so the position each one names is the position
-- | the row has on the page at the moment of the press, and MPD's own
-- | list arrives afterwards and replaces the page's (songsReply).
rowRemoved :: Int -> Flow Unit
rowRemoved pos = do
  -- The ticks were of places, and every place after this one moves.
  change _ { rowPicks = [], rowAnchor = Nothing }
  st <- gets _.state
  for_ (editing st) \n -> do
    change \s -> s { plSongs = fromMaybe s.plSongs (Array.deleteAt pos s.plSongs) }
    touchPlaylist
    fire ("playlistdelete " <> Mpd.quote n <> " " <> show pos)

-- | Arm a replace or a delete, and disarm it after clearConfirmMs unless
-- | a later press has armed something else since.
arm :: PlArm -> Flow Unit
arm a = do
  change \s -> s { plArmed = Just { arm: a, press: s.plTick + 1 }, plTick = s.plTick + 1 }
  press <- gets _.state.plTick
  later (round clearConfirmMs) (ArmDue press)

armDue :: Int -> Flow Unit
armDue press = do
  armed <- gets _.state.plArmed
  when (map _.press armed == Just press) (change _ { plArmed = Nothing })

-- ---------------------------------------------------------------------
-- What the playlists carry

-- | Ask for the colours, the rules and the files of the saved
-- | playlists. Called when the list of them has just been read. The
-- | files are `listplaylist` for every saved playlist, in one command
-- | list whose replies are told apart by MPD's list_OK lines.
marksWanted :: Flow Unit
marksWanted = do
  st <- gets _.state
  let
    names = map _.name st.saved
  send Cmd RHues ("sticker find playlist \"\" " <> hueSticker)
  send Cmd RRules ("sticker find playlist \"\" " <> ruleSticker)
  case linkOf Cmd st of
    Just k | k.ready && not (Array.null names) ->
      emit (SendBatch Cmd (RFiles names) true (map (\n -> "listplaylist " <> Mpd.quote n) names))
    _ -> change _ { members = [] }

-- | The colours. The host's page then gives one to every saved
-- | playlist that has none, which is how a playlist gets its colour
-- | whichever way it was made.
huesReply :: Array String -> Flow Unit
huesReply block = do
  let
    known = Array.mapMaybe (\(Tuple n v) -> map (Tuple n) (hueIn v)) (stickers block)
  change _ { hues = known, huesKnown = true }
  st <- gets _.state
  let
    bare = map _.name (Array.filter (\p -> not (Array.any (\h -> fst h == p.name) known)) st.saved)
  when (st.role == Host && not (Array.null bare)) (emit (RollHues bare))

-- | A dozen hues at random for each playlist with no colour. Of each
-- | dozen, the one furthest round the wheel from the colours already
-- | given is taken, so two playlists are told apart at a glance for as
-- | long as there is room.
huesRolled :: Array { name :: String, tries :: Array Int } -> Flow Unit
huesRolled rolls = for_ rolls \r -> do
  taken <- gets (map snd <<< _.state.hues)
  let
    apart h = fromMaybe 360 (minimum (map (\t -> let d = abs (h - t) in min d (360 - d)) taken))
    hue = fromMaybe 0 (Array.last (Array.sortWith apart r.tries))
  change \s -> s { hues = Array.snoc s.hues (Tuple r.name hue) }
  quietly ("sticker set playlist " <> Mpd.quote r.name <> " " <> hueSticker <> " " <> show hue)

-- | The player keeps no stickers on playlists (MPD before 0.24).
huesRefused :: Flow Unit
huesRefused = change _ { hues = [], huesKnown = false }

rulesReply :: Array String -> Flow Unit
rulesReply block = change _ { rules = stickers block }

-- | The files of each playlist asked for, in the order asked.
filesReply :: Array String -> Array String -> Flow Unit
filesReply names block = change _ { members = filesOf names block }

-- | A playlist was renamed: its colour and its rule go with it.
marksRenamed :: String -> String -> Flow Unit
marksRenamed old new = do
  st <- gets _.state
  when st.huesKnown do
    carry hueSticker (map (show <<< snd) (Array.find (\h -> fst h == old) st.hues))
    carry ruleSticker (ruleOf st old)
    change \s -> s
      { hues = map (\(Tuple n h) -> Tuple (if n == old then new else n) h) s.hues
      , rules = map (\(Tuple n r) -> Tuple (if n == old then new else n) r) s.rules
      }
  where
  carry name value = for_ value \v -> do
    quietly ("sticker set playlist " <> Mpd.quote new <> " " <> name <> " " <> Mpd.quote v)
    quietly ("sticker delete playlist " <> Mpd.quote old <> " " <> name)

-- | A playlist was deleted: what it carried goes too.
marksDropped :: String -> Flow Unit
marksDropped name = do
  st <- gets _.state
  when st.huesKnown do
    quietly ("sticker delete playlist " <> Mpd.quote name <> " " <> hueSticker)
    quietly ("sticker delete playlist " <> Mpd.quote name <> " " <> ruleSticker)
  change \s -> s { hues = Array.filter (\h -> fst h /= name) s.hues, rules = Array.filter (\r -> fst r /= name) s.rules }

-- | Keep a rule on the playlist it made.
keepRule :: String -> String -> Flow Unit
keepRule name rule = do
  quietly ("sticker set playlist " <> Mpd.quote name <> " " <> ruleSticker <> " " <> Mpd.quote rule)
  change \s -> s { rules = Array.snoc (Array.filter (\r -> fst r /= name) s.rules) (Tuple name rule) }
