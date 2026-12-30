-- | What the page does with what it is told: the player's reports and
-- | replies, the deck's lines, and the second's tick. Each is a rule of
-- | Core.step (Flow says what a rule is written with).
module Heard
  ( told
  , answered
  , refused
  , deck
  , deckUp
  , deckDown
  , deckRetry
  , second
  , voicesOf
  , morphMs
  ) where

import Prelude

import Art (artUrl)
import Facts as Facts
import Lyrics as Lyrics
import Browsing as Browsing
import Control.Monad.State (gets)
import Data.Array (drop, elem, filter, foldl, head, null, take, (:))
import Data.Int (fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (joinWith)
import Flow (Command(..), Flow, Msg(..), askCurrent, askQueue, askStatus, browse, change, emit, fault, later, send, showMode)
import Mpd (PlayState(..))
import Mpd as Mpd
import Playlists as Playlists
import RowOps as RowOps
import Saved as Saved
import Sending as Sending
import Types (BrowseMode(..), Conn(..), Req(..), Role(..), View(..), Voice, VoiceState(..), arrived, morphDefaultMs, quietAsk, stickerFind, vetoFind)
import Types as T

-- | The idle connection's report: which subsystems changed. `status` is
-- | read after every report and the current song after a change of the
-- | player or the queue.
told :: Array String -> Flow Unit
told block = do
  askStatus
  when (has "player" || has "playlist") askCurrent
  st <- gets _.state
  let
    onQueue = st.view == Queue
    shelves = st.role == Host && (st.view == Queue || st.view == Library)
  when (has "playlist" && onQueue) askQueue
  when (has "sticker" && onQueue) do
    send Cmd RStickers stickerFind
    send Cmd RVetoes vetoFind
  -- A vote removes a track, so a guest watching the queue needs the
  -- votes back with the playlist.
  when (has "playlist" && onQueue) (send Cmd RVetoes vetoFind)
  -- A playlist's colour or rule is a sticker, and another page may have
  -- just set one.
  when (has "sticker" && shelves) Saved.marksWanted
  -- Every stored playlist command raises this, from this page or any
  -- other, so the saved list and the open playlist are only ever what
  -- MPD has on disk.
  when (has "stored_playlist" && shelves) Saved.refresh
  when (has "database" || has "update") do
    -- Only the folder tree is refreshed here. The tag columns follow the
    -- database stamp that this `stats` carries, so reloading them here
    -- as well would fetch the artist list twice for one rescan.
    send Cmd RStats "stats"
    when (st.view == Library && st.mode == Folders) (browse st.path)
  where
  has what = elem ("changed: " <> what) block

-- | A request MPD refused. Whatever was waiting on its reply stops
-- | waiting.
refused :: Req -> Flow Unit
refused = case _ of
  RStatus -> change _ { statusAsk = quietAsk }
  RCurrent -> change _ { currentAsk = quietAsk }
  RQueue -> change _ { queueAsk = quietAsk }
  RSaved -> Saved.settle
  RPlaylistSongs _ -> Saved.settle
  RAlbum _ -> Sending.fetchFailed
  -- A player that keeps no stickers on playlists (MPD before 0.24).
  RHues -> Saved.huesRefused
  _ -> pure unit

-- | A command connection's reply, read against what was asked.
answered :: Req -> Array String -> Flow Unit
answered req block = case req of
  -- A status that something has overtaken is still shown: it is a true
  -- picture a moment old, and the read that follows replaces it.
  RStatus -> do
    again <- gets _.state.statusAsk.again
    let
      status = Mpd.parseStatus block
      -- On a host with no deck the draft is cleared when MPD reports the
      -- level asked for, once the sender has stopped. With a deck the
      -- deck's own report clears it (`deck`, below).
      done st = isNothing st.deck && not st.volSending && arrived st.volDraft status.volume
    change \st ->
      st
        { status = status
        , volDraft = if done st then Nothing else st.volDraft
        , volSent = if done st then Nothing else st.volSent
        , statusAsk = quietAsk
        }
    when again askStatus
  RCurrent -> do
    before <- gets _.state
    let
      cur = head (Mpd.parseSongs block)
      again = before.currentAsk.again
      -- A new track: the player turns from the old one to it, in the
      -- time the crossfade into it takes.
      turn = case before.current, cur of
        Just old, Just new | old.file /= new.file || old.id /= new.id ->
          let
            sweep =
              if before.status.duration > 0.0 then clamp 0.0 1.0 (before.status.elapsed / before.status.duration)
              else 0.0
          in
            Just
              { title: Mpd.songTitle old
              , line: Mpd.songLine old
              , artist: T.artistOf old
              , album: fromMaybe "" old.album
              , art: artUrl before
              , sweep
              , ms: morphMs before (fromMaybe 0 new.id)
              , key: before.morphTick + 1
              }
        _, _ -> Nothing
    change \st ->
      st
        { current = cur
        , artTry = if map _.file cur == map _.file st.current then st.artTry else 0
        , currentAsk = quietAsk
        , morph = if isJust turn then turn else st.morph
        , morphTick = fromMaybe st.morphTick (map _.key turn)
        }
    case turn of
      Just t -> later (t.ms + 200) (TurnOver t.key)
      Nothing -> pure unit
    when again askCurrent
    when (before.view == Queue) Facts.refresh
    unless again Lyrics.refresh
  -- A reply that something has overtaken is not shown: the read that
  -- follows it is already owed, and showing this one would put back a
  -- row the page has just removed until that read took it out again.
  RQueue -> do
    again <- gets _.state.queueAsk.again
    change \st ->
      let
        queue = if again then st.queue else Mpd.parseSongs block
      in
        st
          { queue = queue
          -- A ticked row stays ticked wherever it now is.
          , rowPicks = if isJust (Playlists.editing st) then st.rowPicks else RowOps.requeued st.queue queue st.rowPicks
          , queueAsk = quietAsk
          }
    if again then askQueue
    else do
      -- The tempo and key of whatever is queued now, and which rows of
      -- a queue of this length are on screen.
      Facts.refresh
      emit MeasureQueue
  RStats -> do
    st <- gets _.state
    let
      stats = Mpd.parseStats block
    change _ { songs = stats.songs, dbStamp = stats.stamp }
    Browsing.libraryCount stats.songs
    -- The index is fetched as soon as the stamp is known, not when the
    -- Library tab is first opened, so the column is already there when
    -- it is. On a warm cache this costs nothing at all.
    when (stats.stamp /= st.dbStamp && st.mode == Tags) Browsing.columnsWanted
  RBrowse p -> change _ { path = p, entries = Mpd.parseEntries block }
  RStickers -> change _ { addedBy = Mpd.parseStickers block }
  RVetoes -> change _ { vetoes = Mpd.parseStickers block }
  RQuietly -> pure unit
  RFire -> pure unit
  RTagValues axis gen -> Browsing.tagValues axis gen block
  RTrackCount gen -> Browsing.trackCount gen block
  RTracks w -> Browsing.tracks w block
  -- An OK is the answer; the reply's rows do not matter.
  RProbe -> Browsing.regexFound
  RSaved -> Saved.savedReply block
  RPlaylistSongs n -> Saved.songsReply n block
  RAlbum w -> Sending.albumReply w block
  RHues -> Saved.huesReply block
  RRules -> Saved.rulesReply block
  RFiles names -> Saved.filesReply names block

-- | A line from the deck: its settings, what the room hears, the level,
-- | or a cut that could not be run.
deck :: Array String -> Flow Unit
deck = case _ of
  [ "settings", on, fade, glide ] ->
    case fromString on, fromString fade of
      Just k, Just f -> do
        change _ { kiss = { fade: f, glide } }
        showMode (k == 1)
      _, _ -> pure unit
  ws | head ws == Just "voices" ->
    change _ { voices = voicesOf (drop 1 ws) }
  [ "level", target, sounding, cutting ] ->
    case fromString target, fromString sounding of
      Just t, Just s -> change \st ->
        let
          -- The cap stays where the hand put it until the deck has
          -- taken that level as its target.
          done = not st.volSending && arrived st.volDraft (Just t)
        in
          st
            { deckLevel = Just { target: t, sounding: s, cutting: cutting == "1" }
            , volDraft = if done then Nothing else st.volDraft
            , volSent = if done then Nothing else st.volSent
            }
      _, _ -> pure unit
  -- A cut MPD refused, or one the deck could not run. MPD's own refusal
  -- reads as it would have on the command connection.
  ws | head ws == Just "err" -> fault (joinWith " " (drop 1 ws))
  _ -> pure unit

-- | The deck's socket opened. The deck says its settings and the level
-- | as soon as a page connects.
deckUp :: Flow Unit
deckUp = change \st -> st { deck = map (_ { ready = true }) st.deck }

-- | The deck's socket closed. systemd restarts a deck that stops,
-- | within a second; the page tries again after two.
deckDown :: Flow Unit
deckDown = do
  change _ { deck = Nothing, deckLevel = Nothing }
  later 2000 DeckRetry

deckRetry :: Flow Unit
deckRetry = emit ConnectDeck

-- | A second has passed. The clock, the voices and the scan's counter
-- | move in one change of the state, which is one drawing of the page.
second :: Flow Unit
second = do
  before <- gets _.state
  let
    -- The host's clock is in the player bar, on every view; a guest's is
    -- on the Now playing card only, so a guest's page does not draw once
    -- a second for a clock nobody is looking at. Opening Now playing
    -- asks for `status`, so a guest's clock is right again the moment
    -- it is visible.
    running =
      (before.role == Host || before.view == NowPlaying)
        && before.status.state == Playing
        && isNothing before.seekDraft
        && before.status.duration > 0.0
        && before.status.elapsed < before.status.duration
    scanning = before.status.updating
    ticks = if scanning then before.ticks + 1 else before.ticks
  -- What the room hears moves on with the clock until the deck says
  -- otherwise, which it does at least once a second. The counter only
  -- turns while a scan is running, which keeps an idle page from
  -- drawing on a timer at all.
  when (running || not (null before.voices) || scanning) $
    change \st ->
      st
        { status = if running then st.status { elapsed = st.status.elapsed + 1.0 } else st.status
        , voices = map (\v -> v { elapsed = v.elapsed + 1.0, left = max 0.0 (v.left - 1.0) }) st.voices
        , ticks = ticks
        }
  -- A scan that runs for days changes the "database" subsystem only at
  -- its end, so the count is asked for every ten seconds while it runs.
  when (scanning && ticks `mod` 10 == 0) do
    send Cmd RStats "stats"
    when (before.view == Library) $ case before.mode of
      Folders -> browse before.path
      Tags -> Browsing.recount

-- | The deck's voices line, after its first word: six words to a sound
-- | (packages/nixtune-deck, Requests.hs).
voicesOf :: Array String -> Array Voice
voicesOf ws = case take 6 ws of
  [ i, el, dur, st, fade, left ] ->
    case fromString i, fromString el, fromString dur, stateOf st, fromString fade, fromString left of
      Just id, Just e, Just d, Just state, Just f, Just l ->
        { id, elapsed: ms e, duration: if d < 0 then 0.0 else ms d, state, fade: ms f, left: ms l } : voicesOf (drop 6 ws)
      _, _, _, _, _, _ -> []
  _ -> []
  where
  ms n = toNumber n / 1000.0
  stateOf = case _ of
    "in" -> Just Coming
    "out" -> Just Going
    "on" -> Just Steady
    _ -> Nothing

-- | How long the player's change to a new track takes: as long as the
-- | crossfade still has to run, as the deck says it (the longer of what
-- | is left of the new track's fade in and the old one's fade out), or a
-- | short default when it has said nothing.
morphMs :: T.State -> Int -> Int
morphMs st id =
  let
    coming = map _.left (filter (\v -> v.id == id && v.state == Coming) st.voices)
    going = map _.left (filter (\v -> v.id /= id && v.state == Going) st.voices)
    longest = foldl max 0.0 (coming <> going)
  in
    if longest > 0.0 then clamp 300 12000 (round (longest * 1000.0)) else morphDefaultMs