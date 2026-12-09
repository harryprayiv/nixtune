-- | Smart playlists: a rule the catalog answers (Rule), run from the
-- | builder on the Playlists side of the Queue view, and saved as an
-- | ordinary playlist on the player.
-- |
-- | THE BUILDER FOLLOWS THE RULE AS IT IS WRITTEN. Every change to the
-- | rule, a letter typed, a switch, a key pressed on the wheel, is
-- | followed after a short pause by what the rule now finds, with no
-- | button to press (soon). What
-- | it found before stays on the page until the new answer replaces it,
-- | so the list changes in place and is never emptied between two
-- | answers. An answer to a rule that has since been changed again is
-- | dropped.
-- |
-- | A saved smart playlist is not a live view. Saving runs the rule once and
-- | writes what it found as a stored playlist, which then plays, edits
-- | and outlives the catalog like any other. The rule is kept on the
-- | playlist as a sticker (Saved.keepRule), so the playlist can be made
-- | again from it when the library has grown, and the builder can be
-- | opened on it to change it.
-- |
-- | The strict rule the builder opens on is the one the catalog exists
-- | for: only files that carry a MusicBrainz recording id, each
-- | recording once, from its earliest release, oldest first.
-- |
-- | These are rules of the core (Flow says what a rule is written
-- | with). Asking the catalog is a command, and its answer is a message
-- | that says what it was for (Flow.RuleFor): the builder's preview, a
-- | save, the queue, or a playlist made again. A rule changed while an
-- | answer is on its way does not wait for it; the answer says which
-- | count of changes it was for and is dropped if that is no longer the
-- | count.
module Builder
  ( ruleSet
  , ruleFlipped
  , keyPressed
  , shapeLaid
  , keysCleared
  , rulePaused
  , ruleRun
  , ruleNamed
  , ruleSaved
  , ruleQueued
  , ruleOpened
  , ruleRebuilt
  , ruleSaid
  ) where

import Prelude

import Canon as Canon
import Control.Monad.State (gets)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (round)
import Data.Maybe (Maybe(..), isNothing)
import Data.String (trim)
import Flow (Command(..), Flow, Msg(..), RuleFor(..), change, emit, later, sendList, soft)
import Marks (ruleOf)
import Mpd as Mpd
import Playlists (armedFor, badName, exists)
import Rule (Rule)
import Rule as Rule
import Saved as Saved
import Types (Conn(..), PlArm(..), QueuePane(..), smartPauseMs)
import Wheel as Wheel

-- | A field of the rule, typed in. The rule has changed, which
-- | `smartTick` records: an answer still on its way was to the rule as
-- | it was, and is dropped when it lands (ruleSaid). What it finds is
-- | asked for once the changes pause (soon).
-- |
-- | The field `like` is a file, and is not typed: it is set from a row
-- | of the queue or of a playlist ("Similar", RowView.bulk). Setting it
-- | opens the builder on the rule for what mixes with that file
-- | (Rule.alike) and runs it at once. Setting it to nothing takes the
-- | file out of the rule that is there.
ruleSet :: String -> String -> Flow Unit
ruleSet field v
  | field == "like" && v /= "" = do
      Saved.paneSet PaneSmart
      change \st -> st { smart = Rule.alike v, smartName = "", smartHits = Nothing, smartNote = Nothing, smartAnchor = Nothing, smartTick = st.smartTick + 1 }
      ruleRun
  | otherwise = do
      changed \r -> case field of
        "who" -> r { who = v }
        "q" -> r { q = v }
        "from" -> r { from = v }
        "to" -> r { to = v }
        "limit" -> r { limit = v }
        "order" -> r { order = v }
        "bpmFrom" -> r { bpmFrom = v }
        "bpmTo" -> r { bpmTo = v }
        "keys" -> r { keys = v }
        "like" -> r { like = v }
        _ -> r
      soon

-- | A switch of the rule, flipped.
ruleFlipped :: String -> Flow Unit
ruleFlipped field = do
  changed \r -> case field of
    "lossless" -> r { lossless = not r.lossless }
    "identified" -> r { identified = not r.identified }
    "once" -> r { once = not r.once }
    "desc" -> r { desc = not r.desc }
    "byKey" -> r { byKey = not r.byKey }
    "byTempo" -> r { byTempo = not r.byTempo }
    "byGenre" -> r { byGenre = not r.byGenre }
    "byTimbre" -> r { byTimbre = not r.byTimbre }
    _ -> r
  soon

-- | The rule, changed. What it last found stays shown until what it
-- | now finds arrives.
changed :: (Rule -> Rule) -> Flow Unit
changed f = change \st -> st { smart = f st.smart, smartNote = Nothing, smartTick = st.smartTick + 1 }

-- | Ask what the rule finds, once it has gone smartPauseMs without
-- | another change.
soon :: Flow Unit
soon = do
  tick <- gets _.state.smartTick
  later (round smartPauseMs) (RulePaused tick)

rulePaused :: Int -> Flow Unit
rulePaused tick = do
  now <- gets _.state.smartTick
  when (tick == now) ruleRun

-- | A key pressed on the wheel: into the rule's keys, or out of them.
-- | It becomes the key the patterns are laid around (shapeLaid); taken
-- | out, the last key still chosen is that key instead.
keyPressed :: String -> Flow Unit
keyPressed raw = do
  for_ (Wheel.parse raw) \k -> do
    changed \r -> r { keys = Wheel.written (Wheel.toggled k (Wheel.read r.keys)) }
    change \st ->
      let
        keys = Wheel.read st.smart.keys
      in
        st { smartAnchor = map Wheel.label (if Array.elem k keys then Just k else Array.last keys) }
  soon

-- | A pattern of keys, laid around the key last pressed: the rule's
-- | keys become that pattern. With no key pressed there is nothing to
-- | lay it around, and nothing happens.
shapeLaid :: String -> Flow Unit
shapeLaid id = do
  anchor <- gets \r -> r.state.smartAnchor >>= Wheel.parse
  case anchor, Wheel.shapeOf id of
    Just k, Just s -> changed \r -> r { keys = Wheel.written (Array.nub (s.keys k)) }
    _, _ -> pure unit
  soon

-- | No key: the rule takes every key again.
keysCleared :: Flow Unit
keysCleared = do
  changed _ { keys = "" }
  change _ { smartAnchor = Nothing }
  soon

note :: String -> Flow Unit
note n = change _ { smartNote = Just n, smartBusy = false }

-- | Ask the catalog what a rule finds, at most `want` rows of it, and
-- | say what the answer is for. Whether it was asked: a player that
-- | names no catalog is told so and nothing is asked.
--
-- Counted, not switched: a rule changed while one answer is on its way
-- asks again, and the builder is busy until the last of them has
-- landed.
ask :: Rule -> Int -> RuleFor -> Flow Unit
ask rule want what = do
  path <- gets \r -> r.state.caps >>= _.catalogPath
  case path of
    Nothing -> note "This player names no catalog, and a smart playlist is made from one."
    Just p -> do
      change \st -> st { smartAsks = st.smartAsks + 1, smartBusy = true }
      emit (AskRule p (Rule.body rule want) what)

-- | How many rows of a result the builder shows.
previewRows :: Int
previewRows = 200

-- | Run the rule and show the start of what it finds.
ruleRun :: Flow Unit
ruleRun = do
  st <- gets _.state
  ask st.smart previewRows (ForPreview st.smartTick)

-- | Whether a rule asks anything of the catalog's analysis.
needsSound :: Rule -> Boolean
needsSound r = trim r.like /= "" || trim r.bpmFrom /= "" || trim r.bpmTo /= "" || trim r.keys /= ""

-- | Write files as a playlist: over the one of that name, or as a new
-- | one. All of it is one command list.
written :: Boolean -> String -> Array String -> Flow Unit
written over name uris =
  sendList Cmd
    ( (if over then [ "playlistclear " <> Mpd.quote name ] else [])
        <> map (\u -> "playlistadd " <> Mpd.quote name <> " " <> Mpd.quote u) uris
    )

tally :: Int -> String
tally n = if n == 1 then "1 track" else show n <> " tracks"

ruleNamed :: String -> Flow Unit
ruleNamed v = change _ { smartName = v, plArmed = Nothing }

-- | The save field was submitted. A new name saves at once. A name
-- | already saved arms the button, and a second press within a few
-- | seconds replaces that playlist with what the rule finds.
ruleSaved :: Flow Unit
ruleSaved = do
  st <- gets _.state
  let
    name = trim st.smartName
    over = exists st name
  case badName name of
    Just why -> note why
    Nothing
      | over && not (armedFor (ArmReplace name) st) -> do
          Saved.arm (ArmReplace name)
          note ("A playlist called " <> name <> " is already saved. Press Save again to replace it with what this rule finds.")
      | otherwise -> ask st.smart Rule.most (ForSave over name (Rule.encode st.smart))

-- | What the rule finds, onto the end of the queue, or in place of it
-- | and played.
ruleQueued :: Boolean -> Flow Unit
ruleQueued play = do
  rule <- gets _.state.smart
  ask rule Rule.most (ForQueue play)

-- | Open the builder on the rule a playlist was made from, shown at
-- | work, so the builder opens on what the rule finds now with the save
-- | field under it.
ruleOpened :: String -> Flow Unit
ruleOpened name = do
  st <- gets _.state
  case ruleOf st name >>= Rule.decode of
    Just rule -> do
      Saved.paneSet PaneSmart
      change \s -> s { smart = rule, smartName = name, smartHits = Nothing, smartNote = Nothing, smartAnchor = map Wheel.label (Array.last (Wheel.read rule.keys)), smartTick = s.smartTick + 1 }
      ruleRun
    Nothing -> change _ { plNote = Just (name <> " was not made from a rule.") }

-- | Make a playlist again from its rule, in two presses: what is in it
-- | now, hand edits included, is replaced.
ruleRebuilt :: String -> Flow Unit
ruleRebuilt name = do
  st <- gets _.state
  case ruleOf st name >>= Rule.decode of
    Nothing -> change _ { plNote = Just (name <> " was not made from a rule.") }
    Just rule
      | not (armedFor (ArmReplace name) st) -> do
          Saved.arm (ArmReplace name)
          change _ { plNote = Just "Press again to replace this playlist with what its rule finds now. Rows moved or removed by hand are lost." }
      | otherwise -> ask rule Rule.most (ForRebuild name)

-- | What the catalog says a rule finds, or its silence, and what the
-- | question was for.
ruleSaid :: RuleFor -> Maybe Canon.Page -> Flow Unit
ruleSaid what got = do
  change \st -> st { smartAsks = max 0 (st.smartAsks - 1), smartBusy = st.smartAsks > 1 }
  when (isNothing got) (change _ { smartNote = Just "The catalog did not answer." })
  st <- gets _.state
  let
    uris = map (map _.file <<< _.songs) got
  case what of
    -- An answer to a rule that was changed while the catalog was
    -- working it out is dropped: the answer to the rule as it now
    -- stands is already asked for or about to be.
    ForPreview tick -> when (tick == st.smartTick) $ for_ got \page ->
      change _
        { smartHits = Just { total: page.total, songs: page.songs, facts: page.facts }
        , smartNote =
            if page.total == 0 then Just (if needsSound st.smart then "Nothing matches this rule. Tempo, key and likeness only find recordings the catalog has analysed, and a file is like nothing until its own recording has been." else "Nothing matches this rule.")
            else if page.total > Rule.most then Just ("This matches " <> show page.total <> " tracks. A playlist takes the first " <> show Rule.most <> ".")
            else Nothing
        }
    ForSave over name rule -> case uris of
      Nothing -> pure unit
      Just [] -> note "Nothing matches this rule, so nothing was saved."
      Just us -> do
        written over name us
        Saved.keepRule name rule
        change _ { plArmed = Nothing }
        note ("Saved " <> tally (Array.length us) <> " as the playlist " <> name <> ".")
    ForQueue play -> case uris of
      Nothing -> pure unit
      Just [] -> note "Nothing matches this rule, so nothing was added."
      Just us -> do
        let
          adds = map (\u -> "add " <> Mpd.quote u) us
        if play then soft ([ "clear" ] <> adds <> [ "play" ]) else sendList Cmd adds
        note ((if play then "Playing " else "Added ") <> tally (Array.length us) <> (if play then "." else " to the queue."))
    ForRebuild name -> do
      change _ { plArmed = Nothing }
      case uris of
        Just us | not (Array.null us) -> do
          written true name us
          change _ { plNote = Just ("Made " <> name <> " again from its rule: " <> tally (Array.length us) <> "."), smartNote = Nothing }
        Just _ -> change _ { plNote = Just "Its rule matches nothing now, so the playlist was left as it is.", smartNote = Nothing }
        Nothing -> pure unit
