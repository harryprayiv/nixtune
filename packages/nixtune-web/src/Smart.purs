-- | Smart playlists: a rule the catalog answers (Rule), run from the
-- | builder on the Playlists side of the Queue view, and saved as an
-- | ordinary playlist on the player.
-- |
-- | THE BUILDER FOLLOWS THE RULE AS IT IS WRITTEN. Every change to the
-- | rule, a letter typed, a switch, a key pressed on the wheel, is
-- | followed after a short pause by what the rule now finds, with no
-- | button to press (Main asks for `run` when the changes pause). What
-- | it found before stays on the page until the new answer replaces it,
-- | so the list changes in place and is never emptied between two
-- | answers. An answer to a rule that has since been changed again is
-- | dropped.
-- |
-- | A saved smart playlist is not a live view. Saving runs the rule once and
-- | writes what it found as a stored playlist, which then plays, edits
-- | and outlives the catalog like any other. The rule is kept on the
-- | playlist as a sticker (Marks.keepRule), so the playlist can be made
-- | again from it when the library has grown, and the builder can be
-- | opened on it to change it.
-- |
-- | The strict rule the builder opens on is the one the catalog exists
-- | for: only files that carry a MusicBrainz recording id, each
-- | recording once, from its earliest release, oldest first.
module Smart
  ( set
  , flip
  , key
  , shape
  , clearKeys
  , run
  , save
  , toQueue
  , open
  , rebuild
  ) where

import Prelude hiding (flip)

import Canon as Canon
import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing)
import Data.String (trim)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Marks as Marks
import Mpd as Mpd
import Net (sendList, softly)
import Playlists as Playlists
import Rule (Rule)
import Rule as Rule
import Types (Conn(..), M, PlArm(..), QueuePane(..))
import Web.Event.Event (Event, preventDefault)
import Wheel as Wheel

-- | A field of the rule, typed in. The rule has changed, which
-- | `smartTick` records: an answer still on its way was to the rule as
-- | it was, and is dropped when it lands (run).
-- |
-- | The field `like` is a file, and is not typed: it is set from a row
-- | of the queue or of a playlist ("Similar", RowView.bulk). Setting it
-- | opens the builder on the rule for what mixes with that file
-- | (Rule.alike) and runs it. Setting it to nothing takes the file out
-- | of the rule that is there.
set :: forall o m. MonadAff m => String -> String -> M o m Unit
set "like" file
  | file /= "" = do
      Playlists.setPane PaneSmart
      H.modify_ \st -> st { smart = Rule.alike file, smartName = "", smartHits = Nothing, smartNote = Nothing, smartAnchor = Nothing, smartTick = st.smartTick + 1 }
      run
set field v = changed \r -> case field of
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

-- | A switch of the rule, flipped.
flip :: forall o m. String -> M o m Unit
flip field = changed \r -> case field of
  "lossless" -> r { lossless = not r.lossless }
  "identified" -> r { identified = not r.identified }
  "once" -> r { once = not r.once }
  "desc" -> r { desc = not r.desc }
  "byKey" -> r { byKey = not r.byKey }
  "byTempo" -> r { byTempo = not r.byTempo }
  "byGenre" -> r { byGenre = not r.byGenre }
  "byTimbre" -> r { byTimbre = not r.byTimbre }
  _ -> r

-- | The rule, changed. What it last found stays shown until what it
-- | now finds arrives.
changed :: forall o m. (Rule -> Rule) -> M o m Unit
changed f = H.modify_ \st -> st { smart = f st.smart, smartNote = Nothing, smartTick = st.smartTick + 1 }

-- | A key pressed on the wheel: into the rule's keys, or out of them.
-- | It becomes the key the patterns are laid around (shape); taken out,
-- | the last key still chosen is that key instead.
key :: forall o m. String -> M o m Unit
key raw = case Wheel.parse raw of
  Nothing -> pure unit
  Just k -> do
    changed \r -> r { keys = Wheel.written (Wheel.toggled k (Wheel.read r.keys)) }
    H.modify_ \st ->
      let
        keys = Wheel.read st.smart.keys
      in
        st { smartAnchor = map Wheel.label (if Array.elem k keys then Just k else Array.last keys) }

-- | A pattern of keys, laid around the key last pressed: the rule's
-- | keys become that pattern. With no key pressed there is nothing to
-- | lay it around, and nothing happens.
shape :: forall o m. String -> M o m Unit
shape id = do
  anchor <- H.gets \st -> st.smartAnchor >>= Wheel.parse
  case anchor, Wheel.shapeOf id of
    Just k, Just s -> changed \r -> r { keys = Wheel.written (Array.nub (s.keys k)) }
    _, _ -> pure unit

-- | No key: the rule takes every key again.
clearKeys :: forall o m. M o m Unit
clearKeys = do
  changed _ { keys = "" }
  H.modify_ _ { smartAnchor = Nothing }

note :: forall o m. String -> M o m Unit
note n = H.modify_ _ { smartNote = Just n, smartBusy = false }

-- | Ask the catalog what a rule finds, at most `want` rows of it.
asked :: forall o m. MonadAff m => Rule -> Int -> M o m (Maybe Canon.Page)
asked rule want = do
  path <- H.gets \st -> st.caps >>= _.catalogPath
  case path of
    Nothing -> do
      note "This player names no catalog, and a smart playlist is made from one."
      pure Nothing
    Just p -> do
      -- Counted, not switched: a rule changed while one answer is on
      -- its way asks again, and the builder is busy until the last of
      -- them has landed.
      H.modify_ \st -> st { smartAsks = st.smartAsks + 1, smartBusy = true }
      got <- H.liftAff (Canon.queryRaw p (Rule.body rule want))
      H.modify_ \st -> st { smartAsks = max 0 (st.smartAsks - 1), smartBusy = st.smartAsks > 1 }
      when (isNothing got) (H.modify_ _ { smartNote = Just "The catalog did not answer." })
      pure got

-- | How many rows of a result the builder shows.
previewRows :: Int
previewRows = 200

-- | Run the rule and show the start of what it finds. An answer to a
-- | rule that was changed while the catalog was working it out is
-- | dropped: the answer to the rule as it now stands is already asked
-- | for or about to be.
run :: forall o m. MonadAff m => M o m Unit
run = do
  before <- H.get
  got <- asked before.smart previewRows
  now <- H.gets _.smartTick
  when (now == before.smartTick) case got of
    Nothing -> pure unit
    Just page -> H.modify_ _
      { smartHits = Just { total: page.total, songs: page.songs, facts: page.facts }
      , smartNote =
          if page.total == 0 then Just (if needsSound before.smart then "Nothing matches this rule. Tempo, key and likeness only find recordings the catalog has analysed, and a file is like nothing until its own recording has been." else "Nothing matches this rule.")
          else if page.total > Rule.most then Just ("This matches " <> show page.total <> " tracks. A playlist takes the first " <> show Rule.most <> ".")
          else Nothing
      }

-- | Whether a rule asks anything of the catalog's analysis.
needsSound :: Rule -> Boolean
needsSound r = trim r.like /= "" || trim r.bpmFrom /= "" || trim r.bpmTo /= "" || trim r.keys /= ""

-- | Every file a rule finds, in its order.
files :: forall o m. MonadAff m => Rule -> M o m (Maybe (Array String))
files rule = map (map (map _.file <<< _.songs)) (asked rule Rule.most)

-- | Write files as a playlist: over the one of that name, or as a new
-- | one. All of it is one command list.
written :: forall o m. MonadAff m => Boolean -> String -> Array String -> M o m Unit
written over name uris =
  sendList Cmd
    ( (if over then [ "playlistclear " <> Mpd.quote name ] else [])
        <> map (\u -> "playlistadd " <> Mpd.quote name <> " " <> Mpd.quote u) uris
    )

tally :: Int -> String
tally n = if n == 1 then "1 track" else show n <> " tracks"

-- | The save field was submitted. A new name saves at once. A name
-- | already saved arms the button, and a second press within a few
-- | seconds replaces that playlist with what the rule finds.
save :: forall o m. MonadAff m => Event -> M o m Unit
save ev = do
  liftEffect (preventDefault ev)
  st <- H.get
  let
    name = trim st.smartName
    over = Playlists.exists st name
  case Playlists.badName name of
    Just why -> note why
    Nothing
      | over && not (Playlists.armedFor (ArmReplace name) st) -> do
          Playlists.arm (ArmReplace name)
          note ("A playlist called " <> name <> " is already saved. Press Save again to replace it with what this rule finds.")
      | otherwise -> do
          got <- files st.smart
          case got of
            Nothing -> pure unit
            Just [] -> note "Nothing matches this rule, so nothing was saved."
            Just uris -> do
              written over name uris
              Marks.keepRule name (Rule.encode st.smart)
              H.modify_ _ { plArmed = Nothing }
              note ("Saved " <> tally (Array.length uris) <> " as the playlist " <> name <> ".")

-- | What the rule finds, onto the end of the queue, or in place of it
-- | and played.
toQueue :: forall o m. MonadAff m => Boolean -> M o m Unit
toQueue play = do
  rule <- H.gets _.smart
  got <- files rule
  case got of
    Nothing -> pure unit
    Just [] -> note "Nothing matches this rule, so nothing was added."
    Just uris -> do
      let
        adds = map (\u -> "add " <> Mpd.quote u) uris
      if play then softly ([ "clear" ] <> adds <> [ "play" ]) else sendList Cmd adds
      note ((if play then "Playing " else "Added ") <> tally (Array.length uris) <> (if play then "." else " to the queue."))

-- | Open the builder on the rule a playlist was made from.
open :: forall o m. MonadAff m => String -> M o m Unit
open name = do
  st <- H.get
  case Marks.ruleOf st name >>= Rule.decode of
    Just rule -> do
      Playlists.setPane PaneSmart
      H.modify_ \s -> s { smart = rule, smartName = name, smartHits = Nothing, smartNote = Nothing, smartAnchor = map Wheel.label (Array.last (Wheel.read rule.keys)), smartTick = s.smartTick + 1 }
      -- And shown at work, so the builder opens on what the rule finds
      -- now with the save field under it.
      run
    Nothing -> H.modify_ _ { plNote = Just (name <> " was not made from a rule.") }

-- | Make a playlist again from its rule, in two presses: what is in it
-- | now, hand edits included, is replaced.
rebuild :: forall o m. MonadAff m => String -> M o m Unit
rebuild name = do
  st <- H.get
  case Marks.ruleOf st name >>= Rule.decode of
    Nothing -> H.modify_ _ { plNote = Just (name <> " was not made from a rule.") }
    Just rule
      | not (Playlists.armedFor (ArmReplace name) st) -> do
          Playlists.arm (ArmReplace name)
          H.modify_ _ { plNote = Just "Press again to replace this playlist with what its rule finds now. Rows moved or removed by hand are lost." }
      | otherwise -> do
          got <- files rule
          H.modify_ _ { plArmed = Nothing }
          case got of
            Just uris | not (Array.null uris) -> do
              written true name uris
              H.modify_ _ { plNote = Just ("Made " <> name <> " again from its rule: " <> tally (Array.length uris) <> "."), smartNote = Nothing }
            Just _ -> H.modify_ _ { plNote = Just "Its rule matches nothing now, so the playlist was left as it is.", smartNote = Nothing }
            Nothing -> H.modify_ \s -> s { plNote = s.smartNote, smartNote = Nothing }