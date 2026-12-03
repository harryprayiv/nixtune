-- | Smart playlists: a rule the catalog answers (Rule), run from the
-- | builder on the Playlists side of the Queue view, and saved as an
-- | ordinary playlist on the player.
-- |
-- | A smart playlist is not a live view. Saving runs the rule once and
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
  , run
  , save
  , toQueue
  , open
  , rebuild
  ) where

import Prelude hiding (flip)

import Canon as Canon
import Data.Array as Array
import Data.Maybe (Maybe(..))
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

-- | A field of the rule, typed in. What the rule last found is no
-- | longer what it finds.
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
      H.modify_ _ { smart = Rule.alike file, smartName = "", smartHits = Nothing, smartNote = Nothing }
      run
set field v = H.modify_ \st -> st
  { smart = case field of
      "who" -> st.smart { who = v }
      "q" -> st.smart { q = v }
      "from" -> st.smart { from = v }
      "to" -> st.smart { to = v }
      "limit" -> st.smart { limit = v }
      "order" -> st.smart { order = v }
      "bpmFrom" -> st.smart { bpmFrom = v }
      "bpmTo" -> st.smart { bpmTo = v }
      "keys" -> st.smart { keys = v }
      "like" -> st.smart { like = v }
      _ -> st.smart
  , smartHits = Nothing
  , smartNote = Nothing
  }

-- | A switch of the rule, flipped.
flip :: forall o m. String -> M o m Unit
flip field = H.modify_ \st -> st
  { smart = case field of
      "lossless" -> st.smart { lossless = not st.smart.lossless }
      "identified" -> st.smart { identified = not st.smart.identified }
      "once" -> st.smart { once = not st.smart.once }
      "desc" -> st.smart { desc = not st.smart.desc }
      "byKey" -> st.smart { byKey = not st.smart.byKey }
      "byTempo" -> st.smart { byTempo = not st.smart.byTempo }
      "byGenre" -> st.smart { byGenre = not st.smart.byGenre }
      "byTimbre" -> st.smart { byTimbre = not st.smart.byTimbre }
      _ -> st.smart
  , smartHits = Nothing
  , smartNote = Nothing
  }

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
      H.modify_ _ { smartBusy = true }
      got <- H.liftAff (Canon.queryRaw p (Rule.body rule want))
      H.modify_ _ { smartBusy = false }
      when (got == Nothing) (note "The catalog did not answer.")
      pure got

-- | How many rows of a result the builder shows.
previewRows :: Int
previewRows = 200

-- | Run the rule and show the start of what it finds.
run :: forall o m. MonadAff m => M o m Unit
run = do
  rule <- H.gets _.smart
  got <- asked rule previewRows
  case got of
    Nothing -> pure unit
    Just page -> H.modify_ _
      { smartHits = Just { total: page.total, songs: page.songs }
      , smartNote =
          if page.total == 0 then Just (if needsSound rule then "Nothing matches this rule. Tempo, key and likeness only find recordings the catalog has analysed, and a file is like nothing until its own recording has been." else "Nothing matches this rule.")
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
      H.modify_ _ { smart = rule, smartName = name, smartHits = Nothing, smartNote = Nothing }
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