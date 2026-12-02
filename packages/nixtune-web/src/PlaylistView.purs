-- | The saved-playlist parts of the host's Queue view: the switch between
-- | the queue and the playlists, the save-as field under the queue, the
-- | list of saved playlists, and one playlist open for editing. State in,
-- | markup out; Playlists performs what the buttons name.
-- |
-- | Every playlist has a colour of its own (Marks). It is the stripe on
-- | its row in the list, the frame round it when it is open, and the
-- | mark on every row of the queue whose track is in it.
module PlaylistView
  ( paneSwitch
  , paneHead
  , shiftStyle
  , saveForm
  , savedView
  , editView
  ) where

import Prelude

import Data.Array (length, null)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (take)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Marks as Marks
import Mpd as Mpd
import Reorder (rowRef, rowShift)
import RowView as RowView
import Rule as Rule
import Types (Action(..), PlArm(..), QueuePane(..), State)
import Ui (classes, cls, gradeBadge, icon, iconSized)
import Web.Event.Event (EventType(..))

-- | Queue or Playlists, with whatever else belongs on that row after it.
paneSwitch :: forall m. State -> Array (H.ComponentHTML Action () m) -> H.ComponentHTML Action () m
paneSwitch st rest =
  HH.div [ cls "modeswitch" ]
    ( [ HH.div [ cls "seg" ]
          [ seg (st.pane == PaneQueue) PaneQueue ("Queue" <> count st.status.queueLength)
          , seg (st.pane /= PaneQueue) PaneSaved ("Playlists" <> count (length st.saved))
          ]
      , HH.div [ cls "grow-space" ] []
      ]
        <> rest
    )
  where
  count n = if n == 0 then "" else " (" <> show n <> ")"
  seg on p label =
    HH.button
      [ classes ([ "segbtn" ] <> (if on then [ "on" ] else []))
      , HE.onClick \_ -> SetPane p
      ]
      [ HH.text label ]

-- | The heading of a pane: a glyph, what the pane is, and one line about
-- | what a change made in it does. The line is the point. The queue and
-- | a saved playlist are both lists of tracks with the same rows and the
-- | same handles, and the difference that matters is the one nobody can
-- | see: one is temporary and the other is written to the player as it
-- | is edited.
paneHead :: forall w i. String -> String -> String -> HH.HTML w i
paneHead glyph title sub =
  HH.div [ cls "panehead" ]
    [ iconSized "sm" glyph
    , HH.div_
        [ HH.div [ cls "panetitle" ] [ HH.text title ]
        , HH.div [ cls "panesub" ] [ HH.text sub ]
        ]
    ]

-- | The transform of a row during a drag. The held row is lifted a
-- | little as well as moved, which is what makes it read as picked up;
-- | the scale has to be written here with the offset because an inline
-- | transform replaces the stylesheet's.
shiftStyle :: Boolean -> Number -> String
shiftStyle held dy =
  "transform: translateY(" <> show dy <> "px)" <> (if held then " scale(1.02)" else "")

-- | The queue as a new playlist, or over an old one in two presses.
saveForm :: forall m. State -> Array (H.ComponentHTML Action () m)
saveForm st =
  [ HH.div [ cls "libtop" ]
      [ HH.form [ cls "search", HE.onSubmit SaveQueue ]
          [ HH.input
              [ HP.type_ HP.InputText
              , HP.placeholder "Name, to save this queue as a playlist"
              , HP.value st.plName
              , HE.onValueInput PlNameText
              ]
          , HH.button
              [ HP.type_ HP.ButtonSubmit
              , classes (if replacing then [ "mode", "clear", "armed" ] else [])
              , HP.disabled (st.plName == "" || st.status.queueLength == 0)
              ]
              [ HH.text (if replacing then "Replace" else "Save as playlist") ]
          ]
      ]
  ]
    <> noteOf st
  where
  replacing = case st.plArmed of
    Just { arm: ArmReplace _ } -> true
    _ -> false

-- | The playlists saved on the player.
savedView :: forall m. State -> Array (H.ComponentHTML Action () m)
savedView st =
  [ paneHead "saved" "Saved playlists" "Kept on the player. They outlive the queue and a restart. Open one to edit it."
  , HH.div [ cls "row-actions" ]
      [ HH.div [ cls "grow-space" ] []
      , HH.button
          [ cls "withicon"
          , HP.title "Make a playlist from a rule the catalog answers: an artist's recordings in order, each once"
          , HE.onClick \_ -> SetPane PaneSmart
          ]
          [ iconSized "sm" "plus", HH.text "Smart playlist" ]
      ]
  ]
    <> noteOf st
    <>
      [ if null st.saved then HH.p [ cls "empty" ] [ HH.text "No saved playlists yet. Build a queue, then save it from the Queue tab." ]
        else HH.ul [ cls "list" ] (map row st.saved)
      ]
  where
  row p =
    -- The stripe is the playlist's own colour.
    HH.li [ cls "song", HP.style ("border-left:5px solid " <> Marks.tone (Marks.hueOf st p.name)) ]
      [ HH.button [ cls "grow", HP.title "Open to edit", HE.onClick \_ -> SetPane (PaneEdit p.name) ]
          [ HH.div [ cls "title" ] [ HH.text p.name ]
          , HH.div [ cls "line" ]
              [ HH.text
                  ( (if p.modified == "" then "" else "saved " <> take 10 p.modified)
                      <> (if isJust (Marks.ruleOf st p.name) then " · made from a rule" else "")
                  )
              ]
          ]
      , HH.button [ cls "ghost icon-btn", HP.title "Play now: the queue is replaced with this playlist", HE.onClick \_ -> PlayPlaylist p.name ] [ iconSized "sm" "play" ]
      , HH.button [ cls "ghost icon-btn", HP.title "Add this playlist's tracks to the end of the queue", HE.onClick \_ -> AddPlaylist p.name ] [ iconSized "sm" "toqueue" ]
      , deleteButton st p.name (iconSized "sm" "x")
      ]

-- | One playlist, open: its name to change, what can be done with it,
-- | and its rows to reorder or remove.
editView :: forall m. State -> String -> Array (H.ComponentHTML Action () m)
editView st name =
  [ paneHead "saved" ("Playlist: " <> name)
      "Every change here is written to the player as you make it: a row removed, a row moved, a rename. There is no save button and nothing to lose by leaving. Drag a row by its handle; tick rows to move or remove several."
  , HH.div [ cls "crumbs" ]
      [ HH.button [ cls "crumb", HE.onClick \_ -> SetPane PaneSaved ] [ HH.text "Playlists" ]
      , HH.span [ cls "crumb crumb-static" ] [ HH.text name ]
      ]
  , HH.div [ cls "libtop" ]
      [ HH.form [ cls "search", HE.onSubmit RenamePlaylist ]
          [ HH.input
              [ HP.type_ HP.InputText
              , HP.placeholder "Playlist name"
              , HP.value st.plRename
              , HE.onValueInput RenameText
              ]
          , HH.button [ HP.type_ HP.ButtonSubmit, HP.disabled (st.plRename == name || st.plRename == "") ] [ HH.text "Rename" ]
          ]
      ]
  , HH.div [ cls "row-actions" ]
      [ HH.span [ cls "count" ] [ HH.text (tally (length st.plSongs)) ]
      , HH.span [ cls "savedchip", HP.title "This playlist is saved on the player as it stands" ] [ iconSized "sm" "check", HH.text "saved" ]
      , HH.div [ cls "grow-space" ] []
      -- The two buttons that move tracks between the queue and this
      -- playlist say which way, in words and with an arrow each.
      , HH.button
          [ cls "withicon"
          , HP.disabled (st.status.queueLength == 0)
          , HP.title "Copy every track in the queue onto the end of this playlist. The queue is left as it is."
          , HE.onClick \_ -> AppendQueueTo name
          ]
          [ iconSized "sm" "fromqueue", HH.text ("Queue → this playlist" <> (if st.status.queueLength == 0 then "" else " (" <> show st.status.queueLength <> ")")) ]
      , HH.button
          [ cls "withicon"
          , HP.disabled (null st.plSongs)
          , HP.title "Copy this playlist's tracks onto the end of the queue. The playlist is left as it is."
          , HE.onClick \_ -> AddPlaylist name
          ]
          [ iconSized "sm" "toqueue", HH.text "This playlist → queue" ]
      , HH.button [ cls "primary", HP.disabled (null st.plSongs), HP.title "Play now: the queue is replaced with this playlist", HE.onClick \_ -> PlayPlaylist name ] [ HH.text "Play" ]
      , deleteButton st name (HH.text "Delete playlist")
      ]
  ]
    <> smartLine
    <> noteOf st
    <> (if null st.plSongs then [] else [ RowView.bulk st (length st.plSongs) false ])
    <>
      [ if not (Array.any (\p -> p.name == name) st.saved) && not (null st.saved) then
          HH.p [ cls "empty" ] [ HH.text "This playlist is not on the player any more." ]
        else if null st.plSongs then
          HH.p [ cls "empty" ] [ HH.text "This playlist is empty. In the Library, set \"Add to\" to this playlist and add tracks straight into it, or copy the queue in with the button above." ]
        else
          HH.ul [ classes ([ "list" ] <> (if st.drag /= Nothing then [ "dragging" ] else [])) ] (Array.mapWithIndex row st.plSongs)
      ]
  where
  tally n = if n == 1 then "1 track" else show n <> " tracks"
  -- A playlist made from a rule says so, and can be made again from it
  -- or have its rule opened in the builder.
  rebuilding = map _.arm st.plArmed == Just (ArmReplace name)
  smartLine = case Marks.ruleOf st name >>= Rule.decode of
    Nothing -> []
    Just rule ->
      [ HH.div [ cls "row-actions" ]
          [ HH.span [ cls "note", HP.style "margin:0;flex:1;min-width:0" ] [ HH.text ("Made from a rule: " <> Rule.said rule <> ".") ]
          , HH.button [ HP.title "Open this rule in the smart playlist builder", HE.onClick \_ -> SmartOpen name ] [ HH.text "Edit rule" ]
          , HH.button
              [ classes ([ "mode", "clear" ] <> (if rebuilding then [ "armed" ] else []))
              , HP.disabled st.smartBusy
              , HP.title "Replace this playlist with what its rule finds now"
              , HE.onClick \_ -> SmartRebuild name
              ]
              [ HH.text (if rebuilding then "Press again to rebuild" else "Rebuild") ]
          ]
      ]
  held = map _.from st.drag
  -- The rows carry the queue's refs and drag handlers: only one of the
  -- two lists is ever on the page, and Main sends a drag in an open
  -- playlist to playlistmove instead of move.
  row i s =
    HH.li
      ( [ HP.ref (rowRef i)
        , classes ([ "song" ] <> (if held == Just i then [ "held" ] else []))
        ]
          <> ( case rowShift st.drag i of
                 0.0 -> []
                 dy -> [ HP.style (shiftStyle (held == Just i) dy) ]
             )
      )
      [ HH.button
          [ cls "grip"
          , HP.title "Drag to reorder, or focus and use the arrow keys. A ticked row takes the other ticked rows with it."
          , HE.handler (EventType "pointerdown") (GrabRow i)
          , HE.onKeyDown (GripKey i)
          ]
          [ icon "grip" ]
      , RowView.tick st i
      , RowView.body i
          [ HH.div [ cls "title" ] [ HH.text (Mpd.songTitle s) ]
          , HH.div [ cls "line" ] [ HH.text (Mpd.songLine s) ]
          ]
      , gradeBadge s
      , HH.span [ cls "time" ] [ HH.text (if s.duration > 0.0 then Mpd.clock s.duration else "") ]
      , HH.button [ cls "ghost icon-btn", HP.title "Remove from this playlist", HE.onClick \_ -> PlRemove i ] [ iconSized "sm" "x" ]
      , RowView.playButton st "Play from here: the queue is replaced with this playlist, starting at this track" (PlPlayFrom name i)
      ]

-- | Delete, in two presses. In the list it is the row's ×; in an open
-- | playlist, where every row has a × that removes one track, it says
-- | what it deletes.
deleteButton :: forall m. State -> String -> H.ComponentHTML Action () m -> H.ComponentHTML Action () m
deleteButton st name idle =
  HH.button
    [ classes ([ "mode", "clear" ] <> (if armed then [ "armed" ] else []))
    , HP.title (if armed then "Press again to delete " <> name else "Delete this playlist")
    , HE.onClick \_ -> DeletePlaylist name
    ]
    [ if armed then HH.text "Press again to delete" else idle ]
  where
  armed = map _.arm st.plArmed == Just (ArmDelete name)

noteOf :: forall m. State -> Array (H.ComponentHTML Action () m)
noteOf st = maybe [] (\n -> [ HH.p [ cls "note" ] [ HH.text n ] ]) st.plNote