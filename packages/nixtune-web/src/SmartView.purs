-- | The smart playlist builder, as drawn: the rule's fields, what the
-- | rule finds, and what to do with it. Smart performs what the buttons
-- | name.
module SmartView
  ( smartView
  ) where

import Prelude

import Data.Array (length, null)
import Data.Maybe (Maybe(..), isNothing, maybe)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Mpd as Mpd
import PlaylistView (paneHead)
import Rule as Rule
import Types (Action(..), PlArm(..), QueuePane(..), State)
import Ui (classes, cls, gradeBadge)

smartView :: forall m. State -> Array (H.ComponentHTML Action () m)
smartView st =
  [ paneHead "saved" "Smart playlist"
      "A rule the catalog answers. Saving writes what it finds as an ordinary playlist on the player, which keeps the rule so it can be made again."
  , HH.div [ cls "crumbs" ]
      [ HH.button [ cls "crumb", HE.onClick \_ -> SetPane PaneSaved ] [ HH.text "Playlists" ]
      , HH.span [ cls "crumb crumb-static" ] [ HH.text "Smart playlist" ]
      ]
  ]
    <>
      ( if isNothing (st.caps >>= _.catalogPath) then
          [ HH.p [ cls "empty" ] [ HH.text "This player names no catalog. A smart playlist is made from the catalog's reading of the library." ] ]
        else form <> found
      )
  where
  r = st.smart
  field label key value hint width =
    HH.label [ HP.style "display:flex;flex-direction:column;gap:.2rem;font-size:.78rem" ]
      [ HH.text label
      , HH.input
          [ HP.type_ HP.InputText
          , HP.value value
          , HP.placeholder hint
          , HP.style ("width:" <> width)
          , HE.onValueInput (SmartSet key)
          ]
      ]
  switch label key on title =
    HH.label [ HP.title title, HP.style "display:flex;align-items:center;gap:.4rem;cursor:pointer;white-space:nowrap" ]
      [ HH.input [ HP.type_ HP.InputCheckbox, HP.checked on, HE.onChecked \_ -> SmartFlip key ]
      , HH.text label
      ]
  form =
    [ HH.div [ HP.style "display:flex;flex-wrap:wrap;gap:.7rem 1rem;align-items:flex-end" ]
        [ field "Artist" "who" r.who "Metallica; or several; like this" "min(22rem, 80vw)"
        , field "Words" "q" r.q "in the title, album, genre" "min(14rem, 80vw)"
        , field "From year" "from" r.from "1983" "5rem"
        , field "To year" "to" r.to "1991" "5rem"
        , HH.label [ HP.style "display:flex;flex-direction:column;gap:.2rem;font-size:.78rem" ]
            [ HH.text "In order of"
            , HH.select [ HE.onValueChange (SmartSet "order") ]
                (map (\o -> HH.option [ HP.value o.key, HP.selected (o.key == r.order) ] [ HH.text o.label ]) Rule.orders)
            ]
        , field "At most" "limit" r.limit (show Rule.most) "5rem"
        ]
    , HH.div [ HP.style "display:flex;flex-wrap:wrap;gap:.5rem 1.2rem;align-items:center;font-size:.85rem" ]
        [ switch "Identified recordings only" "identified" r.identified "Only files that carry a MusicBrainz recording id, so each one is known to be the recording it says it is"
        , switch "Each recording once" "once" r.once "Of the files of one recording, the one from its earliest release, and the best copy of that"
        , switch "Lossless only" "lossless" r.lossless "Only files that keep every sample"
        , switch "Last first" "desc" r.desc "Turn the order round"
        , HH.div [ cls "grow-space" ] []
        , HH.button [ cls "primary", HP.disabled st.smartBusy, HE.onClick \_ -> SmartRun ] [ HH.text (if st.smartBusy then "Asking…" else "Find") ]
        ]
    , HH.p [ cls "note" ] [ HH.text (Rule.said r <> ".") ]
    ]
      <> maybe [] (\n -> [ HH.p [ cls "note" ] [ HH.text n ] ]) st.smartNote
  replacing = case st.plArmed of
    Just { arm: ArmReplace n } -> n == st.smartName
    _ -> false
  found = case st.smartHits of
    Nothing -> []
    Just hits ->
      [ HH.div [ cls "row-actions" ]
          [ HH.span [ cls "count" ]
              [ HH.text
                  ( show hits.total <> (if hits.total == 1 then " track" else " tracks")
                      <> (if length hits.songs < hits.total then ", the first " <> show (length hits.songs) <> " shown" else "")
                  )
              ]
          , HH.div [ cls "grow-space" ] []
          , HH.button [ HP.disabled (st.smartBusy || null hits.songs), HP.title "Add what this rule finds to the end of the queue", HE.onClick \_ -> SmartQueue false ] [ HH.text "Add to queue" ]
          , HH.button [ HP.disabled (st.smartBusy || null hits.songs || st.locked), HP.title "Replace the queue with what this rule finds and play", HE.onClick \_ -> SmartQueue true ] [ HH.text "Play" ]
          ]
      , HH.div [ cls "libtop" ]
          [ HH.form [ cls "search", HE.onSubmit SmartSave ]
              [ HH.input
                  [ HP.type_ HP.InputText
                  , HP.placeholder "Name, to save this as a playlist"
                  , HP.value st.smartName
                  , HE.onValueInput SmartName
                  ]
              , HH.button
                  [ HP.type_ HP.ButtonSubmit
                  , classes (if replacing then [ "mode", "clear", "armed" ] else [])
                  , HP.disabled (st.smartBusy || st.smartName == "" || null hits.songs)
                  ]
                  [ HH.text (if replacing then "Replace" else "Save as playlist") ]
              ]
          ]
      , HH.ul [ cls "list" ] (map row hits.songs)
      ]
  row s =
    HH.li [ cls "song" ]
      [ HH.span [ cls "time", HP.style "flex:none;width:3rem;text-align:right" ] [ HH.text (maybe "" identity (Mpd.songYear s)) ]
      , HH.div [ cls "grow", HP.style "min-width:0" ]
          [ HH.div [ cls "title" ] [ HH.text (Mpd.songTitle s) ]
          , HH.div [ cls "line" ] [ HH.text (Mpd.songLine s) ]
          ]
      , gradeBadge s
      , HH.span [ cls "time" ] [ HH.text (if s.duration > 0.0 then Mpd.clock s.duration else "") ]
      ]
