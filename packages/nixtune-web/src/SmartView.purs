-- | The smart playlist builder, as drawn: the rule's fields, the wheel
-- | its keys are chosen on, what the rule finds, and what to do with
-- | it. Smart performs what the buttons name.
-- |
-- | KEYS ARE CHOSEN ON THE WHEEL, not typed. A press on a key puts it in
-- | the rule or takes it out. Beside the wheel are the patterns of keys
-- | that go together (Wheel.shapes), each drawn on a small wheel of its
-- | own around the key last pressed; a press on one makes the rule's
-- | keys that pattern. The keys the rule holds are lit on the wheel and
-- | joined, in the order they were chosen. Each wedge also carries how
-- | many of the tracks found are in that key, so the wheel shows where
-- | a result sits before a key is chosen at all.
-- |
-- | There is no button to run the rule: what it finds follows every
-- | change (Smart).
module SmartView
  ( smartView
  ) where

import Prelude

import Data.Array (length, null)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (Pattern(..), split)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Mpd as Mpd
import PlaylistView (paneHead)
import Rule as Rule
import Types (Action(..), PlArm(..), QueuePane(..), State)
import Ui (classes, cls, gradeBadge, iconSized)
import Wheel as Wheel
import WheelView as WheelView

smartView :: forall m. State -> Array (H.ComponentHTML Action () m)
smartView st =
  [ paneHead "saved" "Smart playlist"
      "A rule the catalog answers. What it finds follows the rule as you change it. Saving writes that as an ordinary playlist on the player, which keeps the rule so it can be made again."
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
    -- What the catalog's analysis of each recording can be asked: the
    -- key, on the wheel, and the tempo.
    , HH.div [ cls "smartkeys" ]
        [ WheelView.wheel
            { chosen
            , anchor
            , counts: \k -> Array.length (Array.filter (_ == k) found')
            , press: \k _ -> SmartKey (Wheel.label k)
            , centre: \_ -> SmartKeysClear
            }
        , HH.div [ cls "smartside" ]
            [ HH.div [ cls "shapes" ] (map shapeButton Wheel.shapes)
            , HH.p [ cls "note", HP.style "margin:0" ]
                [ HH.text
                    ( case anchor of
                        Nothing -> "Press a key on the wheel. The patterns are laid around the key last pressed."
                        Just k -> "Around " <> Wheel.label k <> ", " <> Wheel.name k <> ". " <> (if Array.null chosen then "" else show (Array.length chosen) <> (if Array.length chosen == 1 then " key" else " keys") <> " chosen: " <> Wheel.written chosen <> ".")
                    )
                ]
            , HH.div [ HP.style "display:flex;flex-wrap:wrap;gap:.7rem 1rem;align-items:flex-end" ]
                [ field "Slowest, bpm" "bpmFrom" r.bpmFrom "118" "5rem"
                , field "Fastest, bpm" "bpmTo" r.bpmTo "126" "5rem"
                , HH.button
                    [ cls "ghost"
                    , HP.disabled (Array.null chosen)
                    , HP.title "Take every key out of the rule"
                    , HE.onClick \_ -> SmartKeysClear
                    ]
                    [ HH.text "Any key" ]
                ]
            ]
        ]
    ]
      <> likeness
      <>
        [ HH.div [ HP.style "display:flex;flex-wrap:wrap;gap:.5rem 1.2rem;align-items:center;font-size:.85rem" ]
            [ switch "Identified recordings only" "identified" r.identified "Only files that carry a MusicBrainz recording id, so each one is known to be the recording it says it is"
            , switch "Each recording once" "once" r.once "Of the files of one recording, the one from its earliest release, and the best copy of that"
            , switch "Lossless only" "lossless" r.lossless "Only files that keep every sample"
            , switch "Last first" "desc" r.desc "Turn the order round"
            , HH.div [ cls "grow-space" ] []
            -- The answer follows the rule by itself. This says when one
            -- is on its way, and asks again when pressed.
            , HH.button
                [ cls "ghost"
                , HP.disabled st.smartBusy
                , HP.title "What this rule finds follows every change. Press to ask again now."
                , HE.onClick \_ -> SmartRun
                ]
                [ if st.smartBusy then HH.span [ cls "spin" ] [] else iconSized "sm" "check" ]
            ]
        , HH.p [ cls "note" ] [ HH.text (Rule.said r <> ".") ]
        ]
      <> maybe [] (\n -> [ HH.p [ cls "note" ] [ HH.text n ] ]) st.smartNote
  -- The file the rule finds things like, when it has one, and in what.
  likeness =
    if r.like == "" then []
    else
      [ HH.div [ HP.style "display:flex;flex-wrap:wrap;gap:.5rem 1.2rem;align-items:center;font-size:.85rem" ]
          [ HH.span [ HP.title r.like, HP.style "min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;max-width:min(28rem, 80vw)" ]
              [ HH.text ("Like " <> leaf r.like) ]
          , HH.button [ cls "ghost icon-btn", HP.title "Take this file out of the rule", HE.onClick \_ -> SmartSet "like" "" ] [ iconSized "sm" "x" ]
          , switch "In key" "byKey" r.byKey "In a key that mixes with its key: the same place on the Camelot wheel, or the same mode one place either way"
          , switch "In tempo" "byTempo" r.byTempo "Within 6 percent of its tempo, or of half or twice it"
          , switch "Same genre" "byGenre" r.byGenre "Of its genre, as tagged"
          , switch "With a timbre" "byTimbre" r.byTimbre "Only recordings whose timbre the catalog has, which is what the order Closest in sound goes by"
          ]
      ]
  leaf path = fromMaybe path (Array.last (split (Pattern "/") path))
  -- The keys the rule holds, the key the patterns are laid around, and
  -- the keys of the tracks the rule has found.
  chosen = Wheel.read r.keys
  anchor = st.smartAnchor >>= Wheel.parse
  found' = maybe [] (\h -> Array.mapMaybe (\f -> f.key >>= Wheel.parse) h.facts) st.smartHits
  -- A pattern, drawn around the key it would be laid around: the key
  -- last pressed, or 8A before any has been.
  shapeButton sh =
    let
      keys = Array.nub (sh.keys (fromMaybe { n: 8, minor: true } anchor))
    in
      HH.button
        [ classes ([ "shape" ] <> (if isNothing anchor then [] else if sameKeys keys chosen then [ "on" ] else []))
        , HP.disabled (isNothing anchor)
        , HP.title (sh.hint <> (if isNothing anchor then ". Press a key on the wheel first." else ": " <> Wheel.written keys))
        , HE.onClick \_ -> SmartShape sh.id
        ]
        [ WheelView.mini keys, HH.span_ [ HH.text sh.label ] ]
  sameKeys a b = Array.length a == Array.length b && Array.all (\k -> Array.elem k b) a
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
      , HH.ul [ classes ([ "list" ] <> (if st.smartBusy then [ "stale" ] else [])) ] (Array.zipWith row hits.songs (map Just hits.facts <> map (const Nothing) hits.songs))
      ]
  row s fact =
    HH.li [ cls "song" ]
      [ HH.span [ cls "time", HP.style "flex:none;width:3rem;text-align:right" ] [ HH.text (maybe "" identity (Mpd.songYear s)) ]
      , HH.div [ cls "grow", HP.style "min-width:0" ]
          [ HH.div [ cls "title" ] [ HH.text (Mpd.songTitle s) ]
          , HH.div [ cls "line" ] [ HH.text (Mpd.songLine s) ]
          ]
      , HH.span [ cls "bpm", HP.title "Tempo, in beats a minute" ] [ HH.text (maybe "" (\b -> show (Int.round b)) (fact >>= _.bpm)) ]
      , WheelView.chip (fact >>= _.key)
      , gradeBadge s
      , HH.span [ cls "time" ] [ HH.text (if s.duration > 0.0 then Mpd.clock s.duration else "") ]
      ]