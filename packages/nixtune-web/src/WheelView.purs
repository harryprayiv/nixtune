-- | The Camelot wheel, as drawn (Wheel has the arithmetic): the wheel a
-- | smart playlist's keys are chosen on, the small wheels that show a
-- | pattern of keys, and the chip a key is shown as beside a track.
-- |
-- | The wheel is an SVG, drawn in a square of side two around its
-- | centre, so every size of it is the same drawing scaled. Its
-- | elements are made in the SVG namespace by hand: the page uses no
-- | SVG library, and these few elements are all it needs of one.
module WheelView
  ( wheel
  , mini
  , chip
  , keyChip
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (joinWith)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.UIEvent.MouseEvent (MouseEvent)
import Wheel (Key, Point)
import Wheel as Wheel

svg :: forall r w i. String -> Array (HP.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
svg = HH.elementNS (HH.Namespace "http://www.w3.org/2000/svg") <<< HH.ElemName

-- | An attribute by name. An SVG element's class is not the property an
-- | HTML element's is, so a class is set as an attribute too.
at :: forall r i. String -> String -> HP.IProp r i
at k = HP.attr (HH.AttrName k)

box :: String
box = "-1.06 -1.06 2.12 2.12"

num :: Number -> String
num = show

-- | The lines of a pattern, between the stars: from each chosen key to the next, in the
-- | order they were chosen, and back to the first when there are more
-- | than two, so three keys are a triangle and four a kite.
lines :: forall w i. Array Key -> Array (HH.HTML w i)
lines ks = case map Wheel.starAt ks of
  [] -> []
  [ _ ] -> []
  [ p, q ] -> [ line p q ]
  ps -> [ svg "polygon" [ at "class" "wh-line", at "points" (joinWith " " (map (\p -> num p.x <> "," <> num p.y) ps)) ] [] ]
  where
  line :: Point -> Point -> HH.HTML w i
  line p q = svg "line" [ at "class" "wh-line", at "x1" (num p.x), at "y1" (num p.y), at "x2" (num q.x), at "y2" (num q.y) ] []

-- | A star on each chosen key.
stars :: forall w i. Number -> Array Key -> Array (HH.HTML w i)
stars r = map \k ->
  let
    p = Wheel.starAt k
  in
    svg "circle" [ at "class" "wh-star", at "cx" (num p.x), at "cy" (num p.y), at "r" (num r) ] []

-- | The wheel keys are chosen on.
-- |
-- |   chosen   the keys the rule holds, in the order they were chosen,
-- |            lit and joined as a constellation
-- |   anchor   the key the patterns are laid around: the last one
-- |            pressed, ringed
-- |   counts   how many of the tracks the rule has found are in each
-- |            key, written small in its wedge
-- |   press    what a press on a key does
-- |   centre   what a press on the hub does
wheel
  :: forall w i
   . { chosen :: Array Key
     , anchor :: Maybe Key
     , counts :: Key -> Int
     , press :: Key -> MouseEvent -> i
     , centre :: MouseEvent -> i
     }
  -> HH.HTML w i
wheel o =
  -- Drawn from the bottom up: the wedges, which take the presses; the
  -- lines of the constellation; the names, over the lines so a line
  -- never strikes a name out; the stars; the hub.
  svg "svg" [ at "class" "wheel", at "viewBox" box, at "role" "group", at "aria-label" "Keys, on the Camelot wheel" ]
    ( map key Wheel.every
        <> lines o.chosen
        <> Array.concatMap named Wheel.every
        <> stars 0.034 o.chosen
        <> [ hub ]
    )
  where
  key k =
    let
      on = Array.elem k o.chosen
      n = o.counts k
    in
      svg "g"
        [ at "class" (joinWith " " ([ "wh-key" ] <> (if on then [ "on" ] else []) <> (if o.anchor == Just k then [ "anchor" ] else [])))
        , at "role" "button"
        , at "aria-pressed" (if on then "true" else "false")
        , HE.onClick (o.press k)
        ]
        [ svg "title" [] [ HH.text (Wheel.label k <> ", " <> Wheel.name k <> (if n > 0 then ": " <> show n <> " of the tracks found" else "")) ]
        , svg "path" [ at "d" (Wheel.wedge k), at "fill" (Wheel.tone k) ] []
        ]
  -- A key's name, a little inside the middle of its wedge, which leaves
  -- the wedge's outer edge for the star of a chosen key; and under it
  -- how many of the tracks found are in that key.
  named k =
    let
      p = Wheel.place k
      on = Array.elem k o.chosen
      n = o.counts k
      lit = if on then " on" else ""
    in
      [ svg "text" [ at "x" (num (p.x * 0.96)), at "y" (num (p.y * 0.96 + (if n > 0 then 0.015 else 0.04))), at "class" ("wh-label" <> lit) ] [ HH.text (Wheel.label k) ] ]
        <> (if n > 0 then [ svg "text" [ at "x" (num (p.x * 0.96)), at "y" (num (p.y * 0.96 + 0.1)), at "class" ("wh-count" <> lit) ] [ HH.text (show n) ] ] else [])
  hub =
    svg "g" [ at "class" "wh-hub", at "role" "button", HE.onClick o.centre ]
      [ svg "title" [] [ HH.text (if Array.null o.chosen then "No key chosen: every key is in" else "Clear the keys") ]
      , svg "circle" [ at "cx" "0", at "cy" "0", at "r" (num (Wheel.ringInner - 0.03)) ] []
      , svg "text" [ at "x" "0", at "y" (if isJust o.anchor then "-0.02" else "0.04"), at "class" "wh-hub-key" ]
          [ HH.text (fromMaybe "any" (map Wheel.label o.anchor)) ]
      , svg "text" [ at "x" "0", at "y" "0.12", at "class" "wh-hub-name" ]
          [ HH.text (fromMaybe "" (map Wheel.name o.anchor)) ]
      ]

-- | A small wheel showing one pattern of keys, with nothing written on
-- | it: the wedges faint, the pattern's keys lit and joined.
mini :: forall w i. Array Key -> HH.HTML w i
mini ks =
  svg "svg" [ at "class" "wheel mini", at "viewBox" box, at "aria-hidden" "true" ]
    ( map (\k -> svg "path" [ at "class" (if Array.elem k ks then "wh-on" else "wh-off"), at "d" (Wheel.wedge k), at "fill" (Wheel.tone k) ] []) Wheel.every
        <> lines ks
        <> stars 0.09 ks
    )

-- | A key as a chip in its colour, when there is one: beside a track.
chip :: forall w i. Maybe String -> HH.HTML w i
chip raw = case raw >>= Wheel.parse of
  Just k -> keyChip k ("Key: " <> Wheel.label k <> ", " <> Wheel.name k)
  Nothing -> HH.text ""

-- | A key's chip with its own title.
keyChip :: forall w i. Key -> String -> HH.HTML w i
keyChip k title =
  HH.span
    [ HP.class_ (HH.ClassName "keychip")
    , HP.title title
    , HP.style ("--key:" <> Wheel.tone k)
    ]
    [ HH.text (Wheel.label k) ]
