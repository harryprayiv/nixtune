-- | What every view needs: class attributes, glyphs, and the quality
-- | badge that appears on every kind of track row.
module Ui where

import Prelude

import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Mpd (Quality(..), Song)
import Mpd as Mpd

-- | One glyph from the set in index.html, painted with the colour of
-- | whatever contains it. Each is an SVG behind a CSS mask, so it
-- | inherits the button's colour and keeps the same size everywhere;
-- | emoji did neither, which is what made the speaker shift in place.
icon :: forall w i. String -> HH.HTML w i
icon name = HH.span [ classes [ "i", "i-" <> name ] ] []

iconSized :: forall w i. String -> String -> HH.HTML w i
iconSized size name = HH.span [ classes [ "i", size, "i-" <> name ] ] []

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

classes :: forall r i. Array String -> HP.IProp (class :: String | r) i
classes = HP.classes <<< map HH.ClassName

-- | What a track is: its container, and for a lossless file the depth
-- | and rate MPD read from it, "FLAC 24/96". Three colours carry the
-- | three answers the eye is looking for when choosing between copies:
-- | beyond CD, lossless, lossy. Nothing at all for a stream or an
-- | extension the page does not recognise: a blank says less than a
-- | wrong guess.
gradeBadge :: forall w i. Song -> HH.HTML w i
gradeBadge song = case Mpd.songGrade song of
  Nothing -> HH.text ""
  Just g ->
    HH.span
      [ classes [ "fmt", kind g ]
      , HP.title (words g)
      ]
      ( [ HH.text g.label ]
          <> case g.figures of
            Just f -> [ HH.span [ cls "figs" ] [ HH.text f ] ]
            Nothing -> []
      )
  where
  kind g
    | g.hires = "hires"
    | g.quality == Lossless = "lossless"
    | otherwise = "lossy"
  words g
    | g.hires = full g <> ": lossless, beyond CD resolution"
    | g.quality == Lossless = full g <> ": lossless"
    | otherwise = g.label <> ": lossy"
  full g = case g.figures of
    Just f -> g.label <> " " <> f
    Nothing -> g.label
