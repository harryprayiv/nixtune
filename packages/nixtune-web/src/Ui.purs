-- | What every view needs: class attributes, glyphs, and the quality
-- | badge that appears on every kind of track row.
module Ui where

import Prelude

import Canon (Fact)
import Data.Maybe (Maybe(..), maybe)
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

-- | The catalog's marks on a track, as small glyphs before its title,
-- | each with what it means in words for a pointer that rests on it:
-- |
-- |   a disc and a +   something a later edition added to the album: a
-- |                    session take, a demo, a bonus track
-- |   a ?              the catalog doubts the file is the recording its
-- |                    tags say
-- |
-- | A track on its album as the album first came out has no mark. It
-- | had a small disc at first, which at this size was a grey dot on
-- | nearly every row, and a mark on nearly every row marks nothing.
-- | `glyphKey` says the same under a list, for a finger.
placeMarks :: forall w i. Maybe Fact -> Array (HH.HTML w i)
placeMarks = case _ of
  Nothing -> []
  Just f ->
    ( if f.doubted then [ mark "doubt" "The catalog doubts this file is the recording its tags say. Smart playlists leave it out. Kissaten mode leaves it out when its sound is against its tags, and keeps it when only its length is." ]
      else []
    )
      <> case f.extra of
        Just true -> [ mark "extra" ("Not on the album as it first came out" <> year f <> ": a take, a demo or a bonus track from a later edition. Kissaten mode leaves it out of the album.") ]
        _ -> []
  where
  year f = maybe "" (\y -> " in " <> show y) f.firstYear
  mark kind words = HH.span [ classes [ "place", kind ], HP.title words ] [ icon kind ]

-- | What the small glyphs on a row mean, in a line under a list of
-- | rows. A pointer that rests on a glyph is told; a finger is not, and
-- | a glyph nobody can ask about is a light on some rows for no reason
-- | anybody can see.
glyphKey :: forall w i. HH.HTML w i
glyphKey =
  HH.p [ cls "glyphkey" ]
    [ entry (HH.span [ classes [ "mix", "on" ] ] [ icon "keyfit" ]) "its key goes with the track above"
    , entry (HH.span [ classes [ "place", "extra" ] ] [ icon "extra" ]) "added by a later edition, not on the album as first released"
    , entry (HH.span [ classes [ "place", "doubt" ] ] [ icon "doubt" ]) "the catalog doubts it is the recording its tags say"
    , entry (HH.span [ classes [ "fmt", "hires" ] ] [ HH.text "24/96" ]) "amber figures: beyond CD resolution"
    ]
  where
  entry glyph words = HH.span [ cls "entry" ] [ glyph, HH.text words ]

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
