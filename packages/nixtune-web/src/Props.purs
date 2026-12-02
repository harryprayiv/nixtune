-- | The track table's columns: what can be shown about a track, how
-- | each is written in a cell, and what clicking its heading sorts by.
-- |
-- | The number, the title, the file badge and the length are always
-- | there. Everything else is a property that can be switched on and off
-- | from the column settings at the end of the heading row, and the
-- | choice is kept in the browser (Layout).
-- |
-- | The settings also say which order the shown properties stand in, and
-- | a column's left edge can be dragged in the heading row to size it.
-- | The title has whatever width the properties leave.
-- |
-- | A property is read from the Song where MPD's listing carries it and
-- | from the catalog's Fact where it does not (Canon). While the list is
-- | MPD's own, because no catalog is named or it did not answer, a
-- | column only the catalog can fill is blank and no heading sorts.
module Props
  ( Prop
  , all
  , defaults
  , byKey
  , shown
  , listed
  , Sized
  , widthOf
  , cell
  , gridColumns
  , dateOf
  ) where

import Prelude

import Canon (Fact)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Data.String as String
import Mpd (Song)
import Mpd as Mpd

-- | One property.
-- |
-- |   key      its name in the saved layout and in the page's actions
-- |   label    its heading
-- |   sort     the catalog's name for the order a click on the heading
-- |            asks for (packages/nixtune-catalog, Api.sortKeys)
-- |   width    its share of the row, as a CSS grid track
-- |   figures  whether it is set in the figures' face, like the year
type Prop = { key :: String, label :: String, sort :: String, width :: String, figures :: Boolean }

all :: Array Prop
all =
  [ { key: "artist", label: "Artist", sort: "artist", width: "minmax(0, 1.5fr)", figures: false }
  , { key: "album", label: "Album", sort: "album", width: "minmax(0, 1.9fr)", figures: false }
  , { key: "year", label: "Year", sort: "year", width: "3rem", figures: true }
  , { key: "albumartist", label: "Album artist", sort: "albumartist", width: "minmax(0, 1.5fr)", figures: false }
  , { key: "genre", label: "Genre", sort: "genre", width: "minmax(0, 1fr)", figures: false }
  , { key: "composer", label: "Composer", sort: "composer", width: "minmax(0, 1.3fr)", figures: false }
  , { key: "disc", label: "Disc", sort: "disc", width: "2.4rem", figures: true }
  , { key: "codec", label: "Codec", sort: "codec", width: "3.6rem", figures: true }
  , { key: "rate", label: "kHz", sort: "rate", width: "3.2rem", figures: true }
  , { key: "bits", label: "Bits", sort: "bits", width: "2.6rem", figures: true }
  , { key: "bitrate", label: "kbps", sort: "bitrate", width: "3.4rem", figures: true }
  , { key: "size", label: "MB", sort: "size", width: "3.4rem", figures: true }
  , { key: "added", label: "Added", sort: "added", width: "5.6rem", figures: true }
  , { key: "copies", label: "Copies", sort: "copies", width: "3.6rem", figures: true }
  , { key: "path", label: "Path", sort: "path", width: "minmax(0, 2.4fr)", figures: false }
  ]

-- | What the table shows until somebody chooses: what it always showed.
defaults :: Array String
defaults = [ "artist", "album", "year" ]

byKey :: String -> Maybe Prop
byKey k = Array.find (\p -> p.key == k) all

-- | The chosen properties, in the order they were put in, each once,
-- | and without any name this page does not know.
shown :: Array String -> Array Prop
shown keys = Array.mapMaybe byKey (Array.nub keys)

-- | Every property as the settings list them: the shown ones first, in
-- | their order, then the rest in the table's own.
listed :: Array String -> Array Prop
listed keys = shown keys <> Array.filter (\p -> not (Array.elem p.key keys)) all

-- | A width somebody dragged a column to, in pixels.
type Sized = { key :: String, px :: Number }

widthOf :: Array Sized -> String -> Maybe Number
widthOf sized key = map _.px (Array.find (\s -> s.key == key) sized)

-- | The title's track and then one for each shown property, as the
-- | grid the heading row and every row are laid out on. A property that
-- | was dragged to a width has it, and gives some up only when the list
-- | is too narrow for all of them; the rest have their own share. The
-- | title keeps 7rem whatever happens (Types.titleFloor).
gridColumns :: Array Sized -> Array Prop -> String
gridColumns sized ps = joinWith " " ([ "minmax(7rem, 2.2fr)" ] <> map track ps)
  where
  track p = case widthOf sized p.key of
    Just px -> "minmax(0, " <> show px <> "px)"
    Nothing -> p.width

-- | What a cell says. Blank when the file's tags have nothing, or when
-- | only the catalog knows and the list is not the catalog's.
cell :: Prop -> Song -> Maybe Fact -> String
cell p s fact = case p.key of
  "artist" -> fromMaybe "" s.artist
  "album" -> fromMaybe "" s.album
  "year" -> fromMaybe "" (Mpd.songYear s)
  "albumartist" -> fromMaybe "" s.albumArtist
  "genre" -> fromMaybe "" s.genre
  "disc" -> maybe "" show s.disc
  "path" -> s.file
  "composer" -> from _.composer
  "codec" -> from _.codec
  "rate" -> from (\f -> map (\r -> tenths (Int.toNumber r / 1000.0)) f.rate)
  "bits" -> from (\f -> map show f.bits)
  "bitrate" -> from (\f -> map (\b -> show (b / 1000)) f.bitrate)
  "size" -> from (\f -> map (\n -> tenths (n / 1048576.0)) f.size)
  "added" -> from (\f -> map dateOf f.added)
  -- One is what a track is expected to be, and is not worth a figure.
  "copies" -> from (\f -> if f.copies > 1 then Just (show f.copies) else Nothing)
  _ -> ""
  where
  from :: (Fact -> Maybe String) -> String
  from get = fromMaybe "" (fact >>= get)

-- | A number to one decimal place, with no place when it is whole.
tenths :: Number -> String
tenths n =
  let
    t = Int.round (n * 10.0)
  in
    show (t / 10) <> (if t `mod` 10 == 0 then "" else "." <> show (t `mod` 10))

-- | A unix time as a date, year first, in UTC. The arithmetic is the
-- | usual one for a civil date from a count of days.
dateOf :: Int -> String
dateOf seconds =
  let
    -- Division of whole numbers here rounds down, which is what a
    -- count of days and of eras needs.
    z = seconds / 86400 + 719468
    era = z / 146097
    doe = z - era * 146097
    yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    mp = (5 * doy + 2) / 153
    d = doy - (153 * mp + 2) / 5 + 1
    m = if mp < 10 then mp + 3 else mp - 9
    y = yoe + era * 400 + (if m <= 2 then 1 else 0)
    two n = (if n < 10 then "0" else "") <> show n
  in
    String.joinWith "-" [ show y, two m, two d ]