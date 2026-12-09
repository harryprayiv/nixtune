-- | The tag browser as data: up to three columns, the track list under
-- | them, and the arithmetic over both. Nothing here performs an effect.
-- | Tags performs the requests this module works out, and Library draws
-- | what it describes.
-- |
-- | The model is the column browser of the classic iTunes library view.
-- | Each column lists the distinct values of one tag, narrowed by the
-- | selection in every column to its left and by the search text. Each
-- | column has an All row at the top; an empty selection means All. The
-- | track list is what every selection and the search narrow to, and with
-- | none of them that is the whole library.
-- |
-- | A CHOICE IN ONE COLUMN IS THAT COLUMN'S ALONE. Changing or clearing
-- | one column's selection leaves every other column's selection as it
-- | is. The columns to its right are listed again, because what they
-- | hold depends on it, and a value chosen there that the new list no
-- | longer holds is dropped when that list lands (Browsing.arrive); a value
-- | it still holds stays chosen. So taking a filter off never takes
-- | another one off with it. Earlier a change in a column put every
-- | column to its right back to All, which made clearing the genre
-- | throw away the artist and the album as well.
-- |
-- | The artist column is AlbumArtist. MPD falls back to Artist for a file
-- | without one, in `list` and in filters alike, so a compilation is one
-- | row and an album tagged only with a track artist still appears.
-- |
-- | ORDER IS THE PAGE'S. `list` prints its values in byte order, which is
-- | case sensitive and puts every lower case initial after Z. Every column
-- | is therefore ordered here, by its *Sort tag where the file has one and
-- | by the value otherwise, with the browser's locale-aware comparison, so
-- | "dEUS" sits among the Ds and "The Beatles" tagged "Beatles, The" sits
-- | among the Bs. The letter rail is worked out against the same order,
-- | so its letters always land where the eye expects them.
module Browse where

import Prelude

import Canon (Fact)
import Data.Array as Array
import Data.Enum (enumFromTo, fromEnum)
import Data.Foldable (lookup)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String (joinWith, toLower)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Common (localeCompare)
import Data.Traversable (traverse)
import Filter as Filter
import Mpd (Song)
import Mpd as Mpd
import Picks (Picks)
import Picks as Picks

-- | The three axes. AxArtist is the album artist.
data Axis = AxGenre | AxArtist | AxAlbum

derive instance eqAxis :: Eq Axis

-- | The columns in order, left to right. The genre column is not always
-- | drawn, so this is the full chain and `shownAxes` is what is on screen.
axisOrder :: Array Axis
axisOrder = [ AxGenre, AxArtist, AxAlbum ]

-- | One distinct value of a column: what is drawn, what it is ordered
-- | by, and for an album the year it is ordered by first.
type TagValue = { display :: String, key :: String, year :: Maybe Int }

-- | A scrollable list's scroll position and how much of it is on screen.
type Viewport = { top :: Number, height :: Number }

-- | One column.
-- |
-- |   values    the column's values in the page's order
-- |   selected  the displayed values picked here; empty means All
-- |   anchor    the last value clicked without shift, which a shift click
-- |             extends from
-- |   gen       which request the values answer; a reply tagged with an
-- |             older one is thrown away
-- |   pending   whether the current request is still out; the column
-- |             keeps showing its previous values until it lands
-- |   byYear    the values are in year order, which the letter rail does
-- |             not apply to
type Column =
  { values :: Array TagValue
  , selected :: Array String
  , anchor :: Maybe String
  , gen :: Int
  , pending :: Boolean
  , byYear :: Boolean
  , vp :: Viewport
  }

-- | One page of the track list: the rows from `page * trackPage`, and
-- | what the catalog knows of each beyond a Song, one for one with the
-- | rows, when the list is the catalog's and empty when it is MPD's.
type Sheet = { page :: Int, rows :: Array Song, facts :: Array Fact }

-- | The track list, held a page at a time.
-- |
-- | The result is cut into pages of trackPage rows, and the list holds
-- | the pages around where it is scrolled to, whichever they are, up to
-- | keepPages of them. A page is asked for when the viewport comes near
-- | it and kept when the viewport leaves, so scrolling back shows rows
-- | at once, and a dragged scrollbar asks only for where it is now.
-- |
-- | The list used to hold one unbroken run of rows from one starting
-- | row. Scrolling on added a page to its end, one request at a time,
-- | and a jump outside the run threw the whole run away and started a
-- | new one. On a long library a fast scroll therefore always landed
-- | outside the run, each landing discarded what had just arrived, and
-- | the list stayed empty for as long as the scrolling went on.
-- |
-- |   held      the pages held, in no order
-- |   out       the pages asked for and not yet answered
-- |   total     how many tracks the list is of: `count` for a filter,
-- |             the song count from `stats` for the whole library, the
-- |             catalog's own figure when the list is the catalog's,
-- |             and corrected by a page that comes back short
-- |   counted   whether total is known rather than awaited
-- |   picked    what the user has selected in the list, as rows of the
-- |             whole result (Picks) and not as the tracks the page
-- |             happens to hold, so a selection can be all seventy
-- |             thousand rows, or a run whose middle was never fetched
-- |   anchor    the row a shift click extends from
type Tracks =
  { held :: Array Sheet
  , out :: Array Int
  , total :: Int
  , counted :: Boolean
  , gen :: Int
  , vp :: Viewport
  , picked :: Picks
  , anchor :: Maybe Int
  }

-- | The whole browser.
-- |
-- |   order     the three columns left to right. A column narrows the
-- |                ones to its right, so this is also the order of the
-- |                chain. Set by dragging the column buttons.
-- |   hidden       the columns that are switched off. A hidden column is
-- |                out of the chain: it narrows nothing and is asked for
-- |                nothing. Genre starts hidden because this library has
-- |                hundreds of distinct genre strings, most of them
-- |                spellings of each other.
-- |   lossless     whether everything is narrowed to the files that keep
-- |                every sample. It is one more term of every filter, so
-- |                the columns narrow with the list.
-- |   wide         whether the track list is wide enough to be a table,
-- |                one line a track with a column per fact. Measured,
-- |                because the row height the slices are counted in
-- |                depends on it (trackPitch).
-- |   widths       each column's share of the row, as flex weights, and
-- |   split        the columns' share of the height against the track
-- |                list's. Both are what dragging a divider changes.
-- |   query        the committed search text, which narrows every column
-- |                and the track list
-- |   regex        whether MPD answered the startup probe for regular
-- |                expression filters. Without them a column can only
-- |                hold one selected value, because MPD has no other way
-- |                to say "this or that" in one command.
type Browser =
  { order :: Array Axis
  , hidden :: Array Axis
  , lossless :: Boolean
  , wide :: Boolean
  , widths :: Widths
  , split :: Number
  , genre :: Column
  , artist :: Column
  , album :: Column
  , tracks :: Tracks
  , query :: Maybe String
  , regex :: Boolean
  }

-- | A fresh column or list, before anything has been asked for. The
-- | height is a guess at the viewport, which the page replaces with a
-- | measurement as soon as the element exists.
emptyColumn :: Number -> Column
emptyColumn height =
  { values: []
  , selected: []
  , anchor: Nothing
  , gen: 0
  , pending: false
  , byYear: false
  , vp: { top: 0.0, height }
  }

emptyTracks :: Number -> Tracks
emptyTracks height =
  { held: []
  , out: []
  , total: 0
  , counted: false
  , gen: 0
  , vp: { top: 0.0, height }
  , picked: Picks.none
  , anchor: Nothing
  }

emptyBrowser :: Number -> Browser
emptyBrowser height =
  { order: axisOrder
  , hidden: [ AxGenre ]
  , lossless: false
  , wide: false
  , widths: evenWidths
  , split: defaultSplit
  , genre: emptyColumn height
  , artist: emptyColumn height
  , album: emptyColumn height
  , tracks: emptyTracks height
  , query: Nothing
  , regex: false
  }

columnOf :: Axis -> Browser -> Column
columnOf axis br = case axis of
  AxGenre -> br.genre
  AxArtist -> br.artist
  AxAlbum -> br.album

setColumn :: Axis -> Column -> Browser -> Browser
setColumn axis col br = case axis of
  AxGenre -> br { genre = col }
  AxArtist -> br { artist = col }
  AxAlbum -> br { album = col }

modifyColumn :: Axis -> (Column -> Column) -> Browser -> Browser
modifyColumn axis f br = setColumn axis (f (columnOf axis br)) br

-- | A column with no selection, no contents and its scroll at the top,
-- | keeping only its viewport height and its generation. This is what a
-- | column to the right of a change becomes before it is asked for again.
cleared :: Column -> Column
cleared col = (emptyColumn col.vp.height) { gen = col.gen }

-- | The columns on screen, in order.
shownAxes :: Browser -> Array Axis
shownAxes br = Array.filter (\a -> not (Array.elem a br.hidden)) br.order

isShown :: Axis -> Browser -> Boolean
isShown axis br = not (Array.elem axis br.hidden)

-- ---------------------------------------------------------------------
-- Layout

-- | Each column's flex weight. Only the ratios matter.
type Widths = { genre :: Number, artist :: Number, album :: Number }

evenWidths :: Widths
evenWidths = { genre: 1.0, artist: 1.0, album: 1.0 }

-- | The columns' share of the browser's height.
defaultSplit :: Number
defaultSplit = 0.55

-- | No divider can squeeze a column or the list below this share.
minShare :: Number
minShare = 0.15

widthOf :: Axis -> Widths -> Number
widthOf axis w = case axis of
  AxGenre -> w.genre
  AxArtist -> w.artist
  AxAlbum -> w.album

setWidth :: Axis -> Number -> Widths -> Widths
setWidth axis n w = case axis of
  AxGenre -> w { genre = n }
  AxArtist -> w { artist = n }
  AxAlbum -> w { album = n }

-- | Move the divider between two neighbouring columns by a share of the
-- | whole row. What one gains the other loses, so the columns that are
-- | not next to the divider keep their width, and neither neighbour goes
-- | below minShare of the pair.
shiftWidths :: Axis -> Axis -> Number -> Array Axis -> Widths -> Widths
shiftWidths left right share shown w =
  let
    total = Array.foldl (\acc a -> acc + widthOf a w) 0.0 shown
    pair = widthOf left w + widthOf right w
    floor' = pair * minShare
    l = clamp floor' (pair - floor') (widthOf left w + share * total)
  in
    setWidth right (pair - l) (setWidth left l w)

-- | The label a column's row carries. For an artist it is the sort name
-- | when the files have one, because that is what the column is ordered
-- | by: "Davis, Miles" sits among the Ds and reads as a D, and a name in
-- | a script the rail has no letter for is shown by its romanised sort
-- | name, with the name as tagged beside it (`alias`).
rowLabel :: Axis -> TagValue -> String
rowLabel axis v = case axis of
  AxArtist | v.key /= "" -> v.key
  _ -> v.display

-- | The name as tagged, when the label is something else and the name
-- | is in a script other than Latin. "The Beatles" beside "Beatles, The"
-- | would say the same thing twice; a name in kana beside its romanised
-- | form says something the label does not.
rowAlias :: Axis -> TagValue -> Maybe String
rowAlias axis v =
  if rowLabel axis v /= v.display && nonLatin v.display then Just v.display else Nothing

-- | Does a string hold a letter from beyond the Latin blocks.
nonLatin :: String -> Boolean
nonLatin = Array.any (\c -> fromEnum c > 0x24F) <<< String.toCodePointArray

-- | The columns that narrow this one: everything to its left that is on
-- | screen. A genre column that is switched off is out of the chain
-- | entirely rather than a hidden constraint.
leftOf :: Axis -> Browser -> Array Axis
leftOf axis br = Array.takeWhile (_ /= axis) (shownAxes br)

-- | The columns this one narrows: everything to its right.
rightOf :: Axis -> Browser -> Array Axis
rightOf axis br = Array.drop 1 (Array.dropWhile (_ /= axis) (shownAxes br))

-- ---------------------------------------------------------------------
-- Tags and filters

-- | The tag a filter matches against, and the one `list` is asked for.
filterTag :: Axis -> String
filterTag = case _ of
  AxGenre -> "genre"
  AxArtist -> "albumartist"
  AxAlbum -> "album"

-- | The label MPD puts on the value lines of a `list` reply.
listLabel :: Axis -> String
listLabel = case _ of
  AxGenre -> "Genre"
  AxArtist -> "AlbumArtist"
  AxAlbum -> "Album"

-- | The label of the sort key MPD groups the values under, if any.
keyLabel :: Axis -> Maybe String
keyLabel = case _ of
  AxGenre -> Nothing
  AxArtist -> Just "AlbumArtistSort"
  AxAlbum -> Just "AlbumSort"

-- | A short stable name for an axis: element refs and the browser's store.
tagOf :: Axis -> String
tagOf = case _ of
  AxGenre -> "genre"
  AxArtist -> "artist"
  AxAlbum -> "album"

axisLabel :: Axis -> String
axisLabel = case _ of
  AxGenre -> "Genre"
  AxArtist -> "Artist"
  AxAlbum -> "Album"

pluralOf :: Axis -> String
pluralOf = case _ of
  AxGenre -> "genres"
  AxArtist -> "artists"
  AxAlbum -> "albums"

-- | What one column's selection contributes to a filter, if anything.
selectionTerm :: Axis -> Browser -> Maybe Filter.Term
selectionTerm axis br = Filter.anyOf (filterTag axis) (columnOf axis br).selected

-- | What the search text contributes, if anything.
queryTerm :: Browser -> Maybe Filter.Term
queryTerm br = map Filter.contains br.query

-- | What the lossless switch contributes: the file's name ends in one of
-- | the extensions the page badges as lossless. It is a regular
-- | expression, so the switch is only offered on an MPD that takes them.
losslessTerm :: Browser -> Maybe Filter.Term
losslessTerm br =
  if br.lossless && br.regex then
    Just (Filter.matches "file" ("(?i)\\.(" <> joinWith "|" Mpd.losslessExtensions <> ")$"))
  else Nothing

-- | The terms every list shares: the search and the lossless switch.
commonTerms :: Browser -> Array Filter.Term
commonTerms br = Array.fromFoldable (queryTerm br) <> Array.fromFoldable (losslessTerm br)

-- | The filter one column is listed under: the selections to its left,
-- | the search and the lossless switch.
columnFilter :: Axis -> Browser -> Maybe String
columnFilter axis br =
  Filter.conjoin (Array.mapMaybe (\a -> selectionTerm a br) (leftOf axis br) <> commonTerms br)

-- | The filter the track list is of: every selection, the search and
-- | the lossless switch. Nothing is the whole library.
trackFilter :: Browser -> Maybe String
trackFilter br =
  Filter.conjoin (Array.mapMaybe (\a -> selectionTerm a br) (shownAxes br) <> commonTerms br)

-- | Is anything narrowing the browser that Reset would clear.
isNarrowed :: Browser -> Boolean
isNarrowed br =
  not (isNothing br.query) || Array.any (\a -> not (Array.null (columnOf a br).selected)) axisOrder

-- | Is this column narrowed by nothing, so that it lists the whole
-- | library. Those are the lists worth keeping in the browser's store.
isPlain :: Axis -> Browser -> Boolean
isPlain axis br = isNothing (columnFilter axis br)

-- | Whether the album column is ordered by year: when an artist is
-- | selected, so the column reads as that artist's discography. Across
-- | the whole library year order is not a way of finding anything.
yearOrdered :: Axis -> Browser -> Boolean
yearOrdered axis br = axis == AxAlbum && not (Array.null br.artist.selected)

-- | The one command a column is built from, whatever is selected. The
-- | group keyword brings the sort key, and for a discography the date,
-- | in the same reply. MPD reads `group` pairs from the end of the line,
-- | and the first one it reads is the outermost; that order changes only
-- | how the reply is nested, which `Mpd.parseGrouped` does not depend on.
listCommand :: Axis -> Browser -> String
listCommand axis br =
  joinWith " " (Array.filter (_ /= "") [ "list", filterTag axis, maybe' (columnFilter axis br), groups ])
  where
  maybe' = fromMaybe "" <<< map Mpd.quote
  groups = case axis of
    AxGenre -> ""
    AxArtist -> "group albumartistsort"
    AxAlbum -> if yearOrdered axis br then "group albumsort group date group originaldate" else "group albumsort"

-- | A `list` reply as a column's values, in the page's order. Empty
-- | values are dropped: MPD lists the songs that lack the tag under "",
-- | and an empty row is not something to choose. A value that arrives
-- | under more than one sort key, because its files are tagged
-- | inconsistently, appears once, under the key that sorts first.
columnValues :: Axis -> Boolean -> Array String -> Array TagValue
columnValues axis byYear block =
  Array.nubBy (\a b -> compare a.display b.display) (Array.sortBy order values)
  where
  values = Array.mapMaybe toValue (Mpd.parseGrouped (listLabel axis) block)
  toValue g
    | g.value == "" = Nothing
    | otherwise =
        Just
          { display: g.value
          , key: case keyLabel axis >>= \l -> lookup l g.context of
              Just k | k /= "" -> k
              _ -> g.value
          -- The year the recording first came out where the files say
          -- (OriginalDate), and the year of this pressing where they do
          -- not: a 1959 session reissued in 2011 belongs under 1959.
          , year:
              if byYear then
                case lookup "OriginalDate" g.context of
                  Just d | d /= "" -> yearOf d
                  _ -> lookup "Date" g.context >>= yearOf
              else Nothing
          }
  order = if byYear then byYearThenKey else byKey

-- | A column with one value moved to its head whatever its sort key: in
-- | the artist column, on a host with the YouTube helper, the album
-- | artist the downloads are tagged with (Caps.youtubeArtist). It takes
-- | the empty key, which is the key that sorts first, so the letter rail,
-- | which is worked out from the keys, counts it under # with everything
-- | else that sorts before A. Any other column, or a column without that
-- | value, is returned as it came.
pinFirst :: Maybe String -> Axis -> Array TagValue -> Array TagValue
pinFirst name axis values = case axis, name of
  AxArtist, Just n -> case Array.partition (\v -> v.display == n) values of
    { yes: [ v ], no } -> Array.cons (v { key = "" }) no
    _ -> values
  _, _ -> values

-- | The first four characters of a Date tag, when they are a year.
yearOf :: String -> Maybe Int
yearOf d = case Int.fromString (String.take 4 d) of
  Just y | String.length (String.take 4 d) == 4 && y > 0 -> Just y
  _ -> Nothing

byKey :: TagValue -> TagValue -> Ordering
byKey a b = localeCompare a.key b.key <> localeCompare a.display b.display

-- | A dated album before an undated one; then by year; then by key.
byYearThenKey :: TagValue -> TagValue -> Ordering
byYearThenKey a b = case a.year, b.year of
  Just x, Just y -> compare x y <> byKey a b
  Just _, Nothing -> LT
  Nothing, Just _ -> GT
  Nothing, Nothing -> byKey a b

-- | What the track list is of, said in words. One value is named; more
-- | than one is counted, because three dozen artist names is not a
-- | heading.
trackScope :: Browser -> String
trackScope br = case parts <> search of
  [] -> if br.lossless && br.regex then "Every lossless file" else "The whole library"
  ps -> joinWith ", " ps <> (if br.lossless && br.regex then ", lossless only" else "")
  where
  parts = Array.mapMaybe describe (shownAxes br)
  describe a = case (columnOf a br).selected of
    [] -> Nothing
    [ v ] -> Just v
    vs -> Just (show (Array.length vs) <> " " <> pluralOf a)
  search = case br.query of
    Just q -> [ "matching \"" <> q <> "\"" ]
    Nothing -> []

-- | The column a choice is being made in: the first in the chain with
-- | nothing selected, or the last column once everything is chosen.
-- |
-- | Side by side this changes nothing, because every column is on screen.
-- | Stacked on a phone it is the whole navigation model: only this column
-- | is drawn, and the choices already made appear above it as chips that
-- | go back (index.html decides which of the two applies, by width).
activeAxis :: Browser -> Axis
activeAxis br =
  fromMaybe AxAlbum
    (Array.find (\a -> Array.null (columnOf a br).selected) (shownAxes br) `orElse` Array.last (shownAxes br))

-- | The first of two answers that is one.
orElse :: forall a. Maybe a -> Maybe a -> Maybe a
orElse a b = case a of
  Just _ -> a
  Nothing -> b

-- | The values between two entries of a column, in the column's own
-- | order, which is what a shift click means.
spanBetween :: String -> String -> Array String -> Array String
spanBetween a b values = case Array.elemIndex a values, Array.elemIndex b values of
  Just i, Just j -> Array.slice (min i j) (max i j + 1) values
  _, _ -> [ b ]

-- | Add a value to a selection or take it out, which is what a click
-- | with the platform's modifier means.
toggled :: String -> Array String -> Array String
toggled v vs = if Array.elem v vs then Array.filter (_ /= v) vs else Array.snoc vs v
-- ---------------------------------------------------------------------
-- Rows and the slice of them that is drawn

-- | What is in a column's list: the All row, then one row per value.
data ColRow = AllRow | ValueRow TagValue

-- | A column shows every entry it has. Only the rows inside the scroll
-- | viewport are put in the page, with a blank block above and below
-- | standing in for the rest, so the scrollbar is the true length of the
-- | list and the DOM holds a few dozen nodes instead of ten thousand.
-- |
-- | That is what makes this work: the page has to know how tall a row is
-- | rather than measure every one. These two numbers are the only place
-- | a row height is written down: Library hands them to the stylesheet
-- | as --row on each list, and index.html sizes rows by that.
rowHeight :: Number
rowHeight = 32.0

-- | A track row is two lines.
trackHeight :: Number
trackHeight = 44.0

-- | A track row's height as a table row, where the list is wide enough
-- | for one line to hold everything the two lines held.
tableHeight :: Number
tableHeight = 30.0

-- | The least width, in pixels, at which the track list is a table.
tableWidth :: Number
tableWidth = 700.0

-- | The row height the track list is drawn and counted in right now.
trackPitch :: Browser -> Number
trackPitch br = if br.wide then tableHeight else trackHeight

-- | Rows drawn above and below the viewport, so a fast scroll does not
-- | show a gap before the next frame lands.
overscan :: Int
overscan = 8

-- | How many rows a column has, the All row included.
rowCount :: Column -> Int
rowCount col = Array.length col.values + 1

rowAt :: Column -> Int -> Maybe ColRow
rowAt col i
  | i == 0 = Just AllRow
  | otherwise = ValueRow <$> Array.index col.values (i - 1)

-- | Which row a value sits on.
rowOfValue :: String -> Column -> Maybe Int
rowOfValue v col = (_ + 1) <$> Array.findIndex (\x -> x.display == v) col.values

-- | The row of the first selected value that the column still holds.
selectionRow :: Column -> Maybe Int
selectionRow col = Array.head (Array.mapMaybe (\v -> rowOfValue v col) col.selected)

-- | The value drawn at the top of the viewport, which a refresh keeps
-- | in place when the column has no selection to pin instead.
topValue :: Column -> Maybe String
topValue col = _.display <$> Array.index col.values (Int.floor (col.vp.top / rowHeight) - 1)

-- | Which rows of a list of `total` rows at `pitch` pixels each are
-- | inside the viewport, with the overscan on both sides.
type Slice = { first :: Int, count :: Int }

sliceFor :: Viewport -> Number -> Int -> Slice
sliceFor vp pitch total = { first, count: last - first }
  where
  first = clamp 0 total (Int.floor (vp.top / pitch) - overscan)
  last = clamp 0 total (Int.ceil ((vp.top + vp.height) / pitch) + overscan)

-- | The row under the top edge of the viewport.
topRow :: Viewport -> Number -> Int
topRow vp pitch = Int.floor (vp.top / pitch)

-- ---------------------------------------------------------------------
-- The letter rail

-- | A column longer than this gets a letter rail. Below it the rail is
-- | more work to read than the list it would move. A column in year order
-- | never gets one.
letterRailThreshold :: Int
letterRailThreshold = 40

hasRail :: Column -> Boolean
hasRail col = not col.byYear && Array.length col.values > letterRailThreshold

-- | # then A to Z. # is everything that sorts before A: digits and
-- | punctuation. Anything that sorts after Z is reached from Z.
alphabet :: Array String
alphabet = Array.cons "#" (map CodeUnits.singleton (enumFromTo 'A' 'Z'))

-- | The index in a column's values where a letter's section starts: the
-- | first value whose key sorts at or after that letter, by the same
-- | comparison the column is ordered by. A binary search, since the
-- | column is sorted. The bound is the lower case letter, because the
-- | locale order puts "a" before "A" and a value that is exactly "a"
-- | belongs under A.
sectionStart :: String -> Array TagValue -> Int
sectionStart l values
  | l == "#" = 0
  | otherwise = go 0 (Array.length values)
  where
  bound = toLower l
  go lo hi
    | lo >= hi = lo
    | otherwise =
        let
          mid = (lo + hi) / 2
        in
          case Array.index values mid of
            Just v | localeCompare v.key bound == LT -> go (mid + 1) hi
            _ -> go lo mid

-- | A run of rows the rail treats as one letter's: where it starts and
-- | where the next drawn letter starts.
type Section = { letter :: String, start :: Int, end :: Int }

-- | The sections of the letters the rail draws. A drawn letter owns every
-- | row from its own start to the next drawn letter's start, so with the
-- | full alphabet each letter owns its own rows, and with a thinned rail
-- | "M" also owns what files under N.
sectionsOf :: Array String -> Column -> Array Section
sectionsOf letters col = Array.zipWith (\l b -> { letter: l, start: b.start, end: b.end }) letters bounds
  where
  n = Array.length col.values
  starts = map (\l -> sectionStart l col.values) letters
  ends = Array.snoc (Array.drop 1 starts) n
  bounds = Array.zipWith (\s e -> { start: s, end: max s e }) starts ends

-- | The row a letter's button scrolls to, counting the All row, when the
-- | letter has anything under it.
firstUnder :: Array String -> String -> Column -> Maybe Int
firstUnder letters l col = do
  s <- Array.find (\x -> x.letter == l) (sectionsOf letters col)
  if s.end > s.start then Just (s.start + 1) else Nothing

-- | Which drawn letters have anything under them, so the rail can grey
-- | out the rest instead of scrolling nowhere.
lettersPresent :: Array String -> Column -> Array String
lettersPresent letters col = map _.letter (Array.filter (\s -> s.end > s.start) (sectionsOf letters col))

-- | How tall one rail letter has to be to be read and hit with a thumb.
railPitch :: Number
railPitch = 15.0

-- | The letters the rail draws in a column of this height. All 27 when
-- | they fit at railPitch; otherwise #, then every second, third or so
-- | letter counting from A, and always Z, which is what the iOS index does
-- | on a short list. A letter that is not drawn is still reachable: its
-- | rows belong to the drawn letter before it.
railLetters :: Column -> Array String
railLetters col = Array.filter keep alphabet
  where
  n = Array.length alphabet
  room = max 3 (Int.floor (col.vp.height / railPitch))
  -- # and Z are always drawn, so the letters A to Y share what is left.
  step = max 1 (Int.ceil (Int.toNumber (n - 2) / Int.toNumber (room - 2)))
  keep l = case Array.elemIndex l alphabet of
    Just i -> i == 0 || i == n - 1 || (i - 1) `mod` step == 0
    Nothing -> false

-- | The drawn letter whose section holds the row at the top of the
-- | viewport: the row whose larger part is on screen, so a list scrolled
-- | to its end, where the top row is cut, still marks the letter that was
-- | asked for.
letterAt :: Array String -> Column -> Maybe String
letterAt letters col = _.letter <$> Array.find (\s -> s.start <= i && i < s.end) (sectionsOf letters col)
  where
  i = Int.floor ((col.vp.top + rowHeight / 2.0) / rowHeight) - 1

-- ---------------------------------------------------------------------
-- The track list

-- | How many tracks one page is. Small enough that a page is instant
-- | on a library of any size, large enough that an ordinary scroll does
-- | not ask twice a second.
trackPage :: Int
trackPage = 200

-- | How many pages the list holds at once. Beyond this the page
-- | furthest from the viewport goes.
keepPages :: Int
keepPages = 16

-- | How many pages may be asked for at once. Two, so the page under the
-- | viewport and the one ahead of it travel together; no more, so a
-- | dragged scrollbar does not leave a queue of pages nobody is looking
-- | at in front of the one it stops on.
pagesOut :: Int
pagesOut = 2

-- | The page a row is on, and the row a page starts at.
pageOf :: Int -> Int
pageOf row = row / trackPage

pageStart :: Int -> Int
pageStart page = page * trackPage

heldPage :: Tracks -> Int -> Maybe Sheet
heldPage t page = Array.find (\h -> h.page == page) t.held

-- | Whether a page has been asked for and not yet answered.
isOut :: Tracks -> Int -> Boolean
isOut t page = Array.elem page t.out

-- | Whether the list is waiting on anything.
awaiting :: Tracks -> Boolean
awaiting t = not (Array.null t.out)

-- | The track drawn at one row of the whole result, when the page it is
-- | on is held.
trackAt :: Tracks -> Int -> Maybe Song
trackAt t row = heldPage t (pageOf row) >>= \h -> Array.index h.rows (row - pageStart h.page)

-- | What the catalog knows of the track at one row, likewise.
factAt :: Tracks -> Int -> Maybe Fact
factAt t row = heldPage t (pageOf row) >>= \h -> Array.index h.facts (row - pageStart h.page)

-- | The pages the viewport wants: every page a drawn row is on, and the
-- | page half a page beyond each end of what is drawn, so the next rows
-- | are usually there before they are scrolled to. In the order they are
-- | wanted in: the page under the top of the viewport first.
wantedPages :: Tracks -> Number -> Array Int
wantedPages t pitch
  | t.total <= 0 = [ 0 ]
  | otherwise = Array.nub ([ pageOf top ] <> Array.range (pageOf from) (pageOf to))
      where
      lastRow = t.total - 1
      top = clamp 0 lastRow (topRow t.vp pitch)
      bottom = clamp 0 lastRow (Int.ceil ((t.vp.top + t.vp.height) / pitch))
      from = clamp 0 lastRow (top - trackPage / 2)
      to = clamp 0 lastRow (bottom + trackPage / 2)

-- | The wanted pages that are neither held nor asked for, as many as
-- | may still be asked for.
pagesToAsk :: Tracks -> Number -> Array Int
pagesToAsk t pitch =
  Array.take (max 0 (pagesOut - Array.length t.out))
    (Array.filter (\p -> isNothing (heldPage t p) && not (isOut t p)) (wantedPages t pitch))

-- | The list with a page that has arrived put in, and the page furthest
-- | from the viewport dropped when that makes too many.
withPage :: Number -> Sheet -> Tracks -> Tracks
withPage pitch h t = t { held = kept, out = Array.filter (_ /= h.page) t.out }
  where
  here = pageOf (topRow t.vp pitch)
  far x = if x.page > here then x.page - here else here - x.page
  all = Array.cons h (Array.filter (\x -> x.page /= h.page) t.held)
  kept = Array.take keepPages (Array.sortWith far all)

-- | Whether a row of the result is picked. Asked by row and not by
-- | track: what is picked is rows of the whole result (Picks), most of
-- | which the page holds no track for.
isPicked :: Tracks -> Int -> Boolean
isPicked t row = Picks.has row t.picked

-- | What a click on a track row selects.
-- |
-- | Plain picks that one row, the platform's modifier adds or removes
-- | it, shift takes the run between the anchor and this row, and shift
-- | with the modifier adds that run to what is picked. The run is rows
-- | of the result, so it covers every row between the two whether or
-- | not the page has fetched them.
pickedBy :: Tracks -> Int -> Boolean -> Boolean -> Picks
pickedBy t row shift extend
  | row < 0 || row >= t.total = t.picked
  | shift && extend = Picks.addBetween (fromMaybe row t.anchor) row t.picked
  | shift = Picks.between (fromMaybe row t.anchor) row
  | extend = Picks.toggle row t.picked
  | otherwise = Picks.only row

pickedCount :: Tracks -> Int
pickedCount t = Picks.count t.picked

-- | Whether every row of the result is picked.
allPicked :: Tracks -> Boolean
allPicked t = Picks.isEverything t.total t.picked

-- | The tracks of one run of rows, when the page holds every one of
-- | them. A run longer than the list can hold is not looked for.
heldRun :: Tracks -> Picks.Run -> Maybe (Array Song)
heldRun t r =
  if r.to - r.from > keepPages * trackPage then Nothing
  else traverse (trackAt t) (Array.range r.from (r.to - 1))

-- | The picked tracks in the order the list shows them, when the page
-- | holds every one. Nothing when any picked row has not been fetched,
-- | which is when the player has to be asked for them by row.
pickedHeld :: Tracks -> Maybe (Array Song)
pickedHeld t = map Array.concat (traverse (heldRun t) (Picks.runs t.picked))

-- | One piece of what is picked, as it is sent to the player: tracks
-- | the page holds, by URI, or a run of rows for the player to work out
-- | from the same filter the list was made with.
data Part = Held (Array Song) | Rows Picks.Run

-- | A run this short is sent track by track when it is held. A longer
-- | one is one command for the player however long it is.
heldMost :: Int
heldMost = 64

-- | What is picked, in list order, as the fewest commands: a short run
-- | the page holds goes by URI, anything else by its rows.
pickedParts :: Tracks -> Array Part
pickedParts t = map part (Picks.runs t.picked)
  where
  part r = case heldRun t r of
    Just songs | r.to - r.from <= heldMost -> Held songs
    _ -> Rows r