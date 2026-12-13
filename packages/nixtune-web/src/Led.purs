-- | The player's display: text drawn as a row of LED cells, one cell to
-- | each character as it is read (a letter with its accents, an emoji
-- | with its modifiers, a flag), a single cell wide or, for the wide
-- | characters of Chinese, Japanese and Korean and for emoji, two.
-- |
-- | WHEN THE TRACK CHANGES the display changes with the crossfade, in the
-- | same time: each cell whose character changes flaps through a short
-- | run of other characters and lands on the new one, like a split-flap
-- | board, the cells going over one after another in reading order. A
-- | cell whose character is the same in both stays still. The run is
-- | drawn from the two texts themselves, so a Japanese title scrambles
-- | through kana and kanji and an English one through letters. The
-- | flapping is CSS (index.html, .reel): the page draws each cell's run
-- | once, and nothing is redrawn while it plays.
-- |
-- | SCRIPTS THAT CANNOT BE CUT INTO CELLS. Arabic and Hebrew run right to
-- | left and Arabic letters join; Indic, Thai, Khmer and similar scripts
-- | shape clusters that change width with their neighbours. Put in
-- | separate cells they would break apart or come out backwards. Text
-- | with anything outside the scripts known to sit in cells is drawn as
-- | one line in the same LED style, and changes by a wipe in its reading
-- | direction, over the same time.
-- |
-- | WRAPPED. The player bar's display is one line that fades out at its
-- | end. The record beside the queue has room to go down instead of
-- | across, so its lines are drawn wrapped (ledTextWrapped,
-- | ledMorphWrapped): the cells of each word are held together and the
-- | line breaks only at a space, onto as many lines as the text needs.
-- | A word longer than the whole line breaks between its own cells. In
-- | a change of track the words are those of the text it turns into.
-- |
-- | The cells are a reading of the text, so screen readers get the text
-- | itself (aria-label) and not the cells.
module Led
  ( ledText
  , ledMorph
  , ledTextWrapped
  , ledMorphWrapped
  , Cluster
  , clusters
  , cellText
  , isRtl
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Ui (classes, cls)

-- | One character as it is read, and whether it takes two cells.
type Cluster = { text :: String, wide :: Boolean }

-- | A code point and the code units it is written in.
type Point = { cp :: Int, units :: Array Char }

points :: String -> Array Point
points s = go 0 []
  where
  cs = toCharArray s
  n = Array.length cs
  at i = fromMaybe ' ' (Array.index cs i)
  go i acc
    | i >= n = acc
    | otherwise =
        let
          c = at i
          hi = toCharCode c
        in
          if hi >= 0xD800 && hi <= 0xDBFF && i + 1 < n then
            let
              d = at (i + 1)
              lo = toCharCode d
            in
              if lo >= 0xDC00 && lo <= 0xDFFF then go (i + 2) (Array.snoc acc { cp: 0x10000 + (hi - 0xD800) * 1024 + (lo - 0xDC00), units: [ c, d ] })
              else go (i + 1) (Array.snoc acc { cp: hi, units: [ c ] })
          else go (i + 1) (Array.snoc acc { cp: hi, units: [ c ] })

within :: Array { a :: Int, b :: Int } -> Int -> Boolean
within ranges x = Array.any (\r -> x >= r.a && x <= r.b) ranges

-- | Marks that belong to the character before them.
attaches :: Int -> Boolean
attaches = within
  [ { a: 0x0300, b: 0x036F }
  , { a: 0x1AB0, b: 0x1AFF }
  , { a: 0x1DC0, b: 0x1DFF }
  , { a: 0x20D0, b: 0x20FF }
  , { a: 0xFE20, b: 0xFE2F }
  , { a: 0xFE00, b: 0xFE0F }
  , { a: 0x3099, b: 0x309A }
  , { a: 0x1F3FB, b: 0x1F3FF }
  , { a: 0xE0020, b: 0xE007F }
  , { a: 0xE0100, b: 0xE01EF }
  ]

zwj :: Int
zwj = 0x200D

regional :: Int -> Boolean
regional = within [ { a: 0x1F1E6, b: 0x1F1FF } ]

-- | The scripts and symbols that sit one character to a cell: Latin,
-- | Greek, Cyrillic, Armenian, Georgian, punctuation and symbols, and the
-- | Chinese, Japanese and Korean blocks, and emoji.
simplePoint :: Int -> Boolean
simplePoint x =
  attaches x || x == zwj || regional x
    || (within
          [ { a: 0x0020, b: 0x02FF }
          , { a: 0x0370, b: 0x052F }
          , { a: 0x0530, b: 0x058F }
          , { a: 0x10A0, b: 0x10FF }
          , { a: 0x1E00, b: 0x1FFF }
          , { a: 0x2000, b: 0x200C }
          , { a: 0x2010, b: 0x2029 }
          , { a: 0x202F, b: 0x2065 }
          , { a: 0x2070, b: 0x2BFF }
          , { a: 0x2E80, b: 0x2FDF }
          , { a: 0x3000, b: 0x30FF }
          , { a: 0x3100, b: 0x33FF }
          , { a: 0x3400, b: 0x4DBF }
          , { a: 0x4E00, b: 0x9FFF }
          , { a: 0xA000, b: 0xA4CF }
          , { a: 0xAC00, b: 0xD7A3 }
          , { a: 0xF900, b: 0xFAFF }
          , { a: 0xFE30, b: 0xFE4F }
          , { a: 0xFF00, b: 0xFFEF }
          , { a: 0x1F000, b: 0x1FAFF }
          , { a: 0x20000, b: 0x3FFFF }
          ]
          x
      )

widePoint :: Int -> Boolean
widePoint = within
  [ { a: 0x1100, b: 0x115F }
  , { a: 0x2E80, b: 0x303E }
  , { a: 0x3040, b: 0x33FF }
  , { a: 0x3400, b: 0x4DBF }
  , { a: 0x4E00, b: 0x9FFF }
  , { a: 0xA000, b: 0xA4CF }
  , { a: 0xAC00, b: 0xD7A3 }
  , { a: 0xF900, b: 0xFAFF }
  , { a: 0xFE30, b: 0xFE4F }
  , { a: 0xFF00, b: 0xFF60 }
  , { a: 0xFFE0, b: 0xFFE6 }
  , { a: 0x1F300, b: 0x1F64F }
  , { a: 0x1F900, b: 0x1F9FF }
  , { a: 0x1FA70, b: 0x1FAFF }
  , { a: 0x20000, b: 0x3FFFD }
  ]

-- | Whether text runs right to left: it has any Hebrew, Arabic, Syriac,
-- | Thaana or N'Ko in it.
isRtl :: String -> Boolean
isRtl s = Array.any (\p -> rtlPoint p.cp) (points s)
  where
  rtlPoint = within
    [ { a: 0x0590, b: 0x08FF }
    , { a: 0xFB1D, b: 0xFDFF }
    , { a: 0xFE70, b: 0xFEFF }
    , { a: 0x10800, b: 0x10FFF }
    , { a: 0x1E800, b: 0x1EFFF }
    ]

-- | The text as characters for cells, or Nothing when it has anything
-- | that cannot sit in a cell.
clusters :: String -> Maybe (Array Cluster)
clusters s =
  let
    ps = points s
  in
    if Array.all (\p -> simplePoint p.cp) ps then Just (group ps) else Nothing

group :: Array Point -> Array Cluster
group ps = map finish (Array.foldl step [] (Array.mapWithIndex { i: _, p: _ } ps))
  where
  prev i = Array.index ps (i - 1)
  joins i p =
    attaches p.cp || p.cp == zwj
      || (case prev i of
            Just q -> q.cp == zwj || (regional p.cp && regional q.cp && oddRun i)
            Nothing -> false
         )
  -- A regional indicator joins the one before it when it is the second
  -- of a pair.
  oddRun i = (Array.length (Array.takeWhile (\q -> regional q.cp) (Array.reverse (Array.take i ps)))) `mod` 2 == 1
  step acc { i, p } = case Array.unsnoc acc of
    Just { init, last } | i > 0 && joins i p -> Array.snoc init (last <> [ p ])
    _ -> Array.snoc acc [ p ]
  finish run =
    { text: fromCharArray (Array.concatMap _.units run)
    , wide: Array.any (\q -> widePoint q.cp || q.cp == 0xFE0F || regional q.cp) run
    }

-- | A cluster's text, with a space for none.
cellText :: Maybe Cluster -> Cluster
cellText = fromMaybe { text: " ", wide: false }

blank :: forall w i. HH.IProp w i
blank = HP.attr (HH.AttrName "aria-hidden") "true"

cell :: forall w i. Cluster -> HH.HTML w i
cell c = HH.span [ classes ([ "c" ] <> (if c.wide then [ "w" ] else [])), blank ] [ HH.text c.text ]

-- | Text as it stands, in cells where it can be.
ledText :: forall w i. String -> HH.HTML w i
ledText = textWith false

-- | The same, wrapped between words.
ledTextWrapped :: forall w i. String -> HH.HTML w i
ledTextWrapped = textWith true

textWith :: forall w i. Boolean -> String -> HH.HTML w i
textWith wrap s = case clusters s of
  Just cs -> HH.span [ classes (kinds wrap [ "led" ]), label s ] (laid wrap cs (map cell cs))
  Nothing -> HH.span [ classes (kinds wrap [ "led", "plain" ]), HP.attr (HH.AttrName "dir") "auto" ] [ HH.text s ]

kinds :: Boolean -> Array String -> Array String
kinds wrap names = names <> (if wrap then [ "wrap" ] else [])

-- | The cells as they are laid out: in one row, or wrapped, each word's
-- | cells held together with the space after it in a `word`, and a place
-- | to break after each word. The space goes with the word before it, so
-- | a line never starts with one. `guide` is the characters that decide
-- | where the words are, one for each cell.
laid :: forall w i. Boolean -> Array Cluster -> Array (HH.HTML w i) -> Array (HH.HTML w i)
laid wrap guide cells
  | not wrap = cells
  | otherwise =
      let
        step acc { c, node } =
          if c.text == " " then acc { out = acc.out <> flush (Array.snoc acc.word node) <> [ HH.wbr [] ], word = [] }
          else acc { word = Array.snoc acc.word node }
        flush ws = if Array.null ws then [] else [ HH.span [ cls "word" ] ws ]
        done = Array.foldl step { out: [], word: [] } (Array.zipWith { c: _, node: _ } guide cells)
      in
        done.out <> flush done.word

label :: forall w i. String -> HH.IProp w i
label = HP.attr (HH.AttrName "aria-label")

-- | One text turning into another over ms milliseconds. The seed makes
-- | the scramble the same every time the page draws this change, so a
-- | redraw in the middle of it does not change a cell's run.
ledMorph :: forall w i. { from :: String, to :: String, ms :: Int, seed :: Int } -> HH.HTML w i
ledMorph = morphWith false

-- | The same, wrapped between the words of the text it turns into.
ledMorphWrapped :: forall w i. { from :: String, to :: String, ms :: Int, seed :: Int } -> HH.HTML w i
ledMorphWrapped = morphWith true

morphWith :: forall w i. Boolean -> { from :: String, to :: String, ms :: Int, seed :: Int } -> HH.HTML w i
morphWith wrap m = case clusters m.from, clusters m.to of
  Just a, Just b -> flaps wrap m a b
  _, _ -> wipe wrap m

-- | The split-flap change.
flaps :: forall w i. Boolean -> { from :: String, to :: String, ms :: Int, seed :: Int } -> Array Cluster -> Array Cluster -> HH.HTML w i
flaps wrap m a b =
  HH.span [ classes (kinds wrap [ "led" ]), label m.to ] (laid wrap (map (\i -> cellText (Array.index b i)) indices) (map one indices))
  where
  indices = Array.range 0 (n - 1)
  n = max (Array.length a) (Array.length b)
  d = toNumber m.ms
  flip' = d * 0.42
  steps = clamp 3 16 (round (flip' / 75.0))
  pool w = Array.nub (map _.text (Array.filter (\c -> c.wide == w && c.text /= " ") (a <> b))) <> spare w
  spare w =
    if w then map (\c -> fromCharArray [ c ]) (toCharArray "＃＊＋＝＠％＆？")
    else map (\c -> fromCharArray [ c ]) (toCharArray "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
  one i =
    let
      o = cellText (Array.index a i)
      nw = cellText (Array.index b i)
      wide = o.wide || nw.wide
      glyphs = pool wide
      count = max 1 (Array.length glyphs)
      run = map (\k -> fromMaybe " " (Array.index glyphs (pick (m.seed + i * 7919 + k * 104729) count))) (Array.range 1 steps)
      delay = d * (0.05 + 0.5 * toNumber i / toNumber (max 1 (n - 1)))
      style =
        "--n:" <> show (steps + 1)
          <> ";--d:"
          <> show (round delay)
          <> "ms;--t:"
          <> show (round flip')
          <> "ms"
    in
      if o.text == nw.text then cell nw
      else
        HH.span [ classes ([ "c", "flip" ] <> (if wide then [ "w" ] else [])), blank ]
          [ HH.span [ cls "reel", HP.style style ] (map (\t -> HH.span_ [ HH.text t ]) ([ o.text ] <> run <> [ nw.text ])) ]

-- | A number from 0 to count - 1 for a seed: a step of a linear
-- | congruential generator, which is plenty to scramble a display.
pick :: Int -> Int -> Int
pick seed count =
  let
    x = (seed * 1103515245 + 12345) `mod` 2147483647
    y = if x < 0 then negate x else x
  in
    (y / 65536) `mod` count

-- | The wipe, for text that cannot sit in cells.
wipe :: forall w i. Boolean -> { from :: String, to :: String, ms :: Int, seed :: Int } -> HH.HTML w i
wipe wrap m =
  HH.span
    [ classes (kinds wrap ([ "led", "plain", "wipe" ] <> (if isRtl m.to then [ "rtl" ] else [])))
    , HP.style ("--t:" <> show m.ms <> "ms")
    , label m.to
    ]
    [ HH.span [ cls "going", blank, HP.attr (HH.AttrName "dir") "auto" ] [ HH.text m.from ]
    , HH.span [ cls "coming", blank, HP.attr (HH.AttrName "dir") "auto" ] [ HH.text m.to ]
    ]