-- | The Camelot wheel, as arithmetic. Nothing here draws anything
-- | (WheelView) or performs an effect.
-- |
-- | The wheel is twelve places, each with a minor key (A) and its
-- | relative major (B), set out so that one place round the wheel is a
-- | fifth: 8A is A minor, 9A is E minor, 8B is C major. The catalog
-- | writes a recording's key as its place (packages/nixtune-catalog,
-- | Sound), and the page chooses, shows and compares keys by place.
-- |
-- | Two keys mix when they share most of their notes, and on the wheel
-- | that is a matter of how far apart they sit (`blend`). The catalog's
-- | own likeness by key (Api, `alike`) is the same rule as `Same`,
-- | `Relative` and `Step` here, so what the page marks as mixing in the
-- | queue is what "Similar" finds.
module Wheel
  ( Key
  , parse
  , label
  , every
  , step
  , relative
  , name
  , hue
  , tone
  , Blend(..)
  , blend
  , blendWords
  , Shape
  , shapes
  , shapeOf
  , toggled
  , written
  , read
  , Point
  , place
  , starAt
  , wedge
  , ringOuter
  , ringMiddle
  , ringInner
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split, toUpper, trim)
import Data.String as String

-- | A place on the wheel, 1 to 12, and which of its two keys.
type Key = { n :: Int, minor :: Boolean }

-- | "8A", "11b": a place and A for minor or B for major.
parse :: String -> Maybe Key
parse raw = do
  let
    t = toUpper (trim raw)
    len = String.length t
  n <- Int.fromString (String.take (len - 1) t)
  minor <- case String.drop (len - 1) t of
    "A" -> Just true
    "B" -> Just false
    _ -> Nothing
  if n >= 1 && n <= 12 then Just { n, minor } else Nothing

label :: Key -> String
label k = show k.n <> (if k.minor then "A" else "B")

-- | All twenty four, minor before major at each place.
every :: Array Key
every = Array.concatMap (\n -> [ { n, minor: true }, { n, minor: false } ]) (Array.range 1 12)

-- | So many places round the wheel, in the same mode. One place is a
-- | fifth up; seven places is a semitone up.
step :: Int -> Key -> Key
step by k = k { n = ((k.n - 1 + by) `mod` 12 + 12) `mod` 12 + 1 }

-- | The key that shares this one's notes: A minor and C major.
relative :: Key -> Key
relative k = k { minor = not k.minor }

-- | The key by its musical name.
name :: Key -> String
name k = fromMaybe "" (Array.index (if k.minor then minors else majors) (k.n - 1))
  where
  minors = [ "A♭ minor", "E♭ minor", "B♭ minor", "F minor", "C minor", "G minor", "D minor", "A minor", "E minor", "B minor", "F♯ minor", "D♭ minor" ]
  majors = [ "B major", "F♯ major", "D♭ major", "A♭ major", "E♭ major", "B♭ major", "F major", "C major", "G major", "D major", "A major", "E major" ]

-- | A place's colour, as a hue in degrees: the wheel is a colour wheel,
-- | so two places that sit together look alike.
hue :: Key -> Int
hue k = ((k.n - 1) * 30 + 140) `mod` 360

-- | The colour a key is drawn in. The minor keys are the inner ring and
-- | are drawn deeper.
tone :: Key -> String
tone k =
  "hsl(" <> show (hue k) <> " " <> (if k.minor then "62% 46%" else "72% 58%") <> ")"

-- | How one key sits against another.
-- |
-- |   Same      the same key
-- |   Relative  the same place, the other mode: every note shared
-- |   Step      one place either way, the same mode: all notes but one
-- |   Diagonal  one place round and the other mode, the way the two
-- |             share a triad: A minor with F major, C major with E minor
-- |   Lift      two places on, or a semitone up, in the same mode: not a
-- |             blend but a change of key that raises the room
-- |   Apart     none of these
data Blend = Same | Relative | Step | Diagonal | Lift | Apart

derive instance eqBlend :: Eq Blend

-- | How the second key sits against the first.
blend :: Key -> Key -> Blend
blend a b
  | a == b = Same
  | a.n == b.n = Relative
  | a.minor == b.minor && (b == step 1 a || b == step (-1) a) = Step
  | a.minor && b == relative (step (-1) a) = Diagonal
  | not a.minor && b == relative (step 1 a) = Diagonal
  | a.minor == b.minor && (b == step 2 a || b == step 7 a) = Lift
  | otherwise = Apart

-- | A blend in words, for a title.
blendWords :: Blend -> String
blendWords = case _ of
  Same -> "the same key"
  Relative -> "its relative key, every note shared"
  Step -> "one place round the wheel, all notes but one shared"
  Diagonal -> "a diagonal move, which shares a chord"
  Lift -> "a lift: a change of key that raises the energy"
  Apart -> "a key that does not mix with it"

-- | A set of keys that go with one key, as a pattern on the wheel.
type Shape = { id :: String, label :: String, hint :: String, keys :: Key -> Array Key }

-- | The patterns offered. Each is the keys to choose around one key,
-- | that key first.
shapes :: Array Shape
shapes =
  [ { id: "blend"
    , label: "Blend"
    , hint: "The key, its relative, and one place either way: everything that mixes with it without a change of mood"
    , keys: \k -> [ k, step 1 k, relative k, step (-1) k ]
    }
  , { id: "relative"
    , label: "Relative"
    , hint: "The key and its relative: the same notes, minor and major"
    , keys: \k -> [ k, relative k ]
    }
  , { id: "fifths"
    , label: "Fifths"
    , hint: "The key and one place either way in the same mode: a set that can travel round the wheel"
    , keys: \k -> [ step (-1) k, k, step 1 k ]
    }
  , { id: "diagonal"
    , label: "Diagonal"
    , hint: "The key and the key of the other mode one place round that shares a chord with it"
    , keys: \k -> [ k, relative (step (if k.minor then (-1) else 1) k) ]
    }
  , { id: "lift"
    , label: "Lift"
    , hint: "The key, two places on, and a semitone up: where to go to raise the room"
    , keys: \k -> [ k, step 2 k, step 7 k ]
    }
  , { id: "mood"
    , label: "Mood"
    , hint: "The key and the same tonic in the other mode: A minor and A major"
    , keys: \k -> [ k, relative (step (if k.minor then 3 else (-3)) k) ]
    }
  ]

shapeOf :: String -> Maybe Shape
shapeOf id = Array.find (\s -> s.id == id) shapes

-- | A key added to a choice of keys, or taken out of it.
toggled :: Key -> Array Key -> Array Key
toggled k ks = if Array.elem k ks then Array.filter (_ /= k) ks else Array.snoc ks k

-- | A choice of keys as a rule keeps it: "8A; 9A".
written :: Array Key -> String
written = joinWith "; " <<< map label

-- | And read back, from that or from what was once typed: places
-- | between semicolons, commas or spaces.
read :: String -> Array Key
read =
  Array.nub
    <<< Array.mapMaybe parse
    <<< split (Pattern ";")
    <<< replaceAll (Pattern ",") (Replacement ";")
    <<< replaceAll (Pattern " ") (Replacement ";")

-- ---------------------------------------------------------------------
-- Where things are, on a wheel drawn in a square of side 2 around (0, 0)

type Point = { x :: Number, y :: Number }

-- | The three radii of the wheel: the rim, the line between the ring of
-- | major keys and the ring of minor keys, and the hole in the middle.
ringOuter :: Number
ringOuter = 1.0

ringMiddle :: Number
ringMiddle = 0.69

ringInner :: Number
ringInner = 0.38

-- | A point at a radius and an angle in degrees, clockwise from the top.
at :: Number -> Number -> Point
at r deg =
  let
    a = deg * Number.pi / 180.0
  in
    { x: r * Number.sin a, y: negate (r * Number.cos a) }

-- | The angle a place sits at: twelve at the top, like a clock.
angle :: Key -> Number
angle k = Int.toNumber (k.n `mod` 12) * 30.0

-- | The middle of a key's wedge.
place :: Key -> Point
place k = at (if k.minor then (ringInner + ringMiddle) / 2.0 else (ringMiddle + ringOuter) / 2.0) (angle k)

-- | Where a chosen key's star sits: at the outer edge of its wedge, clear
-- | of the key's name in the middle of it.
starAt :: Key -> Point
starAt k = at ((if k.minor then ringMiddle else ringOuter) - 0.06) (angle k)

-- | A key's wedge as an SVG path: thirty degrees of its ring.
wedge :: Key -> String
wedge k =
  let
    r0 = if k.minor then ringInner else ringMiddle
    r1 = if k.minor then ringMiddle else ringOuter
    a0 = angle k - 15.0
    a1 = angle k + 15.0
    p = at r1 a0
    q = at r1 a1
    r = at r0 a1
    s = at r0 a0
    num = fixed
  in
    "M" <> num p.x <> " " <> num p.y
      <> "A" <> num r1 <> " " <> num r1 <> " 0 0 1 " <> num q.x <> " " <> num q.y
      <> "L" <> num r.x <> " " <> num r.y
      <> "A" <> num r0 <> " " <> num r0 <> " 0 0 0 " <> num s.x <> " " <> num s.y
      <> "Z"

-- | A number to four places, which is all a path needs.
fixed :: Number -> String
fixed n = show (Number.round (n * 10000.0) / 10000.0)
