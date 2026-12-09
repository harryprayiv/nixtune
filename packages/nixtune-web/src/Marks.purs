-- | What the saved playlists carry besides their tracks: a colour each,
-- | the rule of each that was made from one, and which files are in
-- | which, so a row of the queue can show the playlists its track is in.
-- |
-- | THE COLOUR. A playlist is given a colour at random when it is first
-- | seen without one, and keeps it: the hue is an MPD sticker on the
-- | playlist (`sticker set playlist NAME nixtune.color HUE`), so every
-- | page shows the same colour. MPD keeps stickers on playlists from
-- | 0.24. On a player that refuses them the colour is worked out from
-- | the name instead: the same on every page, but not random, and a
-- | rename changes it.
-- |
-- | THE FILES. `listplaylist` for every saved playlist, in one command
-- | list whose replies are told apart by MPD's list_OK lines. They are
-- | kept as one list in order of file, each with the playlists it is
-- | in, which a row looks itself up in by halving. A track added to a
-- | playlist makes MPD say the stored playlists changed, the page asks
-- | again, and the queue's rows show it.
module Marks
  ( stickers
  , hueIn
  , filesOf
  , hueOf
  , tone
  , marksOf
  , ruleOf
  ) where

import Prelude

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), indexOf, stripPrefix)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..), fst, snd)
import Types (State)

-- | `sticker find playlist`: a "playlist: NAME" line, then its
-- | "sticker: name=value".
stickers :: Array String -> Array (Tuple String String)
stickers block = (foldl step { name: Nothing, done: [] } block).done
  where
  step acc l = case stripPrefix (Pattern "playlist: ") l, stripPrefix (Pattern "sticker: ") l of
    Just n, _ -> acc { name = Just n }
    _, Just v -> case acc.name, indexOf (Pattern "=") v of
      Just n, Just i -> acc { done = Array.snoc acc.done (Tuple n (String.drop (i + 1) v)) }
      _, _ -> acc
    _, _ -> acc

-- | A hue as a sticker holds it: up to three digits, under 360.
hueIn :: String -> Maybe Int
hueIn v = case toInt of
  Just h | h >= 0 && h < 360 -> Just h
  _ -> Nothing
  where
  ds = map (\c -> fromEnum c - 48) (toCharArray v)
  toInt =
    if Array.null ds || Array.any (\d -> d < 0 || d > 9) ds || Array.length ds > 3 then Nothing
    else Just (foldl (\n d -> n * 10 + d) 0 ds)

-- | The files of each playlist asked for, in the order asked, as one
-- | list in order of file, each with the playlists it is in. The reply
-- | of each playlist ends in a list_OK line.
filesOf :: Array String -> Array String -> Array (Tuple String (Array String))
filesOf names block = merged
  where
  parts = (foldl step { now: [], done: [] } block).done
  step acc l
    | l == "list_OK" = { now: [], done: Array.snoc acc.done acc.now }
    | otherwise = case stripPrefix (Pattern "file: ") l of
        Just f -> acc { now = Array.snoc acc.now f }
        Nothing -> acc
  pairs = Array.sortWith fst (Array.concat (Array.zipWith (\n fs -> map (\f -> Tuple f n) (Array.nub fs)) names parts))
  merged = map (\g -> Tuple (fst (headOf g)) (map snd g)) (Array.groupBy (\a b -> fst a == fst b) pairs # map Array.fromFoldable)
  headOf g = fromMaybe (Tuple "" "") (Array.head g)

-- | A playlist's hue: its own, or one worked out from its name where
-- | the player keeps none.
hueOf :: State -> String -> Int
hueOf st name = case Array.find (\h -> fst h == name) st.hues of
  Just (Tuple _ h) -> h
  Nothing -> (sum (Array.mapWithIndex (\i c -> (i + 7) * fromEnum c) (toCharArray name)) * 37) `mod` 360

-- | A hue as a colour that reads on the page's dark and light faces.
tone :: Int -> String
tone h = "hsl(" <> show h <> " 70% 52%)"

-- | The playlists a file is in, found by halving the list.
marksOf :: State -> String -> Array String
marksOf st file = go 0 (Array.length st.members - 1)
  where
  go lo hi
    | lo > hi = []
    | otherwise =
        let
          mid = (lo + hi) / 2
        in
          case Array.index st.members mid of
            Nothing -> []
            Just (Tuple f names)
              | f == file -> names
              | f < file -> go (mid + 1) hi
              | otherwise -> go lo (mid - 1)

-- | The rule a playlist was made from, as the text kept on it.
ruleOf :: State -> String -> Maybe String
ruleOf st name = map snd (Array.find (\r -> fst r == name) st.rules)
