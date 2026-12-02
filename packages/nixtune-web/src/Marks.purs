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
  ( refresh
  , huesReply
  , huesRefused
  , rulesReply
  , filesReply
  , hueOf
  , tone
  , marksOf
  , ruleOf
  , renamed
  , dropped
  , keepRule
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, minimum, sum)
import Data.Ord (abs)
import Data.Traversable (traverse)
import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), indexOf, stripPrefix)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..), fst, snd)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Halogen as H
import Mpd as Mpd
import Net (linkOf, modifyLink, send)
import Types (Conn(..), M, Req(..), Role(..), State, hueSticker, ruleSticker)
import Web.Socket.WebSocket as WS

-- | Ask for the colours, the rules and the files of the saved
-- | playlists. Called when the list of them has just been read.
refresh :: forall o m. MonadAff m => M o m Unit
refresh = do
  st <- H.get
  let
    names = map _.name st.saved
  send Cmd RHues ("sticker find playlist \"\" " <> hueSticker)
  send Cmd RRules ("sticker find playlist \"\" " <> ruleSticker)
  case linkOf Cmd st of
    Just k | k.ready && not (Array.null names) -> do
      liftEffect do
        WS.sendString k.socket "command_list_ok_begin"
        for_ names \n -> WS.sendString k.socket ("listplaylist " <> Mpd.quote n)
        WS.sendString k.socket "command_list_end"
      modifyLink Cmd \l -> l { asked = Array.snoc l.asked (RFiles names) }
    _ -> H.modify_ _ { members = [] }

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

-- | The colours. The host's page then gives one to every saved
-- | playlist that has none, which is how a playlist gets its colour
-- | whichever way it was made.
huesReply :: forall o m. MonadAff m => Array String -> M o m Unit
huesReply block = do
  let
    known = Array.mapMaybe (\(Tuple n v) -> map (Tuple n) (fromStringInt v)) (stickers block)
  st <- H.modify _ { hues = known, huesKnown = true }
  when (st.role == Host) do
    for_ (Array.filter (\p -> not (Array.any (\h -> fst h == p.name) known)) st.saved) \p -> do
      -- At random, but of a dozen tries the one furthest round the
      -- wheel from the colours already given, so two playlists are
      -- told apart at a glance for as long as there is room.
      tries <- liftEffect (traverse (\_ -> randomInt 0 359) (Array.range 1 12))
      taken <- H.gets (map snd <<< _.hues)
      let
        apart h = fromMaybe 360 (minimum (map (\t -> let d = abs (h - t) in min d (360 - d)) taken))
        hue = fromMaybe 0 (Array.last (Array.sortWith apart tries))
      H.modify_ \s -> s { hues = Array.snoc s.hues (Tuple p.name hue) }
      send Cmd RQuietly ("sticker set playlist " <> Mpd.quote p.name <> " " <> hueSticker <> " " <> show hue)
  where
  fromStringInt v = case toInt v of
    Just h | h >= 0 && h < 360 -> Just h
    _ -> Nothing
  toInt v =
    let
      ds = map (\c -> fromEnum c - 48) (toCharArray v)
    in
      if Array.null ds || Array.any (\d -> d < 0 || d > 9) ds || Array.length ds > 3 then Nothing
      else Just (foldl (\n d -> n * 10 + d) 0 ds)

-- | The player keeps no stickers on playlists.
huesRefused :: forall o m. M o m Unit
huesRefused = H.modify_ _ { hues = [], huesKnown = false }

rulesReply :: forall o m. Array String -> M o m Unit
rulesReply block = H.modify_ _ { rules = stickers block }

-- | The files of each playlist asked for, in the order asked. The
-- | reply of each ends in a list_OK line.
filesReply :: forall o m. Array String -> Array String -> M o m Unit
filesReply names block = H.modify_ _ { members = merged }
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

-- | A playlist was renamed: its colour and its rule go with it.
renamed :: forall o m. MonadAff m => String -> String -> M o m Unit
renamed old new = do
  st <- H.get
  when st.huesKnown do
    carry hueSticker (map (show <<< snd) (Array.find (\h -> fst h == old) st.hues))
    carry ruleSticker (ruleOf st old)
    H.modify_ \s -> s
      { hues = map (\(Tuple n h) -> Tuple (if n == old then new else n) h) s.hues
      , rules = map (\(Tuple n r) -> Tuple (if n == old then new else n) r) s.rules
      }
  where
  carry name value = for_ value \v -> do
    send Cmd RQuietly ("sticker set playlist " <> Mpd.quote new <> " " <> name <> " " <> Mpd.quote v)
    send Cmd RQuietly ("sticker delete playlist " <> Mpd.quote old <> " " <> name)

-- | A playlist was deleted: what it carried goes too.
dropped :: forall o m. MonadAff m => String -> M o m Unit
dropped name = do
  st <- H.get
  when st.huesKnown do
    send Cmd RQuietly ("sticker delete playlist " <> Mpd.quote name <> " " <> hueSticker)
    send Cmd RQuietly ("sticker delete playlist " <> Mpd.quote name <> " " <> ruleSticker)
  H.modify_ \s -> s { hues = Array.filter (\h -> fst h /= name) s.hues, rules = Array.filter (\r -> fst r /= name) s.rules }

-- | Keep a rule on the playlist it made.
keepRule :: forall o m. MonadAff m => String -> String -> M o m Unit
keepRule name rule = do
  send Cmd RQuietly ("sticker set playlist " <> Mpd.quote name <> " " <> ruleSticker <> " " <> Mpd.quote rule)
  H.modify_ \s -> s { rules = Array.snoc (Array.filter (\r -> fst r /= name) s.rules) (Tuple name rule) }
