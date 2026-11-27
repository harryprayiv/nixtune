-- | What the page remembers about how the library is laid out, kept in
-- | the browser between visits: which columns are shown, how wide each
-- | is, how the height is split between the columns and the track list,
-- | the lossless switch, and album mode.
-- |
-- | These are a way of looking, set once and expected to stay. They are
-- | per browser on purpose: the phone in a pocket and the monitor on a
-- | desk want different columns. Nothing is lost if the store is empty,
-- | blocked or holds something this page did not write; the page starts
-- | from its defaults.
module Layout
  ( save
  , restore
  , saveAlbumMode
  , loadAlbumMode
  , saveKiss
  , loadKiss
  ) where

import Prelude

import Browse (Browser, Widths, axisOrder, minShare, tagOf)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Effect (Effect)
import Effect.Exception (try)
import Types (Kiss, albumModeKey, kissDefault, kissFadeLeast, kissFadeMost, kissKey, layoutKey)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage as Storage

-- | `order` is absent from a layout stored before the columns could be
-- | reordered, and such a layout is still read.
type Saved =
  { order :: Maybe (Array String)
  , hidden :: Array String
  , widths :: Widths
  , split :: Number
  , lossless :: Boolean
  }

-- | Reading and writing both throw in a private window and when site
-- | data is blocked, and neither is worth a word on the page.
attempt :: forall a. Effect a -> Effect (Maybe a)
attempt act = do
  r <- try act
  pure case r of
    Right a -> Just a
    Left _ -> Nothing

save :: Browser -> Effect Unit
save br = void $ attempt do
  s <- window >>= localStorage
  let
    saved :: Saved
    saved = { order: Just (map tagOf br.order), hidden: map tagOf br.hidden, widths: br.widths, split: br.split, lossless: br.lossless }
  Storage.setItem layoutKey (stringify (encodeJson saved)) s

-- | The browser with the stored layout applied, or as it was given.
-- | Every number is checked on the way in: a weight of zero would hide a
-- | column with no way to get it back.
restore :: Browser -> Effect Browser
restore br = do
  got <- attempt do
    s <- window >>= localStorage
    Storage.getItem layoutKey s
  pure case join got >>= (hush <<< jsonParser) >>= (hush <<< decodeJson) of
    Just (saved :: Saved) ->
      br
        { order = orderFrom (fromMaybe [] saved.order)
        , hidden = Array.filter (\a -> Array.elem (tagOf a) saved.hidden) axisOrder
        , widths = sane saved.widths
        , split = clamp minShare (1.0 - minShare) saved.split
        , lossless = saved.lossless
        }
    Nothing -> br
  where
  -- The stored order, with anything it does not name put back at the
  -- end, so all three columns are always there exactly once.
  orderFrom names =
    let
      known = Array.nubEq (Array.mapMaybe (\n -> Array.find (\a -> tagOf a == n) axisOrder) names)
    in
      known <> Array.filter (\a -> not (Array.elem a known)) axisOrder
  sane :: Widths -> Widths
  sane w = { genre: weight w.genre, artist: weight w.artist, album: weight w.album }
  weight n = if n > 0.05 && n < 100.0 then n else 1.0

saveAlbumMode :: Boolean -> Effect Unit
saveAlbumMode on = void $ attempt do
  s <- window >>= localStorage
  Storage.setItem albumModeKey (if on then "1" else "0") s

loadAlbumMode :: Effect Boolean
loadAlbumMode = do
  got <- attempt do
    s <- window >>= localStorage
    Storage.getItem albumModeKey s
  pure (join got == Just "1")

-- | Kissaten mode's fade time, curve order and pivot, as three numbers.
-- | Anything else in the store, an older page's two numbers included,
-- | is ignored and the defaults stand.
saveKiss :: Kiss -> Effect Unit
saveKiss k = void $ attempt do
  s <- window >>= localStorage
  Storage.setItem kissKey (show k.fade <> " " <> show k.order <> " " <> show k.pivot) s

loadKiss :: Effect Kiss
loadKiss = do
  got <- attempt do
    s <- window >>= localStorage
    Storage.getItem kissKey s
  pure case map (Array.mapMaybe Int.fromString <<< split (Pattern " ")) (join got) of
    Just [ fade, order, pivot ] -> { fade: clamp kissFadeLeast kissFadeMost fade, order: clamp 1 5 order, pivot: clamp 0 100 pivot }
    _ -> kissDefault

