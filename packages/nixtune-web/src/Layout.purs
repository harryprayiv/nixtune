-- | What the page remembers about how the library is laid out, kept in
-- | the browser between visits: which columns are shown, how wide each
-- | is, how the height is split between the columns and the track list,
-- | and the lossless switch. Kissaten mode and its fade are not here:
-- | the deck on the player holds them, the same for every page.
-- |
-- | These are a way of looking, set once and expected to stay. They are
-- | per browser on purpose: the phone in a pocket and the monitor on a
-- | desk want different columns. Nothing is lost if the store is empty,
-- | blocked or holds something this page did not write; the page starts
-- | from its defaults.
module Layout
  ( save
  , restore
  , Table
  , saveProps
  , restoreProps
  , savePresets
  , restorePresets
  ) where

import Prelude

import Browse (Browser, Widths, axisOrder, minShare, tagOf)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Exception (try)
import Props (Sized)
import Caps (Preset)
import Types (layoutKey, presetsKey, propsKey)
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

-- | Which properties the track table shows, in their order, and the
-- | widths columns were dragged to (Props), kept under a key of their own
-- | so a layout saved before there were any still reads.
type Table = { shown :: Array String, widths :: Array Sized }

saveProps :: Table -> Effect Unit
saveProps table = void $ attempt do
  s <- window >>= localStorage
  Storage.setItem propsKey (stringify (encodeJson table)) s

-- | The stored table, or the one given when nothing is stored. A width
-- | that is not a sensible number of pixels is dropped.
restoreProps :: Table -> Effect Table
restoreProps fallback = do
  got <- attempt do
    s <- window >>= localStorage
    Storage.getItem propsKey s
  pure case join got >>= (hush <<< jsonParser) >>= (hush <<< decodeJson) of
    Just (t :: Table) -> t { widths = Array.filter (\w -> w.px >= 20.0 && w.px < 4000.0) t.widths }
    Nothing -> fallback
-- | The mixes saved from the Rooms view (Rooms), which are this
-- | browser's own. One that is declared in Nix is every browser's.
savePresets :: Array Preset -> Effect Unit
savePresets ps = void $ attempt do
  s <- window >>= localStorage
  Storage.setItem presetsKey (stringify (encodeJson ps)) s

-- | What the store holds, or none: a store that is empty, blocked or
-- | holds something this page did not write gives no presets.
restorePresets :: Effect (Array Preset)
restorePresets = do
  got <- attempt do
    s <- window >>= localStorage
    Storage.getItem presetsKey s
  pure (fromMaybe [] (join got >>= (hush <<< jsonParser) >>= (hush <<< decodeJson)))
