-- | An allowance that refills with time: so many goes, one back every
-- | so many minutes. Party mode's requests and boosts are each one
-- | (Party). It is this browser's own and is kept between visits.
-- |
-- | It is a courtesy the page keeps and not a control: a guest's
-- | browser reaches the same MPD as the host's, and a browser whose
-- | storage is cleared starts full again. That is the same trade as the
-- | votes against a track.
module Bucket
  ( Bucket
  , full
  , available
  , spend
  , waitMs
  , encode
  , decode
  , save
  , restore
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), split)
import Effect (Effect)
import Effect.Exception (try)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage as Storage

-- | How many goes were left at a moment, in milliseconds since 1970.
type Bucket = { left :: Number, at :: Number }

-- | Never used: as many goes as the limit allows, whatever it is.
full :: Bucket
full = { left: 1.0e9, at: 0.0 }

-- | The goes there are at a moment, under a limit and a refill time in
-- | minutes. A clock that has gone backwards gives nothing back.
available :: Int -> Int -> Number -> Bucket -> Number
available limit minutes now b =
  let
    back = if minutes <= 0 then 0.0 else max 0.0 (now - b.at) / (Int.toNumber minutes * 60000.0)
  in
    min (Int.toNumber limit) (b.left + back)

-- | Use one go, when there is one.
spend :: Int -> Int -> Number -> Bucket -> Maybe Bucket
spend limit minutes now b =
  let
    have = available limit minutes now b
  in
    if have >= 1.0 then Just { left: have - 1.0, at: now } else Nothing

-- | How long until there is a go, in milliseconds; 0 when there is one.
waitMs :: Int -> Int -> Number -> Bucket -> Number
waitMs limit minutes now b =
  let
    have = available limit minutes now b
  in
    if have >= 1.0 || limit <= 0 then 0.0 else (1.0 - have) * Int.toNumber minutes * 60000.0

encode :: Bucket -> String
encode b = show b.left <> " " <> show b.at

decode :: String -> Maybe Bucket
decode s = case split (Pattern " ") s of
  [ l, a ] -> do
    left <- Number.fromString l
    at <- Number.fromString a
    if Number.isFinite left && Number.isFinite at && left >= 0.0 then Just { left, at } else Nothing
  _ -> Nothing

save :: String -> Bucket -> Effect Unit
save key b = void $ try do
  s <- window >>= localStorage
  Storage.setItem key (encode b) s

restore :: String -> Effect Bucket
restore key = do
  r <- try do
    s <- window >>= localStorage
    Storage.getItem key s
  pure case r of
    Right got -> fromMaybe full (got >>= decode)
    Left _ -> full
