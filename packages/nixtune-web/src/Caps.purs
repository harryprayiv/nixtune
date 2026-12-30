-- | What this host was built with: capabilities.json, written by the Nix
-- | module (nix/module/ui.nix) at build time and served beside the page.
-- | The page shows a module only if it is listed here, so a renderer that
-- | is off in Nix has no tab, badge or button.
module Caps
  ( Caps
  , Station
  , Peer
  , Multiroom
  , Preset
  , Zone
  , fetch
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as AX
import Data.Argonaut.Decode (decodeJson, printJsonDecodeError)
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Maybe (Maybe)
import Effect.Aff (Aff)

type Station = { name :: String, url :: String }

type Peer = { name :: String, host :: String, port :: Int }

-- | A mix that can be recalled from the Rooms view: a level for each
-- | room it names, and any travel times it sets (the time `room`'s sound
-- | takes to reach the listening spot in `focus`, in ms). Declared in
-- | Nix (services.nixtune.multiroom.presets), or saved in a browser.
type Preset =
  { name :: String
  , levels :: Array { room :: String, level :: Int }
  , travel :: Array { focus :: String, room :: String, ms :: Int }
  }

-- | Rooms declared to play together (services.nixtune.multiroom.zones):
-- | the zone's name and title, the room that leads it, every room of it
-- | (the leader among them), and the name of the zone's own AirPlay
-- | receiver, or null for a zone declared without one. A room is in one
-- | zone at most.
type Zone =
  { name :: String
  , title :: String
  , leader :: String
  , rooms :: Array String
  , airplay :: Maybe String
  }

type Multiroom = { room :: String, peers :: Array Peer, presets :: Array Preset, zones :: Array Zone }

type Caps =
  { hostname :: String
  , hardware ::
      { profile :: String
      , output :: String
      , card :: Maybe String
      , mixer :: Maybe String
      }
  , modules :: Array String
  , library :: Boolean
  , stations :: Array Station
  , websocketPath :: String
  -- Null when MPD's own mixer takes volume changes; a path when the
  -- helper in nix/module/volume.nix does.
  , volumePath :: Maybe String
  -- Where cover images are served from, or null when the host serves
  -- none. See nix/module/ui.nix.
  , artPath :: Maybe String
  -- Where YouTube links are sent, or null when the host has no YouTube
  -- helper. See nix/module/youtube.nix.
  , youtubePath :: Maybe String
  -- The album artist those downloads are tagged with, which heads the
  -- artist column, or null without the helper.
  , youtubeArtist :: Maybe String
  -- The folder in the library those downloads land in, or null. The art
  -- cache holds one picture per file there, where everywhere else it
  -- holds one per folder (nix/module/art.nix).
  , youtubeDirectory :: Maybe String
  -- Where the page asks the catalog which recording and release a file
  -- is (Canon), or null when no machine keeps one for this library. A
  -- path on this host, proxied to that machine (nix/module/ui.nix).
  , catalogPath :: Maybe String
  -- Where the player serves the lyrics it keeps, one file a song at
  -- the song's own path with .json added, or null when it keeps none
  -- (nix/module/lyrics.nix).
  , lyricsPath :: Maybe String
  -- This room and every declared room, or null without multiroom. Each
  -- room's coordinator answers on a websocket at /room on its own page's
  -- port (nix/module/multiroom.nix).
  , multiroom :: Maybe Multiroom
  , maxVolume :: Int
  , publicUrl :: String
  , hostPath :: String
  -- Party mode: guests see the queue and can vote a track off it. The
  -- vote is a sticker on the track's URI, so it is shared by every
  -- browser without anything on the player keeping score.
  , party :: Boolean
  -- Whether a guest's add in party mode goes next, behind the requests
  -- already waiting, and not to the end of the queue (Party).
  , requestsNext :: Boolean
  -- A guest's allowance in party mode: how many requests and how many
  -- boosts, and the minutes until one comes back. A limit of 0 is no
  -- limit for requests, and no boosts at all.
  , requestLimit :: Int
  , requestRefill :: Int
  , boostLimit :: Int
  , boostRefill :: Int
  , vetoes :: Int
  }

fetch :: Aff (Either String Caps)
fetch = do
  r <- AX.get ResponseFormat.json "capabilities.json"
  pure $ case r of
    Right res -> lmap printJsonDecodeError (decodeJson res.body)
    Left e -> Left (AX.printError e)