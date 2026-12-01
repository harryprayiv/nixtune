-- | What the catalog knows about files: which recording each one is and
-- | which release it was cut from, by MusicBrainz id, and an id made
-- | from its sound.
-- |
-- | The catalog is nixtune-catalog on whichever machine keeps it
-- | (packages/nixtune-catalog). MPD does not hand these ids out in a
-- | listing, and the page does not need MPD to: the catalog read them
-- | from the files themselves. The page asks about files by the names
-- | MPD gives them, which are the catalog's own, because both read the
-- | same export from the same root.
-- |
-- | The page asks its own host, at the path capabilities.json names
-- | (catalogPath), and that host's nginx passes the question on with
-- | short timeouts (nix/module/ui.nix). So an answer always comes, and a
-- | catalog that is down is an error within seconds. Nothing here is
-- | needed to play music: with no catalog, or a silent one, album mode
-- | orders from tags alone, as it did before there was a catalog.
module Canon
  ( Answer(..)
  , Ids
  , Filed
  , ask
  , idsOf
  , parse
  , uncopy
  ) where

import Prelude

import Affjax.RequestBody as RequestBody
import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as AX
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split)
import Data.String as String
import Data.String.CodeUnits as CU
import Effect.Aff (Aff)

-- | One file, as the catalog has it. `audio` is the same for two files
-- | holding the same encoded sound, whatever their tags and names.
-- | `group` is the release group: the album, across every pressing of
-- | it. `release` is one pressing. `recording` is one performance.
type Ids =
  { audio :: String
  , group :: Maybe String
  , release :: Maybe String
  , recording :: Maybe String
  , disc :: Maybe Int
  , track :: Maybe Int
  }

type Filed = { file :: String, ids :: Ids }

data Answer
  -- This host names no catalog.
  = NoCatalog
  -- It names one, and it did not answer.
  | Silent
  -- The rows it has, sorted by file. A file it has not read has none.
  | Known (Array Filed)

-- | Ask about these files. Never fails: no answer is `Silent`.
ask :: Maybe String -> Array String -> Aff Answer
ask Nothing _ = pure NoCatalog
ask (Just path) files = do
  r <- AX.post ResponseFormat.string (path <> "/v1/tracks") (Just (RequestBody.string (joinWith "\n" files)))
  pure $ case r of
    Right res | res.status == StatusCode 200 -> Known (parse res.body)
    _ -> Silent

-- | The catalog's reply: a line a file, seven fields between tabs, in
-- | PostgreSQL's COPY text format. A line of any other shape is left
-- | out, so a catalog newer than this page costs nothing but its extra.
parse :: String -> Array Filed
parse body = Array.sortWith _.file (Array.mapMaybe row (split (Pattern "\n") body))
  where
  row line = case map uncopy (split (Pattern "\t") line) of
    [ Just file, Just audio, group, release, recording, disc, track ] ->
      Just
        { file
        , ids:
            { audio
            , group: filled group
            , release: filled release
            , recording: filled recording
            , disc: disc >>= Int.fromString
            , track: track >>= Int.fromString
            }
        }
    _ -> Nothing
  filled v = v >>= \s -> if s == "" then Nothing else Just s

-- | One COPY field: \N is no value, and a backslash escapes the
-- | character after it.
uncopy :: String -> Maybe String
uncopy "\\N" = Nothing
uncopy field
  | not (String.contains (Pattern "\\") field) = Just field
  | otherwise = Just (CU.fromCharArray (go (CU.toCharArray field)))
      where
      go cs = case Array.uncons cs of
        Nothing -> []
        Just { head: '\\', tail } -> case Array.uncons tail of
          Just { head: c, tail: rest } -> Array.cons (unescape c) (go rest)
          Nothing -> []
        Just { head, tail } -> Array.cons head (go tail)
      unescape = case _ of
        't' -> '\t'
        'n' -> '\n'
        'r' -> '\r'
        c -> c

-- | The row for one file, in rows sorted by file.
idsOf :: Array Filed -> String -> Maybe Ids
idsOf rows file = go 0 (Array.length rows - 1)
  where
  go lo hi
    | lo > hi = Nothing
    | otherwise =
        let
          mid = (lo + hi) / 2
        in
          case Array.index rows mid of
            Nothing -> Nothing
            Just r -> case compare file r.file of
              EQ -> Just r.ids
              LT -> go lo (mid - 1)
              GT -> go (mid + 1) hi
