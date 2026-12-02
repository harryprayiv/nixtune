-- | What a smart playlist is made from: a rule the catalog can answer
-- | (packages/nixtune-catalog, Api.readQuery). This module is the rule
-- | as data: the request it becomes, the words that describe it, and
-- | the text it is kept as on the playlist it made.
module Rule
  ( Rule
  , blank
  , orders
  , body
  , most
  , said
  , encode
  , decode
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split, trim)

-- | A rule. The text fields are as typed.
-- |
-- |   who         artists, one or several between semicolons: a file is
-- |               in when its artist or its album artist is one of them
-- |   q           text that must be in the title, artist, album, genre
-- |               or date
-- |   from, to    the first and the last year
-- |   lossless    lossless files only
-- |   identified  only files that carry a MusicBrainz recording id
-- |   once        each recording once, from its earliest release
-- |   order       one of `orders`, by its key
-- |   desc        the order turned round
-- |   limit       the most tracks, as typed; empty is `most`
type Rule =
  { who :: String
  , q :: String
  , from :: String
  , to :: String
  , lossless :: Boolean
  , identified :: Boolean
  , once :: Boolean
  , order :: String
  , desc :: Boolean
  , limit :: String
  }

-- | The rule the builder opens on: the strict one. Only identified
-- | recordings, each once, oldest first.
blank :: Rule
blank =
  { who: ""
  , q: ""
  , from: ""
  , to: ""
  , lossless: false
  , identified: true
  , once: true
  , order: "date"
  , desc: false
  , limit: ""
  }

-- | The orders offered, by the catalog's name for each (Api.sortKeys).
orders :: Array { key :: String, label :: String }
orders =
  [ { key: "date", label: "Release date" }
  , { key: "title", label: "Title" }
  , { key: "album", label: "Album" }
  , { key: "artist", label: "Artist" }
  , { key: "time", label: "Length" }
  , { key: "added", label: "Date added" }
  , { key: "path", label: "Folder" }
  ]

-- | The most tracks a rule gives: the catalog's largest reply
-- | (api_max_page), which is also the most the page sends to the player
-- | at once (Types.albumFetchLimit).
most :: Int
most = 4000

-- | How many tracks this rule asks for.
wanted :: Rule -> Int
wanted r = clamp 1 most (fromMaybe most (Int.fromString (trim r.limit)))

-- | The request: a line a name and a value, as the catalog reads them.
-- | `want` caps the rule's own limit, for a preview.
body :: Rule -> Int -> String
body r want =
  joinWith "\n"
    ( map (line "who") (names r.who)
        <> text "q" r.q
        <> year "from" r.from
        <> year "to" r.to
        <> flag "lossless" r.lossless
        <> flag "identified" r.identified
        <> flag "once" r.once
        <> [ "sort\t" <> r.order ]
        <> flag "desc" r.desc
        <> [ "offset\t0", "limit\t" <> show (min want (wanted r)) ]
    )
  where
  line name v = name <> "\t" <> escaped v
  text name v = if trim v == "" then [] else [ line name (trim v) ]
  year name v = case Int.fromString (trim v) of
    Just y -> [ name <> "\t" <> show y ]
    Nothing -> []
  flag name on = if on then [ name <> "\t1" ] else []

-- | The artists of a rule, one a name.
names :: String -> Array String
names = Array.filter (_ /= "") <<< map trim <<< split (Pattern ";")

-- | A value as PostgreSQL's COPY text format has it, which is what the
-- | catalog reads a line as.
escaped :: String -> String
escaped =
  replaceAll (Pattern "\t") (Replacement "\\t")
    <<< replaceAll (Pattern "\n") (Replacement "\\n")
    <<< replaceAll (Pattern "\r") (Replacement "\\r")
    <<< replaceAll (Pattern "\\") (Replacement "\\\\")

-- | The rule in words, for the line under a playlist made from it.
said :: Rule -> String
said r =
  joinWith ", "
    ( Array.filter (_ /= "")
        [ case names r.who of
            [] -> "every artist"
            ns -> joinWith " or " ns
        , if trim r.q == "" then "" else "matching \"" <> trim r.q <> "\""
        , case trim r.from, trim r.to of
            "", "" -> ""
            a, "" -> "from " <> a
            "", b -> "up to " <> b
            a, b -> a <> " to " <> b
        , if r.lossless then "lossless only" else ""
        , if r.identified then "identified recordings only" else ""
        , if r.once then "each recording once" else ""
        , "by " <> fromMaybe r.order (map _.label (Array.find (\o -> o.key == r.order) orders)) <> (if r.desc then ", last first" else "")
        , if trim r.limit == "" then "" else "at most " <> show (wanted r)
        ]
    )

-- | The rule as the text kept on the playlist it made, and back. Text
-- | this page did not write reads as no rule.
encode :: Rule -> String
encode = stringify <<< encodeJson

decode :: String -> Maybe Rule
decode t = hush (jsonParser t) >>= (hush <<< decodeJson)
