-- | What a smart playlist is made from: a rule the catalog can answer
-- | (packages/nixtune-catalog, Api.readQuery). This module is the rule
-- | as data: the request it becomes, the words that describe it, and
-- | the text it is kept as on the playlist it made.
module Rule
  ( Rule
  , blank
  , alike
  , orders
  , body
  , most
  , said
  , encode
  , decode
  ) where

import Prelude

import Data.Argonaut.Core (stringify, toBoolean, toObject, toString)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split, toUpper, trim)
import Foreign.Object as Object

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
-- |
-- | And from the catalog's analysis of each recording, which leaves out
-- | every recording it has not analysed:
-- |
-- |   bpmFrom, bpmTo   the slowest and the fastest tempo, beats a minute
-- |   keys        places on the Camelot wheel, one or several between
-- |               semicolons: 8A; 9A. Chosen on the wheel in the
-- |               builder (Wheel, WheelView), in the order pressed
-- |   like        one file. With it the rule finds what is like that
-- |               file's recording, in each way that is switched on:
-- |   byKey       in a key that mixes with its key
-- |   byTempo     within 6 percent of its tempo, or of half or twice it
-- |   byGenre     of its genre
-- |   byTimbre    with a timbre to compare with its timbre, which is
-- |               what the order "Closest in sound" goes by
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
  , bpmFrom :: String
  , bpmTo :: String
  , keys :: String
  , like :: String
  , byKey :: Boolean
  , byTempo :: Boolean
  , byGenre :: Boolean
  , byTimbre :: Boolean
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
  , bpmFrom: ""
  , bpmTo: ""
  , keys: ""
  , like: ""
  , byKey: false
  , byTempo: false
  , byGenre: false
  , byTimbre: false
  }

-- | The rule the builder opens on for "Similar" on a row: what mixes
-- | with that file, by key and by tempo, the closest in sound first.
-- | Not only identified recordings: a track that mixes is wanted
-- | whether or not it carries a recording id.
alike :: String -> Rule
alike file = blank { like = file, byKey = true, byTempo = true, identified = false, order = "near" }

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
  , { key: "bpm", label: "Tempo" }
  , { key: "key", label: "Key, round the wheel" }
  , { key: "near", label: "Closest in sound" }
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
        <> whole "from" r.from
        <> whole "to" r.to
        <> flag "lossless" r.lossless
        <> flag "identified" r.identified
        -- No file the catalog doubts is the recording its tags say: a
        -- concert tagged as the studio take is in no mix. A catalog
        -- from before it checked anything does not know the line and
        -- leaves nothing out.
        <> [ "sure\t1" ]
        <> flag "once" r.once
        <> whole "bpm_from" r.bpmFrom
        <> whole "bpm_to" r.bpmTo
        <> map (line "key") (places r.keys)
        <> ( if trim r.like == "" then []
             else
               [ line "like" r.like ]
                 <> by "key" r.byKey
                 <> by "tempo" r.byTempo
                 <> by "genre" r.byGenre
                 <> by "timbre" r.byTimbre
           )
        <> [ "sort\t" <> r.order ]
        <> flag "desc" r.desc
        -- Each row ends with its tempo and its key, which the builder
        -- shows beside the track and counts on the wheel.
        <> [ "sound\t1", "marks\t1" ]
        <> [ "offset\t0", "limit\t" <> show (min want (wanted r)) ]
    )
  where
  line name v = name <> "\t" <> escaped v
  text name v = if trim v == "" then [] else [ line name (trim v) ]
  whole name v = case Int.fromString (trim v) of
    Just y -> [ name <> "\t" <> show y ]
    Nothing -> []
  flag name on = if on then [ name <> "\t1" ] else []
  by name on = if on then [ "by\t" <> name ] else []

-- | The artists of a rule, one a name.
names :: String -> Array String
names = Array.filter (_ /= "") <<< map trim <<< split (Pattern ";")

-- | The places on the wheel of a rule, as typed between semicolons,
-- | commas or spaces: 8a is 8A.
places :: String -> Array String
places =
  Array.filter (_ /= "")
    <<< map (toUpper <<< trim)
    <<< split (Pattern ";")
    <<< replaceAll (Pattern ",") (Replacement ";")
    <<< replaceAll (Pattern " ") (Replacement ";")

-- | A value as PostgreSQL's COPY text format has it, which is what the
-- | catalog reads a line as.
escaped :: String -> String
escaped =
  replaceAll (Pattern "\t") (Replacement "\\t")
    <<< replaceAll (Pattern "\n") (Replacement "\\n")
    <<< replaceAll (Pattern "\r") (Replacement "\\r")
    <<< replaceAll (Pattern "\\") (Replacement "\\\\")

-- | A file's name without its folders.
leaf :: String -> String
leaf path = fromMaybe path (Array.last (split (Pattern "/") path))

-- | The rule in words, for the line under a playlist made from it.
said :: Rule -> String
said r =
  joinWith ", "
    ( Array.filter (_ /= "")
        [ if trim r.like == "" then ""
          else
            "like " <> leaf r.like
              <> case Array.filter (_ /= "") [ on r.byKey "key", on r.byTempo "tempo", on r.byGenre "genre", on r.byTimbre "timbre" ] of
                [] -> ""
                ways -> " in " <> joinWith " and " ways
        , case names r.who of
            [] -> if trim r.like == "" then "every artist" else ""
            ns -> joinWith " or " ns
        , if trim r.q == "" then "" else "matching \"" <> trim r.q <> "\""
        , span "" r.from r.to
        , span " bpm" r.bpmFrom r.bpmTo
        , case places r.keys of
            [] -> ""
            ks -> "in " <> joinWith " or " ks
        , if r.lossless then "lossless only" else ""
        , if r.identified then "identified recordings only" else ""
        , if r.once then "each recording once" else ""
        , "by " <> fromMaybe r.order (map _.label (Array.find (\o -> o.key == r.order) orders)) <> (if r.desc then ", last first" else "")
        , if trim r.limit == "" then "" else "at most " <> show (wanted r)
        ]
    )
  where
  on flag word = if flag then word else ""
  span unit a b = case trim a, trim b of
    "", "" -> ""
    x, "" -> "from " <> x <> unit
    "", y -> "up to " <> y <> unit
    x, y -> x <> " to " <> y <> unit

-- | The rule as the text kept on the playlist it made, and back. Text
-- | this page did not write reads as no rule. A rule kept before a
-- | field existed reads with that field as it is in `blank`, so a
-- | playlist made by an earlier page still has its rule.
encode :: Rule -> String
encode = stringify <<< encodeJson

decode :: String -> Maybe Rule
decode t = do
  fields <- hush (jsonParser t) >>= toObject
  let
    string name = Object.lookup name fields >>= toString
    switch name = Object.lookup name fields >>= toBoolean
    typed name = fromMaybe "" (string name)
    turned name fallback = fromMaybe fallback (switch name)
  -- Every rule this page ever kept names an order and these three
  -- switches.
  order <- string "order"
  lossless <- switch "lossless"
  identified <- switch "identified"
  once <- switch "once"
  pure
    { who: typed "who"
    , q: typed "q"
    , from: typed "from"
    , to: typed "to"
    , lossless
    , identified
    , once
    , order
    , desc: turned "desc" false
    , limit: typed "limit"
    , bpmFrom: typed "bpmFrom"
    , bpmTo: typed "bpmTo"
    , keys: typed "keys"
    , like: typed "like"
    , byKey: turned "byKey" false
    , byTempo: turned "byTempo" false
    , byGenre: turned "byGenre" false
    , byTimbre: turned "byTimbre" false
    }