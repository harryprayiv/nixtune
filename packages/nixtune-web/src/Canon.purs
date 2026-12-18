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
-- |
-- | The catalog also judges whether each file is the recording its tags
-- | say (`doubted`). Album order leaves out the files it doubts, and a
-- | smart playlist asks for none of them (Rule.body, `sure`). And it
-- | knows which files a later edition added to an album (`extras`),
-- | which album order leaves out too.
-- |
-- | The Library's track list is the catalog's too (`query`): one row
-- | for each sound, in whatever order a heading asks for, with more
-- | about each file than MPD's listing carries (`Fact`). With no
-- | catalog, or a silent one, the list is MPD's own (Browsing.loadTracks).
module Canon
  ( Answer(..)
  , Ids
  , Filed
  , ask
  , doubted
  , extras
  , unplaced
  , Likeness(..)
  , Alike
  , alike
  , parseAlike
  , likenessOf
  , betterOf
  , Doubts
  , noDoubts
  , doubts
  , parseDoubts
  , parseDoubted
  , isDoubted
  , idsOf
  , parse
  , uncopy
  , Fact
  , Sort
  , Wanted
  , Page
  , query
  , queryRaw
  , queryBody
  , parseQuery
  , about
  ) where

import Prelude

import Affjax.RequestBody as RequestBody
import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as AX
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split)
import Data.String as String
import Data.String.CodeUnits as CU
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, forkAff, joinFiber, killFiber)
import Effect.Exception (error)
import Mpd (Song)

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
  -- Then the files of those asked about that it doubts are the
  -- recordings their tags say (`doubted`), sorted. Then the files that
  -- are not on their album as it first came out (`extras`), sorted.
  -- Then the files the catalog cannot say that of either way
  -- (`unplaced`), sorted: `extras` is silent about a file whose album
  -- it knows nothing of, and silence there once read as "all of these
  -- are on the album".
  -- Then what the catalog makes of each two of the files that are
  -- copies of one recording (`alike`): whether one can stand in for
  -- the other in the middle of an album.
  | Known (Array Filed) Doubts (Array String) (Array String) (Array Alike)

-- | How long the page waits for the catalog, in milliseconds. The
-- | host's nginx gives up on the catalog sooner than this
-- | (nix/module/ui.nix) and says so, which is the usual way a slow
-- | answer ends. This is for the request that gets no answer of any
-- | kind: a phone that changed networks with the request out, a proxy
-- | that went away. Without it such a request never ended, and the
-- | track list page that was waiting for it was waited for, for ever.
patienceMs :: Number
patienceMs = 12000.0

-- | A POST of text to the catalog, answered as text, that always ends:
-- | the request runs on a fiber of its own, and a second fiber ends it
-- | when patienceMs has passed, which also abandons the request in the
-- | browser. Ending a request that has already answered does nothing.
post :: String -> String -> Aff (Maybe String)
post url body = do
  asking <- forkAff (AX.post ResponseFormat.string url (Just (RequestBody.string body)))
  _ <- forkAff (delay (Milliseconds patienceMs) *> killFiber (error "the catalog did not answer in time") asking)
  r <- attempt (joinFiber asking)
  pure $ case r of
    Right (Right res) | res.status == StatusCode 200 -> Just res.body
    _ -> Nothing

-- | Ask about these files. Never fails: no answer is `Silent`.
-- |
-- | Five questions: which release each file is from, which of the
-- | files the catalog doubts, which are not on their album as it first
-- | came out, which it cannot say that of, and which are copies of one
-- | another. The others are asked
-- | only when the first was answered, and in that order: the third
-- | makes the catalog ask MusicBrainz about an album it has not asked
-- | about and waits a few seconds for it, so the fourth is asked after.
ask :: Maybe String -> Array String -> Aff Answer
ask Nothing _ = pure NoCatalog
ask (Just path) files = do
  r <- post (path <> "/v1/tracks") (joinWith "\n" files)
  case r of
    Just body -> Known (parse body) <$> doubts path files <*> extras path files <*> unplaced path files <*> alike path files
    Nothing -> pure Silent

-- | Which of these files are not on their album as it first came out:
-- | the session takes and demos on the later discs of a box, the bonus
-- | tracks a reissue puts after the record. They carry the album's name
-- | and its release group, because MusicBrainz keeps every edition of a
-- | record under one. The catalog has asked how many tracks the album
-- | had when it was first released and where each file falls in its own
-- | edition (nixtune-catalog, Api, /v1/extras). Sorted. None when the
-- | catalog does not answer or has no such question. Read as `doubted`
-- | is: a path a line.
extras :: String -> Array String -> Aff (Array String)
extras path files = map (maybe [] parseDoubted) (post (path <> "/v1/extras") (joinWith "\n" files))

-- | What the catalog makes of two files that are one recording.
-- |
-- |   SameMaster   their fingerprints are of one performance, they run
-- |                the same length to within a second and are as loud
-- |                as each other to within one LU: one may be played
-- |                where the other would have been and nobody hears
-- |                the change
-- |   OtherMaster  one performance, and the length or the loudness
-- |                differs: a remaster beside the first pressing
-- |   Unmeasured   one performance of one length, and the loudness of
-- |                one of them has not been measured yet
data Likeness = SameMaster | OtherMaster | Unmeasured

derive instance eqLikeness :: Eq Likeness

-- | `better` is the one of the two the catalog calls the better copy,
-- | where they are two masters and their figures separate them: the
-- | one that stands further over its noise, or whose loudness ranges
-- | further, or that does not clip (nixtune-catalog, Api.pairsWhere).
type Alike = { a :: String, b :: String, how :: Likeness, better :: Maybe String }

-- | Which of these files are copies of one another, and how alike
-- | (nixtune-catalog, Api, /v1/alike). None when the catalog does not
-- | answer or is from before it had the question, and then no file
-- | stands in for another.
alike :: String -> Array String -> Aff (Array Alike)
alike path files = map (maybe [] parseAlike) (post (path <> "/v1/alike") (joinWith "\n" files))

-- | The reply: a line a pair, two paths, a word, and the better of the
-- | two or nothing. A better that is neither of the two is nothing.
parseAlike :: String -> Array Alike
parseAlike body = Array.mapMaybe row (split (Pattern "\n") body)
  where
  row line = case map uncopy (split (Pattern "\t") line) of
    [ Just a, Just b, Just word ] -> map { a, b, how: _, better: Nothing } (how word)
    [ Just a, Just b, Just word, better ] -> map { a, b, how: _, better: better >>= \f -> if f == a || f == b then Just f else Nothing } (how word)
    _ -> Nothing
  how = case _ of
    "same" -> Just SameMaster
    "differs" -> Just OtherMaster
    "unmeasured" -> Just Unmeasured
    _ -> Nothing

-- | What the catalog said of two files, in either order.
likenessOf :: Array Alike -> String -> String -> Maybe Likeness
likenessOf pairs x y = map _.how (Array.find (\p -> (p.a == x && p.b == y) || (p.a == y && p.b == x)) pairs)

-- | Which of two files the catalog calls the better copy, in either
-- | order. Nothing where it has not said, or calls neither.
betterOf :: Array Alike -> String -> String -> Maybe String
betterOf pairs x y = Array.find (\p -> (p.a == x && p.b == y) || (p.a == y && p.b == x)) pairs >>= _.better

-- | Which of these files the catalog cannot place: it does not know
-- | how their album first came out, or their tags do not say which
-- | album or which track they are (nixtune-catalog, Api,
-- | /v1/unplaced). Sorted. None when the catalog does not answer or is
-- | from before it had the question.
unplaced :: String -> Array String -> Aff (Array String)
unplaced path files = map (maybe [] parseDoubted) (post (path <> "/v1/unplaced") (joinWith "\n" files))

-- | Which of these files the catalog doubts are the recordings their
-- | tags say: a concert tagged as the studio take, a file cut short
-- | (nixtune-catalog, Verdict, the verdict `suspect`). Sorted. None
-- | when the catalog does not answer, which is also what a catalog from
-- | before it checked anything does: it has no such question.
doubted :: String -> Array String -> Aff (Array String)
doubted path files = map (maybe [] parseDoubted) (post (path <> "/v1/suspect") (joinWith "\n" files))

-- | The files the catalog doubts, by what it has against them. Both
-- | sorted.
-- |
-- |   misheard    the file's sound is against its tags: its
-- |               fingerprint is known as another recording, or it
-- |               sounds unlike the other files tagged as its
-- |               recording. A concert filed as the studio take is
-- |               this.
-- |   lengthOnly  the file only runs longer or shorter than
-- |               MusicBrainz says the recording does. Often the same
-- |               recording cut differently: a pause or applause on
-- |               the end, movements divided otherwise.
type Doubts = { misheard :: Array String, lengthOnly :: Array String }

noDoubts :: Doubts
noDoubts = { misheard: [], lengthOnly: [] }

-- | Which of these files the catalog doubts, and on what ground
-- | (nixtune-catalog, Api, /v1/doubts). None when the catalog does not
-- | answer or is from before it had the question.
doubts :: String -> Array String -> Aff Doubts
doubts path files = map (maybe noDoubts parseDoubts) (post (path <> "/v1/doubts") (joinWith "\n" files))

-- | The reply: a line a file, its path and `sound` or `length`. A line
-- | with another word, or none, is left out.
parseDoubts :: String -> Doubts
parseDoubts body = { misheard: of' "sound", lengthOnly: of' "length" }
  where
  rows = Array.mapMaybe row (split (Pattern "\n") body)
  row line = case map uncopy (split (Pattern "\t") line) of
    [ Just file, Just word ] -> Just { file, word }
    _ -> Nothing
  of' word = Array.sort (map _.file (Array.filter (\r -> r.word == word) rows))

-- | The reply: a line a file, the path alone, in COPY's text format.
parseDoubted :: String -> Array String
parseDoubted body = Array.sort (Array.mapMaybe row (split (Pattern "\n") body))
  where
  row line = case map uncopy (split (Pattern "\t") line) of
    [ Just file ] | file /= "" -> Just file
    _ -> Nothing

-- | Whether a file is among the sorted files the catalog doubts.
isDoubted :: Array String -> String -> Boolean
isDoubted files file = go 0 (Array.length files - 1)
  where
  go lo hi
    | lo > hi = false
    | otherwise =
        let
          mid = (lo + hi) / 2
        in
          case Array.index files mid of
            Nothing -> false
            Just f -> case compare file f of
              EQ -> true
              LT -> go lo (mid - 1)
              GT -> go (mid + 1) hi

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

-- ---------------------------------------------------------------------
-- The track list, asked of the catalog

-- | What the catalog knows of a track beyond what a Song carries. One
-- | for each row of the track list while the list is the catalog's.
-- |
-- |   identified  whether the file has a MusicBrainz recording id
-- |   copies      how many files hold this sound among those the filter
-- |               passed; the row is the best of them and the rest are
-- |               not shown
-- |   added       when the catalog first saw the file, in unix seconds
type Fact =
  { albumArtist :: Maybe String
  , genre :: Maybe String
  , composer :: Maybe String
  , codec :: Maybe String
  , rate :: Maybe Int
  , bits :: Maybe Int
  , bitrate :: Maybe Int
  , size :: Maybe Number
  , added :: Maybe Int
  , identified :: Boolean
  , copies :: Int
  -- What the catalog's analysis found in the recording, when it has
  -- analysed it: beats a minute, and the key as its place on the
  -- Camelot wheel (8A, 11B).
  , bpm :: Maybe Number
  , key :: Maybe String
  -- The catalog's marks on the file (`marks`), where it has any.
  -- `doubted`: a witness disagrees that the file is the recording its
  -- tags say (the verdict `suspect`). `extra`: true when a later
  -- edition added the track to its album, false when it is on the
  -- album as first released, nothing when the catalog cannot say.
  -- `firstYear`: the year the album first came out.
  , doubted :: Boolean
  , extra :: Maybe Boolean
  , firstYear :: Maybe Int
  }

-- | An order: one of the names the catalog sorts by (a Prop's `sort`), and
-- | whether it is turned round.
type Sort = { key :: String, desc :: Boolean }

-- | What the list is of and which part of it is asked for: the values
-- | chosen in each column, the search, the lossless switch, the order,
-- | and a window of rows.
type Wanted =
  { genre :: Array String
  , artist :: Array String
  , album :: Array String
  , q :: Maybe String
  , lossless :: Boolean
  , sort :: Maybe Sort
  , from :: Int
  , want :: Int
  }

-- | A window of the result, and how many rows the whole result has.
type Page = { total :: Int, songs :: Array Song, facts :: Array Fact }

-- | The body of a query: a name, a tab and a value on each line, the
-- | value in COPY's text format (packages/nixtune-catalog, Api).
queryBody :: Wanted -> String
queryBody w =
  joinWith "\n"
    ( map (line "genre") w.genre
        <> map (line "artist") w.artist
        <> map (line "album") w.album
        <> Array.fromFoldable (map (line "q") w.q)
        <> (if w.lossless then [ "lossless\t1" ] else [])
        <> case w.sort of
          Just s -> [ "sort\t" <> s.key ] <> (if s.desc then [ "desc\t1" ] else [])
          Nothing -> []
        -- Asks for the tempo and the key at the end of each row. A
        -- catalog older than the analysis does not know the line and
        -- leaves them off, which `parseQuery` reads as not analysed.
        <> [ "sound\t1" ]
        -- And for the catalog's marks on each file, after those. A
        -- catalog older than the marks leaves them off too.
        <> [ "marks\t1" ]
        <> [ "offset\t" <> show w.from, "limit\t" <> show w.want ]
    )
  where
  line name v = name <> "\t" <> copied v

-- | One window of the track list. Nothing when the catalog did not
-- | answer.
query :: String -> Wanted -> Aff (Maybe Page)
query path w = queryRaw path (queryBody w)

-- | The same request with a body written elsewhere: a smart playlist's
-- | rule asks for things the track list never does (Rule.body).
queryRaw :: String -> String -> Aff (Maybe Page)
queryRaw path body = map (map parseQuery) (post (path <> "/v1/query") body)

-- | What the catalog knows of these files, each one a row of its own
-- | with no choosing between copies (the catalog's `file` and `every`):
-- | the tracks of a queue. Nothing when the catalog did not answer.
about :: String -> Array String -> Aff (Maybe (Array { file :: String, fact :: Fact }))
about path files =
  map (map \page -> Array.zipWith (\s f -> { file: s.file, fact: f }) page.songs page.facts)
    (queryRaw path (joinWith "\n" (map (\f -> "file\t" <> copied f) files <> [ "every\t1", "sound\t1", "marks\t1", "offset\t0", "limit\t" <> show (Array.length files) ])))

-- | A value as COPY's text format has it, which is what the catalog
-- | reads a line of a request as.
copied :: String -> String
copied =
  replaceAll (Pattern "\\") (Replacement "\\\\")
    >>> replaceAll (Pattern "\t") (Replacement "\\t")
    >>> replaceAll (Pattern "\n") (Replacement "\\n")
    >>> replaceAll (Pattern "\r") (Replacement "\\r")

-- | The reply: a line a row, twenty three fields between tabs, in the
-- | catalog's order, which is kept. The twenty third field of every row
-- | is the size of the whole result. A request that asked for them
-- | (`sound`) has two more after it, the tempo and the key, and one
-- | that asked for the catalog's marks (`marks`) three more after
-- | those: the verdict, `album` or `extra`, and the year the album
-- | first came out. So a row has 23 fields, or 25, 26 or 28. A line of
-- | another shape is left out.
parseQuery :: String -> Page
parseQuery body =
  { total: fromMaybe 0 (Array.head rows >>= _.total)
  , songs: map _.song rows
  , facts: map _.fact rows
  }
  where
  rows = Array.mapMaybe row (split (Pattern "\n") body)
  int v = v >>= Int.fromString
  row line =
    let
      fields = map uncopy (split (Pattern "\t") line)
    in
      shaped (Array.take 23 fields) (Array.drop 23 fields)
  shaped fields more = case fields of
    [ Just file, _, title, artist, albumArtist, album, date, originalDate, genre, disc, track, ms, codec, rate, bits, _, bitrate, size, added, identified, composer, copies, total ] | Array.elem (Array.length more) [ 0, 2, 3, 5 ] ->
      let
        -- Two fields of sound when there are two or five, and three
        -- of marks when there are three or five.
        heard = if Array.length more == 2 || Array.length more == 5 then Array.take 2 more else []
        marked = if Array.length more == 3 || Array.length more == 5 then Array.drop (Array.length more - 3) more else []
      in
      Just
        { total: int total
        , song:
            { file
            , title
            , artist
            , album
            , name: Nothing
            , pos: Nothing
            , id: Nothing
            , duration: fromMaybe 0.0 (map (\n -> Int.toNumber n / 1000.0) (int ms))
            , albumArtist
            , track: int track
            , disc: int disc
            , date
            , originalDate
            , genre
            -- As MPD writes a format: rate, depth, channels. A lossy
            -- file has no depth, which MPD writes as f.
            , format: map (\r -> r <> ":" <> fromMaybe "f" bits <> ":2") rate
            }
        , fact:
            { albumArtist
            , genre
            , composer
            , codec
            , rate: int rate
            , bits: int bits
            , bitrate: int bitrate
            , size: size >>= Number.fromString
            , added: int added
            , identified: identified == Just "1"
            , copies: fromMaybe 1 (int copies)
            , bpm: join (Array.index heard 0) >>= Number.fromString
            , key: join (Array.index heard 1)
            , doubted: join (Array.index marked 0) == Just "suspect"
            , extra: case join (Array.index marked 1) of
                Just "extra" -> Just true
                Just "album" -> Just false
                _ -> Nothing
            , firstYear: int (join (Array.index marked 2))
            }
        }
    _ -> Nothing