-- | Album mode: a list of tracks turned into whole albums, each track
-- | once, in the order the record plays.
-- |
-- | A library that has been collected for years holds the same album more
-- | than once: an MP3 rip beside a FLAC one, a remaster beside the first
-- | pressing, a folder that was copied twice. Queueing "this album" from
-- | the columns then queues every copy of every track, in folder order.
-- | This module is the arithmetic that undoes that. It performs no
-- | effect: Tags fetches the tracks a filter matches and queues what
-- | `assemble` returns.
-- |
-- | The unit is the EDITION, which is one folder's worth of one album.
-- | An album is played from a single edition wherever that edition has
-- | the track, because tracks cut from different masterings do not sit
-- | together: levels differ and the gaps between tracks do not line up.
-- | The edition is chosen in this order:
-- |
-- |   1. the one holding the most of the album's track numbers
-- |   2. then the one with the highest average grade (Mpd.songGrade:
-- |      lossless before lossy, then depth, then rate)
-- |   3. then the earliest, by OriginalDate where the files have it and
-- |      Date otherwise, which prefers the original release to a reissue
-- |
-- | A track number the chosen edition lacks is filled from whichever
-- | other edition has the best copy of it. Tracks with no track number
-- | cannot be placed, so they follow the numbered ones, one per title.
-- |
-- | WITH A CATALOG (Canon), the names stop being what decides. Where the
-- | catalog has a file's MusicBrainz ids:
-- |
-- |   the album     is the release group, so "Electric Ladyland" and
-- |                 "Electric Ladyland (Remastered)" are one record,
-- |                 and two records that share a title are two
-- |   the edition   is the release, so a pressing ripped once to FLAC
-- |                 and once to MP3 is one edition played from its best
-- |                 files, and a release kept as a folder a disc is one
-- |                 edition and not one per disc
-- |   a track       with no number is one per recording, so two takes
-- |                 that share a title are both kept
-- |
-- | A file the catalog has no ids for joins the release group of the
-- | identified files in its own folder, when those all belong to one
-- | group; failing that, the group of the identified files that carry
-- | its album tags, on the same condition; and failing that it is placed
-- | by its tags, as before. With no catalog every file is placed by its
-- | tags.
module Album
  ( Assembled
  , assemble
  , assembleWith
  ) where

import Prelude

import Canon (Ids)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl, lookup, maximumBy, sum)
import Data.Function (on)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), toLower)
import Data.String as String
import Data.Tuple (Tuple(..), fst, snd)
import Mpd (Song)
import Mpd as Mpd

-- | What came out: the tracks to queue, how many albums they make, how
-- | many of the tracks that went in were left out as copies, and how
-- | many of them the catalog knew the release group of.
type Assembled = { songs :: Array Song, albums :: Int, dropped :: Int, matched :: Int }

-- | From tags alone.
assemble :: Array Song -> Assembled
assemble = assembleWith (const Nothing)

-- | With what the catalog knows of each file, by its name.
assembleWith :: (String -> Maybe Ids) -> Array Song -> Assembled
assembleWith known input =
  { songs
  , albums: Array.length albums
  , dropped: Array.length input - Array.length songs
  , matched: Array.length (Array.filter (isJust <<< groupOf) tracks)
  }
  where
  tracks = map (\song -> { song, ids: known song.file }) input
  groupOf t = t.ids >>= _.group

  -- For files the catalog has no ids for. `inFolder` is each folder
  -- whose identified files all belong to one release group, with that
  -- group, and `byTags` the same for each set of album tags. A file
  -- without ids goes with its folder first: a rip is a folder, and two
  -- records can share a title.
  inFolder = unanimous (folderOf <<< _.song)
  byTags = unanimous (tagKey <<< _.song)
  unanimous key =
    Array.mapMaybe
      ( \g -> case Array.nub (map snd (NEA.toArray g)) of
          [ only ] -> Just (Tuple (fst (NEA.head g)) only)
          _ -> Nothing
      )
      ( Array.groupBy (eq `on` fst)
          (Array.sortWith fst (Array.mapMaybe (\t -> map (Tuple (key t)) (groupOf t)) tracks))
      )

  albumKey t =
    case orElse (groupOf t) (orElse (lookup (folderOf t.song) inFolder) (lookup (tagKey t.song) byTags)) of
      Just g -> "\x2" <> g
      Nothing -> tagKey t.song

  albums = inFirstSeenOrder albumKey tracks
  songs = map _.song (Array.concatMap oneAlbum albums)

-- | A track and what the catalog knows of its file.
type Track = { song :: Song, ids :: Maybe Ids }

-- | The album a track belongs to, by its tags. Album artist and album,
-- | without case, so "Kind of Blue" and "Kind Of Blue" are one record.
-- | A track with no album tag belongs to its folder and to nothing else.
tagKey :: Song -> String
tagKey s = case s.album of
  Just a | a /= "" -> toLower (fromMaybe "" (orElse s.albumArtist s.artist)) <> "\x0" <> toLower a
  _ -> "\x1" <> folderOf s

folderOf :: Song -> String
folderOf s = case String.lastIndexOf (Pattern "/") s.file of
  Just i -> String.take i s.file
  Nothing -> ""

-- | The edition a track is from: its release where the catalog knows
-- | it, and its folder otherwise.
editionKey :: Track -> String
editionKey t = case t.ids >>= _.release of
  Just r -> "\x2" <> r
  Nothing -> folderOf t.song

orElse :: forall a. Maybe a -> Maybe a -> Maybe a
orElse a b = if isJust a then a else b

-- | Group a list by a key, the groups in the order their first member
-- | appears and each group in the order its members appear. The track
-- | list is in the order the person was looking at, and the albums come
-- | out in that order too.
inFirstSeenOrder :: forall a. (a -> String) -> Array a -> Array (Array a)
inFirstSeenOrder key xs =
  map (map snd <<< NEA.toArray)
    (Array.sortWith (fst <<< NEA.head) (Array.groupBy (eq `on` (key <<< snd)) sorted))
  where
  indexed = Array.mapWithIndex Tuple xs
  sorted = Array.sortBy (\a b -> compare (key (snd a)) (key (snd b)) <> compare (fst a) (fst b)) indexed

-- | Where a track sits on the record: disc, then track, as one number.
-- | A file with no disc tag is on disc one. MPD's reading of the tags
-- | first, and the catalog's where MPD has none.
slotOf :: Track -> Maybe Int
slotOf t = map (\n -> fromMaybe 1 (orElse t.song.disc (t.ids >>= _.disc)) * 1000 + n) (orElse t.song.track (t.ids >>= _.track))

scoreOf :: Track -> Int
scoreOf t = fromMaybe 0 (map _.score (Mpd.songGrade t.song))

-- | The first four characters of a date, when they are a year.
yearOf :: Track -> Maybe Int
yearOf t = (orElse t.song.originalDate t.song.date) >>= \d -> Int.fromString (String.take 4 d)

type Edition = { songs :: Array Track, coverage :: Int, grade :: Int, year :: Int }

edition :: Array Track -> Edition
edition songs =
  { songs
  , coverage: Array.length (Array.nub (Array.mapMaybe slotOf songs))
  , grade: if Array.null songs then 0 else sum (map scoreOf songs) / Array.length songs
  -- An edition with no date sorts as the latest, so a dated original
  -- is preferred to a folder that does not say when it is from.
  , year: fromMaybe 9999 (Array.head (Array.sort (Array.mapMaybe yearOf songs)))
  }

-- | Which of two editions to play from. GT means the first.
preferred :: Edition -> Edition -> Ordering
preferred a b = compare a.coverage b.coverage <> compare a.grade b.grade <> compare b.year a.year

-- | One album's tracks, each once, in playing order.
oneAlbum :: Array Track -> Array Track
oneAlbum songs = case maximumBy preferred editions of
  Nothing -> []
  Just best -> numbered best <> unnumbered best
  where
  editions = map edition (inFirstSeenOrder editionKey songs)
  slots = Array.sort (Array.nub (Array.mapMaybe slotOf songs))

  -- The best copy of one slot among some tracks, the first listed
  -- winning a tie so the result does not depend on anything unseen.
  bestIn pool slot = foldl pick Nothing (Array.filter (\s -> slotOf s == Just slot) pool)
  pick held s = case held of
    Just h | scoreOf h >= scoreOf s -> Just h
    _ -> Just s

  numbered best = Array.mapMaybe (\slot -> orElse (bestIn best.songs slot) (bestIn songs slot)) slots

  -- Tracks that carry no number. From the chosen edition when it has
  -- any, since those are its hidden tracks and its liner extras; from
  -- everywhere when the whole album is untagged. One per recording
  -- where the catalog knows the recording, and one per title otherwise.
  unnumbered best =
    let
      loose = Array.filter (isNothing <<< slotOf)
      own = loose best.songs
      pool = if Array.null own then loose songs else own
      which t = case t.ids >>= _.recording of
        Just r -> "\x2" <> r
        Nothing -> toLower (Mpd.songTitle t.song)
    in
      Array.nubByEq (eq `on` which) pool