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
module Album
  ( Assembled
  , assemble
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl, maximumBy, sum)
import Data.Function (on)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), toLower)
import Data.String as String
import Data.Tuple (Tuple(..), fst, snd)
import Mpd (Song)
import Mpd as Mpd

-- | What came out: the tracks to queue, how many albums they make, and
-- | how many of the tracks that went in were left out as copies.
type Assembled = { songs :: Array Song, albums :: Int, dropped :: Int }

assemble :: Array Song -> Assembled
assemble input =
  { songs
  , albums: Array.length albums
  , dropped: Array.length input - Array.length songs
  }
  where
  albums = inFirstSeenOrder albumKey input
  songs = Array.concatMap oneAlbum albums

-- | The album a track belongs to. Album artist and album, without case,
-- | so "Kind of Blue" and "Kind Of Blue" are one record. A track with no
-- | album tag belongs to its folder and to nothing else.
albumKey :: Song -> String
albumKey s = case s.album of
  Just a | a /= "" -> toLower (fromMaybe "" (orElse s.albumArtist s.artist)) <> "\x0" <> toLower a
  _ -> "\x1" <> folderOf s

folderOf :: Song -> String
folderOf s = case String.lastIndexOf (Pattern "/") s.file of
  Just i -> String.take i s.file
  Nothing -> ""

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
-- | A file with no disc tag is on disc one.
slotOf :: Song -> Maybe Int
slotOf s = map (\t -> fromMaybe 1 s.disc * 1000 + t) s.track

scoreOf :: Song -> Int
scoreOf s = fromMaybe 0 (map _.score (Mpd.songGrade s))

-- | The first four characters of a date, when they are a year.
yearOf :: Song -> Maybe Int
yearOf s = (orElse s.originalDate s.date) >>= \d -> Int.fromString (String.take 4 d)

type Edition = { songs :: Array Song, coverage :: Int, grade :: Int, year :: Int }

edition :: Array Song -> Edition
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
oneAlbum :: Array Song -> Array Song
oneAlbum songs = case maximumBy preferred editions of
  Nothing -> []
  Just best -> numbered best <> unnumbered best
  where
  editions = map edition (inFirstSeenOrder folderOf songs)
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
  -- everywhere when the whole album is untagged, one per title.
  unnumbered best =
    let
      loose = Array.filter (isNothing <<< slotOf)
      own = loose best.songs
      pool = if Array.null own then loose songs else own
    in
      Array.nubByEq (eq `on` (toLower <<< Mpd.songTitle)) pool
