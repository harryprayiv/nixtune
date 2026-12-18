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
-- |   2. then the one with more of its files lossless
-- |   3. then THE BETTER MASTER, where the catalog has set the two
-- |      editions' copies of the same tracks side by side: the one
-- |      more of whose tracks it calls the better copy, which is the
-- |      one that stands further over its noise, or whose loudness
-- |      ranges further, or that does not clip (Canon.betterOf)
-- |   4. then the one with the highest average grade (Mpd.songGrade:
-- |      depth, then rate)
-- |   5. then the earliest, by OriginalDate where the files have it and
-- |      Date otherwise, which prefers the original release to a reissue
-- |
-- | 3 is the owner's, 2026-12-18: of two copies of one track he wants
-- | the one with the level left to move and the least noise. It comes
-- | before 4 on purpose. A 24-bit file of a master pressed flat is a
-- | larger file of a worse master, and a CD of the same record with
-- | its dynamics in is the better thing to play. It comes after 2
-- | because the catalog's figures are of the master and say nothing of
-- | what a lossy encoding threw away.
-- |
-- | A track number the chosen edition lacks is filled from whichever
-- | other edition has the best copy of it. Tracks with no track number
-- | cannot be placed, so they follow the numbered ones, one per title.
-- |
-- | A LOSSLESS COPY STANDS IN FOR A LOSSY ONE WHEN THE CATALOG VOUCHES
-- | FOR IT. The owner's rule, 2026-12-18. He has ...And Justice for All
-- | whole as MP3 and four tracks of it as FLAC. The MP3 folder holds
-- | the most of the album, so it is the edition, and all nine tracks
-- | were played from it with four FLAC files beside them unused. He
-- | wants the better file wherever it can be had, and no jump in the
-- | sound where the album changes from one rip to the other.
-- | So, for each track number: the chosen edition's copy is played,
-- | unless it is lossy and another edition has that track lossless AND
-- | the catalog says the two are one master (Canon.SameMaster: one
-- | performance by their fingerprints, the same length to a second, as
-- | loud as each other to one LU). Then the lossless one is played.
-- | A lossless copy the catalog calls another master, or has not
-- | measured, or has not compared, is left where it is and counted
-- | (`Assembled.passedOver`), so the note can say why it was not used.
-- | Between two lossless copies, or two lossy ones, the chosen edition
-- | wins as before. Without a catalog nothing stands in for anything.
-- | NOT LOOKED AT: whether the track before runs into this one with no
-- | silence between. Where an album does that, the place a rip gives
-- | way to another can be heard. The owner chose to accept it.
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
  , Passed
  , assemble
  , assembleWith
  ) where

import Prelude

import Canon (Ids, Likeness(..))
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl, lookup, maximumBy, sum)
import Data.Function (on)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), toLower)
import Data.String as String
import Data.Tuple (Tuple(..), fst, snd)
import Mpd (Quality(..), Song)
import Mpd as Mpd

-- | What came out: the tracks to queue, how many albums they make, how
-- | many of the tracks that went in were left out as copies, and how
-- | many of them the catalog knew the release group of. Then the
-- | lossless copies: how many were played in place of a lossy copy of
-- | the chosen edition (`upgraded`), and how many could have been and
-- | were not, by reason (`passedOver`).
type Assembled =
  { songs :: Array Song
  , albums :: Int
  , dropped :: Int
  , matched :: Int
  , upgraded :: Int
  , passedOver :: Passed
  -- How many albums are played from the edition they are because the
  -- catalog calls it the better master of another that was as whole
  -- and as lossless.
  , byMaster :: Int
  }

-- | Lossless copies left unplayed beside a lossy one that was played:
-- | another master, not yet measured for loudness, never compared.
type Passed = { otherMaster :: Int, unmeasured :: Int, uncompared :: Int }

-- | From tags alone.
assemble :: Array Song -> Assembled
assemble = assembleWith (const Nothing) (\_ _ -> Nothing) (\_ _ -> Nothing)

-- | With what the catalog knows of each file, by its name, and of each
-- | two files that are copies of one recording: how alike they are,
-- | and which is the better.
assembleWith :: (String -> Maybe Ids) -> (String -> String -> Maybe Likeness) -> (String -> String -> Maybe String) -> Array Song -> Assembled
assembleWith known alike better input =
  { songs
  , albums: Array.length albums
  , dropped: Array.length input - Array.length songs
  , matched: Array.length (Array.filter (isJust <<< groupOf) tracks)
  , upgraded: sum (map _.upgraded made)
  , passedOver:
      { otherMaster: sum (map _.passed.otherMaster made)
      , unmeasured: sum (map _.passed.unmeasured made)
      , uncompared: sum (map _.passed.uncompared made)
      }
  , byMaster: Array.length (Array.filter _.byMaster made)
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
  made = map (oneAlbum alike better) albums
  songs = map _.song (Array.concatMap _.tracks made)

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

-- | Whether a track's file keeps everything that was recorded: FLAC,
-- | ALAC, WAV and the like, by the file's name (Mpd.songGrade).
isLossless :: Track -> Boolean
isLossless t = map _.quality (Mpd.songGrade t.song) == Just Lossless

-- | The first four characters of a date, when they are a year.
yearOf :: Track -> Maybe Int
yearOf t = (orElse t.song.originalDate t.song.date) >>= \d -> Int.fromString (String.take 4 d)

type Edition = { songs :: Array Track, coverage :: Int, lossless :: Int, grade :: Int, year :: Int }

edition :: Array Track -> Edition
edition songs =
  { songs
  , coverage: Array.length (Array.nub (Array.mapMaybe slotOf songs))
  -- How much of it is lossless, in hundredths.
  , lossless: if Array.null songs then 0 else 100 * Array.length (Array.filter isLossless songs) / Array.length songs
  , grade: if Array.null songs then 0 else sum (map scoreOf songs) / Array.length songs
  -- An edition with no date sorts as the latest, so a dated original
  -- is preferred to a folder that does not say when it is from.
  , year: fromMaybe 9999 (Array.head (Array.sort (Array.mapMaybe yearOf songs)))
  }

-- | Which of two editions to play from. GT means the first. `better`
-- | is the catalog's word on two files.
preferred :: (String -> String -> Maybe String) -> Edition -> Edition -> Ordering
preferred better a b =
  compare a.coverage b.coverage <> compare a.lossless b.lossless <> byMaster better a b <> compare a.grade b.grade <> compare b.year a.year

-- | Which of two editions is the better master: the one more of whose
-- | tracks the catalog calls the better copy of the other's same track.
-- | EQ where it calls as many each way, or has said nothing.
byMaster :: (String -> String -> Maybe String) -> Edition -> Edition -> Ordering
byMaster better a b = compare (wins a b) (wins b a)
  where
  wins x y = Array.length
    ( Array.filter identity
        ( Array.concatMap
            ( \s -> case slotOf s of
                Nothing -> []
                Just slot -> map (\o -> better s.song.file o.song.file == Just s.song.file) (Array.filter (\o -> slotOf o == Just slot) y.songs)
            )
            x.songs
        )
    )

-- | What was chosen for one track number: the track, whether it is a
-- | lossless copy standing in for the edition's lossy one, and if a
-- | lossless copy was left unplayed, why.
type Choice = { track :: Track, upgraded :: Boolean, passed :: Maybe (Maybe Likeness) }

-- | One album's tracks, each once, in playing order, what was done
-- | about lossless copies, and whether the edition was chosen for
-- | being the better master.
oneAlbum :: (String -> String -> Maybe Likeness) -> (String -> String -> Maybe String) -> Array Track -> { tracks :: Array Track, upgraded :: Int, passed :: Passed, byMaster :: Boolean }
oneAlbum alike better songs = case maximumBy (preferred better) editions of
  Nothing -> { tracks: [], upgraded: 0, passed: { otherMaster: 0, unmeasured: 0, uncompared: 0 }, byMaster: false }
  Just best ->
    let
      chosen = numbered best
      why = Array.mapMaybe _.passed chosen
      count reason = Array.length (Array.filter (_ == reason) why)
    in
      { tracks: map _.track chosen <> unnumbered best
      , upgraded: Array.length (Array.filter _.upgraded chosen)
      , passed: { otherMaster: count (Just OtherMaster), unmeasured: count (Just Unmeasured), uncompared: count Nothing }
      -- Some other edition was as whole and as lossless, and lost on
      -- the master.
      , byMaster: Array.any (\e -> e.coverage == best.coverage && e.lossless == best.lossless && byMaster better best e == GT) editions
      }
  where
  editions = map edition (inFirstSeenOrder editionKey songs)
  slots = Array.sort (Array.nub (Array.mapMaybe slotOf songs))

  -- The best copy of one slot among some tracks, the first listed
  -- winning a tie so the result does not depend on anything unseen.
  bestIn pool slot = foldl pick Nothing (Array.filter (\s -> slotOf s == Just slot) pool)
  pick held s = case held of
    Just h | scoreOf h >= scoreOf s -> Just h
    _ -> Just s

  -- The chosen edition's copy of a slot. Where that copy is lossy and
  -- other editions have the slot lossless, the best of those the
  -- catalog calls the same master is played in its place. With none
  -- that it vouches for, the edition's copy stays, and the reason
  -- kept is the one for the best lossless copy there was.
  numbered :: Edition -> Array Choice
  numbered best = Array.mapMaybe
    ( \slot -> case bestIn best.songs slot of
        Nothing -> map { track: _, upgraded: false, passed: Nothing } (bestIn songs slot)
        Just own
          | isLossless own -> Just { track: own, upgraded: false, passed: Nothing }
          | otherwise ->
              let
                candidates = Array.sortBy (\x y -> compare (scoreOf y) (scoreOf x))
                  (Array.filter (\s -> slotOf s == Just slot && isLossless s) songs)
                said c = alike own.song.file c.song.file
              in
                case Array.find (\c -> said c == Just SameMaster) candidates, Array.head candidates of
                  Just c, _ -> Just { track: c, upgraded: true, passed: Nothing }
                  Nothing, Just c -> Just { track: own, upgraded: false, passed: Just (said c) }
                  Nothing, Nothing -> Just { track: own, upgraded: false, passed: Nothing }
    )
    slots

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