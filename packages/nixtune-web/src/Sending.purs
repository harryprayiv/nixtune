-- | Sending the library's tracks somewhere: what Add and Play above the
-- | track list do with what is picked, or with everything the columns
-- | and the search narrow to. Rules of the core (Flow says what a rule
-- | is written with); Browsing holds the list they are sent from.
-- |
-- | These were Tags.filterCommand and what it called, where a press
-- | waited on the catalog in the middle of its handler. A press that
-- | needs tracks it does not hold now asks for them and ends
-- | (AskCatalogRuns, AskReleases, or a request to MPD), and what comes
-- | back is a message that finishes the job (CatalogTracks,
-- | ReleasesSaid, the RAlbum reply). `albumBusy` holds the buttons in
-- | between, as it did.
module Sending
  ( sendPressed
  , catalogTracks
  , releasesSaid
  , albumReply
  , fetchFailed
  ) where

import Prelude

import Album as Album
import Browse (Part(..), allPicked, pickedCount, pickedHeld, pickedParts, trackFilter)
import Browsing (wantedOf)
import Canon as Canon
import Control.Monad.State (gets)
import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing, maybe)
import Flow (Command(..), Fetch, Flow, change, emit, linkOf, send, sendList, soft)
import Mpd as Mpd
import Picks as Picks
import Types (Conn(..), Dest(..), Req(..), albumFetchLimit)
import Types as T

fire :: String -> Flow Unit
fire = send Cmd RFire

note :: String -> Flow Unit
note s = change _ { libNote = Just s }

-- | The command that lists the tracks of a filter, and the one that
-- | queues them. With no filter the list is the whole library, which
-- | MPD only gives through a search for an empty needle. The two of a
-- | pair walk the database the same way, so row N of the listing is row
-- | N of the add: `find` with `findadd`, `search` with `searchadd`.
finder :: Maybe String -> String
finder = case _ of
  Nothing -> "search any \"\""
  Just e -> "find " <> Mpd.quote e

adder :: Maybe String -> String
adder = case _ of
  Nothing -> "searchadd any \"\""
  Just e -> "findadd " <> Mpd.quote e

rowsOf :: Picks.Run -> String
rowsOf r = " window " <> show r.from <> ":" <> show r.to

-- | Send what the buttons above the list act on to where adds are
-- | going: the tracks picked in the list when any are, and otherwise
-- | everything the columns and the search narrow to.
-- |
-- | WHAT IS PICKED IS ROWS, NOT WHAT IS HELD. The page holds a few
-- | hundred rows of the result. The picks are rows of the whole result
-- | (Picks), and this is where they are turned into tracks:
-- |
-- |   every row picked    the same as nothing picked with a filter: one
-- |                       command for the whole filter
-- |   to the queue        each run of rows is one `findadd ... window`,
-- |                       which the player works out from the filter the
-- |                       list was made with; a short run the page holds
-- |                       goes by URI. All of it is one command list.
-- |   to a playlist, or   the tracks themselves are needed, so the runs
-- |   in album mode       the page does not hold are fetched first, on
-- |                       the library connection, and sent when the
-- |                       reply lands (albumReply, catalogTracks). MPD has no exact
-- |                       add to a playlist by filter and row, and album
-- |                       mode has to see the tracks to order them.
-- |
-- | Without album mode a whole filter is one `findadd`, so four artists
-- | with thirty albums between them is one command and not nine hundred.
-- | For a playlist it is `searchaddpl`.
-- |
-- | With album mode the tracks are needed to choose between copies and
-- | to order what is left (Album). More than albumFetchLimit of them is
-- | refused with the reason, because nobody means "put my whole library
-- | in album order" by one press. The same limit holds for picked rows
-- | that have to be fetched for a playlist.
-- |
-- | A LIBRARY SCAN MOVES ROWS. While MPD is scanning, tracks it adds or
-- | drops shift every row after them, so a row the page has not fetched
-- | can be a different track by the time the player counts to it. Rows
-- | the page holds are sent by URI where that is possible and are not
-- | affected.
sendPressed :: Boolean -> Flow Unit
sendPressed play = do
  st <- gets _.state
  let
    br = st.browser
    t = br.tracks
    f = trackFilter br
    n = pickedCount t
    whole = n == 0 || allPicked t
  if st.fromCatalog then catalogCommand st play
  else if whole then wholeFilter st play (n > 0)
  else if st.albumMode then gather st play true
  else case st.dest of
    ToPlaylist _ -> gather st play false
    ToQueue -> do
      let
        lines = Array.concatMap
          ( case _ of
              Held songs -> map (\s -> "add " <> Mpd.quote s.file) songs
              Rows r -> [ adder f <> rowsOf r ]
          )
          (pickedParts t)
      if play then soft ([ "clear" ] <> lines <> [ "play" ]) else sendList Cmd lines
      note (said st.dest play (tally n))

-- | The same press while the list is the catalog's. Its rows are in the
-- | catalog's order, with one row for each sound, so MPD cannot be told
-- | "rows forty to ninety of this filter": its rows are other rows. The
-- | tracks are fetched from the catalog and sent by URI, in the order
-- | the list shows them.
-- |
-- |   picked rows the page holds   sent at once
-- |   anything else, up to         fetched first, then sent; Kissaten
-- |   albumFetchLimit tracks       mode orders them as it does MPD's
-- |   the whole list, when it is   the filter is given to MPD in one
-- |   more than that               command, as before there was a
-- |                                catalog, and the note says what that
-- |                                means: MPD's order, every copy
-- |   picked rows, or Kissaten     refused with the reason, as before
-- |   mode, over the limit
catalogCommand :: T.State -> Boolean -> Flow Unit
catalogCommand st play = do
  let
    t = st.browser.tracks
    n = pickedCount t
    whole = n == 0 || allPicked t
    count = if whole then t.total else n
    runs = if whole then [ { from: 0, to: t.total } ] else Picks.runs t.picked
  -- Nothing picked and nothing narrowing is the entire library, which
  -- the buttons are not offered for; see Library.statusStrip.
  unless (n == 0 && isNothing (trackFilter st.browser)) do
    case (if whole then Nothing else pickedHeld t), st.caps >>= _.catalogPath of
      Just songs, _ -> pickedSongs st.dest play st.albumMode songs
      Nothing, Just path
        | count <= albumFetchLimit -> unless (st.albumBusy || count == 0) do
            change _ { albumBusy = true, libNote = Just ("Fetching " <> tally count <> ".") }
            emit (AskCatalogRuns path (map (\r -> wantedOf st r.from (r.to - r.from)) runs) { play, dest: st.dest, gen: t.gen, albums: st.albumMode })
        | whole && not st.albumMode -> do
            wholeFilter st play (n > 0)
            note ("Sent everything this matches to " <> (if st.dest == ToQueue then "the queue" else "the playlist") <> ". It is more than " <> show albumFetchLimit <> " tracks, so it went in the library's own order with every copy.")
        | otherwise -> tooMany (if st.albumMode then "Kissaten mode orders" else "A selection sends") count
      Nothing, Nothing -> note "The catalog is not named on this player, so nothing was added."

-- | The tracks a press asked the catalog for, or its silence. A list
-- | that has since been replaced was the list of another press.
catalogTracks :: Fetch -> Maybe (Array Canon.Page) -> Flow Unit
catalogTracks w got = do
  change _ { albumBusy = false }
  gen <- gets _.state.browser.tracks.gen
  if gen /= w.gen then note "The selection changed before the tracks came back, so nothing was added."
  else case got of
    Just pages -> pickedSongs w.dest w.play w.albums (Array.concatMap _.songs pages)
    Nothing -> note "The catalog did not answer, so nothing was added."

-- | Everything the list is of. `asked` says the person picked every row,
-- | which is the only way to act on the whole library with no filter.
wholeFilter :: T.State -> Boolean -> Boolean -> Flow Unit
wholeFilter st play asked = do
  let
    br = st.browser
    t = br.tracks
    f = trackFilter br
  unless (isNothing f && not asked) do
    if st.albumMode then
      if t.total > albumFetchLimit then tooMany "Kissaten mode orders" t.total
      else unless st.albumBusy do
        change _ { albumBusy = true, libNote = Just "Putting the albums in order." }
        send Lib (RAlbum { play, dest: st.dest, gen: t.gen, albums: true }) (finder f <> " window 0:" <> show albumFetchLimit)
    else do
      case st.dest of
        -- Replacing what is playing goes through the ease (Flow.soft);
        -- adding to the end changes nothing anyone can hear.
        ToQueue ->
          if play then soft [ "clear", adder f, "play" ]
          else fire (adder f)
        ToPlaylist name -> fire ("searchaddpl " <> Mpd.quote name <> " " <> maybe "any \"\"" Mpd.quote f)
      note (said st.dest play (tally t.total))

-- | Picked rows whose tracks are needed here: for a playlist, or for
-- | album mode. When the page holds them all they are sent at once.
-- | Otherwise every picked run is asked for by its rows, in one command
-- | list, whose reply is the picked tracks in list order.
gather :: T.State -> Boolean -> Boolean -> Flow Unit
gather st play albums = do
  let
    t = st.browser.tracks
    f = trackFilter st.browser
    n = pickedCount t
  case pickedHeld t of
    Just songs -> pickedSongs st.dest play albums songs
    Nothing
      | n > albumFetchLimit -> tooMany (if albums then "Kissaten mode orders" else "A playlist takes") n
      | otherwise -> unless st.albumBusy do
          let
            lines = map (\r -> finder f <> rowsOf r) (Picks.runs t.picked)
            req = RAlbum { play, dest: st.dest, gen: t.gen, albums }
          case linkOf Lib st of
            Just k | k.ready -> do
              change _ { albumBusy = true, libNote = Just ("Fetching the " <> tally n <> " selected.") }
              case lines of
                [ one ] -> send Lib req one
                _ -> emit (SendBatch Lib req false lines)
            _ -> note "The player is not connected, so nothing was added."

tooMany :: String -> Int -> Flow Unit
tooMany what n =
  note (what <> " at most " <> show albumFetchLimit <> " tracks at once, and this is " <> show n <> ". Narrow it, or send it to the queue with Kissaten mode off, which has no limit.")

pickedSongs :: Dest -> Boolean -> Boolean -> Array Mpd.Song -> Flow Unit
pickedSongs dest play albums songs =
  if albums then deliverAlbums dest play songs
  else do
    deliver dest play (map _.file songs)
    note (said dest play (tally (Array.length songs)))

-- | The tracks a press was waiting for came back from MPD: a whole
-- | filter for album mode, or the picked rows. A reply for a list that
-- | has since been replaced answers a press on a list that is no longer
-- | there.
albumReply :: Fetch -> Array String -> Flow Unit
albumReply w block = do
  change _ { albumBusy = false }
  gen <- gets _.state.browser.tracks.gen
  if w.gen /= gen then note "The selection changed before the tracks came back, so nothing was added."
  else pickedSongs w.dest w.play w.albums (Mpd.parseSongs block)

-- | The fetch failed, or its connection went away.
fetchFailed :: Flow Unit
fetchFailed = change \st -> if st.albumBusy then st { albumBusy = false, libNote = Just "The player did not answer, so nothing was added." } else st

-- | Tracks to be put in album order. The catalog first, where this host
-- | names one: which release group, release and recording each file is
-- | (Canon). The wait is bounded by the host's nginx, and the buttons
-- | are held meanwhile. With no catalog the albums are ordered from
-- | tags alone, at once.
deliverAlbums :: Dest -> Boolean -> Array Mpd.Song -> Flow Unit
deliverAlbums dest play songs = do
  path <- gets \r -> r.state.caps >>= _.catalogPath
  case path of
    Just p -> do
      change _ { albumBusy = true, libNote = Just "Asking the catalog which releases these are." }
      emit (AskReleases p { dest, play } songs)
    Nothing -> releasesSaid { dest, play } songs Canon.NoCatalog

-- | Which releases the tracks are, or the catalog's silence: they are
-- | ordered, sent, and what was done is said.
releasesSaid :: { dest :: Dest, play :: Boolean } -> Array Mpd.Song -> Canon.Answer -> Flow Unit
releasesSaid w songs answer = do
  change _ { albumBusy = false }
  let
    -- A file whose SOUND the catalog has against its tags is in no
    -- album: it carries the album's name and is a concert, or another
    -- take. A file the catalog doubts only for its length stays. That
    -- is usually the same recording cut differently, and leaving it
    -- out took movements out of symphonies: 252 files of one add of
    -- the owner's classical records (2026-12-18). It keeps its red
    -- question mark, and the note counts it.
    sure = case answer of
      Canon.Known _ doubts _ _ _ -> Array.filter (\s -> not (Canon.isDoubted doubts.misheard s.file)) songs
      _ -> songs
    left = Array.length songs - Array.length sure
    -- A file a later edition added to an album is not on the record:
    -- the session takes on a box's other discs, the bonus tracks after
    -- the last song. Kissaten mode plays the album as it first came
    -- out. The one case they are kept is when nothing else of their
    -- album was asked for, since that is somebody choosing the takes.
    kept = case answer of
      Canon.Known rows _ added _ _ ->
        let
          ids = Canon.idsOf rows
          groupOf s = ids s.file >>= _.group
          isExtra s = Canon.isDoubted added s.file
          proper = Array.nub (Array.mapMaybe groupOf (Array.filter (not <<< isExtra) sure))
        in
          Array.filter (\s -> not (isExtra s && maybe false (\g -> Array.elem g proper) (groupOf s))) sure
      _ -> sure
    beyond = Array.length sure - Array.length kept
    a = case answer of
      Canon.Known rows _ _ _ pairs -> Album.assembleWith (Canon.idsOf rows) (Canon.likenessOf pairs) (Canon.betterOf pairs) kept
      _ -> Album.assemble kept
    total = Array.length kept
    -- The tracks sent that the catalog doubts for their length alone.
    wary = case answer of
      Canon.Known _ doubts _ _ _ -> Array.length (Array.filter (\s -> Canon.isDoubted doubts.lengthOnly s.file) a.songs)
      _ -> 0
    -- The tracks kept that the catalog could not judge: it does not
    -- know how their album first came out. Their extras, if they have
    -- any, are in what was sent, and the note has to say so.
    unjudged = case answer of
      Canon.Known _ _ _ lost _ -> Array.length (Array.filter (\s -> Canon.isDoubted lost s.file) kept)
      _ -> 0
  deliver w.dest w.play (map _.file a.songs)
  if Array.null kept && left > 0 then
    note ("Nothing was added: by " <> (if left == 1 then "its sound this file is not the recording its tags say." else "their sound none of these " <> show left <> " files is the recording its tags say."))
  else note
    ( said w.dest w.play (tally (Array.length a.songs))
        <> " "
        <> (if a.albums == 1 then "One album" else show a.albums <> " albums")
        <> ", in playing order"
        <> (if a.dropped > 0 then ", with " <> show a.dropped <> (if a.dropped == 1 then " copy" else " copies") <> " left out." else ".")
        <> case answer of
          Canon.NoCatalog -> ""
          Canon.Silent -> " The catalog did not answer, so this went by tags alone."
          Canon.Known _ _ _ _ _
            | total == 0 -> ""
            | a.matched == total -> " Every track was placed by its release."
            | a.matched == 0 -> " The catalog has no release for any of these, so this went by tags alone."
            | otherwise -> " " <> show a.matched <> " of " <> show total <> " were placed by their release, the rest by tags."
        <> ( if beyond == 0 then ""
             else " " <> show beyond <> (if beyond == 1 then " track was" else " tracks were") <> " left out as not on the album when it first came out."
           )
        <> ( if a.byMaster == 0 then ""
             else " " <> (if a.byMaster == 1 && a.albums == 1 then "It is" else show a.byMaster <> (if a.byMaster == 1 then " album is" else " albums are")) <> " played from the better master of two: the cleaner or the more dynamic by the catalog's measure."
           )
        <> ( if a.upgraded == 0 then ""
             else " " <> show a.upgraded <> (if a.upgraded == 1 then " track is" else " tracks are") <> " from a lossless copy of the same master in place of the lossy one."
           )
        <> ( let
               p = a.passedOver
               n = p.otherMaster + p.unmeasured + p.uncompared
               part k words = if k == 0 then [] else [ show k <> " " <> words ]
             in
               if n == 0 then ""
               else " " <> show n <> (if n == 1 then " lossless copy was" else " lossless copies were") <> " not used: "
                 <> Array.intercalate ", "
                   ( part p.otherMaster "of another master (length or loudness differs)"
                       <> part p.unmeasured "not measured for loudness yet"
                       <> part p.uncompared "the catalog has not compared with the copy played"
                   )
                 <> "."
           )
        <> ( if unjudged == 0 then ""
             else " NOT CHECKED FOR EXTRAS: the catalog does not know how the album of " <> (if unjudged == total then (if total == 1 then "this track" else "these tracks") else show unjudged <> " of these tracks") <> " first came out, so bonus tracks and takes were not left out. It has been asked to find out; add them again in a minute."
           )
        <> ( if left == 0 then ""
             else " " <> show left <> (if left == 1 then " file was" else " files were") <> " left out: by " <> (if left == 1 then "its" else "their") <> " sound " <> (if left == 1 then "it is not the recording its tags say." else "they are not the recordings their tags say.")
           )
        <> ( if wary == 0 then ""
             else " " <> show wary <> (if wary == 1 then " track was kept that runs" else " tracks were kept that run") <> " longer or shorter than the recording " <> (if wary == 1 then "it is" else "they are") <> " tagged as; " <> (if wary == 1 then "it has" else "they have") <> " a red question mark."
           )
    )

-- | Tracks, by URI, to the queue or onto the end of a playlist. More
-- | than one goes as one command list, which MPD applies as a unit and
-- | reports as one change.
deliver :: Dest -> Boolean -> Array String -> Flow Unit
deliver dest play uris = unless (Array.null uris) $ case dest of
  ToQueue ->
    if play then soft ([ "clear" ] <> map (\u -> "add " <> Mpd.quote u) uris <> [ "play" ])
    else sendList Cmd (map (\u -> "add " <> Mpd.quote u) uris)
  ToPlaylist n -> sendList Cmd (map (\u -> "playlistadd " <> Mpd.quote n <> " " <> Mpd.quote u) uris)

tally :: Int -> String
tally n = if n == 1 then "1 track" else show n <> " tracks"

-- | "Added 12 tracks to the queue."
said :: Dest -> Boolean -> String -> String
said dest play what = case dest of
  ToPlaylist n -> "Added " <> what <> " to the playlist " <> n <> "."
  ToQueue -> if play then "Playing " <> what <> "." else "Added " <> what <> " to the queue."
