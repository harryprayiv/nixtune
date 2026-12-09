-- | Sending the library's tracks somewhere: what the buttons above the
-- | track list do with what is picked, or with everything the columns
-- | and the search narrow to. Browse says what the browser is, and
-- | Browsing (a part of the core) holds its rules: clicks, columns,
-- | the list and the search. This is the part of the library not moved
-- | into the core yet, because it waits on the catalog as it goes.
module Tags where

import Prelude

import Album as Album
import Canon as Canon
import Browse (Browser, Part(..), Tracks, allPicked, pickedCount, pickedHeld, pickedParts, trackFilter)
import Browsing (wantedOf)
import Data.Array as Array
import Data.Traversable (sequence, traverse)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Mpd as Mpd
import Net (linkOf, modifyLink, send, sendList, softly)
import Picks as Picks
import Types (Conn(..), Dest(..), M, Req(..), State, albumFetchLimit)
import Web.Socket.WebSocket as WS

-- ---------------------------------------------------------------------
-- State access

modifyBrowser :: forall o m. (Browser -> Browser) -> M o m Unit
modifyBrowser f = H.modify_ \st -> st { browser = f st.browser }

getTracks :: forall o m. M o m Tracks
getTracks = H.gets _.browser.tracks

-- ---------------------------------------------------------------------
-- Sending tracks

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
-- |                       reply lands (albumReply). MPD has no exact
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
filterCommand :: forall o m. MonadAff m => Boolean -> M o m Unit
filterCommand play = do
  st <- H.get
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
      if play then softly ([ "clear" ] <> lines <> [ "play" ]) else sendList Cmd lines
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
catalogCommand :: forall o m. MonadAff m => State -> Boolean -> M o m Unit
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
            H.modify_ _ { albumBusy = true, libNote = Just ("Fetching " <> tally count <> ".") }
            pages <- traverse (\r -> H.liftAff (Canon.query path (wantedOf st r.from (r.to - r.from)))) runs
            H.modify_ _ { albumBusy = false }
            now <- getTracks
            if now.gen /= t.gen then note "The selection changed before the tracks came back, so nothing was added."
            else case sequence pages of
              Just got -> pickedSongs st.dest play st.albumMode (Array.concatMap _.songs got)
              Nothing -> note "The catalog did not answer, so nothing was added."
        | whole && not st.albumMode -> do
            wholeFilter st play (n > 0)
            note ("Sent everything this matches to " <> (if st.dest == ToQueue then "the queue" else "the playlist") <> ". It is more than " <> show albumFetchLimit <> " tracks, so it went in the library's own order with every copy.")
        | otherwise -> tooMany (if st.albumMode then "Kissaten mode orders" else "A selection sends") count
      Nothing, Nothing -> note "The catalog is not named on this player, so nothing was added."

-- | Everything the list is of. `asked` says the person picked every row,
-- | which is the only way to act on the whole library with no filter.
wholeFilter :: forall o m. MonadAff m => State -> Boolean -> Boolean -> M o m Unit
wholeFilter st play asked = do
  let
    br = st.browser
    t = br.tracks
    f = trackFilter br
  unless (isNothing f && not asked) do
    if st.albumMode then
      if t.total > albumFetchLimit then tooMany "Kissaten mode orders" t.total
      else unless st.albumBusy do
        H.modify_ _ { albumBusy = true, libNote = Just "Putting the albums in order." }
        send Lib (RAlbum { play, dest: st.dest, gen: t.gen, albums: true }) (finder f <> " window 0:" <> show albumFetchLimit)
    else do
      case st.dest of
        -- Replacing what is playing goes through the ease (Net.softly);
        -- adding to the end changes nothing anyone can hear.
        ToQueue ->
          if play then softly [ "clear", adder f, "play" ]
          else send Cmd RFire (adder f)
        ToPlaylist name -> send Cmd RFire ("searchaddpl " <> Mpd.quote name <> " " <> maybe "any \"\"" Mpd.quote f)
      note (said st.dest play (tally t.total))

-- | Picked rows whose tracks are needed here: for a playlist, or for
-- | album mode. When the page holds them all they are sent at once.
-- | Otherwise every picked run is asked for by its rows, in one command
-- | list, whose reply is the picked tracks in list order.
gather :: forall o m. MonadAff m => State -> Boolean -> Boolean -> M o m Unit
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
              H.modify_ _ { albumBusy = true, libNote = Just ("Fetching the " <> tally n <> " selected.") }
              case lines of
                [ one ] -> send Lib req one
                _ -> do
                  liftEffect do
                    WS.sendString k.socket "command_list_begin"
                    Array.foldM (\_ l -> WS.sendString k.socket l) unit lines
                    WS.sendString k.socket "command_list_end"
                  modifyLink Lib \l -> l { asked = Array.snoc l.asked req }
            _ -> note "The player is not connected, so nothing was added."

tooMany :: forall o m. String -> Int -> M o m Unit
tooMany what n =
  note (what <> " at most " <> show albumFetchLimit <> " tracks at once, and this is " <> show n <> ". Narrow it, or send it to the queue with Kissaten mode off, which has no limit.")

pickedSongs :: forall o m. MonadAff m => Dest -> Boolean -> Boolean -> Array Mpd.Song -> M o m Unit
pickedSongs dest play albums songs =
  if albums then deliverAlbums dest play songs
  else do
    deliver dest play (map _.file songs)
    note (said dest play (tally (Array.length songs)))

-- | The tracks a press was waiting for came back: a whole filter for
-- | album mode, or the picked rows. A reply for a list that has since
-- | been replaced answers a press on a list that is no longer there.
albumReply :: forall o m. MonadAff m => { play :: Boolean, dest :: Dest, gen :: Int, albums :: Boolean } -> Array String -> M o m Unit
albumReply w block = do
  H.modify_ _ { albumBusy = false }
  t <- getTracks
  if w.gen /= t.gen then note "The selection changed before the tracks came back, so nothing was added."
  else pickedSongs w.dest w.play w.albums (Mpd.parseSongs block)

-- | The fetch failed, or its connection went away.
albumFailed :: forall o m. M o m Unit
albumFailed = H.modify_ \st -> if st.albumBusy then st { albumBusy = false, libNote = Just "The player did not answer, so nothing was added." } else st

deliverAlbums :: forall o m. MonadAff m => Dest -> Boolean -> Array Mpd.Song -> M o m Unit
deliverAlbums dest play songs = do
  -- The catalog first, where this host names one: which release group,
  -- release and recording each file is (Canon). The wait is bounded by
  -- the host's nginx, and the buttons are held meanwhile. With no
  -- catalog, or no answer, the albums are ordered from tags alone.
  path <- H.gets \st -> st.caps >>= _.catalogPath
  when (isJust path) (H.modify_ _ { albumBusy = true, libNote = Just "Asking the catalog which releases these are." })
  answer <- H.liftAff (Canon.ask path (map _.file songs))
  H.modify_ _ { albumBusy = false }
  let
    a = case answer of
      Canon.Known rows -> Album.assembleWith (Canon.idsOf rows) songs
      _ -> Album.assemble songs
    total = Array.length songs
  deliver dest play (map _.file a.songs)
  note
    ( said dest play (tally (Array.length a.songs))
        <> " "
        <> (if a.albums == 1 then "One album" else show a.albums <> " albums")
        <> ", in playing order"
        <> (if a.dropped > 0 then ", with " <> show a.dropped <> (if a.dropped == 1 then " copy" else " copies") <> " left out." else ".")
        <> case answer of
          Canon.NoCatalog -> ""
          Canon.Silent -> " The catalog did not answer, so this went by tags alone."
          Canon.Known _
            | a.matched == total -> " Every track was placed by its release."
            | a.matched == 0 -> " The catalog has no release for any of these, so this went by tags alone."
            | otherwise -> " " <> show a.matched <> " of " <> show total <> " were placed by their release, the rest by tags."
    )

-- | Tracks, by URI, to the queue or onto the end of a playlist. More
-- | than one goes as one command list, which MPD applies as a unit and
-- | reports as one change.
deliver :: forall o m. MonadAff m => Dest -> Boolean -> Array String -> M o m Unit
deliver dest play uris = unless (Array.null uris) $ case dest of
  ToQueue ->
    if play then softly ([ "clear" ] <> map (\u -> "add " <> Mpd.quote u) uris <> [ "play" ])
    else sendList Cmd (map (\u -> "add " <> Mpd.quote u) uris)
  ToPlaylist n -> sendList Cmd (map (\u -> "playlistadd " <> Mpd.quote n <> " " <> Mpd.quote u) uris)

tally :: Int -> String
tally n = if n == 1 then "1 track" else show n <> " tracks"

-- | "Added 12 tracks to the queue."
said :: Dest -> Boolean -> String -> String
said dest play what = case dest of
  ToPlaylist n -> "Added " <> what <> " to the playlist " <> n <> "."
  ToQueue -> if play then "Playing " <> what <> "." else "Added " <> what <> " to the queue."

note :: forall o m. String -> M o m Unit
note n = H.modify_ _ { libNote = Just n }