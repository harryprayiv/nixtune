-- | Everything the page draws apart from the Library view, which is in
-- | Library. No effects here: each function is state in, markup out, and
-- | every button names an Action for Main to handle.
module Page where

import Prelude

import Art (artUrl)
import Data.Number as Number
import Caps (Station)
import Data.Array (elem, length, null)
import Data.Array as Array
import Data.Foldable (lookup)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (joinWith)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Led (ledMorphWrapped, ledTextWrapped)
import Library (libraryView)
import Marks as Marks
import Mpd (PlayState(..))
import Facts as Facts
import Mpd as Mpd
import Near as Near
import LyricsView (lyrics)
import NowView (nowInfo)
import Party as Party
import Player (playerBar, qualityBadges, record, seekRow)
import PlaylistView as PlaylistView
import Reorder (drawn, lifted, rowRef, rowStyle)
import RoomsView (roomsView)
import RowView as RowView
import SmartView (smartView)
import Types
  ( Action(..)
  , QueuePane(..)
  , Role(..)
  , Morph
  , State
  , View(..)
  , Voice
  , VoiceState(..)
  , artistOf
  , pageRef
  , partyOn
  , vetoLimit
  , votersAgainst
  )
import Ui (classes, cls, glyphKey, gradeBadge, icon, iconSized)
import Web.Event.Event (EventType(..))

render :: forall m. State -> H.ComponentHTML Action () m
render st = HH.main_
  -- One row: the name, the views, and what the player can do. The name
  -- is written once. The host's own name follows it only when it says
  -- something the product's does not, which on a player called nixtune
  -- it does not.
  [ HH.header [ cls "top" ]
      [ HH.div [ cls "brand" ]
          [ HH.span
              [ classes [ "dot", if online then "on" else if st.error == Nothing then "wait" else "off" ]
              , HP.title (if online then "Connected to the player" else "Reconnecting to the player")
              ]
              []
          , HH.span_ [ HH.text "nixtune" ]
          , case map _.hostname st.caps of
              Just h | h /= "" && h /= "nixtune" -> HH.span [ cls "host" ] [ HH.text h ]
              _ -> HH.text ""
          ]
      , HH.nav [ cls "tabs" ] tabs
      , HH.div [ cls "badges" ]
          ( map badge renderers
              <> [ HH.span [ classes ([ "badge" ] <> (if st.status.updating then [ "scanning" ] else [])) ]
                     [ HH.text (show st.songs <> " songs" <> (if st.status.updating then " · scanning" else "")) ]
                 ]
          )
      ]
  , HH.section [ cls "page", HP.ref pageRef, HE.handler (EventType "scroll") (const PageScrolled) ] $ case st.view of
      NowPlaying -> nowPlaying st
      Queue -> queueView st
      Library -> libraryView st
      Radio -> radioView stations
      Rooms -> roomsView st
      Qr -> qrView st
  , errorView st.error
  , if st.role == Host then playerBar st else HH.footer [ cls "me" ] [ HH.text ("you are " <> st.nickname) ]
  ]
  where
  online = maybe false _.ready st.cmd
  renderers = Array.filter (_ /= "mpd") (maybe [] _.modules st.caps)
  hasLibrary = maybe false _.library st.caps
  hasRooms = isJust (st.caps >>= _.multiroom)
  stations = maybe [] _.stations st.caps
  -- From `status`, not from the page's copy of the queue: the queue
  -- itself is only fetched while the Queue view is open.
  count = if st.status.queueLength == 0 then "" else " (" <> show st.status.queueLength <> ")"
  tabs = case st.role of
    Guest ->
      [ tab NowPlaying "Now playing" ]
        -- In party mode a guest sees the queue, so there is something to
        -- vote against.
        <> (if partyOn st then [ tab Queue ("Queue" <> count) ] else [])
        <> (if hasLibrary then [ tab Library "Library" ] else [])
    -- No Now playing tab: the bar under every view is that (Player).
    Host ->
      [ tab Queue ("Queue" <> count) ]
        <> (if hasLibrary then [ tab Library "Library" ] else [])
        <> (if null stations then [] else [ tab Radio "Radio" ])
        <> (if hasRooms then [ tab Rooms "Rooms" ] else [])
        <> [ tab Qr "QR" ]
  tab v label =
    HH.button
      [ classes ([ "tab" ] <> (if st.view == v then [ "current" ] else []))
      , HE.onClick \_ -> Open v
      ]
      [ HH.text label ]

badge :: forall w i. String -> HH.HTML w i
badge m = HH.span [ cls "badge" ] [ HH.text (badgeName m) ]

badgeName :: String -> String
badgeName = case _ of
  "airplay" -> "AirPlay"
  "upnp_renderer" -> "UPnP"
  "spotify_connect" -> "Spotify"
  "squeezelite" -> "Squeezelite"
  "bluetooth" -> "Bluetooth"
  other -> other

whoAdded :: State -> String -> Maybe String
whoAdded st uri = lookup uri st.addedBy

-- | The guest's Now playing card. The host has none: the bar under
-- | every host view carries all of this (Player).
nowPlaying :: forall m. State -> Array (H.ComponentHTML Action () m)
nowPlaying st =
  [ HH.div [ classes ([ "now" ] <> (if isJust (artUrl st) then [ "withart" ] else [])) ]
      [ case artUrl st of
          Just url ->
            HH.img
              [ cls "art"
              , HP.src url
              , HP.alt ""
              , HE.onError \_ -> ArtMissing
              ]
          Nothing -> HH.text ""
      , HH.div [ cls "meta" ]
          [ HH.div [ cls "title" ] [ HH.text (maybe "Nothing queued" Mpd.songTitle st.current) ]
          , HH.div [ cls "line" ] [ HH.text (maybe "" Mpd.songLine st.current) ]
          , case qualityBadges st of
              [] -> HH.text ""
              bs -> HH.div [ cls "fmts" ] bs
          , case st.current >>= \s -> whoAdded st s.file of
              Just who -> HH.div [ cls "added" ] [ HH.text ("added by " <> who) ]
              Nothing -> HH.text ""
          ]
      -- The host's position is in the player bar under every view, with
      -- the transport it belongs with. A guest has no bar, so a guest's
      -- card keeps a plain progress line.
      , if st.role == Guest && st.status.duration > 0.0 then seekRow st else HH.text ""
      ]
  ]
    <> [ HH.p [ cls "note" ] [ HH.text stateLine ] ]
  where
  stateLine = case st.status.state of
    Playing -> "Playing. Add something from the library and it joins the queue."
    Paused -> "Paused by the host."
    Stopped -> "Nothing playing. The first thing you add starts it."

-- | The record that is playing, large, beside the queue on a screen
-- | wide enough to have room beside it: the sleeve with its disc out and
-- | turning, as in the bar, the half of the disc out of the sleeve
-- | blurring as the track plays (Player.record); the title, the artist
-- | and the album, each on a line of its own in the player's lettering,
-- | wrapped between words onto as many lines as each needs, never cut
-- | off (Led.ledTextWrapped); and under those everything else known
-- | about the track: its tags, what the decoder is producing, and its
-- | tempo and key with the key of what plays next (NowView). A line
-- | with nothing to say (a stream has no album) is left out, and while
-- | the track changes each line turns from the old track's into the new
-- | one's as the bar's display does.
deck :: forall m. State -> H.ComponentHTML Action () m
deck st =
  HH.div [ cls "deck" ]
    [ record "big" st
    , HH.div [ cls "deck-title" ] [ wrapped _.title (maybe "" Mpd.songTitle st.current) ]
    , line "deck-artist" _.artist (maybe "" artistOf st.current)
    , line "deck-album" _.album (fromMaybe "" (st.current >>= _.album))
    -- And everything else that is known about it (NowView).
    , nowInfo st
    -- And its words, when the player has them (LyricsView).
    , lyrics st
    ]
  where
  wrapped :: forall w i. (Morph -> String) -> String -> HH.HTML w i
  wrapped from now = case st.morph of
    Just m -> ledMorphWrapped { from: from m, to: now, ms: m.ms, seed: m.key }
    Nothing -> ledTextWrapped now
  line kind from now =
    if now == "" && maybe true (\m -> from m == "") st.morph then HH.text ""
    else HH.div [ cls kind ] [ wrapped from now ]

-- | Now playing: scrolls the queue so the row that is playing is in the
-- | middle of the view, wherever it is in a queue of any length
-- | (Main, ShowPlaying). It moves the view only and changes nothing on
-- | the player. Off when nothing in the queue is playing.
playingButton :: forall m. State -> H.ComponentHTML Action () m
playingButton st =
  HH.button
    [ classes [ "mode", "glyph", "toplaying" ]
    , HP.disabled (st.status.song == Nothing || null st.queue)
    , HP.title "Scroll to the track that is playing"
    , HE.onClick \_ -> ShowPlaying
    ]
    [ icon "locate" ]

-- | Consume, the open mouth: each track leaves the queue once it has
-- | played. It is what the queue does with what it has played, so it is
-- | on the queue and not in the player bar.
consumeButton :: forall m. State -> H.ComponentHTML Action () m
consumeButton st =
  HH.button
    [ classes ([ "mode", "consume" ] <> (if on then [ "on" ] else []))
    , HP.title (if on then "Consume is on: each track leaves the queue once it has played. Press to keep them." else "Consume is off: played tracks stay in the queue. Press to have each leave once it has played.")
    , HE.onClick \_ -> Command ("consume " <> (if on then "0" else "1"))
    ]
    [ icon "pacman" ]
  where
  on = st.status.consume

-- | Clear the queue, in two presses. MPD has no undo for `clear`, and a
-- | queue a room spent an evening building is one stray tap from gone, so
-- | the first press arms the button and says so, and only a second press
-- | within a few seconds clears.
clearButton :: forall m. State -> H.ComponentHTML Action () m
clearButton st =
  HH.button
    [ classes ([ "mode", "clear" ] <> (if armed then [ "armed" ] else []))
    , HP.disabled (st.status.queueLength == 0)
    , HP.title (if armed then "Press again to clear the queue" else "Clear the queue")
    , HE.onClick \_ -> ClearQueue
    ]
    [ HH.text (if armed then "Again to clear" else "Clear") ]
  where
  armed = isJust st.clearArmed

-- | The Queue view. The host's has two panes: the queue, with the
-- | YouTube field and the save-as field above it, and the playlists saved
-- | on the player, one of which can be open for editing (PlaylistView). A
-- | guest's is the queue alone, and only in party mode.
-- |
-- | The two panes are two different kinds of thing and are drawn as two:
-- | each sits in its own frame with its own colour and a heading that
-- | says what it is and what happens to a change made in it. The queue is
-- | what plays next and is gone when it is cleared. A playlist is a file
-- | on the player, and every edit to it is written as it is made.
queueView :: forall m. State -> Array (H.ComponentHTML Action () m)
queueView st = case st.role, st.pane of
  -- The lock is on this row in every pane.
  Host, PaneSaved -> [ PlaylistView.paneSwitch st [ RowView.lockButton st ], pane "saved" (PlaylistView.savedView st) ]
  -- An open playlist is framed in its own colour.
  Host, PaneEdit name ->
    [ PlaylistView.paneSwitch st [ RowView.lockButton st ]
    , HH.div [ classes [ "pane", "pane-saved" ], HP.style ("--tone:" <> Marks.tone (Marks.hueOf st name)) ] (PlaylistView.editView st name)
    ]
  Host, PaneSmart -> [ PlaylistView.paneSwitch st [ RowView.lockButton st ], pane "saved" (smartView st) ]
  Host, PaneQueue ->
    [ PlaylistView.paneSwitch st [ RowView.lockButton st, playingButton st, consumeButton st, clearButton st ]
    , HH.div [ cls "queuewide" ]
        [ deck st
        , pane "queue"
            ( [ PlaylistView.paneHead "list" "Queue"
                  ( if st.status.queueLength == 0 then "What plays next. Empty."
                    else "What plays next, top to bottom. Drag a row by its handle; tick rows to move or remove several. Only the button at the right of a row plays it. It is not saved anywhere until you save it as a playlist."
                  )
              ]
                <> youtubeForm st
                <> PlaylistView.saveForm st
                <> (if null st.queue then [] else [ RowView.bulk st (length st.queue) true ])
                <> [ queueList ] <> key
            )
        ]
    ]
  Guest, _ ->
    [ if partyOn st then
        HH.p [ cls "note" ]
          [ HH.text ("Vote a track off and it goes when " <> show (vetoLimit st) <> " people agree. One vote each.") ]
      else HH.text ""
    , queueList
    ]
      <> key
  where
  key = if null st.queue then [] else [ glyphKey ]
  pane kind = HH.div [ classes [ "pane", "pane-" <> kind ] ]
  queueList =
    if null st.queue then HH.p [ cls "empty" ] [ HH.text "The queue is empty. Add something from the library or pick a station." ]
    else
      HH.ul
        ( [ classes ([ "list" ] <> (if isJust st.drag then [ "dragging" ] else [])) ]
            -- The height of the place of a row that is not drawn (Near).
            <> (if st.farPx > 0.0 then [ HP.style ("--far:" <> show st.farPx <> "px") ] else [])
        )
        (Array.mapWithIndex item st.queue)
  rowCount = length st.queue
  -- Where the player is. Everything before it has been played, which is
  -- what dims those rows, except a song still fading out in the room;
  -- with random on the order is not the order they were heard in, so
  -- nothing is dimmed.
  playing = st.status.song
  -- Where every row is drawn while one is dragged (Reorder.drawn).
  shape = drawn st.drag st.rowPicks
  -- A row of a long queue that is nowhere near the screen is drawn as
  -- its place only: the same row of the list with the same ref, so a
  -- drag measures it like any other, and nothing in it (Near). A row
  -- the room hears, the row that is playing and a row held by a drag
  -- are always drawn in full, wherever they are.
  item i s
    | Near.isFar st.near rowCount i && not (lifted shape i) && Just (fromMaybe i s.pos) /= playing && not (Array.any (\v -> Just v.id == s.id) st.voices) =
        HH.li
          ( [ HP.ref (rowRef i), classes [ "song", "far" ] ]
              <> maybe [] (\y -> [ HP.style y ]) (rowStyle shape i)
          )
          []
    | otherwise = fullItem i s
  fullItem i s =
    HH.li
      ( [ HP.ref (rowRef i)
        , classes
            ( [ "song" ]
                <> (if Just pos == playing then [ "current" ] else [])
                <> (if not st.status.random && playing /= Nothing && Just pos < playing && voice == Nothing then [ "past" ] else [])
                <> (if lifted shape i then [ "held" ] else [])
                <> (if isJust headAt then [ "playhead" ] else [])
                <> (case voice of
                      Just v | v.state == Going -> [ "going" ]
                      Just v | v.state == Coming -> [ "coming" ]
                      _ -> []
                   )
            )
        ]
          -- The style is left off entirely for a row that is not moving,
          -- which is almost all of them: a pointer event redraws the whole
          -- list, and a queue of a few hundred makes the difference between
          -- one attribute to compare per row and none worth having.
          <> ( case styles of
                 [] -> []
                 _ -> [ HP.style (joinWith ";" styles) ]
             )
      )
      ( ( if st.role == Host then
            [ HH.button
                [ cls "grip"
                , HP.title "Drag to reorder, or focus and use the arrow keys. A ticked row takes the other ticked rows with it."
                , HE.handler (EventType "pointerdown") (GrabRow i)
                , HE.onKeyDown (GripKey pos)
                ]
                [ icon "grip" ]
            , RowView.tick st i
            , RowView.marks st s.file
            ]
          else []
        )
          <> [ rowBody ]
          <> RowView.sound st (if i > 0 then Array.index st.queue (i - 1) else Nothing) s
          <> [ gradeBadge s, HH.span [ cls "time" ] [ HH.text (if s.duration > 0.0 then Mpd.clock s.duration else "") ] ]
          <> (if partyOn st then [ vetoButton st s ] else [])
          <> boostButton st i s
          <>
            ( if st.role == Host then
                [ HH.button [ cls "ghost icon-btn", HP.title "Remove from the queue", HE.onClick \_ -> DeletePos i ] [ iconSized "sm" "x" ]
                -- The one thing on a row that plays it, apart from the
                -- rest at the far right.
                , RowView.playButton st "Play this track now" (PlayPos pos)
                ]
              else []
            )
      )
    where
    styles =
      maybe [] pure (rowStyle shape i)
        <> maybe [] (\p -> [ "--at:" <> show p <> "%" ]) headAt
        <> maybe [] (\v -> [ "--gain:" <> show (gainOf v) ]) voice
    -- Where the playhead is in this row, as a share of the row's width.
    --
    -- With the deck carrying the sound, every song the room hears has
    -- one, where the deck says the room is in it: during a crossfade the
    -- song going and the song coming both have one, the one going fading
    -- as its sound does, the one coming brightening, whatever rows they
    -- are on and with shuffle on or off. The same song heard twice (a
    -- skip back to its start) shows where the one coming is.
    voice =
      Array.find (\v -> Just v.id == s.id) (Array.filter (\v -> v.state /= Going) st.voices <> Array.filter (\v -> v.state == Going) st.voices)
    fromVoice = case voice of
      Just v | v.duration > 0.0 -> Just (clamp 0.0 100.0 (v.elapsed / v.duration * 100.0))
      _ -> Nothing
    -- Without the deck (no sound output, or seamless off), the row
    -- that is playing has one. So does the row after it while MPD is
    -- crossfading into it: for the last `xfade` seconds of a track the
    -- next one is already sounding, and its playhead starts from the
    -- left as the first one's reaches the right. With shuffle on the
    -- next track is not the next row, so only the playing row has one.
    left = st.status.duration - st.status.elapsed
    fading = toNumber st.status.xfade
    headAt
      | not (null st.voices) = fromVoice
      | Just pos == playing && st.status.duration > 0.0 =
          Just (clamp 0.0 100.0 (st.status.elapsed / st.status.duration * 100.0))
      | Just (pos - 1) == playing && not st.status.random && st.status.state == Playing
          && fading > 0.0
          && st.status.duration > 0.0
          && left < fading
          && s.duration > 0.0 =
          Just (clamp 0.0 100.0 ((fading - left) / s.duration * 100.0))
      | otherwise = Nothing
    -- The queue arrives in order, so the index is the position. Pos from
    -- MPD is used when it is there and the index covers a reply that
    -- left it out.
    pos = fromMaybe i s.pos
    -- The words do not play the track. On the host's page a press on
    -- them ticks the row (RowView).
    rowBody =
      if st.role == Host then RowView.body i rowInner
      else HH.div [ cls "grow words" ] rowInner
    rowInner = RowView.words (Facts.factOf st s.file) s (maybe "" (\w -> "added by " <> w) (whoAdded st s.file))

-- | A sound's loudness, 0 to 1, as its fade has brought it: equal power,
-- | as the deck crossfades.
gainOf :: Voice -> Number
gainOf v =
  let
    p = if v.fade > 0.0 then clamp 0.0 1.0 (1.0 - v.left / v.fade) else 1.0
  in
    case v.state of
      Going -> Number.cos (Number.pi / 2.0 * p)
      Coming -> Number.sin (Number.pi / 2.0 * p)
      Steady -> 1.0

-- | A YouTube video or playlist link to fetch into the library and queue,
-- | on the host page of a host built with services.nixtune.youtube. The
-- | field stays as typed while the request runs and empties once anything
-- | from it is queued; the line under it is the last thing the helper
-- | said.
youtubeForm :: forall m. State -> Array (H.ComponentHTML Action () m)
youtubeForm st =
  if st.role /= Host || isNothing (st.caps >>= _.youtubePath) then []
  else
    [ HH.div [ cls "libtop" ]
        [ HH.form [ cls "search", HE.onSubmit YtSubmit ]
            [ HH.input
                [ HP.type_ HP.InputUrl
                , HP.placeholder "YouTube video or playlist link to add to the queue"
                , HP.value st.ytText
                , HP.disabled st.ytBusy
                , HE.onValueInput YtText
                ]
            , HH.button
                [ HP.type_ HP.ButtonSubmit
                , HP.disabled (st.ytBusy || st.ytText == "" || not (maybe false _.ready st.ytLink))
                ]
                [ HH.text (if st.ytBusy then "Fetching…" else "Fetch") ]
            ]
        ]
    ]
      <> maybe [] (\note -> [ HH.p [ cls "note" ] [ HH.text note ] ]) st.ytNote

-- | The veto button and its tally. One vote per browser: a browser that
-- | has already voted sees the count and a disabled button, because the
-- | honest thing to show is that its vote is in, not a button that does
-- | nothing.
vetoButton :: forall m. State -> Mpd.Song -> H.ComponentHTML Action () m
vetoButton st s =
  HH.button
    [ classes ([ "veto" ] <> (if mine then [ "mine" ] else []) <> (if cast > 0 then [ "some" ] else []))
    , HP.disabled mine
    , HP.title title
    , HE.onClick \_ -> Veto s.file s.id
    ]
    [ iconSized "sm" "down", HH.span_ [ HH.text (show cast <> "/" <> show limit) ] ]
  where
  voters = votersAgainst st s.file
  cast = length voters
  limit = vetoLimit st
  mine = elem st.nickname voters
  title =
    if mine then "You voted against this: " <> show cast <> " of " <> show limit
    else "Vote against this track"

-- | A guest's boost, on a track that is waiting to be played: it plays
-- | next (Party). Drawn only where the host allows boosts, and not on the
-- | track playing or on those already played.
boostButton :: forall m. State -> Int -> Mpd.Song -> Array (H.ComponentHTML Action () m)
boostButton st i s = case s.id, st.status.song of
  Just id, Just cur | Party.boostOn st && i > cur ->
    [ HH.button
        [ cls "veto boost"
        , HP.title "Play this next. One boost at a time; another comes back after a while."
        , HE.onClick \_ -> Boost s.file id
        ]
        [ HH.span_ [ HH.text "Next" ] ]
    ]
  _, _ -> []

radioView :: forall m. Array Station -> Array (H.ComponentHTML Action () m)
radioView stations =
  [ HH.ul [ cls "list" ] (map station stations) ]
  where
  station s =
    HH.li [ cls "song" ]
      [ HH.button [ cls "grow", HE.onClick \_ -> PlayStation s ]
          [ HH.div [ cls "title" ] [ HH.text s.name ]
          , HH.div [ cls "line" ] [ HH.text s.url ]
          ]
      ]

qrView :: forall m. State -> Array (H.ComponentHTML Action () m)
qrView st =
  [ HH.div [ cls "qr" ]
      [ HH.img [ HP.src "qr.svg", HP.alt "QR code for the guest page" ]
      , HH.p [ cls "url" ] [ HH.text (maybe "" _.publicUrl st.caps) ]
      , HH.p [ cls "note" ] [ HH.text "Anyone who scans this gets the guest page: now playing, and the library to add from." ]
      ]
  ]

-- | The notice at the foot of the page. A press takes it away; one
-- | about a single request goes by itself after a few seconds
-- | (Main.fault).
errorView :: forall w. Maybe String -> HH.HTML w Action
errorView = case _ of
  Just e ->
    HH.p [ cls "error", HP.title "Press to dismiss", HE.onClick \_ -> DismissError ]
      [ HH.span [ cls "error-text" ] [ HH.text e ], HH.span [ cls "error-x" ] [ iconSized "sm" "x" ] ]
  Nothing -> HH.text ""