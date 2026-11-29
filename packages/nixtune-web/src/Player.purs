-- | The host's player: what is playing, where in it, the transport, the
-- | playback switches and the level, in one frame pinned to the bottom of
-- | every view. There is no Now playing view on the host page. Everything
-- | it held is here, so nothing about the player depends on which view is
-- | open.
-- |
-- | THE FIVE GROUPS, and what happens to each as the bar narrows.
-- |
-- |   now        the record, the title, the artist and album, and what the
-- |              DAC is being fed. The record is the cover as a square
-- |              sleeve with the disc standing out of its side. While
-- |              something plays the disc slides further out and its
-- |              label turns; while nothing does it slides back and
-- |              stops where it was. The half of the disc out of the
-- |              sleeve blurs as the track plays, a sweep from the top
-- |              round to the bottom (Page.record). The title and the
-- |              artist and album are an LED display (Led).
-- |   seek       elapsed, the position, the length. Always drawn.
-- |   transport  previous, play or pause, next. Always drawn. Previous
-- |              and next skip on a press and scrub while held.
-- |   switches   shuffle, repeat, single, consume and Kissaten mode.
-- |   fades      Kissaten mode's crossfade knob, glide key and the
-- |              glide's window, only while the mode is on.
-- |   level      mute and the slider; the typed field and the steppers
-- |              join them where there is room.
-- |
-- | A wide screen shows them all. A narrow one shows the first three and
-- | ONE of the others, chosen by the small tabs beside the
-- | transport, because five switches and a slider do not fit across a
-- | phone at a size a thumb can hit. index.html does the arranging; this
-- | module draws every group every time and marks which tab is up.
-- |
-- | WHERE THE LEVEL SITS. On a phone the transport is the bottom row and
-- | the level is two rows above it. As a home-screen app the bottom of
-- | the page is where the system's own swipe-up gesture lives, and a
-- | slider there was fighting it. Three large buttons survive that edge;
-- | a drag does not.
-- |
-- | THE LEVEL AND THE POSITION DO NOT LOOK ALIKE. The position is a thin
-- | line in the accent colour with a round thumb. The level is a wedge
-- | that thickens to the right, in the text colour, with a tall bar for a
-- | thumb. Both are range inputs, so a drag, a tap and the arrow keys
-- | work on each with no geometry arithmetic and no FFI.
-- |
-- | NOTHING HERE CUTS. Play, pause, previous, next and a seek are sent as
-- | Transport, SkipClick and CommitSeek, which Main passes through
-- | Net.softly to the deck, which crossfades them (or fades a pause to
-- | silence). The switches are sent as Command, bare, because none of
-- | them changes what is audible at the moment it is pressed.
-- |
-- | A CHANGE OF TRACK is shown over the crossfade that carries it: the
-- | record turns into the next one and the display's cells flap over to
-- | the new title, both in the time the deck says the crossfade takes.
-- |
-- | The level's minimum is volumeFloor and not zero. Zero belongs to the
-- | mute button alone: the left edge of a range input is its minimum, and
-- | a thumb aimed at mute and landing a few pixels right once silenced
-- | the room.
module Player
  ( playerBar
  , seekRow
  , qualityBadges
  , record
  , display
  ) where

import Prelude

import Art (artUrl)
import Data.Array as Array
import Data.Int (toNumber)
import Data.Int as Int
import Data.Number as Number
import Data.String (joinWith)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Glides (glidePoints, glideTitle)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Mpd (PlayState(..))
import Mpd as Mpd
import Types
  ( Action(..)
  , BarTab(..)
  , Morph
  , Role(..)
  , State
  , isStream
  , kissFades
  , kissStop
  , maxVolumeOf
  , shownVolume
  , soundingVolume
  , volumeFloor
  , volumeStep
  )
import Led (ledMorph, ledText)
import Ui (classes, cls, gradeBadge, icon, iconSized)
import Web.Event.Event (EventType(..))
import Web.UIEvent.KeyboardEvent as KE

playerBar :: forall m. State -> H.ComponentHTML Action () m
playerBar st =
  HH.div [ classes ([ "playerbar", tabClass ] <> (if st.albumMode then [ "kissaten" ] else [])) ]
    [ nowBlock st
    , seekRow st
    , tabs st
    , transport st
    , HH.div [ cls "pb-aux" ]
        ([ switches st ] <> (if st.albumMode then [ fades st ] else []) <> [ level st ])
    ]
  where
  tabClass = case st.barTab of
    TabModes -> "tab-modes"
    TabKiss | st.albumMode -> "tab-kiss"
    _ -> "tab-volume"

-- | Kissaten mode's controls, in the bar beside the switches while the
-- | mode is on: a knob with a key in its middle, a small display, and
-- | the glide's window.
-- |
-- | THE KNOB is how long a crossfade takes: a skip, a seek, a new queue,
-- | and one track's end running into the next, all in equal power. It
-- | has stops and rests nowhere between them (Types.kissFades): close
-- | together at the short end and further apart toward the long end. It
-- | is a range input over the stops with a dial drawn under it, so a
-- | drag, a tap and the arrow keys all move it one stop at a time. The
-- | seconds are in the glass beside it.
-- |
-- | THE KEY IN ITS MIDDLE steps to the next glide: how the level moves
-- | when it is changed (sneak, straight, ease, settle, linger, Glides).
-- |
-- | THE WINDOW shows the glide, level against time, with its name. The
-- | light behind the fader has the same outline and changes with it.
fades :: forall m. State -> H.ComponentHTML Action () m
fades st =
  HH.div [ cls "pb-kiss" ]
    [ HH.div [ cls "knob" ]
        [ HH.span [ cls "dial", HP.style ("--turn:" <> show turn <> "deg") ] [ HH.span [ cls "tick" ] [] ]
        , HH.input
            [ HP.type_ HP.InputRange
            , HP.min 0.0
            , HP.max (toNumber last)
            , HP.step (HP.Step 1.0)
            , HP.value (show stop)
            , HP.title ("Crossfade: " <> seconds <> " seconds. Drag, or use the arrow keys.")
            , HE.onValueInput SetKissFade
            ]
        , HH.button
            [ cls "hub"
            , HP.title ("How the level moves: " <> glideTitle st.kiss.glide <> ". Press for the next.")
            , HE.onClick \_ -> CycleGlide
            ]
            [ iconSized "sm" "blend" ]
        ]
    , HH.span [ cls "reading" ] [ HH.text seconds ]
    , HH.button
        [ cls "curve"
        , HP.title ("How the level moves when it is changed: " <> glideTitle st.kiss.glide <> ". Press for the next.")
        , HE.onClick \_ -> CycleGlide
        ]
        [ HH.span [ cls "trace", HP.style ("clip-path:polygon(" <> outline <> ")") ] []
        , HH.span [ cls "name" ] [ HH.text st.kiss.glide ]
        ]
    ]
  where
  last = Array.length kissFades - 1
  stop = kissStop st.kiss.fade
  turn = -135.0 + 270.0 * toNumber stop / toNumber (max 1 last)
  seconds =
    let
      whole = st.kiss.fade / 1000
      part = (st.kiss.fade `mod` 1000) / 10
    in
      show whole <> (if part == 0 then "" else "." <> (if part `mod` 10 == 0 then show (part / 10) else show part))
  point p = show (p.x * 100.0) <> "% " <> show ((1.0 - p.y) * 100.0) <> "%"
  outline = joinWith "," ([ "0% 100%" ] <> map point (glidePoints st.kiss.glide) <> [ "100% 100%" ])

-- | What is playing: the record (Page.record), a plain black sleeve when
-- | the library has no cover, so the text beside it never shifts; the
-- | title; the artist and album; and what the DAC is being fed. While the
-- | track changes, the record and the display turn from the old one into
-- | the new over the crossfade (Types.Morph).
nowBlock :: forall m. State -> H.ComponentHTML Action () m
nowBlock st =
  HH.div [ cls "pb-now" ]
    [ record "" st
    , HH.div [ cls "pb-text" ]
        [ HH.div [ cls "pb-title", HP.title title ] [ display st _.title title ]
        , HH.div [ cls "pb-line", HP.title line ] [ display st _.line line ]
        ]
    , case qualityBadges st of
        [] -> HH.text ""
        bs -> HH.div [ cls "fmts" ] bs
    ]
  where
  title = maybe "Nothing queued" Mpd.songTitle st.current
  line = case st.current of
    Just s -> Mpd.songLine s
    Nothing -> if st.status.queueLength == 0 then "Add something from the library" else ""

-- | Text in the player's display: as it stands, or while the track
-- | changes, turning from what the display said before (the part of the
-- | change given) into it.
display :: forall w i. State -> (Morph -> String) -> String -> HH.HTML w i
display st from now = case st.morph of
  Just m -> ledMorph { from: from m, to: now, ms: m.ms, seed: m.key }
  Nothing -> ledText now

-- | The record: the cover as a square sleeve with the disc standing out
-- | of its side, the label turning while something plays. The half of
-- | the disc out of the sleeve blurs as the track plays, swept from the
-- | top round to the bottom, so how far the blur has gone round is how
-- | far the track has gone. While the track changes the old cover and the
-- | old blur fade out over the new ones, in the time the crossfade takes.
-- | The extra class makes the big one beside the queue.
record :: forall m. String -> State -> H.ComponentHTML Action () m
record size st =
  HH.div [ classes ([ "jacket" ] <> (if size == "" then [] else [ size ]) <> (if st.status.state == Playing then [ "turning" ] else [])) ]
    -- The record first, so the sleeve is drawn over it.
    [ HH.div [ cls "disc" ]
        [ HH.div [ classes ([ "label" ] <> (if cover == Nothing then [ "blank" ] else [])) ]
            ( (case cover of
                  Just url -> [ HH.img [ HP.src url, HP.alt "" ] ]
                  Nothing -> []
              )
                <> going (\ms url -> HH.img [ cls "going", HP.src url, HP.alt "", fadeStyle ms ])
            )
        , HH.div [ classes ([ "haze" ] <> (if changing then [ "fresh" ] else [])), HP.style ("--sweep:" <> show sweep <> "deg") ] []
        , case st.morph of
            Just m -> HH.div [ classes [ "haze", "going" ], HP.style ("--sweep:" <> show (180.0 * m.sweep) <> "deg;" <> fadeCss m.ms) ] []
            Nothing -> HH.text ""
        , HH.div [ cls "spindle" ] []
        ]
    , HH.div [ cls "sleeve-box" ]
        ( [ case cover of
              Just url -> HH.img [ cls "sleeve", HP.src url, HP.alt "", HE.onError \_ -> ArtMissing ]
              Nothing -> HH.div [ cls "sleeve blank" ] [ icon "disc" ]
          ]
            <> going (\ms url -> HH.img [ classes [ "sleeve", "going" ], HP.src url, HP.alt "", fadeStyle ms ])
        )
    ]
  where
  cover = artUrl st
  changing = case st.morph of
    Just _ -> true
    Nothing -> false
  -- The old cover, while the track changes and it was a different one.
  going :: forall w i. (Int -> String -> HH.HTML w i) -> Array (HH.HTML w i)
  going draw = case st.morph of
    Just m | Just url <- m.art, m.art /= cover -> [ draw m.ms url ]
    _ -> []
  fadeStyle :: forall r i. Int -> HH.IProp (style :: String | r) i
  fadeStyle ms = HP.style (fadeCss ms)
  fadeCss ms = "animation-duration:" <> show ms <> "ms"
  s = st.status
  sweep =
    if s.duration > 0.0 && s.state /= Stopped then 180.0 * clamp 0.0 1.0 (s.elapsed / s.duration)
    else 0.0

-- | What the DAC is being fed, while something plays: what the file is,
-- | then the depth and rate the decoder is producing, then the bit rate
-- | for a stream, which is the only figure a stream has.
qualityBadges :: forall w i. State -> Array (HH.HTML w i)
qualityBadges st = case st.current of
  Nothing -> []
  Just song ->
    [ gradeBadge (song { format = Nothing }) ]
      <> maybe [] (\r -> [ HH.span [ cls "fmt rate", HP.title "What the decoder is producing right now" ] [ HH.text r ] ]) rate
      <> maybe [] (\b -> [ HH.span [ cls "fmt rate" ] [ HH.text (show b <> " kbps") ] ]) kbps
  where
  rate = st.status.audio >>= Mpd.streamFormat
  -- Printed for a stream, where there is no file to name and no fixed
  -- depth; for a local file the depth and rate above say more.
  kbps = case st.current of
    Just s | isStream s.file -> st.status.bitrate
    _ -> Nothing

-- | The two tabs a narrow screen chooses between the level and the
-- | switches with. Hidden where both fit.
tabs :: forall m. State -> H.ComponentHTML Action () m
tabs st =
  HH.div [ cls "pb-tabs" ]
    ( [ tab TabVolume "level" "Show the level"
      , tab TabModes "sliders" "Show shuffle, repeat, single, consume and Kissaten mode"
      ]
        <> (if st.albumMode then [ tab TabKiss "blend" "Show the fade time and the fade's shape" ] else [])
    )
  where
  shownTab = if st.barTab == TabKiss && not st.albumMode then TabVolume else st.barTab
  tab t glyph title =
    HH.button
      [ classes ([ "pb-tab" ] <> (if shownTab == t then [ "on" ] else []))
      , HP.title title
      , HE.onClick \_ -> SetBarTab t
      ]
      [ iconSized "sm" glyph ]

-- | Previous, play or pause, next.
-- |
-- | Previous and next do two things. A press skips. A press held past
-- | holdDelayMs scrubs through the track for as long as it is held, and
-- | then skips nothing when it is let go. The pointer handlers start and
-- | end the hold; the click that the browser sends after a release is
-- | what skips, unless the hold scrubbed (Main: HoldStart, HoldEnd,
-- | SkipClick). A keyboard has no hold and gets the click alone, so
-- | Enter on either button skips as it always did.
transport :: forall m. State -> H.ComponentHTML Action () m
transport st =
  HH.div [ cls "pb-transport" ]
    [ skip (-1) "prev" "Previous. Hold to rewind."
    , HH.button
        [ cls "tr play"
        , HP.title playTitle
        , HE.onClick \_ -> Transport playPause
        ]
        [ iconSized "lg" playGlyph ]
    , skip 1 "next" "Next. Hold to fast forward."
    ]
  where
  skip dir glyph title =
    HH.button
      [ classes ([ "tr" ] <> (if scrubbing dir then [ "scrub" ] else []))
      , HP.title title
      , HE.handler (EventType "pointerdown") \_ -> HoldStart dir
      , HE.handler (EventType "pointerup") \_ -> HoldEnd
      , HE.handler (EventType "pointerleave") \_ -> HoldEnd
      , HE.handler (EventType "pointercancel") \_ -> HoldEnd
      , HE.onClick \_ -> SkipClick dir
      ]
      [ icon (if scrubbing dir then (if dir < 0 then "rew" else "ff") else glyph) ]
  scrubbing dir = case st.hold of
    Just h -> h.seeking && h.dir == dir
    Nothing -> false
  playPause = case st.status.state of
    Playing -> "pause 1"
    Paused -> "pause 0"
    Stopped -> "play"
  playGlyph = if st.status.state == Playing then "pause" else "play"
  playTitle = if st.status.state == Playing then "Pause" else "Play"

-- | The playback switches. Four are MPD's own state, which every page
-- | sees and any page can change. The fifth, Kissaten mode, is the
-- | deck's, and every page sees it too: it changes what an add from the
-- | library sends (Album), slows the level, lengthens the fades, and
-- | opens the fade controls.
-- |
-- | Consume is the open mouth: each track is eaten off the queue as it
-- | finishes.
switches :: forall m. State -> H.ComponentHTML Action () m
switches st =
  HH.div [ cls "pb-switches" ]
    [ mpd "shuffle" "Shuffle" "random" st.status.random
    , mpd "repeat" "Repeat the queue" "repeat" st.status.repeat
    , mpd "single" "Single: stop after this track, or repeat it when Repeat is on" "single" st.status.single
    , mpd "pacman" "Consume: each track leaves the queue once it has played" "consume" st.status.consume
    , HH.button
        [ classes ([ "sw" ] <> (if st.albumMode then [ "on" ] else []))
        , HP.title "Kissaten mode: adds from the library go in as whole albums, each track once, its best copy, in playing order; the level follows the fader slowly; and a change of track fades out and in. Its two knobs open above the bar."
        , HE.onClick \_ -> ToggleAlbumMode
        ]
        [ icon "album" ]
    ]
  where
  mpd glyph title command on =
    HH.button
      [ classes ([ "sw" ] <> (if on then [ "on" ] else []))
      , HP.title (title <> (if on then " (on)" else " (off)"))
      , HE.onClick \_ -> Command (command <> " " <> (if on then "0" else "1"))
      ]
      [ icon glyph ]

-- | Elapsed, the bar, and the length. For the host the bar seeks: the
-- | drag is held in seekDraft so the one-second tick does not move the
-- | thumb under the finger, and the position is sent once, on release.
-- | For a guest it is a plain bar on the Now playing card.
-- |
-- | The row is always drawn, with nothing to seek when nothing is
-- | playing, so the bar keeps one height and the view above it never
-- | jumps when a track starts. A stream has no length: its elapsed time
-- | counts up and the right-hand label says so.
seekRow :: forall m. State -> H.ComponentHTML Action () m
seekRow st =
  HH.div [ cls "progress" ]
    [ HH.span [ cls "clock" ] [ HH.text (Mpd.clock at) ]
    , if st.role == Host then
        HH.div [ cls "seek" ]
          [ HH.input
              [ HP.type_ HP.InputRange
              , HP.min 0.0
              , HP.max (if seekable then s.duration else 1.0)
              , HP.step (HP.Step 1.0)
              , HP.value (show (Int.round (if seekable then at else 0.0)))
              , HP.style ("--pct:" <> show pct <> "%")
              , HP.title "Position in the track"
              , HP.disabled (not seekable)
              , HE.onValueInput DragSeek
              , HE.onValueChange CommitSeek
              ]
          ]
      else
        HH.div [ cls "bar" ]
          [ HH.div [ cls "fill", HP.style ("width:" <> show pct <> "%") ] [] ]
    , HH.span [ cls "clock" ] [ HH.text right ]
    ]
  where
  s = st.status
  seekable = s.duration > 0.0 && s.state /= Stopped
  at = if s.state == Stopped then 0.0 else fromMaybe s.elapsed st.seekDraft
  pct = if seekable then clamp 0.0 100.0 (at / s.duration * 100.0) else 0.0
  streaming = case st.current of
    Just c -> isStream c.file
    Nothing -> false
  right
    | seekable = Mpd.clock s.duration
    | streaming && s.state /= Stopped = "live"
    | otherwise = Mpd.clock 0.0

-- | The level. A host with no mixer at all (the null output profile)
-- | gets an empty group here, and the bar's other groups keep their
-- | places.
level :: forall m. State -> H.ComponentHTML Action () m
level st = case shownVolume st of
  Nothing -> HH.div [ cls "pb-level none" ] []
  Just v ->
    let
      -- v is what was asked for and is where the cap sits. at is what
      -- is sounding: the wedge is lit up to it and the figures count
      -- it, so a change is seen creeping toward the cap.
      at = fromMaybe v (soundingVolume st)
      pct =
        if span > 0 then clamp 0.0 100.0 (toNumber (max volumeFloor at - volumeFloor) / toNumber span * 100.0)
        else 0.0
    in
      HH.div [ cls "pb-level" ]
        [ HH.button
            [ classes ([ "mute" ] <> (if v == 0 then [ "on" ] else []))
            , HP.title (if v == 0 then "Unmute" else "Mute")
            , HE.onClick \_ -> ToggleMute
            ]
            [ icon (if v == 0 then "mute" else "vol") ]
        -- --pct is set on the slot so the wedge drawn behind the input
        -- and the input itself read the same figure.
        , HH.div [ cls "slot", HP.style ("--pct:" <> show pct <> "%") ]
            [ HH.div [ cls "wedge", HP.style ("clip-path:polygon(" <> wedge <> ")") ] []
            , HH.div [ cls "ruler" ] (Array.mapMaybe mark decibels)
            , HH.input
                [ HP.type_ HP.InputRange
                , HP.min (toNumber volumeFloor)
                , HP.max (toNumber top)
                , HP.step (HP.Step 1.0)
                , HP.value (show (max volumeFloor v))
                , HP.title ("Volume: " <> show v)
                , HE.onValueInput SetVolume
                ]
            ]
        , HH.input
            [ cls "typed"
            , HP.type_ HP.InputNumber
            , HP.min 0.0
            , HP.max (toNumber top)
            , HP.step (HP.Step 1.0)
            -- While the field has focus it shows what is being typed, so
            -- a report from MPD landing between keystrokes cannot
            -- rewrite it.
            , HP.value (fromMaybe (show at) st.volText)
            , HP.title "Type a level"
            , HE.onFocus \_ -> VolumeFocus
            , HE.onValueInput VolumeText
            , HE.onKeyDown (KE.key >>> VolumeKey)
            , HE.onBlur \_ -> CommitVolume
            ]
        , HH.div [ cls "steps" ]
            [ HH.button
                [ HP.title ("Louder by " <> show volumeStep)
                , HP.disabled (v >= top)
                , HE.onClick \_ -> Nudge volumeStep
                ]
                [ iconSized "sm" "plus" ]
            , HH.button
                [ HP.title ("Quieter by " <> show volumeStep)
                , HP.disabled (v <= volumeFloor)
                , HE.onClick \_ -> Nudge (negate volumeStep)
                ]
                [ iconSized "sm" "minus" ]
            ]
        ]
  where
  top = maxVolumeOf st
  span = top - volumeFloor
  -- The light behind the fader. Its slot runs through the middle of
  -- it, and it widens to either side of the slot along the glide chosen
  -- in Kissaten mode, a straight taper otherwise. A tenth of the height
  -- is kept at the quiet end so the light has somewhere to start.
  shape = glidePoints (if st.albumMode then st.kiss.glide else "straight")
  half p = 5.0 + 45.0 * p.y
  upper p = show (p.x * 100.0) <> "% " <> show (50.0 - half p) <> "%"
  lower p = show (p.x * 100.0) <> "% " <> show (50.0 + half p) <> "%"
  wedge = joinWith "," (map upper shape <> map lower (Array.reverse shape))
  -- The ruler under the fader: a line at each of these levels below
  -- full, in decibels. MPD's scale is 10^(dB/60), so even steps of
  -- loudness crowd toward the loud end, which is what the lines show.
  -- No figures: the spacing is the information.
  decibels = [ 0, 3, 6, 9, 12, 15, 18, 24, 30, 36, 42, 48, 60 ]
  mark db =
    let
      level' = 100.0 * Number.pow 10.0 (negate (toNumber db) / 60.0)
      at = (level' - toNumber volumeFloor) / toNumber (max 1 span) * 100.0
    in
      if at < 0.0 || at > 100.0 then Nothing
      else Just (HH.span [ classes ([ "mark" ] <> (if db `mod` 6 == 0 then [ "major" ] else [])), HP.style ("left:" <> show at <> "%") ] [])