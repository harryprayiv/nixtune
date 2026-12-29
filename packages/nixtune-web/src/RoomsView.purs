-- | The Rooms view, drawn as a mixing board: one channel strip per
-- | declared room, from the last status that room's coordinator pushed
-- | and the level its deck last said; a master strip; the mixes that can
-- | be recalled; and the calibration of two rooms of a group. State in,
-- | markup out; Rooms performs what the controls name.
-- |
-- | A ZONE IS ONE LISTING. The rooms of a declared zone are drawn
-- | together in one frame, behind a strip of the zone's own: its title,
-- | whether it is whole or split, and ONE FADER that moves every room
-- | standing in it together, by the same number of decibels, the way
-- | the master does for a group. Each room's own fader, beside it in
-- | the frame, is that room's trim within the zone. Nobody forms a zone:
-- | its rooms follow its leader by themselves, after any restart. What
-- | the frame offers is to split it (two presses, since music stops)
-- | and to put it together again, and on a room's strip to take that
-- | room out of the zone or bring it back. A zone goes where its leader
-- | goes, so the leader's strip has the buttons that group the whole
-- | zone with another room, and a press on another strip that would
-- | move this room moves this room's zone.
-- |
-- | A STRIP, top to bottom: the room's name and what it is, its own
-- | fader, its timing in the group (the time its sound is taken to need
-- | to reach the focus room, which is how early it plays), and what it
-- | can be asked to do.
-- |
-- | THE MASTER is the level of the loudest room of this room's group,
-- | leader or follower, shown again on a strip of its own. Moving it
-- | moves every room of the group by the same number of decibels. It is
-- | on this view and nowhere else, so "the volume" anywhere else on the
-- | page is always one room's own.
-- |
-- | A MIX is a level for each room and the group's timings, recalled
-- | with one press: every room goes to its level over Kissaten mode's
-- | fade, along its glide. A mix is declared in Nix, for every browser,
-- | or saved in this one, which can show the declaration for it.
-- |
-- | EVERY STRIP SAYS WHAT THE ROOM IS, in one word, before anything it can
-- | be asked to do:
-- |
-- |   Leader      its music is playing in other rooms too
-- |   Follower    it is playing another room's music, in time with it
-- |   Alone       it is playing its own music to itself
-- |   Silent      its speaker is off, by request
-- |   Taken over  AirPlay or another renderer has its speaker
-- |
-- | and each button is one change of that, worded from the room this
-- | page was served by ("this room"):
-- |
-- |   on another room's row
-- |     Follow        this room becomes a follower of that room's group
-- |     Lead          that room becomes a follower of this room's group
-- |     Bring here    Follow, and that room then goes silent
-- |     Release       that room goes back to being alone
-- |     Silence       that room's speaker plays nothing (two presses)
-- |   on this room's row
-- |     Leave         this room goes back to being alone
-- |     Lead all      every other room becomes a follower of this one
-- |     Silence       this room's speaker plays nothing (two presses)
-- |-- |   on the row of a room whose speaker is its zone's
-- |     Lead zone     its queue plays in the zone for now: the zone's
-- |                   leader follows it, and the zone with it
-- |     Leave zone    it stands apart from its zone (two presses)
-- |   on the row of a room standing apart from its zone
-- |     Rejoin zone   it is part of its zone again
-- |   on a zone's own strip
-- |     Split         every room of the zone goes back to itself, by
-- |                   the zone's leader standing apart (two presses)
-- |     Re-form       the zone is put together again
-- |

-- | EVERY ROW HAS ITS ROOM'S OWN FADER, which talks to that room's deck:
-- | a room's level is its own, alone or in a group, and the rows together
-- | are the house's mixer.
-- |
-- | The focus is the room a group's timing is centred on. It is offered
-- | on the rows of the group this room is in, and the request goes to
-- | that group's leader, which is the coordinator that applies it.
-- |
-- | CALIBRATION is offered when this room is playing in a group. The
-- | listener stands in this room, picks one other room of the group, and
-- | moves the slider until the two rooms' clicks are heard as one. Two
-- | balls bounce with the clicks, each landing as its own room's click
-- | leaves its speakers: the other room's lands the slider's time before
-- | this room's, which is the time its sound takes to get here.
module RoomsView
  ( roomsView
  ) where

import Prelude

import Data.Array (null)
import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import DOM.HTML.Indexed.InputType (InputType(..))
import DOM.HTML.Indexed.StepValue (StepValue(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Caps (Zone)
import Rooms (apartOf, atHome, ballDelay, groupOf, headOf, here, linkOf, masterOf, mixOf, presetNix, sourceOf, standingOf, zoneMasterOf, zoneOf, zonesOf)
import Types (Action(..), Armed(..), RoomCal, RoomLink, RoomStatus, State, calLeast, calMost, clickMs)
import Ui (classes, cls, iconSized)

roomsView :: forall m. State -> Array (H.ComponentHTML Action () m)
roomsView st = case here st of
  Nothing -> [ HH.p [ cls "empty" ] [ HH.text "This player was built without multiroom." ] ]
  Just me ->
    [ HH.div [ cls "pane pane-rooms" ]
        [ HH.div [ cls "panehead" ]
            [ iconSized "sm" "rooms"
            , HH.div_
                [ HH.div [ cls "panetitle" ] [ HH.text "Rooms" ]
                , HH.div [ cls "panesub" ]
                    [ HH.text ("This room is " <> me <> ". Each strip is a room: what it is, its own level, and its timing in the group. The master is the group's loudest room, and moving it moves every room of the group together." <> (if null zones then "" else " A frame is a zone: rooms that play together by themselves, with one fader for all of them.")) ]
                ]
            ]
        , if null st.rooms then HH.p [ cls "empty" ] [ HH.text "Connecting to the rooms." ]
          else HH.div [ cls "board" ] (map zoneFrame zones <> map strip singles <> [ master me ])
        , presets
        , calibration me
        ]
    ]
    where
    -- This room first, then the rest by name.
    byName = Array.sortBy (\a b -> compare (a.name /= me) (b.name /= me) <> compare a.name b.name)
    -- The zones, this room's first; and the rooms declared in none.
    zones = Array.sortBy (\a b -> compare (not (Array.elem me a.rooms)) (not (Array.elem me b.rooms)) <> compare a.title b.title) (zonesOf st)
    singles = byName (Array.filter (\k -> not (isJust (zoneOf k.name st))) st.rooms)
    -- The room that is asked when this room's speaker is to go
    -- somewhere: this room, or its zone's leader.
    actor = headOf me st
    mine = linkOf me st >>= _.status
    -- The leader of the group this room is playing in, and what it says.
    group = map sourceOf mine
    leading = group >>= \g -> linkOf g st >>= _.status
    focusRoom = leading >>= _.focus
    mix = mixOf st

    -- A zone: its own strip, then its rooms', the leader's first, in
    -- one frame.
    zoneFrame :: Zone -> H.ComponentHTML Action () m
    zoneFrame z =
      let
        links = Array.sortBy (\a b -> compare (a.name /= z.leader) (b.name /= z.leader) <> compare a.name b.name)
          (Array.filter (\k -> Array.elem k.name z.rooms) st.rooms)
      in
        HH.div [ classes ([ "zone" ] <> (if apartOf z.leader st then [ "split" ] else [])) ]
          ([ zoneStrip z ] <> map strip links)

    -- The zone's own strip: its title and whether it is whole, its one
    -- fader, the rooms standing in it, what it is playing, and the one
    -- thing a zone can be asked: to be split, or put together.
    zoneStrip :: Zone -> H.ComponentHTML Action () m
    zoneStrip z =
      let
        split = apartOf z.leader st
        standing = standingOf z st
        leaderSays = linkOf z.leader st >>= _.status
        playing = leaderSays >>= _.rendering
        armed = map (\a -> a.room == z.leader && a.what == ToLeave) st.roomArmed == Just true
      in
        HH.div [ cls "strip zonestrip" ]
          [ HH.div [ cls "striphead" ]
              [ HH.div [ cls "stripname" ] [ HH.text z.title ]
              , HH.span [ classes [ "tag", "role", if split then "off" else "leader" ] ] [ HH.text (if split then "Split" else "Zone") ]
              , if isJust playing then HH.span [ cls "tag focus" ] [ HH.text "airplay" ] else HH.text ""
              ]
          , case zoneMasterOf z st of
              Just level ->
                HH.label [ cls "slot", HP.title ("The loudest room of " <> z.title <> ". Moving it moves every room standing in the zone by the same amount, so they keep their distances. A room's own fader is its trim.") ]
                  [ HH.input
                      [ cls "vfader"
                      , HP.type_ InputRange
                      , HP.min 0.0
                      , HP.max 100.0
                      , HP.step (Step 1.0)
                      , HP.value (show level)
                      , HE.onValueInput (RoomZoneMaster z.name)
                      , HE.onValueChange (\_ -> RoomMasterDone)
                      ]
                  , HH.span [ cls "slotnum" ] [ HH.text (show level) ]
                  ]
              Nothing -> HH.div [ cls "slot none" ] [ HH.span [ cls "slotnum" ] [ HH.text "no level" ] ]
          , HH.div [ cls "timing none" ] [ HH.span [ cls "timingnum" ] [ HH.text (if null standing then "-" else joinWith " + " standing) ] ]
          , HH.div [ cls "stripline", HP.title (zoneSays z leaderSays) ] [ HH.text (zoneSays z leaderSays) ]
          , HH.div [ cls "stripbtns" ]
              ( if not (isJust leaderSays) then []
                else if split then
                  [ btn "Re-form" ("Put " <> z.title <> " together again: its rooms go back to following " <> z.leader) (RoomAsk z.leader "zone rejoin") ]
                else
                  [ HH.button
                      [ classes ([ "mode", "clear" ] <> (if armed then [ "armed" ] else []))
                      , HP.title (if armed then "Press again to split " <> z.title else "Split " <> z.title <> ": every room of it goes back to its own music, until the zone is put together again. Kept through restarts.")
                      , HE.onClick \_ -> RoomZoneLeave z.leader
                      ]
                      [ HH.text (if armed then "Press again" else "Split") ]
                  ]
              )
          ]

    -- What a zone is doing, in a sentence, from what its leader says.
    zoneSays :: Zone -> Maybe RoomStatus -> String
    zoneSays z = case _ of
      Nothing -> "Its leader, " <> z.leader <> ", is not reachable. Its rooms wait for it."
      Just s
        | s.apart -> "Split. Its rooms are on their own until it is put together again."
        | isJust s.rendering -> "Playing what is sent to its AirPlay receiver" <> maybe "" (\n -> ", " <> n) z.airplay <> ", in every room."
        | s.intent == "following", Just src <- s.source ->
            if Array.elem src z.rooms then "Playing " <> src <> "'s queue for now. " <> z.leader <> " leads again when it is left to."
            else "Grouped with " <> src <> ", playing its music."
        | otherwise -> z.leader <> " leads, and its queue plays in every room." <> maybe "" (\n -> " AirPlay: " <> n <> ".") z.airplay

    -- One room, as a channel of the board, top to bottom: its name and
    -- what it is, its fader, its timing, and what it can be asked to do.
    strip :: RoomLink -> H.ComponentHTML Action () m
    strip k =
      HH.div [ classes ([ "strip" ] <> (if k.name == me then [ "mine" ] else []) <> (if Array.elem k.name mix then [ "inmix" ] else []) <> (if isJust k.status then [] else [ "past" ]) <> (if outOfZone k then [ "apart" ] else [])) ]
        [ HH.div [ cls "striphead" ]
            [ HH.div [ cls "stripname" ] [ HH.text k.name ]
            , maybe (HH.span [ classes [ "tag", "role", "off" ] ] [ HH.text "Away" ]) (\s -> HH.span [ classes [ "tag", "role", roleClass s ] ] [ HH.text (role s) ]) k.status
            , if focusRoom == Just k.name && Array.elem k.name mix then HH.span [ cls "tag focus" ] [ HH.text "focus" ] else HH.text ""
            , if outOfZone k then HH.span [ cls "tag apart" ] [ HH.text "apart" ] else HH.text ""
            ]
        , fader k
        , timing k
        , HH.div [ cls "stripline", HP.title (maybe "Not reachable. Trying again every few seconds." describe k.status) ]
            [ HH.text (maybe "Not reachable." describe k.status) ]
        , case k.note of
            Just n -> HH.div [ cls "stripline warn" ] [ HH.text n ]
            Nothing -> HH.text ""
        , HH.div [ cls "stripbtns" ] (maybe [] (buttons k) k.status)
        ]

    -- The room's own level, on its own deck. Shown once the deck has
    -- said where the level is.
    fader :: RoomLink -> H.ComponentHTML Action () m
    fader k = case k.level of
      Just level | k.deckReady ->
        let
          shown = fromMaybe level k.wanted
        in
          HH.label [ cls "slot", HP.title (k.name <> "'s own level") ]
            [ HH.input
                [ cls "vfader"
                , HP.type_ InputRange
                , HP.min 0.0
                , HP.max 100.0
                , HP.step (Step 1.0)
                , HP.value (show shown)
                , HE.onValueInput (RoomLevel k.name)
                , HE.onValueChange (\_ -> RoomLevelDone k.name)
                ]
            , HH.span [ cls "slotnum" ] [ HH.text (show shown) ]
            ]
      _ -> HH.div [ cls "slot none" ] [ HH.span [ cls "slotnum" ] [ HH.text "no level" ] ]

    -- The channel's timing: the time this room's sound takes to reach
    -- the listening spot in the focus room, which is how early it
    -- plays. Shown for the rooms of this room's group.
    timing :: RoomLink -> H.ComponentHTML Action () m
    timing k = case leading of
      Just s | Array.elem k.name mix, Just f <- s.focus ->
        let
          ms = maybe 0 _.ms (Array.find (\t -> t.room == k.name) s.travel)
        in
          if k.name == f then HH.div [ cls "timing" ] [ HH.span [ cls "timingnum", HP.title ("The group's timing is centred on " <> f <> ": the other rooms play early by their times, and this one last") ] [ HH.text "focus" ] ]
          else
            HH.div [ cls "timing", HP.title (k.name <> "'s sound is taken to reach " <> f <> " in this long, so it plays this much early") ]
              [ HH.button [ HP.title "One millisecond less", HE.onClick \_ -> RoomTiming k.name (-1) ] [ HH.text "-" ]
              , HH.span [ cls "timingnum" ] [ HH.text (show ms <> " ms") ]
              , HH.button [ HP.title "One millisecond more", HE.onClick \_ -> RoomTiming k.name 1 ] [ HH.text "+" ]
              ]
      _ -> HH.div [ cls "timing none" ] [ HH.span [ cls "timingnum" ] [ HH.text "-" ] ]

    -- The master: the loudest room of this room's group, shown again.
    master :: String -> H.ComponentHTML Action () m
    master _ =
      HH.div [ cls "strip master" ]
        [ HH.div [ cls "striphead" ]
            [ HH.div [ cls "stripname" ] [ HH.text "Master" ]
            , HH.span [ cls "tag" ] [ HH.text (if Array.length mix > 1 then show (Array.length mix) <> " rooms" else "this room") ]
            ]
        , case masterOf st of
            Just level ->
              HH.label [ cls "slot", HP.title "The loudest room of the group. Moving it moves every room of the group by the same amount, so they keep their distances." ]
                [ HH.input
                    [ cls "vfader"
                    , HP.type_ InputRange
                    , HP.min 0.0
                    , HP.max 100.0
                    , HP.step (Step 1.0)
                    , HP.value (show level)
                    , HE.onValueInput RoomMaster
                    , HE.onValueChange (\_ -> RoomMasterDone)
                    ]
                , HH.span [ cls "slotnum" ] [ HH.text (show level) ]
                ]
            Nothing -> HH.div [ cls "slot none" ] [ HH.span [ cls "slotnum" ] [ HH.text "no level" ] ]
        , HH.div [ cls "timing none" ] [ HH.span [ cls "timingnum" ] [ HH.text (joinWith " + " mix) ] ]
        ]

    -- The mixes that can be recalled: those declared in Nix, which every
    -- browser has, and those saved in this one.
    presets :: H.ComponentHTML Action () m
    presets =
      let
        declared = fromMaybe [] (st.caps >>= _.multiroom <#> _.presets)
        chip isDeclared p =
          HH.span [ cls "preset" ]
            ( [ HH.button
                  [ cls "recall"
                  , HP.title ("Take every room to this mix over " <> show st.kiss.fade <> " ms, along the " <> st.kiss.glide <> " glide: " <> joinWith ", " (map (\l -> l.room <> " " <> show l.level) p.levels))
                  , HE.onClick \_ -> RoomPresetRecall isDeclared p.name
                  ]
                  [ HH.text p.name ]
              ]
                <>
                  ( if isDeclared then []
                    else
                      [ HH.button [ HP.title "Show the declaration that makes this mix every browser's", HE.onClick \_ -> RoomPresetShow p.name ] [ HH.text "nix" ]
                      , HH.button [ HP.title ("Forget " <> p.name <> " in this browser"), HE.onClick \_ -> RoomPresetDrop p.name ] [ HH.text "x" ]
                      ]
                  )
            )
      in
        HH.div [ cls "presets" ]
          ( [ HH.div [ cls "panetitle" ] [ HH.text "Mixes" ]
            , HH.div [ cls "presetrow" ]
                ( map (chip true) declared <> map (chip false) st.roomPresets
                    <>
                      [ HH.span [ cls "preset new" ]
                          [ HH.input
                              [ HP.type_ InputText
                              , HP.placeholder "Name this mix"
                              , HP.value st.roomPresetName
                              , HE.onValueInput RoomPresetName
                              ]
                          , HH.button [ HP.title "Keep every room's level as it is now, and this group's timings, under this name, in this browser", HE.onClick \_ -> RoomPresetSave ] [ HH.text "Save" ]
                          ]
                      ]
                )
            ]
              <> case st.roomPresetShown >>= \n -> Array.find (\p -> p.name == n) st.roomPresets of
                Just p -> [ HH.pre [ cls "calnix" ] [ HH.text (presetNix p) ] ]
                Nothing -> []
          )

    -- A room that was asked to stand apart from a zone that is
    -- otherwise whole. In a zone that is split every room is on its
    -- own, and the frame says so once.
    outOfZone :: RoomLink -> Boolean
    outOfZone k = case zoneOf k.name st of
      Just z -> isJust k.status && not (apartOf z.leader st) && not (Array.elem k.name (standingOf z st))
      Nothing -> false

    -- "This room", or "this room's zone" when a press here moves the
    -- zone this room is in.
    us = if actor == me then "This room" else "This room's zone"

    buttons :: RoomLink -> RoomStatus -> Array (H.ComponentHTML Action () m)
    buttons k s
      -- A room whose speaker is its zone's goes where its leader goes,
      -- and refuses to be sent anywhere by itself. What it can be asked
      -- is to lead the zone for now, and to leave it.
      | atHome k.name st =
          ( case zoneOf k.name st of
              Just z | sourceOf s /= k.name || s.intent == "following" ->
                [ btn "Lead zone" (k.name <> "'s queue plays in " <> z.title <> " for now: " <> z.leader <> " follows it, and the zone with it") (RoomAsk z.leader ("follow " <> k.name)) ]
              _ -> []
          )
            <> focusButton k s
            <> [ leaveButton k.name ]
      | k.name == me =
          ( if s.intent == "following" then [ btn "Leave" "This room goes back to its own music" (RoomAsk me "own") ]
            else if s.intent == "silent" then [ btn "Speaker on" "This room plays its own music again" (RoomAsk me "own") ]
            else []
          )
            <> [ btn "Lead all" "Every other room becomes a follower of this one" RoomEverywhere ]
            <> focusButton k s
            <> rejoinButton k
            <> [ silenceButton k.name ]
      | otherwise =
          ( if group == Just (sourceOf s) || actor == sourceOf s then []
            else
              [ btn "Follow" (us <> " becomes a follower of " <> sourceOf s <> ", playing its music in time with it") (RoomAsk actor ("follow " <> sourceOf s)) ]
                <>
                  ( if atHome me st then []
                    else [ btn "Bring here" ("This room plays what " <> k.name <> " is playing, and " <> k.name <> " then goes silent") (RoomBring k.name) ]
                  )
          )
            <>
              ( if sourceOf s == fromMaybe me group || k.name == fromMaybe me group then []
                else [ btn "Lead" (k.name <> " becomes a follower of " <> fromMaybe me group <> leadsItsZone k) (RoomAsk k.name ("follow " <> fromMaybe me group)) ]
              )
            <> (if s.intent /= "own" then [ btn "Release" (k.name <> " goes back to its own music") (RoomAsk k.name "own") ] else [])
            <> focusButton k s
            <> rejoinButton k
            <> [ silenceButton k.name ]

    -- Said of a zone's leader: what is asked of it is asked of its zone.
    leadsItsZone :: RoomLink -> String
    leadsItsZone k = case zoneOf k.name st of
      Just z | z.leader == k.name && not (apartOf k.name st) -> ", and " <> z.title <> " with it"
      _ -> ""

    -- On the strip of a room that was asked to stand apart from its
    -- zone. A leader that stands apart has split the zone, and the
    -- zone's own strip puts it together.
    rejoinButton :: RoomLink -> Array (H.ComponentHTML Action () m)
    rejoinButton k = case zoneOf k.name st of
      Just z | apartOf k.name st && z.leader /= k.name ->
        [ btn "Rejoin zone" (k.name <> " is part of " <> z.title <> " again, following " <> z.leader) (RoomAsk k.name "zone rejoin") ]
      _ -> []

    leaveButton name =
      let
        armed = map (\a -> a.room == name && a.what == ToLeave) st.roomArmed == Just true
      in
        HH.button
          [ classes ([ "mode", "clear" ] <> (if armed then [ "armed" ] else []))
          , HP.title (if armed then "Press again to take " <> name <> " out of its zone" else "Take " <> name <> " out of its zone: it goes back to its own music, until it is asked to rejoin. Kept through restarts.")
          , HE.onClick \_ -> RoomZoneLeave name
          ]
          [ HH.text (if armed then "Press again" else "Leave zone") ]

    -- Offered on the rows of this room's group, and sent to its leader.
    focusButton k s = case group of
      Just g | sourceOf s == g && (not (null s.audience) || s.intent == "following" || hasAudience g) ->
        let
          focused = (linkOf g st >>= _.status >>= _.focus) == Just k.name
        in
          [ if focused then btn "Unpin focus" "Let the group's timing centre itself again" (RoomAsk g "unpin")
            else btn "Pin focus" ("Centre the group's timing on " <> k.name) (RoomAsk g ("pin " <> k.name))
          ]
      _ -> []
    hasAudience g = case linkOf g st >>= _.status of
      Just gs -> not (null gs.audience)
      Nothing -> false

    silenceButton name =
      let
        armed = map (\a -> a.room == name && a.what == ToSilence) st.roomArmed == Just true
      in
        HH.button
          [ classes ([ "mode", "clear" ] <> (if armed then [ "armed" ] else []))
          , HP.title (if armed then "Press again to silence " <> name else "Silence " <> name)
          , HE.onClick \_ -> RoomSilence name
          ]
          [ HH.text (if armed then "Press again" else "Silence") ]

    btn label title action =
      HH.button [ HP.title title, HE.onClick \_ -> action ] [ HH.text label ]

    -- Under the rows, when this room is playing in a group.
    calibration :: String -> H.ComponentHTML Action () m
    calibration here' =
      let
        others = Array.filter (_ /= here') (groupOf st)
      in
        if not (Array.elem here' (groupOf st)) || null others then HH.text ""
        else
          HH.div [ cls "roomcal" ]
            ( [ HH.div [ cls "panetitle" ] [ HH.text "Calibrate" ] ]
                <> case st.roomCal of
                  Nothing ->
                    [ HH.div [ cls "line" ]
                        [ HH.text ("Stand where you listen in " <> here' <> ". The music stops, and " <> here' <> " and the room you pick play a click instead. Move the slider until the two clicks are one.") ]
                    , HH.div [ cls "roombtns calpick" ]
                        (map (\o -> btn ("With " <> o) ("Line " <> o <> " up with " <> here' <> ", heard from " <> here') (RoomCalStart o)) others)
                    ]
                  Just c -> running here' c
            )

    running :: String -> RoomCal -> Array (H.ComponentHTML Action () m)
    running here' c =
      [ court here' c
      , HH.div [ cls "calrow" ]
          [ HH.button [ HP.title "One millisecond earlier", HE.onClick \_ -> RoomCalNudge (-1) ] [ HH.text "-1" ]
          , HH.input
              [ HP.type_ InputRange
              , HP.min (toNumber calLeast)
              , HP.max (toNumber calMost)
              , HP.step (Step 1.0)
              , HP.value (show c.travel)
              , HP.title (c.other <> "'s click leaves its speakers this long before " <> here' <> "'s")
              , HE.onValueInput RoomCalTravel
              ]
          , HH.button [ HP.title "One millisecond later", HE.onClick \_ -> RoomCalNudge 1 ] [ HH.text "+1" ]
          , HH.span [ cls "calnum" ] [ HH.text (show c.travel <> " ms") ]
          , HH.button [ cls "mode clear", HP.title "Back to the music", HE.onClick \_ -> RoomCalStop ] [ HH.text "Done" ]
          ]
      , HH.div [ cls "line" ]
          [ HH.text
              ( if c.travel >= 0 then
                  "When the two clicks are one, this is the time " <> c.other <> "'s sound takes to reach you here. Done puts it in force at once, until a room restarts. To keep it, declare it, the same on every room:"
                else
                  "Under zero means " <> here' <> "'s own sound is the late one, which a television or receiver on its output does. Measure again standing in " <> c.other <> ", then declare half the sum of the two numbers as the travel time both ways, and half their difference as the late room's outputDelay."
              )
          ]
      , HH.pre [ cls "calnix" ] [ HH.text ("services.nixtune.multiroom.acoustics." <> here' <> "." <> c.other <> " = " <> show (max 0 c.travel) <> ";") ]
      ]

    -- Two balls, one a room, each landing as its room's click leaves its
    -- speakers. A ball is set going afresh, in step with the leader's
    -- clock, whenever its key changes: when the clock is first known or
    -- found to have moved, and when the slider moves.
    court :: String -> RoomCal -> H.ComponentHTML Action () m
    court here' c = case c.offset of
      Nothing -> HH.div [ cls "court waiting" ] [ HH.text "Finding the leader's clock." ]
      Just offset ->
        HK.div [ cls "court" ]
          [ lane here' offset 0
          , lane c.other offset c.travel
          ]
      where
      lane name offset lead =
        Tuple (name <> "@" <> show c.stamp <> "@" <> show lead)
          ( HH.div [ cls "lane" ]
              [ HH.div [ cls "ball", HP.style ("animation-duration: " <> show clickMs <> "ms; animation-delay: " <> show (ballDelay c.stamp offset (toNumber lead)) <> "ms") ] []
              , HH.div [ cls "floor", HP.style ("animation-duration: " <> show clickMs <> "ms; animation-delay: " <> show (ballDelay c.stamp offset (toNumber lead)) <> "ms") ] []
              , HH.div [ cls "lanename" ] [ HH.text name ]
              ]
          )

-- | What a room is, in a word.
role :: RoomStatus -> String
role s = case s.path, s.intent of
  "interrupted", _ -> "Taken over"
  _, "following" -> "Follower"
  _, "silent" -> "Silent"
  _, _ | not (null s.audience) -> "Leader"
  _, _ -> "Alone"

roleClass :: RoomStatus -> String
roleClass s = case role s of
  "Leader" -> "leader"
  "Follower" -> "follower"
  "Alone" -> "alone"
  _ -> "off"

-- | A status, in a sentence.
describe :: RoomStatus -> String
describe s = joinWith " " (Array.filter (_ /= "") [ main, feeding, held, focus, clicks, stood ])
  where
  main = case s.path, s.intent, s.rendering of
    "interrupted", _, _ -> "Taken over by " <> interrupter (fromMaybe "" s.interruptedBy) <> ". It goes back to what it was doing when that stops."
    _, "following", _ -> "Playing " <> fromMaybe "another room" s.source <> "'s music, in time with it."
    _, "silent", Just by -> "Speaker off. " <> interrupter by <> " sent to its zone plays in the rooms it feeds."
    _, "silent", _ -> "Speaker off."
    -- A renderer for the group: its sound is on the room's stream in
    -- the place of the room's own music.
    _, _, Just by -> "Playing " <> interrupter by <> " sent to its zone, here and in every room it feeds."
    "own-server", _, _ -> "Playing its own music, which its followers hear too."
    _, _, _ -> "Playing its own music."
  feeding = if null s.audience then "" else "Followers: " <> joinWith ", " s.audience <> "."
  held = if null s.suspended then "" else "Holding a place for " <> joinWith ", " s.suspended <> "."
  focus = case s.focus of
    Just f | not (null s.audience) -> "Timing centred on " <> f <> "."
    _ -> ""
  clicks = case s.calibrating of
    Just c -> "Calibrating " <> c.room <> " against " <> c.focus <> "."
    Nothing -> ""
  stood = if s.apart then "Standing apart from its zone." else ""
  interrupter = case _ of
    "airplay" -> "AirPlay"
    "upnp" -> "UPnP"
    "foreign-sendspin" -> "another Sendspin server"
    other -> other
