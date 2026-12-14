-- | The Rooms view: one row per declared room, drawn from the last
-- | status that room's coordinator pushed and the level its deck last
-- | said, and under the rows the calibration of two rooms of a group.
-- | State in, markup out; Rooms performs what the controls name.
-- |
-- | EVERY ROW SAYS WHAT THE ROOM IS, in one word, before anything it can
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
import Rooms (ballDelay, groupOf, here, linkOf, sourceOf)
import Types (Action(..), RoomCal, RoomLink, RoomStatus, State, calLeast, calMost, clickMs)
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
                    [ HH.text ("This room is " <> me <> ". A leader's music plays in its followers, in time. Every row is what that room last reported, every fader is that room's own level, and every button is a request to one room.") ]
                ]
            ]
        , if null st.rooms then HH.p [ cls "empty" ] [ HH.text "Connecting to the rooms." ]
          else HH.ul [ cls "list rooms" ] (map row ordered)
        , calibration me
        ]
    ]
    where
    -- This room first, then the rest by name.
    ordered = Array.sortBy (\a b -> compare (a.name /= me) (b.name /= me) <> compare a.name b.name) st.rooms
    mine = linkOf me st >>= _.status
    -- The leader of the group this room is playing in.
    group = map sourceOf mine
    row :: RoomLink -> H.ComponentHTML Action () m
    row k =
      HH.li [ classes ([ "song", "room" ] <> (if k.name == me then [ "current" ] else []) <> (if isJust k.status then [] else [ "past" ])) ]
        [ HH.div [ cls "grow" ]
            [ HH.div [ cls "title" ]
                [ HH.text k.name
                , maybe (HH.text "") (\s -> HH.span [ classes [ "tag", "role", roleClass s ] ] [ HH.text (role s) ]) k.status
                , if k.name == me then HH.span [ cls "tag" ] [ HH.text "this room" ] else HH.text ""
                , if map (_ == k.name) (group >>= \g -> linkOf g st >>= _.status >>= _.focus) == Just true then HH.span [ cls "tag focus" ] [ HH.text "focus" ] else HH.text ""
                ]
            , HH.div [ cls "line" ] [ HH.text (maybe "Not reachable. Trying again every few seconds." describe k.status) ]
            , case k.note of
                Just n -> HH.div [ cls "line warn" ] [ HH.text n ]
                Nothing -> HH.text ""
            ]
        , fader k
        , HH.div [ cls "roombtns" ] (maybe [] (buttons k) k.status)
        ]

    -- The room's own level, on its own deck. Shown once the deck has
    -- said where the level is.
    fader :: RoomLink -> H.ComponentHTML Action () m
    fader k = case k.level of
      Just level | k.deckReady ->
        let
          shown = fromMaybe level k.wanted
        in
          HH.label [ cls "roomlevel", HP.title (k.name <> "'s own level") ]
            [ HH.input
                [ HP.type_ InputRange
                , HP.min 0.0
                , HP.max 100.0
                , HP.step (Step 1.0)
                , HP.value (show shown)
                , HE.onValueInput (RoomLevel k.name)
                , HE.onValueChange (\_ -> RoomLevelDone k.name)
                ]
            , HH.span [ cls "roomlevelnum" ] [ HH.text (show shown) ]
            ]
      _ -> HH.text ""

    buttons :: RoomLink -> RoomStatus -> Array (H.ComponentHTML Action () m)
    buttons k s
      | k.name == me =
          ( if s.intent == "following" then [ btn "Leave" "This room goes back to its own music, alone" (RoomAsk me "own") ]
            else if s.intent == "silent" then [ btn "Speaker on" "This room plays its own music again" (RoomAsk me "own") ]
            else []
          )
            <> [ btn "Lead all" "Every other room becomes a follower of this one" RoomEverywhere ]
            <> focusButton k s
            <> [ silenceButton k.name ]
      | otherwise =
          ( if group == Just (sourceOf s) then []
            else
              [ btn "Follow" ("This room becomes a follower of " <> sourceOf s <> ", playing its music in time with it") (RoomAsk me ("follow " <> sourceOf s))
              , btn "Bring here" ("This room plays what " <> k.name <> " is playing, and " <> k.name <> " then goes silent") (RoomBring k.name)
              ]
          )
            <>
              ( if sourceOf s == fromMaybe me group then []
                else [ btn "Lead" (k.name <> " becomes a follower of " <> fromMaybe me group) (RoomAsk k.name ("follow " <> fromMaybe me group)) ]
              )
            <> (if s.intent /= "own" then [ btn "Release" (k.name <> " goes back to its own music, alone") (RoomAsk k.name "own") ] else [])
            <> focusButton k s
            <> [ silenceButton k.name ]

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
        armed = map _.room st.roomArmed == Just name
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
                  "When the two clicks are one, this is the time " <> c.other <> "'s sound takes to reach you here. Declare it, the same on every room:"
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
describe s = joinWith " " (Array.filter (_ /= "") [ main, feeding, held, focus, clicks ])
  where
  main = case s.path, s.intent of
    "interrupted", _ -> "Taken over by " <> interrupter (fromMaybe "" s.interruptedBy) <> ". It goes back to what it was doing when that stops."
    _, "following" -> "Playing " <> fromMaybe "another room" s.source <> "'s music, in time with it."
    _, "silent" -> "Speaker off."
    "own-server", _ -> "Playing its own music, which its followers hear too."
    _, _ -> "Playing its own music."
  feeding = if null s.audience then "" else "Followers: " <> joinWith ", " s.audience <> "."
  held = if null s.suspended then "" else "Holding a place for " <> joinWith ", " s.suspended <> "."
  focus = case s.focus of
    Just f | not (null s.audience) -> "Timing centred on " <> f <> "."
    _ -> ""
  clicks = case s.calibrating of
    Just c -> "Calibrating " <> c.room <> " against " <> c.focus <> "."
    Nothing -> ""
  interrupter = case _ of
    "airplay" -> "AirPlay"
    "upnp" -> "UPnP"
    "foreign-sendspin" -> "another Sendspin server"
    other -> other
