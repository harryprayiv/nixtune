-- | The Rooms view: one row per declared room, drawn from the last
-- | status that room's coordinator pushed. State in, markup out; Rooms
-- | performs what the buttons name.
-- |
-- | The words on the buttons are from the point of view of the room this
-- | page was served by, which the view calls "this room":
-- |
-- |   on another room's row
-- |     Join          this room plays what that room is playing, with it
-- |     Bring here    the same, and that room then goes quiet
-- |     Send mine     that room plays what this room is playing
-- |     Release       that room goes back to its own music
-- |     Silence       that room's speaker plays nothing (two presses)
-- |   on this room's row
-- |     On its own    this room leaves whatever it was following
-- |     Everywhere    every other room plays what this room is playing
-- |     Silence       this room's speaker plays nothing (two presses)
-- |
-- | The focus is the room a group's timing is centred on. It is offered
-- | on the rows of the group this room is in, and the request goes to
-- | that group's source, which is the coordinator that applies it.
module RoomsView
  ( roomsView
  ) where

import Prelude

import Data.Array (null)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Rooms (here, linkOf, sourceOf)
import Types (Action(..), RoomLink, RoomStatus, State)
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
                    [ HH.text ("This room is " <> me <> ". Every row is what that room last reported, and every button is a request to one room. There is no controller in between.") ]
                ]
            ]
        , if null st.rooms then HH.p [ cls "empty" ] [ HH.text "Connecting to the rooms." ]
          else HH.ul [ cls "list rooms" ] (map row ordered)
        ]
    ]
    where
    -- This room first, then the rest by name.
    ordered = Array.sortBy (\a b -> compare (a.name /= me) (b.name /= me) <> compare a.name b.name) st.rooms
    mine = linkOf me st >>= _.status
    -- The room whose music this room is playing.
    group = map sourceOf mine
    row :: RoomLink -> H.ComponentHTML Action () m
    row k =
      HH.li [ classes ([ "song", "room" ] <> (if k.name == me then [ "current" ] else []) <> (if isJust k.status then [] else [ "past" ])) ]
        [ HH.div [ cls "grow" ]
            [ HH.div [ cls "title" ]
                [ HH.text k.name
                , if k.name == me then HH.span [ cls "tag" ] [ HH.text "this room" ] else HH.text ""
                , if map (_ == k.name) (group >>= \g -> linkOf g st >>= _.status >>= _.focus) == Just true then HH.span [ cls "tag focus" ] [ HH.text "focus" ] else HH.text ""
                ]
            , HH.div [ cls "line" ] [ HH.text (maybe "Not reachable. Trying again every few seconds." describe k.status) ]
            , case k.note of
                Just n -> HH.div [ cls "line warn" ] [ HH.text n ]
                Nothing -> HH.text ""
            ]
        , HH.div [ cls "roombtns" ] (maybe [] (buttons k) k.status)
        ]

    buttons :: RoomLink -> RoomStatus -> Array (H.ComponentHTML Action () m)
    buttons k s
      | k.name == me =
          ( if s.intent /= "own" then [ btn "On its own" "This room goes back to its own music" (RoomAsk me "own") ] else [] )
            <> [ btn "Everywhere" "Every other room plays what this room is playing" RoomEverywhere ]
            <> focusButton k s
            <> [ silenceButton k.name ]
      | otherwise =
          ( if group == Just (sourceOf s) then []
            else
              [ btn "Join" ("This room plays what " <> k.name <> " is playing, with it") (RoomAsk me ("follow " <> sourceOf s))
              , btn "Bring here" ("This room plays what " <> k.name <> " is playing, and " <> k.name <> " then goes quiet") (RoomBring k.name)
              ]
          )
            <>
              ( if sourceOf s == fromMaybe me group then []
                else [ btn "Send mine" (k.name <> " plays what this room is playing") (RoomAsk k.name ("follow " <> fromMaybe me group)) ]
              )
            <> (if s.intent /= "own" then [ btn "Release" (k.name <> " goes back to its own music") (RoomAsk k.name "own") ] else [])
            <> focusButton k s
            <> [ silenceButton k.name ]

    -- Offered on the rows of this room's group, and sent to its source.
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

-- | A status, in a sentence.
describe :: RoomStatus -> String
describe s = joinWith " " (Array.filter (_ /= "") [ main, feeding, held, focus ])
  where
  main = case s.path, s.intent of
    "interrupted", _ -> "Taken over by " <> interrupter (fromMaybe "" s.interruptedBy) <> ". It goes back to what it was doing when that stops."
    _, "following" -> "Playing " <> fromMaybe "another room" s.source <> "'s music, in time with it."
    _, "silent" -> "Speaker off."
    "own-server", _ -> "Playing its own music, as the source of a group."
    _, _ -> "On its own."
  feeding = if null s.audience then "" else "Feeding " <> joinWith ", " s.audience <> "."
  held = if null s.suspended then "" else "Holding a place for " <> joinWith ", " s.suspended <> "."
  focus = case s.focus of
    Just f | not (null s.audience) -> "Timing centred on " <> f <> "."
    _ -> ""
  interrupter = case _ of
    "airplay" -> "AirPlay"
    "upnp" -> "UPnP"
    "foreign-sendspin" -> "another Sendspin server"
    other -> other
