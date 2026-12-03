-- | What the rows of the queue and of an open playlist share: the tick
-- | box, the marks of the playlists a track is in, and the bar that
-- | acts on the ticked rows. State in, markup out.
-- |
-- | A row, left to right: the handle that moves it, its tick box, its
-- | words, and at the far right, apart from everything else, the button
-- | that plays it. The words do not play the track. A press on them
-- | ticks the row, so a thumb that lands on a row while scrolling
-- | changes nothing that can be heard.
module RowView
  ( tick
  , body
  , marks
  , bulk
  , playButton
  , lockButton
  ) where

import Prelude

import Data.Array (elem, length, null)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Marks as Marks
import Types (Action(..), State)
import Ui (classes, cls, iconSized)

-- | A row's tick box. The click is read with its shift key, which a
-- | change event does not carry.
tick :: forall m. State -> Int -> H.ComponentHTML Action () m
tick st i =
  HH.input
    [ HP.type_ HP.InputCheckbox
    , HP.checked (elem i st.rowPicks)
    , HP.title "Select. Shift click selects every row from the last one selected to this."
    , HP.style "flex:none;width:1.25rem;height:1.25rem;margin:0 .2rem;cursor:pointer"
    , HE.onClick (PickRow i)
    ]

-- | A row's words, which tick it.
body :: forall m. Int -> Array (H.ComponentHTML Action () m) -> H.ComponentHTML Action () m
body i = HH.div [ cls "grow", HP.style "cursor:default;min-width:0", HE.onClick (PickRow i) ]

-- | A bar for each saved playlist the file is in, in that playlist's
-- | colour.
marks :: forall w i. State -> String -> HH.HTML w i
marks st file =
  -- Always there, and never narrower than two bars, so the words of
  -- every row start in the same place whether or not it has any.
  HH.span [ HP.style "flex:none;display:flex;gap:2px;align-self:stretch;min-width:10px;padding:.3rem 0" ]
    ( map
        ( \n ->
            HH.span
              [ HP.title ("In the playlist " <> n)
              , HP.style ("width:4px;border-radius:2px;background:" <> Marks.tone (Marks.hueOf st n))
              ]
              []
        )
        (Marks.marksOf st file)
    )

-- | The play button at the far right of a row, apart from the rest.
playButton :: forall m. State -> String -> Action -> H.ComponentHTML Action () m
playButton st title action =
  HH.button
    [ cls "ghost icon-btn"
    , HP.disabled st.locked
    , HP.title (if st.locked then "Locked: nothing here changes what is playing" else title)
    , HP.style "flex:none;margin-left:.5rem;border-left:1px solid var(--line);border-radius:0 6px 6px 0;padding-left:.8rem"
    , HE.onClick \_ -> action
    ]
    [ iconSized "sm" "play" ]

-- | The lock on what is playing (Lock).
lockButton :: forall m. State -> H.ComponentHTML Action () m
lockButton st =
  HH.button
    [ classes ([ "mode" ] <> (if st.locked then [ "on" ] else []))
    , HP.title
        ( if st.locked then "Locked. Nothing on this page changes what is playing: no row starts a track, and skip, seek, clear and replace do nothing. Press to unlock."
          else "Lock what is playing, so a stray press cannot change the track"
        )
    , HE.onClick \_ -> ToggleLock
    ]
    [ HH.text (if st.locked then "Locked" else "Lock") ]

-- | The bar over a list: every row ticked or none, and with rows
-- | ticked, what can be done with them together. It stays at the top of
-- | the view while the list scrolls under it.
bulk :: forall m. State -> Int -> Boolean -> H.ComponentHTML Action () m
bulk st total queue =
  HH.div
    [ cls "row-actions"
    , HP.style "position:sticky;top:0;z-index:4;padding:.3rem .2rem;background:var(--tui-face, var(--bg));border-radius:8px"
    ]
    ( [ HH.button
          [ cls "ghost"
          , HP.disabled (total == 0)
          , HP.title (if all then "Select none" else "Select every row")
          , HE.onClick \_ -> if all then ClearRows else PickAllRows
          ]
          [ iconSized "sm" (if all then "x" else "check") ]
      , HH.span [ cls "count" ] [ HH.text (if n == 0 then "Tick rows to move or remove them together" else show n <> " selected") ]
      , HH.div [ cls "grow-space" ] []
      ]
        <>
          ( if n == 0 then []
            else
              -- With one row ticked, and a catalog to ask: the smart
              -- playlist builder, opened on tracks that mix with it
              -- (Smart.set, Rule.alike).
              ( case like of
                  Just file -> [ act "Similar" "Find tracks in a key and at a tempo that mix with this one" (SmartSet "like" file) ]
                  Nothing -> []
              )
                <> ( if queue then [ act "Play next" "Move the selected rows to just after the track that is playing" (MovePicked 0) ] else [] )
                <>
                  [ act "Top" "Move the selected rows to the top" (MovePicked (-2))
                  , act "Up" "Move the selected rows up one" (MovePicked (-1))
                  , act "Down" "Move the selected rows down one" (MovePicked 1)
                  , act "Bottom" "Move the selected rows to the bottom" (MovePicked 2)
                  , HH.button [ classes [ "mode", "clear" ], HP.title "Remove the selected rows", HE.onClick \_ -> RemovePicked ] [ HH.text "Remove" ]
                  , HH.button [ cls "ghost", HP.title "Clear the selection", HE.onClick \_ -> ClearRows ] [ HH.text "None" ]
                  ]
          )
    )
  where
  like =
    if n == 1 && isJust (st.caps >>= _.catalogPath) then
      Array.head st.rowPicks >>= Array.index (if queue then st.queue else st.plSongs) <#> _.file
    else Nothing
  n = length st.rowPicks
  all = total > 0 && n == total && not (null st.rowPicks)
  act label title action = HH.button [ HP.title title, HE.onClick \_ -> action ] [ HH.text label ]