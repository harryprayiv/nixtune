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
  , words
  , sound
  , marks
  , bulk
  , playButton
  , lockButton
  ) where

import Prelude

import Data.Array (elem, length, null)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Facts as Facts
import Mpd (Song)
import Mpd as Mpd
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Marks as Marks
import Types (Action(..), State)
import Canon (Fact)
import Ui (classes, cls, icon, iconSized, placeMarks)
import Wheel as Wheel
import WheelView as WheelView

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
body i = HH.div [ cls "grow words", HP.style "cursor:default;min-width:0", HE.onClick (PickRow i) ]

-- | What a row says of its track, for a narrow list and for a wide one
-- | at once; index.html shows the one that fits.
-- |
-- | Narrow, a row is two lines: the title over the artist and album,
-- | which wrap between words when they have to. Wide, a row is one line
-- | of three cells, title, artist, album with its year, each cut short
-- | with an ellipsis where it does not fit and carrying the whole text
-- | as its title, so every row is the same height and the eye can run
-- | down a column. Wide rows used to be the two lines stretched across
-- | the screen, breaking a long title in the middle of a word.
-- |
-- | `extra` is anything more to say on the second line: who added it.
-- |
-- | Before the title are the catalog's marks on the file, where it has
-- | any (Ui.placeMarks): on the album as first released, added by a
-- | later edition, doubted. Before, so a long title cut short does not
-- | take them with it.
words :: forall w i. Maybe Fact -> Song -> String -> Array (HH.HTML w i)
words fact s extra =
  [ HH.div [ cls "title", HP.title title ] (placeMarks fact <> [ HH.text title ])
  , HH.div [ cls "line" ] [ HH.text (joinWith " · " (Array.filter (_ /= "") [ Mpd.songLine s, extra ])) ]
  , HH.div [ cls "c-artist", HP.title artist ] [ HH.text artist ]
  , HH.div [ cls "c-album", HP.title album ] [ HH.text album ]
  ]
  where
  title = Mpd.songTitle s
  artist = joinWith " · " (Array.filter (_ /= "") [ fromMaybe "" s.artist, extra ])
  album = fromMaybe "" s.album <> maybe "" (\y -> if isJust s.album then "  (" <> y <> ")" else y) (Mpd.songYear s)

-- | A row's tempo and key, as the catalog has them (Facts), when it
-- | does. The key is a chip in its colour on the Camelot wheel. Before
-- | it is an arrow up when this track's key mixes with the key of the
-- | track above it (`before`, when there is one): the same key, its
-- | relative, or one place round the wheel. A run of arrows down a
-- | queue is a run of changes that blend.
-- |
-- | The two cells are always there, empty when nothing is known, so the
-- | columns of every row line up.
sound :: forall w i. State -> Maybe Song -> Song -> Array (HH.HTML w i)
sound st before s =
  [ HH.span [ cls "bpm", HP.title "Tempo, in beats a minute" ] [ HH.text (maybe "" (\b -> show (Int.round b)) (fact >>= _.bpm)) ]
  , HH.span [ cls "keycell" ]
      ( case key of
          Nothing -> []
          Just k ->
            [ HH.span
                [ classes ([ "mix" ] <> mixed)
                , HP.title (maybe "" (\b -> "From the track above: " <> Wheel.blendWords b) how)
                ]
                -- An arrow up to the row above when the two keys go
                -- together, fainter for the looser ways, and nothing
                -- when they do not. It was a small round light, lit or
                -- dim or hollow, and a light says nothing of what it
                -- is for.
                (if Array.elem "off" mixed || Array.null mixed then [] else [ icon "keyfit" ])
            , WheelView.keyChip k ("Key: " <> Wheel.label k <> ", " <> Wheel.name k)
            ]
      )
  ]
  where
  fact = Facts.factOf st s.file
  key = fact >>= _.key >>= Wheel.parse
  above = before >>= \b -> Facts.factOf st b.file >>= _.key >>= Wheel.parse
  how = Wheel.blend <$> above <*> key
  mixed = case how of
    Just Wheel.Same -> [ "on" ]
    Just Wheel.Relative -> [ "on" ]
    Just Wheel.Step -> [ "on" ]
    Just Wheel.Diagonal -> [ "near" ]
    Just Wheel.Lift -> [ "lift" ]
    Just Wheel.Apart -> [ "off" ]
    Nothing -> []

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
    [ icon (if st.locked then "lock" else "unlock") ]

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
      , HH.span [ cls "count" ] [ HH.text (if n == 0 then "Select rows to move or remove them" else show n <> " selected") ]
      , HH.div [ cls "grow-space" ] []
      ]
        <>
          ( if n == 0 then []
            else
              -- With one row ticked, and a catalog to ask: the smart
              -- playlist builder, opened on tracks that mix with it
              -- (Builder.ruleSet, Rule.alike).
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