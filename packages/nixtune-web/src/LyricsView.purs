-- | The lyrics of the track that is playing, under what is known about
-- | it (NowView), on a screen wide enough to show that panel.
-- |
-- | Timed lyrics are six lines around the one being sung, which is
-- | marked; the position is the one the room hears, so the line changes
-- | with the sound and not with MPD's read-ahead. Plain lyrics are all
-- | of them, in a box that scrolls. An instrumental says so. A track
-- | with no lyrics, or whose lyrics have not arrived, draws nothing.
module LyricsView
  ( lyrics
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Lrc (Got(..))
import Lrc as Lrc
import Mpd (PlayState(..))
import Types (State)
import Ui (cls)

lyrics :: forall w i. State -> HH.HTML w i
lyrics st = case st.lyrics of
  Just { got: Has ly }
    | not (Array.null ly.timed) ->
        let
          at = if st.status.state == Stopped then 0.0 else st.status.elapsed
        in
          HH.div [ cls "lyrics timed" ]
            (map (\l -> HH.p [ cls (if l.now then "now" else "") ] [ HH.text (if l.text == "" then "\x266A" else l.text) ]) (Lrc.window at ly.timed))
    | not (Array.null ly.plain) ->
        HH.div [ cls "lyrics plain" ] (map (\l -> HH.p_ [ HH.text l ]) ly.plain)
    | ly.instrumental -> HH.div [ cls "lyrics" ] [ HH.p [ cls "quiet" ] [ HH.text "Instrumental" ] ]
  _ -> HH.text ""
