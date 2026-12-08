-- | Everything known about the track that is playing, set out under the
-- | record beside the queue on a screen wide enough to have room there
-- | (Page.deck).
-- |
-- | Three sources, each shown as far as it goes: the file's tags as MPD
-- | has them, what the decoder is producing right now from `status`,
-- | and what the catalog knows of the file (Facts): its tempo, its key,
-- | its composer, when it came into the library. A line whose value is
-- | not known is left out, so a stream or a host with no catalog gets a
-- | shorter panel and never an empty line.
-- |
-- | The key is the one line that looks ahead: under it is the track that
-- | plays next, its key, and how the two keys sit against each other on
-- | the Camelot wheel (Wheel.blend), which is what says whether the
-- | change coming is one that mixes.
module NowView
  ( nowInfo
  , dayOf
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (lookup)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.String (joinWith)
import Facts as Facts
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Mpd as Mpd
import Types (State, isStream)
import Ui (cls)
import Wheel as Wheel
import WheelView as WheelView

nowInfo :: forall w i. State -> HH.HTML w i
nowInfo st = case st.current of
  Nothing -> HH.text ""
  Just s ->
    let
      fact = Facts.factOf st s.file
      key = fact >>= _.key >>= Wheel.parse
      text label v = if v == "" then [] else [ HH.dt_ [ HH.text label ], HH.dd_ [ HH.text v ] ]
      -- The track after this one, when the order is the queue's.
      next =
        if st.status.random then Nothing
        else st.status.song >>= \p -> Array.index st.queue (p + 1)
      nextFact = next >>= \n -> Facts.factOf st n.file
      nextKey = nextFact >>= _.key >>= Wheel.parse
      number n = show (Int.round n)
      tempo = maybe "" (\b -> number b <> " bpm") (fact >>= _.bpm)
      tempoChange = case fact >>= _.bpm, nextFact >>= _.bpm of
        Just a, Just b | a > 0.0 ->
          let
            pct = Int.round ((b - a) / a * 100.0)
          in
            ", " <> number b <> " bpm (" <> (if pct > 0 then "+" else "") <> show pct <> "%)"
        _, Just b -> ", " <> number b <> " bpm"
        _, _ -> ""
      grade = Mpd.songGrade s
      file = joinWith " " (Array.catMaybes [ map _.label grade, grade >>= _.figures ])
      decoding =
        joinWith ", "
          ( Array.catMaybes
              [ st.status.audio >>= Mpd.streamFormat
              , map (\b -> show b <> " kbps") (st.status.bitrate >>= \b -> if b > 0 then Just b else Nothing)
              ]
          )
      size = case fact >>= _.size of
        Just bytes | bytes > 0.0 -> show (Number.round (bytes / 104857.6) / 10.0) <> " MB"
        _ -> ""
    in
      HH.dl [ cls "nowinfo" ]
        ( text "Album" (fromMaybe "" s.album)
            <> text "Album artist" (if s.albumArtist == s.artist then "" else fromMaybe "" s.albumArtist)
            <> text "Year" (fromMaybe "" (Mpd.songYear s))
            <> text "Genre" (fromMaybe "" s.genre)
            <> text "Track" (maybe "" show s.track <> maybe "" (\d -> if d > 1 then ", disc " <> show d else "") s.disc)
            <> text "Composer" (fromMaybe "" (fact >>= _.composer))
            <> text "Length" (if s.duration > 0.0 then Mpd.clock s.duration else "")
            <> text "Tempo" tempo
            <> ( case key of
                   Just k ->
                     [ HH.dt_ [ HH.text "Key" ]
                     , HH.dd_ [ WheelView.keyChip k (Wheel.label k <> ", " <> Wheel.name k), HH.text (" " <> Wheel.name k) ]
                     ]
                   Nothing -> []
               )
            <> ( case next of
                   Just n ->
                     [ HH.dt_ [ HH.text "Next" ]
                     , HH.dd_
                         ( [ HH.text (Mpd.songTitle n) ]
                             <> ( case nextKey of
                                    Just nk ->
                                      [ HH.text " "
                                      , WheelView.keyChip nk (Wheel.label nk <> ", " <> Wheel.name nk)
                                      ]
                                    Nothing -> []
                                )
                             <> [ HH.text tempoChange ]
                             <> ( case key, nextKey of
                                    Just k, Just nk ->
                                      [ HH.div [ cls (if Wheel.blend k nk == Wheel.Apart then "blend apart" else "blend") ]
                                          [ HH.text (sentence (Wheel.blendWords (Wheel.blend k nk))) ]
                                      ]
                                    _, _ -> []
                                )
                         )
                     ]
                   Nothing -> []
               )
            <> text "File" file
            <> text "Playing as" decoding
            <> text "Size" size
            <> text "In the library since" (maybe "" dayOf (fact >>= _.added))
            <> text "Recording id" (maybe "" (\f -> if f.identified then "MusicBrainz, identified" else "none") fact)
            <> text "Added by" (fromMaybe "" (lookup s.file st.addedBy))
            <> (if isStream s.file then text "Stream" s.file else [ HH.dt_ [ HH.text "Path" ], HH.dd [ cls "path", HP.title s.file ] [ HH.text s.file ] ])
        )
  where
  sentence w = "The next key is " <> w <> "."

-- | A unix time as its day, 2026-12-07, in UTC. The page has no
-- | calendar of its own, and a day is all the panel shows.
dayOf :: Int -> String
dayOf seconds =
  let
    z = seconds / 86400 + 719468
    era = z / 146097
    doe = z - era * 146097
    yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    mp = (5 * doy + 2) / 153
    d = doy - (153 * mp + 2) / 5 + 1
    m = if mp < 10 then mp + 3 else mp - 9
    y = yoe + era * 400 + (if m <= 2 then 1 else 0)
    two n = if n < 10 then "0" <> show n else show n
  in
    show y <> "-" <> two m <> "-" <> two d
