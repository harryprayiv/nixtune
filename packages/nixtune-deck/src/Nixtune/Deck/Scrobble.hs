-- | What counts as having listened to a song, and how ListenBrainz is
-- told. Pure: "Nixtune.Deck.ScrobbleRun" watches the Conductor and does
-- the sending.
--
-- A listen is one playing of a song from the library, heard for half its
-- length or for four minutes, whichever is less, as ListenBrainz asks of
-- its clients. Heard means the time the room spent playing it: a pause
-- does not count, a seek forward does not count the part skipped, and a
-- song left before then is not a listen. A song played again is another
-- listen. A stream (a radio station) is not submitted: its length is not
-- known and its title is the station's to change.
--
-- What is watched is the Conductor, so the song and the position are
-- what the room hears. A room that follows another has a paused MPD of
-- its own and submits nothing; the room that is followed submits, once,
-- for the group.
module Nixtune.Deck.Scrobble
  ( Song (..)
  , songOf
  , worthSubmitting
  , Seen (..)
  , Tally (..)
  , emptyTally
  , Told (..)
  , observe
  , due
  , listenJson
  , submission
  , jsonString
  ) where

import Data.ByteString.Char8 qualified as B
import Data.Char (ord)
import Data.Maybe (catMaybes, isJust)
import Nixtune.Deck.MpdText (PlayState (..), field, readSeconds)
import Nixtune.Deck.Requests (readInt)
import Numeric (showHex)

-- | A song as MPD's currentsong describes it.
data Song = Song
  { -- | Its path in the library, or a stream's address.
    soFile :: B.ByteString
  , soTitle :: Maybe B.ByteString
  , -- | The track's artist, or the album's when the track has none.
    soArtist :: Maybe B.ByteString
  , soAlbum :: Maybe B.ByteString
  , -- | Its length in seconds.
    soDuration :: Maybe Double
  , soTrack :: Maybe Int
  , -- | MusicBrainz's id of the recording (MPD's MUSICBRAINZ_TRACKID).
    soRecording :: Maybe B.ByteString
  , -- | MusicBrainz's id of the release (MPD's MUSICBRAINZ_ALBUMID).
    soRelease :: Maybe B.ByteString
  , -- | MusicBrainz's ids of the artists.
    soArtists :: [B.ByteString]
  }
  deriving stock (Eq, Show)

-- | The song in the pairs of a currentsong, when there is one.
songOf :: [(B.ByteString, B.ByteString)] -> Maybe Song
songOf kv = do
  file <- field "file" kv
  pure
    Song
      { soFile = file
      , soTitle = filled "Title"
      , soArtist = case filled "Artist" of
          Just a -> Just a
          Nothing -> filled "AlbumArtist"
      , soAlbum = filled "Album"
      , soDuration = field "duration" kv >>= readSeconds
      , -- "3" and "3/12" are both written.
        soTrack = filled "Track" >>= readInt . B.takeWhile (/= '/')
      , soRecording = filled "MUSICBRAINZ_TRACKID"
      , soRelease = filled "MUSICBRAINZ_ALBUMID"
      , soArtists = [v | (k, v) <- kv, k == "MUSICBRAINZ_ARTISTID", not (B.null v)]
      }
  where
    filled k = case field k kv of
      Just v | not (B.null v) -> Just v
      _ -> Nothing

-- | Whether a song can be submitted at all: a file of the library with
-- a title and an artist, which ListenBrainz requires.
worthSubmitting :: Song -> Bool
worthSubmitting s = not ("://" `B.isInfixOf` soFile s) && isJust (soTitle s) && isJust (soArtist s)

-- | One look at the Conductor.
data Seen = Seen
  { seState :: PlayState
  , seSongId :: Maybe Int
  , -- | Seconds into the song the room hears.
    seElapsed :: Maybe Double
  , seSong :: Maybe Song
  }
  deriving stock (Eq, Show)

-- | The playing of one song, so far.
data Tally = Tally
  { -- | Which playing this is: MPD's id of the song and its file.
    tyKey :: Maybe (Int, B.ByteString)
  , -- | When it began, in seconds since 1970.
    tyBegan :: Int
  , -- | How long the room has spent playing it, in seconds.
    tyHeard :: Double
  , -- | When it was last seen playing, on the steady clock, in seconds.
    tyLastAt :: Maybe Double
  , -- | How far into it the room was when it was last seen.
    tyLastElapsed :: Maybe Double
  , -- | Whether the listen has been handed over.
    tySent :: Bool
  , -- | Whether ListenBrainz has been told it is playing now.
    tyAnnounced :: Bool
  }
  deriving stock (Eq, Show)

-- | Nothing playing yet.
emptyTally :: Tally
emptyTally = Tally Nothing 0 0 Nothing Nothing False False

-- | What to tell ListenBrainz.
data Told
  = -- | This is playing now. Not kept by ListenBrainz as a listen.
    PlayingNow Song
  | -- | This was listened to, beginning at the second given.
    Listened Int Song
  deriving stock (Eq, Show)

-- | The longest stretch between two looks that is counted as heard. The
-- watcher looks every two seconds; a longer gap is a watcher that
-- stalled or a machine that slept, and what the room did meanwhile is
-- not known.
gapMost :: Double
gapMost = 10

-- | Whether a song heard for this long, of this length, is a listen:
-- half of it or four minutes, whichever is less. A song of 30 seconds or
-- less never is, and one of no known length needs the four minutes.
due :: Double -> Maybe Double -> Bool
due heard len = case len of
  Just d
    | d <= 30 -> False
    | otherwise -> heard >= min 240 (d / 2)
  Nothing -> heard >= 240

-- | Take one look into account: the steady clock in seconds, the time
-- in seconds since 1970, what was seen, and the tally so far.
observe :: Double -> Int -> Seen -> Tally -> (Tally, [Told])
observe now unix seen ty = case (seState seen, seSongId seen, seSong seen) of
  (Playing, Just sid, Just song) ->
    let key = (sid, soFile song)
        el = seElapsed seen
        -- The same song begun again: a repeat, or a play from the top.
        -- A seek back inside a song that is not yet a listen is the
        -- same playing going on.
        rewound = case (tyLastElapsed ty, el) of
          (Just was, Just is) -> is < was - 3 && (tySent ty || is < 5)
          _ -> False
        fresh = tyKey ty /= Just key || rewound
        began = unix - maybe 0 (max 0 . floor) el
        t0
          | fresh = emptyTally {tyKey = Just key, tyBegan = began}
          | otherwise = ty
        heard = case tyLastAt t0 of
          Just at -> tyHeard t0 + max 0 (min gapMost (now - at))
          Nothing -> tyHeard t0
        t1 = t0 {tyHeard = heard, tyLastAt = Just now, tyLastElapsed = el}
        ok = worthSubmitting song
        announce = ok && not (tyAnnounced t1)
        listen = ok && not (tySent t1) && due heard (soDuration song)
        t2 = t1 {tyAnnounced = tyAnnounced t1 || announce, tySent = tySent t1 || listen}
     in (t2, [PlayingNow song | announce] <> [Listened (tyBegan t2) song | listen])
  -- Paused, stopped, or nothing in the queue: the clock stops, and the
  -- playing is the same one when it goes on.
  _ -> (ty {tyLastAt = Nothing}, [])

-- | A JSON string, quotes included. MPD's text is UTF-8 and is passed
-- through; a quote, a backslash and the control characters are escaped.
jsonString :: B.ByteString -> B.ByteString
jsonString s = "\"" <> B.concatMap esc s <> "\""
  where
    esc c
      | c == '"' = "\\\""
      | c == '\\' = "\\\\"
      | ord c < 0x20 = "\\u" <> B.pack (pad (showHex (ord c) ""))
      | otherwise = B.singleton c
    pad h = replicate (4 - length h) '0' <> h

-- | One listen as ListenBrainz's payload takes it, on one line. With a
-- time it is a listen; without, it is what is playing now.
listenJson :: Maybe Int -> Song -> B.ByteString
listenJson at song =
  obj
    ( catMaybes
        [ (\t -> ("listened_at", B.pack (show t))) <$> at
        , Just
            ( "track_metadata"
            , obj
                ( catMaybes
                    [ (\v -> ("artist_name", jsonString v)) <$> soArtist song
                    , (\v -> ("track_name", jsonString v)) <$> soTitle song
                    , (\v -> ("release_name", jsonString v)) <$> soAlbum song
                    , Just ("additional_info", obj info)
                    ]
                )
            )
        ]
    )
  where
    info =
      [ ("media_player", jsonString "nixtune")
      , ("submission_client", jsonString "nixtune")
      ]
        <> catMaybes
          [ (\d -> ("duration_ms", B.pack (show (round (d * 1000) :: Int)))) <$> soDuration song
          , (\n -> ("tracknumber", B.pack (show n))) <$> soTrack song
          , (\v -> ("recording_mbid", jsonString v)) <$> soRecording song
          , (\v -> ("release_mbid", jsonString v)) <$> soRelease song
          , case soArtists song of
              [] -> Nothing
              ids -> Just ("artist_mbids", "[" <> B.intercalate "," (map jsonString ids) <> "]")
          ]
    obj kvs = "{" <> B.intercalate "," [jsonString k <> ":" <> v | (k, v) <- kvs] <> "}"

-- | The body of a submission: its kind (single, playing_now or import)
-- and the listens, each as 'listenJson' wrote it.
submission :: B.ByteString -> [B.ByteString] -> B.ByteString
submission kind listens =
  "{\"listen_type\":" <> jsonString kind <> ",\"payload\":[" <> B.intercalate "," listens <> "]}"
