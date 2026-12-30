-- | What counts as a listen, what ListenBrainz is sent, and the listens
-- kept waiting. No socket and no clock: every case is over at once.
module ScrobbleSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.IORef
import Nixtune.Deck.MpdText (PlayState (..), pairs)
import Nixtune.Deck.Scrobble
import Nixtune.Deck.ScrobbleRun
import Test.Hspec
import Test.QuickCheck (NonNegative (..), Positive (..), property)

track :: Song
track =
  Song
    { soFile = "Music/Bill Evans/Waltz for Debby/01 My Foolish Heart.flac"
    , soTitle = Just "My Foolish Heart"
    , soArtist = Just "Bill Evans Trio"
    , soAlbum = Just "Waltz for Debby"
    , soDuration = Just 300
    , soTrack = Just 1
    , soRecording = Nothing
    , soRelease = Nothing
    , soArtists = []
    }

-- | Looks at a playing song, two seconds apart, from a position.
playing :: Int -> Song -> Double -> Double -> Seen
playing sid song _ el = Seen Playing (Just sid) (Just el) (Just song)

-- | Run looks through 'observe': each is the steady time and what was
-- seen. The time since 1970 runs a thousand seconds ahead.
run :: [(Double, Seen)] -> [Told]
run = go emptyTally
  where
    go _ [] = []
    go ty ((now, seen) : rest) =
      let (ty', tolds) = observe now (1000 + floor now) seen ty
       in tolds <> go ty' rest

-- | A song played straight through from the top for this many seconds.
straight :: Int -> Song -> Double -> [(Double, Seen)]
straight sid song secs = [(t, playing sid song t t) | t <- [0, 2 .. secs]]

listens :: [Told] -> [Told]
listens ts = [t | t@(Listened _ _) <- ts]

memorySpool :: IO (Spool, IORef [B.ByteString])
memorySpool = do
  ref <- newIORef []
  pure (Spool (readIORef ref) (writeIORef ref), ref)

spec :: Spec
spec = do
  describe "what a listen is" $ do
    it "needs half the song" $ do
      due 149 (Just 300) `shouldBe` False
      due 150 (Just 300) `shouldBe` True

    it "needs four minutes of a long one, not half" $ do
      due 239 (Just 3600) `shouldBe` False
      due 240 (Just 3600) `shouldBe` True

    it "is never a song of thirty seconds or less" $
      due 30 (Just 30) `shouldBe` False

    it "needs four minutes when the length is not known" $ do
      due 239 Nothing `shouldBe` False
      due 240 Nothing `shouldBe` True

    it "is never due sooner than a shorter stretch heard" $
      property $ \(NonNegative a) (NonNegative b) (Positive d) ->
        let lo = min a b :: Double
            hi = max a b
         in not (due lo (Just d)) || due hi (Just (d :: Double))

  describe "watching a room" $ do
    it "says what is playing at once, and the listen at half" $ do
      let ts = run (straight 7 track 200)
      take 1 ts `shouldBe` [PlayingNow track]
      listens ts `shouldBe` [Listened 1000 track]

    it "submits nothing for a song left before half" $
      listens (run (straight 7 track 140)) `shouldBe` []

    it "submits a song once however long it goes on" $
      length (listens (run (straight 7 track 300))) `shouldBe` 1

    it "dates the listen from the song's start when first seen part way in" $ do
      let ts = run [(t, playing 7 track t (100 + t)) | t <- [0, 2 .. 200]]
      listens ts `shouldBe` [Listened 900 track]

    it "does not count a pause" $ do
      let first = [(t, playing 7 track t t) | t <- [0, 2 .. 100]]
          paused = [(t, Seen Paused (Just 7) (Just 100) (Just track)) | t <- [102, 104 .. 1000]]
          resumed = [(t, playing 7 track t (100 + (t - 1002))) | t <- [1002, 1004 .. 1040]]
      listens (run (first <> paused <> resumed)) `shouldBe` []
      let longer = [(t, playing 7 track t (100 + (t - 1002))) | t <- [1002, 1004 .. 1060]]
      length (listens (run (first <> paused <> longer))) `shouldBe` 1

    it "does not count the part a seek forward skipped" $ do
      let ts = run ([(t, playing 7 track t t) | t <- [0, 2 .. 20]] <> [(t, playing 7 track t (250 + (t - 22))) | t <- [22, 24 .. 60]])
      listens ts `shouldBe` []

    it "counts a seek back inside a song as the same playing" $ do
      let ts = run ([(t, playing 7 track t t) | t <- [0, 2 .. 100]] <> [(t, playing 7 track t (40 + (t - 102))) | t <- [102, 104 .. 170]])
      length (listens ts) `shouldBe` 1
      length [() | PlayingNow _ <- ts] `shouldBe` 1

    it "counts a song played again as another listen" $ do
      let firstTime = straight 7 track 298
          secondTime = [(300 + t, playing 7 track (300 + t) t) | t <- [0, 2 .. 200]]
      listens (run (firstTime <> secondTime)) `shouldBe` [Listened 1000 track, Listened 1300 track]

    it "counts the next song on its own" $ do
      let other = track {soFile = "b.flac", soTitle = Just "Detour Ahead"}
          ts = run (straight 7 track 200 <> [(202 + t, playing 8 other (202 + t) t) | t <- [0, 2 .. 200]])
      listens ts `shouldBe` [Listened 1000 track, Listened 1202 other]

    it "does not count time it was not looking" $ do
      let ts = run ([(t, playing 7 track t t) | t <- [0, 2 .. 60]] <> [(5000, playing 7 track 5000 62), (5002, playing 7 track 5002 64)])
      listens ts `shouldBe` []

    it "submits no stream and no song without a title or an artist" $ do
      let radio = track {soFile = "https://example.org/stream", soDuration = Nothing}
      run (straight 7 radio 600) `shouldBe` []
      run (straight 7 track {soTitle = Nothing} 200) `shouldBe` []
      run (straight 7 track {soArtist = Nothing} 200) `shouldBe` []

    it "submits nothing while nothing plays" $
      run [(t, Seen Stopped Nothing Nothing Nothing) | t <- [0, 2 .. 600]] `shouldBe` []

  describe "reading the song" $ do
    it "takes MPD's fields" $
      songOf
        ( pairs
            [ "file: a/b.flac"
            , "Artist: Bill Evans Trio"
            , "AlbumArtist: Bill Evans"
            , "Title: My Foolish Heart"
            , "Album: Waltz for Debby"
            , "Track: 1/10"
            , "duration: 297.533"
            , "MUSICBRAINZ_TRACKID: 0f7f1b6e-0000-4000-8000-000000000001"
            , "MUSICBRAINZ_ARTISTID: 0f7f1b6e-0000-4000-8000-000000000002"
            , "MUSICBRAINZ_ARTISTID: 0f7f1b6e-0000-4000-8000-000000000003"
            , "Id: 7"
            ]
        )
        `shouldBe` Just
          Song
            { soFile = "a/b.flac"
            , soTitle = Just "My Foolish Heart"
            , soArtist = Just "Bill Evans Trio"
            , soAlbum = Just "Waltz for Debby"
            , soDuration = Just 297.533
            , soTrack = Just 1
            , soRecording = Just "0f7f1b6e-0000-4000-8000-000000000001"
            , soRelease = Nothing
            , soArtists = ["0f7f1b6e-0000-4000-8000-000000000002", "0f7f1b6e-0000-4000-8000-000000000003"]
            }

    it "falls back to the album's artist" $
      (songOf (pairs ["file: a.flac", "AlbumArtist: Various", "Title: x"]) >>= soArtist) `shouldBe` Just "Various"

    it "is nothing without a file" $
      songOf (pairs ["Title: x"]) `shouldBe` Nothing

  describe "what ListenBrainz is sent" $ do
    it "writes a listen" $
      submission "single" [listenJson (Just 1000) track]
        `shouldBe` "{\"listen_type\":\"single\",\"payload\":[{\"listened_at\":1000,\"track_metadata\":{\"artist_name\":\"Bill Evans Trio\",\"track_name\":\"My Foolish Heart\",\"release_name\":\"Waltz for Debby\",\"additional_info\":{\"media_player\":\"nixtune\",\"submission_client\":\"nixtune\",\"duration_ms\":300000,\"tracknumber\":1}}}]}"

    it "leaves the time out of what is playing now" $
      listenJson Nothing track `shouldSatisfy` (not . B.isInfixOf "listened_at")

    it "escapes a quote, a backslash and a control character" $
      jsonString "a\"b\\c\nd\te" `shouldBe` "\"a\\\"b\\\\c\\u000ad\\u0009e\""

    it "keeps a listen on one line whatever the tags hold" $
      property $ \s ->
        let strange = track {soTitle = Just (B.pack s), soAlbum = Just (B.pack s)}
         in B.count '\n' (listenJson (Just 1) strange) == 0

    it "never lets a tag close its string" $
      property $ \s ->
        let j = B.unpack (jsonString (B.pack s))
            inner = drop 1 (take (length j - 1) j)
            bare ('\\' : _ : rest) = bare rest
            bare ('"' : _) = True
            bare (_ : rest) = bare rest
            bare [] = False
         in not (bare inner)

  describe "the answer" $ do
    it "reads the status" $ do
      outcomeOf 200 `shouldBe` Taken
      outcomeOf 400 `shouldBe` Malformed
      outcomeOf 401 `shouldSatisfy` isLater
      outcomeOf 429 `shouldSatisfy` isLater
      outcomeOf 503 `shouldSatisfy` isLater

    it "reads whose token it is" $ do
      accountOf "{\"code\": 200, \"message\": \"Token valid.\", \"valid\": true, \"user_name\": \"calm-otter\"}" `shouldBe` Just (SendingAs "calm-otter")
      accountOf "{\"code\":200,\"message\":\"Token invalid.\",\"valid\":false}" `shouldBe` Just NotValid
      accountOf "" `shouldBe` Nothing
      accountOf "<html>a captive portal</html>" `shouldBe` Nothing
      accountOf "{\"valid\": true}" `shouldBe` Nothing

    it "takes only a token that is safe in curl's config" $ do
      tokenOk "0f7f1b6e-0000-4000-8000-000000000001" `shouldBe` True
      tokenOk "" `shouldBe` False
      tokenOk "abc\"\nurl = \"http://elsewhere" `shouldBe` False

    it "keeps the token off the command line and the body in a file" $
      B.lines (curlConfig "https://api.listenbrainz.org" "tok-1" "/var/lib/x/sending.json")
        `shouldBe` [ "url = \"https://api.listenbrainz.org/1/submit-listens\""
                   , "request = \"POST\""
                   , "header = \"Authorization: Token tok-1\""
                   , "header = \"Content-Type: application/json\""
                   , "data-binary = \"@/var/lib/x/sending.json\""
                   ]

  describe "the listens waiting" $ do
    it "sends them oldest first and empties" $ do
      (sp, ref) <- memorySpool
      mapM_ (keep sp) ["a", "b", "c"]
      sent <- newIORef []
      r <- flush 5 (\b -> Taken <$ modifyIORef sent (<> [b])) sp
      r `shouldBe` (3, Nothing)
      readIORef sent `shouldReturn` map (\l -> submission "single" [l]) ["a", "b", "c"]
      readIORef ref `shouldReturn` []

    it "keeps what could not be sent, in order" $ do
      (sp, ref) <- memorySpool
      mapM_ (keep sp) ["a", "b", "c"]
      n <- newIORef (0 :: Int)
      r <- flush 5 (\_ -> do modifyIORef n (+ 1); k <- readIORef n; pure (if k == 1 then Taken else Later "away")) sp
      r `shouldBe` (1, Just "away")
      readIORef ref `shouldReturn` ["b", "c"]

    it "lets a malformed one go and sends the ones behind it" $ do
      (sp, ref) <- memorySpool
      mapM_ (keep sp) ["bad", "b"]
      r <- flush 5 (\b -> pure (if "bad" `B.isInfixOf` b then Malformed else Taken)) sp
      r `shouldBe` (1, Nothing)
      readIORef ref `shouldReturn` []

    it "sends no more than a round's worth and keeps the rest" $ do
      (sp, ref) <- memorySpool
      mapM_ (keep sp . B.pack . show) [1 .. 8 :: Int]
      r <- flush 5 (const (pure Taken)) sp
      r `shouldBe` (5, Nothing)
      readIORef ref `shouldReturn` ["6", "7", "8"]

    it "lets the oldest go past the most it keeps" $ do
      (sp, ref) <- memorySpool
      writeIORef ref (map (B.pack . show) [1 .. spoolMost])
      keep sp "new"
      ls <- readIORef ref
      length ls `shouldBe` spoolMost
      take 1 ls `shouldBe` ["2"]
      drop (spoolMost - 1) ls `shouldBe` ["new"]
  where
    isLater = \case
      Later _ -> True
      _ -> False
