-- | Saved playlists kept on the index: the parts with no input or
-- output (Nixtune.Deck.Playlists).
module PlaylistsSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.MpdText (PlayState (..))
import Nixtune.Deck.Playlists
import Test.Hspec
import Test.QuickCheck

-- | Any bytes a file name can hold on a line of MPD's protocol: no
-- newline.
newtype Word' = Word' B.ByteString deriving stock (Show)

instance Arbitrary Word' where
  arbitrary = Word' . B.pack <$> listOf (elements (['a' .. 'z'] <> " \"\\'/.()-"))

room :: PlayState -> Double -> Maybe Double -> Maybe B.ByteString -> RoomNow
room st el dur f = RoomNow st 3 (Just 0) el dur f

spec :: Spec
spec = do
  describe "MPD's words" $ do
    it "reads a quoted word with blanks, quotes and backslashes in it" $
      tokens "load \"It's \\\"Quoted\\\" \\\\ odd\" 2:4" `shouldBe` Just ["load", "It's \"Quoted\" \\ odd", "2:4"]

    it "reads bare words" $
      tokens "  playlistmove  Evening 3 0 " `shouldBe` Just ["playlistmove", "Evening", "3", "0"]

    it "refuses a quote that is never closed, or closed inside a word" $ do
      tokens "load \"Evening" `shouldBe` Nothing
      tokens "load \"Even\"ing" `shouldBe` Nothing

    it "reads back any word it quoted" $
      property $ \(Word' w) -> tokens ("add " <> quote w) === Just ["add", w]

  describe "which commands are about saved playlists" $ do
    it "sends the ones that read or change a playlist to the index" $
      map placeOf ["listplaylists", "listplaylistinfo \"A\"", "playlistadd \"A\" \"x.flac\"", "rename A B", "rm A", "playlistlength A", "searchaddpl A \"(artist == 'x')\""]
        `shouldBe` replicate 7 (Just AtIndex)

    it "sends a sticker on a playlist to the index and a sticker on a song to the room" $ do
      placeOf "sticker set playlist \"A\" nixtune.color 210" `shouldBe` Just AtIndex
      placeOf "sticker find playlist \"\" nixtune.color" `shouldBe` Just AtIndex
      placeOf "sticker set song \"x.flac\" nixtune.added_by \"Otter\"" `shouldBe` Nothing

    it "knows load and save as the two that need both machines" $ do
      placeOf "load \"A\"" `shouldBe` Just Loads
      placeOf "save \"A\" replace" `shouldBe` Just Saves

    it "leaves every other command to the room's MPD" $
      map placeOf ["status", "add \"x.flac\"", "playlistinfo", "playlist", "play 3", "clear"] `shouldBe` replicate 6 Nothing

    it "says which commands change a playlist or a sticker, for idle" $ do
      changesPlaylists "playlistadd A x" `shouldBe` True
      changesPlaylists "listplaylist A" `shouldBe` False
      changesStickers "sticker set playlist A k v" `shouldBe` True
      changesStickers "sticker find playlist \"\" k" `shouldBe` False

  describe "what a playlist holds" $ do
    -- The reply MPD 0.24.20 gave for a playlist of a file it knows, one
    -- it does not, a stream's address, and another file it knows.
    let reply =
          [ "file: Miles/So What.flac"
          , "Last-Modified: 2027-01-02T07:39:34Z"
          , "Title: So What"
          , "duration: 14.000"
          , "file: Gone/missing.flac"
          , "file: http://stream.example.org/jazz"
          , "file: Bill/Odd.flac"
          , "Last-Modified: 2027-01-02T07:39:36Z"
          ]

    it "keeps the files the index knows and the addresses, and counts the rest" $
      entriesOf reply `shouldBe` (["Miles/So What.flac", "http://stream.example.org/jazz", "Bill/Odd.flac"], 1)

    it "finds nothing in an empty playlist" $
      entriesOf [] `shouldBe` ([], 0)

    it "does not take a file with a colon and slashes in its name for an address" $
      entriesOf ["file: Live: 1959://take 2.flac"] `shouldBe` ([], 1)

  describe "load" $ do
    it "reads a name, a range, a range left open, and one entry" $ do
      readLoad "load \"Evening\"" `shouldBe` Right (LoadAsk "Evening" Nothing)
      readLoad "load Evening 2:5" `shouldBe` Right (LoadAsk "Evening" (Just (2, Just 5)))
      readLoad "load Evening 2:" `shouldBe` Right (LoadAsk "Evening" (Just (2, Nothing)))
      readLoad "load Evening 4" `shouldBe` Right (LoadAsk "Evening" (Just (4, Just 5)))

    it "refuses a place in the queue, and a range that is not one" $ do
      either (const True) (const False) (readLoad "load Evening 0: 3") `shouldBe` True
      either (const True) (const False) (readLoad "load Evening x") `shouldBe` True
      either (const True) (const False) (readLoad "load") `shouldBe` True

    it "takes the entries a range names" $ do
      ranged (Just (1, Just 3)) "abcde" `shouldBe` "bc"
      ranged (Just (3, Nothing)) "abcde" `shouldBe` "de"
      ranged (Just (7, Just 9)) "abcde" `shouldBe` ""
      ranged Nothing "abcde" `shouldBe` "abcde"

  describe "save" $ do
    it "reads the name and MPD 0.24's mode" $ do
      readSave "save \"Evening\"" `shouldBe` Right ("Evening", Create)
      readSave "save Evening replace" `shouldBe` Right ("Evening", Replace)
      readSave "save Evening append" `shouldBe` Right ("Evening", Append)
      either (const True) (const False) (readSave "save Evening sideways") `shouldBe` True

    it "keeps each command list under half of MPD's limit, in order, losing nothing" $
      property $ \(Positive n) ->
        let ls = [playlistAddLine "Evening" (B.replicate 700 'x' <> B.pack (show i)) | i <- [1 .. (n :: Int) `mod` 4000 + 1]]
            groups = chunked ls
         in concat groups === ls .&&. all (\g -> sum (map ((+ 1) . B.length) g) <= 1024 * 1024) groups .&&. all (not . null) groups

  describe "the answer to commands that were sent as others" $ do
    let shape = [(1, "clear"), (3, "load"), (1, "play")]

    it "gives one list_OK for each command the client sent" $
      collapse True shape "list_OK\nlist_OK\nlist_OK\nlist_OK\nlist_OK\nOK\n" `shouldBe` "list_OK\nlist_OK\nlist_OK\nOK\n"

    it "leaves a plain list's OK as it is" $
      collapse False shape "OK\n" `shouldBe` "OK\n"

    it "names the client's command and its place when MPD refuses one sent for it" $ do
      collapse True shape "list_OK\nlist_OK\nACK [50@2] {add} No such directory\n" `shouldBe` "list_OK\nACK [50@1] {load} No such directory\n"
      collapse False shape "ACK [50@3] {add} No such directory\n" `shouldBe` "ACK [50@1] {load} No such directory\n"

    it "keeps a refusal of one of the client's own commands its own" $
      collapse False shape "ACK [2@4] {play} Bad song index\n" `shouldBe` "ACK [2@2] {play} Bad song index\n"

    it "says list_OK for a load of an empty playlist, which was sent as nothing" $
      collapse True [(1, "clear"), (0, "load"), (1, "play")] "list_OK\nlist_OK\nOK\n" `shouldBe` "list_OK\nlist_OK\nlist_OK\nOK\n"

    it "passes the lines of a command that answers with some" $
      collapse True [(1, "status"), (2, "load")] "state: stop\nlist_OK\nlist_OK\nlist_OK\nOK\n" `shouldBe` "state: stop\nlist_OK\nlist_OK\nOK\n"

    it "changes nothing when every command was sent as itself" $
      property $ \(NonNegative n) ->
        let k = (n :: Int) `mod` 40
            raw = B.concat (replicate k "list_OK\n") <> "OK\n"
         in collapse True (replicate k (1, "add")) raw === raw

    it "reads a refusal and writes it back the same" $ do
      readAck "ACK [50@3] {add} No such directory" `shouldBe` Just (Ack 50 3 "add" "No such directory")
      showAck (Ack 50 3 "add" "No such directory") `shouldBe` "ACK [50@3] {add} No such directory\n"
      readAck "OK" `shouldBe` Nothing

  describe "where a playlist was left" $ do
    let entries = ["a.flac", "b.flac", "c.flac", "b.flac", "d.flac"]
        mark pos el uri = Bookmark pos el 1798876386 "kitchen" uri

    it "keeps a bookmark in a sticker and reads it back, blanks in the file's name and all" $
      property $ \(NonNegative pos) (NonNegative ms) (Word' uri) ->
        not (B.null uri) ==>
          let b = Bookmark pos (fromIntegral (ms :: Int) / 1000) 1798876386 "kitchen" uri
              back = readBookmark (bookmarkValue b)
           in -- The moment is kept to the millisecond, so it is compared
              -- as it is written.
              (fmap bookmarkValue back, fmap bmUri back, fmap bmPos back) === (Just (bookmarkValue b), Just uri, Just pos)

    it "reads the value out of a sticker's reply, equals signs in it and all" $
      stickerValue ["sticker: nixtune.resume=v1 1 7.034 1798876386 kitchen Miles/a=b.flac"]
        `shouldBe` Just "v1 1 7.034 1798876386 kitchen Miles/a=b.flac"

    it "takes anything else for no bookmark" $ do
      readBookmark "" `shouldBe` Nothing
      readBookmark "v2 1 7.034 1798876386 kitchen a.flac" `shouldBe` Nothing
      readBookmark "v1 one 7.034 1798876386 kitchen a.flac" `shouldBe` Nothing
      readBookmark "v1 1 7.034 1798876386 kitchen" `shouldBe` Nothing

    it "finds the bookmark's track, and of two the same the one nearest its old place" $ do
      placeIn entries "c.flac" 2 `shouldBe` Just 2
      placeIn entries "b.flac" 3 `shouldBe` Just 3
      placeIn entries "b.flac" 0 `shouldBe` Just 1
      placeIn entries "gone.flac" 1 `shouldBe` Nothing

    it "finds the track where it is now when the playlist was edited since" $
      placeIn ["new.flac", "a.flac", "b.flac", "c.flac"] "c.flac" 2 `shouldBe` Just 3

    it "starts at the moment it was left, by position" $
      startFor ResumePosition entries (Just (mark 2 61.5 "c.flac")) `shouldBe` Just (2, 61.5)

    it "starts at the start of the track it was left in, by track" $
      startFor ResumeTrack entries (Just (mark 2 61.5 "c.flac")) `shouldBe` Just (2, 0)

    it "starts a track left in its first seconds at its start" $
      startFor ResumePosition entries (Just (mark 2 3.2 "c.flac")) `shouldBe` Just (2, 0)

    it "leaves a plain play alone when there is nothing to take up" $ do
      startFor ResumePosition entries Nothing `shouldBe` Nothing
      startFor ResumeOff entries (Just (mark 2 61.5 "c.flac")) `shouldBe` Nothing
      startFor ResumePosition entries (Just (mark 0 2 "a.flac")) `shouldBe` Nothing
      startFor ResumePosition entries (Just (mark 1 61.5 "gone.flac")) `shouldBe` Nothing

    it "writes the seek MPD starts a stopped queue with" $
      seekLine (2, 61.5) `shouldBe` "seek 2 61.500"

    it "leaves a playlist at the track and moment its room is at" $
      leftAt entries 0 (room Playing 61.5 (Just 200) (Just "c.flac")) `shouldBe` Just (Just (2, 61.5, "c.flac"))

    it "leaves it there when paused too" $
      leftAt entries 0 (room Paused 61.5 (Just 200) (Just "c.flac")) `shouldBe` Just (Just (2, 61.5, "c.flac"))

    it "leaves a track in its last seconds at the start of the one after" $
      leftAt entries 0 (room Playing 193 (Just 200) (Just "c.flac")) `shouldBe` Just (Just (3, 0, "b.flac"))

    it "has no place to leave a playlist in the last seconds of its last track" $
      leftAt entries 0 (room Playing 193 (Just 200) (Just "d.flac")) `shouldBe` Just Nothing

    it "does not take a short track's whole length for its last seconds" $
      leftAt entries 0 (room Playing 2 (Just 8) (Just "c.flac")) `shouldBe` Just (Just (2, 2, "c.flac"))

    it "says nothing while the room is stopped or on a track that is not the playlist's" $ do
      leftAt entries 0 (room Stopped 0 Nothing (Just "c.flac")) `shouldBe` Nothing
      leftAt entries 0 (room Playing 30 (Just 200) (Just "elsewhere.flac")) `shouldBe` Nothing
      leftAt entries 0 (room Playing 30 (Just 200) Nothing) `shouldBe` Nothing

    it "is never left past its last entry" $
      property $ \(NonNegative el) (NonNegative hint) ->
        forAll (elements entries) $ \f ->
          case leftAt entries hint (room Playing (fromIntegral (el :: Int)) (Just 200) (Just f)) of
            Just (Just (i, at, uri)) -> i < length entries && at >= 0 && take 1 (drop i entries) == [uri]
            Just Nothing -> True
            Nothing -> False

  describe "the room, as a client would be told" $
    it "reads the state, the queue's length, the place and the file" $
      roomNowFrom
        ["volume: 37", "playlistlength: 12", "state: play", "song: 4", "songid: 9", "elapsed: 61.500", "duration: 200.000"]
        ["file: Miles/So What.flac", "Title: So What", "Pos: 4", "Id: 9"]
        `shouldBe` RoomNow Playing 12 (Just 4) 61.5 (Just 200) (Just "Miles/So What.flac")
