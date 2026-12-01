module ProbeSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Probe
import Test.Hspec

flac :: ByteString
flac =
  B.unlines
    [ "streams.stream.0.codec_name=\"flac\""
    , "streams.stream.0.sample_rate=\"96000\""
    , "streams.stream.0.channels=2"
    , "streams.stream.0.bits_per_sample=0"
    , "streams.stream.0.bits_per_raw_sample=\"24\""
    , "format.duration=\"311.266667\""
    , "format.bit_rate=\"2890123\""
    , "format.tags.TITLE=\"Voodoo Child (Slight Return)\""
    , "format.tags.ARTIST=\"The Jimi Hendrix Experience\""
    , "format.tags.album_artist=\"The Jimi Hendrix Experience\""
    , "format.tags.ALBUM=\"Electric Ladyland\""
    , "format.tags.track=\"16/16\""
    , "format.tags.DISCNUMBER=\"1\""
    , "format.tags.DATE=\"1968-10-16\""
    , "format.tags.ORIGINALDATE=\"1968\""
    , "format.tags.MUSICBRAINZ_TRACKID=\"aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa\""
    , "format.tags.MUSICBRAINZ_RELEASETRACKID=\"bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb\""
    , "format.tags.MUSICBRAINZ_ALBUMID=\"cccccccc-cccc-4ccc-8ccc-cccccccccccc\""
    , "format.tags.MUSICBRAINZ_RELEASEGROUPID=\"dddddddd-dddd-4ddd-8ddd-dddddddddddd\""
    , "format.tags.ISRC=\"USMC16891234\""
    , "format.tags.COMMENT=\"he said \\\"hello\\\"\\nand left\""
    , "format.tags.METADATA_BLOCK_PICTURE=\"" <> B.replicate 9000 'A' <> "\""
    ]

mp4 :: ByteString
mp4 =
  B.unlines
    [ "streams.stream.0.codec_name=\"alac\""
    , "format.tags.title=\"So What\""
    , "format.tags.MusicBrainz_Track_Id=\"eeeeeeee-eeee-4eee-8eee-eeeeeeeeeeee\""
    , "format.tags.MusicBrainz_Album_Id=\"ffffffff-ffff-4fff-8fff-ffffffffffff\""
    , "format.tags.disc=\"2/2\""
    ]

ogg :: ByteString
ogg =
  B.unlines
    [ "streams.stream.0.codec_name=\"opus\""
    , "streams.stream.0.tags.TITLE=\"Blue in Green\""
    , "streams.stream.0.tags.musicbrainz_trackid=\"99999999-9999-4999-8999-999999999999\""
    ]

-- | An ID3v2 tag holding one text frame and then a UFID frame.
id3 :: Int -> ByteString
id3 major = "ID3" <> BS.pack [ fromIntegral major, 0, 0 ] <> size4 (BS.length body) <> body <> "\xff\xfb audio"
  where
    size4 n = BS.pack [ 0, 0, fromIntegral (n `div` 128), fromIntegral (n `mod` 128) ]
    frame name payload = name <> size4 (BS.length payload) <> BS.pack [ 0, 0 ] <> payload
    body =
      frame "TIT2" "\x03So What"
        <> frame "UFID" ("http://musicbrainz.org\0" <> "12345678-1234-4234-8234-123456789abc")
        <> BS.replicate 20 0

spec :: Spec
spec = describe "the probe" $ do
  it "makes one name of a tag however the file spells it" $
    map normal [ "MUSICBRAINZ_TRACKID", "MusicBrainz Track Id", "musicbrainz_trackid", "MusicBrainz_Track_Id" ] `shouldBe` replicate 4 "musicbrainztrackid"
  it "reads the number a track or disc tag starts with" $
    map leadingNumber [ "3/12", "03", " 7", "A1", "", "2822400", "12345678901" ] `shouldBe` [ Just 3, Just 3, Just 7, Nothing, Nothing, Just 2822400, Nothing ]
  it "unescapes a quoted value" $
    lookup "format.tags.COMMENT" (parseFlat flac) `shouldBe` Just "he said \"hello\"\nand left"
  it "fills every column a FLAC tagged by Picard has" $ do
    let f = factsFrom "hash" Nothing (parseFlat flac)
    (title f, artist f, albumArtist f, album f) `shouldBe` (Just "Voodoo Child (Slight Return)", Just "The Jimi Hendrix Experience", Just "The Jimi Hendrix Experience", Just "Electric Ladyland")
    (disc f, track f, date f, originalDate f) `shouldBe` (Just 1, Just 16, Just "1968-10-16", Just "1968")
    (durationMs f, codec f, sampleRate f, bits f, channels f, bitRate f) `shouldBe` (Just 311267, Just "flac", Just 96000, Just 24, Just 2, Just 2890123)
    (mbRecording f, mbTrack f) `shouldBe` (Just "aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa", Just "bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb")
    (mbRelease f, mbReleaseGroup f, isrc f) `shouldBe` (Just "cccccccc-cccc-4ccc-8ccc-cccccccccccc", Just "dddddddd-dddd-4ddd-8ddd-dddddddddddd", Just "USMC16891234")
    audioId f `shouldBe` "hash"
  it "keeps every tag but one too long to be a tag" $ do
    let names = map fst (tags (factsFrom "h" Nothing (parseFlat flac)))
    names `shouldContain` [ "comment" ]
    names `shouldNotContain` [ "metadatablockpicture" ]
  it "reads the names an MP4 uses" $ do
    let f = factsFrom "h" Nothing (parseFlat mp4)
    (mbRecording f, mbRelease f, disc f) `shouldBe` (Just "eeeeeeee-eeee-4eee-8eee-eeeeeeeeeeee", Just "ffffffff-ffff-4fff-8fff-ffffffffffff", Just 2)
  it "reads tags kept on the audio stream, as Ogg and Opus do" $ do
    let f = factsFrom "h" Nothing (parseFlat ogg)
    (title f, mbRecording f) `shouldBe` (Just "Blue in Green", Just "99999999-9999-4999-8999-999999999999")
  it "takes the recording id from an MP3's UFID frame when no tag gives it" $ do
    mbRecording (factsFrom "h" (Just "from-ufid") []) `shouldBe` Just "from-ufid"
    mbRecording (factsFrom "h" (Just "from-ufid") (parseFlat ogg)) `shouldBe` Just "99999999-9999-4999-8999-999999999999"
  it "finds the UFID frame in an ID3v2.3 and an ID3v2.4 tag" $ do
    ufid (id3 3) `shouldBe` Just "12345678-1234-4234-8234-123456789abc"
    ufid (id3 4) `shouldBe` Just "12345678-1234-4234-8234-123456789abc"
  it "finds nothing in a file with no ID3 tag, or a cut one" $ do
    ufid "fLaC and the rest" `shouldBe` Nothing
    ufid (BS.take 30 (id3 3)) `shouldBe` Nothing
    ufid "" `shouldBe` Nothing
