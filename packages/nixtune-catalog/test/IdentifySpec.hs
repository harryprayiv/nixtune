module IdentifySpec (spec) where

import Data.ByteString (ByteString)
import Data.List (sort)
import Nixtune.Catalog.Ask (Match (..), Medium (..), Release (..), Slot (..))
import Nixtune.Catalog.Ask qualified as Ask
import Nixtune.Catalog.Identify
import Nixtune.Catalog.Name (Tagged (..))
import Nixtune.Catalog.Name qualified as Name
import Test.Hspec

-- | A release of one disc whose tracks are these recordings, in order.
release :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> [ByteString] -> [ByteString] -> Release
release ident title by date kind kinds recordings =
  Release
    { relId = ident
    , relTitle = title
    , relArtist = by
    , relArtistIds = [ "artist-" <> by ]
    , relDate = date
    , relOfficial = True
    , relStatus = "Official"
    , relGroup = "group-" <> ident
    , relKind = kind
    , relKinds = kinds
    , relMedia = [ Medium 1 (length recordings) [ Slot n ("track-" <> ident <> "-" <> r) r ("Title " <> r) by [ "artist-" <> by ] | (n, r) <- zip [ 1 .. ] recordings ] ]
    }

heard :: FilePath -> [ByteString] -> Heard
heard file recordings = Heard file recordings Nothing Nothing Nothing

placedOn :: ([(FilePath, Pick)], [FilePath]) -> [(FilePath, ByteString, Int)]
placedOn (picked, _) = sort [ (file, relId (pRelease p), sPosition (pSlot p)) | (file, p) <- picked ]

said :: ByteString -> Double -> Int -> Ask.Named
said ident secs sources = Ask.Named ident (Just secs) (Just "t") (Just "a") (Just sources)

spec :: Spec
spec = describe "saying what a new file is from its sound" $ do
  describe "the recordings a sound may be" $ do
    it "are the ones under a match AcoustID is sure of, the most often said first" $
      candidates (Just 200) Nothing [ Match "s" 0.95 [ said "r1" 200 12, said "r2" 201 40 ], Match "weak" 0.5 [ said "r9" 200 500 ] ] `shouldBe` [ "r2", "r1" ]
    it "leave out a recording of another length, and one hardly anybody has said" $
      candidates (Just 200) Nothing [ Match "s" 0.95 [ said "long" 260 90, said "stray" 200 2, said "r" 199 80 ] ] `shouldBe` [ "r" ]
    it "come down to the one the file's tags name, when the sound agrees with the tags" $
      candidates (Just 200) (Just "R1") [ Match "s" 0.95 [ said "r1" 200 12, said "r2" 201 40 ] ] `shouldBe` [ "r1" ]
    it "ignore a tag the sound contradicts" $
      candidates (Just 200) (Just "other") [ Match "s" 0.95 [ said "r1" 200 12 ] ] `shouldBe` [ "r1" ]
    it "are none for a sound AcoustID does not know" $
      candidates (Just 200) (Just "r1") [] `shouldBe` []
  describe "placing a folder" $ do
    let album = release "album" "Kind of Blue" "Miles Davis" "1959-08-17" "Album" [] [ "r1", "r2", "r3" ]
        reissue = release "reissue" "Kind of Blue" "Miles Davis" "1997" "Album" [] [ "r1", "r2", "r3", "r4" ]
        box = release "box" "The Complete Columbia Recordings" "Miles Davis" "2000" "Album" [ "Compilation" ] [ "r1", "r2", "r3", "r4", "r5", "r6", "r7" ]
        hits = release "hits" "Jazz Greats" "Various Artists" "1958" "Album" [ "Compilation" ] [ "x", "r2" ]
    it "puts an album on the release it fills, not on the reissue or the box that also have it" $
      placedOn (choose [ box, reissue, hits, album ] [ heard "a" [ "r1" ], heard "b" [ "r2" ], heard "c" [ "r3" ] ])
        `shouldBe` [ ("a", "album", 1), ("b", "album", 2), ("c", "album", 3) ]
    it "puts the reissue's four files on the reissue" $
      placedOn (choose [ box, reissue, hits, album ] [ heard "a" [ "r1" ], heard "b" [ "r2" ], heard "c" [ "r3" ], heard "d" [ "r4" ] ])
        `shouldBe` [ ("a", "reissue", 1), ("b", "reissue", 2), ("c", "reissue", 3), ("d", "reissue", 4) ]
    it "puts a file on its own on the earliest official album, not on a compilation that is older" $
      placedOn (choose [ box, reissue, hits, album ] [ heard "b" [ "r2" ] ]) `shouldBe` [ ("b", "album", 2) ]
    it "keeps three players' recordings of one piece apart, each on its own release" $ do
      -- What Picard filed under one album on 2026-12-24.
      let hamada = release "hamada" "Goldberg Variations" "Aya Hamada" "2023" "Album" [] [ "h1", "h2" ]
          gould = release "gould" "Goldberg Variations" "Glenn Gould" "1956" "Album" [] [ "g1", "g2" ]
          tureck = release "tureck" "Goldberg Variations" "Rosalyn Tureck" "1999" "Album" [] [ "t1", "t2" ]
      placedOn (choose [ hamada, gould, tureck ] [ heard "v1 a" [ "g1" ], heard "v1 b" [ "h1" ], heard "v1 c" [ "t1" ], heard "v2 a" [ "h2" ], heard "v2 b" [ "t2" ], heard "v2 c" [ "g2" ] ])
        `shouldBe` [ ("v1 a", "gould", 1), ("v1 b", "hamada", 1), ("v1 c", "tureck", 1), ("v2 a", "hamada", 2), ("v2 b", "tureck", 2), ("v2 c", "gould", 2) ]
    it "goes by the release the files' own tags name, when that release has their recordings" $
      placedOn (choose [ reissue, album ] [ (heard "a" [ "r1" ]) { hRelease = Just "reissue" }, (heard "b" [ "r2" ]) { hRelease = Just "reissue" }, (heard "c" [ "r3" ]) { hRelease = Just "reissue" } ])
        `shouldBe` [ ("a", "reissue", 1), ("b", "reissue", 2), ("c", "reissue", 3) ]
    it "places a second copy of a track on the same track, and says which files no release has" $ do
      let (picked, lost) = choose [ album ] [ heard "a" [ "r1" ], heard "a again" [ "r1" ], heard "z" [ "nowhere" ] ]
      (placedOn (picked, []), sort lost) `shouldBe` ([ ("a", "album", 1), ("a again", "album", 1) ], [ "z" ])
    it "takes the recording a release has when the sound may be either of two" $
      placedOn (choose [ album ] [ heard "a" [ "twin", "r1" ] ]) `shouldBe` [ ("a", "album", 1) ]
  describe "the tags of a file that was placed" $ do
    let two = (release "rel" "Blue: Train" "John Coltrane" "1957-09" "Album" [] [ "aaaaaaaa-1111-2222-3333-444444444444", "r2" ]) { relMedia = [ Medium 1 2 [ Slot 2 "trk" "27e08fb0-1111-2222-3333-444444444444" "Moment's Notice" "John Coltrane" [ "art" ] ], Medium 2 5 [] ] }
        pick = Pick two (head (relMedia two)) (head (mSlots (head (relMedia two))))
    it "name it as Picard named it" $
      Name.named (taggedBy pick "flac") `shouldBe` Right (Name.Named [ "John Coltrane", "Blue Train (1957)" ] "01_02 [John Coltrane_Blue Train] Moment's Notice ~27e08fb0.flac")
    it "are written as Vorbis comments under Picard's names, the count apart from the number" $ do
      let tags = tagsToWrite pick "flac"
      lookup "MUSICBRAINZ_TRACKID" tags `shouldBe` Just "27e08fb0-1111-2222-3333-444444444444"
      lookup "MUSICBRAINZ_ALBUMID" tags `shouldBe` Just "rel"
      lookup "MUSICBRAINZ_RELEASETRACKID" tags `shouldBe` Just "trk"
      (lookup "track" tags, lookup "TRACKTOTAL" tags, lookup "disc" tags, lookup "TOTALDISCS" tags) `shouldBe` (Just "2", Just "2", Just "1", Just "2")
      (lookup "album_artist" tags, lookup "date" tags, lookup "RELEASETYPE" tags) `shouldBe` (Just "John Coltrane", Just "1957-09", Just "album")
    it "are written to an MP3 as ID3 has them: the number and the count as one, the ids under Picard's frame names" $ do
      let tags = tagsToWrite pick "MP3"
      (lookup "track" tags, lookup "disc" tags) `shouldBe` (Just "2/2", Just "1/2")
      lookup "MusicBrainz Album Id" tags `shouldBe` Just "rel"
      lookup "MusicBrainz Track Id" tags `shouldBe` Just "27e08fb0-1111-2222-3333-444444444444"
      lookup "MUSICBRAINZ_ALBUMID" tags `shouldBe` Nothing
    it "say which kinds of file tags are written to" $
      map retaggable [ "flac", "MP3", "opus", "ogg", "m4a", "wav" ] `shouldBe` [ True, True, True, True, False, False ]
  it "counts on the tagged date surviving as the release gives it" $
    tDate (taggedBy (Pick (release "r" "T" "A" "" "Album" [] [ "x" ]) (Medium 1 1 []) (Slot 1 "t" "x" "S" "A" [])) "flac") `shouldBe` Nothing
