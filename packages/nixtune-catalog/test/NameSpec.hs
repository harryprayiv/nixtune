module NameSpec (spec) where

import Data.Either (isLeft)
import Data.Text (Text)
import Nixtune.Catalog.Name
import Test.Hspec hiding (fit)

-- | A track of an album, tagged in full.
daydreamer :: Tagged
daydreamer =
  Tagged
    { tAlbumArtist = Just "Adele"
    , tArtist = Just "Adele"
    , tAlbum = Just "19"
    , tTitle = Just "Daydreamer"
    , tDate = Just "2008-01-28"
    , tRecording = Just "27e08fb0-1111-2222-3333-444444444444"
    , tTrack = Just 1
    , tDisc = Just 1
    , tTotalDiscs = Just 1
    , tExt = "mp3"
    }

path :: Tagged -> Either String ([Text], Text)
path t = (\n -> (nDirs n, nFile n)) <$> named t

spec :: Spec
spec = describe "a new file's name, from its tags" $ do
  describe "Picard's naming script" $ do
    it "names an album track as the script did" $
      path daydreamer `shouldBe` Right ([ "Adele", "19 (2008)" ], "01 [Adele_19] Daydreamer ~27e08fb0.mp3")
    it "puts the disc first when there is more than one" $
      path daydreamer { tDisc = Just 2, tTotalDiscs = Just 3, tTrack = Just 11 }
        `shouldBe` Right ([ "Adele", "19 (2008)" ], "02_11 [Adele_19] Daydreamer ~27e08fb0.mp3")
    it "leaves the year out when the file has no date" $
      path daydreamer { tDate = Nothing } `shouldBe` Right ([ "Adele", "19" ], "01 [Adele_19] Daydreamer ~27e08fb0.mp3")
    it "files under the artist when there is no album artist" $
      path daydreamer { tAlbumArtist = Nothing, tArtist = Just "Someone" }
        `shouldBe` Right ([ "Someone", "19 (2008)" ], "01 [Someone_19] Daydreamer ~27e08fb0.mp3")
    it "names a track with no album by its artist and title" $
      path daydreamer { tAlbum = Nothing } `shouldBe` Right ([ "Adele" ], "Adele_Daydreamer ~27e08fb0.mp3")
    it "turns a slash into an underscore, as Picard does before the script, and takes the script's characters out" $
      path daydreamer { tAlbumArtist = Just "AC/DC", tArtist = Just "Simon & Garfunkel", tAlbum = Just "Who's Next: Live!", tTitle = Just "What? #1 <b>" }
        `shouldBe` Right ([ "AC_DC", "Who's Next Live (2008)" ], "01 [Simon  Garfunkel_Who's Next Live] What_ 1 b ~27e08fb0.mp3")
    it "starts a folder with an underscore where its name starts with a dot" $
      (fst <$> path daydreamer { tAlbumArtist = Just "Metallica", tAlbum = Just "...And Justice for All", tDate = Just "1988" })
        `shouldBe` Right [ "Metallica", "_..And Justice for All (1988)" ]
    it "puts the extension in lower case" $
      (snd <$> path daydreamer { tExt = "FLAC" }) `shouldBe` Right "01 [Adele_19] Daydreamer ~27e08fb0.flac"
    it "numbers a track with no number 00, as Picard's $num does" $
      (snd <$> path daydreamer { tTrack = Nothing }) `shouldBe` Right "00 [Adele_19] Daydreamer ~27e08fb0.mp3"
    -- Every case below is a name from the owner's library, set beside
    -- the tags of the same file (2026-12-24, `nixtune-catalog names`
    -- and the queue's dry run on blade).
    it "writes a curly apostrophe straight, a long dash as a hyphen and an ellipsis as three dots" $ do
      path daydreamer { tAlbumArtist = Just "112", tArtist = Just "112", tAlbum = Just "Part III", tDate = Just "2001", tTitle = Just "It\8217s Over Now", tDisc = Just 1, tTotalDiscs = Just 2, tTrack = Just 3 }
        `shouldBe` Right ([ "112", "Part III (2001)" ], "01_03 [112_Part III] It's Over Now ~27e08fb0.mp3")
      (fst <$> path daydreamer { tAlbumArtist = Just "2Pac featuring K\8208Ci & JoJo", tAlbum = Just "How Do U Want It", tDate = Just "1996" })
        `shouldBe` Right [ "2Pac featuring K-Ci  JoJo", "How Do U Want It (1996)" ]
      (fst <$> path daydreamer { tAlbumArtist = Just "2Pac", tAlbum = Just "Strictly 4 My N.I.G.G.A.Z\8230", tDate = Just "1993" })
        `shouldBe` Right [ "2Pac", "Strictly 4 My N.I.G.G.A.Z... (1993)" ]
    it "takes the accent off a letter" $
      (snd <$> path daydreamer { tArtist = Just "Johann Sebastian Bach", tAlbum = Just "Orgelb\252chlein", tTitle = Just "Komm, Gott Sch\246pfer, Pr\233lude, Bourr\233e, Pr\228ludium", tTrack = Just 38 })
        `shouldBe` Right "38 [Johann Sebastian Bach_Orgelbuchlein] Komm, Gott Schopfer, Prelude, Bourree, Praludium ~27e08fb0.mp3"
    it "writes an underscore for each character that has no plain form" $
      path daydreamer { tAlbumArtist = Just "\12475\12452\12531\12488\12501\12457\12540", tArtist = Just "\12475\12452\12531\12488\12501\12457\12540", tAlbum = Just "\12467\12531\12503\12522\12540\12488\12539\12467\12524\12463\12471\12519\12531 1984\8211\&1986", tDate = Just "2018", tTitle = Just "\22826\38525\12434\25265\12365\12375\12417\12429", tDisc = Just 1, tTotalDiscs = Just 2, tTrack = Just 16 }
        `shouldBe` Right ([ "_______", "_____________ 1984-1986 (2018)" ], "01_16 [_____________________ 1984-1986] ________ ~27e08fb0.mp3")
    it "writes a double quote as an underscore, and ends a folder in an underscore where it would end in a dot" $ do
      (snd <$> path daydreamer { tTitle = Just "Versus III \"Jesus Christus, Gottes Sohn\"" })
        `shouldBe` Right "01 [Adele_19] Versus III _Jesus Christus, Gottes Sohn_ ~27e08fb0.mp3"
      path daydreamer { tAlbumArtist = Just "1910 Fruitgum Co.", tArtist = Just "1910 Fruitgum Co.", tAlbum = Just "1910 Fruitgum Co.", tDate = Just "1995", tTitle = Just "Simon Says" }
        `shouldBe` Right ([ "1910 Fruitgum Co_", "1910 Fruitgum Co. (1995)" ], "01 [1910 Fruitgum Co._1910 Fruitgum Co.] Simon Says ~27e08fb0.mp3")
    it "takes the digits a date starts with for the year, however many" $ do
      (fst <$> path daydreamer { tDate = Just "20170831" }) `shouldBe` Right [ "Adele", "19 (20170831)" ]
      (fst <$> path daydreamer { tDate = Just "circa 1970" }) `shouldBe` Right [ "Adele", "19 ()" ]
    it "puts an underscore after a name Windows keeps for itself" $
      (fst <$> path daydreamer { tAlbumArtist = Just "Con", tAlbum = Just "Aux" , tDate = Nothing }) `shouldBe` Right [ "Con_", "Aux_" ]
    it "gives no name to a file with no recording id, no title or no artist" $ do
      named daydreamer { tRecording = Nothing } `shouldSatisfy` isLeft
      named daydreamer { tRecording = Just "not an id" } `shouldSatisfy` isLeft
      named daydreamer { tTitle = Just "  " } `shouldSatisfy` isLeft
      named daydreamer { tAlbumArtist = Nothing, tArtist = Nothing } `shouldSatisfy` isLeft
    it "reads the number of discs from its own tag or from 1/2" $ do
      totalDiscsFrom (Just "2") Nothing `shouldBe` Just 2
      totalDiscsFrom Nothing (Just "1/3") `shouldBe` Just 3
      totalDiscsFrom Nothing (Just "1") `shouldBe` Nothing
  describe "music.sh's name" $ do
    it "takes a name that ends in ~ and eight hex digits, with or without a (1)" $ do
      inPattern "01 [Adele_19] Daydreamer ~27e08fb0.mp3" `shouldBe` True
      inPattern "01 [Adele_19] Daydreamer ~27e08fb0 (1).mp3" `shouldBe` True
      inPattern "01 [Adele_19] Daydreamer ~27E08FB0(12).flac" `shouldBe` True
      inPattern "01 [Adele_19] Daydreamer.mp3" `shouldBe` False
      inPattern "01 [Adele_19] Daydreamer ~27e08fb.mp3" `shouldBe` False
      inPattern "01 [Adele_19] Daydreamer ~27e08fb0" `shouldBe` False
      inPattern "cover ~27e08fb0 (x).jpg" `shouldBe` False
    it "adds the checksum before the extension and drops a (1)" $ do
      shelfName "a50dcafb" "01 [Adele_19] Daydreamer ~27e08fb0.mp3" `shouldBe` "01 [Adele_19] Daydreamer ~27e08fb0_~a50dcafb.mp3"
      shelfName "a50dcafb" "01 [Adele_19] Daydreamer ~27e08fb0 (1).mp3" `shouldBe` "01 [Adele_19] Daydreamer ~27e08fb0_~a50dcafb.mp3"
  describe "a file already in the library, set against its tags" $ do
    it "is the same when its folder and name are what the tags give" $
      fit daydreamer "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0_~a50dcafb.mp3" `shouldBe` Same
    it "says the folder or the name differs, and what the tags give" $ do
      fit daydreamer "Adele/19/01 [Adele_19] Daydreamer ~27e08fb0_~a50dcafb.mp3" `shouldBe` OtherFolder "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0.mp3"
      fit daydreamer "Adele/19 (2008)/01 [Adele_19] Day Dreamer ~27e08fb0_~a50dcafb.mp3" `shouldBe` OtherName "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0.mp3"
    it "leaves out a file music.sh did not name" $
      fit daydreamer "Adele/19 (2008)/01 Daydreamer.mp3" `shouldBe` NotShelved
