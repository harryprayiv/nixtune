module TidySpec (spec) where

import Control.Monad (forM_)
import Data.ByteString.Char8 qualified as B
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import Nixtune.Catalog.Name (Tagged (..))
import Nixtune.Catalog.Tidy
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory, listDirectory, removePathForcibly)
import System.IO (IOMode (AppendMode), withFile)
import System.Posix.Process (getProcessID)
import Test.Hspec

-- | Track `n` of an album by Cream, as its tags have it.
track :: Text -> Int -> Text -> Tagged
track albumArtist n title =
  Tagged
    { tAlbumArtist = Just albumArtist
    , tArtist = Just "Cream"
    , tAlbum = Just "Disraeli Gears"
    , tTitle = Just title
    , tDate = Just "1986"
    , tRecording = Just ("0000000" <> T.pack (show n) <> "-1111-2222-3333-444444444444")
    , tTrack = Just n
    , tDisc = Nothing
    , tTotalDiscs = Nothing
    , tExt = "flac"
    }

inHq, plain, elsewhere :: Int -> Text -> Text
inHq n title = "Cream/Disraeli Gears (1986) [HQ]/0" <> T.pack (show n) <> " [Cream_Disraeli Gears] " <> title <> " ~0000000" <> T.pack (show n) <> "_~aaaaaaa" <> T.pack (show n) <> ".flac"
plain n title = "Cream/Disraeli Gears (1986)/0" <> T.pack (show n) <> " [Cream_Disraeli Gears] " <> title <> " ~0000000" <> T.pack (show n) <> "_~aaaaaaa" <> T.pack (show n) <> ".flac"
elsewhere n title = "Eric Clapton/Disraeli Gears (1986)/0" <> T.pack (show n) <> " [Cream_Disraeli Gears] " <> title <> " ~0000000" <> T.pack (show n) <> "_~aaaaaaa" <> T.pack (show n) <> ".flac"

-- | Every file under a directory with what it holds, as paths below it.
tree :: FilePath -> IO [(FilePath, B.ByteString)]
tree dir = do
  names <- listDirectory dir
  fmap (sort . concat) $ mapM (\n -> do
    isDir <- doesDirectoryExist (dir <> "/" <> n)
    if isDir
      then map (\(p, c) -> (n <> "/" <> p, c)) <$> tree (dir <> "/" <> n)
      else (\c -> [ (n, c) ]) <$> B.readFile (dir <> "/" <> n)) names

withRoot :: String -> (FilePath -> IO a) -> IO a
withRoot label act = do
  pid <- getProcessID
  tmp <- getTemporaryDirectory
  let base = tmp <> "/nixtune-tidy-test-" <> show pid <> "-" <> label
  removePathForcibly base
  createDirectoryIfMissing True base
  r <- act base
  removePathForcibly base
  pure r

spec :: Spec
spec = describe "putting library files where their tags say" $ do
  describe "the plan" $ do
    it "moves a file out of a folder marked [HQ] into the folder its tags give, under the same name" $
      plan False Nothing [ (inHq 1 "Strange Brew", track "Cream" 1 "Strange Brew") ] `shouldBe` ([ Move (inHq 1 "Strange Brew") (plain 1 "Strange Brew") ], [])
    it "leaves alone a file that is where its tags put it" $
      plan True Nothing [ (plain 1 "Strange Brew", track "Cream" 1 "Strange Brew") ] `shouldBe` ([], [])
    it "moves a file whose tags name another artist only when told to move everything" $ do
      plan False Nothing [ (plain 2 "Sunshine", track "Eric Clapton" 2 "Sunshine") ] `shouldBe` ([], [])
      plan True Nothing [ (plain 2 "Sunshine", track "Eric Clapton" 2 "Sunshine") ] `shouldBe` ([ Move (plain 2 "Sunshine") (elsewhere 2 "Sunshine") ], [])
    it "never moves a file onto one that is there" $ do
      let (moves, left) = plan False Nothing [ (inHq 1 "Strange Brew", track "Cream" 1 "Strange Brew"), (plain 1 "Strange Brew", track "Cream" 1 "Strange Brew") ]
      moves `shouldBe` []
      map fst left `shouldBe` [ inHq 1 "Strange Brew" ]
    it "moves neither of two files that would get one name" $ do
      let other = T.replace "[HQ]" "[24-96]" (inHq 1 "Strange Brew")
          (moves, left) = plan False Nothing [ (inHq 1 "Strange Brew", track "Cream" 1 "Strange Brew"), (other, track "Cream" 1 "Strange Brew") ]
      moves `shouldBe` []
      sort (map fst left) `shouldBe` sort [ inHq 1 "Strange Brew", other ]
    it "takes a named mark off the folder of a file its tags have no move for, and only that mark" $ do
      -- Tagged for another artist, so more than the mark differs; and a
      -- file whose tags cannot name it at all.
      let drifted = (inHq 2 "Sunshine", track "Eric Clapton" 2 "Sunshine")
          untagged = ("Bill Bryson/A Walk (2004) [HQ]/05_03 Track 3 ~e65e7bd2_~2c12740a.wav", (track "x" 3 "x") { tRecording = Nothing })
          deluxe = ("Someone/An Album [Deluxe]/01 song ~e65e7bd2_~2c12740a.wav", (track "x" 3 "x") { tRecording = Nothing })
      plan False Nothing [ drifted, untagged, deluxe ] `shouldBe` ([], [])
      plan False (Just "HQ") [ drifted, untagged, deluxe ]
        `shouldBe` ( [ Move (fst untagged) "Bill Bryson/A Walk (2004)/05_03 Track 3 ~e65e7bd2_~2c12740a.wav", Move (inHq 2 "Sunshine") (plain 2 "Sunshine") ]
                   , []
                   )
      -- With everything asked for, the tags decide where the drifted
      -- one goes, and the mark is taken off the other.
      fst (plan True (Just "HQ") [ drifted, untagged ])
        `shouldBe` [ Move (fst untagged) "Bill Bryson/A Walk (2004)/05_03 Track 3 ~e65e7bd2_~2c12740a.wav", Move (inHq 2 "Sunshine") (elsewhere 2 "Sunshine") ]
  describe "the moves" $ do
    let lay root = do
          let hq = root <> "/Cream/Disraeli Gears (1986) [HQ]"
              there = root <> "/Cream/Disraeli Gears (1986)"
          createDirectoryIfMissing True hq
          createDirectoryIfMissing True there
          forM_ [ (1 :: Int, "Strange Brew"), (2, "Sunshine") ] $ \(n, t) -> B.writeFile (root <> "/" <> T.unpack (inHq n t)) (B.pack (show n))
          B.writeFile (hq <> "/.checksums") "aaaaaaa1  01 [Cream_Disraeli Gears] Strange Brew ~00000001_~aaaaaaa1.flac\naaaaaaa2  02 [Cream_Disraeli Gears] Sunshine ~00000002_~aaaaaaa2.flac\n"
          B.writeFile (hq <> "/cover.jpg") "picture"
          B.writeFile (root <> "/" <> T.unpack (plain 3 "Tales")) "3"
          B.writeFile (there <> "/.checksums") "aaaaaaa3  03 [Cream_Disraeli Gears] Tales ~00000003_~aaaaaaa3.flac\n"
        whole root m = Move (T.pack root <> "/" <> mFrom m) (T.pack root <> "/" <> mTo m)
        moves = [ Move (inHq n t) (plain n t) | (n, t) <- [ (1, "Strange Brew"), (2, "Sunshine") ] ]
    it "renames each file, takes its checksum line and the folder's cover with it, and leaves no empty folder" $ withRoot "apply" $ \root -> do
      lay root
      (done, failed) <- withFile (root <> "/.tidy_log") AppendMode (\h -> apply (Just h) (map (whole root) moves))
      (done, failed) `shouldBe` (2, [])
      now' <- tree root
      map fst now'
        `shouldBe` sort
          [ ".tidy_log"
          , "Cream/Disraeli Gears (1986)/.checksums"
          , "Cream/Disraeli Gears (1986)/cover.jpg"
          , T.unpack (plain 1 "Strange Brew")
          , T.unpack (plain 2 "Sunshine")
          , T.unpack (plain 3 "Tales")
          ]
      lookup (T.unpack (plain 2 "Sunshine")) now' `shouldBe` Just "2"
      (sort . B.lines <$> B.readFile (root <> "/Cream/Disraeli Gears (1986)/.checksums"))
        `shouldReturn` [ "aaaaaaa1  01 [Cream_Disraeli Gears] Strange Brew ~00000001_~aaaaaaa1.flac"
                       , "aaaaaaa2  02 [Cream_Disraeli Gears] Sunshine ~00000002_~aaaaaaa2.flac"
                       , "aaaaaaa3  03 [Cream_Disraeli Gears] Tales ~00000003_~aaaaaaa3.flac"
                       ]
    it "removes an emptied folder that holds nothing but the NAS's @eaDir, and says a moved file is already moved" $ withRoot "eadir" $ \root -> do
      lay root
      let hq = root <> "/Cream/Disraeli Gears (1986) [HQ]"
      createDirectoryIfMissing True (hq <> "/@eaDir/something")
      B.writeFile (hq <> "/@eaDir/something/thumb") "x"
      (done, _) <- apply Nothing (map (whole root) moves)
      done `shouldBe` 2
      doesDirectoryExist hq `shouldReturn` False
      (_, again) <- apply Nothing (map (whole root) moves)
      map snd again `shouldBe` [ "it is already at its new place", "it is already at its new place" ]
    it "is put back exactly by its log" $ withRoot "undo" $ \root -> do
      lay root
      was <- tree root
      _ <- withFile (root <> "/.tidy_log") AppendMode (\h -> apply (Just h) (map (whole root) moves))
      Right logged <- readLog (root <> "/.tidy_log")
      length logged `shouldBe` 3
      (back, failed) <- undo logged
      (back, failed) `shouldBe` (3, [])
      now' <- filter ((/= ".tidy_log") . fst) <$> tree root
      map (\(p, c) -> (p, sort (B.lines c))) now' `shouldBe` map (\(p, c) -> (p, sort (B.lines c))) was
      -- And a second undo finds nothing to do.
      undo logged `shouldReturn` (0, [])
    it "does not move a file onto something that has appeared since the plan was made, and moves the rest" $ withRoot "taken" $ \root -> do
      lay root
      B.writeFile (root <> "/" <> T.unpack (plain 1 "Strange Brew")) "someone else's"
      (done, failed) <- apply Nothing (map (whole root) moves)
      (done, map (mFrom . fst) failed) `shouldBe` (1, [ T.pack root <> "/" <> inHq 1 "Strange Brew" ])
      B.readFile (root <> "/" <> T.unpack (plain 1 "Strange Brew")) `shouldReturn` "someone else's"
      B.readFile (root <> "/" <> T.unpack (inHq 1 "Strange Brew")) `shouldReturn` "1"
  it "knows the root a log was written for, and a logged move as a playlist has it" $ withRoot "roots" $ \root -> do
    B.writeFile (root <> "/.tidy_log") "root=/srv/music\n/srv/music/A/B [HQ]/x.flac\t/srv/music/A/B/x.flac\n"
    roots <- logRoots (root <> "/.tidy_log")
    roots `shouldBe` [ "/srv/music" ]
    Right logged <- readLog (root <> "/.tidy_log")
    map (under roots) logged `shouldBe` [ Just (Move "A/B [HQ]/x.flac" "A/B/x.flac") ]
    under [ "/elsewhere" ] (Move "/srv/music/A/x" "/srv/music/B/x") `shouldBe` Nothing
  it "rewrites a moved file's line in a saved playlist, keeps the playlist as it was beside it, and can only say so" $ withRoot "lists" $ \root -> do
    let old = B.pack (T.unpack (inHq 1 "Strange Brew"))
        new = B.pack (T.unpack (plain 1 "Strange Brew"))
        moves = [ Move (inHq 1 "Strange Brew") (plain 1 "Strange Brew") ]
    B.writeFile (root <> "/mix.m3u") ("Other/song.mp3\n" <> old <> "\n")
    B.writeFile (root <> "/untouched.m3u") "Other/song.mp3\n"
    playlists False root moves `shouldReturn` [ ("mix.m3u", 1) ]
    B.readFile (root <> "/mix.m3u") `shouldReturn` ("Other/song.mp3\n" <> old <> "\n")
    playlists True root moves `shouldReturn` [ ("mix.m3u", 1) ]
    B.readFile (root <> "/mix.m3u") `shouldReturn` ("Other/song.mp3\n" <> new <> "\n")
    B.readFile (root <> "/mix.m3u.before-tidy") `shouldReturn` ("Other/song.mp3\n" <> old <> "\n")
    (sort <$> listDirectory root) `shouldReturn` [ "mix.m3u", "mix.m3u.before-tidy", "untouched.m3u" ]
