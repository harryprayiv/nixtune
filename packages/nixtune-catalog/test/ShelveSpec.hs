module ShelveSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Map.Strict qualified as M
import Nixtune.Catalog.Crc (crc32, crcOfFile, hex)
import Nixtune.Catalog.Probe (Facts (..), factsFrom)
import Nixtune.Catalog.Shelve
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, listDirectory, removePathForcibly)
import System.Posix.Process (getProcessID)
import Test.Hspec

-- | Tags, as a probe would have read them, for a file whose name
-- starts with a title. A name that starts with "untagged" has none.
tagsFor :: FilePath -> Either String Facts
tagsFor file
  | "broken" `B.isInfixOf` B.pack file = Left "ffprobe ended with 1"
  | "untagged" `B.isInfixOf` B.pack file = Right (factsFrom "hash" Nothing [])
  | otherwise =
      Right
        ( factsFrom
            "hash"
            Nothing
            [ ("format.tags.title", B.takeWhile (/= '.') (B.pack name))
            , ("format.tags.artist", "Adele")
            , ("format.tags.album", "19")
            , ("format.tags.date", "2008-01-28")
            , ("format.tags.track", "1/12")
            , ("format.tags.MUSICBRAINZ_TRACKID", "27e08fb0-1111-2222-3333-444444444444")
            ]
        )
  where
    name = reverse (takeWhile (/= '/') (reverse file))

-- | Three empty directories of this test's own, and the settings to
-- work in them.
withPlaces :: String -> (Places -> IO a) -> IO a
withPlaces label act = do
  pid <- getProcessID
  tmp <- getTemporaryDirectory
  let base = tmp <> "/nixtune-shelve-test-" <> show pid <> "-" <> label
      p = Places (base <> "/queue") (base <> "/renamed") (base <> "/library")
  removePathForcibly base
  forM_ [ pQueue p, pRenamed p, pLibrary p ] (createDirectoryIfMissing True)
  r <- act p
  removePathForcibly base
  pure r

does :: Bool -> Does
does dry = Does (pure ()) (const (pure ())) (pure . tagsFor) dry 0 False Nothing M.empty 600

-- | Every file under a directory, as paths below it.
tree :: FilePath -> IO [FilePath]
tree dir = do
  names <- listDirectory dir
  fmap (sort . concat) $ mapM (\n -> do
    isDir <- doesDirectoryExist (dir <> "/" <> n)
    if isDir then map ((n <> "/") <>) <$> tree (dir <> "/" <> n) else pure [ n ]) names

-- cbf43926 is the checksum of "123456789".
spec :: Spec
spec = describe "putting new music away" $ do
  describe "the checksum" $ do
    it "is the CRC-32 that toybox, zlib and gzip compute" $ do
      hex (crc32 "123456789") `shouldBe` "cbf43926"
      hex (crc32 "") `shouldBe` "00000000"
      hex (crc32 "The quick brown fox jumps over the lazy dog") `shouldBe` "414fa339"
    it "is the same read from a file" $ withPlaces "crc" $ \p -> do
      BL.writeFile (pQueue p <> "/x") (BL.replicate 3000000 'a' <> "123456789")
      fromFile <- crcOfFile (pQueue p <> "/x")
      fromFile `shouldBe` Right (hex (crc32 (BL.replicate 3000000 'a' <> "123456789")))
  it "reads a .checksums file: a checksum, two spaces, a name" $
    cacheLines "a50dcafb  01 [Adele_19] Daydreamer ~27e08fb0.mp3\nnot a line\nabc  short\n" `shouldBe` [ ("a50dcafb", "01 [Adele_19] Daydreamer ~27e08fb0.mp3") ]
  it "moves a new file to its name, copies it into the library with its checksum, and writes down that it did" $ withPlaces "whole" $ \p -> do
    createDirectoryIfMissing True (pQueue p <> "/some download")
    B.writeFile (pQueue p <> "/some download/Daydreamer.MP3") "123456789"
    Right (t, notes) <- shelve (does False) p
    (tTaken t, tCopied t, tHeld t, tFailed t) `shouldBe` (1, 1, 0, 0)
    map nFate notes `shouldBe` [ Shelved ]
    map nCameFrom notes `shouldBe` [ Just (pQueue p <> "/some download/Daydreamer.MP3") ]
    tree (pQueue p) `shouldReturn` []
    tree (pRenamed p) `shouldReturn` [ "Adele/19 (2008)/.checksums", "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0.mp3" ]
    tree (pLibrary p) `shouldReturn` [ ".sync_log", "Adele/19 (2008)/.checksums", "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0_~cbf43926.mp3" ]
    B.readFile (pLibrary p <> "/Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0_~cbf43926.mp3") `shouldReturn` "123456789"
    B.readFile (pLibrary p <> "/Adele/19 (2008)/.checksums") `shouldReturn` "cbf43926  01 [Adele_19] Daydreamer ~27e08fb0_~cbf43926.mp3\n"
    B.readFile (pRenamed p <> "/Adele/19 (2008)/.checksums") `shouldReturn` "cbf43926  01 [Adele_19] Daydreamer ~27e08fb0.mp3\n"
    log' <- B.readFile (pLibrary p <> "/.sync_log")
    B.drop 21 log' `shouldBe` " COPY Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0.mp3 -> Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0_~cbf43926.mp3\n"
    -- And a second run finds it there and does nothing.
    was <- tree (pLibrary p)
    Right (again, notes') <- shelve (does False) p
    (tTaken again, tCopied again, tThere again, notes') `shouldBe` (0, 0, 1, [])
    tree (pLibrary p) `shouldReturn` was
  it "leaves a file its tags cannot name in the queue, and says why" $ withPlaces "held" $ \p -> do
    B.writeFile (pQueue p <> "/untagged.flac") "abc"
    B.writeFile (pQueue p <> "/broken.flac") "abc"
    Right (t, notes) <- shelve (does False) p
    (tTaken t, tCopied t, tHeld t) `shouldBe` (0, 0, 2)
    map (\n -> (nFate n, nReason n)) notes
      `shouldBe` [ (Held, "it could not be read: ffprobe ended with 1"), (Held, "it has no MusicBrainz recording id in its tags") ]
    tree (pQueue p) `shouldReturn` [ "broken.flac", "untagged.flac" ]
    tree (pLibrary p) `shouldReturn` []
  it "gives a second file of the same name a (1), as Picard did, and the library still gets one copy" $ withPlaces "again" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    Right _ <- shelve (does False) p
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    Right (t, _) <- shelve (does False) p
    (tTaken t, tCopied t, tThere t) `shouldBe` (1, 0, 2)
    tree (pRenamed p) `shouldReturn` [ "Adele/19 (2008)/.checksums", "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0 (1).mp3", "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0.mp3" ]
    (filter (/= ".sync_log") <$> tree (pLibrary p)) `shouldReturn` [ "Adele/19 (2008)/.checksums", "Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0_~cbf43926.mp3" ]
  it "does not copy a file whose checksum the library folder already has under another name" $ withPlaces "dup" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    B.writeFile (pQueue p <> "/Other.mp3") "123456789"
    Right (t, notes) <- shelve (does False) p
    (tTaken t, tCopied t, tDuplicate t) `shouldBe` (2, 1, 1)
    sort (map nFate notes) `shouldBe` sort [ Shelved, Duplicate ]
    (length . filter (/= ".sync_log") <$> tree (pLibrary p)) `shouldReturn` 2
  it "copies what was already in the renamed directory, and passes over names music.sh did not take" $ withPlaces "renamed" $ \p -> do
    createDirectoryIfMissing True (pRenamed p <> "/A/B (2001)")
    B.writeFile (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac") "123456789"
    B.writeFile (pRenamed p <> "/A/B (2001)/02 no id.flac") "x"
    Right (t, _) <- shelve (does False) p
    (tCopied t, tPassed t) `shouldBe` (1, 1)
    doesFileExist (pLibrary p <> "/A/B (2001)/01 [A_B] C ~0123abcd_~cbf43926.flac") `shouldReturn` True
  it "writes nothing anywhere on a dry run, and says what it would do" $ withPlaces "dry" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    createDirectoryIfMissing True (pRenamed p <> "/A/B (2001)")
    B.writeFile (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac") "123456789"
    said <- newIORef []
    Right (t, _) <- shelve (does True) { dSay = \l -> modifyIORef' said (l :) } p
    (tTaken t, tCopied t) `shouldBe` (1, 1)
    tree (pQueue p) `shouldReturn` [ "Daydreamer.mp3" ]
    tree (pRenamed p) `shouldReturn` [ "A/B (2001)/01 [A_B] C ~0123abcd.flac" ]
    tree (pLibrary p) `shouldReturn` []
    (sort <$> readIORef said)
      `shouldReturn` [ "shelve: [WOULD COPY] A/B (2001)/01 [A_B] C ~0123abcd.flac -> A/B (2001)/01 [A_B] C ~0123abcd_~cbf43926.flac"
                     , "shelve: [WOULD TAKE IN] Daydreamer.mp3 -> Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0.mp3"
                     ]
  it "removes a renamed file once the library holds the same bytes, when asked to, and only then" $ withPlaces "remove" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    B.writeFile (pQueue p <> "/Other.mp3") "123456789"
    createDirectoryIfMissing True (pRenamed p <> "/A/B (2001)")
    B.writeFile (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac") "123456789"
    -- Without being asked, nothing is removed.
    Right (kept, _) <- shelve (does False) p
    tRemoved kept `shouldBe` 0
    (length <$> tree (pRenamed p)) `shouldReturn` 5
    -- The library's copy of one is changed behind its back: that
    -- renamed file is not the same any more and stays.
    B.writeFile (pLibrary p <> "/A/B (2001)/01 [A_B] C ~0123abcd_~cbf43926.flac") "12345678X"
    Right (dry, _) <- shelve (does True) { dRemove = True } p
    tRemoved dry `shouldBe` 3
    (length <$> tree (pRenamed p)) `shouldReturn` 5
    Right (t, _) <- shelve (does False) { dRemove = True } p
    -- The one already there and its duplicate under another name go;
    -- the one whose copy differs stays.
    tRemoved t `shouldBe` 2
    tree (pRenamed p) `shouldReturn` [ "A/B (2001)/.checksums", "A/B (2001)/01 [A_B] C ~0123abcd.flac", "Adele/19 (2008)/.checksums" ]
    (length . filter (/= ".sync_log") <$> tree (pLibrary p)) `shouldReturn` 4
  it "removes the renamed file of a copy it has just made and read back" $ withPlaces "remove-new" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    Right (t, _) <- shelve (does False) { dRemove = True } p
    (tTaken t, tCopied t, tRemoved t) `shouldBe` (1, 1, 1)
    tree (pRenamed p) `shouldReturn` [ "Adele/19 (2008)/.checksums" ]
    B.readFile (pLibrary p <> "/Adele/19 (2008)/01 [Adele_19] Daydreamer ~27e08fb0_~cbf43926.mp3") `shouldReturn` "123456789"
  it "leaves a renamed file with no checksum for a later pass once the pass's time for reading is spent" $ withPlaces "budget" $ \p -> do
    createDirectoryIfMissing True (pRenamed p <> "/A/B (2001)")
    B.writeFile (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac") "123456789"
    B.writeFile (pRenamed p <> "/A/B (2001)/02 [A_B] D ~0123abce.flac") "abc"
    B.writeFile (pRenamed p <> "/A/B (2001)/.checksums") "cbf43926  01 [A_B] C ~0123abcd.flac\n"
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    Right (t, _) <- shelve (does False) { dBudget = 0 } p
    -- The one with a checksum on file is copied, and so is the one
    -- this run brought in from the queue; the other waits.
    (tTaken t, tCopied t, tWaiting t) `shouldBe` (1, 2, 1)
    doesFileExist (pLibrary p <> "/A/B (2001)/02 [A_B] D ~0123abce_~352441c2.flac") `shouldReturn` False
    Right (later, _) <- shelve (does False) p
    (tCopied later, tWaiting later) `shouldBe` (1, 0)
    doesFileExist (pLibrary p <> "/A/B (2001)/02 [A_B] D ~0123abce_~352441c2.flac") `shouldReturn` True
  describe "the same sound under other bytes" $ do
    -- A probe whose audio id is what the file holds up to its first
    -- "|": "sound|tags one" and "sound|tags two" are one sound saved
    -- twice with its tags rewritten.
    let hearing file = do
          bytes <- B.readFile file
          pure (Right (factsFrom (B.takeWhile (/= '|') bytes) Nothing []))
        bySound known = (does False) { dProbe = hearing, dSameSound = Just (\fs _ -> pure ((\there -> (there, False)) <$> lookup (audioId fs) known)) }
        -- A FLAC's first bytes, saying its decoded audio is `md5`
        -- (sixteen bytes), and then whatever the encoder made of it.
        flac md5 packets = "fLaC" <> B.pack [ '\x80', '\0', '\0', '\34' ] <> B.replicate 10 '\1' <> "\x0a\xc4\x42\xf0\0\1\0\0" <> md5 <> packets
        put p name bytes = do
          createDirectoryIfMissing True (pRenamed p <> "/A/B (2001)")
          B.writeFile (pRenamed p <> "/A/B (2001)/" <> name) bytes
    it "does not copy a file whose sound the library has, says where it is, and leaves the file" $ withPlaces "sound" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" "sound|tags two"
      Right (t, notes) <- shelve (bySound [ ("sound", "/library/A/B (2001)/01 [A_B] C ~0123abcd_~11111111.flac") ]) p
      (tCopied t, tSameSound t) `shouldBe` (0, 1)
      map (\n -> (nFate n, nReason n, nAs n)) notes
        `shouldBe` [ (SameSound, "its sound is already in the library as /library/A/B (2001)/01 [A_B] C ~0123abcd_~11111111.flac", Just "/library/A/B (2001)/01 [A_B] C ~0123abcd_~11111111.flac") ]
      tree (pLibrary p) `shouldReturn` []
      doesFileExist (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac") `shouldReturn` True
    it "copies one of three saves of a sound the library does not have, and not the other two" $ withPlaces "thrice" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" "sound|tags one"
      put p "01 [A_B] C ~0123abcd (1).flac" "sound|tags two"
      put p "01 [A_B] C ~0123abcd (2).flac" "sound|tags three"
      put p "02 [A_B] D ~0123abce.flac" "another|tags"
      Right (t, _) <- shelve (bySound []) p
      (tCopied t, tSameSound t) `shouldBe` (2, 2)
      (length . filter (/= ".sync_log") . filter ((/= ".checksums") . reverse . take 10 . reverse) <$> tree (pLibrary p)) `shouldReturn` 2
    it "copies one of two encodings of the same decoded audio, and both of two that differ" $ withPlaces "encodings" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" (flac "0123456789abcdef" "encoded one way|")
      put p "01 [A_B] C ~0123abcd (1).flac" (flac "0123456789abcdef" "encoded another way|")
      put p "02 [A_B] D ~0123abce.flac" (flac "fedcba9876543210" "the 24 bit release|")
      let whole file = Right . (\bytes -> factsFrom bytes Nothing []) <$> B.readFile file
      Right (t, notes) <- shelve (bySound []) { dProbe = whole } p
      (tCopied t, tSameSound t) `shouldBe` (2, 1)
      [ take 44 (nReason n) | n <- notes, nFate n == SameSound ] `shouldBe` [ "the same audio, encoded differently, is alre" ]
    it "asks the library about a file's decoded audio as well as its sound" $ withPlaces "asked" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" (flac "0123456789abcdef" "encoded one way|")
      asked <- newIORef []
      Right (t, _) <- shelve (bySound []) { dSameSound = Just (\_ pcm -> modifyIORef' asked (pcm :) >> pure (Just ("/library/x.flac", True))) } p
      (tCopied t, tSameSound t) `shouldBe` (0, 1)
      readIORef asked `shouldReturn` [ Just "0ac442f00001000030313233343536373839616263646566" ]
    it "copies all three when told to go by checksum alone, as music.sh did" $ withPlaces "checksum" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" "sound|tags one"
      put p "01 [A_B] C ~0123abcd (1).flac" "sound|tags two"
      Right (t, _) <- shelve (bySound []) { dSameSound = Nothing } p
      (tCopied t, tSameSound t) `shouldBe` (2, 0)
    it "never removes a renamed file for holding the same sound, only for holding the same bytes" $ withPlaces "keeps" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" "sound|tags two"
      Right (t, _) <- shelve (bySound [ ("sound", pLibrary p <> "/elsewhere.flac") ]) { dRemove = True } p
      (tSameSound t, tRemoved t) `shouldBe` (1, 0)
      doesFileExist (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac") `shouldReturn` True
    it "does not read a file again that was found the same on an earlier pass, while the library's file is there" $ withPlaces "settled" $ \p -> do
      put p "01 [A_B] C ~0123abcd.flac" "sound|tags two"
      B.writeFile (pLibrary p <> "/there.flac") "sound|tags one"
      let unread = (bySound []) { dProbe = \_ -> pure (Left "this file was not to be read"), dAlready = M.fromList [ (pRenamed p <> "/A/B (2001)/01 [A_B] C ~0123abcd.flac", pLibrary p <> "/there.flac") ] }
      Right (t, _) <- shelve unread p
      (tCopied t, tSameSound t) `shouldBe` (0, 1)
  it "leaves alone a file that was changed too lately" $ withPlaces "settle" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    Right (t, _) <- shelve (does False) { dSettle = 3600 } p
    (tTaken t, tSettling t) `shouldBe` (0, 1)
    tree (pQueue p) `shouldReturn` [ "Daydreamer.mp3" ]
  it "does nothing while music.sh's lock is there, when a directory is missing, or when one is inside another" $ withPlaces "ready" $ \p -> do
    B.writeFile (pQueue p <> "/Daydreamer.mp3") "123456789"
    B.writeFile (pLibrary p <> "/.dedupe.lock") "123"
    locked <- shelve (does False) p
    locked `shouldSatisfy` isLeft
    missing <- shelve (does False) p { pRenamed = pRenamed p <> "-not-there" }
    missing `shouldSatisfy` isLeft
    nested <- ready False p { pLibrary = pRenamed p }
    nested `shouldSatisfy` isLeft
    tree (pQueue p) `shouldReturn` [ "Daydreamer.mp3" ]
