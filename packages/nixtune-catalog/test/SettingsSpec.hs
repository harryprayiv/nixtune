module SettingsSpec (spec) where

import Data.Either (isLeft)
import Nixtune.Catalog.Settings
import Test.Hspec

-- | The settings a command line gives, whichever command it is for.
given :: [String] -> Maybe Settings
given args = case parse args of
  Right (Run s) -> Just s
  Right (Check s _) -> Just s
  Right (AlbumOf s _) -> Just s
  Right (Suspects s) -> Just s
  Right (Albums s _) -> Just s
  Right (Copies s _) -> Just s
  Right (Keys s _) -> Just s
  _ -> Nothing

spec :: Spec
spec = describe "the command line, for checking files against their tags" $ do
  it "takes fpcalc, a contact and a key file for run" $
    fmap (\s -> (fpcalcPath s, contact s, acoustidKeyFile s, curlPath s)) (given [ "run", "--root", "/music", "--fpcalc", "/bin/fpcalc", "--contact", "harry@example.org", "--acoustid-key-file", "/run/secrets/acoustid", "--curl", "/bin/curl" ])
      `shouldBe` Just (Just "/bin/fpcalc", Just "harry@example.org", Just "/run/secrets/acoustid", "/bin/curl")
  it "puts new music away only when given all three directories" $ do
    fmap (\s -> (shelveQueue s, shelveRenamed s, shelveLibrary s, dryRun s, settleSeconds s)) (given [ "run", "--root", "/music/Music", "--shelve-queue", "/music/RenameQueue", "--shelve-renamed", "/music/Renamed", "--shelve-library", "/music/Music", "--dry-run", "--settle-seconds", "30" ])
      `shouldBe` Just (Just "/music/RenameQueue", Just "/music/Renamed", Just "/music/Music", True, 30)
    fmap shelveQueue (given [ "run", "--root", "/music" ]) `shouldBe` Just Nothing
    fmap removeRenamed (given [ "run", "--root", "/music" ]) `shouldBe` Just False
    fmap removeRenamed (given [ "run", "--root", "/music", "--remove-renamed" ]) `shouldBe` Just True
    parse [ "run", "--root", "/music", "--shelve-queue", "/music/RenameQueue" ] `shouldSatisfy` isLeft
    parse [ "run", "--root", "/music", "--shelve-queue", "RenameQueue", "--shelve-renamed", "/a", "--shelve-library", "/b" ] `shouldSatisfy` isLeft
  it "checks nothing unless told to" $
    fmap (\s -> (fpcalcPath s, contact s, acoustidKeyFile s)) (given [ "run", "--root", "/music" ]) `shouldBe` Just (Nothing, Nothing, Nothing)
  it "wants the key file by its whole path, and a contact on one line" $ do
    parse [ "run", "--root", "/music", "--acoustid-key-file", "key" ] `shouldSatisfy` isLeft
    fmap acoustidUserKeyFile (given [ "run", "--root", "/music", "--acoustid-user-key-file", "/run/secrets/acoustid-user" ]) `shouldBe` Just (Just "/run/secrets/acoustid-user")
    parse [ "run", "--root", "/music", "--acoustid-user-key-file", "key" ] `shouldSatisfy` isLeft
    parse [ "run", "--root", "/music", "--contact", "a\nb" ] `shouldSatisfy` isLeft
    parse [ "run", "--root", "/music", "--contact", "" ] `shouldSatisfy` isLeft
  it "takes a file first for check, and needs fpcalc" $ do
    (fmap fpcalcPath (given [ "check", "/music/a.flac", "--fpcalc", "fpcalc" ])) `shouldBe` Just (Just "fpcalc")
    parse [ "check", "/music/a.flac" ] `shouldSatisfy` isLeft
    parse [ "check", "--fpcalc", "fpcalc" ] `shouldSatisfy` isLeft
  it "takes a file first for album, and needs a contact" $ do
    fmap contact (given [ "album", "/music/a.flac", "--contact", "me@example.org" ]) `shouldBe` Just (Just "me@example.org")
    parse [ "album", "/music/a.flac" ] `shouldSatisfy` isLeft
    parse [ "album", "--contact", "me@example.org" ] `shouldSatisfy` isLeft
  it "lists 200 suspects unless told how many" $ do
    fmap listed (given [ "suspects" ]) `shouldBe` Just 200
    fmap listed (given [ "suspects", "--limit", "25" ]) `shouldBe` Just 25
  it "takes part of a name first for albums" $ do
    fmap listed (given [ "albums", "Pepper", "--limit", "5" ]) `shouldBe` Just 5
    parse [ "albums" ] `shouldSatisfy` isLeft
    parse [ "albums", "--limit", "5" ] `shouldSatisfy` isLeft
  it "takes part of a title first for copies" $ do
    fmap listed (given [ "copies", "Blackened", "--limit", "5" ]) `shouldBe` Just 5
    parse [ "copies" ] `shouldSatisfy` isLeft
  it "takes part of a name first for keys" $ do
    fmap listed (given [ "keys", "Metallica", "--limit", "5" ]) `shouldBe` Just 5
    parse [ "keys" ] `shouldSatisfy` isLeft
