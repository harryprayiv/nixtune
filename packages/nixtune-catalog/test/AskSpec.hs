module AskSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.Either (isLeft)
import Nixtune.Catalog.Ask
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Posix.Files (ownerModes, setFileMode)
import System.Posix.Process (getProcessID)
import Test.Hspec

spec :: Spec
spec = describe "asking the services" $ do
  describe "AcoustID" $ do
    it "posts the key, the length and the fingerprint, and asks for recordings and how often each was said" $
      soundForm "abc123" 215 "AQADtEm_-x" `shouldBe` "client=abc123&meta=recordings+sources&duration=215&fingerprint=AQADtEm_-x"
    it "reads the sounds that matched and the recordings linked to each" $
      matchesFrom
        "{\"status\":\"ok\",\"results\":[{\"id\":\"s1\",\"score\":0.97,\"recordings\":[\
        \{\"id\":\"AAAAAAAA-0000-0000-0000-000000000001\",\"duration\":215,\"title\":\"So What\",\"artists\":[{\"id\":\"x\",\"name\":\"Miles Davis\"},{\"name\":\"John Coltrane\"}],\"sources\":41},\
        \{\"id\":\"aaaaaaaa-0000-0000-0000-000000000002\"}]},{\"id\":\"s2\",\"score\":0.4}]}"
        `shouldBe` Right
          [ Match "s1" 0.97 [ Named "aaaaaaaa-0000-0000-0000-000000000001" (Just 215) (Just "So What") (Just "Miles Davis, John Coltrane") (Just 41), Named "aaaaaaaa-0000-0000-0000-000000000002" Nothing Nothing Nothing Nothing ]
          , Match "s2" 0.4 []
          ]
    it "reads a sound it does not know as no matches" $ do
      matchesFrom "{\"status\": \"ok\", \"results\": []}" `shouldBe` Right []
      matchesFrom "{\"status\": \"ok\"}" `shouldBe` Right []
    it "gives an error in AcoustID's own words" $
      matchesFrom "{\"status\":\"error\",\"error\":{\"message\":\"invalid API key\",\"code\":4}}" `shouldBe` Left "AcoustID: invalid API key"
    it "does not take what is not JSON" $
      matchesFrom "<html>502 Bad Gateway</html>" `shouldSatisfy` isLeft
  describe "MusicBrainz" $ do
    it "asks only about what is shaped like an id" $ do
      recordingUrl "AAAAAAAA-0000-0000-0000-000000000001" `shouldBe` Just "https://musicbrainz.org/ws/2/recording/aaaaaaaa-0000-0000-0000-000000000001?fmt=json"
      recordingUrl "aaaaaaaa-0000-0000-0000-00000000000" `shouldBe` Nothing
      recordingUrl "../artist/aaaaaaaa-0000-0000-0000-0000" `shouldBe` Nothing
      recordingUrl "aaaaaaaa-0000-0000-0000-000000000001; aaaaaaaa-0000-0000-0000-000000000002" `shouldBe` Nothing
      recordingUrl "" `shouldBe` Nothing
    it "reads the length, the title and the editors' note" $
      recordingFrom "{\"id\":\"aaaaaaaa-0000-0000-0000-000000000001\",\"title\":\"So What\",\"length\":562000,\"disambiguation\":\"live, 1960-04-09: Kurhaus, Scheveningen\",\"video\":false}\n200"
        `shouldBe` Right (Just (Recording "aaaaaaaa-0000-0000-0000-000000000001" (Just 562000) (Just "So What") (Just "live, 1960-04-09: Kurhaus, Scheveningen")))
    it "reads a recording with no length and no note" $
      recordingFrom "{\"id\":\"aaaaaaaa-0000-0000-0000-000000000001\",\"title\":\"So What\",\"length\":null,\"disambiguation\":\"\"}\n200"
        `shouldBe` Right (Just (Recording "aaaaaaaa-0000-0000-0000-000000000001" Nothing (Just "So What") Nothing))
    it "reads an id it has no recording for as none" $ do
      recordingFrom "{\"error\":\"Not Found\"}\n404" `shouldBe` Right Nothing
      recordingFrom "{\"error\":\"Invalid mbid.\"}\n400" `shouldBe` Right Nothing
    it "reads a busy server as a reason to ask again, not as an answer" $ do
      recordingFrom "{\"error\":\"Your requests are exceeding the allowable rate limit.\"}\n503" `shouldBe` Left "MusicBrainz is busy"
      recordingFrom "\n502" `shouldSatisfy` isLeft
      recordingFrom "" `shouldSatisfy` isLeft
      recordingFrom "not json\n200" `shouldSatisfy` isLeft
  describe "through curl" $ around withDir $ do
    it "gives the form to curl's input and never to its arguments" $ \dir -> do
      script (dir <> "/curl") ("echo \"$@\" > " <> dir <> "/args\ncat > " <> dir <> "/input\nprintf '%s' '{\"status\":\"ok\",\"results\":[]}'\n")
      askSound (Curl (dir <> "/curl") (agent "someone@example.org")) "secretkey" 200 "AQAD" `shouldReturn` Right []
      args <- B.readFile (dir <> "/args")
      input <- B.readFile (dir <> "/input")
      ("secretkey" `B.isInfixOf` args) `shouldBe` False
      ("nixtune-catalog/0.1.0 ( someone@example.org )" `B.isInfixOf` args) `shouldBe` True
      input `shouldBe` "client=secretkey&meta=recordings+sources&duration=200&fingerprint=AQAD"
    it "says why when curl cannot reach the service" $ \dir -> do
      script (dir <> "/curl") "echo 'curl: (6) Could not resolve host: musicbrainz.org' >&2\nexit 6\n"
      askRecording (Curl (dir <> "/curl") "x") "https://musicbrainz.org/ws/2/recording/x?fmt=json" `shouldReturn` Left (dir <> "/curl ended with 6: curl: (6) Could not resolve host: musicbrainz.org")
  where
    script path body = writeFile path ("#!/bin/sh\n" <> body) >> setFileMode path ownerModes
    withDir act = do
      tmp <- getTemporaryDirectory
      pid <- getProcessID
      let dir = tmp <> "/nixtune-catalog-ask-" <> show pid
      createDirectoryIfMissing True dir
      () <- act dir
      removeDirectoryRecursive dir
