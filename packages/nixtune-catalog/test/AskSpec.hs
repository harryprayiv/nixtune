module AskSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.Either (isLeft)
import Nixtune.Catalog.Ask
import Nixtune.Catalog.Verify (ordinal)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Posix.Files (ownerModes, setFileMode)
import System.Posix.Process (getProcessID)
import Test.Hspec

spec :: Spec
spec = describe "asking the services" $ do
  describe "AcoustID" $ do
    it "posts the key, the length and the fingerprint, and asks for recordings and how often each was said" $
      soundForm "abc123" Nothing 215 "AQADtEm_-x" `shouldBe` "client=abc123&meta=recordings+sources&duration=215&fingerprint=AQADtEm_-x"
    it "posts the asker's own key too when there is one, which AcoustID wants from 2027" $
      soundForm "abc123" (Just "user9") 215 "AQAD" `shouldBe` "client=abc123&user=user9&meta=recordings+sources&duration=215&fingerprint=AQAD"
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
    it "asks the search about many ids at once, leaving out what is not shaped like one" $
      recordingsUrl [ "AAAAAAAA-0000-0000-0000-000000000001", "not an id) OR rid:(*", "aaaaaaaa-0000-0000-0000-000000000002" ]
        `shouldBe` "https://musicbrainz.org/ws/2/recording?fmt=json&limit=100&query=rid%3A%28aaaaaaaa-0000-0000-0000-000000000001%20OR%20aaaaaaaa-0000-0000-0000-000000000002%29"
    it "reads what the search found, each under its own id" $
      recordingsFrom "{\"created\":\"2026-12-17T16:00:00Z\",\"count\":2,\"offset\":0,\"recordings\":[{\"id\":\"AAAAAAAA-0000-0000-0000-000000000001\",\"score\":100,\"title\":\"So What\",\"length\":562000,\"disambiguation\":\"live\"},{\"id\":\"aaaaaaaa-0000-0000-0000-000000000002\",\"score\":100,\"title\":\"Blue in Green\"}]}\n200"
        `shouldBe` Right [ Recording "aaaaaaaa-0000-0000-0000-000000000001" (Just 562000) (Just "So What") (Just "live"), Recording "aaaaaaaa-0000-0000-0000-000000000002" Nothing (Just "Blue in Green") Nothing ]
    it "reads a search that found nothing as no recordings, and a busy or broken one as no answer" $ do
      recordingsFrom "{\"count\":0,\"recordings\":[]}\n200" `shouldBe` Right []
      recordingsFrom "{}\n503" `shouldBe` Left busy
      recordingsFrom "{\"error\":\"x\"}\n200" `shouldSatisfy` isLeft
      recordingsFrom "" `shouldSatisfy` isLeft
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
  describe "an album as it first came out" $ do
    let lp = Pressing "r-lp" "1969-09-26" True [ 17 ]
        us = Pressing "r-us" "1969-10-01" True [ 17 ]
        cd = Pressing "r-cd" "1987-10-19" True [ 17 ]
        box = Pressing "r-box" "2019-09-27" True [ 17, 12, 11, 17 ]
        boot = Pressing "r-boot" "1968" False [ 9 ]
    it "asks for a group's releases a hundred at a time, and only by what is shaped like an id" $ do
      pressingsUrl "AAAAAAAA-0000-0000-0000-000000000001" 200 `shouldBe` Just "https://musicbrainz.org/ws/2/release?release-group=aaaaaaaa-0000-0000-0000-000000000001&inc=media&limit=100&offset=200&fmt=json"
      pressingsUrl "x&inc=recordings" 0 `shouldBe` Nothing
    it "reads each release's date, whether it is official, and its discs in their order" $
      pressingsFrom "{\"release-count\":412,\"release-offset\":0,\"releases\":[{\"id\":\"R-BOX\",\"date\":\"2019-09-27\",\"status\":\"Official\",\"media\":[{\"position\":2,\"track-count\":12},{\"position\":1,\"format\":\"CD\",\"track-count\":17}]},{\"id\":\"r-boot\",\"status\":\"Bootleg\",\"media\":[{\"position\":1,\"track-count\":9}]},{\"id\":\"r-bare\",\"date\":\"1970\",\"status\":null}]}\n200"
        `shouldBe` Right (Just (412, [ Pressing "r-box" "2019-09-27" True [ 17, 12 ], Pressing "r-boot" "" False [ 9 ], Pressing "r-bare" "1970" False [] ]))
    it "reads a group it does not know as none, and a busy server as no answer" $ do
      pressingsFrom "{\"error\":\"Not Found\"}\n404" `shouldBe` Right Nothing
      pressingsFrom "{}\n503" `shouldBe` Left busy
      pressingsFrom "{\"releases\":7}\n200" `shouldSatisfy` isLeft
    it "takes the year of the earliest official release and the track count of that year's releases" $
      firstPressed [ box, cd, us, lp, boot ] `shouldBe` Just (1969, 17)
    it "does not let a later box, or an earlier bootleg, say what the album is" $ do
      firstPressed [ box, lp ] `shouldBe` Just (1969, 17)
      firstPressed [ boot, cd ] `shouldBe` Just (1987, 17)
    it "takes the commonest count of the first year, and the larger of two as common" $ do
      firstPressed [ Pressing "a" "1959" True [ 5 ], Pressing "b" "1959-08-17" True [ 5 ], Pressing "c" "1959" True [ 2 ] ] `shouldBe` Just (1959, 5)
      firstPressed [ Pressing "a" "1970" True [ 10 ], Pressing "b" "1970" True [ 11 ] ] `shouldBe` Just (1970, 11)
    it "counts a record of two discs as all its tracks" $
      firstPressed [ Pressing "a" "1968-11-22" True [ 17, 13 ] ] `shouldBe` Just (1968, 30)
    it "goes by any dated release when none is official, and says nothing with none dated or none with tracks" $ do
      firstPressed [ boot ] `shouldBe` Just (1968, 9)
      firstPressed [ Pressing "a" "" True [ 9 ], Pressing "b" "1970" True [] ] `shouldBe` Nothing
      firstPressed [] `shouldBe` Nothing
    it "calls a six-disc anniversary box's album its first thirteen tracks, and the rest of the box extras" $ do
      -- The shape of Sgt. Pepper: many pressings of 1967 with thirteen
      -- tracks, a two-disc and a six-disc edition fifty years on.
      let first = [ Pressing (B.pack ("lp" <> show n)) "1967-05-26" True [ 13 ] | n <- [ 1 :: Int .. 9 ] ]
          tape = Pressing "tape" "1967" True [ 14 ]
          onCd = Pressing "cd" "1987-06-01" True [ 13 ]
          two = Pressing "two" "2017-05-26" True [ 13, 18 ]
          six = Pressing "six" "2017-05-26" True [ 13, 18, 15, 19, 39, 39 ]
      firstPressed (six : two : onCd : tape : first) `shouldBe` Just (1967, 13)
      ordinal (pMedia six) 1 13 `shouldBe` Just 13
      ordinal (pMedia six) 2 1 `shouldBe` Just 14
      ordinal (pMedia six) 4 1 `shouldBe` Just 47
      ordinal (pMedia six) 6 2 `shouldBe` Just 106
    it "places a track in its edition by the discs before it" $ do
      ordinal [ 17, 12, 11 ] 1 3 `shouldBe` Just 3
      ordinal [ 17, 12, 11 ] 2 1 `shouldBe` Just 18
      ordinal [ 17, 12, 11 ] 3 5 `shouldBe` Just 34
      ordinal [ 17 ] 3 1 `shouldBe` Nothing
      ordinal [] 1 4 `shouldBe` Just 4
  describe "asking for an album through curl" $ around withDir $ do
    it "reads page after page until it has them all" $ \dir -> do
      script (dir <> "/curl") ("for a; do url=\"$a\"; done\necho x >> " <> dir <> "/calls\ncase \"$url\" in *offset=0*) printf '%s\\n200' '{\"release-count\":3,\"releases\":[{\"id\":\"r1\",\"date\":\"1969\",\"status\":\"Official\",\"media\":[{\"position\":1,\"track-count\":17}]},{\"id\":\"r2\",\"date\":\"2019\",\"status\":\"Official\",\"media\":[{\"position\":1,\"track-count\":17},{\"position\":2,\"track-count\":12}]}]}';; *) printf '%s\\n200' '{\"release-count\":3,\"releases\":[{\"id\":\"r3\",\"date\":\"1987\",\"status\":\"Official\",\"media\":[{\"position\":1,\"track-count\":17}]}]}';; esac\n")
      r <- askAlbum [ 0 ] 0 (Curl (dir <> "/curl") "x") "aaaaaaaa-0000-0000-0000-000000000001"
      fmap (fmap (\a -> (aYear a, aTracks a, map pId (aPressings a)))) r `shouldBe` Right (Just (Just 1969, Just 17, [ "r1", "r2", "r3" ]))
      length . B.lines <$> B.readFile (dir <> "/calls") `shouldReturn` 2
    it "asks nobody about what is not shaped like an id" $ \dir -> do
      script (dir <> "/curl") ("echo x >> " <> dir <> "/calls\n")
      askAlbum [ 0 ] 0 (Curl (dir <> "/curl") "x") "various" `shouldReturn` Right Nothing
  describe "the releases a recording is on" $ do
    let page =
          "{\"release-count\":2,\"release-offset\":0,\"releases\":[{\"id\":\"AAAAAAAA-0000-0000-0000-00000000000A\",\"title\":\"Kind of Blue\",\"date\":\"1959-08-17\",\"status\":\"Official\",\"country\":\"US\",\
          \\"artist-credit\":[{\"name\":\"Miles Davis\",\"joinphrase\":\" & \",\"artist\":{\"id\":\"ART1\",\"name\":\"Miles Davis\"}},{\"name\":\"John Coltrane\",\"joinphrase\":\"\",\"artist\":{\"id\":\"art2\"}}],\
          \\"release-group\":{\"id\":\"GRP\",\"primary-type\":\"Album\",\"secondary-types\":[\"Live\"]},\
          \\"media\":[{\"position\":2,\"format\":\"CD\",\"track-count\":1,\"tracks\":[]},{\"position\":1,\"format\":\"CD\",\"track-count\":2,\"track-offset\":0,\"tracks\":[\
          \{\"id\":\"T2\",\"number\":\"A2\",\"position\":2,\"title\":\"Freddie Freeloader\",\"length\":586000,\"artist-credit\":[{\"name\":\"Miles Davis\",\"joinphrase\":\"\",\"artist\":{\"id\":\"art1\"}}],\"recording\":{\"id\":\"REC2\",\"title\":\"Freddie Freeloader (take 4)\"}},\
          \{\"id\":\"t1\",\"number\":\"A1\",\"position\":1,\"title\":\"So What\",\"recording\":{\"id\":\"rec1\"}}]}]},\
          \{\"id\":\"bare\",\"title\":\"Bare\"}]}\n200"
    it "are asked for with every track of each, a hundred at a time, and only for something shaped like an id" $ do
      releasesUrl "AAAAAAAA-0000-0000-0000-000000000001" 100 `shouldBe` Just "https://musicbrainz.org/ws/2/release?recording=aaaaaaaa-0000-0000-0000-000000000001&inc=artist-credits+release-groups+media+recordings&limit=100&offset=100&fmt=json"
      releasesUrl "x&y" 0 `shouldBe` Nothing
    it "are read with who each is by, when it came out, what kind it is, and every track in order" $
      releasesFrom page
        `shouldBe` Right
          ( Just
              ( 2
              , [ Release "aaaaaaaa-0000-0000-0000-00000000000a" "Kind of Blue" "Miles Davis & John Coltrane" [ "art1", "art2" ] "1959-08-17" True "Official" "grp" "Album" [ "Live" ]
                    [ Medium 1 2 [ Slot 1 "t1" "rec1" "So What" "" [], Slot 2 "t2" "rec2" "Freddie Freeloader" "Miles Davis" [ "art1" ] ]
                    , Medium 2 1 []
                    ]
                , Release "bare" "Bare" "" [] "" False "" "" "" [] []
                ]
              )
          )
    it "are none for a recording MusicBrainz does not know, and a busy server is said to be busy" $ do
      releasesFrom "{\"error\":\"Not Found\"}\n404" `shouldBe` Right Nothing
      releasesFrom "\n503" `shouldBe` Left busy
  describe "through curl" $ around withDir $ do
    it "reads the releases of a recording page after page, starting each after as many as have come" $ \dir -> do
      script (dir <> "/curl") ("for a; do url=\"$a\"; done\necho \"$url\" >> " <> dir <> "/calls\ncase \"$url\" in *offset=0*) printf '%s\\n200' '{\"release-count\":3,\"releases\":[{\"id\":\"r1\",\"title\":\"One\"},{\"id\":\"r2\",\"title\":\"Two\"}]}';; *offset=2*) printf '%s\\n200' '{\"release-count\":3,\"releases\":[{\"id\":\"r3\",\"title\":\"Three\"}]}';; *) printf '%s\\n500' '{}';; esac\n")
      r <- askReleases [ 0 ] 0 (Curl (dir <> "/curl") "x") "aaaaaaaa-0000-0000-0000-000000000001"
      fmap (fmap (map relId)) r `shouldBe` Right (Just [ "r1", "r2", "r3" ])
      length . B.lines <$> B.readFile (dir <> "/calls") `shouldReturn` 2
    it "gives the form to curl's input and never to its arguments" $ \dir -> do
      script (dir <> "/curl") ("echo \"$@\" > " <> dir <> "/args\ncat > " <> dir <> "/input\nprintf '%s' '{\"status\":\"ok\",\"results\":[]}'\n")
      askSound (Curl (dir <> "/curl") (agent "someone@example.org")) "secretkey" (Just "userkey") 200 "AQAD" `shouldReturn` Right []
      args <- B.readFile (dir <> "/args")
      input <- B.readFile (dir <> "/input")
      ("secretkey" `B.isInfixOf` args) `shouldBe` False
      ("userkey" `B.isInfixOf` args) `shouldBe` False
      ("nixtune-catalog/0.1.0 ( someone@example.org )" `B.isInfixOf` args) `shouldBe` True
      input `shouldBe` "client=secretkey&user=userkey&meta=recordings+sources&duration=200&fingerprint=AQAD"
    it "asks a busy MusicBrainz again, and takes the answer when it comes" $ \dir -> do
      script (dir <> "/curl") ("echo x >> " <> dir <> "/calls\nif [ $(wc -l < " <> dir <> "/calls) -lt 3 ]; then printf '%s\\n503' '{}'; else printf '%s\\n200' '{\"id\":\"aaaaaaaa-0000-0000-0000-000000000001\",\"length\":1000}'; fi\n")
      askRecordingAgain [ 0, 0, 0 ] (Curl (dir <> "/curl") "x") "https://musicbrainz.org/x" `shouldReturn` Right (Just (Recording "aaaaaaaa-0000-0000-0000-000000000001" (Just 1000) Nothing Nothing))
      length . B.lines <$> B.readFile (dir <> "/calls") `shouldReturn` 3
    it "gives up on a MusicBrainz that stays busy, once the waits are used" $ \dir -> do
      script (dir <> "/curl") ("echo x >> " <> dir <> "/calls\nprintf '%s\\n503' '{}'\n")
      askRecordingAgain [ 0, 0 ] (Curl (dir <> "/curl") "x") "https://musicbrainz.org/x" `shouldReturn` Left busy
      length . B.lines <$> B.readFile (dir <> "/calls") `shouldReturn` 3
    it "asks again when the connection is closed on it, and follows where it is sent on" $ \dir -> do
      script (dir <> "/curl") ("echo \"$@\" | tr '\\n' ' ' >> " <> dir <> "/calls\necho >> " <> dir <> "/calls\nif [ $(wc -l < " <> dir <> "/calls) -lt 2 ]; then echo 'curl: (35) Recv failure: Connection reset by peer' >&2; exit 35; else printf '%s\\n200' '{\"id\":\"bbbbbbbb-0000-0000-0000-000000000002\",\"length\":1000}'; fi\n")
      askRecordingAgain [ 0, 0 ] (Curl (dir <> "/curl") "x") "https://musicbrainz.org/x" `shouldReturn` Right (Just (Recording "bbbbbbbb-0000-0000-0000-000000000002" (Just 1000) Nothing Nothing))
      calls <- B.lines <$> B.readFile (dir <> "/calls")
      length calls `shouldBe` 2
      all (" -L " `B.isInfixOf`) calls `shouldBe` True
    it "does not ask again about an id there is no recording for" $ \dir -> do
      script (dir <> "/curl") ("echo x >> " <> dir <> "/calls\nprintf '%s\\n404' '{}'\n")
      askRecordingAgain [ 0, 0, 0 ] (Curl (dir <> "/curl") "x") "https://musicbrainz.org/x" `shouldReturn` Right Nothing
      length . B.lines <$> B.readFile (dir <> "/calls") `shouldReturn` 1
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
