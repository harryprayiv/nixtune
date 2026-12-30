-- | What LRCLIB is asked, where the answer is kept, and what is kept for
-- each answer. No socket, no clock, no network.
module LyricsSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Data.IORef
import Nixtune.Deck.Lyrics
import Nixtune.Deck.LyricsRun (Kept (..), settle)
import Nixtune.Deck.Scrobble (Song (..))
import Test.Hspec
import Test.QuickCheck (property)

song :: Song
song =
  Song
    { soFile = "Music/Nina Simone/Pastel Blues/01 Be My Husband.flac"
    , soTitle = Just "Be My Husband"
    , soArtist = Just "Nina Simone"
    , soAlbum = Just "Pastel Blues"
    , soDuration = Just 204.6
    , soTrack = Just 1
    , soRecording = Nothing
    , soRelease = Nothing
    , soArtists = []
    }

-- | A pretend LRCLIB: the answers it gives in turn, and what it was asked.
pretend :: [Maybe (Int, B.ByteString)] -> IO (B.ByteString -> IO (Maybe (Int, B.ByteString)), IORef [B.ByteString])
pretend answers = do
  left <- newIORef answers
  asked <- newIORef []
  let asking q = do
        modifyIORef asked (<> [q])
        as <- readIORef left
        case as of
          [] -> pure Nothing
          (a : more) -> a <$ writeIORef left more
  pure (asking, asked)

spec :: Spec
spec = do
  describe "the question" $ do
    it "names the title, the artist, the album and the length in whole seconds" $
      question True song `shouldBe` Just "track_name=Be%20My%20Husband&artist_name=Nina%20Simone&album_name=Pastel%20Blues&duration=205"

    it "leaves the album out when asked to" $
      question False song `shouldBe` Just "track_name=Be%20My%20Husband&artist_name=Nina%20Simone&duration=205"

    it "is not asked of a stream or of a song with no title or no artist" $ do
      question True song {soFile = "http://example.org/radio"} `shouldBe` Nothing
      question True song {soTitle = Nothing} `shouldBe` Nothing
      question True song {soArtist = Nothing} `shouldBe` Nothing

    it "writes everything but plain letters and digits as hex" $ do
      percent "a b&c=d/e?f#g" `shouldBe` "a%20b%26c%3Dd%2Fe%3Ff%23g"
      percent "Caf\195\169" `shouldBe` "Caf%C3%A9"
      percent "A-b_c.d~e" `shouldBe` "A-b_c.d~e"

    it "never lets a tag add a parameter" $
      property $ \s ->
        let p = percent (B.pack s)
         in B.all (\c -> c `notElem` ("&=?#/ +\"'<>\n" :: String)) p

  describe "where the answer is kept" $ do
    it "is the song's path with .json added" $
      cacheFile "Music/A/B/01 x.flac" `shouldBe` Just "Music/A/B/01 x.flac.json"

    it "is nowhere for a path that would leave the cache" $ do
      cacheFile "../etc/passwd" `shouldBe` Nothing
      cacheFile "Music/../../x" `shouldBe` Nothing
      cacheFile "/etc/passwd" `shouldBe` Nothing
      cacheFile "a//b" `shouldBe` Nothing
      cacheFile "http://example.org/radio" `shouldBe` Nothing
      cacheFile "" `shouldBe` Nothing

    it "never leaves the cache whatever the path" $
      property $ \s -> case cacheFile (B.pack s) of
        Nothing -> True
        Just p -> take 1 p /= "/" && ".." `notElem` B.split '/' (B.pack p)

  describe "the answer" $ do
    it "is lyrics when it is 200 and JSON" $ do
      verdict 200 "{\"id\":1}" `shouldBe` Found
      verdict 200 "\n {\"id\":1}" `shouldBe` Found

    it "is none on 404, and nothing worth keeping otherwise" $ do
      verdict 404 "{\"code\":404}" `shouldBe` NotThere
      verdict 200 "<html>a captive portal</html>" `shouldBe` Again
      verdict 500 "" `shouldBe` Again
      verdict 429 "" `shouldBe` Again

  describe "looking a song up" $ do
    it "keeps what LRCLIB has" $ do
      (asking, asked) <- pretend [Just (200, "{\"plainLyrics\":\"x\"}")]
      settle asking song `shouldReturn` KeepLyrics "{\"plainLyrics\":\"x\"}"
      length <$> readIORef asked `shouldReturn` 1

    it "asks again without the album before giving up" $ do
      (asking, asked) <- pretend [Just (404, ""), Just (200, "{\"plainLyrics\":\"x\"}")]
      settle asking song `shouldReturn` KeepLyrics "{\"plainLyrics\":\"x\"}"
      readIORef asked `shouldReturn` catQs [question True song, question False song]

    it "keeps the marker when LRCLIB has none either way" $ do
      (asking, _) <- pretend [Just (404, ""), Just (404, "")]
      settle asking song `shouldReturn` KeepNone

    it "asks once when the song has no album" $ do
      (asking, asked) <- pretend [Just (404, "")]
      settle asking song {soAlbum = Nothing} `shouldReturn` KeepNone
      length <$> readIORef asked `shouldReturn` 1

    it "keeps nothing when LRCLIB is not reached, at either question" $ do
      (down, _) <- pretend [Nothing]
      settle down song `shouldReturn` KeepNothing
      (half, _) <- pretend [Just (404, ""), Nothing]
      settle half song `shouldReturn` KeepNothing
      (busy, _) <- pretend [Just (503, "")]
      settle busy song `shouldReturn` KeepNothing

    it "asks nothing about a stream" $ do
      (asking, asked) <- pretend []
      settle asking song {soFile = "http://example.org/radio"} `shouldReturn` KeepNothing
      readIORef asked `shouldReturn` []

    it "tells the marker from lyrics" $ do
      isNone noneMarker `shouldBe` True
      isNone "{\"plainLyrics\":\"x\"}" `shouldBe` False
  where
    catQs qs = [q | Just q <- qs]
