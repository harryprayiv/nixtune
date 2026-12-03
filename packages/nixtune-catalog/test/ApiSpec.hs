module ApiSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Api (Problem (..), Query (..), Request (..), maxBody, maxPage, parseHead, readQuery, respond, sortKeys)
import Nixtune.Catalog.Settings (Command (..), Settings (..), parse)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (property)

spec :: Spec
spec = describe "Api" $ do
  it "reads a POST with its length" $
    parseHead "POST /v1/tracks HTTP/1.1\r\nHost: blade\r\nContent-Length: 42\r"
      `shouldBe` Right (Request "POST" "/v1/tracks" 42)

  it "reads the length whatever the header's case and spacing" $
    parseHead "POST /v1/tracks HTTP/1.1\r\ncontent-LENGTH:7 \r"
      `shouldBe` Right (Request "POST" "/v1/tracks" 7)

  it "takes a request with no body as length 0, and drops a query string" $
    parseHead "GET /v1/health?x=1 HTTP/1.0\r" `shouldBe` Right (Request "GET" "/v1/health" 0)

  it "reads a query: alternatives, the search, the sort and the window" $ do
    let q = readQuery "artist\tMiles Davis\nartist\tBill Evans\nq\tblue\nlossless\t1\nsort\tyear\ndesc\t1\noffset\t400\nlimit\t200\n"
    wants q `shouldBe` [ ("artist", "Miles Davis"), ("artist", "Bill Evans"), ("q", "blue") ]
    (lossless q, sortBy q, descending q, offset q, limit q) `shouldBe` (True, "year", True, 400, 200)

  it "reads an empty query as the whole library in its own order" $
    readQuery "" `shouldBe` Query [] False False False (Nothing, Nothing) (Nothing, Nothing) [] False "path" False 0 200

  it "reads what a smart playlist asks: who, identified, once, and the years" $ do
    let q = readQuery "who\tMetallica\nidentified\t1\nonce\t1\nfrom\t1983\nto\t1991\nsort\tdate\n"
    wants q `shouldBe` [ ("who", "Metallica") ]
    (identified q, perRecording q, years q, sortBy q) `shouldBe` (True, True, (Just 1983, Just 1991), "date")
    years (readQuery "from\t1983; drop table files\nto\t-4\n") `shouldBe` (Nothing, Nothing)
  it "reads a tempo range and places on the wheel, and nothing that is not one" $ do
    let q = readQuery "bpm_from\t118\nbpm_to\t126\nkey\t8a\nkey\t9A\nkey\t13A\nkey\t8C\nkey\t8A' or true\nsound\t1\nsort\tbpm\n"
    tempo q `shouldBe` (Just 118, Just 126)
    wants q `shouldBe` [ ("key", "8A"), ("key", "9A") ]
    (withSound q, sortBy q) `shouldBe` (True, "bpm")
    tempo (readQuery "bpm_from\t0\nbpm_to\t120 or 1=1\n") `shouldBe` (Nothing, Nothing)
  it "reads one file to be like, and in what, only with a file named" $ do
    let q = readQuery "like\tMusic/A/b.flac\nlike\tMusic/A/c.flac\nby\ttempo\nby\tkey\nby\tmood\nsort\tnear\n"
    wants q `shouldBe` [ ("like", "Music/A/b.flac") ]
    likeBy q `shouldBe` [ "key", "tempo" ]
    sortBy q `shouldBe` "near"
    likeBy (readQuery "by\ttempo\nby\tkey\n") `shouldBe` []

  it "takes only a sort it knows, and a window within bounds" $ do
    sortBy (readQuery "sort\trel; drop table files\n") `shouldBe` "path"
    map (sortBy . readQuery . ("sort\t" <>) . fst) sortKeys `shouldBe` map fst sortKeys
    limit (readQuery "limit\t999999\n") `shouldBe` maxPage
    (offset (readQuery "offset\t-5\n"), limit (readQuery "limit\t0\n")) `shouldBe` (0, 1)

  it "decodes a value, so a line that would end a COPY is only text" $
    wants (readQuery "album\t\\.\nalbum\ta\\tb\nq\t\\.\n") `shouldBe` [ ("album", "."), ("album", "a\tb"), ("q", ".") ]

  it "reads any body to a query within bounds" $
    property $ \b -> let q = readQuery (B.pack b) in offset q >= 0 && limit q >= 1 && limit q <= maxPage && sortBy q `elem` map fst sortKeys

  it "refuses a body over the limit before reading it" $
    parseHead (B.pack ("POST /v1/tracks HTTP/1.1\r\nContent-Length: " <> show (maxBody + 1) <> "\r")) `shouldBe` Left TooLarge

  it "refuses what is not HTTP" $ do
    parseHead "" `shouldBe` Left Malformed
    parseHead "hello\r" `shouldBe` Left Malformed
    parseHead "GET / SMTP\r" `shouldBe` Left Malformed
    parseHead "POST /v1/tracks HTTP/1.1\r\nContent-Length: -4\r" `shouldBe` Left Malformed
    parseHead "POST /v1/tracks HTTP/1.1\r\nContent-Length: 4x\r" `shouldBe` Left Malformed

  it "never fails on any bytes" $
    property $ \s -> parseHead (B.pack s) `shouldSatisfy` either (const True) ((>= 0) . bodyLength)

  it "writes a response whose length is its body's" $
    respond 200 "text/plain" "ok\n"
      `shouldBe` "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 3\r\nCache-Control: no-store\r\nConnection: close\r\n\r\nok\n"

  it "takes --listen with a name, an address, and a bracketed IPv6 address" $ do
    listening [ "api", "--listen", "0.0.0.0:8611" ] `shouldBe` Just ("0.0.0.0", 8611)
    listening [ "api", "--listen", "[::1]:9000" ] `shouldBe` Just ("::1", 9000)
    listening [ "api" ] `shouldBe` Just ("127.0.0.1", 8611)
    listening [ "api", "--listen", "blade" ] `shouldBe` Nothing
    listening [ "api", "--listen", ":80" ] `shouldBe` Nothing
    listening [ "api", "--listen", "blade:99999" ] `shouldBe` Nothing
  where
    listening args = case parse args of
      Right (Api s) -> Just (listenOn s)
      _ -> Nothing