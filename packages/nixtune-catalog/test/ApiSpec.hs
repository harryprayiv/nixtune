module ApiSpec (spec) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Api (Problem (..), Query (..), Request (..), keepFor, maxBody, maxPage, parseHead, queryKey, readQuery, respond, resultStatement, sortKeys, suspectStatement, windowStatement)
import Nixtune.Catalog.Api (albumWait, albumsWaitedFor, alikeStatement, doubtsStatement, clearerBy, extrasStatement, pairsWhere, widerBy, sameLength, sameLoudness, unplacedStatement, waitingStatement, wantStatement)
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
    readQuery "" `shouldBe` Query [] False False False False False (Nothing, Nothing) (Nothing, Nothing) [] False False "path" False 0 200

  it "reads what a smart playlist asks: who, identified, once, and the years" $ do
    let q = readQuery "who\tMetallica\nidentified\t1\nonce\t1\nfrom\t1983\nto\t1991\nsort\tdate\n"
    wants q `shouldBe` [ ("who", "Metallica") ]
    (identified q, perRecording q, years q, sortBy q) `shouldBe` (True, True, (Just 1983, Just 1991), "date")
    years (readQuery "from\t1983; drop table files\nto\t-4\n") `shouldBe` (Nothing, Nothing)
  it "leaves out the files the catalog doubts only when asked to, and calls that another result" $ do
    let asked = readQuery "who\tMetallica\nsure\t1\n"
        plainly = readQuery "who\tMetallica\n"
        doubt = "not exists (select 1 from verdicts v where v.path = t.path and v.verdict = 'suspect')"
    (sure asked, sure plainly, sure (readQuery "sure\tyes\n")) `shouldBe` (True, False, False)
    resultStatement "result" 1 asked `shouldSatisfy` B.isInfixOf doubt
    resultStatement "result" 1 plainly `shouldSatisfy` (not . B.isInfixOf "verdicts")
    (queryKey asked == queryKey plainly) `shouldBe` False
    -- Before copies are chosen between, so a doubted copy is never the
    -- one that stands for a sound or a recording.
    fst (B.breakSubstring "best as" (resultStatement "result" 1 asked)) `shouldSatisfy` B.isInfixOf doubt
  it "ends each row with the catalog's marks only when asked, after the tempo and key" $ do
    let asked = windowStatement "result" 3 9 True True 0 5
        plainly = windowStatement "result" 3 9 True False 0 5
        alone = windowStatement "result" 3 9 False True 0 5
    asked `shouldSatisfy` B.isInfixOf "s.camelot, v.verdict, case when a.tracks is null or t.track is null then null when"
    asked `shouldSatisfy` B.isInfixOf "> a.tracks then 'extra' else 'album' end, a.first_year from result r"
    asked `shouldSatisfy` B.isInfixOf "left join verdicts v on v.path = t.path"
    plainly `shouldSatisfy` (not . B.isInfixOf "verdict")
    alone `shouldSatisfy` B.isInfixOf "r.copies, 9, v.verdict,"
    (withMarks (readQuery "marks\t1\n"), withMarks (readQuery "marks\tyes\n"), withMarks (readQuery "")) `shouldBe` (True, False, False)
    -- The marks are of the rows shown, and do not change which rows
    -- or in what order: two requests that differ only in them share a
    -- result.
    (queryKey (readQuery "artist\tMiles Davis\nmarks\t1\n") == queryKey (readQuery "artist\tMiles Davis\n")) `shouldBe` True
  it "asks which of some paths are past their album's first release, by MusicBrainz's discs or else the library's" $ do
    extrasStatement `shouldSatisfy` B.isInfixOf "f.rel in (select rel from asked)"
    extrasStatement `shouldSatisfy` B.isInfixOf "unnest(p.media[1:t.disc - 1])"
    extrasStatement `shouldSatisfy` B.isInfixOf "max(o.track)"
    extrasStatement `shouldSatisfy` B.isInfixOf "end) > a.tracks"
    B.count '\'' extrasStatement `shouldBe` 4
  it "puts the albums of the paths asked about, the ones nobody has asked MusicBrainz about, at the head of the line" $ do
    wantStatement `shouldSatisfy` B.isPrefixOf "insert into albums_wanted (mb_release_group)"
    wantStatement `shouldSatisfy` B.isInfixOf "from asked k join files f on f.rel = k.rel"
    -- A group that failed is not asked for again for a day.
    wantStatement `shouldSatisfy` B.isInfixOf "(a.state <> 'failed' or a.asked_at > now() - interval '1 day')"
    wantStatement `shouldSatisfy` B.isInfixOf "on conflict (mb_release_group) do nothing"
  it "waits for those albums only while something is asking, and for less time than a player's proxy allows" $ do
    waitingStatement `shouldSatisfy` B.isInfixOf "wanted_at < now() - interval '90 seconds') then 0"
    (albumWait > 0 && albumWait < 8) `shouldBe` True
    -- And only where a few albums are unasked: a long list is answered at once.
    albumsWaitedFor `shouldBe` 2
  it "names the paths it cannot place: no album or track in the tags, or an album MusicBrainz has not counted" $ do
    unplacedStatement `shouldSatisfy` B.isInfixOf "t.track is null or t.mb_release_group is null or t.mb_release_group = ''"
    unplacedStatement `shouldSatisfy` B.isInfixOf "a.state = 'known' and a.tracks > 0"
    unplacedStatement `shouldSatisfy` B.isInfixOf "f.rel in (select rel from asked)"
  it "calls two copies one master only by fingerprint, length and loudness together" $ do
    alikeStatement `shouldSatisfy` B.isInfixOf "w.likeness >= 0.45"
    alikeStatement `shouldSatisfy` B.isInfixOf "join mine tb on tb.audio_id = w.b and tb.mb_recording = ta.mb_recording"
    alikeStatement `shouldSatisfy` B.isInfixOf "abs(ta.duration_ms - tb.duration_ms) > 1000 then 'differs'"
    alikeStatement `shouldSatisfy` B.isInfixOf "when sa.lufs is null or sb.lufs is null then 'unmeasured'"
    alikeStatement `shouldSatisfy` B.isInfixOf "abs(sa.lufs - sb.lufs) > 1.00 then 'differs' when la.noise is not null and lb.noise is not null and abs((la.rms - la.noise) - (lb.rms - lb.noise)) >= 6.00 then 'differs' else 'same' end"
    alikeStatement `shouldSatisfy` B.isPrefixOf "select p.a, p.b, p.word, p.better from (with mine as materialized ("
  it "names the better of two masters by noise, then loudness range, then clipping, and never of one master" $ do
    let q = pairsWhere "select 1"
        at needle = B.length (fst (B.breakSubstring needle q))
    q `shouldSatisfy` B.isInfixOf "abs((la.rms - la.noise) - (lb.rms - lb.noise)) >= 6.00"
    q `shouldSatisfy` B.isInfixOf "abs(sa.lra - sb.lra) >= 1.50"
    q `shouldSatisfy` B.isInfixOf "(sa.peak > 0) <> (sb.peak > 0)"
    (at "(la.rms - la.noise) - (lb.rms - lb.noise)) >=" < at "abs(sa.lra - sb.lra) >=" && at "abs(sa.lra - sb.lra) >=" < at "(sa.peak > 0) <>") `shouldBe` True
    q `shouldSatisfy` B.isInfixOf "case when x.word = 'same' then null else x.better end as better"
    q `shouldSatisfy` B.isInfixOf "la.state = 'measured'"
    (clearerBy, widerBy) `shouldBe` (6.0, 1.5)
    -- The files asked about are found first and only their pairs looked up.
    alikeStatement `shouldSatisfy` B.isInfixOf "with mine as materialized (select f.path, f.rel, t.audio_id, t.mb_recording, t.duration_ms from asked a join files f on f.rel = a.rel"
    alikeStatement `shouldSatisfy` B.isInfixOf "from mine ta join twins w on w.a = ta.audio_id"
    (sameLength, sameLoudness) `shouldBe` (1.0, 1.0)
  it "says of each doubted path whether its sound is against it or only its length" $ do
    doubtsStatement `shouldSatisfy` B.isInfixOf "case when v.by_sound then 'sound' else 'length' end"
    doubtsStatement `shouldSatisfy` B.isInfixOf "from asked k join files f on f.rel = k.rel join verdicts v on v.path = f.path"
    doubtsStatement `shouldSatisfy` B.isInfixOf "v.verdict = 'suspect'"
  it "asks which of some paths are doubted with a statement that names none of them" $ do
    suspectStatement `shouldSatisfy` B.isInfixOf "v.verdict = 'suspect' and f.rel in (select rel from asked)"
    B.count '\'' suspectStatement `shouldBe` 4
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

  it "calls two windows of one filter and order the same result, and nothing else" $ do
    let a = readQuery "artist\tMiles Davis\nsort\tyear\noffset\t0\nlimit\t200\n"
        b = readQuery "artist\tMiles Davis\nsort\tyear\nsound\t1\noffset\t4200\nlimit\t50\n"
    queryKey a `shouldBe` queryKey b
    map (\body -> queryKey (readQuery body) == queryKey a)
      [ "artist\tBill Evans\nsort\tyear\n"
      , "artist\tMiles Davis\nsort\ttitle\n"
      , "artist\tMiles Davis\nsort\tyear\ndesc\t1\n"
      , "artist\tMiles Davis\nsort\tyear\nlossless\t1\n"
      , "album\tMiles Davis\nsort\tyear\n"
      , "artist\tMiles Davis\nsort\tyear\nonce\t1\n"
      , "artist\tMiles Davis\nsort\tyear\nfrom\t1959\n"
      , "artist\tMiles Davis\nsort\tyear\nbpm_to\t120\n"
      ]
      `shouldBe` replicate 8 False

  it "works a result out with a condition only for what the request named" $ do
    let plain = resultStatement "result" 7 (readQuery "")
        narrow = resultStatement "result" 7 (readQuery "artist\tMiles Davis\nq\tblue\n")
    plain `shouldSatisfy` B.isPrefixOf "insert into result (qid, ord, path, copies, near) with seed as"
    plain `shouldSatisfy` B.isInfixOf "select 7, row_number() over (order by k asc nulls last, by_album, disc, track, rel) - 1, path, copies, near from keyed"
    -- The seed reads the `like` name; nothing else of an unfiltered
    -- query reads a name.
    B.count '\'' plain `shouldBe` B.count '\'' (resultStatement "result" 7 (readQuery "offset\t9\nlimit\t3\nsound\t1\n"))
    plain `shouldSatisfy` (not . B.isInfixOf "kind = 'artist'")
    plain `shouldSatisfy` (not . B.isInfixOf "kind = 'q'")
    narrow `shouldSatisfy` B.isInfixOf "coalesce(nullif(t.album_artist, ''), t.artist) in (select value from wanted_of where kind = 'artist')"
    narrow `shouldSatisfy` B.isInfixOf "kind = 'q'"
    narrow `shouldSatisfy` (not . B.isInfixOf "kind = 'album'")
    resultStatement "result" 7 (readQuery "sort\ttitle\ndesc\t1\n") `shouldSatisfy` B.isInfixOf "order by k desc nulls last"

  it "never writes what a request sent into a statement" $
    property $ \v ->
      let needle = "zq" <> filter (`notElem` ("\t\n\r\\" :: String)) v <> "qz"
          body = B.pack (concatMap (\k -> k <> "\t" <> needle <> "\n") [ "genre", "artist", "album", "who", "q", "like", "file" ])
       in not (B.pack needle `B.isInfixOf` resultStatement "result" 1 (readQuery body))

  it "reads a window of a held result by its rows, with the tempo and key when asked" $ do
    let w = windowStatement "result" 3 120000 False False 400 200
    w `shouldSatisfy` B.isInfixOf "r.copies, 120000 from result r"
    w `shouldSatisfy` B.isSuffixOf "where r.qid = 3 and r.ord >= 400 and r.ord < 600 order by r.ord"
    w `shouldSatisfy` (not . B.isInfixOf "sound")
    windowStatement "result" 3 9 True False 0 5 `shouldSatisfy` B.isInfixOf "r.copies, 9, round(s.bpm::numeric, 1), s.camelot from result r"

  it "reads the files a page asks about, each one a row of its own" $ do
    let q = readQuery "file\tMusic/A/b.flac\nfile\tMusic/A/c.flac\nevery\t1\nsound\t1\n"
    wants q `shouldBe` [ ("file", "Music/A/b.flac"), ("file", "Music/A/c.flac") ]
    perFile q `shouldBe` True
    resultStatement "scratch" 0 q `shouldSatisfy` B.isPrefixOf "insert into scratch (qid, ord, path, copies, near) with seed as"
    resultStatement "scratch" 0 q `shouldSatisfy` B.isInfixOf "f.rel in (select value from wanted_of where kind = 'file')"
    resultStatement "scratch" 0 q `shouldSatisfy` B.isInfixOf "t.path as one"
    windowStatement "scratch" 0 2 True False 0 200 `shouldSatisfy` B.isInfixOf "from scratch r join tracks t"

  it "keeps a result that asks the analysis for less long than one that does not" $ do
    keepFor (readQuery "artist\tMiles Davis\n") `shouldBe` 600
    map (keepFor . readQuery) [ "bpm_from\t100\n", "key\t8A\n", "sort\tbpm\n", "sort\tnear\n", "like\ta.flac\nby\tkey\n" ] `shouldBe` replicate 5 90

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