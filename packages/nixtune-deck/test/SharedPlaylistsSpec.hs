-- | Saved playlists kept on the index, through the Conductor: a pretend
-- room's MPD and a pretend index over real loopback sockets, each a
-- small model that answers the way MPD 0.24.20 was seen to.
module SharedPlaylistsSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, forever, void)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Network.Socket
import Nixtune.Deck.Conductor
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..), connectTcp)
import Nixtune.Deck.Playlists
import Nixtune.Deck.PlaylistsRun
import System.Timeout (timeout)
import Test.Hspec

-- ---------------------------------------------------------------------
-- A pretend MPD
-- ---------------------------------------------------------------------

-- | What a pretend MPD says to one command: its lines, or a refusal's
-- number and words.
type Answers = B.ByteString -> STM (Either (Int, B.ByteString) [B.ByteString])

data Pretend = Pretend
  { pPort :: Int
  , -- | Every line it was sent, in order.
    pSeen :: TVar [B.ByteString]
  , -- | What an idle is woken with, and how many times it has been.
    pWake :: TVar (Int, [B.ByteString])
  , -- | Closing this stops it listening, for an index that goes away.
    pListener :: Socket
  }

-- | A pretend MPD on a loopback port. Each connection has one reader,
-- which puts its lines in a queue; an idle waits on that queue and on
-- the wake. A command list is answered as MPD answers one: each
-- command's lines, a list_OK after each when asked for, and the first
-- refusal ends it with that command's place in the list.
pretend :: Answers -> IO Pretend
pretend answers = do
  seen <- newTVarIO []
  wake <- newTVarIO (0, [])
  s <- socket AF_INET Stream defaultProtocol
  setSocketOption s ReuseAddr 1
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen s 16
  port <- socketPort s
  void $ forkIO $ void $ (try :: IO () -> IO (Either SomeException ())) $ forever $ do
    (cs, _) <- accept s
    void $ forkIO $ do
      c <- wrap cs
      inbox <- newTQueueIO
      void $ forkIO $ do
        let pump = do
              r <- try (recvLine 1048576 c)
              case r of
                Right (Just l) -> atomically (writeTQueue inbox (Just l)) >> pump
                Right Nothing -> atomically (writeTQueue inbox Nothing)
                Left (_ :: SomeException) -> atomically (writeTQueue inbox Nothing)
        pump
      let next = atomically (readTQueue inbox)
          ack code i l why = "ACK [" <> B.pack (show code) <> "@" <> B.pack (show (i :: Int)) <> "] {" <> B.takeWhile (/= ' ') l <> "} " <> why
          one l = atomically (modifyTVar' seen (<> [l]) >> answers l)
          list ok = do
            body <- gather []
            forM_ body $ \ls -> do
              -- One command at a time, and none after the first that is
              -- refused: MPD keeps what came before it and stops.
              let run _ [] acc = pure (acc <> ["OK"])
                  run i (l : rest) acc = do
                    a <- one l
                    case a of
                      Left (code, why) -> pure (acc <> [ack code i l why])
                      Right out -> run (i + 1) rest (acc <> out <> ["list_OK" | ok])
              run 0 ls [] >>= sendLines c
              loop
          gather acc = do
            ml <- next
            case ml of
              Nothing -> pure Nothing
              Just "command_list_end" -> pure (Just (reverse acc))
              Just l -> gather (l : acc)
          loop = do
            ml <- next
            case ml of
              Nothing -> pure ()
              Just "command_list_begin" -> list False
              Just "command_list_ok_begin" -> list True
              Just "noidle" -> loop
              Just l | B.isPrefixOf "idle" l -> do
                atomically (modifyTVar' seen (<> [l]))
                (w0, _) <- readTVarIO wake
                ev <- atomically $ (Left <$> readTQueue inbox) `orElse` (readTVar wake >>= \(w, what) -> check (w > w0) >> pure (Right what))
                case ev of
                  Left (Just "noidle") -> sendLines c ["OK"] >> loop
                  Left _ -> pure ()
                  Right what -> sendLines c (map ("changed: " <>) what <> ["OK"]) >> loop
              Just l -> do
                a <- one l
                sendLines c (either (\(code, why) -> [ack code 0 l why]) (<> ["OK"]) a)
                loop
      (sendLines c ["OK MPD 0.24.0"] >> loop) `finally` (try (closeConn c) :: IO (Either SomeException ()))
  pure (Pretend (fromIntegral port) seen wake s)

-- ---------------------------------------------------------------------
-- The index, as a model
-- ---------------------------------------------------------------------

data IndexModel = IndexModel
  { -- | The playlists, each its lines in order.
    imLists :: TVar (M.Map B.ByteString [B.ByteString])
  , -- | The stickers on playlists.
    imStickers :: TVar (M.Map (B.ByteString, B.ByteString) B.ByteString)
  , -- | The files its database has.
    imLibrary :: [B.ByteString]
  , -- | While True, a sticker being set waits: an index that is slow to
    -- write, as seen from the deck.
    imHold :: TVar Bool
  }

library :: [B.ByteString]
library = ["a.flac", "b.flac", "c.flac", "d.flac", "It's \"odd\" \\ name.flac"]

indexAnswers :: IndexModel -> Answers
indexAnswers im l = case fromMaybe [] (tokens l) of
  ["listplaylists"] -> Right . concatMap (\n -> ["playlist: " <> n, "Last-Modified: 2027-01-02T07:39:47Z"]) . M.keys <$> readTVar (imLists im)
  ["listplaylistinfo", n] -> withList n $ \es -> pure (Right (concatMap info es))
  ["listplaylist", n] -> withList n $ \es -> pure (Right (map ("file: " <>) es))
  ["playlistadd", n, uri]
    | known uri -> modifyTVar' (imLists im) (M.insertWith (flip (<>)) n [uri]) >> pure (Right [])
    | otherwise -> pure (Left (50, "No such directory"))
  ["playlistclear", n] -> withList n $ \_ -> modifyTVar' (imLists im) (M.insert n []) >> pure (Right [])
  ["save", n] -> do
    m <- readTVar (imLists im)
    if M.member n m then pure (Left (56, "Playlist already exists")) else writeTVar (imLists im) (M.insert n [] m) >> pure (Right [])
  ["rm", n] -> withList n $ \_ -> modifyTVar' (imLists im) (M.delete n) >> pure (Right [])
  ["rename", old, new] -> withList old $ \es -> modifyTVar' (imLists im) (M.insert new es . M.delete old) >> pure (Right [])
  ["sticker", "get", "playlist", n, k] -> withList n $ \_ -> do
    v <- M.lookup (n, k) <$> readTVar (imStickers im)
    pure (maybe (Left (50, "no such sticker: \"" <> k <> "\"")) (\x -> Right ["sticker: " <> k <> "=" <> x]) v)
  ["sticker", "set", "playlist", n, k, v] -> withList n $ \_ -> do
    readTVar (imHold im) >>= check . not
    modifyTVar' (imStickers im) (M.insert (n, k) v)
    pure (Right [])
  ["sticker", "delete", "playlist", n, k] -> withList n $ \_ -> do
    m <- readTVar (imStickers im)
    if M.member (n, k) m then writeTVar (imStickers im) (M.delete (n, k) m) >> pure (Right []) else pure (Left (50, "no such sticker: \"" <> k <> "\""))
  ["sticker", "list", "playlist", n] -> withList n $ \_ ->
    Right . map (\((_, k), v) -> "sticker: " <> k <> "=" <> v) . filter ((== n) . fst . fst) . M.toList <$> readTVar (imStickers im)
  ["sticker", "find", "playlist", "", k] ->
    Right . concatMap (\((n, _), v) -> ["playlist: " <> n, "sticker: " <> k <> "=" <> v]) . filter ((== k) . snd . fst) . M.toList <$> readTVar (imStickers im)
  _ -> pure (Right [])
  where
    known uri = uri `elem` imLibrary im || "://" `B.isInfixOf` uri
    -- A file the database has comes with its details, anything else alone.
    info uri
      | uri `elem` imLibrary im = ["file: " <> uri, "Last-Modified: 2027-01-02T07:39:34Z", "duration: 200.000"]
      | otherwise = ["file: " <> uri]
    withList n f = do
      m <- readTVar (imLists im)
      maybe (pure (Left (50, "No such playlist"))) f (M.lookup n m)

-- ---------------------------------------------------------------------
-- The room's MPD, as a model
-- ---------------------------------------------------------------------

data RoomModel = RoomModel
  { rmQueue :: TVar [B.ByteString]
  , -- | play, pause or stop.
    rmState :: TVar B.ByteString
  , -- | The current song's place, and seconds into it.
    rmAt :: TVar (Maybe (Int, Double))
  , -- | A file its add refuses.
    rmDeaf :: TVar (Maybe B.ByteString)
  }

roomAnswers :: RoomModel -> Answers
roomAnswers rm l = case fromMaybe [] (tokens l) of
  ["status"] -> do
    q <- readTVar (rmQueue rm)
    st <- readTVar (rmState rm)
    at <- readTVar (rmAt rm)
    pure . Right $
      ["volume: -1", "playlistlength: " <> B.pack (show (length q)), "state: " <> st]
        <> maybe [] (\(i, el) -> ["song: " <> B.pack (show i), "songid: " <> B.pack (show (i + 1)), "elapsed: " <> B.pack (show el), "duration: 200.000"]) at
  ["currentsong"] -> do
    q <- readTVar (rmQueue rm)
    at <- readTVar (rmAt rm)
    pure (Right (maybe [] (\(i, _) -> map ("file: " <>) (take 1 (drop i q))) at))
  ["playlistinfo"] -> Right . map ("file: " <>) <$> readTVar (rmQueue rm)
  ["playlistinfo", n] -> Right . map ("file: " <>) . take 1 . drop (read (B.unpack n)) <$> readTVar (rmQueue rm)
  ["urlhandlers"] -> pure (Right ["handler: http://", "handler: https://"])
  ["clear"] -> writeTVar (rmQueue rm) [] >> writeTVar (rmState rm) "stop" >> writeTVar (rmAt rm) Nothing >> pure (Right [])
  ["add", uri] -> do
    deaf <- readTVar (rmDeaf rm)
    if deaf == Just uri then pure (Left (50, "No such directory")) else modifyTVar' (rmQueue rm) (<> [uri]) >> pure (Right [])
  ["play"] -> writeTVar (rmState rm) "play" >> modifyTVar' (rmAt rm) (Just . fromMaybe (0, 0)) >> pure (Right [])
  ["play", n] -> writeTVar (rmState rm) "play" >> writeTVar (rmAt rm) (Just (read (B.unpack n), 0)) >> pure (Right [])
  ["seek", n, t] -> writeTVar (rmState rm) "play" >> writeTVar (rmAt rm) (Just (read (B.unpack n), read (B.unpack t))) >> pure (Right [])
  ["pause", "1"] -> writeTVar (rmState rm) "pause" >> pure (Right [])
  ["stop"] -> writeTVar (rmState rm) "stop" >> pure (Right [])
  _ -> pure (Right [])

-- ---------------------------------------------------------------------
-- The two together, behind a Conductor
-- ---------------------------------------------------------------------

data Rig = Rig
  { rgRoom :: Pretend
  , rgIndex :: Pretend
  , rgModel :: IndexModel
  , rgMpd :: RoomModel
  , rgShared :: Shared
  , rgSaid :: TVar [B.ByteString]
  , rgClock :: TVar Int
  , rgPort :: Int
  , rgConductor :: Conductor
  }

-- | A room called kitchen whose playlists are on the index, which holds
-- Evening (a, b, a file that is gone, c) and Dinner (d).
rig :: ResumeMode -> IO Rig
rig mode = do
  lists <- newTVarIO (M.fromList [("Evening", ["a.flac", "b.flac", "gone.flac", "c.flac"]), ("Dinner", ["d.flac"])])
  stickers <- newTVarIO M.empty
  hold <- newTVarIO False
  let im = IndexModel lists stickers library hold
  index <- pretend (indexAnswers im)
  rm <- RoomModel <$> newTVarIO [] <*> newTVarIO "stop" <*> newTVarIO Nothing <*> newTVarIO Nothing
  roomMpd <- pretend (roomAnswers rm)
  said <- newTVarIO []
  clock <- newTVarIO 100000
  sh <- newShared (Addr "127.0.0.1" (pPort index)) "kitchen" mode Nothing (readTVarIO clock) (\t -> atomically (modifyTVar' said (<> [t])))
  startShared sh
  -- The deck's watch on the index says "everything may have changed"
  -- when it connects. Wait for that, so no case sees it as a change.
  _ <- eventually (any (B.isPrefixOf "idle") <$> readTVar (pSeen index))
  audible <- newTVarIO Nothing
  replies <- newTVarIO M.empty
  target <- newTVarIO 40
  follow <- newTVarIO Nothing
  roomConns <- newTVarIO M.empty
  let con = Conductor (Addr "127.0.0.1" (pPort roomMpd)) (const (pure ())) audible replies target (readTVarIO clock) follow roomConns (Just sh)
  probe <- socket AF_INET Stream defaultProtocol
  bind probe (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  port <- fromIntegral <$> socketPort probe
  close probe
  serveConductor Machine (Addr "127.0.0.1" port) con
  threadDelay 20000
  pure (Rig roomMpd index im rm sh said clock port con)

dial :: Rig -> IO Conn
dial r = do
  c <- connectTcp (Addr "127.0.0.1" (rgPort r)) >>= wrap
  _ <- recvLine 65536 c
  pure c

-- | Lines up to and including the OK or ACK.
answer :: Conn -> IO [B.ByteString]
answer c = go []
  where
    go acc = do
      ml <- recvLine 1048576 c
      case ml of
        Nothing -> pure (reverse acc)
        Just l
          | l == "OK" || B.isPrefixOf "ACK" l -> pure (reverse (l : acc))
          | otherwise -> go (l : acc)

say :: Conn -> B.ByteString -> IO [B.ByteString]
say c l = sendLines c [l] >> answer c

sayList :: Conn -> Bool -> [B.ByteString] -> IO [B.ByteString]
sayList c ok ls = sendLines c ((if ok then "command_list_ok_begin" else "command_list_begin") : ls <> ["command_list_end"]) >> answer c

-- | Wait, at most two seconds, for something to become so.
eventually :: STM Bool -> IO Bool
eventually p = do
  late <- registerDelay 2000000
  atomically $ (p >>= check >> pure True) `orElse` (readTVar late >>= check >> pure False)

seenBy :: Pretend -> IO [B.ByteString]
seenBy = readTVarIO . pSeen

-- | What the pretend MPD was sent, without the questions the Conductor
-- asks on its own account.
sentTo :: Pretend -> IO [B.ByteString]
sentTo p = filter (\l -> B.takeWhile (/= ' ') l `notElem` ["status", "currentsong", "urlhandlers", "playlistinfo", "idle"]) <$> seenBy p

-- | The last of them, as a list of one, or of none when there is none.
lastSentTo :: Pretend -> IO [B.ByteString]
lastSentTo p = take 1 . reverse <$> sentTo p

bookmark :: Rig -> B.ByteString -> IO (Maybe Bookmark)
bookmark r name = (>>= readBookmark) . M.lookup (name, resumeSticker) <$> readTVarIO (imStickers (rgModel r))

leave :: Rig -> B.ByteString -> Int -> Double -> B.ByteString -> IO ()
leave r name pos el uri =
  atomically $ modifyTVar' (imStickers (rgModel r)) (M.insert (name, resumeSticker) (bookmarkValue (Bookmark pos el 1798876386 "lab" uri)))

-- | No case waits for ever: one that has not finished in ten seconds
-- has failed.
bounded :: IO () -> IO ()
bounded act = timeout 10000000 act >>= maybe (expectationFailure "did not finish within ten seconds") pure

spec :: Spec
spec = do
  it "lists the index's playlists, and the room's own MPD is not asked" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    ls <- say c "listplaylists"
    filter (B.isPrefixOf "playlist: ") ls `shouldBe` ["playlist: Dinner", "playlist: Evening"]
    sentTo (rgRoom r) `shouldReturn` []

  it "changes a playlist on the index: add, move, rename and remove" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "playlistadd \"Dinner\" \"a.flac\"" `shouldReturn` ["OK"]
    say c "rename \"Dinner\" \"Supper\"" `shouldReturn` ["OK"]
    say c "rm \"Evening\"" `shouldReturn` ["OK"]
    M.toList <$> readTVarIO (imLists (rgModel r)) `shouldReturn` [("Supper", ["d.flac", "a.flac"])]
    sentTo (rgRoom r) `shouldReturn` []

  it "gives the index's refusal as it is" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "listplaylistinfo \"Nope\"" `shouldReturn` ["ACK [50@0] {listplaylistinfo} No such playlist"]

  it "keeps a sticker on a playlist on the index, and one on a song on the room" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "sticker set playlist \"Evening\" nixtune.color 210" `shouldReturn` ["OK"]
    say c "sticker find playlist \"\" nixtune.color" `shouldReturn` ["playlist: Evening", "sticker: nixtune.color=210", "OK"]
    _ <- say c "sticker set song \"a.flac\" nixtune.added_by \"Otter\""
    sentTo (rgRoom r) `shouldReturn` ["sticker set song \"a.flac\" nixtune.added_by \"Otter\""]

  it "loads a playlist as an add for each track a room can play, and no load reaches MPD" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "load \"Evening\"" `shouldReturn` ["OK"]
    readTVarIO (rmQueue (rgMpd r)) `shouldReturn` ["a.flac", "b.flac", "c.flac"]
    sentTo (rgRoom r) `shouldReturn` ["add \"a.flac\"", "add \"b.flac\"", "add \"c.flac\""]
    said <- readTVarIO (rgSaid r)
    filter (B.isInfixOf "left out") said `shouldSatisfy` (not . null)

  it "loads a file with quotes and a backslash in its name" $ bounded $ do
    r <- rig ResumePosition
    atomically $ modifyTVar' (imLists (rgModel r)) (M.insert "Odd" ["It's \"odd\" \\ name.flac"])
    c <- dial r
    say c "load \"Odd\"" `shouldReturn` ["OK"]
    readTVarIO (rmQueue (rgMpd r)) `shouldReturn` ["It's \"odd\" \\ name.flac"]

  it "loads the part of a playlist a range names" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "load \"Evening\" 1:3" `shouldReturn` ["OK"]
    readTVarIO (rmQueue (rgMpd r)) `shouldReturn` ["b.flac", "c.flac"]

  it "passes over a track this room's MPD will not take and loads the rest" $ bounded $ do
    r <- rig ResumePosition
    atomically $ writeTVar (rmDeaf (rgMpd r)) (Just "b.flac")
    c <- dial r
    say c "load \"Evening\"" `shouldReturn` ["OK"]
    readTVarIO (rmQueue (rgMpd r)) `shouldReturn` ["a.flac", "c.flac"]

  it "leaves out an address of a kind this room's MPD cannot play" $ bounded $ do
    r <- rig ResumePosition
    atomically $ modifyTVar' (imLists (rgModel r)) (M.insert "Radio" ["http://stream.example.org/jazz", "gopher://old.example.org/1", "a.flac"])
    c <- dial r
    say c "load \"Radio\"" `shouldReturn` ["OK"]
    readTVarIO (rmQueue (rgMpd r)) `shouldReturn` ["http://stream.example.org/jazz", "a.flac"]

  it "refuses a load of a playlist the index does not have, as MPD does" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "load \"Nope\"" `shouldReturn` ["ACK [50@0] {load} No such playlist"]

  it "starts a playlist where another room left it: clear, load, play as Home Assistant sends them" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    c <- dial r
    mapM (say c) ["clear", "load \"Evening\"", "play"] `shouldReturn` [["OK"], ["OK"], ["OK"]]
    sentTo (rgRoom r) `shouldReturn` ["clear", "add \"a.flac\"", "add \"b.flac\"", "add \"c.flac\"", "seek 2 61.500"]

  it "finds the track where it is now when the bookmark counted a file that is gone" $ bounded $ do
    r <- rig ResumePosition
    -- Left by a room for which gone.flac was still there: entry 3.
    leave r "Evening" 3 61.5 "c.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (2, 61.5)

  it "starts at the start of the track it was left in, when asked to resume by track" $ bounded $ do
    r <- rig ResumeTrack
    leave r "Evening" 1 61.5 "b.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (1, 0)

  it "starts at the top, always, when resuming is off, and keeps no bookmark" $ bounded $ do
    r <- rig ResumeOff
    leave r "Evening" 1 61.5 "b.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (0, 0)
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (2, 30))
    _ <- say c "pause 1"
    threadDelay 200000
    fmap bmPos <$> bookmark r "Evening" `shouldReturn` Just 1

  it "sends a plain play as it is when there is no bookmark" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    lastSentTo (rgRoom r) `shouldReturn` ["play"]

  it "starts at the row asked for, whatever the bookmark" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play 1"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (1, 0)

  it "does not resume a playlist added to a queue that already held something" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "add \"d.flac\"", "load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (0, 0)

  it "does not resume a playlist added to a queue that held something, in one list either" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    c <- dial r
    sayList c False ["clear", "add \"d.flac\"", "load \"Evening\"", "play"] `shouldReturn` ["OK"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (0, 0)

  it "does not resume into a queue that was changed after the load" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\""]
    -- Somebody takes the third track out before play is pressed.
    atomically $ modifyTVar' (rmQueue (rgMpd r)) (take 2)
    _ <- say c "play"
    lastSentTo (rgRoom r) `shouldReturn` ["play"]

  it "takes the bookmark where the room is when the playlist is paused" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (1, 61.5))
    say c "pause 1" `shouldReturn` ["OK"]
    ok <- eventually (M.member ("Evening", resumeSticker) <$> readTVar (imStickers (rgModel r)))
    ok `shouldBe` True
    fmap (\b -> (bmPos b, bmElapsed b, bmUri b, bmRoom b)) <$> bookmark r "Evening" `shouldReturn` Just (1, 61.5, "b.flac", "kitchen")

  it "takes the bookmark when the queue is emptied for something else" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (2, 77))
    _ <- mapM (say c) ["clear", "add \"d.flac\"", "play"]
    ok <- eventually (M.member ("Evening", resumeSticker) <$> readTVar (imStickers (rgModel r)))
    ok `shouldBe` True
    fmap (\b -> (bmPos b, bmElapsed b, bmUri b, bmRoom b)) <$> bookmark r "Evening" `shouldReturn` Just (2, 77, "c.flac", "kitchen")
    atomically (playingFrom (rgShared r)) `shouldReturn` Nothing

  it "takes no bookmark from a track that was added beside the playlist" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "add \"d.flac\"", "play 3"]
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (3, 50))
    _ <- say c "pause 1"
    threadDelay 200000
    bookmark r "Evening" `shouldReturn` Nothing

  it "starts a playlist from the top when it is asked for again while it plays" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 1 61.5 "b.flac"
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (1, 61.5)
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (0, 0)
    gone <- eventually (not . M.member ("Evening", resumeSticker) <$> readTVar (imStickers (rgModel r)))
    gone `shouldBe` True

  it "resumes a playlist asked for again once the room has been silent a while" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (1, 61.5))
    _ <- say c "clear"
    atomically $ modifyTVar' (rgClock r) (+ (restartWithin + 1))
    _ <- mapM (say c) ["load \"Evening\"", "play"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (1, 61.5)

  it "goes by the bookmark it took itself before the index has it" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    -- The index is slow to write: the bookmark the pause takes does not
    -- reach it.
    atomically $ writeTVar (imHold (rgModel r)) True
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (2, 90))
    _ <- say c "pause 1"
    -- Asked for again at once, paused: the pause's own moment, which
    -- only this room has.
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    bookmark r "Evening" `shouldReturn` Nothing
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (2, 90)
    -- And the index has it once it writes again.
    atomically $ writeTVar (imHold (rgModel r)) False
    there <- eventually (M.member ("Evening", resumeSticker) <$> readTVar (imStickers (rgModel r)))
    there `shouldBe` True

  it "answers a command list with one list_OK for each command the client sent" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    c <- dial r
    sayList c True ["clear", "load \"Evening\"", "play"] `shouldReturn` ["list_OK", "list_OK", "list_OK", "OK"]
    readTVarIO (rmAt (rgMpd r)) `shouldReturn` Just (2, 61.5)

  it "names the load when a track of it is refused in a command list" $ bounded $ do
    r <- rig ResumePosition
    atomically $ writeTVar (rmDeaf (rgMpd r)) (Just "b.flac")
    c <- dial r
    sayList c False ["clear", "load \"Evening\"", "play"] `shouldReturn` ["ACK [50@1] {load} No such directory"]

  it "sends a list of playlist commands to the index whole" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    sayList c True ["listplaylist \"Evening\"", "listplaylist \"Dinner\""]
      `shouldReturn` ["file: a.flac", "file: b.flac", "file: gone.flac", "file: c.flac", "list_OK", "file: d.flac", "list_OK", "OK"]
    sentTo (rgRoom r) `shouldReturn` []

  it "refuses a list that changes a playlist and the player together, and runs none of it" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    ls <- sayList c False ["clear", "rm \"Dinner\""]
    ls `shouldSatisfy` (\x -> length x == 1 && all (B.isPrefixOf "ACK [5@0] {command_list}") x)
    sentTo (rgRoom r) `shouldReturn` []
    M.member "Dinner" <$> readTVarIO (imLists (rgModel r)) `shouldReturn` True

  it "saves the room's queue to the index" $ bounded $ do
    r <- rig ResumePosition
    atomically $ writeTVar (rmQueue (rgMpd r)) ["c.flac", "a.flac"]
    c <- dial r
    say c "save \"Late\"" `shouldReturn` ["OK"]
    M.lookup "Late" <$> readTVarIO (imLists (rgModel r)) `shouldReturn` Just ["c.flac", "a.flac"]
    filter (B.isPrefixOf "save") <$> sentTo (rgRoom r) `shouldReturn` []

  it "refuses to save over a playlist unless told to replace it, and appends when told to" $ bounded $ do
    r <- rig ResumePosition
    atomically $ writeTVar (rmQueue (rgMpd r)) ["c.flac"]
    c <- dial r
    say c "save \"Dinner\"" `shouldReturn` ["ACK [56@0] {save} Playlist already exists"]
    say c "save \"Dinner\" append" `shouldReturn` ["OK"]
    M.lookup "Dinner" <$> readTVarIO (imLists (rgModel r)) `shouldReturn` Just ["d.flac", "c.flac"]
    say c "save \"Dinner\" replace" `shouldReturn` ["OK"]
    M.lookup "Dinner" <$> readTVarIO (imLists (rgModel r)) `shouldReturn` Just ["c.flac"]

  it "saves what the index has of a queue and says how much it left out" $ bounded $ do
    r <- rig ResumePosition
    atomically $ writeTVar (rmQueue (rgMpd r)) ["a.flac", "not-indexed-yet.flac", "b.flac"]
    c <- dial r
    say c "save \"Late\"" `shouldReturn` ["OK"]
    M.lookup "Late" <$> readTVarIO (imLists (rgModel r)) `shouldReturn` Just ["a.flac", "b.flac"]
    said <- readTVarIO (rgSaid r)
    filter (B.isInfixOf "saved 2 of 3") said `shouldSatisfy` (not . null)

  it "refuses a save of which the index would take nothing" $ bounded $ do
    r <- rig ResumePosition
    atomically $ writeTVar (rmQueue (rgMpd r)) ["not-indexed-yet.flac"]
    c <- dial r
    say c "save \"Late\"" `shouldReturn` ["ACK [50@0] {save} No such directory"]

  it "makes an empty playlist of an empty queue, as MPD does" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    say c "save \"Blank\"" `shouldReturn` ["OK"]
    M.lookup "Blank" <$> readTVarIO (imLists (rgModel r)) `shouldReturn` Just []

  it "refuses a name a playlist cannot have" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    ls <- say c "save \"a/b\""
    ls `shouldSatisfy` all (B.isPrefixOf "ACK [2@0] {save}")

  it "moves the bookmark with a rename and removes it with the playlist" $ bounded $ do
    r <- rig ResumePosition
    leave r "Evening" 2 61.5 "c.flac"
    leave r "Dinner" 0 30 "d.flac"
    c <- dial r
    say c "rename \"Evening\" \"Night\"" `shouldReturn` ["OK"]
    fmap bmUri <$> bookmark r "Night" `shouldReturn` Just "c.flac"
    bookmark r "Evening" `shouldReturn` Nothing
    say c "rm \"Dinner\"" `shouldReturn` ["OK"]
    bookmark r "Dinner" `shouldReturn` Nothing

  it "wakes an idle when a playlist changes on the index, from any room" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    sendLines c ["idle stored_playlist sticker"]
    threadDelay 100000
    atomically $ modifyTVar' (pWake (rgIndex r)) (\(n, _) -> (n + 1, ["stored_playlist"]))
    answer c `shouldReturn` ["changed: stored_playlist", "OK"]

  it "wakes an idle on another connection when this room changes a playlist" $ bounded $ do
    r <- rig ResumePosition
    waiting <- dial r
    c <- dial r
    sendLines waiting ["idle stored_playlist"]
    threadDelay 100000
    _ <- say c "playlistadd \"Dinner\" \"a.flac\""
    answer waiting `shouldReturn` ["changed: stored_playlist", "OK"]

  it "does not wake an idle that did not ask about playlists" $ bounded $ do
    r <- rig ResumePosition
    waiting <- dial r
    c <- dial r
    sendLines waiting ["idle mixer"]
    threadDelay 100000
    _ <- say c "playlistadd \"Dinner\" \"a.flac\""
    threadDelay 200000
    sendLines waiting ["noidle"]
    answer waiting `shouldReturn` ["OK"]

  it "says which machine did not answer when the index is gone, and goes on playing" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    close (pListener (rgIndex r))
    ls <- say c "listplaylists"
    ls `shouldSatisfy` (\x -> length x == 1 && all (B.isInfixOf "saved playlists are kept on the index at 127.0.0.1:") x)
    more <- say c "load \"Evening\""
    more `shouldSatisfy` all (B.isPrefixOf "ACK [5@0] {load}")
    -- The player's own commands do not wait for the index.
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (1, 61.5))
    say c "pause 1" `shouldReturn` ["OK"]
    readTVarIO (rmState (rgMpd r)) `shouldReturn` "pause"
    filter (B.isPrefixOf "state: ") <$> say c "status" `shouldReturn` ["state: pause"]

  it "keeps the bookmark of a room that plays on, and drops it when the queue runs out" $ bounded $ do
    r <- rig ResumePosition
    c <- dial r
    moved <- newTVarIO (0 :: Int)
    spawnBookmarker (rgShared r) (readTVar moved) (raNow =<< roomAsk r)
    _ <- mapM (say c) ["clear", "load \"Evening\"", "play"]
    -- The room moves on to the second track.
    atomically $ writeTVar (rmAt (rgMpd r)) (Just (1, 0.4)) >> modifyTVar' moved (+ 1)
    there <- eventually ((== Just "b.flac") . fmap bmUri . (>>= readBookmark) . M.lookup ("Evening", resumeSticker) <$> readTVar (imStickers (rgModel r)))
    there `shouldBe` True
    -- The queue runs out: MPD stops and has no current song.
    atomically $ writeTVar (rmState (rgMpd r)) "stop" >> writeTVar (rmAt (rgMpd r)) Nothing >> modifyTVar' moved (+ 1)
    gone <- eventually (not . M.member ("Evening", resumeSticker) <$> readTVar (imStickers (rgModel r)))
    gone `shouldBe` True
    atomically (playingFrom (rgShared r)) `shouldReturn` Nothing

  it "copies a room's own playlists to the index, once, and never over another" $ bounded $ do
    r <- rig ResumePosition
    -- The room's own MPD, as a second model: its playlists and stickers.
    mine <- newTVarIO (M.fromList [("Dinner", ["d.flac"]), ("Evening", ["a.flac"]), ("Sunday", ["b.flac", "gone.flac", "c.flac"])])
    marks <- newTVarIO (M.fromList [(("Sunday", "nixtune.color"), "120")])
    free <- newTVarIO False
    own <- pretend (indexAnswers (IndexModel mine marks library free))
    let run = movePlaylists (Addr "127.0.0.1" (pPort own)) (Addr "127.0.0.1" (pPort (rgIndex r))) "kitchen"
        held = readTVarIO (imLists (rgModel r))
    start <- held
    -- Without --apply nothing is written.
    run False `shouldReturn` True
    held `shouldReturn` start
    run True `shouldReturn` True
    first <- held
    M.lookup "Sunday" first `shouldBe` Just ["b.flac", "c.flac"]
    M.lookup "Evening (kitchen)" first `shouldBe` Just ["a.flac"]
    M.lookup "Evening" first `shouldBe` M.lookup "Evening" start
    M.lookup "Dinner" first `shouldBe` Just ["d.flac"]
    M.lookup ("Sunday", "nixtune.color") <$> readTVarIO (imStickers (rgModel r)) `shouldReturn` Just "120"
    -- A second run finds them there and copies nothing.
    run True `shouldReturn` True
    held `shouldReturn` first
    -- The room's own are untouched.
    M.keys <$> readTVarIO mine `shouldReturn` ["Dinner", "Evening", "Sunday"]
  where
    roomAsk r = do
      c <- connectTcp (Addr "127.0.0.1" (pPort (rgRoom r))) >>= wrap
      _ <- recvLine 65536 c
      pure (roomAskOn (rgConductor r) c)
