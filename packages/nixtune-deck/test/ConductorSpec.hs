-- | The Conductor against a pretend MPD over real loopback sockets.
module ConductorSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_, forever, void)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Network.Socket
import Nixtune.Deck.Engine
import Nixtune.Deck.Conductor
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..), connectTcp)
import Nixtune.Deck.MpdText (PlayState (..), Status (..), emptyStatus)
import Nixtune.Deck.Requests (Request (..))
import Test.Hspec

-- | A pretend MPD: answers status, currentsong, idle (until a wake or a
-- noidle), albumart with a binary reply, and OK to anything else, and
-- remembers every line it was sent.
fakeMpd :: TVar [B.ByteString] -> TVar Int -> IO Int
fakeMpd seen wake = do
  s <- socket AF_INET Stream defaultProtocol
  setSocketOption s ReuseAddr 1
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen s 8
  port <- socketPort s
  void $ forkIO $ forever $ do
    (cs, _) <- accept s
    void $ forkIO $ do
      c <- wrap cs
      sendLines c ["OK MPD 0.24.0"]
      let loop inList = do
            ml <- recvLine 65536 c
            case ml of
              Nothing -> pure ()
              Just l -> do
                atomically (modifyTVar' seen (<> [l]))
                case B.words l of
                  ["command_list_begin"] -> loop True
                  ["command_list_ok_begin"] -> loop True
                  ["command_list_end"] -> sendLines c ["OK"] >> loop False
                  _ | inList -> loop True
                  ("status" : _) -> sendLines c ["volume: -1", "state: play", "song: 3", "songid: 5", "elapsed: 2.500", "duration: 200.000", "OK"] >> loop False
                  ("currentsong" : _) -> sendLines c ["file: five.flac", "Id: 5", "OK"] >> loop False
                  ("albumart" : _) -> sendBytes c "size: 3\nbinary: 3\n\x00\n\x01\nOK\n" >> loop False
                  ("idle" : _) -> do
                    w0 <- readTVarIO wake
                    -- Either a wake or the client's noidle ends the idle.
                    r <- waitIdle c w0
                    case r of
                      Just ls -> sendLines c (ls <> ["OK"]) >> loop False
                      Nothing -> pure ()
                  _ -> sendLines c ["OK"] >> loop False
          waitIdle conn w0 = do
            box <- newEmptyTMVarIO
            void $ forkIO $ recvLine 65536 conn >>= atomically . putTMVar box
            ev <- atomically $ (Left <$> takeTMVar box) `orElse` (readTVar wake >>= \w -> check (w > w0) >> pure (Right ()))
            case ev of
              Left (Just "noidle") -> atomically (modifyTVar' seen (<> ["noidle"])) >> pure (Just [])
              Left _ -> pure Nothing
              Right () -> pure (Just ["changed: playlist"])
      loop False
  pure (fromIntegral port)

data Rig = Rig
  { rigConductor :: Conductor
  , rigSeen :: TVar [B.ByteString]
  , rigWake :: TVar Int
  , rigPosted :: TVar [Event]
  , rigAudible :: TVar (Maybe Audible)
  , rigPort :: Int
  }

rig :: Audible -> IO Rig
rig au = do
  seen <- newTVarIO []
  wake <- newTVarIO 0
  mpdPort <- fakeMpd seen wake
  posted <- newTVarIO []
  audible <- newTVarIO (Just au)
  replies <- newTVarIO M.empty
  target <- newTVarIO (auTarget au)
  follow <- newTVarIO Nothing
  roomConns <- newTVarIO M.empty
  let con = Conductor (Addr "127.0.0.1" mpdPort) (\e -> atomically (modifyTVar' posted (<> [e]))) audible replies target (pure 1000) follow roomConns Nothing
  probe <- socket AF_INET Stream defaultProtocol
  bind probe (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  port <- fromIntegral <$> socketPort probe
  close probe
  serveConductor Machine (Addr "127.0.0.1" port) con
  threadDelay 20000
  pure (Rig con seen wake posted audible port)

dial :: Rig -> IO Conn
dial r = do
  c <- connectTcp (Addr "127.0.0.1" (rigPort r)) >>= wrap
  _ <- recvLine 65536 c
  pure c

-- | Lines up to and including the OK or ACK.
answer :: Conn -> IO [B.ByteString]
answer c = go []
  where
    go acc = do
      ml <- recvLine 65536 c
      case ml of
        Nothing -> pure (reverse acc)
        Just l
          | l == "OK" || B.isPrefixOf "ACK" l -> pure (reverse (l : acc))
          | otherwise -> go (l : acc)

playingAt :: Int -> Audible
playingAt songId =
  Audible
    { auStatus = Just emptyStatus {stState = Playing, stSongId = Just 5, stSong = Just 3}
    , auHeard = Just (HeardSong songId (Just 2) 10 (Just 180) (Just "file: four.flac\nId: 4\n"))
    , auAt = 1000
    , auTarget = 37
    , auStreaming = True
    , auPlayerVer = 0
    , auMixerVer = 0
    }

ask' :: Conn -> B.ByteString -> IO [B.ByteString]
ask' c l = sendLines c [l] >> answer c

waitFor :: TVar [a] -> ([a] -> Bool) -> IO [a]
waitFor v ok = do
  timeout <- registerDelay 2000000
  atomically $ (readTVar v >>= \x -> check (ok x) >> pure x) `orElse` (readTVar timeout >>= check >> readTVar v)

spec :: Spec
spec = do
  it "says the level the deck holds and the song the room hears" $ do
    r <- rig (playingAt 4)
    c <- dial r
    ls <- ask' c "status"
    ls `shouldContain` ["volume: 37"]
    ls `shouldContain` ["songid: 4", "elapsed: 10.000"]
    ls `shouldContain` ["song: 2"]
    ls `shouldContain` ["duration: 180.000"]
    ls `shouldNotContain` ["volume: -1"]

  it "gives the song the room still hears after MPD has left it" $ do
    r <- rig (playingAt 4)
    c <- dial r
    ask' c "currentsong" `shouldReturn` ["file: four.flac", "Id: 4", "OK"]

  it "gives MPD's current song when the room hears the same" $ do
    r <- rig (playingAt 5)
    c <- dial r
    ask' c "currentsong" `shouldReturn` ["file: five.flac", "Id: 5", "OK"]

  it "takes setvol, volume and getvol as the deck's level" $ do
    r <- rig (playingAt 5)
    c <- dial r
    ask' c "setvol 55" `shouldReturn` ["OK"]
    ask' c "getvol" `shouldReturn` ["volume: 55", "OK"]
    ask' c "volume -7" `shouldReturn` ["OK"]
    ask' c "getvol" `shouldReturn` ["volume: 48", "OK"]
    ask' c "status" >>= (`shouldContain` ["volume: 48"])
    posted <- readTVarIO (rigPosted r)
    [req | Asked (FromClient _) req <- posted] `shouldBe` [Level 55, Level 48]
    seen <- readTVarIO (rigSeen r)
    filter (B.isPrefixOf "setvol") seen `shouldBe` []

  it "takes nixtune_fade, nixtune_mute and nixtune_unmute as its own: the deck is asked, MPD never sees them" $ do
    r <- rig (playingAt 5)
    c <- dial r
    ask' c "nixtune_fade 60 4000" `shouldReturn` ["OK"]
    ask' c "getvol" `shouldReturn` ["volume: 60", "OK"]
    ask' c "nixtune_mute 2500" `shouldReturn` ["OK"]
    ask' c "getvol" `shouldReturn` ["volume: 0", "OK"]
    ask' c "nixtune_unmute 2500" `shouldReturn` ["OK"]
    posted <- readTVarIO (rigPosted r)
    [req | Asked (FromClient _) req <- posted] `shouldBe` [LevelOver 60 4000, Mute 2500, Unmute 2500]
    seen <- readTVarIO (rigSeen r)
    filter (B.isPrefixOf "nixtune_") seen `shouldBe` []

  it "refuses a timed level it cannot do with MPD's argument error, and the connection carries on" $ do
    r <- rig (playingAt 5)
    c <- dial r
    forM_ ["nixtune_fade 101 1000", "nixtune_fade 50", "nixtune_fade 50 -3", "nixtune_mute", "nixtune_mute 600001", "nixtune_unmute soon"] $ \l -> do
      ls <- ask' c l
      (l, map (B.isPrefixOf ("ACK [2@0] {" <> B.takeWhile (/= ' ') l <> "}")) ls) `shouldBe` (l, [True])
    ask' c "getvol" `shouldReturn` ["volume: 37", "OK"]
    posted <- readTVarIO (rigPosted r)
    [req | Asked (FromClient _) req <- posted] `shouldBe` []

  it "hands a skip to the deck and answers only when the deck does" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["next"]
    posted <- waitFor (rigPosted r) (any isCut')
    case [cid | ClientCut cid _ _ <- posted] of
      (cid : _) -> do
        threadDelay 50000
        answerClient (rigConductor r) cid "OK\n"
      [] -> expectationFailure "no cut"
    answer c `shouldReturn` ["OK"]
    [ls | ClientCut _ Bare ls <- posted] `shouldBe` [["next"]]
    seen <- readTVarIO (rigSeen r)
    filter (== "next") seen `shouldBe` []

  it "takes nixtune_yield as its own: the deck is asked, MPD never sees it" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["nixtune_yield"]
    posted <- waitFor (rigPosted r) (any isYield)
    case [cid | ClientYield cid <- posted] of
      (cid : _) -> do
        threadDelay 50000
        answerClient (rigConductor r) cid (yieldReply True)
      [] -> expectationFailure "no yield"
    answer c `shouldReturn` ["yielded: playing", "OK"]
    seen <- readTVarIO (rigSeen r)
    filter (B.isPrefixOf "nixtune_yield") seen `shouldBe` []
    filter (B.isPrefixOf "pause") seen `shouldBe` []

  it "takes nixtune_group as its own: the deck is asked, MPD never sees it, and the answer is the deck's" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["nixtune_group player on"]
    posted <- waitFor (rigPosted r) (any isGroup)
    [(card, stream) | ClientGroup _ card stream <- posted] `shouldBe` [(CardPlayers, True)]
    threadDelay 50000
    mapM_ (\cid -> answerClient (rigConductor r) cid "OK\n") [cid | ClientGroup cid _ _ <- posted]
    answer c `shouldReturn` ["OK"]
    forM_ [("nixtune_group deck off", (CardOurs, False)), ("nixtune_group away on", (CardAway, True))] $ \(l, want) -> do
      sendLines c [l]
      now' <- waitFor (rigPosted r) ((== want) . last . (\ps -> [(a, b) | ClientGroup _ a b <- ps]))
      mapM_ (\cid -> answerClient (rigConductor r) cid "OK\n") (take 1 (reverse [cid | ClientGroup cid _ _ <- now']))
      answer c `shouldReturn` ["OK"]
    seen <- readTVarIO (rigSeen r)
    filter (B.isPrefixOf "nixtune_group") seen `shouldBe` []
    filter (\l -> B.isPrefixOf "enableoutput" l || B.isPrefixOf "disableoutput" l) seen `shouldBe` []

  it "refuses a nixtune_group it cannot read, and the connection carries on" $ do
    r <- rig (playingAt 5)
    c <- dial r
    forM_ ["nixtune_group", "nixtune_group player", "nixtune_group speaker on", "nixtune_group deck maybe"] $ \l -> do
      sendLines c [l]
      a <- recvLine 65536 c
      a `shouldSatisfy` maybe False (B.isPrefixOf "ACK [2@0] {nixtune_group}")
    ask' c "status" >>= (`shouldContain` ["volume: 37"])
    posted <- readTVarIO (rigPosted r)
    filter isGroup posted `shouldBe` []

  it "takes a yield whether or not MPD is playing" $ do
    r <- rig (playingAt 5) {auStatus = Just emptyStatus {stState = Paused}}
    c <- dial r
    sendLines c ["nixtune_yield"]
    posted <- waitFor (rigPosted r) (any isYield)
    mapM_ (\cid -> answerClient (rigConductor r) cid (yieldReply False)) [cid | ClientYield cid <- posted]
    answer c `shouldReturn` ["yielded: silent", "OK"]

  it "asks for the card as nixtune-deck yield does, and says what MPD was doing" $ do
    r <- rig (playingAt 5)
    void $ forkIO $ do
      posted <- waitFor (rigPosted r) (any isYield)
      mapM_ (\cid -> answerClient (rigConductor r) cid (yieldReply True)) [cid | ClientYield cid <- posted]
    askYield (Addr "127.0.0.1" (rigPort r)) `shouldReturn` Right True

  it "says why when the card cannot be promised" $ do
    r <- rig (playingAt 5)
    void $ forkIO $ do
      posted <- waitFor (rigPosted r) (any isYield)
      mapM_ (\cid -> answerClient (rigConductor r) cid "ACK [5@0] {} MPD is not connected\n") [cid | ClientYield cid <- posted]
    askYield (Addr "127.0.0.1" (rigPort r)) >>= (`shouldSatisfy` either (const True) (const False))

  it "passes a skip straight to MPD when nothing is playing" $ do
    r <- rig (playingAt 5) {auStatus = Just emptyStatus {stState = Paused}}
    c <- dial r
    ask' c "next" `shouldReturn` ["OK"]
    seen <- readTVarIO (rigSeen r)
    filter (== "next") seen `shouldBe` ["next"]

  it "makes a command list with a skip in it one cut, and passes any other list" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["command_list_begin", "add \"x\"", "command_list_end"]
    answer c `shouldReturn` ["OK"]
    sendLines c ["command_list_ok_begin", "clear", "add \"y\"", "play", "command_list_end"]
    posted <- waitFor (rigPosted r) (any isCut')
    mapM_ (\cid -> answerClient (rigConductor r) cid "list_OK\nlist_OK\nlist_OK\nOK\n") [cid | ClientCut cid _ _ <- posted]
    answer c `shouldReturn` ["list_OK", "list_OK", "list_OK", "OK"]
    [(f, ls) | ClientCut _ f ls <- posted] `shouldBe` [(Listed True, ["clear", "add \"y\"", "play"])]

  it "relays a binary reply byte for byte" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["albumart \"a.flac\" 0"]
    l1 <- recvLine 65536 c
    l2 <- recvLine 65536 c
    body <- recvExactly 4 c
    l3 <- recvLine 65536 c
    (l1, l2, body, l3) `shouldBe` (Just "size: 3", Just "binary: 3", Just "\x00\n\x01\n", Just "OK")

  it "wakes an idle client when the song the room hears changes" $ do
    r <- rig (playingAt 4)
    c <- dial r
    sendLines c ["idle player"]
    threadDelay 50000
    atomically $ modifyTVar' (rigAudible r) (fmap (\a -> a {auPlayerVer = 1}))
    answer c `shouldReturn` ["changed: player", "OK"]
    seen <- waitFor (rigSeen r) (elem "noidle")
    filter (== "noidle") seen `shouldBe` ["noidle"]

  it "ends an idle on the client's noidle" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["idle"]
    threadDelay 50000
    sendLines c ["noidle"]
    answer c `shouldReturn` ["OK"]
    ask' c "status" >>= (`shouldContain` ["volume: 37"])

  it "passes MPD's own changes through an idle" $ do
    r <- rig (playingAt 5)
    c <- dial r
    sendLines c ["idle"]
    threadDelay 50000
    atomically $ modifyTVar' (rigWake r) (+ 1)
    answer c `shouldReturn` ["changed: playlist", "OK"]

  describe "what counts as a cut" $ do
    let au = playingAt 5
    it "is a change of what plays while MPD plays" $
      map (isCut au) ["next", "previous", "pause", "pause 1", "stop", "seekcur 3", "play 4", "playid 9", "clear", "deleteid 5", "delete 3", "delete 2:5"]
        `shouldBe` replicate 12 True
    it "is not a no-op, a queue edit elsewhere, or anything while paused" $ do
      map (isCut au) ["play", "pause 0", "add \"x\"", "deleteid 6", "delete 4", "delete 0:3", "status", "random 1"]
        `shouldBe` replicate 8 False
      isCut au {auStatus = Just emptyStatus {stState = Paused}} "next" `shouldBe` False
      isCut au {auStreaming = False} "next" `shouldBe` False
  where
    isCut' = \case
      ClientCut {} -> True
      _ -> False
    isYield = \case
      ClientYield {} -> True
      _ -> False
    isGroup = \case
      ClientGroup {} -> True
      _ -> False
