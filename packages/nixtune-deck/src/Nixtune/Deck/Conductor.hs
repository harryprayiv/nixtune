-- | The Conductor: the deck's MPD port. It stands in front of MPD, and
-- every MPD client reaches MPD through it: the page's MPD bridge, Home
-- Assistant, mpc in the AirPlay hooks and the library timer, upmpdcli,
-- the multiroom coordinator. MPD itself listens only on loopback, on
-- another port, where only the deck connects.
--
-- Almost everything passes straight through, one request and its reply
-- at a time, byte for byte. The Conductor steps in for nine things, so
-- that every client changes what the room hears the way the page does:
--
-- * A command that changes what the room hears while MPD is playing (a
--   skip, a pause, a seek, a clear, removing the playing track) is
--   handed to the engine as a cut, so it crossfades or fades by the
--   engine's laws ("Nixtune.Deck.Fades"), exactly as one from the page.
--   The client's answer is MPD's own answer, sent once the change has
--   settled; for a pause that means once the card is free.
-- * @nixtune_yield@, which is not MPD's but the Conductor's own, is how
--   something else asks for the card: AirPlay, through its hook or
--   through the multiroom coordinator. It is a hard cut: the sound
--   stops where it is with no fade, the card is dropped, and the answer
--   comes as soon as the card is free, without waiting for MPD, which is
--   paused meanwhile: @yielded: playing@ or @yielded: silent@, whether
--   MPD was playing, then @OK@. The Conductor is the one place that
--   decides who has the card.
-- * @setvol@, @volume@ and @getvol@ are the deck's level, and it moves
--   along the same motion as a level from the page: in Kissaten mode,
--   the glide chosen there ("Nixtune.Deck.Level"). MPD's own volume
--   would mute the DAC2 HD.
-- * @nixtune_group CARD STREAM@, its own as well, is how the multiroom
--   coordinator says whose the card is (deck, player or away) and
--   whether the deck's mix goes to the room's stream (on or off). MPD
--   never sees it, and MPD's outputs never change for a group. It is
--   answered @OK@ once it is so, which for a card that is no longer the
--   deck's is once the card is free; a deck that does not carry the
--   sound refuses it. @nixtune_group hush@ is sent before a sounding
--   Sendspin player is let go: the player stops where it is, so the deck
--   takes the card's control down to silence first, and answers @OK@
--   when it is there. The next @nixtune_group CARD STREAM@ ends the hush.
-- * @nixtune_fade LEVEL MS@, @nixtune_mute MS@ and @nixtune_unmute MS@,
--   the Conductor's own like @nixtune_yield@, move the level over
--   exactly the milliseconds given, whatever the mode, for a client that
--   keeps its own time: Home Assistant fading the room's lights and its
--   sound together. A mute keeps the level it left and an unmute goes
--   back to it if nothing has set the level since. Each is answered
--   @OK@ at once, as setvol is, while the level moves; a bad argument is
--   answered with MPD's argument error. Each must be sent on its own,
--   not inside a command list.
-- * @status@ says the level the deck holds and, while the deck streams,
--   the song the room is hearing and how far into it, not MPD's, which
--   runs a few seconds ahead.
-- * @currentsong@, in the few seconds when MPD has moved on and the room
--   still hears the end of the last song, is that last song.
-- * @idle@ also wakes when the song the room hears changes, or the level
--   does, since MPD's own idle cannot know either.
-- * With playlists kept on the library's index ("Nixtune.Deck.Playlists"),
--   every command about a saved playlist is carried out there and not on
--   this room's MPD: the ones that read or change a playlist go to the
--   index as they are, @load@ adds the index's playlist to this room's
--   queue, @save@ writes this room's queue to the index, and @idle@
--   also wakes when a playlist changes on the index. A plain @play@ on
--   a queue just made from a playlist starts where that playlist was
--   left, in whichever room it was left.
--
-- THE ROOM'S DOOR. The Conductor listens a second time, on the room's
-- port, for clients that want the room and not this machine's MPD: Home
-- Assistant, Music Assistant, an MPD app on a phone. While the room
-- plays its own queue the two doors answer alike. While the room
-- follows another room (multiroom), what it hears is that room's queue,
-- so a client at the room's door is connected to that room's Conductor:
-- status, currentsong, the queue, a skip and a pause are that room's,
-- which is the group's. The level stays this room's own: setvol, volume,
-- getvol and the timed fades are answered here, and the volume line of
-- status is this room's level. The multiroom coordinator says whom the
-- room follows with @nixtune_follow HOST:PORT@ and @nixtune_follow off@,
-- on the first door; every client at the room's door is then
-- disconnected, and finds the right room when it connects again. The
-- Conductor's own commands (yield, group, follow) are refused at the
-- room's door.
module Nixtune.Deck.Conductor
  ( Conductor (..)
  , Door (..)
  , serveConductor
  , answerClient
  , isCut
  , yieldVerb
  , fadeVerb
  , muteVerb
  , unmuteVerb
  , groupVerb
  , followVerb
  , ownVerbs
  , levelVerbs
  , withLevel
  , askYield
  , rewriteStatus
  , heardCurrent
  , roomAskOn
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, void, when)
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Network.Socket
import Network.Socket qualified as Net
import Nixtune.Deck.Engine
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..), Reply (..), ask, connectTcp, lineMost, readReply)
import Nixtune.Deck.Playlists (Place (..), collapse, filesOf, placeOf, roomNowFrom, watched)
import Nixtune.Deck.PlaylistsRun (Prepared (..), RoomAsk (..), Shared, forward, forwardList, journalled, needsPreparing, prepare, saveQueue, sendSkipping, stickerVersion, storedVersion, unprepared)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Nixtune.Deck.MpdText
import Nixtune.Deck.Requests (Request (..), readInt, timedMost, verbOf)

-- | What the Conductor works with.
data Conductor = Conductor
  { -- | Where MPD itself listens.
    cdBackend :: Addr
  , -- | How it hands the engine an event.
    cdPost :: Event -> IO ()
  , -- | What the engine last said about the room.
    cdAudible :: TVar (Maybe Audible)
  , -- | Where each waiting client's answer is put.
    cdReplies :: TVar (M.Map ClientId (TMVar B.ByteString))
  , -- | The level, as the deck last published it or a client last set
    -- it, whichever came last, so a getvol right after a setvol says
    -- what was set.
    cdTarget :: TVar Int
  , -- | The wall clock, in milliseconds.
    cdNow :: IO Int
  , -- | The Conductor of the room this room follows, while it follows
    -- one: where clients at the room's door are connected.
    cdFollow :: TVar (Maybe Addr)
  , -- | How to end each connection at the room's door, for when whom the
    -- room follows changes.
    cdRoomConns :: TVar (M.Map ClientId (IO ()))
  , -- | Present when saved playlists are kept on the library's index and
    -- not on this room's MPD.
    cdPlaylists :: Maybe Shared
  }

-- | Which of the Conductor's two doors a client came in by.
data Door
  = -- | This machine's MPD, always: the page, the coordinator, the hooks.
    Machine
  | -- | What the room is hearing: this machine's MPD, or the Conductor of
    -- the room it follows.
    Room
  deriving stock (Eq, Show)

-- | Hand a client the answer to its cut.
answerClient :: Conductor -> ClientId -> B.ByteString -> IO ()
answerClient con c bytes = atomically $ do
  m <- readTVar (cdReplies con)
  case M.lookup c m of
    Just box -> void (tryPutTMVar box bytes)
    Nothing -> pure ()

-- | The longest a client's command list may be, as MPD's own default.
listMost :: Int
listMost = 2048 * 1024

-- | How long a client waits for its cut before it is told MPD did not
-- answer.
cutWaitMicros :: Int
cutWaitMicros = (mpdPatience + waiterPatience) * 1000

-- | Listen on an address and serve clients there until the process ends.
serveConductor :: Door -> Addr -> Conductor -> IO ()
serveConductor door (Addr host port) con = do
  next <- newTVarIO (1 :: Int)
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  infos <- getAddrInfo (Just hints) (Just host) (Just (show port))
  ai <- case infos of
    (a : _) -> pure a
    [] -> ioError (userError ("cannot listen on " <> host))
  s <- socket (addrFamily ai) Stream defaultProtocol
  setSocketOption s ReuseAddr 1
  bind s (addrAddress ai)
  listen s 64
  void $ forkIO $ forever $ do
    (cs, _) <- accept s
    cid <- atomically $ do
      n <- readTVar next
      writeTVar next (n + 1)
      pure (ClientId n)
    void $ forkIO $ do
      client <- wrap cs
      -- Whom the room follows is read and the connection listed in one
      -- step, so a change of it either sees this connection or is seen
      -- by it.
      far <- atomically $ case door of
        Machine -> pure Nothing
        Room -> do
          modifyTVar' (cdRoomConns con) (M.insert cid (hangUp cs))
          readTVar (cdFollow con)
      r <- try (connectTcp (fromMaybe (cdBackend con) far) >>= wrap)
      case r of
        Left (e :: SomeException) -> do
          atomically $ modifyTVar' (cdRoomConns con) (M.delete cid)
          -- A client turned away with no word is a client whose owner
          -- cannot tell why. The journal says which room was not there.
          case far of
            Just (Addr h p) ->
              hPutStrLn stderr ("nixtune-deck: the room's port: this room follows the room at " <> h <> ":" <> show p <> ", whose Conductor could not be reached, so a client was turned away: " <> show e <> ". That room needs mpd.exposeOnLan too.")
            Nothing -> pure ()
          closeConn client
        Right backend ->
          serveClient con door (isJust far) cid client backend
            `finally` do
              atomically $ modifyTVar' (cdRoomConns con) (M.delete cid)
              _ <- try (closeConn backend) :: IO (Either SomeException ())
              _ <- try (closeConn client) :: IO (Either SomeException ())
              atomically $ modifyTVar' (cdReplies con) (M.delete cid)
              cdPost con (ClientGone cid)

-- | End a connection from outside the thread that serves it: both
-- directions are shut, so its reads end and the thread closes it.
hangUp :: Socket -> IO ()
hangUp s = void (try (Net.shutdown s ShutdownBoth) :: IO (Either SomeException ()))

-- | Say whom the room follows, and disconnect every client at the room's
-- door when that has changed, so each finds the right room when it
-- connects again.
setFollow :: Conductor -> Maybe Addr -> IO ()
setFollow con far = do
  enders <- atomically $ do
    old <- readTVar (cdFollow con)
    if old == far
      then pure []
      else do
        writeTVar (cdFollow con) far
        M.elems <$> readTVar (cdRoomConns con)
  sequence_ enders

data FromClient = Line B.ByteString | Gone

serveClient :: Conductor -> Door -> Bool -> ClientId -> Conn -> Conn -> IO ()
serveClient con door far cid client backend = do
  greeting <- recvLine lineMost backend
  case greeting of
    Nothing -> pure ()
    Just g -> do
      sendLines client [g]
      lines' <- newTQueueIO
      -- The client's lines, read ahead so idle can wait for a noidle.
      void $ forkIO $ do
        let loop = do
              r <- try (recvLine lineMost client)
              case r of
                Right (Just l) -> atomically (writeTQueue lines' (Line l)) >> loop
                Right Nothing -> atomically (writeTQueue lines' Gone)
                Left (_ :: SomeException) -> atomically (writeTQueue lines' Gone)
        loop
      let nextLine = atomically (readTQueue lines')
          loop = do
            m <- nextLine
            case m of
              Gone -> pure ()
              Line l -> do
                continue <-
                  if far
                    then farRequest con cid client backend nextLine lines' l
                    else request con door cid client backend nextLine lines' l
                when continue loop
      loop

-- | One request and its answer. False when the connection is over.
request :: Conductor -> Door -> ClientId -> Conn -> Conn -> IO FromClient -> TQueue FromClient -> B.ByteString -> IO Bool
request con door cid client backend nextLine lines' l = do
  au <- readTVarIO (cdAudible con)
  let verb = verbOf l
      args = drop 1 (B.words l)
  case verb of
    _ | door == Room, verb `elem` ownVerbs -> notHere client verb
    _ | verb == followVerb -> case args of
      ["off"] -> setFollow con Nothing >> say "OK\n"
      [hp] | Just a <- parseHostPort hp -> setFollow con (Just a) >> say "OK\n"
      _ -> do
        sendBytes client ("ACK [2@0] {" <> followVerb <> "} takes HOST:PORT, or off\n")
        pure True
    "command_list_begin" -> list False
    "command_list_ok_begin" -> list True
    "idle" -> idle con client backend lines' l
    -- Outside idle MPD ignores noidle and sends nothing.
    "noidle" -> pure True
    "close" -> sendLines backend [l] >> pure False
    "setvol" | [v] <- args, Just n <- readInt v -> level (const (min 100 n))
    "volume" | [v] <- args, Just d <- readDelta v -> level (\t -> max 0 (min 100 (t + d)))
    "getvol" -> do
      t <- readTVarIO (cdTarget con)
      say ("volume: " <> B.pack (show t) <> "\nOK\n")
    "status" -> do
      sendLines backend [l]
      r <- readReply backend
      case r of
        Nothing -> pure False
        Just rp
          | isNothing (replyAck rp) -> do
              now <- cdNow con
              t <- readTVarIO (cdTarget con)
              let au' = fmap (\a -> a {auTarget = t}) au
              say (B.concat [x <> "\n" | x <- maybe id (rewriteStatus now) au' (replyLines rp)] <> "OK\n")
          | otherwise -> say (replyRaw rp)
    "currentsong" | Just block <- au >>= heardCurrent -> say (block <> "OK\n")
    _ | verb == yieldVerb -> waitFor (ClientYield cid)
    _ | verb == groupVerb -> case args of
      ["hush"] -> waitFor (ClientHush cid)
      [c, s]
        | Just card <- lookup c [("deck", CardOurs), ("player", CardPlayers), ("away", CardAway)]
        , Just stream <- lookup s [("on", True), ("off", False)] ->
            waitFor (ClientGroup cid card stream)
      _ -> do
        sendBytes client ("ACK [2@0] {" <> groupVerb <> "} takes deck, player or away, then on or off; or hush\n")
        pure True
    _ | verb == fadeVerb -> case args of
      [v, m]
        | Just n <- readInt v
        , n <= 100
        , Just ms <- timed m -> do
            atomically $ writeTVar (cdTarget con) n
            asked (LevelOver n ms)
      _ -> refuse "takes a level from 0 to 100 and a time in milliseconds"
    _ | verb == muteVerb -> case args of
      [m] | Just ms <- timed m -> do
        atomically $ writeTVar (cdTarget con) 0
        asked (Mute ms)
      _ -> refuse "takes a time in milliseconds"
    _ | verb == unmuteVerb -> case args of
      -- The level it goes back to is the engine's to know; getvol has it
      -- once the engine says so.
      [m] | Just ms <- timed m -> asked (Unmute ms)
      _ -> refuse "takes a time in milliseconds"
    _ -> case cdPlaylists con of
      Just sh
        | Just place <- placeOf l -> case place of
            AtIndex -> forward sh l >>= say
            Saves -> saveQueue sh (ask backend ["playlistinfo"]) l >>= say
            -- The playlist's tracks, added one after the other. A track
            -- this room's MPD will not take is passed over, as MPD's own
            -- load passes over what it cannot find.
            Loads -> prepared sh [l] $ \pr -> do
              r <- try (sendSkipping "add" "load" backend (prLines pr))
              case r of
                Left (_ :: SomeException) -> pure False
                Right (Left refusal) -> say refusal
                Right (Right passed) -> do
                  when (passed > 0) $
                    journalled sh ("a load left out " <> B.pack (show passed) <> " of " <> B.pack (show (length (prLines pr))) <> " tracks that this room's MPD would not take")
                  say "OK\n"
        | watched l -> do
            need <- needsPreparing sh [l]
            if need
              then prepared sh [l] $ \pr -> case prLines pr of
                [l'] -> plain l'
                _ -> plain l
              else plain l
      _ -> plain l
  where
    reply = do
      r <- readReply backend
      case r of
        Nothing -> pure False
        Just rp -> sendBytes client (replyRaw rp) >> pure True
    say bytes = sendBytes client bytes >> pure True
    -- One command to MPD: a cut when it is one, straight through when
    -- not.
    plain x = do
      au' <- readTVarIO (cdAudible con)
      if maybe False (`isCut` x) au'
        then cutWith Bare [x]
        else sendLines backend [x] >> reply
    -- Commands looked at on their way to MPD, or the refusal.
    prepared sh ls go = do
      p <- prepare sh (roomAskOn con backend) ls
      case p of
        Left refusal -> say refusal
        Right pr -> go pr
    level f = do
      t <- atomically $ do
        t <- f <$> readTVar (cdTarget con)
        writeTVar (cdTarget con) t
        pure t
      asked (Level t)
    asked req = do
      cdPost con (Asked (FromClient cid) req)
      sendBytes client "OK\n"
      pure True
    timed m = case readInt m of
      Just ms | ms <= timedMost -> Just ms
      _ -> Nothing
    -- MPD's own argument error, so a client reports it as it would one of
    -- MPD's.
    refuse why = do
      sendBytes client ("ACK [2@0] {" <> verbOf l <> "} " <> why <> ", at most " <> B.pack (show timedMost) <> " ms\n")
      pure True
    list ok = do
      body <- collect []
      case body of
        Nothing -> pure False
        Just ls -> case cdPlaylists con of
          Just sh
            | any (isJust . placeOf) ls ->
                if all ((== Just AtIndex) . placeOf) ls
                  then forwardList sh ok ls >>= say
                  else
                    if any ((`elem` [Just AtIndex, Just Saves]) . placeOf) ls
                      then say "ACK [5@0] {command_list} saved playlists are kept on the library's index: in a command list with commands for the player only load can be used, so send the others on their own\n"
                      else prepared sh ls (listed ok)
            | any watched ls -> do
                need <- needsPreparing sh ls
                if need then prepared sh ls (listed ok) else listed ok (unprepared ls)
          _ -> listed ok (unprepared ls)
    -- A command list on its way to MPD: a cut when it holds one, and the
    -- answer put back in terms of the commands the client sent.
    listed ok pr = do
      let ls = prLines pr
          -- Commands sent as themselves are answered as MPD answered
          -- them, byte for byte, binary parts included.
          mine = if all ((== 1) . fst) (prShape pr) then id else collapse ok (prShape pr)
      au' <- readTVarIO (cdAudible con)
      if maybe False (\a -> any (isCut a) ls) au'
        then waitWith mine (ClientCut cid (Listed ok) ls)
        else do
          sendLines backend ((if ok then "command_list_ok_begin" else "command_list_begin") : ls <> ["command_list_end"])
          r <- readReply backend
          case r of
            Nothing -> pure False
            Just rp -> sendBytes client (mine (replyRaw rp)) >> pure True
    collect acc = do
      m <- nextLine
      case m of
        Gone -> pure Nothing
        Line x
          | x == "command_list_end" -> pure (Just (reverse acc))
          | sum (map B.length acc) > listMost -> pure Nothing
          | otherwise -> collect (x : acc)
    cutWith framing ls = waitFor (ClientCut cid framing ls)
    waitFor = waitWith id
    waitWith mine ev = do
      box <- newEmptyTMVarIO
      atomically $ modifyTVar' (cdReplies con) (M.insert cid box)
      cdPost con ev
      timeout <- registerDelay cutWaitMicros
      answer <- atomically $ (Just <$> takeTMVar box) `orElse` (readTVar timeout >>= check >> pure Nothing)
      atomically $ modifyTVar' (cdReplies con) (M.delete cid)
      sendBytes client (maybe "ACK [5@0] {} MPD did not answer\n" mine answer)
      pure True

-- | One request from a client at the room's door while the room
-- follows another: the far Conductor's, except for the level, which is
-- this room's. False when the connection is over.
farRequest :: Conductor -> ClientId -> Conn -> Conn -> IO FromClient -> TQueue FromClient -> B.ByteString -> IO Bool
farRequest con cid client backend nextLine lines' l = case verbOf l of
  v | v `elem` ownVerbs -> notHere client v
  -- The level is this room's. Nothing of the far room is touched.
  v | v `elem` levelVerbs -> request con Room cid client backend nextLine lines' l
  "command_list_begin" -> list False
  "command_list_ok_begin" -> list True
  "idle" -> farIdle con client backend lines' l
  "noidle" -> pure True
  "close" -> sendLines backend [l] >> pure False
  "status" -> do
    sendLines backend [l]
    r <- readReply backend
    case r of
      Nothing -> pure False
      Just rp
        | isNothing (replyAck rp) -> do
            t <- readTVarIO (cdTarget con)
            sendBytes client (B.concat [x <> "\n" | x <- withLevel t (replyLines rp)] <> "OK\n")
            pure True
        | otherwise -> sendBytes client (replyRaw rp) >> pure True
  _ -> relay [l]
  where
    relay ls = do
      sendLines backend ls
      r <- readReply backend
      case r of
        Nothing -> pure False
        Just rp -> sendBytes client (replyRaw rp) >> pure True
    list ok = do
      body <- collect []
      case body of
        Nothing -> pure False
        Just ls
          -- A list is one request to one room, and the level is not that
          -- room's.
          | any ((`elem` (levelVerbs <> ownVerbs)) . verbOf) ls -> do
              sendBytes client "ACK [2@0] {} while this room follows another its level is set on its own, not in a command list\n"
              pure True
          | otherwise ->
              relay ((if ok then "command_list_ok_begin" else "command_list_begin") : ls <> ["command_list_end"])
    collect acc = do
      m <- nextLine
      case m of
        Gone -> pure Nothing
        Line x
          | x == "command_list_end" -> pure (Just (reverse acc))
          | sum (map B.length acc) > listMost -> pure Nothing
          | otherwise -> collect (x : acc)

-- | Idle at the room's door while the room follows another: the far
-- room's idle, woken also when this room's level changes, which the far
-- room cannot know.
farIdle :: Conductor -> Conn -> Conn -> TQueue FromClient -> B.ByteString -> IO Bool
farIdle con client backend lines' l = do
  t0 <- readTVarIO (cdTarget con)
  let mask = drop 1 (B.words l)
      wantsMixer = null mask || "mixer" `elem` mask
  sendLines backend [l]
  box <- newEmptyTMVarIO
  void $ forkIO $ do
    r <- try (readReply backend)
    atomically (putTMVar box (either (\(_ :: SomeException) -> Nothing) id r))
  let finish mixer r = case r of
        Nothing -> pure False
        Just rp -> do
          let theirs = replyLines rp
              extra = [ "changed: mixer" | mixer, "changed: mixer" `notElem` theirs ]
          case replyAck rp of
            Just _ -> sendBytes client (replyRaw rp)
            Nothing -> sendBytes client (B.concat [x <> "\n" | x <- theirs <> extra] <> "OK\n")
          pure True
  ev <-
    atomically $
      (Left <$> takeTMVar box)
        `orElse` (Right . Left <$> readTQueue lines')
        `orElse` ( do
                    t <- readTVar (cdTarget con)
                    check (wantsMixer && t /= t0)
                    pure (Right (Right ()))
                 )
  case ev of
    Left r -> finish False r
    Right (Left Gone) -> pure False
    Right (Left (Line x)) -> do
      sendLines backend [x]
      r <- atomically (takeTMVar box)
      if x == "noidle" then finish False r else pure False
    Right (Right ()) -> do
      sendLines backend ["noidle"]
      r <- atomically (takeTMVar box)
      finish True r

-- | The answer to one of the Conductor's own commands at the room's
-- door.
notHere :: Conn -> B.ByteString -> IO Bool
notHere client v = do
  sendBytes client ("ACK [4@0] {" <> v <> "} is not taken at the room's port\n")
  pure True

-- | The lines of a status with the level put in the place of the
-- volume, or added when the status has none.
withLevel :: Int -> [B.ByteString] -> [B.ByteString]
withLevel t ls
  | any isVolume ls = [if isVolume x then mine else x | x <- ls]
  | otherwise = mine : ls
  where
    mine = "volume: " <> B.pack (show t)
    isVolume = B.isPrefixOf "volume: "

-- | HOST:PORT, the port after the last colon.
parseHostPort :: B.ByteString -> Maybe Addr
parseHostPort hp = case B.breakEnd (== ':') hp of
  (h, p)
    | B.length h > 1
    , Just port <- readMaybe (B.unpack p)
    , port > 0
    , port < (65536 :: Int) ->
        Just (Addr (B.unpack (B.init h)) port)
  _ -> Nothing

-- | The commands that set or say the level, which is always this
-- room's.
levelVerbs :: [B.ByteString]
levelVerbs = ["setvol", "volume", "getvol", fadeVerb, muteVerb, unmuteVerb]

-- | The Conductor's own commands about the card and the room, taken at
-- the first door only.
ownVerbs :: [B.ByteString]
ownVerbs = [yieldVerb, groupVerb, followVerb]

-- | The Conductor's own command by which the multiroom coordinator says
-- whom the room follows: @nixtune_follow HOST:PORT@, the Conductor of
-- that room, or @nixtune_follow off@.
followVerb :: B.ByteString
followVerb = "nixtune_follow"

-- | The Conductor's own command for giving the card to something else.
yieldVerb :: B.ByteString
yieldVerb = "nixtune_yield"

-- | The Conductor's own command for a room in a group of rooms, which
-- the multiroom coordinator sends: @nixtune_group CARD STREAM@, where
-- CARD is deck, player or away (whose the card is) and STREAM is on or
-- off (whether the deck's mix goes to the room's stream and not to the
-- card). Answered @OK@ once it is so, which for a card that is no longer
-- the deck's is once the card is free.
groupVerb :: B.ByteString
groupVerb = "nixtune_group"

-- | The Conductor's own command for a level over a given time.
fadeVerb :: B.ByteString
fadeVerb = "nixtune_fade"

-- | The Conductor's own command for silence over a given time, keeping
-- the level to come back to.
muteVerb :: B.ByteString
muteVerb = "nixtune_mute"

-- | The Conductor's own command for going back to the level a mute kept.
unmuteVerb :: B.ByteString
unmuteVerb = "nixtune_unmute"

-- | Ask a Conductor for the card, as a client: Right True when MPD was
-- playing, Right False when it was not, Left with why when the card
-- could not be promised. What @nixtune-deck yield@ runs.
askYield :: Addr -> IO (Either String Bool)
askYield addr = do
  r <- try $ do
    conn <- connectTcp addr >>= wrap
    ( do
        greeting <- recvLine lineMost conn
        case greeting of
          Nothing -> pure (Left "the Conductor closed the connection")
          Just _ -> do
            sendLines conn [yieldVerb]
            answer <- readReply conn
            pure $ case answer of
              Nothing -> Left "the Conductor closed the connection"
              Just rp
                | Just ack <- replyAck rp -> Left (B.unpack ack)
                | "yielded: playing" `elem` replyLines rp -> Right True
                | otherwise -> Right False
      )
      `finally` (try (closeConn conn) :: IO (Either SomeException ()))
  pure (either (\(e :: SomeException) -> Left (show e)) id r)

readDelta :: B.ByteString -> Maybe Int
readDelta v = case B.uncons v of
  Just ('+', n) -> readInt n
  Just ('-', n) -> negate <$> readInt n
  _ -> readInt v

-- | Idle, woken also by the deck's own changes. The client may send only
-- noidle meanwhile.
idle :: Conductor -> Conn -> Conn -> TQueue FromClient -> B.ByteString -> IO Bool
idle con client backend lines' l = do
  start <- readTVarIO (cdAudible con)
  -- How many times the index's playlists, and the stickers on them, have
  -- changed: (0, 0) always on a room that keeps its own.
  let shelf = case cdPlaylists con of
        Just sh -> (,) <$> storedVersion sh <*> stickerVersion sh
        Nothing -> pure (0, 0)
  (sv0, kv0) <- atomically shelf
  let mask = drop 1 (B.words l)
      wants sub = null mask || sub `elem` mask
      streaming = maybe False auStreaming start
      pv0 = maybe 0 auPlayerVer start
      mv0 = maybe 0 auMixerVer start
      ours :: (Maybe Audible, (Int, Int)) -> [B.ByteString]
      ours (a, (sv, kv)) =
        [ "changed: player" | streaming, wants "player", maybe 0 auPlayerVer a > pv0 ]
          <> [ "changed: mixer" | streaming, wants "mixer", maybe 0 auMixerVer a > mv0 ]
          <> [ "changed: stored_playlist" | wants "stored_playlist", sv > sv0 ]
          <> [ "changed: sticker" | wants "sticker", kv > kv0 ]
      seen = (,) <$> readTVar (cdAudible con) <*> shelf
  sendLines backend [l]
  box <- newEmptyTMVarIO
  -- MPD's answer, read on its own thread so the client's noidle can be
  -- watched for meanwhile. When the client goes, the connection is
  -- closed under this read, which then ends with an error; that is the
  -- end of the idle and nothing more.
  void $ forkIO $ do
    r <- try (readReply backend)
    atomically (putTMVar box (either (\(_ :: SomeException) -> Nothing) id r))
  let finish r = do
        now' <- atomically seen
        case r of
          Nothing -> pure False
          Just rp -> do
            let theirs = replyLines rp
                extra = filter (`notElem` theirs) (ours now')
            case replyAck rp of
              Just _ -> sendBytes client (replyRaw rp)
              Nothing -> sendBytes client (B.concat [x <> "\n" | x <- theirs <> extra] <> "OK\n")
            pure True
      wait = do
        ev <-
          atomically $
            (Left <$> takeTMVar box)
              `orElse` (Right . Left <$> readTQueue lines')
              `orElse` ( do
                          a <- seen
                          check (not (null (ours a)))
                          pure (Right (Right ()))
                       )
        case ev of
          Left r -> finish r
          Right (Left Gone) -> pure False
          Right (Left (Line x)) -> do
            -- noidle, or anything else, which MPD answers by ending the
            -- idle (and, for anything but noidle, the connection).
            sendLines backend [x]
            r <- atomically (takeTMVar box)
            if x == "noidle" then finish r else pure False
          Right (Right ()) -> do
            sendLines backend ["noidle"]
            r <- atomically (takeTMVar box)
            finish r
  wait

-- | Whether a command, while MPD is playing, changes what the room hears
-- and so is a cut. Only while the deck streams: without it there is no
-- fade to give.
isCut :: Audible -> B.ByteString -> Bool
isCut au l = auStreaming au && playing && cutting'
  where
    st = fromMaybe emptyStatus (auStatus au)
    playing = stState st == Playing
    args = drop 1 (B.words l)
    cutting' = case (verbOf l, args) of
      ("play", []) -> False
      ("pause", ["0"]) -> False
      ("play", _) -> True
      ("playid", _) -> True
      ("pause", _) -> True
      ("stop", _) -> True
      ("next", _) -> True
      ("previous", _) -> True
      ("seek", _) -> True
      ("seekid", _) -> True
      ("seekcur", _) -> True
      ("clear", _) -> True
      ("deleteid", [i]) -> (unquote i >>= readInt) == stSongId st
      ("delete", [p]) -> covers (unquote p) (stSong st)
      _ -> False
    covers (Just p) (Just cur) = case B.split ':' p of
      [one] -> readInt one == Just cur
      [a, b] -> case (readInt a, readInt b) of
        (Just x, Just y) -> cur >= x && cur < y
        (Just x, Nothing) | B.null b -> cur >= x
        _ -> False
      _ -> False
    covers _ _ = False

unquote :: B.ByteString -> Maybe B.ByteString
unquote s = Just (B.filter (/= '"') s)

-- | What a room is doing, asked of its MPD on a connection and told the
-- way the Conductor tells a client: the song the room hears and how far
-- into it, not MPD's, which runs ahead. Used to take a playlist's
-- bookmark ("Nixtune.Deck.PlaylistsRun").
roomAskOn :: Conductor -> Conn -> RoomAsk
roomAskOn con backend =
  RoomAsk
    { raNow = do
        au <- readTVarIO (cdAudible con)
        now <- cdNow con
        st <- ask backend ["status"]
        cur <- ask backend ["currentsong"]
        pure $ case (st, cur) of
          (Right s, Right c) ->
            Just (roomNowFrom (maybe s (\a -> rewriteStatus now a s) au) (maybe c B.lines (au >>= heardCurrent)))
          _ -> Nothing
    , raFileAt = \n -> do
        r <- ask backend ["playlistinfo " <> B.pack (show n)]
        pure $ case r of
          Right ls | (f : _) <- filesOf ls -> Just f
          _ -> Nothing
    , raSchemes = do
        r <- ask backend ["urlhandlers"]
        pure $ case r of
          Right ls -> Just [h | l <- ls, Just h <- [B.stripPrefix "handler: " l]]
          Left _ -> Nothing
    }

-- | MPD's status as the room hears it: the deck's level, and while the
-- deck streams and MPD plays, the song the room hears and its position.
rewriteStatus :: Int -> Audible -> [B.ByteString] -> [B.ByteString]
rewriteStatus now au ls =
  ("volume: " <> B.pack (show (auTarget au))) : concatMap one (filter (not . B.isPrefixOf "volume: ") ls)
  where
    st = fromMaybe emptyStatus (auStatus au)
    heard = if auStreaming au && stState st == Playing then auHeard au else Nothing
    one x = case (heard, fst (B.break (== ':') x)) of
      (Just h, "elapsed") -> ["elapsed: " <> showSeconds (at h)]
      (Just h, "time") -> ["time: " <> B.pack (show (floor (at h) :: Int)) <> ":" <> B.pack (show (maybe 0 round (hsDuration h) :: Int))]
      (Just h, "songid") -> ["songid: " <> B.pack (show (hsId h))]
      (Just h, "song") -> maybe [] (\p -> ["song: " <> B.pack (show p)]) (hsPos h)
      (Just h, "duration") -> maybe [x] (\d -> ["duration: " <> showSeconds d]) (hsDuration h)
      _ -> [x]
    at h =
      let e = hsElapsed h + fromIntegral (max 0 (now - auAt au)) / 1000
       in maybe e (min e) (hsDuration h)

-- | The current song to give instead of MPD's: only while the room hears
-- a song MPD has already left.
heardCurrent :: Audible -> Maybe B.ByteString
heardCurrent au = do
  h <- auHeard au
  st <- auStatus au
  if auStreaming au && stState st == Playing && stSongId st /= Just (hsId h) then hsSong h else Nothing
