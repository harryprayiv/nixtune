-- | Saved playlists kept on the library's index: the part that talks to
-- the index. "Nixtune.Deck.Playlists" says what this is and holds the
-- parts with no input or output; the Conductor calls what is here for
-- every command about a saved playlist.
--
-- THE INDEX IS ASKED ON A CONNECTION OF ITS OWN EACH TIME, and every
-- exchange with it has an end ('indexPatience'). A room's music must not
-- wait on another machine: when the index is off or unreachable a
-- command about playlists is refused with a line that names the index,
-- and everything else the room does is untouched.
--
-- WHERE A PLAYLIST WAS LEFT IS WRITTEN BEHIND THE ROOM'S BACK. A pause or
-- a new queue is the moment a bookmark is taken, and neither may wait
-- for the index. So the moment is taken from the room at once, and a
-- writer thread puts it on the index when the index answers. Until then
-- the room goes by what it took.
module Nixtune.Deck.PlaylistsRun
  ( Shared
  , OnPlaylist (..)
  , newShared
  , startShared
  , storedVersion
  , stickerVersion
  , playingFrom
  , journalled

    -- * For the Conductor
  , forward
  , forwardList
  , saveQueue
  , sendSkipping
  , RoomAsk (..)
  , Prepared (..)
  , needsPreparing
  , prepare
  , unprepared

    -- * The bookmark of a room that plays on
  , spawnBookmarker

    -- * Moving a room's own playlists to the index
  , movePlaylists

    -- * Times
  , indexPatience
  , restartWithin
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (forM, forM_, forever, unless, void, when)
import Data.ByteString.Char8 qualified as B
import Data.IORef
import Data.Map.Strict qualified as M
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Nixtune.Deck.Lines
import Nixtune.Deck.MpdLink (Addr (..), Reply (..), openMpd, readReply)
import Nixtune.Deck.MpdText (PlayState (..), commandList)
import Nixtune.Deck.Playlists
import Nixtune.Deck.Requests (verbOf)
import System.Directory (renameFile)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)

-- ---------------------------------------------------------------------
-- What is kept
-- ---------------------------------------------------------------------

-- | The playlist this room's queue was last made from.
data OnPlaylist = OnPlaylist
  { -- | Its name.
    opName :: !B.ByteString
  , -- | Its entries as they were loaded, so an entry's number is its
    -- place in the queue. Empty when only the name is known: after the
    -- deck restarted, until the index has been asked.
    opEntries :: ![B.ByteString]
  , -- | While the queue has been made and not yet started: where a plain
    -- @play@ starts it, Nothing for the top.
    opStart :: !(Maybe (Maybe (Int, Double)))
  , -- | Whether the room has been heard playing it since it was loaded.
    opStarted :: !Bool
  , -- | The entry last bookmarked, to tell two of the same track apart.
    opPos :: !Int
  }
  deriving stock (Eq, Show)

-- | What the deck holds for playlists kept on the index.
data Shared = Shared
  { -- | The index.
    shIndex :: Addr
  , -- | This room's name, written into its bookmarks.
    shRoom :: B.ByteString
  , -- | What a plain @play@ does with a queue just made from a playlist.
    shResume :: ResumeMode
  , -- | Where the name of the playlist the queue was made from is kept
    -- across a restart.
    shStateDir :: Maybe FilePath
  , shOn :: TVar (Maybe OnPlaylist)
  , -- | A playlist that was playing when the queue was emptied, and when.
    -- Loading the same one again right after starts it from the top.
    shLeft :: TVar (Maybe (B.ByteString, Int))
  , -- | Move when a saved playlist, or a sticker on one, changed on the
    -- index, for clients waiting in idle.
    shStored :: TVar Int
  , shStickers :: TVar Int
  , -- | Bookmarks taken and not yet on the index, the newest for each
    -- playlist. Nothing is a bookmark to remove.
    shPending :: TVar (M.Map B.ByteString (Maybe Bookmark))
  , -- | The clock, in milliseconds.
    shNow :: IO Int
  , -- | A line for the journal.
    shSay :: B.ByteString -> IO ()
  }

-- | How long the index has to finish one exchange, in milliseconds.
indexPatience :: Int
indexPatience = 8000

-- | How long the copy of a room's own playlists has with each machine,
-- in milliseconds: ten minutes. It is run by hand and reads every
-- playlist a room holds, and a room's MPD that borrows the index's
-- database asks the index about each track as it lists one.
copyPatience :: Int
copyPatience = 600000

-- | Loading the playlist that was playing within this long of the queue
-- being emptied starts it from the top, in milliseconds. Home Assistant
-- sends @clear@, @load@ and @play@ one after the other on one
-- connection, and the page sends them as one list, so the load follows
-- the clear at once; the rest is for a slow link. At 20 seconds a queue
-- emptied by hand and the same playlist asked for a moment later was
-- taken for this and started from the top (seen in the test rig).
restartWithin :: Int
restartWithin = 5000

-- | What the deck holds, with nothing known yet but the playlist the
-- queue was made from when the deck last stopped.
newShared :: Addr -> B.ByteString -> ResumeMode -> Maybe FilePath -> IO Int -> (B.ByteString -> IO ()) -> IO Shared
newShared index room mode dir now say = do
  kept <- case dir of
    Nothing -> pure Nothing
    Just d -> do
      r <- try (B.readFile (onFile d))
      pure $ case r of
        Right t | name <- B.takeWhile (/= '\n') t, not (B.null name) -> Just name
        Right _ -> Nothing
        Left (_ :: SomeException) -> Nothing
  -- Not yet heard playing by this deck: a queue found empty after a
  -- restart says nothing about whether the playlist was played out.
  on <- newTVarIO ((\n -> OnPlaylist n [] Nothing False 0) <$> kept)
  Shared index room mode dir on <$> newTVarIO Nothing <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO M.empty <*> pure now <*> pure say

onFile :: FilePath -> FilePath
onFile d = d </> "playlist"

-- | Moves when a saved playlist changed on the index.
storedVersion :: Shared -> STM Int
storedVersion = readTVar . shStored

-- | Moves when a sticker on a saved playlist changed on the index.
stickerVersion :: Shared -> STM Int
stickerVersion = readTVar . shStickers

-- | The playlist this room's queue was last made from.
playingFrom :: Shared -> STM (Maybe OnPlaylist)
playingFrom = readTVar . shOn

-- | A line for the journal, under the playlists' name.
journalled :: Shared -> B.ByteString -> IO ()
journalled sh t = shSay sh ("playlists: " <> t)

-- | Say which playlist the queue was made from, and keep its name.
setOn :: Shared -> Maybe OnPlaylist -> IO ()
setOn sh on = do
  old <- atomically (swapTVar (shOn sh) on)
  unless (fmap opName old == fmap opName on) $ forM_ (shStateDir sh) $ \d -> do
    r <- try $ do
      B.writeFile (onFile d <> ".new") (maybe "" opName on <> "\n")
      renameFile (onFile d <> ".new") (onFile d)
    case r of
      Left (e :: SomeException) -> shSay sh ("playlists: could not keep which playlist the queue is from: " <> B.pack (show e))
      Right () -> pure ()

-- | Start the two threads that keep up with the index: the one that
-- waits for its playlists to change, and the one that writes bookmarks.
startShared :: Shared -> IO ()
startShared sh = do
  shSay sh ("playlists: kept on the index at " <> whereIs sh <> ", a plain play after a load resumes by " <> resumeModeName (shResume sh))
  void (forkIO (watchIndex sh))
  void (forkIO (writer sh))

whereIs :: Shared -> B.ByteString
whereIs sh = let Addr h p = shIndex sh in B.pack h <> ":" <> B.pack (show p)

-- ---------------------------------------------------------------------
-- Talking to the index
-- ---------------------------------------------------------------------

-- | An action with an end. Nothing when it has not finished in time;
-- the thread it ran on is then told to stop.
bounded :: Int -> IO a -> IO (Maybe (Either SomeException a))
bounded ms act = do
  box <- newEmptyTMVarIO
  tid <- forkIO (try act >>= atomically . putTMVar box)
  late <- registerDelay (ms * 1000)
  r <- atomically $ (Just <$> takeTMVar box) `orElse` (readTVar late >>= check >> pure Nothing)
  when (isNothing r) (killThread tid)
  pure r

-- | One conversation with the index, on a connection made for it. Left
-- with why when the index could not be reached or did not finish.
withIndex :: Shared -> (Conn -> IO a) -> IO (Either B.ByteString a)
withIndex sh = withMpd indexPatience (shIndex sh)

-- | One conversation with an MPD that has so many milliseconds to
-- finish.
withMpd :: Int -> Addr -> (Conn -> IO a) -> IO (Either B.ByteString a)
withMpd patience addr f = do
  r <- bounded patience (bracket (openMpd addr) (\c -> try (closeConn c) :: IO (Either SomeException ())) f)
  pure $ case r of
    Nothing -> Left ("did not answer within " <> B.pack (show (patience `div` 1000)) <> " seconds")
    Just (Left e) -> Left ("could not be reached: " <> reason (B.pack (show e)))
    Just (Right a) -> Right a
  where
    -- The system's own words for it, which an exception from the
    -- network library carries last, in brackets: "Connection refused".
    reason t = case B.breakEnd (== '(') t of
      (before, inside) | not (B.null before), Just (r, ')') <- B.unsnoc inside, not (B.null r) -> r
      _ -> t

-- | Send lines and read the whole reply. A connection that ends first is
-- an error, which 'withIndex' reports.
exchange :: Conn -> [B.ByteString] -> IO Reply
exchange c ls = do
  sendLines c ls
  r <- readReply c
  maybe (throwIO (userError "the connection was closed")) pure r

-- | Send lines and read the reply's lines, or the refusal.
asking :: Conn -> [B.ByteString] -> IO (Either B.ByteString [B.ByteString])
asking c ls = do
  r <- exchange c ls
  pure (maybe (Right (replyLines r)) Left (replyAck r))

-- | What a client is told when the index did not answer.
unreachable :: Shared -> B.ByteString -> B.ByteString -> B.ByteString
unreachable sh verb why = showAck (Ack 5 0 verb ("saved playlists are kept on the index at " <> whereIs sh <> ", which " <> why))

bump :: TVar Int -> IO ()
bump v = atomically (modifyTVar' v (+ 1))

stickerGet, stickerDelete :: B.ByteString -> B.ByteString
stickerGet name = "sticker get playlist " <> quote name <> " " <> resumeSticker
stickerDelete name = "sticker delete playlist " <> quote name <> " " <> resumeSticker

stickerSet :: B.ByteString -> B.ByteString -> B.ByteString
stickerSet name value = "sticker set playlist " <> quote name <> " " <> resumeSticker <> " " <> quote value

-- ---------------------------------------------------------------------
-- For the Conductor
-- ---------------------------------------------------------------------

-- | One command that is carried out on the index: the client's answer,
-- byte for byte as the index gave it.
--
-- MPD keeps a playlist's stickers under the playlist's name and leaves
-- them behind when the playlist is renamed or removed (seen with MPD
-- 0.24.20: after @rename@, @sticker get@ under the new name finds
-- nothing, and the old sticker is there again if a playlist is later
-- given the old name). So the bookmark is moved with a rename and
-- removed with an @rm@ here. The page does the same for its own two
-- stickers.
forward :: Shared -> B.ByteString -> IO B.ByteString
forward sh l = do
  r <- withIndex sh $ \c -> case (verbOf l, tokens l) of
    ("rm", Just [_, name]) -> do
      _ <- asking c [stickerDelete name]
      rp <- exchange c [l]
      pure (rp, if isNothing (replyAck rp) then Just (name, Nothing) else Nothing)
    ("rename", Just [_, old, new]) -> do
      kept <- either (const Nothing) stickerValue <$> asking c [stickerGet old]
      forM_ kept $ \_ -> asking c [stickerDelete old]
      rp <- exchange c [l]
      let done = isNothing (replyAck rp)
      forM_ kept $ \v -> asking c [stickerSet (if done then new else old) v]
      pure (rp, if done then Just (old, Just new) else Nothing)
    _ -> do
      rp <- exchange c [l]
      pure (rp, Nothing)
  case r of
    Left why -> pure (unreachable sh (verbOf l) why)
    Right (rp, renamed) -> do
      when (isNothing (replyAck rp)) $ do
        when (changesPlaylists l) (bump (shStored sh))
        when (changesStickers l) (bump (shStickers sh))
      forM_ renamed $ \(old, new) -> do
        on <- readTVarIO (shOn sh)
        atomically $ modifyTVar' (shPending sh) (M.delete old)
        case on of
          Just p | opName p == old -> setOn sh ((\n -> p {opName = n}) <$> new)
          _ -> pure ()
      pure (replyRaw rp)

-- | A command list whose every command is carried out on the index.
forwardList :: Shared -> Bool -> [B.ByteString] -> IO B.ByteString
forwardList sh ok ls = do
  r <- withIndex sh $ \c -> exchange c ((if ok then "command_list_ok_begin" else "command_list_begin") : ls <> ["command_list_end"])
  case r of
    Left why -> pure (unreachable sh "command_list" why)
    Right rp -> do
      when (isNothing (replyAck rp)) $ do
        when (any changesPlaylists ls) (bump (shStored sh))
        when (any changesStickers ls) (bump (shStickers sh))
      pure (replyRaw rp)

-- | @save@: this room's queue, written to the index as a playlist.
--
-- The second argument reads the room's queue (@playlistinfo@). The
-- answer is MPD's own for each case MPD has: a playlist that exists and
-- no mode to say what to do about it is refused as MPD refuses it.
--
-- WHAT THE INDEX DOES NOT KNOW IS LEFT OUT. MPD's own save writes down
-- whatever the queue holds. The index takes an entry only if it is in
-- its database or is a stream's address, so a file the index has not
-- walked to yet is not saved, and the journal says how many were not.
-- When none of the queue could be saved the client is given the index's
-- refusal.
saveQueue :: Shared -> IO (Either B.ByteString [B.ByteString]) -> B.ByteString -> IO B.ByteString
saveQueue sh readQueue l = case readSave l of
  Left why -> pure (showAck (Ack 2 0 "save" why))
  Right (name, _)
    | B.null name || B.any (`elem` ("/\n\r" :: String)) name ->
        pure (showAck (Ack 2 0 "save" "playlist name is invalid: playlist names may not contain slashes or newlines"))
  Right (name, mode) -> do
    q <- readQueue
    case q of
      Left ack -> pure (ack <> "\n")
      Right queue -> do
        let files = filesOf queue
        r <- withIndex sh $ \c -> do
          names <- either (const []) namesOf <$> asking c ["listplaylists"]
          let exists = name `elem` names
          if exists && mode == Create
            then pure (Left (showAck (Ack 56 0 "save" "Playlist already exists")))
            else do
              let first
                    | exists = ["playlistclear " <> quote name | mode == Replace]
                    | null files = emptyPlaylist name
                    | otherwise = []
              writeEntries c (first <> map (playlistAddLine name) files)
        case r of
          Left why -> pure (unreachable sh "save" why)
          Right (Left ack) -> pure ack
          Right (Right left) -> do
            bump (shStored sh)
            when (left > 0) $
              shSay sh ("playlists: saved " <> B.pack (show (length files - left)) <> " of " <> B.pack (show (length files)) <> " tracks as " <> name <> "; the index does not have the rest in its library")
            pure "OK\n"

-- | The commands that make a playlist with nothing in it on the index,
-- which is what MPD's own save makes of an empty queue. playlistclear
-- refuses a name that is not there (seen with MPD 0.24.20), and there
-- is no command to make an empty playlist. The index's own @save@ makes
-- one of the index's own queue, which is empty: nothing can be queued
-- there over the network. The clear after it is for an index whose
-- queue somebody filled at its own socket.
emptyPlaylist :: B.ByteString -> [B.ByteString]
emptyPlaylist name = ["save " <> quote name, "playlistclear " <> quote name]

-- | Send playlist commands to the index in command lists, going on past
-- an entry the index does not have.
writeEntries :: Conn -> [B.ByteString] -> IO (Either B.ByteString Int)
writeEntries = sendSkipping "playlistadd" "save"

-- | Send commands to an MPD in command lists, going on past one that is
-- refused because of the single entry it names: a file the database
-- does not have (MPD's error 50) or an address it cannot play (2). MPD
-- stops a command list at the first refusal and keeps what came before
-- it, so the rest is sent again from the command after.
--
-- The first argument is the command that may be passed over (@add@,
-- @playlistadd@), the second the command the client sent, which a
-- refusal is to name. Right with how many were passed over. Left with
-- the refusal the client gets: one that is not about a single entry, or
-- the last one when nothing at all was taken.
sendSkipping :: B.ByteString -> B.ByteString -> Conn -> [B.ByteString] -> IO (Either B.ByteString Int)
sendSkipping may as c = go 0 0 Nothing . chunked
  where
    go :: Int -> Int -> Maybe Ack -> [[B.ByteString]] -> IO (Either B.ByteString Int)
    go left taken lastAck [] = pure $ case lastAck of
      Just a | taken == 0 && left > 0 -> Left (showAck a {ackIndex = 0, ackVerb = as})
      _ -> Right left
    go left taken lastAck (chunk : rest) = do
      r <- asking c (commandList False chunk)
      case r of
        Right _ -> go left (taken + length chunk) lastAck rest
        Left line -> case readAck line of
          Just a
            | ackCode a `elem` [50, 2]
            , ackVerb a == may
            , ackIndex a < length chunk ->
                let after = drop (ackIndex a + 1) chunk
                 in go (left + 1) (taken + ackIndex a) (Just a) ([after | not (null after)] <> rest)
          Just a -> pure (Left (showAck a {ackIndex = 0, ackVerb = as}))
          Nothing -> pure (Left (line <> "\n"))

-- | What the Conductor can ask the room's own MPD while commands are
-- looked at.
data RoomAsk = RoomAsk
  { -- | What the room is doing, as a client would be told.
    raNow :: IO (Maybe RoomNow)
  , -- | The file at a place in the queue.
    raFileAt :: Int -> IO (Maybe B.ByteString)
  , -- | The kinds of address the room's MPD can play, as the start of
    -- such an address ("http://"), or Nothing when it did not say.
    raSchemes :: IO (Maybe [B.ByteString])
  }

-- | Commands as they go to the room's MPD, and for each command the
-- client sent, how many were sent in its place and its name.
data Prepared = Prepared
  { prLines :: [B.ByteString]
  , prShape :: [(Int, B.ByteString)]
  }
  deriving stock (Eq, Show)

-- | Commands that need no looking at, as they are.
unprepared :: [B.ByteString] -> Prepared
unprepared ls = Prepared ls [(1, verbOf l) | l <- ls]

-- | Whether commands have to be looked at before they go to MPD: any
-- @load@, and while the queue was made from a playlist, anything that
-- starts, stops or empties it.
needsPreparing :: Shared -> [B.ByteString] -> IO Bool
needsPreparing sh ls
  | any ((== Just Loads) . placeOf) ls = pure True
  | any watched ls = isJust <$> readTVarIO (shOn sh)
  | otherwise = pure False

data Walk = Walk
  { -- | Whether the queue is empty at this point of the commands, once
    -- known.
    wEmpty :: Maybe Bool
  , -- | Whether nothing is playing at this point, once known.
    wStopped :: Maybe Bool
  , -- | Whether a playlist was loaded whole earlier in these commands.
    wLoaded :: Bool
  }

-- | Look at commands on their way to the room's MPD.
--
-- * A @load@ becomes an @add@ for each entry of the playlist the index
--   holds that a room can queue. Into an empty queue, whole, it makes
--   the queue that playlist's.
-- * A @clear@, a @stop@ or a pause while the room plays a playlist's
--   queue is where the playlist is left: the bookmark is taken from
--   what the room is hearing at that moment.
-- * A plain @play@ on a queue just made from a playlist, with nothing
--   playing, becomes a @seek@ to where the playlist was left.
--
-- Left is the refusal the client gets, with its newline.
prepare :: Shared -> RoomAsk -> [B.ByteString] -> IO (Either B.ByteString Prepared)
prepare sh ra ls = do
  memo <- newIORef Nothing
  let room = do
        m <- readIORef memo
        case m of
          Just r -> pure r
          Nothing -> do
            r <- raNow ra
            writeIORef memo (Just r)
            pure r
      emptyAt w = maybe (maybe False ((== 0) . rnLength) <$> room) pure (wEmpty w)
      stoppedAt w = maybe (maybe False ((== Stopped) . rnState) <$> room) pure (wStopped w)
      keep w l acc = go w (([l], (1, verbOf l)) : acc)
      go :: Walk -> [([B.ByteString], (Int, B.ByteString))] -> Int -> [B.ByteString] -> IO (Either B.ByteString Prepared)
      go _ acc _ [] =
        let done = reverse acc
         in pure (Right (Prepared (concatMap fst done) (map snd done)))
      -- A line MPD would refuse as badly quoted is MPD's to refuse.
      go w acc i (l : rest) = case (verbOf l, maybe ["?"] (drop 1) (tokens l)) of
        ("clear", _) -> do
          leave sh room True
          keep w {wEmpty = Just True, wStopped = Just True, wLoaded = False} l acc (i + 1) rest
        ("stop", _) -> do
          leave sh room False
          keep w {wStopped = Just True} l acc (i + 1) rest
        ("pause", a) | a `elem` [[], ["1"]] -> do
          leave sh room False
          keep w l acc (i + 1) rest
        ("load", _) -> case readLoad l of
          Left why -> pure (Left (showAck (Ack 2 i "load" why)))
          Right ask -> do
            got <- fetch sh (laName ask)
            case got of
              Left why -> pure (Left (unreachable sh "load" why))
              Right (Left line) ->
                pure (Left (maybe (line <> "\n") (\a -> showAck a {ackIndex = i, ackVerb = "load"}) (readAck line)))
              Right (Right (listed, dead, mark)) -> do
                -- The index's MPD and this room's need not play the same
                -- kinds of address, and one this room's refuses would
                -- end a command list at that track with the rest unsent.
                (entries, deaf) <-
                  if any isAddress listed
                    then do
                      schemes <- raSchemes ra
                      let ok uri = not (isAddress uri) || maybe True (any (`B.isPrefixOf` uri)) schemes
                      pure (filter ok listed, length (filter (not . ok) listed))
                    else pure (listed, 0)
                let wanted = ranged (laRange ask) entries
                when (dead + deaf > 0) $
                  shSay sh ("playlists: " <> laName ask <> ": " <> counted (dead + deaf) <> " left out, not in the library or not something this room can play")
                e <- emptyAt w
                let whole = e && isNothing (laRange ask) && not (null wanted)
                when whole (becomes sh (laName ask) wanted mark)
                go
                  w {wEmpty = Just (e && null wanted), wLoaded = wLoaded w || whole}
                  ((map addLine wanted, (length wanted, "load")) : acc)
                  (i + 1)
                  rest
        ("play", []) -> do
          s <- stoppedAt w
          on <- readTVarIO (shOn sh)
          l' <- case on of
            Just p | s, Just (Just at) <- opStart p -> do
              -- Loaded by these same commands, the queue is as it was
              -- loaded. Loaded earlier, it may have been changed since.
              sure <-
                if wLoaded w
                  then pure True
                  else (== lookupAt (fst at) (opEntries p)) <$> raFileAt ra (fst at)
              when sure $
                shSay sh ("playlists: " <> opName p <> " is taken up where it was left, at track " <> B.pack (show (fst at + 1)))
              pure (if sure then seekLine at else l)
            _ -> pure l
          started sh
          keep w {wStopped = Just False} l' acc (i + 1) rest
        (v, _)
          | watched l -> do
              started sh
              keep w {wStopped = Just False} l acc (i + 1) rest
          | v `elem` ["add", "addid", "findadd", "searchadd"] -> keep w {wEmpty = Just False} l acc (i + 1) rest
          | otherwise -> keep w l acc (i + 1) rest
  go (Walk Nothing Nothing False) [] 0 ls
  where
    lookupAt n xs = case drop n xs of
      (x : _) -> Just x
      [] -> Nothing
    isAddress uri = "://" `B.isInfixOf` uri

counted :: Int -> B.ByteString
counted n = B.pack (show n) <> (if n == 1 then " entry" else " entries")

-- | The queue is about to be started some way: a plain play's place is
-- used up, and a queue found run out from here on was played out.
started :: Shared -> IO ()
started sh = atomically $ modifyTVar' (shOn sh) (fmap (\p -> p {opStart = Nothing, opStarted = True}))

-- | A playlist's playable entries, how many are not, and its bookmark:
-- the one this room took and has not yet written, or the index's.
fetch :: Shared -> B.ByteString -> IO (Either B.ByteString (Either B.ByteString ([B.ByteString], Int, Maybe Bookmark)))
fetch sh name = do
  pending <- M.lookup name <$> readTVarIO (shPending sh)
  withIndex sh $ \c -> do
    info <- asking c ["listplaylistinfo " <> quote name]
    case info of
      Left ack -> pure (Left ack)
      Right ls -> do
        let (entries, dead) = entriesOf ls
        mark <- case pending of
          Just mine -> pure mine
          Nothing
            | shResume sh == ResumeOff -> pure Nothing
            | otherwise -> either (const Nothing) (\r -> stickerValue r >>= readBookmark) <$> asking c [stickerGet name]
        pure (Right (entries, dead, mark))

-- | The queue has just been made from a playlist, whole.
becomes :: Shared -> B.ByteString -> [B.ByteString] -> Maybe Bookmark -> IO ()
becomes sh name entries mark = do
  now <- shNow sh
  left <- atomically (swapTVar (shLeft sh) Nothing)
  let again = case left of
        Just (n, at) -> n == name && now - at <= restartWithin
        Nothing -> False
  start <-
    if again
      then do
        -- It was playing and was asked for again: from the top.
        when (shResume sh /= ResumeOff) (pend sh name Nothing)
        pure Nothing
      else pure (startFor (shResume sh) entries mark)
  setOn sh (Just (OnPlaylist name entries (Just start) False (maybe 0 fst start)))

-- | A bookmark to put on the index, or with Nothing to take off it.
pend :: Shared -> B.ByteString -> Maybe Bookmark -> IO ()
pend sh name mb = atomically (modifyTVar' (shPending sh) (M.insert name mb))

-- | The room's playlist is being left: paused, stopped, or (when
-- leaving) its queue emptied. The bookmark is what the room hears now.
leave :: Shared -> IO (Maybe RoomNow) -> Bool -> IO ()
leave sh room leaving = do
  on <- readTVarIO (shOn sh)
  forM_ on $ \p -> do
    when (shResume sh /= ResumeOff) $ do
      r <- room
      forM_ r $ \rn -> do
        mb <- bookmarkOf sh p rn
        forM_ mb $ \b -> do
          pend sh (opName p) b
          when (leaving && rnState rn == Playing) $ do
            now <- shNow sh
            atomically (writeTVar (shLeft sh) (Just (opName p, now)))
    when leaving (setOn sh Nothing)

-- | Where the room is in its playlist ('leftAt'), as the bookmark to
-- write, or with Just Nothing the word that there is none to keep.
bookmarkOf :: Shared -> OnPlaylist -> RoomNow -> IO (Maybe (Maybe Bookmark))
bookmarkOf sh p rn = forM (leftAt (opEntries p) (opPos p) rn) $ \place -> forM place $ \(i, el, f) -> do
  at <- round <$> getPOSIXTime
  pure (Bookmark i el at (shRoom sh) f)

-- ---------------------------------------------------------------------
-- The threads
-- ---------------------------------------------------------------------

-- | Puts the bookmarks taken on the index, the newest for each playlist,
-- and tries again later while the index does not answer.
writer :: Shared -> IO ()
writer sh = do
  told <- newIORef False
  forever $ do
    todo <- atomically $ do
      m <- readTVar (shPending sh)
      check (not (M.null m))
      pure (M.toList m)
    r <- withIndex sh $ \c -> forM todo $ \(name, mb) -> do
      a <- asking c [maybe (stickerDelete name) (stickerSet name . bookmarkValue) mb]
      pure (name, mb, a)
    case r of
      Left why -> do
        was <- readIORef told
        unless was $ shSay sh ("playlists: where a playlist was left could not be written to the index at " <> whereIs sh <> ", which " <> why <> "; it is kept here and written when the index answers")
        writeIORef told True
        threadDelay 5000000
      Right results -> do
        writeIORef told False
        forM_ results $ \(name, mb, a) -> do
          -- Written, or refused for good: either way it is not tried
          -- again, unless a newer one was taken meanwhile.
          atomically $ modifyTVar' (shPending sh) (M.update (\v -> if v == mb then Nothing else Just v) name)
          case a of
            Left line
              | Just ack <- readAck line
              , not (ackCode ack == 50 && isNothing mb) ->
                  shSay sh ("playlists: the index did not keep where " <> name <> " was left: " <> ackWhy ack <> (if ackCode ack == 4 then " (the index has to let the rooms keep stickers: services.nixtune-index.playlists.stickers)" else ""))
            _ -> pure ()

-- | Waits for the index to say that a saved playlist or a sticker
-- changed, and moves the versions the Conductor's idle watches. The
-- wait is ended and begun again every minute, so an index that went
-- away without a word is noticed.
watchIndex :: Shared -> IO ()
watchIndex sh = do
  down <- newIORef False
  forever $ do
    r <- try $ bracket (openMpd (shIndex sh)) (\c -> try (closeConn c) :: IO (Either SomeException ())) $ \c -> do
      was <- readIORef down
      when was $ shSay sh ("playlists: the index at " <> whereIs sh <> " answers again")
      writeIORef down False
      -- Whatever changed while it was not being watched.
      bump (shStored sh)
      bump (shStickers sh)
      forever $ do
        sendLines c ["idle stored_playlist sticker"]
        got <- bounded 60000 (readReply c)
        rp <- case got of
          Just (Right (Just rp)) -> pure rp
          Just (Right Nothing) -> throwIO (userError "the connection was closed")
          Just (Left e) -> throwIO e
          Nothing -> do
            sendLines c ["noidle"]
            again <- bounded indexPatience (readReply c)
            case again of
              Just (Right (Just rp)) -> pure rp
              _ -> throwIO (userError "no answer")
        when ("changed: stored_playlist" `elem` replyLines rp) (bump (shStored sh))
        when ("changed: sticker" `elem` replyLines rp) (bump (shStickers sh))
    case r of
      Left (e :: SomeException) -> do
        was <- readIORef down
        unless was $ shSay sh ("playlists: the index at " <> whereIs sh <> " does not answer (" <> B.pack (show e) <> "); saved playlists cannot be listed, loaded or changed until it does")
        writeIORef down True
      Right () -> pure ()
    threadDelay 5000000

-- | Keeps the bookmark of a room that plays on: when the room moves to
-- another track of its playlist the bookmark moves to it, and when the
-- queue runs out the playlist is finished and has no bookmark.
--
-- The first argument is something that changes whenever what the room
-- is doing does (the song heard, MPD's song, playing or not); the second
-- asks the room.
--
-- A bookmark is not written on a timer. Every write wakes every page of
-- every room to read the playlists' stickers again, and the moments that
-- matter are already taken when they happen: a pause, a stop and a new
-- queue ('prepare'). If the power goes, the playlist is taken up at the
-- start of the track it was in.
spawnBookmarker :: (Eq k) => Shared -> STM k -> IO (Maybe RoomNow) -> IO ()
spawnBookmarker sh key askRoom = unless (shResume sh == ResumeOff) $ void $ forkIO $ do
  k0 <- atomically key
  let loop lastSeen = do
        _ <- atomically (key >>= \k -> check (k /= lastSeen))
        -- Let a burst of changes settle: three skips are one move.
        threadDelay 1000000
        k <- atomically key
        r <- try look
        case r of
          Left (e :: SomeException) -> shSay sh ("playlists: could not look at the room for a bookmark: " <> B.pack (show e))
          Right () -> pure ()
        loop k
  -- Once at the start too, for a deck restarted while its room plays.
  _ <- try look :: IO (Either SomeException ())
  loop k0
  where
    look = do
      on <- readTVarIO (shOn sh)
      forM_ on $ \p0 -> do
        p <- known p0
        when (null (opEntries p0) && not (null (opEntries p))) $
          atomically $ modifyTVar' (shOn sh) (fmap (\q -> if opName q == opName p && null (opEntries q) then q {opEntries = opEntries p} else q))
        mrn <- askRoom
        forM_ mrn $ \rn ->
          if rnState rn == Stopped && isNothing (rnSong rn) && opStarted p && isNothing (opStart p)
            then do
              -- MPD has no current song only when the queue ran out or
              -- was emptied, and an emptied queue is no longer this
              -- playlist's.
              still <- sameStill p
              when still $ do
                shSay sh ("playlists: " <> opName p <> " played to its end; it starts from the top next time")
                pend sh (opName p) Nothing
                setOn sh Nothing
            else do
              mb <- bookmarkOf sh p rn
              forM_ mb $ \b -> do
                changed <- atomically $ do
                  cur <- readTVar (shOn sh)
                  case cur of
                    Just q | opName q == opName p -> do
                      writeTVar (shOn sh) (Just q {opStarted = True, opStart = Nothing, opPos = maybe (opPos q) bmPos b})
                      pure True
                    _ -> pure False
                when changed (pend sh (opName p) b)
    sameStill p = (== Just (opName p)) . fmap opName <$> readTVarIO (shOn sh)
    -- After a restart only the name is known: ask the index what the
    -- playlist holds.
    known p
      | not (null (opEntries p)) = pure p
      | otherwise = do
          r <- withIndex sh (\c -> asking c ["listplaylistinfo " <> quote (opName p)])
          pure $ case r of
            Right (Right ls) -> p {opEntries = fst (entriesOf ls)}
            _ -> p

-- ---------------------------------------------------------------------
-- Moving a room's own playlists to the index
-- ---------------------------------------------------------------------

-- | Copy every playlist a room's own MPD keeps to the index, with the
-- stickers on it. Nothing on the room is changed or removed. Without
-- the last argument nothing is written and what would be done is
-- printed. True when all of it went as said.
--
-- A playlist the index already has under the same name with the same
-- tracks is left alone, so running this twice does nothing the second
-- time. One whose tracks differ is copied as "NAME (ROOM)", and never
-- over anything.
--
-- What is copied of a playlist is what the room could queue of it
-- ('entriesOf'): an entry for a file that is no longer in the library
-- is left out and counted. Copying every line and letting the index
-- refuse some made the second run see a different playlist from the
-- one the first had written, and copy it again under another name.
movePlaylists :: Addr -> Addr -> B.ByteString -> Bool -> IO Bool
movePlaylists room index roomName apply = do
  r <- withMpd copyPatience room $ \rc -> do
    names <- either (const []) namesOf <$> asking rc ["listplaylists"]
    forM names $ \n -> do
      (files, dead) <- either (const ([], 0)) entriesOf <$> asking rc ["listplaylistinfo " <> quote n]
      stickers <- either (const []) stickersOf <$> asking rc ["sticker list playlist " <> quote n]
      pure (n, files, dead, stickers)
  case r of
    Left why -> say ("this room's MPD " <> why) >> pure False
    Right [] -> say "this room has no saved playlists of its own" >> pure True
    Right mine -> do
      done <- withMpd copyPatience index $ \ic -> do
        have <- either (const []) namesOf <$> asking ic ["listplaylists"]
        theirs <- forM have $ \n -> (,) n . either (const []) filesOf <$> asking ic ["listplaylist " <> quote n]
        fmap and $ forM mine $ \(n, files, dead, stickers) -> do
          let plan = target (M.fromList theirs) n files
              gone = if dead > 0 then " (" <> counted dead <> " of it not in the library, left out)" else ""
          case plan of
            Nothing -> say (n <> ": the index has it already, with the same " <> tracks (length files) <> gone) >> pure True
            Just as
              | not apply -> say (n <> ": would be copied as " <> as <> ", " <> tracks (length files) <> gone) >> pure True
              | otherwise -> do
                  w <- writeEntries ic (if null files then emptyPlaylist as else map (playlistAddLine as) files)
                  case w of
                    Left ack -> say (n <> ": NOT copied, the index refused: " <> B.filter (/= '\n') ack) >> pure False
                    Right left -> do
                      kept <- forM stickers $ \(k, v) -> asking ic ["sticker set playlist " <> quote as <> " " <> quote k <> " " <> quote v]
                      say (n <> ": copied as " <> as <> ", " <> tracks (length files - left) <> gone <> (if left > 0 then ", and " <> B.pack (show left) <> " more that the index would not take" else ""))
                      case [why | Left why <- kept] of
                        (why : _) -> say (n <> ": its colour and rule were NOT copied, the index refused: " <> why) >> pure False
                        [] -> pure True
      case done of
        Left why -> say ("the index " <> why) >> pure False
        Right ok -> do
          unless apply $ say "Nothing was written. Run it again with --apply to copy them."
          pure ok
  where
    say t = B.putStrLn t >> hFlush stdout
    tracks n = B.pack (show n) <> (if n == 1 then " track" else " tracks")
    stickersOf ls = [(k, B.drop 1 v) | l <- ls, Just kv <- [B.stripPrefix "sticker: " l], let (k, v) = B.break (== '=') kv, not (B.null v)]
    -- The name to copy to, or Nothing when the index has the same
    -- playlist already.
    target theirs n files = firstFree (n : (n <> " (" <> roomName <> ")") : [n <> " (" <> roomName <> " " <> B.pack (show k) <> ")" | k <- [2 :: Int ..]])
      where
        firstFree [] = Nothing
        firstFree (c : cs) = case M.lookup c theirs of
          Nothing -> Just c
          Just fs | fs == files -> Nothing
          Just _ -> firstFree cs
