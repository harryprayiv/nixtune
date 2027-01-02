-- | Saved playlists kept on the library's index, for every room: the
-- parts with no input or output of their own. "Nixtune.Deck.PlaylistsRun"
-- talks to the index and the Conductor calls it.
--
-- WHERE A PLAYLIST IS KEPT. Without this, a saved playlist is a file in
-- the playlist directory of one room's MPD, and each room has its own.
-- With an index (services.nixtune-index) the deck can keep them there
-- instead: the index is an MPD too, with a playlist directory of its
-- own, and the Conductor sends it every command about saved playlists.
-- The page, Home Assistant and an MPD app then see the same playlists
-- in every room, and a change made in one room shows in the others.
--
-- Three kinds of command ('Place'):
--
-- * The ones that only read or write a saved playlist (listplaylists,
--   listplaylist, listplaylistinfo, playlistlength, searchplaylist,
--   playlistadd, playlistclear, playlistdelete, playlistmove, rename,
--   rm, searchaddpl, and sticker on a playlist) go to the index as they
--   are and its answer is the client's.
-- * @load@ reads the playlist from the index and adds its tracks to
--   this room's queue.
-- * @save@ reads this room's queue and writes it to the index.
--
-- WHERE A PLAYLIST WAS LEFT. While a room plays a queue that was loaded
-- whole from a playlist, the deck keeps a 'Bookmark' for that playlist
-- on the index, as an MPD sticker on the playlist: which entry, and how
-- far into it. When the queue is next made from that playlist and
-- started with a plain @play@, in any room, it starts there.
module Nixtune.Deck.Playlists
  ( -- * MPD's words
    tokens
  , quote

    -- * Which commands are about saved playlists
  , Place (..)
  , placeOf
  , changesPlaylists
  , changesStickers
  , watched

    -- * What a playlist holds
  , entriesOf
  , filesOf
  , namesOf

    -- * load
  , LoadAsk (..)
  , readLoad
  , ranged
  , addLine

    -- * save
  , SaveMode (..)
  , readSave
  , playlistAddLine
  , chunked

    -- * The answer to commands that were sent as others
  , Ack (..)
  , readAck
  , showAck
  , collapse

    -- * Where a playlist was left
  , Bookmark (..)
  , resumeSticker
  , bookmarkValue
  , readBookmark
  , stickerValue
  , placeIn
  , ResumeMode (..)
  , readResumeMode
  , resumeModeName
  , startFor
  , seekLine
  , startGrace
  , endGrace
  , leftAt

    -- * The room, as a client would be told
  , RoomNow (..)
  , roomNowFrom
  ) where

import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Nixtune.Deck.MpdText (PlayState (..), field, pairs, readSeconds, showSeconds)
import Nixtune.Deck.Requests (readInt, verbOf)

-- ---------------------------------------------------------------------
-- MPD's words
-- ---------------------------------------------------------------------

-- | The words of a command line as MPD reads them: separated by blanks,
-- and a word in double quotes runs to the closing quote, with a
-- backslash taking the next character as it is. Nothing for a line MPD
-- would refuse: a quote never closed, or closed in the middle of a word.
tokens :: B.ByteString -> Maybe [B.ByteString]
tokens = go . B.dropWhile isSpace
  where
    go s = case B.uncons s of
      Nothing -> Just []
      Just ('"', rest) -> quoted rest []
      Just _ ->
        let (w, rest) = B.break isSpace s
         in (w :) <$> go (B.dropWhile isSpace rest)
    quoted s acc = case B.uncons s of
      Nothing -> Nothing
      Just ('"', rest) -> case B.uncons rest of
        Nothing -> Just [B.pack (reverse acc)]
        Just (c, _)
          | isSpace c -> (B.pack (reverse acc) :) <$> go (B.dropWhile isSpace rest)
          | otherwise -> Nothing
      Just ('\\', rest) -> case B.uncons rest of
        Nothing -> Nothing
        Just (c, rest') -> quoted rest' (c : acc)
      Just (c, rest) -> quoted rest (c : acc)

-- | A word in double quotes, as MPD reads it back.
quote :: B.ByteString -> B.ByteString
quote s = "\"" <> B.concatMap esc s <> "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c = B.singleton c

-- ---------------------------------------------------------------------
-- Which commands are about saved playlists
-- ---------------------------------------------------------------------

-- | Where a command about saved playlists is carried out.
data Place
  = -- | On the index, as it is.
    AtIndex
  | -- | Read from the index, added to this room's queue.
    Loads
  | -- | Read from this room's queue, written to the index.
    Saves
  deriving stock (Eq, Show)

-- | Where a command is carried out, or Nothing for a command that is not
-- about saved playlists and goes to the room's MPD as before.
placeOf :: B.ByteString -> Maybe Place
placeOf l = case verbOf l of
  "load" -> Just Loads
  "save" -> Just Saves
  "sticker" | onPlaylist -> Just AtIndex
  v | v `elem` indexVerbs -> Just AtIndex
  _ -> Nothing
  where
    -- sticker VERB playlist ...: the second word after the verb.
    onPlaylist = case tokens l of
      Just (_ : _ : "playlist" : _) -> True
      _ -> False

indexVerbs :: [B.ByteString]
indexVerbs =
  [ "listplaylists", "listplaylist", "listplaylistinfo", "playlistlength"
  , "searchplaylist", "playlistadd", "playlistclear", "playlistdelete"
  , "playlistmove", "rename", "rm"
  , -- Search the database and add what is found to a saved playlist:
    -- the index has both.
    "searchaddpl"
  ]

-- | Whether a command carried out on the index changes a saved
-- playlist, so that every room's clients waiting in idle are told.
changesPlaylists :: B.ByteString -> Bool
changesPlaylists l = verbOf l `elem` ["playlistadd", "playlistclear", "playlistdelete", "playlistmove", "rename", "rm", "searchaddpl"]

-- | Whether a command carried out on the index changes a sticker.
changesStickers :: B.ByteString -> Bool
changesStickers l = case tokens l of
  Just ("sticker" : v : _) -> v `elem` ["set", "delete", "inc", "dec"]
  _ -> False

-- | The commands that start, stop or empty the queue. While the queue
-- was made from a playlist these are looked at before they go to MPD:
-- a @clear@, a @stop@ or a pause is where the playlist is left, and a
-- plain @play@ is where it is taken up.
watched :: B.ByteString -> Bool
watched l =
  verbOf l
    `elem` [ "clear", "stop", "pause", "play", "playid", "seek", "seekid"
           , "seekcur", "next", "previous"
           ]

-- ---------------------------------------------------------------------
-- What a playlist holds
-- ---------------------------------------------------------------------

-- | The entries of a @listplaylistinfo@ reply that a room can queue, in
-- order, and how many it cannot.
--
-- MPD lists every line of a saved playlist. For a file its database
-- knows it adds the file's details (Last-Modified, the tags, the
-- length), and for one it does not know it gives the @file:@ line
-- alone: seen with MPD 0.24.20 for a file that had been renamed away. A
-- stream's address is given alone too, and is playable. So an entry
-- counts when it has details or is an address with a scheme.
--
-- MPD's own @load@ leaves out what it cannot find and loads the rest.
-- This is how the deck does the same without asking about each file.
entriesOf :: [B.ByteString] -> ([B.ByteString], Int)
entriesOf ls = (map fst good, length groups - length good)
  where
    groups = grouped ls
    -- Each file with whether any line of details follows it.
    grouped [] = []
    grouped (l : rest) = case B.stripPrefix "file: " l of
      Just uri ->
        let (details, more) = break (B.isPrefixOf "file: ") rest
         in (uri, not (null details)) : grouped more
      Nothing -> grouped rest
    good = [g | g@(uri, detailed) <- groups, detailed || hasScheme uri]

hasScheme :: B.ByteString -> Bool
hasScheme uri = case B.breakSubstring "://" uri of
  (scheme, rest) -> not (B.null rest) && not (B.null scheme) && B.all schemeChar scheme
  where
    schemeChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c `elem` ("+-." :: String)

-- | Every @file:@ of a reply, in order: a queue's (@playlistinfo@) or a
-- playlist's (@listplaylist@).
filesOf :: [B.ByteString] -> [B.ByteString]
filesOf = mapMaybe (B.stripPrefix "file: ")

-- | The names in a @listplaylists@ reply.
namesOf :: [B.ByteString] -> [B.ByteString]
namesOf = mapMaybe (B.stripPrefix "playlist: ")

-- ---------------------------------------------------------------------
-- load
-- ---------------------------------------------------------------------

-- | A @load@ as the deck carries it out.
data LoadAsk = LoadAsk
  { -- | The playlist.
    laName :: B.ByteString
  , -- | The entries wanted, from and up to but not including, or Nothing
    -- for all of them.
    laRange :: Maybe (Int, Maybe Int)
  }
  deriving stock (Eq, Show)

-- | Read a @load@ line: @load NAME@, or @load NAME START:END@ with END
-- left out for the rest, or @load NAME N@ for one entry. Left with why
-- for anything else. MPD 0.23.1 added a third word, a place in the queue
-- to load to; no client of nixtune's sends it and it is refused.
readLoad :: B.ByteString -> Either B.ByteString LoadAsk
readLoad l = case tokens l of
  Just [_, name] -> Right (LoadAsk name Nothing)
  Just [_, name, r] -> maybe (Left "Bad range") (Right . LoadAsk name . Just) (readRange r)
  Just (_ : _ : _ : _ : _) -> Left "a playlist kept on the index cannot be loaded to a place in the queue; load it and move the tracks"
  _ -> Left "wrong number of arguments for \"load\""

readRange :: B.ByteString -> Maybe (Int, Maybe Int)
readRange r = case B.split ':' r of
  [one] -> (\n -> (n, Just (n + 1))) <$> readInt one
  [a, b]
    | B.null b -> (\x -> (x, Nothing)) <$> readInt a
    | otherwise -> case (readInt a, readInt b) of
        (Just x, Just y) | y >= x -> Just (x, Just y)
        _ -> Nothing
  _ -> Nothing

-- | The entries a load asked for.
ranged :: Maybe (Int, Maybe Int) -> [a] -> [a]
ranged Nothing xs = xs
ranged (Just (from, upTo)) xs = maybe id (\e -> take (e - from)) upTo (drop from xs)

-- | The command that adds one entry to a queue.
addLine :: B.ByteString -> B.ByteString
addLine uri = "add " <> quote uri

-- ---------------------------------------------------------------------
-- save
-- ---------------------------------------------------------------------

-- | How a @save@ treats a playlist that exists.
data SaveMode
  = -- | Refuse: MPD's own behaviour with no mode given.
    Create
  | -- | Add the queue to its end.
    Append
  | -- | Its tracks become the queue's.
    Replace
  deriving stock (Eq, Show)

-- | Read a @save@ line: the name, and MPD 0.24's mode when given.
readSave :: B.ByteString -> Either B.ByteString (B.ByteString, SaveMode)
readSave l = case tokens l of
  Just [_, name] -> Right (name, Create)
  Just [_, name, "create"] -> Right (name, Create)
  Just [_, name, "append"] -> Right (name, Append)
  Just [_, name, "replace"] -> Right (name, Replace)
  Just [_, _, _] -> Left "Unrecognized save mode, expected one of: create, append, replace"
  _ -> Left "wrong number of arguments for \"save\""

-- | The command that adds one entry to the end of a saved playlist.
playlistAddLine :: B.ByteString -> B.ByteString -> B.ByteString
playlistAddLine name uri = "playlistadd " <> quote name <> " " <> quote uri

-- | Lines in groups that each fit one command list: MPD reads a list of
-- at most max_command_list_size, 2048 KiB unless configured, and the
-- deck keeps to half of that.
chunked :: [B.ByteString] -> [[B.ByteString]]
chunked = go [] 0
  where
    most = 1024 * 1024 :: Int
    go acc _ [] = [reverse acc | not (null acc)]
    go acc size (l : ls)
      | not (null acc) && size + B.length l + 1 > most = reverse acc : go [l] (B.length l + 1) ls
      | otherwise = go (l : acc) (size + B.length l + 1) ls

-- ---------------------------------------------------------------------
-- The answer to commands that were sent as others
-- ---------------------------------------------------------------------

-- | MPD's refusal: @ACK [code\@index] {command} message@.
data Ack = Ack
  { -- | MPD's error number.
    ackCode :: Int
  , -- | Which command of a list it was, from 0.
    ackIndex :: Int
  , -- | The command's name.
    ackVerb :: B.ByteString
  , -- | Why.
    ackWhy :: B.ByteString
  }
  deriving stock (Eq, Show)

-- | Read a refusal.
readAck :: B.ByteString -> Maybe Ack
readAck l = do
  rest <- B.stripPrefix "ACK [" l
  let (code, rest1) = B.break (== '@') rest
      (idx, rest2) = B.break (== ']') (B.drop 1 rest1)
  c <- readInt code
  i <- readInt idx
  rest3 <- B.stripPrefix "] {" rest2
  let (verb, rest4) = B.break (== '}') rest3
  pure (Ack c i verb (B.dropWhile (== ' ') (B.drop 1 rest4)))

-- | A refusal as MPD writes it, with its newline.
showAck :: Ack -> B.ByteString
showAck (Ack c i v why) = "ACK [" <> int c <> "@" <> int i <> "] {" <> v <> "} " <> why <> "\n"

-- | The answer a client is owed when some of its commands were sent to
-- MPD as several others, or as none.
--
-- The client sent commands; the deck sent MPD, for each, so many
-- commands in its place (the shape: 1 for a command sent as it was, the
-- number of tracks for a @load@). MPD's answer counts the commands it
-- was sent. This puts it back in terms of the client's: one @list_OK@
-- for each of the client's commands when the list asked for them, and a
-- refusal that names the client's command and its place in the client's
-- list. A refused @add@ that stood for a @load@ is a refused @load@.
--
-- The arguments are whether the list asked for @list_OK@ lines, the
-- shape with each command's own name, and MPD's answer.
collapse :: Bool -> [(Int, B.ByteString)] -> B.ByteString -> B.ByteString
collapse listOk shape raw = B.concat [l <> "\n" | l <- go shape (B.lines raw)]
  where
    go cmds ls = case cmds of
      -- A command sent as nothing was carried out by the deck.
      (0, _) : rest -> ["list_OK" | listOk] <> go rest ls
      (n, verb) : rest -> case ls of
        [] -> []
        (l : more)
          | l == "list_OK" ->
              if n == 1 then ["list_OK" | listOk] <> go rest more else go ((n - 1, verb) : rest) more
          | Just a <- readAck l -> [B.init (showAck (mine a))]
          | l == "OK" -> finish cmds l
          | otherwise -> l : go cmds more
      [] -> ls
    -- Without list_OK lines MPD's answer is its last line alone, and any
    -- command sent as nothing still has nothing to say.
    finish cmds l
      | listOk = ["list_OK" | (0, _) <- cmds] <> [l]
      | otherwise = [l]
    mine a =
      let (i, verb) = owner (ackIndex a)
       in a {ackIndex = i, ackVerb = if verb == "load" then "load" else ackVerb a}
    -- Which of the client's commands the command MPD counted was sent for.
    owner wire = pick 0 0 shape
      where
        pick i _ [] = (i, "")
        pick i sent ((n, verb) : rest)
          | wire < sent + n = (i, verb)
          | otherwise = pick (i + 1) (sent + n) rest

-- ---------------------------------------------------------------------
-- Where a playlist was left
-- ---------------------------------------------------------------------

-- | Where a playlist was left.
data Bookmark = Bookmark
  { -- | Which of its entries, from 0, counting the entries a room could
    -- queue when it was loaded.
    bmPos :: !Int
  , -- | Seconds into it.
    bmElapsed :: !Double
  , -- | When, in seconds since 1970.
    bmAt :: !Int
  , -- | The room that left it there.
    bmRoom :: !B.ByteString
  , -- | The entry itself. The place is found by this, and the number
    -- only tells two of the same track apart, so a playlist edited since
    -- is still taken up at the right track.
    bmUri :: !B.ByteString
  }
  deriving stock (Eq, Show)

-- | The name of the sticker a bookmark is kept in, on the playlist. The
-- page's own stickers on a playlist are nixtune.color and nixtune.rule.
resumeSticker :: B.ByteString
resumeSticker = "nixtune.resume"

-- | A bookmark as the sticker holds it: @v1 POS ELAPSED WHEN ROOM URI@,
-- the entry last because it may hold blanks.
bookmarkValue :: Bookmark -> B.ByteString
bookmarkValue b =
  B.unwords ["v1", int (bmPos b), showSeconds (bmElapsed b), int (bmAt b), oneWord (bmRoom b), bmUri b]
  where
    oneWord r = if B.null r then "-" else B.map (\c -> if isSpace c then '_' else c) r

-- | A bookmark from a sticker's value. Nothing for anything else, which
-- is then no bookmark.
readBookmark :: B.ByteString -> Maybe Bookmark
readBookmark v = do
  (tag, r1) <- word v
  if tag == "v1" then pure () else Nothing
  (pos, r2) <- word r1
  (el, r3) <- word r2
  (at, r4) <- word r3
  (room, uri) <- word r4
  p <- readInt pos
  e <- readSeconds el
  w <- readInt at
  if B.null uri then Nothing else pure (Bookmark p e w room uri)
  where
    word s = case B.break (== ' ') s of
      (w, rest) | not (B.null w) -> Just (w, B.drop 1 rest)
      _ -> Nothing

-- | The value in a @sticker get@ reply, whose one line is
-- @sticker: NAME=VALUE@.
stickerValue :: [B.ByteString] -> Maybe B.ByteString
stickerValue ls = do
  l <- listToMaybe (mapMaybe (B.stripPrefix "sticker: ") ls)
  case B.break (== '=') l of
    (_, rest) | not (B.null rest) -> Just (B.drop 1 rest)
    _ -> Nothing

-- | Which entry a bookmark is at, among the entries as they are now:
-- the entry that is the bookmark's track, and of several the one
-- nearest the place it had. Nothing when the track is no longer in the
-- playlist.
placeIn :: [B.ByteString] -> B.ByteString -> Int -> Maybe Int
placeIn entries uri hint =
  listToMaybe (sortOn (\i -> (abs (i - hint), i)) [i | (i, e) <- zip [0 ..] entries, e == uri])

-- | What a plain @play@ does with a queue just made from a playlist.
data ResumeMode
  = -- | The track and the moment it was left at.
    ResumePosition
  | -- | The start of the track it was left in.
    ResumeTrack
  | -- | The top, always, and no bookmark is kept.
    ResumeOff
  deriving stock (Eq, Show)

-- | The mode by its name on the command line.
readResumeMode :: String -> Maybe ResumeMode
readResumeMode = \case
  "position" -> Just ResumePosition
  "track" -> Just ResumeTrack
  "off" -> Just ResumeOff
  _ -> Nothing

-- | The name of a mode.
resumeModeName :: ResumeMode -> B.ByteString
resumeModeName = \case
  ResumePosition -> "position"
  ResumeTrack -> "track"
  ResumeOff -> "off"

-- | A track left within this many seconds of its start is taken up at
-- its start: the first bars again cost nothing, and a fade in from the
-- third second of a track sounds like a mistake.
startGrace :: Double
startGrace = 5

-- | Where a queue just made from a playlist starts: the entry and the
-- seconds into it, or Nothing for the top, which a plain @play@ already
-- is.
startFor :: ResumeMode -> [B.ByteString] -> Maybe Bookmark -> Maybe (Int, Double)
startFor mode entries mb = do
  b <- mb
  i <- placeIn entries (bmUri b) (bmPos b)
  let at = case mode of
        ResumePosition | bmElapsed b >= startGrace -> bmElapsed b
        _ -> 0
  case mode of
    ResumeOff -> Nothing
    _ | i == 0 && at == 0 -> Nothing
    _ -> Just (i, at)

-- | The command that starts a stopped queue at an entry and a moment.
-- MPD's @seek@ starts playing there when nothing is playing, in one
-- step: seen with MPD 0.24.20, stopped, @seek 1 9.5@, then playing at
-- 9.500 of entry 1.
seekLine :: (Int, Double) -> B.ByteString
seekLine (i, at) = "seek " <> int i <> " " <> showSeconds at

-- | A track left within this many seconds of its end is finished: the
-- playlist is taken up at the start of the track after it. Taken up
-- where it was, the room would hear the last bars of a track it had
-- already left and then the next; and on the last track, a few seconds
-- of sound and silence.
endGrace :: Double
endGrace = 10

-- | Where a playlist is left, from what its room is doing: Nothing when
-- the room is not on one of its entries (stopped, or playing something
-- that was added to the queue beside it). Just Nothing when it is at
-- the end of its last entry, so the playlist has been played and has no
-- place to be taken up at. Otherwise the entry, the seconds into it and
-- its file.
--
-- The arguments are the playlist's entries as they were loaded, the
-- entry last bookmarked (which tells two of the same track apart), and
-- the room.
leftAt :: [B.ByteString] -> Int -> RoomNow -> Maybe (Maybe (Int, Double, B.ByteString))
leftAt entries hint rn = case (rnState rn, rnFile rn) of
  (Stopped, _) -> Nothing
  (_, Just f) | Just i <- placeIn entries f hint ->
    if ending
      then case drop (i + 1) entries of
        (after : _) -> Just (Just (i + 1, 0, after))
        [] -> Just Nothing
      else Just (Just (i, rnElapsed rn, f))
  _ -> Nothing
  where
    ending = case rnDuration rn of
      Just d -> d > endGrace && rnElapsed rn >= d - endGrace
      Nothing -> False

-- ---------------------------------------------------------------------
-- The room, as a client would be told
-- ---------------------------------------------------------------------

-- | What a room is doing: the parts of its status and current song that
-- decide where a playlist is left.
data RoomNow = RoomNow
  { -- | Playing, paused or stopped.
    rnState :: !PlayState
  , -- | How many tracks its queue holds.
    rnLength :: !Int
  , -- | The current song's place in the queue, when there is one.
    rnSong :: !(Maybe Int)
  , -- | Seconds into it.
    rnElapsed :: !Double
  , -- | Its length in seconds, when it has one: a stream has none.
    rnDuration :: !(Maybe Double)
  , -- | Its file.
    rnFile :: !(Maybe B.ByteString)
  }
  deriving stock (Eq, Show)

-- | From the lines of a @status@ reply and of a @currentsong@ reply.
roomNowFrom :: [B.ByteString] -> [B.ByteString] -> RoomNow
roomNowFrom st cur =
  RoomNow
    { rnState = case field "state" ps of
        Just "play" -> Playing
        Just "pause" -> Paused
        _ -> Stopped
    , rnLength = maybe 0 (max 0) (field "playlistlength" ps >>= readInt)
    , rnSong = field "song" ps >>= readInt
    , rnElapsed = maybe 0 (max 0) (field "elapsed" ps >>= readSeconds)
    , rnDuration = case field "duration" ps >>= readSeconds of
        Just d | d > 0 -> Just d
        _ -> Nothing
    , rnFile = listToMaybe (filesOf cur)
    }
  where
    ps = pairs st

int :: Int -> B.ByteString
int = B.pack . show
