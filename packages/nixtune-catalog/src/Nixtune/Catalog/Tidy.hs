-- | Putting files that are already in the library where their tags say
-- they belong.
--
-- WHY. The owner's library has 18,314 files in folders with " [HQ]"
-- after the album's name, from a pass he made by hand when a player of
-- his refused FLAC files. Nothing makes those folders now: new music is
-- named from its tags (Name), so a new track of such an album would
-- land in a second folder beside the first, and the same album is
-- split wherever he has it both ways. The catalog knows every file's
-- format, so the folder's name need not say it (2026-12-24).
--
-- WHAT IT MAY DO, AND NOTHING ELSE.
--
--   * It renames. A file is moved with rename(2), inside one file
--     system, and in no other way: nothing is copied and nothing is
--     deleted. A move that rename refuses is reported and left.
--   * A file is never moved onto a name that is there. That is checked
--     in the plan, against every file the catalog has, and again on
--     the disk at the moment of the move.
--   * Two files that would get one name are both left where they are.
--   * Every move is written to a log, the old path, a tab and the new
--     one, BEFORE it is made, and the log is what `undo` reads: it puts
--     back every file that is at its new path and not at its old one.
--     A run that is stopped half way is undone the same way.
--   * Without being told to apply, it does nothing but say what it
--     would do.
--
-- WHAT GOES WITH A FILE. Its line in its folder's `.checksums`, which
-- music.sh's duplicate check goes by, is taken out there and put in
-- the new folder's, under the file's new name. When a folder has given
-- up every audio file it had, to one folder, whatever else is in it (a
-- cover, a booklet) follows, where the new folder has nothing of that
-- name, and those moves are in the log too. A `.checksums` with no
-- line left is removed, and a folder with nothing left in it is
-- removed; both are made again by an undo.
--
-- A MARK TAKEN OFF BY NAME. The first run on the owner's library
-- (2026-12-24) moved 18,314 files and left 61 in thirteen " [HQ]"
-- folders: files whose tags have changed since they were named, so
-- that more than the mark differs, and WAV files whose tags cannot
-- name them at all. For those the plan can be told a mark to take off
-- (`strip`): a file in a folder that ends " [mark]" and that the tags
-- have no move for goes to the same folder without it, under its own
-- name. The mark is named and never guessed, because an album can
-- rightly end in square brackets.
--
-- THE NAS'S OWN FOLDERS. A Synology puts a folder called @eaDir, its
-- indexer's notes, in every folder it has looked at, and that kept
-- 1,516 emptied folders from being removed on that first run. A folder
-- that holds nothing but an @eaDir after its files have left is
-- removed with it. The NAS makes it again wherever it wants one.
--
-- Saved playlists name files by their paths under the library, so a
-- moved file's line in a playlist is rewritten (`playlists`). Each
-- playlist is first copied to a name ending ".before-tidy", once, and
-- written by way of a temporary file.
module Nixtune.Catalog.Tidy
  ( Move (..)
  , plan
  , apply
  , undo
  , readLog
  , logRoots
  , under
  , playlists
  ) where

import Control.Monad (forM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Map.Strict qualified as M
import Data.Maybe (isJust)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Nixtune.Catalog.Name (Tagged, belongs, marked)
import Nixtune.Catalog.Shelve (cacheLines, folderOf, nameOf, tryIO, (</>))
import Nixtune.Catalog.Walk (isAudio)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeDirectory, removeFile, removePathForcibly, renameFile)
import System.IO (Handle, hFlush)

-- | One file, from where it is to where it belongs. In a plan the
-- paths are under the library's root; when applied they are whole.
data Move = Move
  { mFrom :: !Text
  , mTo :: !Text
  }
  deriving stock (Eq, Ord, Show)

-- | What to move, and what is left alone and why, from every file the
-- catalog has with its tags. With `everything` false only the files
-- whose folder differs from their tags' by a mark in square brackets
-- are moved; with it true, every file that is not where its tags put
-- it.
plan :: Bool -> Maybe Text -> [(Text, Tagged)] -> ([Move], [(Text, String)])
plan everything strip files = (sort [ Move rel to | (rel, to) <- wanted, fine to ], refused)
  where
    byTags = [ (rel, to) | (rel, t) <- files, Just (to, bare) <- [ belongs t rel ], everything || isJust (marked rel bare) ]
    -- The files the tags have no move for, in a folder that ends
    -- with the mark to take off.
    byName =
      [ (rel, T.intercalate "/" (init dirs <> [ plainer, file ]))
      | Just mark <- [ strip ]
      , (rel, _) <- files
      , not (S.member rel (S.fromList (map fst byTags)))
      , let pieces = T.splitOn "/" rel
      , length pieces >= 2
      , let dirs = init pieces
            file = last pieces
      , Just plainer <- [ T.stripSuffix (" [" <> mark <> "]") (last dirs) ]
      , not (T.null plainer)
      ]
    wanted = byTags <> byName
    there = S.fromList (map fst files)
    wantedBy = M.fromListWith (+) [ (to, 1 :: Int) | (_, to) <- wanted ]
    fine to = not (S.member to there) && M.lookup to wantedBy == Just 1
    refused =
      sort
        [ (rel, why)
        | (rel, to) <- wanted
        , not (fine to)
        , let why =
                if S.member to there
                  then "a file is already at " <> T.unpack to
                  else show (M.findWithDefault 0 to wantedBy) <> " files would be named " <> T.unpack to
        ]

text :: FilePath -> Text
text = T.pack

-- | Make the moves, each written to the log before it is made, and
-- then see to what goes with the files. The answer is how many files
-- were moved and which were not, with why.
apply :: Maybe Handle -> [Move] -> IO (Int, [(Move, String)])
apply = applying True

-- | `apply`, with or without taking along what else is in a folder.
-- An undo does not: everything a run took along is in its log as a
-- move of its own.
applying :: Bool -> Maybe Handle -> [Move] -> IO (Int, [(Move, String)])
applying follow logTo moves = do
  done <- newIORef []
  failed <- newIORef []
  forM_ moves $ \m -> do
    r <- one logTo m
    case r of
      Right () -> modifyIORef' done (m :)
      Left why -> modifyIORef' failed ((m, why) :)
  moved <- reverse <$> readIORef done
  -- By the folder each file left.
  let byFolder = M.fromListWith (<>) [ (folderOf (T.unpack (mFrom m)), [ m ]) | m <- moved ]
  forM_ (M.toList byFolder) $ \(folder, ms) -> do
    followers <- if follow then rest logTo folder ms else pure []
    checksums folder (ms <> followers)
    -- A folder left with nothing but the NAS's own notes goes with
    -- them.
    left <- either (const [ "?" ]) id <$> tryIO (listDirectory folder)
    when (left == [ "@eaDir" ]) (void (tryIO (removePathForcibly (folder </> "@eaDir"))))
    void (tryIO (removeDirectory folder))
  (,) (length moved) . reverse <$> readIORef failed

-- | One rename, with its checks.
one :: Maybe Handle -> Move -> IO (Either String ())
one logTo m = do
  let from = T.unpack (mFrom m)
      to = T.unpack (mTo m)
  is <- doesFileExist from
  taken <- doesPathExist to
  if not is
    then pure (Left (if taken then "it is already at its new place" else "it is not there"))
    else
      if taken
        then pure (Left ("something is already at " <> to))
        else do
          made <- tryIO (createDirectoryIfMissing True (folderOf to))
          case made of
            Left e -> pure (Left ("its new folder could not be made: " <> e))
            Right () -> do
              forM_ logTo $ \h -> BS.hPut h (encodeUtf8 (mFrom m <> "\t" <> mTo m <> "\n")) >> hFlush h
              either (Left . ("it could not be renamed: " <>)) Right <$> tryIO (renameFile from to)

-- | When a folder has no audio file left and all of them went to one
-- folder, move whatever else is in it there too, where nothing of that
-- name is. The folder's `.checksums` is not one of them.
rest :: Maybe Handle -> FilePath -> [Move] -> IO [Move]
rest logTo folder ms = case S.toList (S.fromList (map (folderOf . T.unpack . mTo) ms)) of
  [ target ] -> do
    names <- either (const []) id <$> tryIO (listDirectory folder)
    if any (isAudio . encodeUtf8 . text) names
      then pure []
      else fmap concat $ forM (sort (filter (/= ".checksums") names)) $ \name -> do
        let m = Move (text (folder </> name)) (text (target </> name))
        isDir <- doesDirectoryExist (folder </> name)
        if isDir
          then pure []
          else either (const []) (const [ m ]) <$> one logTo m
  _ -> pure []

-- | Take the moved files' lines out of the folder's `.checksums` and
-- put them in their new folders', under their new names. A file with
-- no line there gets none: nothing is known of its checksum but what
-- its own name says.
checksums :: FilePath -> [Move] -> IO ()
checksums folder ms = do
  let file = folder </> ".checksums"
      gone = M.fromList [ (text (nameOf (T.unpack (mFrom m))), m) | m <- ms ]
  has <- doesFileExist file
  when has $ do
    ls <- either (const []) (cacheLines . decodeUtf8With lenientDecode) <$> tryIO (BS.readFile file)
    let (going, staying) = foldr (\l@(_, name) (g, s) -> if M.member name gone then (l : g, s) else (g, l : s)) ([], []) ls
        line (crc, name) = crc <> "  " <> name <> "\n"
        byTarget = M.fromListWith (flip (<>)) [ (folderOf to, [ (crc, text (nameOf to)) ]) | (crc, name) <- going, Just m <- [ M.lookup name gone ], let to = T.unpack (mTo m) ]
    unless (null going) $ do
      forM_ (M.toList byTarget) $ \(target, new) -> do
        let targetFile = target </> ".checksums"
        old <- either (const []) (cacheLines . decodeUtf8With lenientDecode) <$> tryIO (BS.readFile targetFile)
        let fresh = filter (`notElem` old) new
        unless (null fresh) (void (tryIO (BS.appendFile targetFile (encodeUtf8 (T.concat (map line fresh))))))
      if null staying
        then void (tryIO (removeFile file))
        else void (tryIO (BS.writeFile (file <> ".tmp") (encodeUtf8 (T.concat (map line staying))) >> renameFile (file <> ".tmp") file))

-- | The moves a log holds, in the order they were made.
readLog :: FilePath -> IO (Either String [Move])
readLog path = do
  r <- tryIO (BS.readFile path)
  pure $ case r of
    Left e -> Left e
    Right bytes -> Right [ Move from to | l <- T.lines (decodeUtf8With lenientDecode bytes), (from, rest') <- [ T.breakOn "\t" l ], Just to <- [ T.stripPrefix "\t" rest' ], not (T.null from), not (T.null to) ]

-- | The library roots a log names. `tidy` writes a line "root=" and
-- the root before the moves of each run, which is how an undo knows
-- what part of a logged path a playlist does not have.
logRoots :: FilePath -> IO [Text]
logRoots path = do
  r <- tryIO (BS.readFile path)
  pure [ root | Right bytes <- [ r ], l <- T.lines (decodeUtf8With lenientDecode bytes), Just root <- [ T.stripPrefix "root=" l ], not (T.isInfixOf "\t" l) ]

-- | A move of whole paths as one of paths under a root, when both of
-- its paths are under one of the roots given.
under :: [Text] -> Move -> Maybe Move
under roots m = case [ Move from to | root <- roots, Just from <- [ T.stripPrefix (root <> "/") (mFrom m) ], Just to <- [ T.stripPrefix (root <> "/") (mTo m) ] ] of
  one' : _ -> Just one'
  [] -> Nothing

-- | Put back every file a log moved: each that is at its new path and
-- not at its old one, the last moved first. A file that was moved
-- again since, or put back already, is passed over.
undo :: [Move] -> IO (Int, [(Move, String)])
undo moves = do
  back <- fmap concat $ forM (reverse moves) $ \m -> do
    new <- doesFileExist (T.unpack (mTo m))
    old <- doesPathExist (T.unpack (mFrom m))
    pure [ Move (mTo m) (mFrom m) | new && not old ]
  applying False Nothing back

-- | Rewrite the saved playlists in a directory for a set of moves,
-- given as paths under the library's root. The answer is each playlist
-- with a line to change and how many. With `really` false nothing is
-- written.
playlists :: Bool -> FilePath -> [Move] -> IO [(FilePath, Int)]
playlists really dir moves = do
  names <- either (const []) id <$> tryIO (listDirectory dir)
  let to = M.fromList [ (mFrom m, mTo m) | m <- moves ]
  fmap concat $ forM (sort [ n | n <- names, ".m3u" `T.isSuffixOf` text n || ".m3u8" `T.isSuffixOf` text n ]) $ \name -> do
    let file = dir </> name
    r <- tryIO (BS.readFile file)
    case r of
      Left _ -> pure []
      Right bytes -> do
        -- A line is matched whole, with a line end of either kind
        -- kept as it was.
        let ls = T.splitOn "\n" (decodeUtf8With lenientDecode bytes)
            swap l = case T.stripSuffix "\r" l of
              Just body -> maybe l (<> "\r") (M.lookup body to)
              Nothing -> M.findWithDefault l l to
            new = map swap ls
            changed = length (filter id (zipWith (/=) ls new))
        if changed == 0
          then pure []
          else do
            when really $ do
              kept <- doesPathExist (file <> ".before-tidy")
              unless kept (copyFile file (file <> ".before-tidy"))
              BS.writeFile (file <> ".tmp") (encodeUtf8 (T.intercalate "\n" new))
              renameFile (file <> ".tmp") file
            pure [ (name, changed) ]
