-- | Finding the library's files. This module lists directories and
-- reads sizes and times. Nothing in the package opens a file that is
-- in the library for writing; the one stage that adds files to the
-- library, and only adds, is Shelve, which is off until it is given
-- its directories.
--
-- File names are bytes here, as they are on disk. A name that is not
-- UTF-8 cannot be a row in the database, so it is counted and left out,
-- and the count is reported (Catalog).
module Nixtune.Catalog.Walk
  ( Found (..)
  , walk
  , isAudio
  , nameCrc
  , relativeTo
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isHexDigit, toLower)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text.Encoding (decodeUtf8')
import System.Posix.Directory.ByteString (closeDirStream, openDirStream, readDirStream)
import System.Posix.Files.ByteString (fileSize, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTime)

-- | One audio file as the walk saw it.
data Found = Found
  { fPath :: !ByteString
  , fSize :: !Integer
  , fMtime :: !Integer
  -- ^ seconds since 1970
  }
  deriving stock (Eq, Show)

-- | The kinds of file the catalog takes, by the end of the name.
isAudio :: ByteString -> Bool
isAudio name = case B.elemIndexEnd '.' name of
  Just i -> B.map toLower (B.drop (i + 1) name) `elem` kinds
  Nothing -> False
  where
    kinds = [ "flac", "mp3", "m4a", "ogg", "oga", "opus", "wav", "aiff", "aif", "wv", "ape", "dsf", "dff", "mka", "aac", "alac", "tta", "mpc" ]

-- | The checksum the renaming scripts write into a file's name: the
-- last "~" followed by eight hex digits before the extension, in lower
-- case. music-dedupe names a file "name ~27e08fb0_~a50dcafb.mp3", where
-- the last one is the checksum of the file it copied.
nameCrc :: ByteString -> Maybe ByteString
nameCrc name = go (B.length stem - 9)
  where
    stem = maybe name (`B.take` name) (B.elemIndexEnd '.' name)
    go i
      | i < 0 = Nothing
      | B.index stem i == '~'
      , let hex = B.take 8 (B.drop (i + 1) stem)
      , B.length hex == 8
      , B.all isHexDigit hex
      , i + 9 == B.length stem || not (isHexDigit (B.index stem (i + 9))) =
          Just (B.map toLower hex)
      | otherwise = go (i - 1)

-- | A path below a root, without the root.
relativeTo :: ByteString -> ByteString -> ByteString
relativeTo root path = case B.stripPrefix (stripSlash root <> "/") path of
  Just rest -> rest
  Nothing -> path

stripSlash :: ByteString -> ByteString
stripSlash p = if B.length p > 1 && B.last p == '/' then stripSlash (B.init p) else p

-- | Walk one root. `visit` is given each directory's audio files as it
-- is read, and `pause` is called between directories, which is where
-- the walk is paced. The answer is how many directories could not be
-- read and how many names were not UTF-8.
--
-- A symbolic link to a file is followed. A symbolic link to a
-- directory is not, so a loop of links cannot make the walk endless.
walk :: ByteString -> IO () -> ([Found] -> IO ()) -> IO (Int, Int)
walk root pause visit = do
  unreadable <- newIORef (0 :: Int)
  misnamed <- newIORef (0 :: Int)
  todo <- newIORef [ stripSlash root ]
  let loop = do
        dirs <- readIORef todo
        case dirs of
          [] -> pure ()
          (dir : rest) -> do
            writeIORef todo rest
            listing <- try (entries dir)
            case listing of
              Left (_ :: IOException) -> modifyIORef' unreadable (+ 1)
              Right names -> do
                found <- newIORef []
                forM_ names $ \name -> do
                  let path = dir <> "/" <> name
                  link <- try (getSymbolicLinkStatus path)
                  case link of
                    Left (_ :: IOException) -> pure ()
                    Right st
                      | isDirectory st -> modifyIORef' todo (path :)
                      | (isRegularFile st || isSymbolicLink st) && isAudio name ->
                          case decodeUtf8' path of
                            Left _ -> modifyIORef' misnamed (+ 1)
                            Right _ -> do
                              target <- try (getFileStatus path)
                              case target of
                                Left (_ :: IOException) -> pure ()
                                Right t
                                  | isRegularFile t ->
                                      modifyIORef' found (Found path (fromIntegral (fileSize t)) (floor (toRational (modificationTime t))) :)
                                  | otherwise -> pure ()
                      | otherwise -> pure ()
                files <- readIORef found
                unless (null files) (visit files)
            pause
            loop
  loop
  (,) <$> readIORef unreadable <*> readIORef misnamed
  where
    entries dir = bracket (openDirStream dir) closeDirStream $ \stream ->
      let go acc = do
            name <- readDirStream stream
            if B.null name
              then pure acc
              else go (if B.isPrefixOf "." name then acc else name : acc)
       in go []
