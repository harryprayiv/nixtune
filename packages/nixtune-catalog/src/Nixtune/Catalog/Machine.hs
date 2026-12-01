-- | What the catalog is running on: how many processors, how much
-- memory, what kind of filesystem the library is on, and how busy the
-- processors are. Read from /proc and /sys, so Linux only, which is
-- what NixOS is.
--
-- The readings become a Plan: how many files may be read at once and
-- how many are written to the database in one go. A library on a
-- network mount is read by at most two workers however many processors
-- there are, because the link and the NAS are the limit there, and
-- more readers only make each other and the music player wait.
module Nixtune.Catalog.Machine
  ( Plan (..)
  , RootKind (..)
  , survey
  , sample
  , ownSeconds
  , describe
  , mountOf
  , isNetwork
  , cpuLine
  , ownFromStat
  ) where

import Control.Exception (IOException, try)
import Data.List (isPrefixOf, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import GHC.Conc (getNumProcessors)
import Nixtune.Catalog.Pace (Sample (..))
import System.IO (IOMode (ReadMode), hGetContents', withFile)

-- | One library root and the filesystem it is on.
data RootKind = RootKind
  { rkRoot :: !FilePath
  , rkType :: !String
  , rkNetwork :: !Bool
  }
  deriving stock (Eq, Show)

data Plan = Plan
  { pCores :: !Int
  , pMemoryMb :: !Int
  , pRoots :: ![RootKind]
  , pReaders :: !Int
  -- ^ the most files read at once
  , pBatch :: !Int
  -- ^ files written to the database in one transaction
  }
  deriving stock (Eq, Show)

readText :: FilePath -> IO (Maybe String)
readText p = either (\(_ :: IOException) -> Nothing) Just <$> try (withFile p ReadMode hGetContents')

-- | The mount a path is on, from the text of /proc/mounts: the longest
-- mount point that is the path or a directory above it.
mountOf :: String -> FilePath -> Maybe (FilePath, String)
mountOf mounts path = listToMaybe (sortOn (Down . length . fst) (filter (covers . fst) entries))
  where
    entries = mapMaybe (entry . words) (lines mounts)
    entry (_ : point : kind : _) = Just (unescape point, kind)
    entry _ = Nothing
    covers point = point == "/" || point == path || (point <> "/") `isPrefixOf` path
    -- /proc/mounts writes a space in a mount point as \040.
    unescape ('\\' : '0' : '4' : '0' : rest) = ' ' : unescape rest
    unescape (c : rest) = c : unescape rest
    unescape [] = []

isNetwork :: String -> Bool
isNetwork kind = kind `elem` [ "nfs", "nfs4", "cifs", "smb3", "smbfs", "9p", "ceph", "glusterfs", "afs" ] || "fuse.sshfs" == kind

-- | Look at the machine and the library's roots.
survey :: [FilePath] -> IO Plan
survey roots = do
  cores <- getNumProcessors
  meminfo <- readText "/proc/meminfo"
  mounts <- maybe "" id <$> readText "/proc/mounts"
  let memory = case [ read kb `div` 1024 | ("MemTotal:" : kb : _) <- maybe [] (map words . lines) meminfo, all (`elem` ['0' .. '9']) kb ] of
        (m : _) -> m
        [] -> 1024
      kinds = [ RootKind r kind (isNetwork kind) | r <- roots, let kind = maybe "unknown" snd (mountOf mounts r) ]
      network = any rkNetwork kinds
  pure
    Plan
      { pCores = cores
      , pMemoryMb = memory
      , pRoots = kinds
      , pReaders = if network then min 2 cores else cores
      , pBatch = if memory < 1500 then 100 else 400
      }

describe :: Plan -> [String]
describe p =
  [ "machine: " <> show (pCores p) <> " processors, " <> show (pMemoryMb p) <> " MB of memory"
  ]
    <> [ "root " <> rkRoot r <> ": " <> rkType r <> (if rkNetwork r then " (a network mount)" else "") | r <- pRoots p ]
    <> [ "plan: at most " <> show (pReaders p) <> " files read at once, " <> show (pBatch p) <> " files to a database write" ]

-- | The first line of /proc/stat as seconds on all processors together:
-- all time, and idle time (idle and waiting on a disk).
cpuLine :: String -> Maybe (Double, Double)
cpuLine text = case words <$> listToMaybe (lines text) of
  Just ("cpu" : fields)
    | length fields >= 5, all (all (`elem` ['0' .. '9'])) fields ->
        let ns = map read fields :: [Integer]
            idle = ns !! 3 + ns !! 4
         in Just (fromIntegral (sum (take 8 ns)) / 100, fromIntegral idle / 100)
  _ -> Nothing

-- | This process's own time and that of the children it has waited
-- for, in seconds, from the text of /proc/self/stat. The fields are
-- counted from after the name, which is in brackets and may hold
-- spaces.
ownFromStat :: String -> Maybe Double
ownFromStat text = case words afterName of
  fields
    | length fields >= 15
    , let picked = [ fields !! 11, fields !! 12, fields !! 13, fields !! 14 ]
    , all (all (`elem` ['0' .. '9'])) picked ->
        Just (fromIntegral (sum (map read picked :: [Integer])) / 100)
  _ -> Nothing
  where
    -- Everything after the LAST closing bracket, so a name with a
    -- bracket or a space in it does not shift the fields.
    afterName = reverse (takeWhile (/= ')') (reverse text))

-- | The catalog's own use of the processors, in seconds. From its
-- control group when systemd gave it one, which counts children that
-- are still running; from /proc/self/stat otherwise, which counts a
-- child only once it has ended.
ownSeconds :: IO Double
ownSeconds = do
  group <- readText "/proc/self/cgroup"
  let path = case [ drop 3 l | l <- maybe [] lines group, "0::" `isPrefixOf` l ] of
        (p : _) | p /= "/" -> Just ("/sys/fs/cgroup" <> p <> "/cpu.stat")
        _ -> Nothing
  fromGroup <- maybe (pure Nothing) readText path
  case [ read v / 1e6 | ("usage_usec" : v : _) <- maybe [] (map words . lines) fromGroup, all (`elem` ['0' .. '9']) v ] of
    (s : _) -> pure s
    [] -> maybe 0 id . (>>= ownFromStat) <$> readText "/proc/self/stat"

-- | One sample for Pace, at the wall-clock second given.
sample :: Double -> IO (Maybe Sample)
sample now = do
  stat <- readText "/proc/stat"
  own <- ownSeconds
  pure $ case stat >>= cpuLine of
    Just (total, idle) -> Just (Sample now total idle own)
    Nothing -> Nothing
