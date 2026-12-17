-- | What the catalog says about itself to the rest of the machine: one
-- small file of numbers, in the text format Prometheus reads.
--
-- WHY A FILE. The database admits only the catalog's own account over
-- the local socket, so nothing else on the machine can ask it how far
-- the catalog has got. A file anyone may read answers that for all of
-- them at once: the node exporter's textfile collector picks it up and
-- the numbers are in Prometheus with no new port, and a status bar
-- reads the same file to colour a glyph.
--
-- The file is written whole to a name beside it and renamed into place,
-- so a reader never sees half of one. The textfile collector reads
-- only names ending in .prom, which the name beside it does not.
--
-- Nothing here reads the database or the clock. Catalog gathers the
-- numbers and this module turns them into text.
module Nixtune.Catalog.Report
  ( Report (..)
  , stages
  , sounds
  , wants
  , render
  , write
  ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Nixtune.Catalog.Verdict (verdicts)
import System.Directory (renameFile)

-- | The numbers.
--
--   files     how many files are at each stage (Schema's stage names);
--             a stage with none may be left out
--   sound     how many recordings are at each state of analysis
--             (`sounds`), likewise; all 0 where nothing is analysed
--   wanted    how many wanted tracks are in each state, likewise
--   checked   how many files have each verdict (Verdict), likewise;
--             all 0 where nothing is verified
--   pace      the percent of the machine the catalog may use now; 0
--             while it rests (outside its hours, or the machine is in
--             use and its steady share is 0)
--   lastPass  when a whole pass last finished (walk, probe and fetch
--             with nothing left to read), in seconds since 1970;
--             Nothing when none ever has
--   written   when this report was made, in seconds since 1970. A
--             reader that finds it old knows the catalog has stopped.
data Report = Report
  { files :: ![(ByteString, Int)]
  , sound :: ![(ByteString, Int)]
  , wanted :: ![(ByteString, Int)]
  , checked :: ![(ByteString, Int)]
  , pace :: !Int
  , lastPass :: !(Maybe Integer)
  , written :: !Integer
  }
  deriving stock (Eq, Show)

-- | Every stage a file can be at, in the order they are reported.
stages :: [ByteString]
stages = [ "found", "probed", "failed", "gone" ]

-- | Every state of analysis a recording can be in: waiting to be
-- analysed, analysed, and failed (the reason is in the database).
sounds :: [ByteString]
sounds = [ "waiting", "analysed", "outdated", "failed" ]

-- | Every state a wanted track can be in.
wants :: [ByteString]
wants = [ "wanted", "asked", "arrived", "failed" ]

-- | The report as Prometheus text. Every stage and every state is
-- always there, with 0 for one that has no rows, so a series does not
-- vanish from a graph when its count reaches nothing.
render :: Report -> ByteString
render r =
  B.unlines $
    [ "# HELP nixtune_catalog_files Audio files in the catalog, by the stage each is at."
    , "# TYPE nixtune_catalog_files gauge"
    ]
      <> [ "nixtune_catalog_files{stage=\"" <> s <> "\"} " <> count s (files r) | s <- stages ]
      <> [ "# HELP nixtune_catalog_sound Recordings, by how far their analysis has got. outdated: analysed before the analysis measured what it now does, in use, and waiting to be analysed again."
         , "# TYPE nixtune_catalog_sound gauge"
         ]
      <> [ "nixtune_catalog_sound{state=\"" <> s <> "\"} " <> count s (sound r) | s <- sounds ]
      <> [ "# HELP nixtune_catalog_wanted Wanted tracks, by how far the fetch command has got with each."
         , "# TYPE nixtune_catalog_wanted gauge"
         ]
      <> [ "nixtune_catalog_wanted{state=\"" <> s <> "\"} " <> count s (wanted r) | s <- wants ]
      <> [ "# HELP nixtune_catalog_verdict Files, by whether each is believably the recording its tags say. suspect: a witness disagrees, and a person should look."
         , "# TYPE nixtune_catalog_verdict gauge"
         ]
      <> [ "nixtune_catalog_verdict{verdict=\"" <> s <> "\"} " <> count s (checked r) | s <- verdicts ]
      <> [ "# HELP nixtune_catalog_pace_percent The share of the machine the catalog may use now. 0 while it rests."
         , "# TYPE nixtune_catalog_pace_percent gauge"
         , "nixtune_catalog_pace_percent " <> number (toInteger (pace r))
         , "# HELP nixtune_catalog_last_pass_timestamp_seconds When a whole pass over the library last finished. 0 when none has."
         , "# TYPE nixtune_catalog_last_pass_timestamp_seconds gauge"
         , "nixtune_catalog_last_pass_timestamp_seconds " <> number (maybe 0 id (lastPass r))
         , "# HELP nixtune_catalog_written_timestamp_seconds When the catalog last wrote this file."
         , "# TYPE nixtune_catalog_written_timestamp_seconds gauge"
         , "nixtune_catalog_written_timestamp_seconds " <> number (written r)
         ]
  where
    count name pairs = number (toInteger (maybe 0 (max 0) (lookup name pairs)))
    number = B.pack . show

-- | Put the report where it is read. A failure to write it is not a
-- reason to stop cataloguing, so it is given back as a line for the
-- journal and nothing is thrown.
write :: FilePath -> Report -> IO (Maybe String)
write path r = do
  let beside = path <> ".tmp"
  done <- try (B.writeFile beside (render r) >> renameFile beside path)
  pure $ case done of
    Left (e :: IOException) -> Just ("status: could not write " <> path <> ": " <> show e)
    Right () -> Nothing