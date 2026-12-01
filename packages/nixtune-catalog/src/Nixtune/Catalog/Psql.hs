-- | The database, through one long-lived `psql` child.
--
-- WHY psql AND NOT A CLIENT LIBRARY. The catalog's database work is
-- batches: a few hundred rows copied in, one statement that merges
-- them, a few hundred paths copied out. psql does exactly that over a
-- pipe, it is in every PostgreSQL package, and the program then
-- depends on nothing outside GHC's own libraries, like nixtune-deck.
-- Everything that touches the database is in this module, so replacing
-- the child with a client library changes this file and no other.
--
-- NO VALUE IS EVER WRITTEN INTO A STATEMENT. Rows go in through COPY,
-- in COPY's text format (`copyLine`), and come out the same way
-- (`uncopyLine`). The statements themselves are constants plus numbers
-- this program made. A file called `'; drop table files; --.flac` is a
-- row like any other.
--
-- psql runs with ON_ERROR_STOP, so a statement the server refuses ends
-- the child. That is read here as the end of its output before the
-- marker, and thrown; systemd starts the catalog again and the work is
-- picked up from the tables, where every stage keeps its place.
module Nixtune.Catalog.Psql
  ( Db
  , open
  , close
  , exec
  , copyIn
  , rows
  , copyLine
  , uncopyLine
  ) where

import Control.Exception (throwIO)
import Control.Monad (forM_, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import System.IO (BufferMode (..), Handle, hClose, hFlush, hIsEOF, hSetBinaryMode, hSetBuffering)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, proc, terminateProcess, waitForProcess)

data Db = Db
  { dbIn :: !Handle
  , dbOut :: !Handle
  , dbProc :: !ProcessHandle
  , dbCount :: !(IORef Int)
  }

-- | Start psql against a connection string or URI. Its complaints go
-- to this program's own standard error, which is the journal.
open :: FilePath -> String -> IO Db
open psql target = do
  (Just i, Just o, _, ph) <-
    createProcess
      (proc psql [ "-X", "-q", "-A", "-t", "-v", "ON_ERROR_STOP=1", "-d", target ])
        { std_in = CreatePipe
        , std_out = CreatePipe
        }
  hSetBinaryMode i True
  hSetBinaryMode o True
  hSetBuffering i (BlockBuffering Nothing)
  db <- Db i o ph <$> newIORef 0
  exec db "set client_encoding to 'UTF8'"
  -- "already exists, skipping" for every table on every start is not
  -- worth a line in the journal each.
  exec db "set client_min_messages to warning"
  pure db

close :: Db -> IO ()
close db = do
  hClose (dbIn db)
  terminateProcess (dbProc db)
  void (waitForProcess (dbProc db))

-- | A line psql prints when asked, which no row can be: it starts with
-- a byte COPY never writes unescaped.
marker :: Db -> IO ByteString
marker db = do
  n <- atomicModifyIORef' (dbCount db) (\c -> (c + 1, c + 1))
  pure ("\SOHnixtune-catalog " <> B.pack (show n))

-- | Send text and read what psql prints up to the marker.
talk :: Db -> [ByteString] -> IO [ByteString]
talk db ls = do
  m <- marker db
  forM_ ls (\l -> B.hPut (dbIn db) l >> B.hPut (dbIn db) "\n")
  B.hPut (dbIn db) ("\\echo " <> m <> "\n")
  hFlush (dbIn db)
  let go acc = do
        ended <- hIsEOF (dbOut db)
        if ended
          then throwIO (userError "the database refused a statement or went away; psql said why above")
          else do
            l <- B.hGetLine (dbOut db)
            if l == m then pure (reverse acc) else go (l : acc)
  go []

-- | Run statements that return nothing worth reading.
exec :: Db -> ByteString -> IO ()
exec db sql = void (talk db [ sql <> ";" ])

-- | Copy rows into a table. `into` is the table and its columns, as
-- "seen (path, size)".
copyIn :: Db -> ByteString -> [[Maybe ByteString]] -> IO ()
copyIn _ _ [] = pure ()
copyIn db into rs = void (talk db ([ "copy " <> into <> " from stdin;" ] <> map copyLine rs <> [ "\\." ]))

-- | The rows of a query, which is given without its semicolon.
rows :: Db -> ByteString -> IO [[Maybe ByteString]]
rows db query = map uncopyLine <$> talk db [ "copy (" <> query <> ") to stdout;" ]

-- | One row in COPY's text format: fields between tabs, an absent
-- value as \N, and backslash, tab, newline and carriage return
-- escaped.
copyLine :: [Maybe ByteString] -> ByteString
copyLine = B.intercalate "\t" . map field
  where
    field Nothing = "\\N"
    field (Just v) = B.concatMap escape v
    escape '\\' = "\\\\"
    escape '\t' = "\\t"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape c = B.singleton c

-- | The reverse, for what `copy ... to stdout` prints.
uncopyLine :: ByteString -> [Maybe ByteString]
uncopyLine line
  -- A row of one empty text value is an empty line, which `split`
  -- would read as no fields at all.
  | B.null line = [ Just "" ]
  | otherwise = map field (B.split '\t' line)
  where
    field "\\N" = Nothing
    field v = Just (B.pack (go (B.unpack v)))
    go ('\\' : c : r) = case c of
      't' -> '\t' : go r
      'n' -> '\n' : go r
      'r' -> '\r' : go r
      'b' -> '\b' : go r
      'f' -> '\f' : go r
      'v' -> '\v' : go r
      _ -> c : go r
    go (c : r) = c : go r
    go [] = []
