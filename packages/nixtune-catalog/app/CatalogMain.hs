module Main (main) where

import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import Nixtune.Catalog.Api (answer)
import Nixtune.Catalog.Catalog (hear, names, relist, serve, shelved, status, tidy, untidy, want)
import Nixtune.Catalog.Machine (describe, survey)
import Nixtune.Catalog.Settings (Command (..), parse)
import Nixtune.Catalog.Verify (albumOf, albumsLike, check, copiesLike, keysLike, suspects)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  -- File names are UTF-8 whatever the unit's locale says. Without this
  -- a name outside ASCII could not be passed to ffprobe from a service
  -- started with LANG unset.
  setFileSystemEncoding utf8
  setLocaleEncoding utf8
  args <- getArgs
  case parse args of
    Left problem -> hPutStrLn stderr problem >> exitFailure
    Right (Run s) -> serve s
    Right (Plan rs) -> survey rs >>= mapM_ putStrLn . describe
    Right (Status s) -> status s
    Right (Want s w) -> want s w
    Right (Api s) -> answer s
    Right (Sound s file) -> hear s file
    Right (Check s file) -> check s file
    Right (AlbumOf s file) -> albumOf s file
    Right (Suspects s) -> suspects s
    Right (Albums s word) -> albumsLike s word
    Right (Copies s word) -> copiesLike s word
    Right (Keys s word) -> keysLike s word
    Right (Shelved s) -> shelved s
    Right (Names s) -> names s
    Right (Tidy s) -> tidy s
    Right (Untidy s) -> untidy s
    Right (Relist s) -> relist s