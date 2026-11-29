-- | The settings and the level, kept across restarts in one line of one
-- file: "kissaten fade order pivot target", written whole and moved into
-- place, so a power cut leaves either the old line or the new one.
module Nixtune.Deck.Store
  ( load
  , save
  , parseStored
  , storedLine
  ) where

import Control.Exception (SomeException, try)
import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.Requests (Settings (..), defaultSettings, fadeLeast, fadeMost, readInt)
import System.Directory (renameFile)
import System.FilePath ((</>))

file :: FilePath -> FilePath
file dir = dir </> "settings"

-- | The stored settings and level, or the defaults and Nothing.
load :: FilePath -> IO (Settings, Maybe Int)
load dir = do
  r <- try (B.readFile (file dir))
  pure $ case r of
    Right text | Just (s, t) <- parseStored text -> (s, Just t)
    Right _ -> (defaultSettings, Nothing)
    Left (_ :: SomeException) -> (defaultSettings, Nothing)

save :: FilePath -> Settings -> Int -> IO (Either String ())
save dir s target = do
  r <- try $ do
    let fresh = file dir <> ".new"
    B.writeFile fresh (storedLine s target)
    renameFile fresh (file dir)
  pure (either (\(e :: SomeException) -> Left (show e)) Right r)

storedLine :: Settings -> Int -> B.ByteString
storedLine Settings {..} target =
  B.unwords (map (B.pack . show) [if kissaten then 1 else 0, fadeMs, order, pivot, target]) <> "\n"

parseStored :: B.ByteString -> Maybe (Settings, Int)
parseStored text = case mapM readInt (B.words text) of
  Just [k, fade, o, p, target]
    | k <= 1 && fade >= fadeLeast && fade <= fadeMost && o >= 1 && o <= 5 && p <= 100 && target <= 100 ->
        Just (Settings (k == 1) fade o p, target)
  _ -> Nothing
