-- | The settings and the level, kept across restarts in one line of one
-- file: "kissaten fade glide target", written whole and moved into place,
-- so a power cut leaves either the old line or the new one.
--
-- A line from before the glides ("kissaten fade order pivot target") is
-- still read: its Kissaten mode, crossfade and level are kept, and the
-- glide is the default, since order and pivot shaped fades and no longer
-- mean anything.
module Nixtune.Deck.Store
  ( load
  , save
  , parseStored
  , storedLine
  ) where

import Control.Exception (SomeException, try)
import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.Level (defaultGlide, glideName, readGlide)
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

-- | Write the settings and the level, replacing what was there.
save :: FilePath -> Settings -> Int -> IO (Either String ())
save dir s target = do
  r <- try $ do
    let fresh = file dir <> ".new"
    B.writeFile fresh (storedLine s target)
    renameFile fresh (file dir)
  pure (either (\(e :: SomeException) -> Left (show e)) Right r)

-- | The line the settings and the level are kept as.
storedLine :: Settings -> Int -> B.ByteString
storedLine Settings {..} target =
  B.unwords [if kissaten then "1" else "0", B.pack (show fadeMs), glideName glide, B.pack (show target)] <> "\n"

-- | The settings and the level from a stored line, of either form.
parseStored :: B.ByteString -> Maybe (Settings, Int)
parseStored text = case B.words text of
  [k, fade, g, target]
    | Just k' <- readInt k
    , Just fade' <- readInt fade
    , Just g' <- readGlide g
    , Just t <- readInt target
    , ok k' fade' t ->
        Just (Settings (k' == 1) fade' g', t)
  [k, fade, o, p, target]
    | Just [k', fade', o', p', t] <- mapM readInt [k, fade, o, p, target]
    , ok k' fade' t
    , o' >= 1 && o' <= 5 && p' <= 100 ->
        Just (Settings (k' == 1) fade' defaultGlide, t)
  _ -> Nothing
  where
    ok k' fade' t = k' <= 1 && fade' >= fadeLeast && fade' <= fadeMost && t <= 100