-- | The card's own volume control, through amixer.
--
-- MPD cannot write the DAC2 HD's control: every write MPD makes lands on
-- the TLV mute and stays there (nixtune.allium decision 14), while amixer
-- writes it correctly. So the deck uses amixer for the two things it
-- needs from the control:
--
-- * Streaming: set it to 0 dB each time the deck opens the card (an
--   AirPlay session moves it in between). The level is applied to the
--   samples, smoothly, and the control stays where it is.
-- * Leveling (no deck in the sample path): write the level, in decibels,
--   through one long-running @amixer -s@ reading commands on its standard
--   input, so a moving level is one write per step and not one process.
module Nixtune.Deck.Card
  ( Control (..)
  , pinControl
  , Writer
  , newWriter
  , writeDb
  ) where

import Control.Exception (SomeException, try)
import Data.IORef
import System.Exit (ExitCode (..))
import System.IO (BufferMode (..), Handle, hClose, hPutStrLn, hSetBuffering)
import System.Process
import Text.Printf (printf)

-- | amixer, the card's ALSA id, and the control's name.
data Control = Control
  { -- | amixer.
    ctlAmixer :: FilePath
  , -- | The card's ALSA id.
    ctlCard :: String
  , -- | The control's name.
    ctlName :: String
  }

device :: Control -> String
device c = "hw:CARD=" <> ctlCard c

-- | Put the control at 0 dB. Left with amixer's complaint if it failed.
pinControl :: Control -> IO (Either String ())
pinControl c = do
  r <- try (readProcessWithExitCode (ctlAmixer c) ["-q", "-D", device c, "sset", ctlName c, "0dB"] "")
  pure $ case r of
    Left (e :: SomeException) -> Left (show e)
    Right (ExitSuccess, _, _) -> Right ()
    Right (ExitFailure _, _, err) -> Left err

-- | A running @amixer -s@, started again if it dies.
data Writer = Writer Control (IORef (Maybe Handle))

-- | A writer for a control; amixer starts with the first write.
newWriter :: Control -> IO Writer
newWriter c = Writer c <$> newIORef Nothing

-- | Write the level in decibels; at or under the bottom of the range,
-- the control's lowest step, which on a card whose lowest step is a mute
-- is silence.
writeDb :: Writer -> Bool -> Double -> IO ()
writeDb w@(Writer c ref) mute db = do
  let value = if mute then "0%" else printf "%.1fdB" db :: String
  r <- try $ do
    h <- readIORef ref >>= maybe (start w) pure
    hPutStrLn h ("sset '" <> ctlName c <> "' " <> value)
  case r of
    Right () -> pure ()
    Left (_ :: SomeException) -> do
      old <- readIORef ref
      mapM_ (\h -> try (hClose h) :: IO (Either SomeException ())) old
      writeIORef ref Nothing

start :: Writer -> IO Handle
start (Writer c ref) = do
  (Just h, _, _, _) <- createProcess (proc (ctlAmixer c) ["-q", "-D", device c, "-s"]) {std_in = CreatePipe}
  hSetBuffering h LineBuffering
  writeIORef ref (Just h)
  pure h