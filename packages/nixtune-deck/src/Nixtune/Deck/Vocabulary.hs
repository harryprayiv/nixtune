-- | The words the engine and everything around it speak: who is asking,
-- how the deck is configured, what can happen to the engine and what
-- the engine asks for in return, and the fixed times it works to. The
-- engine's state and rules are in "Nixtune.Deck.Engine", which
-- re-exports all of this.
module Nixtune.Deck.Vocabulary
  ( -- * Identities
    ConnId (..)
  , ClientId (..)
  , JobId (..)
  , SrcId (..)
  , Origin (..)
  , Framing (..)

    -- * Configuration
  , Config (..)
  , Mode (..)
  , StreamFormat (..)
  , Sink (..)

    -- * Talking to the engine
  , Event (..)
  , Effect (..)
  , Work (..)
  , CutJob (..)
  , CutResult (..)
  , Grant (..)
  , Audible (..)
  , HeardSong (..)
  , PlanEntry (..)

    -- * Constants
  , tickMs
  , mpdPatience
  , holdPatience
  , levelEvery
  , settleMs
  , saveAfter
  , pollEvery
  , publishEvery
  , waiterPatience
  , marginMs
  , damperPlain
  , damperKissaten
  , maxDtMs
  , naturalEndSlack
  ) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.MpdText (Status)
import Nixtune.Deck.Requests (Request, Settings)

-- ---------------------------------------------------------------------
-- Identities
-- ---------------------------------------------------------------------

-- | A page's connection to the deck.
newtype ConnId = ConnId Int deriving stock (Eq, Ord, Show)

-- | A client of the MPD front door (Home Assistant, mpc, the page's MPD
-- bridge, upmpdcli).
newtype ClientId = ClientId Int deriving stock (Eq, Ord, Show)

newtype JobId = JobId Int deriving stock (Eq, Ord, Show)

newtype SrcId = SrcId Int deriving stock (Eq, Ord, Show)

-- | Who asked for a change.
data Origin = FromPage ConnId | FromClient ClientId
  deriving stock (Eq, Show)

-- | How a front door client framed its commands, which decides the shape
-- of the answer it expects: a single command, or a command list (with
-- list_OK after each command when True).
data Framing = Bare | Listed Bool
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------

-- | Where the level goes when the deck does not carry the samples.
data Sink = ToCard | ToMpd
  deriving stock (Eq, Show)

-- | The deck carries the samples: frames per second, bytes per frame of
-- MPD's stream, and frames of sound between the deck's write and the
-- room (the card's buffer).
data StreamFormat = StreamFormat
  { streamRate :: !Int
  , streamFrameBytes :: !Int
  , streamLatency :: !Int
  }
  deriving stock (Eq, Show)

data Mode = Streaming !StreamFormat | Leveling !Sink
  deriving stock (Eq, Show)

data Config = Config
  { cfgMode :: !Mode
  , -- | The fades outside Kissaten mode (transitions.fadeOutMs, fadeInMs).
    cfgFadeOut :: !Int
  , cfgFadeIn :: !Int
  , -- | MPD's crossfade outside Kissaten mode, or Nothing to leave it.
    cfgCrossfadeOff :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------

-- | How often the leveling spring is stepped while it moves.
tickMs :: Int
tickMs = 10

-- | How long MPD has to answer a cut.
mpdPatience :: Int
mpdPatience = 10000

-- | How long a hold lasts after the last line from the page that holds it.
holdPatience :: Int
holdPatience = 3000

-- | The least time between two reports of the level to the pages.
levelEvery :: Int
levelEvery = 100

-- | How long the leveling spring must have been still before a level MPD
-- reports is taken as somebody else's rather than the echo of the
-- deck's own writes.
settleMs :: Int
settleMs = 300

-- | How long after a change the settings are written to disk.
saveAfter :: Int
saveAfter = 1000

-- | How often MPD's position is read while it streams.
pollEvery :: Int
pollEvery = 2000

-- | The longest the published view of the room goes unrefreshed.
publishEvery :: Int
publishEvery = 1000

-- | The longest a front door client waits for a cut to settle.
waiterPatience :: Int
waiterPatience = 15000

-- | Lookahead beyond the fade out.
marginMs :: Int
marginMs = 200

-- | The dampers: 95% of a move in about 1.35 s, or 2.8 s in Kissaten mode.
damperPlain, damperKissaten :: Int
damperPlain = 1354
damperKissaten = 2800

-- | The longest wall-clock step the leveling spring takes.
maxDtMs :: Int
maxDtMs = 50

-- | How close to its end a track must be for a stream that stops to be
-- the end of the queue rather than an interruption.
naturalEndSlack :: Double
naturalEndSlack = 0.5

-- ---------------------------------------------------------------------
-- Talking to the engine
-- ---------------------------------------------------------------------

data Event
  = PageOpened ConnId
  | PageClosed ConnId
  | Asked Origin Request
  | Refused ConnId B.ByteString
  | -- | A front door client sent commands that change what is audible.
    ClientCut ClientId Framing [B.ByteString]
  | ClientGone ClientId
  | -- | The deck's idle connection to MPD came up or went down.
    Link Bool
  | -- | MPD's status after it reported a change, with its current song.
    Report Status (Maybe B.ByteString)
  | Finished JobId (Either B.ByteString CutResult)
  | Polled JobId (Either B.ByteString Status)
  | FeedOpened
  | FeedEnded
  | -- | The pipe was emptied after a cut.
    Drained
  | OutputClosed
  deriving stock (Eq, Show)

data CutJob = CutJob
  { cjLines :: [B.ByteString]
  , cjFraming :: Framing
  , -- | After the lines, if MPD is then paused, put it here.
    cjResume :: Maybe (Int, Double)
  }
  deriving stock (Eq, Show)

data CutResult = CutResult
  { crReply :: B.ByteString
  , crError :: Maybe B.ByteString
  , crStatus :: Maybe Status
  }
  deriving stock (Eq, Show)

data Work
  = DoCut CutJob
  | DoPoll
  | DoCrossfade Int
  | -- | Leveling without a control of the card's own: MPD's volume.
    DoVolume Int
  deriving stock (Eq, Show)

-- | How much of MPD's stream the reader may take: a number of bytes
-- more, or (while a cut is with MPD and what arrives is discarded) as
-- much as real time brings and no more, so MPD's output keeps moving
-- without racing ahead into sound that would only be thrown away.
data Grant = Bytes Int | Paced
  deriving stock (Eq, Show)

data Effect
  = Send ConnId B.ByteString
  | Broadcast B.ByteString
  | Answer ClientId B.ByteString
  | Run JobId Work
  | Save Settings Int
  | SetGrant Grant
  | Drain
  | Forget SrcId
  | OpenOutput
  | CloseOutput
  | -- | Leveling: the card's level in dB, or 'muteDb'.
    SetCard Double
  | Publish Audible
  | Journal B.ByteString
  deriving stock (Eq, Show)

-- | The song the room is hearing, as the front door reports it.
data HeardSong = HeardSong
  { hsId :: !Int
  , hsPos :: !(Maybe Int)
  , hsElapsed :: !Double
  , hsDuration :: !(Maybe Double)
  , hsSong :: !(Maybe B.ByteString)
  }
  deriving stock (Eq, Show)

-- | What the front door needs to answer for the room: MPD's own last
-- status, the song the room hears (streaming only) with its elapsed
-- time at 'auAt', the level asked for, and counters that move when the
-- heard song or the level changes, for clients waiting in idle.
data Audible = Audible
  { auStatus :: !(Maybe Status)
  , auHeard :: !(Maybe HeardSong)
  , auAt :: !Int
  , auTarget :: !Int
  , auStreaming :: !Bool
  , auPlayerVer :: !Int
  , auMixerVer :: !Int
  }
  deriving stock (Eq, Show)

-- | One source's part of a block: how many frames to take from its
-- buffer and the amplitude at the start and end of the block, the level
-- included.
data PlanEntry = PlanEntry
  { peSource :: !SrcId
  , peFrames :: !Int
  , peFrom :: !Double
  , peTo :: !Double
  }
  deriving stock (Eq, Show)
