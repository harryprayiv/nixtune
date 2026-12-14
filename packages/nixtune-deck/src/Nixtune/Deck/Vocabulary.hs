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
  , CardOwner (..)
  , Outlet (..)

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
  , yieldReply
  , shortestCrossfadeMs
  , naturalEndSlack
  , handoverMs
  , hushMs
  ) where

import Data.ByteString.Char8 qualified as B
import Nixtune.Deck.MpdText (Status)
import Nixtune.Deck.Requests (Request, Settings)

-- ---------------------------------------------------------------------
-- Identities
-- ---------------------------------------------------------------------

-- | A page's connection to the deck.
newtype ConnId = ConnId Int deriving stock (Eq, Ord, Show)

-- | A client of the Conductor, the deck's MPD port (Home Assistant, mpc,
-- the page's MPD bridge, upmpdcli).
newtype ClientId = ClientId Int deriving stock (Eq, Ord, Show)

-- | A piece of work handed to the MPD worker, named so its answer can be
-- matched to it.
newtype JobId = JobId Int deriving stock (Eq, Ord, Show)

-- | A source: one stretch of contiguous sound from MPD's stream.
newtype SrcId = SrcId Int deriving stock (Eq, Ord, Show)

-- | Who asked for a change.
data Origin
  = -- | A page, on its side door.
    FromPage ConnId
  | -- | A client of the Conductor.
    FromClient ClientId
  deriving stock (Eq, Show)

-- | How a Conductor client framed its commands, which decides the shape
-- of the answer it expects.
data Framing
  = -- | A single command.
    Bare
  | -- | A command list, with list_OK after each command when True.
    Listed Bool
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------

-- | Where the level goes when the deck does not carry the samples.
data Sink
  = -- | The card's own control, through amixer.
    ToCard
  | -- | MPD's volume, on a card with no control.
    ToMpd
  deriving stock (Eq, Show)

-- | Whose the card is. The multiroom coordinator says, through the
-- Conductor (nixtune_group); a room alone never leaves 'CardOurs'.
data CardOwner
  = -- | The deck's: it writes the card whenever there is sound.
    CardOurs
  | -- | The room's Sendspin player's, while the room plays a group's
    -- stream. The deck leaves the card alone and sets the room's level
    -- on the card's control, since the player's samples do not pass
    -- through the deck.
    CardPlayers
  | -- | Somebody else's (a renderer that interrupted a room in a group),
    -- or nobody's (a room that feeds its group and stays silent). The
    -- deck touches neither the card nor its control.
    CardAway
  deriving stock (Eq, Show)

-- | Where the deck's mix is written.
data Outlet
  = -- | The card, through aplay, with the level in the samples.
    ToTheCard
  | -- | The room's multiroom stream, where the room's Sendspin server
    -- reads it: the same mix with every fade and crossfade in it and no
    -- level, since each room applies its own at its card.
    ToTheStream
  deriving stock (Eq, Show)

-- | The stream the deck carries.
data StreamFormat = StreamFormat
  { -- | Frames a second.
    streamRate :: !Int
  , -- | Bytes a frame of MPD's stream.
    streamFrameBytes :: !Int
  , -- | Frames of sound between the deck's write and the room: the
    -- card's buffer.
    streamLatency :: !Int
  }
  deriving stock (Eq, Show)

-- | What the deck does with the sound.
data Mode
  = -- | It carries the samples, from MPD's pipe to the card.
    Streaming !StreamFormat
  | -- | It only sets the level; MPD writes the card.
    Leveling !Sink
  deriving stock (Eq, Show)

-- | How the deck was started.
data Config = Config
  { -- | What it does with the sound.
    cfgMode :: !Mode
  , -- | The fade out outside Kissaten mode (transitions.fadeOutMs).
    cfgFadeOut :: !Int
  , -- | The fade in outside Kissaten mode (transitions.fadeInMs).
    cfgFadeIn :: !Int
  , -- | The crossfade at a track's natural end outside Kissaten mode, in
    -- seconds (seamless.crossfade), or Nothing to have none. Streaming,
    -- the deck does it; leveling, it is MPD's own.
    cfgCrossfadeOff :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------

-- | How often a moving level is stepped while leveling.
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

-- | How long a leveling deck's level must have been still before a level
-- MPD reports is taken as somebody else's rather than the echo of the
-- deck's own writes.
settleMs :: Int
settleMs = 300

-- | How long after a change the settings are written to disk.
saveAfter :: Int
saveAfter = 1000

-- | How often MPD's position is read while it streams.
pollEvery :: Int
pollEvery = 2000

-- | The longest the published view of the room, and the pages' voices,
-- go unrefreshed.
publishEvery :: Int
publishEvery = 1000

-- | The longest a Conductor client waits for a cut to settle.
waiterPatience :: Int
waiterPatience = 15000

-- | What a client that asked for the card is answered: whether MPD was
-- playing when it asked, in the shape of an MPD reply.
yieldReply :: Bool -> B.ByteString
yieldReply was = "yielded: " <> (if was then "playing" else "silent") <> "\nOK\n"

-- | Lookahead beyond the longest fade: time for MPD's report of a new
-- song to reach the deck before the crossfade into it is due.
marginMs :: Int
marginMs = 500

-- | A crossfade at a track's end shorter than this is not worth making,
-- and the tracks join without one.
shortestCrossfadeMs :: Int
shortestCrossfadeMs = 300

-- | How close to its end a track must be for a stream that stops to be
-- the end of the queue rather than an interruption.
naturalEndSlack :: Double
naturalEndSlack = 0.5

-- | The ramp at a handover of the card between the deck and the room's
-- Sendspin player: long enough that the sound does not stop or start on
-- a step in the waveform, short enough that it is not heard as a fade.
-- The coordinator waits for it, so it is not the listener's fade either.
handoverMs :: Int
handoverMs = 40

-- | How long the card's control takes to reach silence before a
-- sounding Sendspin player is let go: long enough to be a fade and not
-- a step, short enough that nobody waits for it.
hushMs :: Int
hushMs = 250

-- ---------------------------------------------------------------------
-- Talking to the engine
-- ---------------------------------------------------------------------

-- | What can happen to the engine.
data Event
  = -- | A page connected.
    PageOpened ConnId
  | -- | A page went away.
    PageClosed ConnId
  | -- | Somebody asked for something.
    Asked Origin Request
  | -- | A page sent a line that was refused.
    Refused ConnId B.ByteString
  | -- | A Conductor client sent commands that change what is audible.
    ClientCut ClientId Framing [B.ByteString]
  | -- | A Conductor client wants the card for something else (AirPlay):
    -- a hard cut. The sound stops where it is with no fade, the card is
    -- dropped, and the client is answered as soon as the card is free,
    -- without waiting for MPD, which is paused meanwhile.
    ClientYield ClientId
  | -- | The multiroom coordinator, as a Conductor client, says whose the
    -- card is and whether the mix goes to the room's stream. Answered
    -- once that is so: for a card that is no longer the deck's, once it
    -- is free.
    ClientGroup ClientId CardOwner Bool
  | -- | The multiroom coordinator is about to let a sounding Sendspin
    -- player go. The player stops where it is, so the deck takes the
    -- card's control down to silence first, over 'hushMs', and answers
    -- when it is there.
    ClientHush ClientId
  | -- | A Conductor client went away.
    ClientGone ClientId
  | -- | The deck's idle connection to MPD came up or went down.
    Link Bool
  | -- | MPD's status after it reported a change, with its current song.
    Report Status (Maybe B.ByteString)
  | -- | A job the worker ran has finished.
    Finished JobId (Either B.ByteString CutResult)
  | -- | A poll of MPD's status has an answer.
    Polled JobId (Either B.ByteString Status)
  | -- | MPD opened its output: a stream is starting.
    FeedOpened
  | -- | MPD closed its output.
    FeedEnded
  | -- | The pipe was emptied after a cut.
    Drained
  | -- | The card has been let go.
    OutputClosed
  deriving stock (Eq, Show)

-- | A cut for the MPD worker to run.
data CutJob = CutJob
  { -- | The commands.
    cjLines :: [B.ByteString]
  , -- | How the asker framed them.
    cjFraming :: Framing
  , -- | After the lines, if MPD is then paused, put it here: song id and
    -- seconds.
    cjResume :: Maybe (Int, Double)
  }
  deriving stock (Eq, Show)

-- | What the MPD worker made of a cut.
data CutResult = CutResult
  { -- | MPD's answer, as the asker is to get it.
    crReply :: B.ByteString
  , -- | Why it failed, if it did.
    crError :: Maybe B.ByteString
  , -- | MPD's status afterwards.
    crStatus :: Maybe Status
  }
  deriving stock (Eq, Show)

-- | Work for the MPD worker.
data Work
  = -- | Run a cut.
    DoCut CutJob
  | -- | Read MPD's status.
    DoPoll
  | -- | Set MPD's crossfade, in seconds.
    DoCrossfade Int
  | -- | Leveling without a control of the card's own: MPD's volume.
    DoVolume Int
  deriving stock (Eq, Show)

-- | How much of MPD's stream the reader may take.
data Grant
  = -- | This many bytes more.
    Bytes Int
  | -- | While a cut is with MPD and what arrives is discarded: as much as
    -- real time brings and no more, so MPD's output keeps moving without
    -- racing ahead into sound that would only be thrown away.
    Paced
  deriving stock (Eq, Show)

-- | What the engine asks to be done.
data Effect
  = -- | A line to one page.
    Send ConnId B.ByteString
  | -- | A line to every page.
    Broadcast B.ByteString
  | -- | The answer to a Conductor client's cut.
    Answer ClientId B.ByteString
  | -- | Work for the MPD worker.
    Run JobId Work
  | -- | Keep the settings and the level.
    Save Settings Int
  | -- | How much of MPD's stream the reader may take.
    SetGrant Grant
  | -- | Empty the pipe of what is in it.
    Drain
  | -- | A source is gone: drop its sound.
    Forget SrcId
  | -- | Split a source: the first so many frames of its unplayed sound
    -- stay with it, and the rest becomes the second source's.
    Split SrcId SrcId Int
  | -- | Where the mix is written from the next time the output opens.
    -- Only ever sent while the output is closed.
    SetOutlet Outlet
  | -- | Start writing the outlet: the card, or the room's stream.
    OpenOutput
  | -- | Stop writing the outlet; a card is let go once it has played out.
    CloseOutput
  | -- | Let the card go at once: what it still holds is thrown away,
    -- not played out. For a yield.
    DropOutput
  | -- | The level on the card's control in dB, or silence
    -- ('Nixtune.Deck.Level.muteDb'): leveling, and streaming while the
    -- card is the Sendspin player's.
    SetCard Double
  | -- | What the Conductor is to tell its clients about the room.
    Publish Audible
  | -- | A line for the journal.
    Journal B.ByteString
  deriving stock (Eq, Show)

-- | The song the room is hearing, as the Conductor reports it.
data HeardSong = HeardSong
  { -- | MPD's id for the song.
    hsId :: !Int
  , -- | Its place in the queue, when MPD said.
    hsPos :: !(Maybe Int)
  , -- | Seconds into it.
    hsElapsed :: !Double
  , -- | Its length, when it has one.
    hsDuration :: !(Maybe Double)
  , -- | MPD's currentsong block for it, when the deck has it.
    hsSong :: !(Maybe B.ByteString)
  }
  deriving stock (Eq, Show)

-- | What the Conductor needs to answer for the room.
data Audible = Audible
  { -- | MPD's own last status.
    auStatus :: !(Maybe Status)
  , -- | The song the room hears, while the deck streams.
    auHeard :: !(Maybe HeardSong)
  , -- | The wall-clock time the heard song's elapsed time is for.
    auAt :: !Int
  , -- | The level asked for.
    auTarget :: !Int
  , -- | Whether the deck carries the sound.
    auStreaming :: !Bool
  , -- | Moves when the heard song changes, for clients waiting in idle.
    auPlayerVer :: !Int
  , -- | Moves when the level changes, for clients waiting in idle.
    auMixerVer :: !Int
  }
  deriving stock (Eq, Show)

-- | One source's part of a block.
data PlanEntry = PlanEntry
  { -- | The source.
    peSource :: !SrcId
  , -- | How many frames to take from its buffer.
    peFrames :: !Int
  , -- | The amplitude at the start of the block, the level included.
    peFrom :: !Double
  , -- | The amplitude at the end of the block.
    peTo :: !Double
  }
  deriving stock (Eq, Show)