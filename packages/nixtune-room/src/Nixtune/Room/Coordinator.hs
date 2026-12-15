-- | The coordinator as a pure state machine: one event in, the next state
-- and the effects out. The shell (a later stage) turns requests, Sendspin
-- server events, MPD's idle events, peer probes and a clock tick into
-- 'Event's, and carries out the 'Effect's in order, waiting for each.
--
-- Rule names in the comments are those of nixtune-multiroom.allium.
-- Stage 1 covers the requests a room makes about itself, a source's
-- audience, reconciliation and orphaning, interruptions, and the focus.
-- Calibration (rule CalibrationAdjusts) and the reason a player could
-- not be held came on 2026-12-14, with switching through the deck's
-- Conductor ("Nixtune.Room.Outputs"). MOVE and the shared library come
-- in a later stage.
module Nixtune.Room.Coordinator
  ( Config (..)
  , PeerView (..)
  , Event (..)
  , Effect (..)
  , step
  , focusMembers
  , clickLeads
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Nixtune.Room.Clock (Duration, Instant, Millis (..), after)
import Nixtune.Room.Focus (Acoustics, alignedDelays, chooseFocus)
import Nixtune.Room.Name (RoomName)
import Nixtune.Room.Outputs (Action (..), Routing (..), plan)
import Nixtune.Room.Protocol (Interrupter, PlayerFault (..), Refusal (..), ReplyTo, Request (..))
import Nixtune.Room.State

data Config = Config
  { peers :: Map RoomName Millis
  -- ^ Every declared room, this one included, with its outputDelay.
  , acoustics :: Acoustics
  , audienceGrace :: Duration
  , orphanTimeout :: Duration
  , playerReadyTimeout :: Duration
  , maxSuspension :: Duration
  -- ^ How long a suspended member keeps its place. A follower that is
  -- interrupted and then reboots never comes back to say so.
  , routing :: Routing
  -- ^ Whether the room's sound is switched by asking the deck's
  -- Conductor or by turning MPD's outputs on and off.
  , calibrationPatience :: Duration
  -- ^ How long a calibration runs after it was last asked for.
  }
  deriving stock (Eq, Show)

-- | What a probe of a source's status returns that the coordinator uses.
data PeerView = PeerView
  { viewAudience :: Set RoomName
  , viewMovedTo :: Maybe RoomName
  }
  deriving stock (Eq, Show)

data Event
  = Requested ReplyTo Request
  | -- | The answer to this room's AskHold, from the named source.
    HoldAnswered RoomName (Either Refusal ())
  | -- | A probe of the named room's status; Nothing when it did not answer.
    PeerProbed RoomName (Maybe PeerView)
  | -- | This room's server: the named room's player reported available.
    PlayerAvailable RoomName
  | -- | This room's server: the named room's player went away.
    PlayerGone RoomName
  | -- | This room's server: what is wrong with the named room's player,
    -- found while trying to hold it.
    PlayerFailing RoomName PlayerFault
  | -- | MPD's player state changed: playing or not.
    MpdPlaying Bool
  | Tick
  deriving stock (Eq, Show)

data Effect
  = Act Action
  | Reply ReplyTo (Either Refusal ())
  | PauseMpd
  | -- | Something else wants the DAC (AirPlay): pause MPD and have the
    -- sound gone at once, with no fade. nixtune-deck's Conductor does
    -- this and answers once the DAC is free.
    YieldMpd
  | ResumeMpd
  | -- | PauseClears: clear every player's buffer and seek MPD back by the
    -- audio that was sent and not yet heard.
    FlushAndSeekBack
  | ServerHold RoomName
  | ServerRelease RoomName
  | SendDelays (Map RoomName Millis)
  | -- | The click track of a calibration, to the rooms named, each with
    -- how long before the focus room's click its own leaves its
    -- speakers; Nothing for the music again.
    ServerClicks (Maybe (Map RoomName Millis))
  | Probe RoomName
  | StatusChanged
  deriving stock (Eq, Show)

-- | Effects that must happen before the outputs change (pausing MPD) and
-- effects that come after (replies, server and peer calls).
data Out = Out [Effect] [Effect]

instance Semigroup Out where
  Out a b <> Out c d = Out (a <> c) (b <> d)

instance Monoid Out where
  mempty = Out [] []

before, afterwards :: [Effect] -> Out
before es = Out es []
afterwards es = Out [] es

reply :: ReplyTo -> Either Refusal () -> Out
reply r x = afterwards [Reply r x]

step :: Config -> Instant -> Event -> RoomState -> (RoomState, [Effect])
step cfg now ev st0 =
  let (st1, out1) = handle cfg now ev st0
      (st2, out2) = settle st1
      (st2', out3) = calibrationHolds st2
      (st3, delays) = align cfg st2'
      Out pre post = out1 <> out2 <> out3
      actions = map Act (plan (routing cfg) (path st0, outputs st0) (path st3, outputs st3))
      -- Said again at every tick, so a deck that restarted in the middle
      -- of a group is put back in step. A deck already there answers at
      -- once and changes nothing.
      again = [Act (uncurry Route (route (outputs st3))) | ev == Tick, routing cfg == ByConductor, null actions]
   in ( st3
      , pre <> actions <> post <> delays <> again <> [StatusChanged | st3 /= st0]
      )

-- | A calibration holds only while both its rooms are playing this
-- room's stream. When one leaves, or the room is interrupted, the
-- clicks stop and the music comes back.
calibrationHolds :: RoomState -> (RoomState, Out)
calibrationHolds st = case calibration st of
  Just c
    | isInterrupted st || not (all (`Set.member` focusMembers st) [calFocus c, calRoom c]) -> endCalibration st
  _ -> (st, mempty)

endCalibration :: RoomState -> (RoomState, Out)
endCalibration st = case calibration st of
  Nothing -> (st, mempty)
  Just c ->
    ( st {calibration = Nothing}
    , afterwards (ServerClicks Nothing : [ResumeMpd | calResume c])
    )

-- | Who gets the click track, and how far ahead of the focus room's
-- each room's click leaves its speakers.
clickLeads :: Calibration -> Map RoomName Millis
clickLeads c = Map.fromList [(calFocus c, Millis 0), (calRoom c, calTravel c)]

-- | Silent with nobody listening is not a resting state: own, paused.
settle :: RoomState -> (RoomState, Out)
settle st
  | intent st == Silent && not (streaming st) && not (isInterrupted st) =
      (st {intent = Own}, before [PauseMpd | mpdPlaying st])
  | otherwise = (st, mempty)

-- | The rooms the focus applies to: held members, and this room when its
-- own server holds its own player.
focusMembers :: RoomState -> Set RoomName
focusMembers st =
  heldMembers st <> (if path st == OwnServer then Set.singleton (self st) else Set.empty)

-- | ApplyFocus: send new delays whenever they differ from the last sent.
align :: Config -> RoomState -> (RoomState, [Effect])
align cfg st0
  | wanted == appliedDelays st = (st, [])
  | Map.null wanted = (st {appliedDelays = wanted}, [])
  | otherwise = (st {appliedDelays = wanted}, [SendDelays wanted])
  where
    st = st0 {travelInForce = inForce}
    ms = focusMembers st0
    -- What each room of the group is timed by, for the status line.
    inForce = case (streaming st0, chooseFocus (self st0) (pin st0) ms) of
      (True, Just f) ->
        let fromFocus = Map.findWithDefault Map.empty f (travelTimes cfg st0)
         in Map.fromSet (\r -> Map.findWithDefault (Map.findWithDefault (Millis 0) f fromFocus) r fromFocus) ms
      _ -> Map.empty
    wanted
      | not (streaming st) = Map.empty
      -- During a calibration the travel under test is in the click
      -- track itself, exact to the sample and at once, so the players
      -- keep only their declared output delays.
      | Just c <- calibration st = alignedDelays (peers cfg) Map.empty (calFocus c) ms
      | otherwise = case chooseFocus (self st) (pin st) ms of
          Nothing -> Map.empty
          Just f -> alignedDelays (peers cfg) (travelTimes cfg st) f ms

-- | The travel times in force: what the mixer has set while the room
-- runs, over what is declared.
travelTimes :: Config -> RoomState -> Acoustics
travelTimes cfg st = Map.unionWith Map.union (trims st) (acoustics cfg)

handle :: Config -> Instant -> Event -> RoomState -> (RoomState, Out)
handle cfg now ev st = case ev of
  Requested r req -> request cfg now r req st
  HoldAnswered src result -> holdAnswered src result st
  PeerProbed src view -> probed now src view st
  PlayerAvailable f -> playerAvailable cfg f st
  PlayerGone f -> playerGone now f st
  PlayerFailing f fault -> case Map.lookup f (members st) of
    Just (Joining _ _) -> (st {faults = Map.insert f fault (faults st)}, mempty)
    _ -> (st, mempty)
  MpdPlaying b ->
    ( st {mpdPlaying = b}
    , -- PauseClears is for a room where MPD writes the stream itself:
      -- its pause is a hard stop, and what was sent and not yet heard
      -- is thrown away and MPD moved back by it. On a room whose deck
      -- carries the sound a pause is the deck's fade out, which is IN
      -- the stream and comes after MPD has stopped (the deck fades out
      -- of what it holds ahead). Clearing there cut every room off at
      -- once and then, when a fade outlasted the two seconds the server
      -- discards for, played them the end of it: heard on 2026-12-14.
      -- The stream is left alone and every room hears the fade.
      afterwards [FlushAndSeekBack | mpdPlaying st, not b, streaming st, routing cfg == ByOutputs]
    )
  Tick -> tick cfg now st

known :: Config -> RoomName -> Bool
known cfg r = Map.member r (peers cfg)

-- | Any follow request still waiting on its source is answered Busy and
-- dropped, because a later request has replaced it.
dropPending :: RoomState -> (RoomState, Out)
dropPending st = case pendingFollow st of
  Nothing -> (st, mempty)
  Just p -> (st {pendingFollow = Nothing}, reply (pendingReply p) (Left Busy))

-- | A member's earlier pending reply, if any, answered Busy.
supersede :: RoomName -> RoomState -> Out
supersede f st = case Map.lookup f (members st) of
  Just (Joining _ r0) -> reply r0 (Left Busy)
  _ -> mempty

request :: Config -> Instant -> ReplyTo -> Request -> RoomState -> (RoomState, Out)
request cfg now r req st = case req of
  -- FollowRequested
  ReqFollow t
    | not (known cfg t) -> refuse UnknownRoom
    | t == self st -> refuse IsSelf
    | isInterrupted st -> refuse RoomInterrupted
    | isJust (pendingFollow st) -> refuse Busy
    | intent st == Following t -> ok st
    | otherwise ->
        ( st
            { intent = Following t
            , pendingFollow = Just (PendingFollow r t (intent st))
            , sourceUnreachableSince = Nothing
            , -- THE LEAD CHANGES HANDS. A room asked to follow one of
              -- its own followers lets that follower go first. Kept, the
              -- two rooms each held the other's player, and each room's
              -- own server and the other's took its player from one
              -- another every two seconds: on nixtune and labtunes on
              -- 2026-12-14, for three minutes, with no sound.
              members = swapped
            , audienceEmptySince = if leads then emptiedAt now swapped (audienceEmptySince st) else audienceEmptySince st
            }
        , (if leads then supersede t st <> before [ServerRelease t] else mempty)
            <>
          -- Where MPD writes the card, MPD is paused first, which is
          -- what frees the card. Where the deck does, the deck is asked
          -- for the card first and gives it up over the handover ramp,
          -- and MPD is paused behind it: paused first, the room would
          -- sit through the listener's whole fade out before it joined.
          (if routing cfg == ByConductor then afterwards else before)
            -- A source that hands the lead over has nobody left to hear
            -- its own music, so that is paused too.
            [PauseMpd | mpdPlaying st, not (streaming st) || leads]
        )
  -- OwnRequested
  ReqOwn
    | isInterrupted st -> refuse RoomInterrupted
    | otherwise ->
        let (st', out) = dropPending st
         in (st' {intent = Own, sourceUnreachableSince = Nothing}, out <> reply r (Right ()))
  -- SilenceRequested
  ReqSilence
    | isInterrupted st -> refuse RoomInterrupted
    | otherwise ->
        let (st', out) = dropPending st
         in (st' {intent = Silent, sourceUnreachableSince = Nothing}, out <> reply r (Right ()))
  -- HoldRequested
  ReqHold f
    | not (known cfg f) -> refuse UnknownRoom
    | f == self st -> refuse IsSelf
    | Map.lookup f (members st) == Just Held -> ok st
    | otherwise ->
        -- The other half of the lead changing hands: the room this one
        -- follows asks to follow it. This room stops following and is
        -- the source from here on.
        let turns = currentSource st == Just f || fmap pendingTarget (pendingFollow st) == Just f
            (st0, out0) = if turns then dropPending st else (st, mempty)
            st1 = if turns then st0 {intent = Own, sourceUnreachableSince = Nothing} else st0
         in ( st1
                { members = Map.insert f (Joining (after (playerReadyTimeout cfg) now) r) (members st1)
                , audienceEmptySince = Nothing
                , faults = Map.delete f (faults st1)
                }
            , out0 <> supersede f st <> afterwards [ServerHold f]
            )
  ReqRelease f
    | Map.member f (members st) ->
        let ms = Map.delete f (members st)
         in ( st {members = ms, audienceEmptySince = emptiedAt now ms (audienceEmptySince st)}
            , supersede f st <> afterwards [ServerRelease f] <> reply r (Right ())
            )
    | otherwise -> ok st
  -- AudienceSuspends
  ReqSuspend f
    | not (known cfg f) -> refuse UnknownRoom
    | f == self st -> refuse IsSelf
    | otherwise ->
        ( st
            { members = Map.insert f (Suspended now) (members st)
            , audienceEmptySince = Nothing
            }
        , supersede f st <> afterwards [ServerRelease f] <> reply r (Right ())
        )
  -- FocusRequested
  ReqPin p
    | not (known cfg p) -> refuse UnknownRoom
    | otherwise -> (st {pin = Just p}, reply r (Right ()))
  ReqUnpin -> (st {pin = Nothing}, reply r (Right ()))
  -- InterruptionStarts
  ReqInterruptionStarts by -> interruptionStarts r by st
  -- InterruptionEnds
  ReqInterruptionEnds by -> interruptionEnds r by st
  -- CalibrationAdjusts
  ReqCalibrate f o travel
    | not (known cfg f) || not (known cfg o) -> refuse UnknownRoom
    | f == o -> refuse IsSelf
    | isInterrupted st -> refuse RoomInterrupted
    | not (all (`Set.member` focusMembers st) [f, o]) -> refuse NotInGroup
    | otherwise ->
        let Millis t = travel
            c =
              Calibration
                { calFocus = f
                , calRoom = o
                , calTravel = Millis (max 0 (min 5000 t))
                , calUntil = after (calibrationPatience cfg) now
                , calResume = maybe (mpdPlaying st) calResume (calibration st)
                }
            starting = calibration st == Nothing
         in ( st {calibration = Just c}
            , before [PauseMpd | starting, mpdPlaying st]
                <> afterwards [ServerClicks (Just (clickLeads c))]
                <> reply r (Right ())
            )
  ReqCalibrateOff ->
    let (st', out) = endCalibration st
     in (st', out <> reply r (Right ()))
  -- TimingSet. Any room takes it, in a group or not, so every room can
  -- be told the same and whichever leads next has it; the delays follow
  -- at once where this room leads (align, after every step).
  ReqTravel f o t
    | not (known cfg f) || not (known cfg o) -> refuse UnknownRoom
    | otherwise ->
        let forFocus = Map.findWithDefault Map.empty f (trims st)
            forFocus' = maybe (Map.delete o forFocus) (\ms -> Map.insert o ms forFocus) t
         in ( st {trims = if Map.null forFocus' then Map.delete f (trims st) else Map.insert f forFocus' (trims st)}
            , reply r (Right ())
            )
  where
    refuse why = (st, reply r (Left why))
    ok s = (s, reply r (Right ()))
    -- For ReqFollow: whether the room asked for is one of this room's
    -- own followers, and this room's audience without it.
    target = case req of
      ReqFollow t -> Just t
      _ -> Nothing
    leads = maybe False (`Map.member` members st) target
    swapped = maybe id Map.delete target (members st)

-- | Restart the grace period when the last member has just gone.
emptiedAt :: Instant -> Map RoomName Member -> Maybe Instant -> Maybe Instant
emptiedAt now ms current
  | Map.null ms = Just (fromMaybe now current)
  | otherwise = Nothing

interruptionStarts :: ReplyTo -> Interrupter -> RoomState -> (RoomState, Out)
interruptionStarts r by st = case interruption st of
  Just i
    | interruptedBy i == by -> (st, reply r (Right ()))
    | otherwise -> (st, reply r (Left RoomInterrupted))
  Nothing ->
    let -- A follow still waiting on its source is abandoned, and the room
        -- resumes to what it was before that request. The target is told
        -- to let go too, or it would keep a place for this room.
        (st1, out1) = case pendingFollow st of
          Nothing -> (st, mempty)
          Just p ->
            ( st {pendingFollow = Nothing, intent = pendingPrevious p}
            , reply (pendingReply p) (Left RoomInterrupted)
                <> afterwards [Act (AskRelease (pendingTarget p))]
            )
        alone = intent st1 == Own && not (streaming st1)
        playingAlone = alone && mpdPlaying st1
        saved = Resumption {resumeIntent = intent st1, resumeMpdPlaying = playingAlone}
     in ( st1 {interruption = Just (Interruption by saved)}
        , out1 <> before [YieldMpd | playingAlone] <> reply r (Right ())
        )

interruptionEnds :: ReplyTo -> Interrupter -> RoomState -> (RoomState, Out)
interruptionEnds r by st = case interruption st of
  Just i
    | interruptedBy i == by ->
        let saved = resumption i
         in ( st
                { interruption = Nothing
                , intent = resumeIntent saved
                , sourceUnreachableSince = Nothing
                }
            , afterwards [ResumeMpd | resumeMpdPlaying saved] <> reply r (Right ())
            )
  _ -> (st, reply r (Right ()))

holdAnswered :: RoomName -> Either Refusal () -> RoomState -> (RoomState, Out)
holdAnswered src result st = case pendingFollow st of
  Just p
    | pendingTarget p == src -> case result of
        Right () -> (st {pendingFollow = Nothing}, reply (pendingReply p) (Right ()))
        Left why ->
          ( st {pendingFollow = Nothing, intent = pendingPrevious p}
          , reply (pendingReply p) (Left why)
          )
  _ -> (st, mempty)

-- | FollowerReconciles, from a probe's result.
probed :: Instant -> RoomName -> Maybe PeerView -> RoomState -> (RoomState, Out)
probed now src view st
  | currentSource st /= Just src = (st, mempty)
  | isInterrupted st || isJust (pendingFollow st) = (st, mempty)
  | otherwise = case view of
      Nothing ->
        (st {sourceUnreachableSince = Just (fromMaybe now (sourceUnreachableSince st))}, mempty)
      Just v -> case viewMovedTo v of
        Just n
          | n == self st -> (st {intent = Own, sourceUnreachableSince = Nothing}, mempty)
          | otherwise -> (st {intent = Following n, sourceUnreachableSince = Nothing}, mempty)
        Nothing
          | self st `Set.member` viewAudience v -> (st {sourceUnreachableSince = Nothing}, mempty)
          | otherwise ->
              -- The source rebooted, or dropped the player: ask again.
              (st {sourceUnreachableSince = Nothing}, afterwards [Act (AskHold src)])

-- | AudienceJoins.
playerAvailable :: Config -> RoomName -> RoomState -> (RoomState, Out)
playerAvailable cfg f st = case Map.lookup f (members st) of
  Just (Joining _ r) -> (held, reply r (Right ()))
  Just (Suspended _) -> (held, mempty)
  Just Held -> (st, mempty)
  Nothing
    | known cfg f && f /= self st -> (held, mempty)
    | otherwise -> (st, afterwards [ServerRelease f])
  where
    held =
      st
        { members = Map.insert f Held (members st)
        , audienceEmptySince = Nothing
        , faults = Map.delete f (faults st)
        }

-- | What a hold that came to nothing is refused with: what the server
-- found wrong with the player, or only that it never reported ready.
notReady :: RoomName -> RoomState -> Refusal
notReady f st = case Map.lookup f (faults st) of
  Just FaultUnreachable -> PlayerUnreachable
  Just FaultUnpaired -> PlayerUnpaired
  Nothing -> PlayerNotReady

-- | AudienceLeaves. A suspended member keeps its place.
playerGone :: Instant -> RoomName -> RoomState -> (RoomState, Out)
playerGone now f st = case Map.lookup f (members st) of
  Just (Joining _ r) -> (removed, reply r (Left (notReady f st)))
  Just Held -> (removed, mempty)
  Just (Suspended _) -> (st, mempty)
  Nothing -> (st, mempty)
  where
    ms = Map.delete f (members st)
    removed =
      st
        { members = ms
        , audienceEmptySince = emptiedAt now ms (audienceEmptySince st)
        , faults = Map.delete f (faults st)
        }

tick :: Config -> Instant -> RoomState -> (RoomState, Out)
tick cfg now st0 =
  let (st1, out1) = expireMembers cfg now st0
      (st2, out2) = endGrace cfg now st1
      (st3, out3) = orphan cfg now st2
      out4 = case currentSource st3 of
        Just src
          | not (isInterrupted st3) && not (isJust (pendingFollow st3)) -> afterwards [Probe src]
        _ -> mempty
      -- A calibration nobody has asked for lately is over: its page went
      -- away.
      (st4, out5) = case calibration st3 of
        Just c | calUntil c <= now -> endCalibration st3
        _ -> (st3, mempty)
   in (st4, out1 <> out2 <> out3 <> out4 <> out5)

-- | Joining members past their deadline are refused PlayerNotReady;
-- suspended members past maxSuspension are dropped.
expireMembers :: Config -> Instant -> RoomState -> (RoomState, Out)
expireMembers cfg now st =
  let (gone, kept) = Map.partition expired (members st)
      expired (Joining deadline _) = deadline <= now
      expired (Suspended since) = after (maxSuspension cfg) since <= now
      expired Held = False
      out = foldMap goneOut (Map.toList gone)
      goneOut (f, Joining _ r) = reply r (Left (notReady f st)) <> afterwards [ServerRelease f]
      goneOut _ = mempty
      emptySince
        | Map.null gone = audienceEmptySince st
        | otherwise = emptiedAt now kept (audienceEmptySince st)
   in ( st
          { members = kept
          , audienceEmptySince = emptySince
          , faults = Map.withoutKeys (faults st) (Map.keysSet gone)
          }
      , out
      )

-- | AudienceGoneForGood. A silent room is settled to own and paused by
-- 'settle'; a following room's MPD is paused because nobody hears it.
endGrace :: Config -> Instant -> RoomState -> (RoomState, Out)
endGrace cfg now st = case audienceEmptySince st of
  Just since
    | Map.null (members st) && after (audienceGrace cfg) since <= now ->
        let following = isJust (currentSource st)
         in (st {audienceEmptySince = Nothing}, before [PauseMpd | following, mpdPlaying st])
  _ -> (st, mempty)

-- | ListenerOrphaned.
orphan :: Config -> Instant -> RoomState -> (RoomState, Out)
orphan cfg now st = case (currentSource st, sourceUnreachableSince st) of
  (Just _, Just since)
    | not (isInterrupted st) && after (orphanTimeout cfg) since <= now ->
        ( st {intent = Own, sourceUnreachableSince = Nothing}
        , before [PauseMpd | mpdPlaying st, not (streaming st)]
        )
  _ -> (st, mempty)