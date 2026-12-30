module CoordinatorSpec (spec) where

import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Generators
import Nixtune.Room.Clock (Duration (..), Instant (..), Millis (..), milliseconds)
import Nixtune.Room.Coordinator
import Nixtune.Room.Name (RoomName)
import Nixtune.Room.Outputs (Action (..))
import Nixtune.Room.Protocol
import Nixtune.Room.State
import Test.Hspec
import Test.QuickCheck

at :: Int64 -> Instant
at ms = let Duration us = milliseconds ms in Instant us

-- | Run timed events (milliseconds) from boot; the final state and the
-- effects of every step.
scenario :: RoomName -> [(Int64, Event)] -> (RoomState, [[Effect]])
scenario = scenarioWith testConfig

scenarioWith :: Config -> RoomName -> [(Int64, Event)] -> (RoomState, [[Effect]])
scenarioWith cfg name = foldl go (initialState name, [])
  where
    go (st, acc) (t, e) = let (st', es) = step cfg (at t) e st in (st', acc <> [es])

-- | The same, on a room whose deck carries the sound.
conducted :: RoomName -> [(Int64, Event)] -> (RoomState, [[Effect]])
conducted = scenarioWith conductorConfig

-- | The same, on a room declared in the house zone, which the lab
-- leads and the kitchen follows.
zoned :: RoomName -> [(Int64, Event)] -> (RoomState, [[Effect]])
zoned = scenarioWith zonedConfig

-- | What a room's status says to a probe: whom it holds, whom it
-- follows, and whether it stands apart from its zone.
view :: [RoomName] -> Maybe RoomName -> Bool -> Maybe PeerView
view audience source stood = Just (PeerView (Set.fromList audience) Nothing source stood)

-- | The kitchen, come into its zone by itself: it looked to the lab at
-- its first tick, found it leading, and followed it.
kitchenAtHome :: [(Int64, Event)]
kitchenAtHome =
  [ (0, MpdPlaying False)
  , (1, Tick)
  , (50, PeerProbed lab (view [] Nothing False))
  , (300, HoldAnswered lab (Right ()))
  ]

-- | The lab, feeding the kitchen and the living room.
labHoldingBoth :: [(Int64, Event)]
labHoldingBoth =
  labHoldingKitchen
    <> [ (600, req 7 (ReqHold livingRoom))
       , (900, PlayerAvailable livingRoom)
       ]

req :: Int -> Request -> Event
req n = Requested (ReplyTo n)

ok :: Int -> Effect
ok n = Reply (ReplyTo n) (Right ())

no :: Int -> Refusal -> Effect
no n why = Reply (ReplyTo n) (Left why)

-- | A source with a held follower: the lab, holding the kitchen.
labHoldingKitchen :: [(Int64, Event)]
labHoldingKitchen =
  [ (0, MpdPlaying True)
  , (1, req 1 (ReqHold kitchen))
  , (500, PlayerAvailable kitchen)
  ]

-- | The kitchen, following the lab.
kitchenFollowingLab :: [(Int64, Event)]
kitchenFollowingLab =
  [ (0, MpdPlaying True)
  , (1, req 2 (ReqFollow lab))
  , (300, HoldAnswered lab (Right ()))
  ]

spec :: Spec
spec = do
  describe "a source room" $ do
    it "moves to its own server when the first follower asks to be held" $ do
      let (_, es) = scenario lab (take 2 labHoldingKitchen)
      last es
        `shouldBe` [ Act EnableFifo
                   , Act DisableAlsa
                   , Act HoldOwnPlayer
                   , ServerHold kitchen
                   , SendDelays (Map.fromList [(lab, Millis 0)])
                   , StatusChanged
                   ]
    it "answers the hold once the player is available, and aligns for itself" $ do
      let (st, es) = scenario lab labHoldingKitchen
      last es
        -- From the lab the kitchen is 9 ms away and the lab itself 1:
        -- the kitchen plays 8 ms earlier, the lab not at all.
        `shouldBe` [ ok 1
                   , SendDelays (Map.fromList [(lab, Millis 0), (kitchen, Millis 8)])
                   , StatusChanged
                   ]
      path st `shouldBe` OwnServer
    it "goes back to the direct path after the grace period, without pausing MPD" $ do
      let (st, es) = scenario lab (labHoldingKitchen <> [(2000, PlayerGone kitchen), (13000, Tick)])
      last es `shouldBe` [Act ReleaseOwnPlayer, Act EnableAlsa, Act DisableFifo, StatusChanged]
      path st `shouldBe` Direct
      concat es `shouldNotContain` [PauseMpd]
    it "keeps streaming through a reconnect inside the grace period" $ do
      let (st, _) =
            scenario lab (labHoldingKitchen <> [(2000, PlayerGone kitchen), (5000, PlayerAvailable kitchen), (13000, Tick)])
      path st `shouldBe` OwnServer
    it "keeps the group playing when AirPlay takes its own speaker" $ do
      let (st, es) = scenario lab (labHoldingKitchen <> [(1000, req 3 (ReqInterruptionStarts AirPlay))])
      last es
        `shouldBe` [ Act ReleaseOwnPlayer
                   , ok 3
                   , SendDelays (Map.fromList [(kitchen, Millis 0)])
                   , StatusChanged
                   ]
      fifoOutput (outputs st) `shouldBe` True
    it "takes its speaker back into the group when AirPlay ends" $ do
      let (st, es) =
            scenario lab (labHoldingKitchen <> [(1000, req 3 (ReqInterruptionStarts AirPlay)), (9000, req 4 (ReqInterruptionEnds AirPlay))])
      take 2 (last es) `shouldBe` [Act HoldOwnPlayer, ok 4]
      path st `shouldBe` OwnServer
    it "keeps a suspended follower and still streams for it" $ do
      let (st, _) =
            scenario lab (labHoldingKitchen <> [(1000, req 5 (ReqSuspend kitchen)), (1500, PlayerGone kitchen), (20000, Tick)])
      Map.lookup kitchen (members st) `shouldSatisfy` maybe False isSuspended
      path st `shouldBe` OwnServer
    it "refuses a player that never becomes available" $ do
      let (st, es) = scenario lab [(0, req 1 (ReqHold kitchen)), (11000, Tick)]
      last es `shouldContain` [no 1 PlayerNotReady, ServerRelease kitchen]
      Map.member kitchen (members st) `shouldBe` False

  describe "a following room" $ do
    it "pauses its own MPD, frees the DAC, then asks the source to hold it" $ do
      let (_, es) = scenario kitchen (take 2 kitchenFollowingLab)
      last es `shouldBe` [PauseMpd, Act DisableAlsa, Act (AskHold lab), StatusChanged]
    it "replies once the source has answered" $ do
      let (st, es) = scenario kitchen kitchenFollowingLab
      last es `shouldBe` [ok 2, StatusChanged]
      path st `shouldBe` PeerServer lab
    it "goes back to its own queue when the source refuses" $ do
      let (st, es) = scenario kitchen (take 2 kitchenFollowingLab <> [(300, HoldAnswered lab (Left PlayerNotReady))])
      last es `shouldBe` [Act (AskRelease lab), Act EnableAlsa, no 2 PlayerNotReady, StatusChanged]
      path st `shouldBe` Direct
    it "falls back to its own queue after the orphan timeout" $ do
      let (st, es) =
            scenario kitchen (kitchenFollowingLab <> [(400, MpdPlaying False), (1000, PeerProbed lab Nothing), (182000, Tick)])
      last es `shouldBe` [Act (AskRelease lab), Act EnableAlsa, StatusChanged]
      path st `shouldBe` Direct
    it "asks to be held again when a source that came back no longer lists it" $ do
      let (_, es) = scenario kitchen (kitchenFollowingLab <> [(1000, PeerProbed lab (Just (PeerView mempty Nothing Nothing False)))])
      last es `shouldBe` [Act (AskHold lab)]
    it "follows its source to the room it moved to" $ do
      let (st, es) = scenario kitchen (kitchenFollowingLab <> [(1000, PeerProbed lab (Just (PeerView mempty (Just livingRoom) Nothing False)))])
      last es `shouldBe` [Act (AskHold livingRoom), StatusChanged]
      path st `shouldBe` PeerServer livingRoom
    it "is suspended in its source during AirPlay and held again after" $ do
      let (st, es) =
            scenario kitchen (kitchenFollowingLab <> [(1000, req 3 (ReqInterruptionStarts AirPlay)), (5000, req 4 (ReqInterruptionEnds AirPlay))])
      drop (length es - 2) es `shouldBe` [[Act (AskSuspend lab), ok 3, StatusChanged], [Act (AskHold lab), ok 4, StatusChanged]]
      path st `shouldBe` PeerServer lab
    it "abandons a follow still waiting on its source when AirPlay starts" $ do
      let (st, es) = scenario kitchen (take 2 kitchenFollowingLab <> [(50, MpdPlaying False), (100, req 3 (ReqInterruptionStarts AirPlay))])
      last es `shouldBe` [Act (AskSuspend lab), no 2 RoomInterrupted, Act (AskRelease lab), ok 3, StatusChanged]
      fmap resumeIntent (resumption <$> interruption st) `shouldBe` Just Own

  describe "a hold that comes to nothing" $ do
    it "says nothing answers on the player's port when the server could not connect" $ do
      let (_, es) = scenario lab [(0, req 1 (ReqHold kitchen)), (10, PlayerFailing kitchen FaultUnreachable), (11000, Tick)]
      last es `shouldContain` [no 1 PlayerUnreachable, ServerRelease kitchen]
    it "says the keys do not match when the player refused the handshake" $ do
      let (_, es) = scenario lab [(0, req 1 (ReqHold kitchen)), (10, PlayerFailing kitchen FaultUnreachable), (700, PlayerFailing kitchen FaultUnpaired), (800, PlayerGone kitchen)]
      last es `shouldContain` [no 1 PlayerUnpaired]
    it "forgets the fault once the player is held, and for the next hold" $ do
      let (st, es) =
            scenario
              lab
              [ (0, req 1 (ReqHold kitchen))
              , (10, PlayerFailing kitchen FaultUnreachable)
              , (900, PlayerAvailable kitchen)
              , (2000, req 2 (ReqRelease kitchen))
              , (3000, req 3 (ReqHold kitchen))
              , (14000, Tick)
              ]
      faults st `shouldBe` Map.empty
      last es `shouldContain` [no 3 PlayerNotReady]

  describe "a room whose deck carries the sound" $ do
    it "as a source, asks the deck for the card and the stream, then holds its own player" $ do
      let (_, es) = conducted lab (take 2 labHoldingKitchen)
      last es
        `shouldBe` [ Act (Route CardPlayer True)
                   , Act HoldOwnPlayer
                   , ServerHold kitchen
                   , SendDelays (Map.fromList [(lab, Millis 0)])
                   , StatusChanged
                   ]
    it "as a follower, asks for the card first and pauses MPD behind it, never switching MPD's outputs" $ do
      let (_, es) = conducted kitchen (take 2 kitchenFollowingLab)
      last es `shouldBe` [Act (Route CardPlayer False), Act (AskHold lab), PauseMpd, StatusChanged]
    it "gives the card back to the deck only after its own player is hushed and let go" $ do
      let (st, es) = conducted lab (labHoldingKitchen <> [(2000, PlayerGone kitchen), (13000, Tick)])
      last es `shouldBe` [Act Hush, Act ReleaseOwnPlayer, Act (Route CardDeck False), StatusChanged]
      path st `shouldBe` Direct
    it "leaves the stream alone at a pause: the deck's fade out is in it, for every room to hear" $ do
      let (_, es) = conducted lab (labHoldingKitchen <> [(1000, MpdPlaying False)])
      concat es `shouldNotContain` [FlushAndSeekBack]
      let (_, es') = scenario lab (labHoldingKitchen <> [(1000, MpdPlaying False)])
      last es' `shouldContain` [FlushAndSeekBack]
    it "hands the lead over: a source asked to follow its own follower lets that follower go first" $ do
      let (st, es) = conducted lab (labHoldingKitchen <> [(1000, req 4 (ReqFollow kitchen))])
      Map.member kitchen (members st) `shouldBe` False
      intent st `shouldBe` Following kitchen
      -- Its server lets the kitchen's player go before the kitchen is
      -- asked to hold this room's.
      let l = last es
      l `shouldContain` [ServerRelease kitchen]
      l `shouldContain` [Act (AskHold kitchen)]
      takeWhile (/= Act (AskHold kitchen)) l `shouldContain` [ServerRelease kitchen]
      l `shouldContain` [PauseMpd]
    it "takes the lead: a follower whose source asks to follow it stops following" $ do
      let (st, es) = conducted kitchen (kitchenFollowingLab <> [(1000, req 5 (ReqHold lab))])
      intent st `shouldBe` Own
      Map.member lab (members st) `shouldBe` True
      last es `shouldContain` [ServerHold lab]
      -- It no longer asks the lab to hold it again at the next probe.
      let (_, es') = conducted kitchen (kitchenFollowingLab <> [(1000, req 5 (ReqHold lab)), (3000, Tick)])
      [a | Act a@(AskHold _) <- last es'] `shouldBe` []
      [p | p@(Probe _) <- last es'] `shouldBe` []
    it "retimes a channel while the group plays, and goes back to the declared time" $ do
      let delaysOf effs = [d | SendDelays d <- concat effs]
          (base, _) = conducted lab labHoldingKitchen
          (st, es) = conducted lab (labHoldingKitchen <> [(1000, req 6 (ReqTravel lab kitchen (Just (Millis 40))))])
          own = Map.findWithDefault (Millis 0) lab (travelInForce base)
      travelInForce st `shouldBe` Map.fromList [(kitchen, Millis 40), (lab, own)]
      -- The far room plays early by its travel time less the focus
      -- room's own; the focus room plays last.
      last (delaysOf es) `shouldBe` Map.fromList [(kitchen, Millis (40 - (let Millis o = own in o))), (lab, Millis 0)]
      let (st', _) = conducted lab (labHoldingKitchen <> [(1000, req 6 (ReqTravel lab kitchen (Just (Millis 40)))), (2000, req 7 (ReqTravel lab kitchen Nothing))])
      trims st' `shouldBe` Map.empty
      travelInForce st' `shouldBe` travelInForce base
      appliedDelays st' `shouldBe` appliedDelays base
    it "takes a timing while alone and uses it when it next leads" $ do
      let (st, _) = conducted lab ([(0, req 1 (ReqTravel lab kitchen (Just (Millis 25))))] <> map (\(t, e) -> (t + 10, e)) labHoldingKitchen)
      Map.lookup kitchen (travelInForce st) `shouldBe` Just (Millis 25)
    it "does not hush for AirPlay, which cuts in at once" $ do
      let (_, es) = conducted lab (labHoldingKitchen <> [(1000, req 3 (ReqInterruptionStarts AirPlay))])
      [a | Act a <- last es, a == Hush] `shouldBe` []
    it "leaves the card away from the deck while AirPlay has it, and takes it back after" $ do
      let (_, es) =
            conducted kitchen [(0, MpdPlaying True), (10, req 1 (ReqInterruptionStarts AirPlay)), (20, MpdPlaying False), (5000, req 2 (ReqInterruptionEnds AirPlay))]
      es !! 1 `shouldBe` [YieldMpd, Act (Route CardAway False), ok 1, StatusChanged]
      last es `shouldBe` [Act (Route CardDeck False), ResumeMpd, ok 2, StatusChanged]
    it "feeds its group with the card away when it is silenced itself" $ do
      let (st, es) = conducted lab (labHoldingKitchen <> [(1000, req 3 ReqSilence)])
      last es `shouldContain` [Act (Route CardAway True)]
      path st `shouldBe` Off
    it "says what it wants of the deck again at every tick, so a restarted deck falls in" $ do
      let (_, es) = conducted lab (labHoldingKitchen <> [(1500, Tick)])
      last es `shouldBe` [Act (Route CardPlayer True)]
      let (_, alone) = conducted lab [(0, MpdPlaying True), (2000, Tick)]
      last alone `shouldBe` [Act (Route CardDeck False)]
    it "does none of that where MPD writes the card" $ do
      let (_, es) = scenario lab (labHoldingKitchen <> [(1500, Tick)])
      last es `shouldBe` []

  describe "calibration" $ do
    it "sends two rooms of the group the click track, pausing the music first" $ do
      let (st, es) = scenario lab (labHoldingKitchen <> [(1000, req 3 (ReqCalibrate lab kitchen (Millis 12)))])
      last es
        `shouldBe` [ PauseMpd
                   , ServerClicks (Just (Map.fromList [(lab, Millis 0), (kitchen, Millis 12)]))
                   , ok 3
                   , -- The travel under test is in the clicks; the players
                     -- keep only their declared output delays.
                     SendDelays (Map.fromList [(lab, Millis 0), (kitchen, Millis 0)])
                   , StatusChanged
                   ]
      fmap calTravel (calibration st) `shouldBe` Just (Millis 12)
    it "moves the other room's clicks when asked again, without pausing again" $ do
      let (_, es) =
            scenario lab (labHoldingKitchen <> [(1000, req 3 (ReqCalibrate lab kitchen (Millis 12))), (1010, MpdPlaying False), (1500, req 4 (ReqCalibrate lab kitchen (Millis 7)))])
      last es `shouldBe` [ServerClicks (Just (Map.fromList [(lab, Millis 0), (kitchen, Millis 7)])), ok 4, StatusChanged]
    it "goes back to the music and the declared numbers when it is over" $ do
      let (st, es) =
            scenario lab (labHoldingKitchen <> [(1000, req 3 (ReqCalibrate lab kitchen (Millis 12))), (1010, MpdPlaying False), (9000, req 4 ReqCalibrateOff)])
      last es
        `shouldBe` [ ServerClicks Nothing
                   , ResumeMpd
                   , ok 4
                   , SendDelays (Map.fromList [(lab, Millis 0), (kitchen, Millis 8)])
                   , StatusChanged
                   ]
      calibration st `shouldBe` Nothing
    it "leaves a paused room paused afterwards" $ do
      let (_, es) =
            scenario lab ([(0, MpdPlaying False), (1, req 1 (ReqHold kitchen)), (500, PlayerAvailable kitchen), (1000, req 3 (ReqCalibrate lab kitchen (Millis 12))), (9000, req 4 ReqCalibrateOff)])
      concat (drop 3 es) `shouldNotContain` [PauseMpd]
      last es `shouldNotContain` [ResumeMpd]
    it "ends by itself when nobody asks for it again, so a page that went away leaves no clicks" $ do
      let (st, es) =
            scenario lab (labHoldingKitchen <> [(1000, req 3 (ReqCalibrate lab kitchen (Millis 12))), (1010, MpdPlaying False), (15000, Tick), (22000, Tick)])
      es !! 5 `shouldNotContain` [ServerClicks Nothing]
      last es `shouldContain` [ServerClicks Nothing, ResumeMpd]
      calibration st `shouldBe` Nothing
    it "ends when one of its rooms leaves the group" $ do
      let (st, es) =
            scenario lab (labHoldingBoth <> [(1000, req 3 (ReqCalibrate kitchen livingRoom (Millis 30))), (1010, MpdPlaying False), (2000, PlayerGone livingRoom)])
      last es `shouldContain` [ServerClicks Nothing, ResumeMpd]
      calibration st `shouldBe` Nothing
    it "is refused for a room that is not playing in this group, or for one room twice" $ do
      let (_, es) =
            scenario
              lab
              ( labHoldingKitchen
                  <> [ (1000, req 3 (ReqCalibrate lab livingRoom (Millis 5)))
                     , (1001, req 4 (ReqCalibrate lab lab (Millis 5)))
                     , (1002, req 5 (ReqCalibrate lab attic (Millis 5)))
                     ]
              )
      map (filter isReply) (drop 3 es) `shouldBe` [[no 3 NotInGroup], [no 4 IsSelf], [no 5 UnknownRoom]]
      let (_, alone) = scenario lab [(0, req 1 (ReqCalibrate lab kitchen (Millis 5)))]
      last alone `shouldBe` [no 1 NotInGroup]

  describe "a room alone" $ do
    it "cuts MPD for AirPlay with no fade and resumes it after, as nixtune does without multiroom" $ do
      let (st, es) =
            scenario kitchen [(0, MpdPlaying True), (10, req 1 (ReqInterruptionStarts AirPlay)), (20, MpdPlaying False), (5000, req 2 (ReqInterruptionEnds AirPlay))]
      es !! 1 `shouldBe` [YieldMpd, Act DisableAlsa, ok 1, StatusChanged]
      last es `shouldBe` [Act EnableAlsa, ResumeMpd, ok 2, StatusChanged]
      path st `shouldBe` Direct
    it "treats silence with nobody listening as own and paused" $ do
      let (st, es) = scenario kitchen [(0, MpdPlaying True), (10, req 1 ReqSilence)]
      last es `shouldBe` [PauseMpd, ok 1]
      intent st `shouldBe` Own
    it "refuses to follow itself, an undeclared room, or anything while interrupted" $ do
      let (_, es) =
            scenario kitchen [(0, req 1 (ReqFollow kitchen)), (1, req 2 (ReqFollow attic)), (2, req 3 (ReqInterruptionStarts Upnp)), (3, req 4 (ReqFollow lab))]
      map (filter isReply) es `shouldBe` [[no 1 IsSelf], [no 2 UnknownRoom], [ok 3], [no 4 RoomInterrupted]]

  describe "a room of a zone" $ do
    it "looks to its zone's leader at its first tick, with nobody asking" $ do
      let (_, es) = zoned kitchen (take 2 kitchenAtHome)
      [p | p@(Probe _) <- last es] `shouldBe` [Probe lab]
    it "follows its leader by itself, and owes nobody an answer for it" $ do
      let (st, es) = zoned kitchen kitchenAtHome
      es !! 2 `shouldBe` [Act (Route CardPlayer False), Act (AskHold lab), StatusChanged]
      path st `shouldBe` PeerServer lab
      [() | Reply _ _ <- concat es] `shouldBe` []
    it "tries again at the next probe when its leader could not hold it" $ do
      let (st, es) =
            zoned kitchen (take 3 kitchenAtHome <> [(300, HoldAnswered lab (Left PlayerNotReady)), (2000, Tick), (2050, PeerProbed lab (view [] Nothing False))])
      path st `shouldBe` PeerServer lab
      last es `shouldContain` [Act (AskHold lab)]
    it "is not a page's to send elsewhere: follow, own and silence are refused" $ do
      let (st, es) = zoned kitchen (kitchenAtHome <> [(1000, req 1 (ReqFollow livingRoom)), (1001, req 2 ReqOwn), (1002, req 3 ReqSilence)])
      drop 4 es `shouldBe` [[no 1 InZone], [no 2 InZone], [no 3 InZone]]
      path st `shouldBe` PeerServer lab
    it "waits for a leader that is away for as long as it takes, where another room would go back to itself" $ do
      let away = kitchenAtHome <> [(1000, PeerProbed lab Nothing), (400000, Tick)]
          (st, es) = zoned kitchen away
      path st `shouldBe` PeerServer lab
      [p | p@(Probe _) <- last es] `shouldBe` [Probe lab]
      -- The same room in no zone gives up after the orphan timeout.
      let (st', _) = conducted kitchen ([(0, MpdPlaying False), (1, req 1 (ReqFollow lab)), (300, HoldAnswered lab (Right ()))] <> drop 4 away)
      path st' `shouldBe` Direct
    it "asks to be held again when its leader came back from a restart" $ do
      let (_, es) = zoned kitchen (kitchenAtHome <> [(5000, PeerProbed lab (view [] Nothing False))])
      last es `shouldBe` [Act (AskHold lab)]
      let (_, es') = zoned kitchen (kitchenAtHome <> [(5000, PeerProbed lab (view [kitchen] Nothing False))])
      last es' `shouldBe` []
    it "follows its leader into another room's group, and back out of it" $ do
      let grouped = kitchenAtHome <> [(5000, PeerProbed lab (view [] (Just livingRoom) False))]
          (st, es) = zoned kitchen grouped
      path st `shouldBe` PeerServer livingRoom
      last es `shouldBe` [Act (AskHold livingRoom), StatusChanged]
      let (st', es') = zoned kitchen (grouped <> [(5300, HoldAnswered livingRoom (Right ())), (9000, Tick), (9050, PeerProbed lab (view [] Nothing False))])
      path st' `shouldBe` PeerServer lab
      last es' `shouldBe` [Act (AskHold lab), StatusChanged]
      -- Meanwhile it keeps an eye on both: the room it plays and its leader.
      [p | p@(Probe _) <- es' !! 6] `shouldBe` [Probe livingRoom, Probe lab]
    it "leads its zone for as long as its leader follows it" $ do
      let (st, es) = zoned kitchen (kitchenAtHome <> [(5000, req 1 (ReqHold lab)), (5500, PlayerAvailable lab), (7000, Tick), (7050, PeerProbed lab (view [] (Just kitchen) False))])
      intent st `shouldBe` Own
      Map.lookup lab (members st) `shouldBe` Just Held
      last es `shouldBe` []
      -- And goes back to following when the leader leads again.
      let (st', _) =
            zoned kitchen (kitchenAtHome <> [(5000, req 1 (ReqHold lab)), (5500, PlayerAvailable lab), (8000, PlayerGone lab), (9000, Tick), (9050, PeerProbed lab (view [] Nothing False))])
      intent st' `shouldBe` Following lab
    it "goes back to itself when asked to leave its zone, and keeps that across restarts" $ do
      let (st, es) = zoned kitchen (kitchenAtHome <> [(1000, req 1 ReqZoneLeave)])
      last es `shouldBe` [Act Hush, Act (AskRelease lab), Act (Route CardDeck False), PersistApart True, ok 1, StatusChanged]
      (path st, apart st) `shouldBe` (Direct, True)
      -- Apart, it is a room like any other: it does not look to the lab,
      -- and a page may send it where it likes.
      let (st', es') = zoned kitchen (kitchenAtHome <> [(1000, req 1 ReqZoneLeave), (3000, Tick), (3001, req 2 (ReqFollow livingRoom))])
      [p | p@(Probe _) <- es' !! 5] `shouldBe` []
      intent st' `shouldBe` Following livingRoom
    it "comes home at once when asked to rejoin" $ do
      let (st, es) = zoned kitchen (kitchenAtHome <> [(1000, req 1 ReqZoneLeave), (2000, req 2 ReqZoneRejoin), (2050, PeerProbed lab (view [] Nothing False))])
      es !! 5 `shouldBe` [PersistApart False, Probe lab, ok 2, StatusChanged]
      (path st, apart st) `shouldBe` (PeerServer lab, False)
    it "is on its own while its leader stands apart, and home again when the leader is back" $ do
      let split = kitchenAtHome <> [(5000, PeerProbed lab (view [] Nothing True))]
          (st, es) = zoned kitchen split
      (path st, leaderApart st, apart st) `shouldBe` (Direct, True, False)
      last es `shouldBe` [Act Hush, Act (AskRelease lab), Act (Route CardDeck False), StatusChanged]
      -- While the zone is split a page may send it elsewhere, and its
      -- leader's being apart does not undo that.
      let (st', _) = zoned kitchen (split <> [(6000, req 1 (ReqFollow livingRoom)), (6300, HoldAnswered livingRoom (Right ())), (7000, PeerProbed lab (view [] Nothing True))])
      intent st' `shouldBe` Following livingRoom
      -- The zone put together again takes it back.
      let (st'', _) = zoned kitchen (split <> [(7000, Tick), (7050, PeerProbed lab (view [] Nothing False))])
      (path st'', leaderApart st'') `shouldBe` (PeerServer lab, False)
    it "is taken by AirPlay like any follower, and is back in its zone after" $ do
      let (st, es) = zoned kitchen (kitchenAtHome <> [(1000, req 1 (ReqInterruptionStarts AirPlay)), (5000, req 2 (ReqInterruptionEnds AirPlay))])
      drop 4 es
        `shouldBe` [ [Act (Route CardAway False), Act (AskSuspend lab), ok 1, StatusChanged]
                   , [Act (Route CardPlayer False), Act (AskHold lab), ok 2, StatusChanged]
                   ]
      path st `shouldBe` PeerServer lab
    it "asked to leave while AirPlay has its speaker, is on its own when AirPlay ends" $ do
      let (st, es) =
            zoned kitchen (kitchenAtHome <> [(1000, req 1 (ReqInterruptionStarts AirPlay)), (2000, req 2 ReqZoneLeave), (5000, req 3 (ReqInterruptionEnds AirPlay))])
      es !! 5 `shouldBe` [Act (AskRelease lab), PersistApart True, ok 2, StatusChanged]
      (path st, intent st) `shouldBe` (Direct, Own)
    it "says no-zone to a room that is declared in none" $ do
      let (_, es) = conducted kitchen [(0, req 1 ReqZoneLeave), (1, req 2 ReqZoneRejoin)]
      es `shouldBe` [[no 1 NoZone], [no 2 NoZone]]

  describe "a zone's leader" $ do
    it "is a room like any other until its followers come to it" $ do
      let (st, es) = zoned lab [(0, MpdPlaying True), (1, Tick)]
      [p | p@(Probe _) <- last es] `shouldBe` []
      path st `shouldBe` Direct
    it "may take its whole zone into another room's group, and bring it back" $ do
      let (st, _) = zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqFollow livingRoom)), (1300, HoldAnswered livingRoom (Right ()))])
      intent st `shouldBe` Following livingRoom
      let (st', _) = zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqFollow livingRoom)), (1300, HoldAnswered livingRoom (Right ())), (5000, req 5 ReqOwn)])
      intent st' `shouldBe` Own
    it "splits its zone by standing apart, and says so in what it tells its followers" $ do
      let (st, es) = zoned lab (labHoldingKitchen <> [(1000, req 4 ReqZoneLeave)])
      last es `shouldBe` [PersistApart True, ok 4, StatusChanged]
      apart st `shouldBe` True
      -- It goes on feeding whoever is still there; they leave by themselves.
      path st `shouldBe` OwnServer

  describe "a renderer for the group" $ do
    it "cuts the room's music at once and puts its own sound on the stream, for every room of the group" $ do
      let (st, es) = zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqRendererStarts AirPlay))])
      last es `shouldBe` [YieldMpd, ServerRenderer True, ok 4, StatusChanged]
      fmap renderedBy (rendering st) `shouldBe` Just AirPlay
      path st `shouldBe` OwnServer
    it "brings the music back where it was cut when it stops" $ do
      let (st, es) = zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqRendererStarts AirPlay)), (1010, MpdPlaying False), (9000, req 5 (ReqRendererEnds AirPlay))])
      last es `shouldBe` [ServerRenderer False, ResumeMpd, ok 5, StatusChanged]
      rendering st `shouldBe` Nothing
    it "leaves a room that was paused paused" $ do
      let (_, es) = zoned lab ([(0, MpdPlaying False), (1, req 1 (ReqHold kitchen)), (500, PlayerAvailable kitchen), (1000, req 4 (ReqRendererStarts AirPlay)), (9000, req 5 (ReqRendererEnds AirPlay))])
      concat (drop 3 es) `shouldNotContain` [YieldMpd]
      concat (drop 3 es) `shouldNotContain` [ResumeMpd]
    it "plays through the room's own speaker from the stream, even with nobody else listening, and gives the card back after" $ do
      let (st, es) = zoned lab [(0, MpdPlaying True), (10, req 1 (ReqRendererStarts AirPlay))]
      last es `shouldBe` [YieldMpd, Act (Route CardPlayer True), Act HoldOwnPlayer, ServerRenderer True, ok 1, SendDelays (Map.fromList [(lab, Millis 0)]), StatusChanged]
      path st `shouldBe` OwnServer
      let (st', es') = zoned lab [(0, MpdPlaying True), (10, req 1 (ReqRendererStarts AirPlay)), (20, MpdPlaying False), (9000, req 2 (ReqRendererEnds AirPlay))]
      last es' `shouldBe` [Act Hush, Act ReleaseOwnPlayer, Act (Route CardDeck False), ServerRenderer False, ResumeMpd, ok 2, StatusChanged]
      path st' `shouldBe` Direct
    it "wins over the room's own music: started under it, the music is paused again" $ do
      let (_, es) = zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqRendererStarts AirPlay)), (1010, MpdPlaying False), (3000, MpdPlaying True)])
      last es `shouldBe` [PauseMpd, StatusChanged]
    it "takes a leader that had gone into another group back to its own zone" $ do
      let (st, es) =
            zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqFollow livingRoom)), (1300, HoldAnswered livingRoom (Right ())), (5000, req 5 (ReqRendererStarts AirPlay))])
      intent st `shouldBe` Own
      last es `shouldContain` [ServerRenderer True, ok 5]
    it "keeps the room where it is: nothing may send it to follow another while it plays" $ do
      let (st, es) = zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqRendererStarts AirPlay)), (2000, req 5 (ReqFollow livingRoom))])
      last es `shouldBe` [no 5 RendererPlaying]
      intent st `shouldBe` Own
    it "is not for a zone's follower, whose speaker is the zone's" $ do
      let (_, es) = zoned kitchen (kitchenAtHome <> [(1000, req 1 (ReqRendererStarts AirPlay))])
      last es `shouldBe` [no 1 InZone]
    it "waits with the music while AirPlay has the room's own speaker, whichever of the two stops first" $ do
      -- The renderer ends first: the music is owed to the interruption.
      let (_, es) =
            zoned lab (labHoldingKitchen <> [(1000, req 4 (ReqRendererStarts AirPlay)), (1010, MpdPlaying False), (2000, req 5 (ReqInterruptionStarts AirPlay)), (3000, req 6 (ReqRendererEnds AirPlay)), (4000, req 7 (ReqInterruptionEnds AirPlay))])
      es !! 6 `shouldNotContain` [ResumeMpd]
      last es `shouldContain` [ResumeMpd]
      -- The interruption ends first: the music is owed to the renderer.
      let (_, es') =
            zoned lab ([(0, MpdPlaying True), (10, req 1 (ReqInterruptionStarts AirPlay)), (20, MpdPlaying False), (1000, req 2 (ReqRendererStarts AirPlay)), (3000, req 3 (ReqInterruptionEnds AirPlay)), (4000, req 4 (ReqRendererEnds AirPlay))])
      es' !! 4 `shouldNotContain` [ResumeMpd]
      last es' `shouldContain` [ResumeMpd]

  describe "every random run" $ do
    it "never leaves a room silent with nobody listening" $
      everyStep $ \s ->
        let st = after' s
         in intent st /= Silent || streaming st || isJust (interruption st)
    it "never follows itself" $
      everyStep $ \s -> currentSource (after' s) =/= Just (self (after' s))
    it "keeps a pending follow and its intent in agreement" $
      everyStep $ \s -> case pendingFollow (after' s) of
        Nothing -> property True
        Just p -> intent (after' s) === Following (pendingTarget p)
    it "answers each request at most once" $
      property $
        forAll genRun $ \r ->
          let replies = [n | s <- runEvents r, Reply (ReplyTo n) _ <- effects s]
           in length replies === Map.size (Map.fromList [(n, ()) | n <- replies])
    it "answers a request in its own step unless it waits on a peer or a player" $
      everyStep $ \s -> case event s of
        Requested (ReplyTo n) rq ->
          let replied = [() | Reply (ReplyTo m) _ <- effects s, m == n]
              waiting = case rq of
                ReqFollow _ -> (pendingFollow (after' s) >>= pendingReply) == Just (ReplyTo n)
                ReqHold f -> case Map.lookup f (members (after' s)) of
                  Just (Joining _ (ReplyTo m)) -> m == n
                  _ -> False
                _ -> False
           in counterexample (show rq) (length replied + (if waiting then 1 else 0) === 1)
        _ -> property True
    it "aligns exactly the rooms in the group" $
      everyStep $ \s ->
        let st = after' s
            ms = focusMembers st
         in Map.keysSet (appliedDelays st) === (if streaming st then ms else mempty)
    it "calibrates only two rooms that are both playing its stream" $
      everyStep $ \s ->
        let st = after' s
         in case calibration st of
              Nothing -> property True
              Just c -> conjoin [calFocus c =/= calRoom c, all (`elem` focusMembers st) [calFocus c, calRoom c] === True]
    it "turns the click track off exactly when a calibration ends" $
      everyStep $ \s ->
        let was = isJust (calibration (before' s))
            is = isJust (calibration (after' s))
            offs = length [() | ServerClicks Nothing <- effects s]
         in offs === (if was && not is then 1 else 0)
    it "puts a room back where it was after an interruption" $
      property $
        forAll genRun $ \r ->
          let steps = runEvents r
              st = if null steps then initialState (runRoom r) else after' (last steps)
              t = if null steps then Instant 0 else now' (last steps)
              (st1, _) = step testConfig t (req 9001 (ReqInterruptionStarts AirPlay)) st
              (st2, _) = step testConfig t (req 9002 (ReqInterruptionEnds AirPlay)) st1
           in not (isInterrupted st) && pendingFollow st == Nothing ==>
                (intent st2, members st2) === (intent st, members st)
    it "puts the renderer's sound on the stream exactly while a renderer plays" $
      everyStep $ \s ->
        let was = isJust (rendering (before' s))
            is = isJust (rendering (after' s))
         in [b | ServerRenderer b <- effects s] === [is | was /= is]
    it "never follows another room while a renderer plays to its own group" $
      everyStep $ \s ->
        let st = after' s
         in not (isJust (rendering st)) || currentSource st == Nothing

  describe "every random run in a zone" $ do
    it "never leaves a room silent with nobody listening" $
      everyZonedStep $ \s ->
        let st = after' s
         in intent st /= Silent || streaming st || isJust (interruption st)
    it "never follows itself" $
      everyZonedStep $ \s -> currentSource (after' s) =/= Just (self (after' s))
    it "answers each request at most once" $
      property $
        forAll genZonedRun $ \r ->
          let replies = [n | s <- runEventsWith zonedConfig r, Reply (ReplyTo n) _ <- effects s]
           in length replies === Map.size (Map.fromList [(n, ()) | n <- replies])
    it "refuses a page that would send a room of the zone elsewhere" $
      everyZonedStep $ \s -> case event s of
        Requested (ReplyTo n) rq
          | atHome zonedConfig (before' s)
          , not (isInterrupted (before' s))
          , rq `elem` (ReqOwn : ReqSilence : map ReqFollow home)
          , rq /= ReqFollow (self (before' s)) ->
              [x | Reply (ReplyTo m) x <- effects s, m == n] === [Left InZone]
        _ -> property True
    it "keeps what it is told to keep exactly when a room leaves its zone or rejoins it" $
      everyZonedStep $ \s ->
        [b | PersistApart b <- effects s] === [apart (after' s) | apart (before' s) /= apart (after' s)]
    it "changes whether a room stands apart only when the room is asked to" $
      everyZonedStep $ \s -> case event s of
        Requested _ ReqZoneLeave -> property True
        Requested _ ReqZoneRejoin -> property True
        _ -> apart (after' s) === apart (before' s)
    it "aligns exactly the rooms in the group" $
      everyZonedStep $ \s ->
        let st = after' s
         in Map.keysSet (appliedDelays st) === (if streaming st then focusMembers st else mempty)
    it "never follows another room while a renderer plays to its own group" $
      everyZonedStep $ \s ->
        let st = after' s
         in not (isJust (rendering st)) || currentSource st == Nothing
  where
    isReply (Reply _ _) = True
    isReply _ = False
    isSuspended (Suspended _) = True
    isSuspended _ = False

everyStep :: Testable p => (Stepped -> p) -> Property
everyStep f = property $ forAll genRun $ \r -> conjoin [counterexample (show s) (f s) | s <- runEvents r]

-- | The same, for the two rooms of the house zone, each with the zone
-- in its configuration.
everyZonedStep :: Testable p => (Stepped -> p) -> Property
everyZonedStep f = property $ forAll genZonedRun $ \r -> conjoin [counterexample (show s) (f s) | s <- runEventsWith zonedConfig r]

-- | A run on the kitchen or the lab, never the living room, which the
-- house zone does not hold.
genZonedRun :: Gen Run
genZonedRun = genRun `suchThat` ((/= livingRoom) . runRoom)