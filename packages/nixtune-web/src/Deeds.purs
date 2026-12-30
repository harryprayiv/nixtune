-- | What the page does when the listener does something: the transport,
-- | the level, the seek bar, a held skip button, and the rows of the
-- | queue and of an open playlist. Each is a rule of Core.step (Flow
-- | says what a rule is written with).
-- |
-- | These were the bodies of Main's handlers, where they read the state,
-- | wrote it, sent to MPD and waited in one breath. Here a wait is a
-- | message that comes back later (`later`), so a rule that used to
-- | loop, like the level's sender or a scrub, is a rule that asks to be
-- | given its own message again.
module Deeds
  ( line
  , transported
  , stationPlayed
  , pathPlayed
  , rowPlayed
  , pathAdded
  , boosted
  , rowRemoved
  , clearPressed
  , clearDue
  , voted
  , loopStepped
  , fadeStop
  , glideStepped
  , curveGrabbed
  , curveMoved
  , curveLetGo
  , modeToggled
  , turnOver
  , faderGrabbed
  , faderMoved
  , faderLetGo
  , faderStepped
  , faderWheeled
  , muteToggled
  , levelDue
  , seekDragged
  , seekCommitted
  , holdBegan
  , scrubDue
  , holdEnded
  , skipPressed
  , rowTicked
  , allTicked
  , ticksCleared
  , tickedRemoved
  , tickedMoved
  , dragMoved
  , rowDropped
  , rowStepped
  , lockToggled
  , barTabSet
  , destSet
  , artMissed
  ) where

import Prelude

import Control.Monad.State (gets)
import Data.Array (any, elem, filter, snoc, (:))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number as Number
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Bucket as Bucket
import Party as Party
import Flow (Command(..), Flow, Msg(..), change, emit, fault, later, send, sendList, showMode, soft, toDeck, touchPlaylist, touchQueue)
import Fader as Fader
import Glides (nextGlide)
import Loop as Loop
import Mpd (PlayState(..))
import Mpd as Mpd
import Playlists as Playlists
import RowOps (renumbered, shown, without)
import Rows as Rows
import Types (BarTab, Conn(..), Dest(..), Req(..), Role(..), clearConfirmMs, holdDelayMs, holdEveryMs, holdFastAfter, holdMostSteps, holdStep, holdStepFast, kissFades, kissStop, maxVolumeOf, shownVolume, stickerName, unmuteFloor, vetoLimit, vetoName, volumeSendMs, votersAgainst)

fire :: String -> Flow Unit
fire = send Cmd RFire

-- ---------------------------------------------------------------------
-- The transport and the queue's buttons

line :: String -> Flow Unit
line = fire

-- | Play, pause and anything else that changes what is audible: a cut,
-- | which the deck runs in silence (Flow.soft).
transported :: String -> Flow Unit
transported c = soft [ c ]

stationPlayed :: String -> Flow Unit
stationPlayed url = soft [ "clear", "add " <> Mpd.quote url, "play" ]

pathPlayed :: String -> Flow Unit
pathPlayed p = soft [ "clear", "add " <> Mpd.quote p, "play" ]

rowPlayed :: Int -> Flow Unit
rowPlayed n = soft [ "play " <> show n ]

-- | A folder or file, added to the queue or to the playlist chosen in
-- | "Add to".
pathAdded :: String -> Flow Unit
pathAdded p = do
  st <- gets _.state
  let
    -- A guest's request in party mode goes next, behind the requests
    -- already waiting (Party), and not a second time.
    request = if Party.requestsNext st then Party.place st else Nothing
    twice = isJust request && Party.comingUp st p
    -- And comes out of this browser's allowance, where the host sets
    -- one. A request that is not made costs nothing.
    wait = Party.askWait st
    spent = do
      c <- st.caps
      if Party.limited st then Bucket.spend c.requestLimit c.requestRefill st.nowMs st.asks else Nothing
  if twice then change _ { libNote = Just (Mpd.basename p <> " is already coming up.") }
  else if wait > 0.0 then change _ { libNote = Just ("You can ask for another track in " <> Party.minutes wait <> ".") }
  else do
    case st.dest, request of
      -- Host only: a guest has no "Add to" select and no playlists.
      ToPlaylist n, _ | st.role == Host -> do
        fire ("playlistadd " <> Mpd.quote n <> " " <> Mpd.quote p)
        change _ { libNote = Just ("Added " <> Mpd.basename p <> " to the playlist " <> n <> ".") }
      _, Just at -> sendList Cmd (Party.commands st p at)
      _, Nothing -> fire ("add " <> Mpd.quote p)
    for_ spent \left -> do
      change _ { asks = left }
      emit (SaveAllowances left st.boosts)
    when (st.role == Guest) do
      -- Attribution, on the file itself. For a folder MPD has no single
      -- URI to sticker, so a folder appended by a guest is unattributed.
      fire ("sticker set song " <> Mpd.quote p <> " " <> stickerName <> " " <> Mpd.quote st.nickname)
      change \s -> s { addedBy = (Tuple p st.nickname) : s.addedBy }
      -- The one transport command a guest can cause: a silent player
      -- starts when a guest adds something to it.
      when (st.status.state == Stopped) (soft [ "play" ])

-- | A guest's boost of a queued track: it plays next. It comes out of
-- | this browser's boosts; with none left the guest is told how long
-- | until there is one. The track is signed as that guest's request, so
-- | requests made after it go behind it and not in front (Party.place).
boosted :: String -> Int -> Flow Unit
boosted file id = do
  st <- gets _.state
  when (Party.boostOn st) do
    let wait = Party.boostWait st
    if wait > 0.0 then fault ("You can boost another track in " <> Party.minutes wait <> ".")
    else case st.caps >>= \c -> Bucket.spend c.boostLimit c.boostRefill st.nowMs st.boosts of
      Nothing -> pure unit
      Just left -> do
        sendList Cmd (Party.boostCommands st id)
        fire ("sticker set song " <> Mpd.quote file <> " " <> stickerName <> " " <> Mpd.quote st.nickname)
        change \s -> s { boosts = left, addedBy = (Tuple file st.nickname) : filter (\(Tuple u _) -> u /= file) s.addedBy }
        emit (SaveAllowances st.asks left)

-- | A row of the queue removed, by its index on the page. The row
-- | leaves the page at once and MPD is told to delete that song by its
-- | id, which names the same queue entry whatever has moved since the
-- | page last read the queue. Deleting by position was a count taken
-- | from a list that the delete before it had already shortened.
rowRemoved :: Int -> Flow Unit
rowRemoved i = do
  st <- gets _.state
  -- The ticks were of places, and every place after this one moves.
  ticksCleared
  for_ (Array.index st.queue i) \song -> do
    change \s -> s
      { queue = renumbered (fromMaybe s.queue (Array.deleteAt i s.queue))
      , status = s.status { queueLength = max 0 (s.status.queueLength - 1) }
      }
    touchQueue
    let
      l = case song.id of
        Just id -> "deleteid " <> show id
        Nothing -> "delete " <> show (fromMaybe i song.pos)
    -- Removing the track that is playing cuts it off, so that one
    -- removal is eased. The rest change nothing anyone can hear.
    if song.pos == st.status.song && st.status.state == Playing then soft [ l ]
    else fire l

-- | Clear takes two presses. The first arms it for clearConfirmMs.
clearPressed :: Flow Unit
clearPressed = do
  st <- gets _.state
  case st.clearArmed of
    Just _ -> do
      change _ { clearArmed = Nothing }
      soft [ "clear" ]
    Nothing -> do
      let
        press = st.clearTick + 1
      change _ { clearArmed = Just press, clearTick = press }
      later (round clearConfirmMs) (ClearDue press)

-- | The wait is over, unless a later press armed it again.
clearDue :: Int -> Flow Unit
clearDue press = do
  armed <- gets _.state.clearArmed
  when (armed == Just press) (change _ { clearArmed = Nothing })

-- | A vote against a track. The tally is a sticker on the file, holding
-- | the nicknames of who voted. The vote that reaches the limit removes
-- | the track, by id rather than by position so a racing removal cannot
-- | take the wrong one, and clears the tally so the track does not
-- | arrive pre-vetoed if somebody queues it again.
voted :: String -> Maybe Int -> Flow Unit
voted uri songId = do
  st <- gets _.state
  let
    voters = votersAgainst st uri
    me = st.nickname
    updated = if elem me voters then voters else snoc voters me
  when (not (elem me voters)) do
    fire ("sticker set song " <> Mpd.quote uri <> " " <> vetoName <> " " <> Mpd.quote (joinWith "," updated))
    change \s -> s { vetoes = (Tuple uri (joinWith "," updated)) : filter (\(Tuple u _) -> u /= uri) s.vetoes }
  when (Array.length updated >= vetoLimit st) do
    -- Every copy of this track goes, because the tally is per URI and
    -- leaving a second copy queued would make the vote meaningless.
    for_ (filter (\q -> q.file == uri) st.queue) \q ->
      for_ q.id \i -> fire ("deleteid " <> show i)
    for_ songId \i -> when (not (any (\q -> q.file == uri) st.queue)) (fire ("deleteid " <> show i))
    fire ("sticker delete song " <> Mpd.quote uri <> " " <> vetoName)
    change \s -> s { vetoes = filter (\(Tuple u _) -> u /= uri) s.vetoes }

-- ---------------------------------------------------------------------
-- The loop button

-- | The next of the loop's four settings, both of MPD's switches at
-- | once, as one command list. Neither changes what is audible at the
-- | moment it is pressed, so it goes to MPD as it is.
loopStepped :: Flow Unit
loopStepped = do
  st <- gets _.state
  sendList Cmd (Loop.commands (Loop.next (Loop.loopOf st.status)))

-- ---------------------------------------------------------------------
-- Kissaten mode

-- | The crossfade put on one of its stops. It is sent to the deck as it
-- | is made, so the next crossfade already has it. The deck keeps it and
-- | tells every page. A stop it does not have is nothing, and so is the
-- | stop it is already on.
fadeStop :: Int -> Flow Unit
fadeStop stop = for_ (Array.index kissFades stop) \v -> do
  was <- gets _.state.kiss.fade
  when (v /= was) do
    change \s -> s { kiss = s.kiss { fade = v } }
    toDeck ("fade " <> show v)

-- | The next glide, and round to the first.
glideStepped :: Flow Unit
glideStepped = do
  change \s -> s { kiss = s.kiss { glide = nextGlide s.kiss.glide } }
  glide <- gets _.state.kiss.glide
  toDeck ("glide " <> glide)

-- | The fade window, pressed. Nothing changes yet: a press that is let
-- | go where it went down is a click, and a click steps the glide.
curveGrabbed :: Number -> Flow Unit
curveGrabbed x = change \s -> s { curve = Just { x, from: kissStop s.kiss.fade, moved: false } }

-- | Dragged sideways: the crossfade follows, a stop at a time, by how
-- | far the pointer has gone since the press (Fader.stopAfter). A
-- | movement under half a stop is still a press.
curveMoved :: Number -> Flow Unit
curveMoved x = do
  st <- gets _.state
  for_ st.curve \c -> do
    let
      dx = x - c.x
      moved = c.moved || dx >= Fader.stopPx / 2.0 || dx <= negate (Fader.stopPx / 2.0)
    when (moved && not c.moved) (change _ { curve = Just c { moved = true } })
    when moved (fadeStop (Fader.stopAfter c.from dx (Array.length kissFades)))

-- | Let go: a press that never moved steps the glide.
curveLetGo :: Flow Unit
curveLetGo = do
  st <- gets _.state
  for_ st.curve \c -> do
    change _ { curve = Nothing }
    unless c.moved glideStepped

-- | The deck holds the mode, so the switch asks it and the bar changes
-- | when the deck says so, on every page at once. A host with no deck
-- | (the null output) has nothing to fade, and the switch changes only
-- | how this page adds from the library.
modeToggled :: Flow Unit
modeToggled = do
  st <- gets _.state
  case st.deck of
    Just k | k.ready -> toDeck ("kissaten " <> (if st.albumMode then "0" else "1"))
    _ -> showMode (not st.albumMode)

-- | The change of track is over, unless a later one has replaced it.
turnOver :: Int -> Flow Unit
turnOver key = do
  now <- gets _.state.morph
  when (map _.key now == Just key) (change _ { morph = Nothing })

-- ---------------------------------------------------------------------
-- The level
--
-- The page does not move the level. A press or a drag names where the
-- level should be, and the deck on the player moves there by itself:
-- promptly, or in Kissaten mode along the glide chosen on the bar
-- (sneak, straight, ease, settle, linger; Glides), so that a fast or
-- erratic hand produces the change in the room that was chosen
-- (packages/nixtune-deck). Doing it on the player means the motion does
-- not depend on this page's timers or on the wifi, and it finishes if
-- the phone is locked half way. A level set from Home Assistant or any
-- other MPD client moves the same way, through the deck's Conductor.
--
-- What the page shows is two things. The cap is where the hand put it.
-- The lit part of the wedge is where the deck says the level is, so the
-- light is seen trailing the cap and catching up. The deck adopts a
-- level somebody else set (AirPlay, a knob) once it is still, so that
-- shows up here too.
--
-- The fader moves by how far it is dragged and never to where it is
-- touched, and its travel is in decibels under the host's ceiling
-- (Fader says why). A drag reports every pixel, so the level named is
-- held as a draft and a sender passes the newest on at most every
-- volumeSendMs.
-- It stops once the level last sent is the level last named, so the
-- last position of a drag is always the one the player is left with.
-- The draft stands until the level is reported back (Heard: the deck's
-- level line, and the status reply).

-- | Name a level.
nameLevel :: Int -> Flow Unit
nameLevel v = do
  change _ { volDraft = Just v }
  busy <- gets _.state.volSending
  unless busy do
    change _ { volSending = true, volSent = Nothing }
    levelDue

-- | The sender's turn: pass the newest level on and come back, or stop.
levelDue :: Flow Unit
levelDue = do
  st <- gets _.state
  case st.volDraft of
    Just target | st.volSending && st.volSent /= Just target -> do
      writeLevel target
      change _ { volSent = Just target }
      later (round volumeSendMs) LevelDue
    _ -> when st.volSending (change _ { volSending = false })

-- | One level, to whichever thing on this host can apply it.
writeLevel :: Int -> Flow Unit
writeLevel v = do
  st <- gets _.state
  case st.deck of
    Just k | k.ready -> toDeck ("level " <> show v)
    _ -> case st.caps >>= _.volumePath of
      -- A host with a deck and no connection to it says so and writes
      -- nothing. Falling back to setvol here would mute the card, which
      -- is one of the reasons the deck exists (nixtune.allium decision
      -- 14).
      Just _ -> change _ { error = Just "The player's level control is not reachable; the level was not changed." }
      -- No deck means no sound output on this host (the null profile),
      -- so there is nothing in the room to protect.
      Nothing -> fire ("setvol " <> show v)

-- | The fader, pressed. Nothing is named until it moves: the drag
-- | starts from where the level is, wherever on the fader the press
-- | landed.
faderGrabbed :: Number -> Number -> Flow Unit
faderGrabbed x width = do
  st <- gets _.state
  for_ (shownVolume st) \v ->
    change _ { fader = Just { x, at: Fader.positionOf (maxVolumeOf st) v, width } }

-- | Dragged: the level follows by how far the pointer has gone since
-- | it was last read, a quarter as far with fine on. Taken from the
-- | pointer's last place rather than from the press, so switching fine
-- | on or off part way does not jump.
faderMoved :: Number -> Boolean -> Flow Unit
faderMoved x fine = do
  st <- gets _.state
  for_ st.fader \f -> do
    let
      at = Fader.dragged f.at (x - f.x) f.width fine
      top = maxVolumeOf st
      v = Fader.levelAt top at
    change _ { fader = Just f { x = x, at = at } }
    when (Just v /= shownVolume st) do
      change _ { volBeforeMute = Nothing }
      nameLevel v

faderLetGo :: Flow Unit
faderLetGo = change _ { fader = Nothing }

-- | A notch of a wheel or an arrow key: one step of Fader.stepDb.
-- | From silence the first step up is the fader's floor.
faderStepped :: Int -> Flow Unit
faderStepped dir = do
  st <- gets _.state
  for_ (shownVolume st) \now -> do
    let
      top = maxVolumeOf st
      v = if now <= 0 then (if dir > 0 then Fader.floorOf top else 0) else Fader.stepped top dir now
    when (v /= now) do
      change _ { volBeforeMute = Nothing }
      nameLevel v

-- | Scrolled over: a step for every Fader.wheelPx scrolled, the rest
-- | kept for the next. A mouse's notch is one step; a trackpad's long
-- | flick is a few, not dozens.
faderWheeled :: Number -> Flow Unit
faderWheeled px = do
  st <- gets _.state
  let
    total = st.wheelPx + px
    steps = Int.trunc (total / Fader.wheelPx)
  change _ { wheelPx = total - toNumber steps * Fader.wheelPx }
  when (steps /= 0) do
    for_ (Array.range 1 (if steps > 0 then steps else negate steps)) \_ ->
      faderStepped (if steps > 0 then 1 else -1)

muteToggled :: Flow Unit
muteToggled = do
  st <- gets _.state
  for_ (shownVolume st) \now ->
    if now > 0 then do
      change _ { volBeforeMute = Just now }
      nameLevel 0
    else do
      -- Always restores to something audible. A player left silent with
      -- no earlier level remembered comes back at unmuteFloor.
      let
        top = maxVolumeOf st
        back = clamp (Fader.floorOf top) top (fromMaybe unmuteFloor st.volBeforeMute)
      change _ { volBeforeMute = Nothing }
      nameLevel back

-- ---------------------------------------------------------------------
-- The seek bar, and a skip button held down

seekDragged :: String -> Flow Unit
seekDragged raw = for_ (Number.fromString raw) \t -> change _ { seekDraft = Just t }

-- | A seek is a cut from one place in the waveform to another.
seekCommitted :: String -> Flow Unit
seekCommitted raw = for_ (Number.fromString raw) \t -> do
  change \st -> st { seekDraft = Nothing, status = st.status { elapsed = t } }
  soft [ "seekcur " <> show t ]

-- | Previous or next, pressed. Nothing happens yet: a release inside
-- | holdDelayMs is a skip (skipPressed), and a press that lasts longer
-- | starts to scrub.
holdBegan :: Int -> Flow Unit
holdBegan dir = do
  press <- gets (\r -> r.state.holdTick + 1)
  change _ { holdTick = press, hold = Just { dir, press, seeking: false, steps: 0 }, swallow = false }
  later (round holdDelayMs) (ScrubDue press)

-- | One step of a scrub, if the press it belongs to is still down. A
-- | scrub is a run of cuts, several a second. It is done in silence:
-- | the first step tells the deck to hold the level down after its
-- | cuts, every step is a cut, and the release lets the level come back
-- | (holdEnded).
scrubDue :: Int -> Flow Unit
scrubDue press = do
  st <- gets _.state
  for_ st.hold \h -> when (h.press == press) do
    let
      seekable = st.status.duration > 0.0 && st.status.state /= Stopped
      by = (if h.steps >= holdFastAfter then holdStepFast else holdStep) * toNumber h.dir
      last = max 0.0 (st.status.duration - 1.0)
      to = clamp 0.0 last (st.status.elapsed + by)
      -- A scrub that has reached the end it is heading for has nowhere
      -- to go, and one that has gone on for holdMostSteps is one whose
      -- release was lost (a phone that dropped the touch). Either ends
      -- as a release would, so a scrub always ends.
      atEnd = if h.dir > 0 then st.status.elapsed >= last else st.status.elapsed <= 0.0
      over = atEnd || h.steps >= holdMostSteps
    if seekable && not over then do
      change \s -> s
        { hold = Just (h { seeking = true, steps = h.steps + 1 })
        , status = s.status { elapsed = to }
        }
      when (h.steps == 0) (toDeck "hold")
      soft [ "seekcur " <> show to ]
      later (round holdEveryMs) (ScrubDue press)
    else when h.seeking holdEnded

-- | Released, or the pointer left the button. The release of a press
-- | that scrubbed is followed by a click, which must not also skip. The
-- | scrub was silent: land where it stopped, and let the deck bring the
-- | level back once MPD is playing from there.
holdEnded :: Flow Unit
holdEnded = do
  st <- gets _.state
  for_ st.hold \h -> do
    change _ { hold = Nothing, swallow = h.seeking }
    when h.seeking do
      soft [ "seekcur " <> show st.status.elapsed ]
      toDeck "release"

skipPressed :: Int -> Flow Unit
skipPressed dir = do
  st <- gets _.state
  if st.swallow then change _ { swallow = false }
  else soft [ if dir < 0 then "previous" else "next" ]

-- ---------------------------------------------------------------------
-- Rows of the queue, or of the playlist open for editing
--
-- The page shows a move or a removal at once and tells MPD in the same
-- step, so a row stays where it was put and does not spring back for
-- the moment MPD takes to report the new order. MPD's own order then
-- replaces the page's.

-- | A click on a row's box or its body.
rowTicked :: Int -> Boolean -> Flow Unit
rowTicked row shift = change \st ->
  let
    next = Rows.picking shift st.rowAnchor row st.rowPicks
  in
    st { rowPicks = next.picks, rowAnchor = next.anchor }

allTicked :: Flow Unit
allTicked = change \st -> st { rowPicks = if shown st <= 0 then [] else Array.range 0 (shown st - 1), rowAnchor = Just 0 }

ticksCleared :: Flow Unit
ticksCleared = do
  st <- gets _.state
  unless (Array.null st.rowPicks && st.rowAnchor == Nothing) (change _ { rowPicks = [], rowAnchor = Nothing })

-- | The ticked rows, removed. In the queue each goes by its song id,
-- | which names the same entry whatever has moved; with the lock on,
-- | the row that is playing stays. In a playlist they go by position,
-- | last first, so no removal moves a row still to be removed.
tickedRemoved :: Flow Unit
tickedRemoved = do
  st <- gets _.state
  case Playlists.editing st of
    Just name -> do
      change \s -> s { plSongs = without st.rowPicks s.plSongs }
      touchPlaylist
      sendList Cmd (map (\i -> "playlistdelete " <> Mpd.quote name <> " " <> show i) (Array.reverse st.rowPicks))
    Nothing -> do
      let
        playing i = (Array.index st.queue i >>= _.pos) == st.status.song && st.status.song /= Nothing
        going = filter (\i -> not (st.locked && playing i)) st.rowPicks
        lines = Array.mapMaybe (\i -> Array.index st.queue i >>= _.id <#> \id -> "deleteid " <> show id) going
        cuts = any playing going && st.status.state == Playing
      change \s -> s
        { queue = renumbered (without going s.queue)
        , status = s.status { queueLength = max 0 (s.status.queueLength - Array.length going) }
        }
      touchQueue
      -- Removing the track that is playing cuts it off, so that list
      -- goes through the ease (Flow.soft).
      if cuts then soft lines else sendList Cmd lines
  ticksCleared

-- | The ticked rows moved as one block (Rows.slotFor says where).
tickedMoved :: Int -> Flow Unit
tickedMoved code = do
  st <- gets _.state
  let
    playing = case Playlists.editing st of
      Just _ -> Nothing
      Nothing -> st.status.song
  unless (Array.null st.rowPicks) $
    arrange (Rows.slotFor code playing (shown st) st.rowPicks)

-- | Put the ticked block after the first k rows that are not ticked. A
-- | block moves as a list of single moves in one MPD command list,
-- | which MPD applies as a unit and reports as one change.
arrange :: Int -> Flow Unit
arrange k = do
  st <- gets _.state
  let
    want = Rows.placedAt (shown st) st.rowPicks k
    moves = Rows.steps want
    picks = if Array.null st.rowPicks then [] else Array.range k (k + Array.length st.rowPicks - 1)

    reordered :: forall a. Array a -> Array a
    reordered xs = Array.mapMaybe (\i -> Array.index xs i) want
  unless (Array.null moves) do
    case Playlists.editing st of
      Just name -> do
        change \s -> s { plSongs = reordered s.plSongs }
        touchPlaylist
        sendList Cmd (map (\m -> "playlistmove " <> Mpd.quote name <> " " <> show m.from <> " " <> show m.to) moves)
      Nothing -> do
        change \s -> s { queue = renumbered (reordered s.queue) }
        touchQueue
        sendList Cmd (map (\m -> "move " <> show m.from <> " " <> show m.to) moves)
    change _ { rowPicks = picks, rowAnchor = Array.head picks }

-- | The pointer moved while a row is held.
dragMoved :: Number -> Flow Unit
dragMoved y = change \st -> st { drag = map (_ { y = y }) st.drag }

-- | A held row was let go: where it was taken from, and the place it
-- | was over. A ticked row takes the other ticked rows with it.
rowDropped :: Int -> Int -> Flow Unit
rowDropped from to = do
  change _ { drag = Nothing }
  st <- gets _.state
  if Array.length st.rowPicks > 1 && elem from st.rowPicks then
    arrange (Rows.slotAfterDrag from to (shown st) st.rowPicks)
  else do
    -- A single row moved: the ticks were of places, and the places
    -- have shifted under them.
    when (from /= to) ticksCleared
    moveRow from to

-- | A row stepped one place by an arrow key on its handle: where it
-- | is, and where it is to go. Nothing happens off either end.
rowStepped :: Int -> Int -> Flow Unit
rowStepped pos to = do
  n <- gets (shown <<< _.state)
  when (to >= 0 && to < n && to /= pos) do
    ticksCleared
    st <- gets _.state
    case Playlists.editing st of
      Just _ -> moveRow pos to
      -- By MPD's own positions, and not shown until MPD reports it: a
      -- key repeats, and each step names the place the last one made.
      Nothing -> fire ("move " <> show pos <> " " <> show to)

-- | One row to another place, shown at once.
moveRow :: Int -> Int -> Flow Unit
moveRow from to = when (from /= to) do
  st <- gets _.state
  case Playlists.editing st of
    Just name -> do
      change \s -> s { plSongs = Playlists.moved from to s.plSongs }
      touchPlaylist
      fire ("playlistmove " <> Mpd.quote name <> " " <> show from <> " " <> show to)
    Nothing -> do
      let
        at j = fromMaybe j (Array.index st.queue j >>= _.pos)
      change \s -> s { queue = renumbered (Playlists.moved from to s.queue) }
      touchQueue
      fire ("move " <> show (at from) <> " " <> show (at to))

-- ---------------------------------------------------------------------
-- Small switches

-- | The lock on what is playing (Lock). It is this browser's own and
-- | is kept between visits.
lockToggled :: Flow Unit
lockToggled = do
  change \s -> s { locked = not s.locked }
  locked <- gets _.state.locked
  emit (SaveLock locked)

barTabSet :: BarTab -> Flow Unit
barTabSet t = change _ { barTab = t }

destSet :: String -> Flow Unit
destSet raw = change _ { dest = if raw == "" then ToQueue else ToPlaylist raw, libNote = Nothing }

-- | The cover was not where it was looked for; the next place is tried.
artMissed :: Flow Unit
artMissed = change \st -> st { artTry = st.artTry + 1 }
