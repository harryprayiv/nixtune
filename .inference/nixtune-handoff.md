# nixtune handoff, evening of 2026-12-30

This is written for the next working session, which starts with no memory of this one. It says what exists, what has been seen working and by whom, what is still open, and what the karaoke page is going to be.

## 1. Where the code is

The nixtune repository is `~/git/nixtune` on winsmuth, pushed to `github:harryprayiv/nixtune`. The fleet is `~/neoblade-config`, which takes nixtune as a flake input and is updated with `nix flake update nixtune`.

Nothing in this session was pushed or committed by the assistant. Every change was delivered as a patch file or a full file and applied by Harry. That rule stands.

All patches from this session are against nixtune `main` at `fb36d9e` and apply in the order below. The count in brackets is what `grep -c "^diff --git" FILE` must print.

1. `nixtune-room-port.patch`
2. `nixtune-room-port-fix.patch`
3. `nixtune-tests-no-warnings.patch`
4. `nixtune-streamspec-head.patch`
5. `nixtune-listenbrainz.patch`
6. `nixtune-lyrics.patch`
7. `nixtune-seen-on-labtunes.patch` (spec only)
8. `nixtune-party-requests.patch`
9. `nixtune-party-allowance.patch`
10. `nixtune-tls-and-quiet-start.patch`
11. `nixtune-listenbrainz-account.patch` [3]
12. `nixtune-timeline-restart-journal.patch` [4]
13. `nixtune-restart-tells-players.patch` [2]
14. `nixtune-group-stream-rules.patch` [10]
15. `nixtune-library-index.patch` [7]
16. `nixtune-index-scan-from-rooms.patch` [4]
17. `nixtune-index-ready-before-rescan.patch` [2]
18. `nixtune-index-seen-on-blade.patch` [2]

`nixtune-send-ahead-follows-link.patch` was withdrawn and must not be applied. It moved a playing timeline without telling the players.

Patches 1 to 17 are believed applied in Harry's tree. Patch 18 was sent with the instruction to hold it until blade's first walk had finished, and whether it has been applied since is not known. The first thing to do next session is to ask for `git -C ~/git/nixtune log --oneline -5` and `git -C ~/git/nixtune status --short`, and work from what they show.

In neoblade-config, two files were delivered whole: `hosts/blade.nix` (the index on blade, its firewall rule, its place in the persistence manifest) and `modules/system/player.nix` (the rooms are pointed at the catalog's row for their index). `hosts/blade.nix` is deployed. Whether `player.nix` has been deployed to the rooms was not said in so many words; Harry reported "everything else is working well" at 20:29.

## 2. Tally of what was asked for

### Built, and seen working on Harry's machines

- **Zones.** Two rooms as one zone with a leader, the zone's own AirPlay receiver, lead, release, leave and rejoin.
- **ListenBrainz scrobbling.** labtunes journaled listens accepted by ListenBrainz. Open: Harry did not see them on his profile. Patch 11 makes the scrobbler journal which account the token belongs to at start ("sending as the ListenBrainz user NAME"). That line has not been reported back.
- **Lyrics from LRCLIB.** The fetcher kept lyrics on labtunes. The page shows them only on screens 64rem wide and up. The assistant has not seen the page's lyrics view in a browser.
- **The library index on blade.** blade runs one MPD that plays nothing and keeps the database. Its first walk ran at about 1,500 tracks a minute. The race at start (rescan asked before the socket existed) was seen on blade and fixed by patch 17, and the fix was seen working there.

### Built, compiled and unit tested, not confirmed in use

- **Party mode.** Requests go in after the playing track, each device has an allowance of requests (10, one back every 2 minutes) and of boosts (1, one back every 20 minutes), and a "Next" button boosts a request. Known gaps: the bulk add routes go around placement and allowance, and the page of a room that follows another was not considered.
- **Send-ahead that follows the link (patch 14).** The lab times each player's link once a second and, when a link has needed more than the stream is ahead by, starts the stream again further ahead and tells every player. Whether this stopped the kitchen's stutter while it follows labtunes was never reported. What Harry did report is that with the kitchen leading, labtunes lines up fine.
- **TLS on the page.** Options for a certificate and key and a second listener. No tooling for Harry's own certificate authority has been built.
- **YouTube downloads on a room that uses the index (patch 16).** Tested against two real MPDs and the built Conductor in the sandbox. Not tried on the kitchen.

### Not started

- **Chirp calibration from the phone's microphone.** Needs the page over HTTPS with a certificate from Harry's own authority, and a small piece of hand-written JavaScript for microphone capture, which Harry has been told about.
- **Rooms as Music Assistant Sendspin players, giving up the sound gracefully as they do for AirPlay.** Waits on Harry installing Music Assistant in his Home Assistant. Needed from him then: its address and version.
- **The Home Assistant prompt about keys.** Harry was asked for the prompt's exact wording and has not sent it. The multiroom keys in `secrets/<row>-multiroom.yaml` must not be pasted into Home Assistant or Music Assistant and must not be regenerated: `nixtune-room keys` re-keys every room.
- **Karaoke page with a gong.** Asked for at 20:29. Section 4.

### Put off by Harry

- **Queue transfer.** He wants to think about it more.

Older wishes from before this session (the USB stick for the car, the HDMI display on labtunes, the nightstand receiver, the Deku rewrite of the page) are not tallied here.

## 3. Open problems

- **The kitchen following labtunes.** Unresolved as far as anything reported shows. Every measurement pointed at the kitchen's wifi link: round trips of 290 to 644 ms seen by the lab, 1 to 3 percent loss, signal 55 on `PissiNet-5G`. The kitchen's processor was idle and the two clocks were within 5 ms. Wifi power saving on the Pi was checked at 22:41 and is off (`iw dev wld0 get power_save` printed `Power save: off`), so it is not the cause. With the kitchen leading, labtunes lines up fine, and that is how Harry runs it for now. Why the link is slow toward the kitchen in particular is not known.
- **Why the kitchen's own database stopped at 46,198 of 90,528 tracks.** Never found. The explanation given at the time (MPD saves nothing until a walk ends) was shown wrong on blade for a clean stop. The index makes it moot for the rooms.
- **`stats` on the index does not move during a walk.** It is computed once and held until the walk ends. `mpc -h blade.lan -p 6602 listall | wc -l` is the live count.
- **`volume: n/a` in the status on port 6600.** Was there before this session. Not looked at.
- **At boot the player's start step runs before the coordinator's socket exists.** An uncaught exception in the journal, then it recovers. Was there before this session.
- **Calibration clicks that arrive late restart the stream without telling the players.** Known, not fixed.
- **The first stream to a room whose link has never been timed starts 250 ms ahead.**
- **The assistant never read the whole of the zones change to the coordinator.**

## 4. The karaoke page with a gong

Not built. This section is the design the build starts from. Harry answered the four open decisions at 22:41 and they are written in below.

### What it is taken to mean

A view on the guest page, for phones and for a big screen, that shows the playing song's synced lyrics large: the line being sung, the line after it, and who asked for the song. The lyrics are the ones the lyrics fetcher already keeps. The original recording plays as it is, vocals included.

Every guest page has a gong button and a save button. A device has one vote per song, a gong or a save, and can change it while the song plays. A save cancels a gong. When the gongs left over after the saves reach a share of the phones connected, the room ends the song with the deck's normal fade and goes to the next track. The host page can spare the song, which protects it until it ends. Every page shows where the vote stands. There is no gong sound in the first version.

### Where the votes are counted

In the deck, not in the pages. If each page counted and skipped by itself, two pages seeing the last vote at the same moment would both skip, and the room would lose two songs. The deck is the one program that already decides what is audible, and every page already has a line open to it.

The pages' protocol gets these lines:

- A guest page says `here WHO` when it connects, where WHO is the device's id (the one the party allowance already keeps in the browser). That is how the deck knows how many phones are present. A host page and a big screen showing the lyrics do not say it, so they are not counted.
- A page says `gong WHO` or `save WHO`.
- The host page says `spare`.
- The deck says `gongs ID GONGS SAVES NEED SPARED`: the song id, the devices gonging it, the devices saving it, how many gongs over the saves it takes, and 1 if the host has spared it.

### The rules, to be written into the spec before any code

- `PhonePresent`: a device is present from its `here` until its last connection closes. Two tabs on one phone are one device.
- `VoteCast`: a gong or a save for the playing song from a present device sets that device's vote, replacing the one it had. A vote when nothing from the queue is playing (radio, AirPlay, a followed room's stream) is refused with a reason.
- `VotesResetWithTheSong`: when the playing song changes, there are no votes and the song is not spared.
- `GongsNeeded`: the number needed is the share of the phones present, rounded up, and never under 2, so one guest alone cannot end a song. It is worked out again whenever a phone arrives or leaves.
- `SongGonged`: when the gongs less the saves reach the number needed, the song has played for the grace time and the host has not spared it, the deck runs `next` as one cut, with the same fade a skip gets. Once per song.
- `HostSpares`: after `spare` the song plays to its end whatever the votes. Votes are still counted and shown.
- `GraceBeforeAGong`: votes cast in the first seconds count, but the song is not ended until the grace time is up.
- Invariant `OneVotePerDevicePerSong`.
- Invariant `OnlyTheDeckEndsAGongedSong`: no page sends `next` on account of gongs.
- Invariant `SparedSongIsNeverGonged`.

### Proposed options

- `services.nixtune.party.gong.enable`, default off.
- `services.nixtune.party.gong.share`, the share of the phones present whose gongs, over the saves, end a song. Default one half.
- `services.nixtune.party.gong.graceSeconds`, default 20.

### Files it will touch

- Deck: `Requests.hs` (the `gong` line), `Engine.hs` (the count beside the playing song, in `asked`, ending the song through `cut`), a small pure module for the count with its own test file, `Run.hs` for the two settings.
- Page: a `Karaoke` view module, the deck line parsed where `settings`, `level` and `voices` are, the gong button on the guest page, CSS for the big lyric lines.
- Nix: the three options in `nix/module`, passed to the deck and to the page's capabilities.
- Spec: `nixtune-deck.allium` and `nixtune-page.allium`, rules first.

### What Harry decided, 2026-12-30 22:41

1. The number of gongs is a share of the phones connected, not a fixed number.
2. Silent in the first version.
3. Vocals: he wants to try finding an instrumental version on YouTube and pairing it with the track. See "Instrumentals" below. The first version plays the track as it is.
4. The host page can save a song, and so can positive votes from guests.

### Instrumentals, after the first version

The idea is to search YouTube for an instrumental or karaoke version of a track, download it with the helper that already fetches YouTube links, and play it in place of the original while the karaoke view is up.

What has to be true for it to work: the lyrics from LRCLIB are timed to the original recording, so an instrumental only fits them if it is the same recording without the voice, the same length to within a second or two. A karaoke re-recording at another tempo or with another intro shows the lines at the wrong time. So a pairing is accepted by length, and a pairing that fails the length test is offered to the host as "plays, but the lines will not follow" or dropped.

What is not known yet and has to be tried before any design: how often a search finds a true instrumental for the music in this library, and whether the helper's link rules (it accepts only links pasted by a person, never a search) should be widened for this. That second point is a change to a safety rule in `youtube.nix` and is Harry's to decide.

### Not in the first version

- A sign-up list of singers apart from the request queue. The request's nickname is shown as the singer.
- Gongs across a zone. The first version counts on the room whose queue is playing. A guest on the page of a following room is the same gap party mode has, and both should be closed together.

## 5. How Harry wants this worked

- One change at a time. Each change costs him about half an hour to build, push, pull, build on the Pi, restart and test.
- Read the code before offering a cause from logs.
- The Allium spec is written as rules before the code, and corrected in the same reply when a test or his machines show a rule or its reasoning wrong. Dated notes tacked on afterwards do not count.
- Builds with zero warnings, tests included. His GHC is newer than the sandbox's 9.4.7: it warns on Prelude `head` and `tail` and on names that shadow hspec and QuickCheck exports. Tests must not hang.
- Every patch's file count is stated and checked. One wrong patch went out this session with five files swept in from an unreviewed draft.
- A placeholder in a command is flagged in words. He once ran a literal `N`.
- Commands that touch secrets print no secret values. The wifi passphrase is typed only at a prompt on the Pi.
- Nothing he set is changed on the assistant's judgment (`wifi.ssid = "PissiNet-5G"`, the library folder).
- No reply that ends without a next step he can take.
- When something that worked is removed or changed by a patch, the delivery says so.

## 6. Facts worth keeping

- The rooms: `nixtune` is the kitchen Pi 5 on wifi, `labtunes` is the lab Pi 5 on a cable and leads the zone `house`. Both have the DAC2 HD. `blade` holds the catalog (filebort) and now the index. `winsmuth` is the workstation.
- On a room: MPD on loopback 6599, the Conductor on 6600 (the machine's own queue) and 6601 (the room door, which follows the leader's queue), the pages' line to the deck, the coordinator `nixtune-room` with its Sendspin server, the patched sendspin-cli as player.
- The index: port 6602 on blade, MPD 0.24.20, database in `/var/lib/nixtune-index` (persisted), walks ten minutes after boot and daily. A deploy to blade while it walks stops the walk; it keeps what it had and waits for the timer.
- The player corrects a sync error by at most 2 ms a second and jumps only above 500 ms. A gap in the stream's timestamps is filled with silence of the same length.
- The sandbox the assistant builds in cannot build with Nix (the binary cache is blocked). It compiles the deck and the coordinator with cabal offline, compiles the page with purs, runs real MPD 0.23.14, and evaluates Nix modules without building them. Its copies of the source do not survive between sessions; the patches above are the record.
