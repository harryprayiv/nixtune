# nixtune handoff, 2027-01-02

This is written for the next working session, which starts with no memory of this one. It says what exists, what has been seen working and by whom, what is still open, and what the karaoke page is going to be. Section 0 is the session of 2027-01-02; the sections after it are the handoff of midday 2026-12-31 as it stood, with three lines changed where 2027-01-02 made them untrue.

## 0. 2027-01-02: playlists on the index, and Music Assistant

### What Harry asked for

At 02:24 he asked for "one last push to integrate nixtune into music assistant": Music Assistant controlling the transport of nixtune and labtunes "if possible" so he can trigger them, and the playlists moved "to whichever machine runs the index so we can have global playlists which can be triggered or (even better resumed from where they were) with music assistant". He sent the whole of neoblade-config as one file of its .nix files.

### What was delivered

One patch, `nixtune-global-playlists.patch`, against the `music-assistant` branch at `a13403e`, 17 files (`grep -c "^diff --git"` prints 17). It is not known whether it has been applied. Nothing was pushed or committed by the assistant.

- New: `packages/nixtune-deck/src/Nixtune/Deck/Playlists.hs` (the parts with no input or output), `PlaylistsRun.hs` (the index, the threads, the copy), `test/PlaylistsSpec.hs`, `test/SharedPlaylistsSpec.hs`.
- Changed in the deck: `Conductor.hs` (playlist commands, load, save, idle, one new field at the end of the `Conductor` record), `Run.hs` (three options, the page's cuts looked at before the engine gets them, the subcommand `playlists-to-index`), `nixtune-deck.cabal`, `test/DeckTests.hs`, and one word each in `test/ConductorSpec.hs` and `test/RoomDoorSpec.hs` for the new field. `Engine.hs` is not touched.
- Changed in Nix: `nix/module/default.nix` (`services.nixtune.playlists.onIndex`, `.resume`, `.room`, one assertion), `nix/module/volume.nix` (the deck's arguments, the command `nixtune-playlists-to-index`), `nix/index/default.nix` (`services.nixtune-index.playlists.enable` and `.stickers`, and what the network may do).
- Changed in words: `README.md`, `.inference/nixtune-deck.allium`, `.inference/nixtune.allium`, this file.

neoblade-config needs no change. `rooms/house.nix`, `modules/system/player.nix` and `hosts/blade.nix` were read: every room already names blade as its index, blade already keeps `/var/lib/nixtune-index` across its root wipe, and blade already admits only `roles.catalog.allowFrom` to port 6602.

### What it does

With an index named, a room's saved playlists are the index's MPD's stored playlists, not the room's. The deck's Conductor sends the index every command about a saved playlist; `load` becomes an `add` for each track; `save` writes the room's queue to the index. While a room plays a queue loaded whole from a playlist the deck keeps where it is, as the sticker `nixtune.resume` on the playlist, on the index. A plain `play` on a queue just made from a playlist becomes a `seek` to that place. The rules are in `nixtune-deck.allium` under "Saved playlists on the index", and the README has it under The library, One set of playlists for every room.

### What changes for Harry when it is deployed, that he has to be told

- **The playlists each room has now are no longer listed once the room runs this.** They are still in the room's own MPD. `nixtune-playlists-to-index` on each room copies them (dry first, then `--apply`). He was told in the delivery.
- **The page's play button on a saved playlist now takes it up where it was left**, and starts it from the top when it is the one already playing. Before, it always started from the top. Clicking a row still starts at that row.
- **blade's index gives `admin` to the addresses its firewall admits**, because MPD gives `sticker` to nobody with less. `services.nixtune-index.playlists.stickers = false` takes it away, and with it the colours, the rules and resume.
- **Deploy blade before the rooms.** A room that runs this against an index that has not been deployed still lists and edits playlists (`control` was already given by `roomsMayScan`), but its stickers are refused: colours fall back to the name, and nothing is resumed.

### What was tried, and what was not

- 308 examples in the deck's suite, 0 failures, about 10 s a run, no warnings under GHC 9.4.7. 85 of them are new (223 before). A newer GHC's warnings were looked for by eye: no Prelude `head` or `tail`, no `foldl'` import, no name that shadows an hspec or QuickCheck export.
- Thirty deliberate faults, one at a time (a script copies the package, puts one fault in and runs the tests). 28 were caught. The two that were not showed two cases the tests did not have: a playlist loaded after something else in one command list, and a room going by its own bookmark while the index is slow to write it. A test was added for each and both faults are caught now.
- Against MPD 0.24.20 built from source (blade's version): an index and two rooms on the proxy database with the built deck in front of each, leveling. Listed in `nixtune-deck.allium` under the test obligations ("TRIED 2027-01-02").
- The Nix modules were evaluated with nixpkgs' `eval-config.nix`: the room in five configurations and the index in six. Nothing was built by Nix.
- NOT TRIED: on a player; a streaming deck with a card; the page in a browser; Home Assistant; Music Assistant; two rooms in a zone.

### Music Assistant, as its source stands (commit 72a265f, read 2027-01-02)

- Its "MPD Players" provider, given `room.lan:6601`, makes a room a player with play (MPD's `pause 0`), pause, stop, seek and volume. No title of what nixtune plays, no next or previous, no sources. Playing Music Assistant's music through it replaces the room's queue with one stream address, WAV or MP3.
- Its "Home Assistant MediaPlayers" provider refuses a player from Home Assistant's `mpd` integration: `NATIVE_SUPPORTED_HASS_INTEGRATIONS` in `providers/hass_players/constants.py` lists `mpd`, and the picker greys it out. The README of 2026-12-30 recommended that route, and so did a progress note sent to Harry at the start of this session. Both were wrong for this version. The README is corrected and he was told.
- Neither provider passes a source list, so Music Assistant cannot start a nixtune playlist. Home Assistant can: its MPD integration lists MPD's playlists as sources and `media_player.select_source` sends `clear`, `load NAME`, `play`, which is the sequence the resume was built and tested for.
- Not looked into: wrapping Home Assistant's MPD player in a Home Assistant `universal` media player, which Music Assistant's list would not refuse. It is untested and depends on Home Assistant's rules for when a universal player forwards a command.

### Known, and left

- The page says "Kept on the player" above the saved playlists (`PlaylistView.purs`). The page was not changed: the sandbox had no `purs`.
- A following room's page was not considered, as with party mode.
- `save` leaves out what the index's database does not have. The journal says how many.
- A command list that changes a playlist and the player together is refused. No client known sends one.
- In a command list or a cut, a track this room's MPD refuses ends the list there. The deck leaves out beforehand what the index does not know and any address of a kind this room's MPD does not play, which are the two cases seen.
- `test/ShapeSpec.hs` and `src/Nixtune/Deck/Shape.hs` are in the tree and in neither list of the cabal file. That was so before this session and was left.

### The sandbox, this session

- Ubuntu 24.04, Nix 2.35 with no cache. `apt-get install ghc cabal-install libghc-network-dev libghc-hspec-dev libghc-quickcheck2-dev mpd mpc` gave GHC 9.4.7. Hackage does not resolve; cabal builds offline with `CABAL_CONFIG` pointing at a file that says `active-repositories: :none`.
- MPD 0.24.20 was built from `github.com/MusicPlayerDaemon/MPD` branch `v0.24.x` with meson, with `-Dlibmpdclient=enabled` for the proxy database and `-Dsqlite=enabled` for stickers, in about ten minutes.
- `git clone` of nixtune, filebort, nixpkgs (nixos-unstable, depth 1), Music Assistant's server and raw files of Home Assistant's core from GitHub all worked.
- No `purs`, so nothing in PureScript was compiled.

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

The pushed branch was read at 22:50 on 2026-12-30: `music-assistant` at `3eb38ab`. Patches 1 to 17 are in it. Patch 18 looks applied too: the guidance under `IndexScans` in `nixtune.allium` carries blade's numbers (20,376 of about 90,500 tracks after a deploy, about 1,500 tracks a minute). What is not known is whether Harry's working tree has changes that are not pushed. Ask for `git -C ~/git/nixtune status --short` before sending a whole file that replaces one of his.

After that reading, four whole files were sent for nixtune, made from `3eb38ab`: `nix/index/default.nix`, `.inference/nixtune.allium`, `README.md` and this file. They add the index's status file (section 2). Whether they have been applied is not known.

In neoblade-config, two files were delivered whole earlier in the day: `hosts/blade.nix` (the index on blade, its firewall rule, its place in the persistence manifest) and `modules/system/player.nix` (the rooms are pointed at the catalog's row for their index). `hosts/blade.nix` is deployed. Whether `player.nix` has been deployed to the rooms was not said in so many words; Harry reported "everything else is working well" at 20:29.

At 22:50 Harry sent the whole of neoblade-config and asked for the rooms' duplicated configuration to be cleaned up. Ten files were sent for it, in two steps. Whether either step has been applied is not known.

Step 1, the rooms share one copy of what they have in common. New: `rooms/stations.nix` (the 74 radio stations, once), `rooms/house.nix` (a module with what every room of the house has: the stations, the zone, the travel times, the page, the receivers, party mode, lyrics, scrobbling and its secret), `hosts/pi5-sd.nix` (the boot path of a Pi 5 on an SD card). Rewritten: `hosts/nixtune.nix` (623 lines to 137), `hosts/labtunes.nix` (538 to 66), `hosts/livtunes.nix` (497 to 38, rewritten again on 2026-12-31, below), `targets.nix` (a `let` with `sdCardImage` and `pi5Room`, so a room's row is one line), `modules/system/player.nix` (two comments only). The two rooms' evaluated configuration was compared before and after in the sandbox and is the same, value for value. One thing behaves differently on purpose: scrobbling is on only when the room's secrets file has `listenbrainz-token`, and a room without it gets a warning at evaluation where it used to fail the build. `hosts/oracle.nix` still has its own copy of the boot block and was not touched.

Step 2, the index on Grafana: `hosts/blade.nix` hands the index's status directory to the node exporter, and `hosts/blade-dashboards.nix` had fourteen panels under the catalog on the Filebort page (the page was laid out again on 2026-12-31, below). It needs the four nixtune files above pushed and `nix flake update nixtune` first.

At 10:36 on 2026-12-31 Harry asked for three more things in neoblade-config, and they were sent as whole files that replace the ones above where the names are the same. Whether they are applied is not known.

livtunes is a row: `livtunes = pi5Room "livtunes";` in `targets.nix`, set up as labtunes is (cable, DAC2 HD). `rooms/peers.nix` no longer lists the rooms by hand: a room is a name in `rooms/keys.nix`, and its host is `<name>.lan`. `rooms/house.nix` names livtunes in the zone `house` and leaves out any room that has no keys. So livtunes builds and plays alone now, and joins the zone at the deploy after the run of `nixtune-room keys` that writes it into `keys.nix`. Checked in the sandbox: nixtune's and labtunes' evaluated configuration is still the same as before any of this, and with a made-up key for livtunes both rooms see the zone with three rooms. Its travel times are not set; the four old numbers are comments in `house.nix`.

The Grafana page (uid `filebort`, now titled Library) is laid out by question: At a glance, Recently named, Coming in, What is held, The sound of the music, The machinery. `hosts/blade-dashboards.nix` takes `have = { video; catalog; index; }` and leaves out what a machine does not run; `hosts/blade-cardano.nix` passes it from the three enable options. Ten panels that said something a second time are gone and eight are new: three tables of the titles last named, three counts of what was named in seven days, "Newest music indexed" (the catalog's newest shelved time against the index's database time), and one graph of every unit and mount. All eight combinations of `have` were evaluated: no overlap, no number twice. Nothing was seen drawn in Grafana. The tables need filebort's new series (`filebort_video_recent`, `nixtune_catalog_recent`), which were sent as six whole files for filebort; filebort's `HANDOFF.md` has that entry.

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

- **The index's status file, for Grafana.** A unit beside the index asks it once a minute what it holds and writes the series `nixtune_index_*` for a node exporter. Tested in the sandbox against real MPD 0.23.14: during a walk from 2,000 to 42,000 tracks `nixtune_index_tracks` rose at every look and MPD's own `stats` stayed at 2,000 until the walk ended; with the socket gone the file says up 0 and carries no counts. The script Nix renders was compared with the one tested and is the same. Not run on blade, and the panels have not been seen in Grafana. The rules are `IndexSaysWhatItHolds`, `IndexStatusOnlyReads` and `NoCountFromAnIndexThatDidNotAnswer` in `nixtune.allium`.

### Not started

- **Chirp calibration from the phone's microphone.** Needs the page over HTTPS with a certificate from Harry's own authority, and a small piece of hand-written JavaScript for microphone capture, which Harry has been told about.
- **Rooms as Music Assistant Sendspin players, giving up the sound gracefully as they do for AirPlay.** Waits on Harry installing Music Assistant in his Home Assistant. Needed from him then: its address and version. Section 0 says what Music Assistant can do with a room without it.
- **The Home Assistant prompt about keys.** Harry was asked for the prompt's exact wording and has not sent it. The multiroom keys in `secrets/<row>-multiroom.yaml` must not be pasted into Home Assistant or Music Assistant and must not be regenerated: `nixtune-room keys` re-keys every room.
- **Karaoke page with a gong.** Asked for at 20:29. Section 4. It is the next thing to build, once Harry says the two steps above are applied and working, so that a new feature does not land on a tree nobody has seen run.

### Put off by Harry

- **Queue transfer.** He wants to think about it more.

Older wishes from before this session (the USB stick for the car, the HDMI display on labtunes, the nightstand receiver, the Deku rewrite of the page) are not tallied here.

## 3. Open problems

- **The kitchen following labtunes.** Unresolved as far as anything reported shows. Every measurement pointed at the kitchen's wifi link: round trips of 290 to 644 ms seen by the lab, 1 to 3 percent loss, signal 55 on `PissiNet-5G`. The kitchen's processor was idle and the two clocks were within 5 ms. Wifi power saving on the Pi was checked at 22:41 and is off (`iw dev wld0 get power_save` printed `Power save: off`), so it is not the cause. With the kitchen leading, labtunes lines up fine, and that is how Harry runs it for now. Why the link is slow toward the kitchen in particular is not known.
- **Why the kitchen's own database stopped at 46,198 of 90,528 tracks.** Never found. The explanation given at the time (MPD saves nothing until a walk ends) was shown wrong on blade for a clean stop. The index makes it moot for the rooms.
- **`stats` on the index does not move during a walk.** It is computed once and held until the walk ends. `mpc -h blade.lan -p 6602 listall | wc -l` is the live count, and `nixtune_index_tracks` in the status file is the same count taken once a minute. This was reproduced in the sandbox with MPD 0.23.14.
- **`listall` followed at once by `close` loses most of the listing.** MPD drops what it has not yet sent of a reply when it reads `close`: 455 of 2,000 tracks came back, every time. The status script reads each reply to its `OK` before sending anything else. Anything else that scripts MPD over a socket has to do the same.
- **`systemd.timers.nixtune-library-update.enable = lib.mkForce false` in `hosts/nixtune.nix` does nothing now.** nixtune's `library.nix` does not install that timer on a room with an index. Harry wrote the line and it was left where it is; he was told.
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
- On a room: MPD on loopback 6599, the Conductor on 6600 (the machine's own queue) and 6601 (the room door, which follows the leader's queue), the pages' line to the deck, the coordinator `nixtune-room` with its Sendspin server, the patched sendspin-cli as player. With the patch of 2027-01-02 the room's saved playlists are the index's; the room's own are still under `/var/lib/mpd/playlists` and are reached only on 6599.
- The index: port 6602 on blade, MPD 0.24.20, database in `/var/lib/nixtune-index` (persisted), walks ten minutes after boot and daily. A deploy to blade while it walks stops the walk; it keeps what it had and waits for the timer. With the patch of 2027-01-02 the same directory holds the rooms' playlists (`playlists/`) and the stickers on them (`sticker.sql`).
- The player corrects a sync error by at most 2 ms a second and jumps only above 500 ms. A gap in the stream's timestamps is filled with silence of the same length.
- The sandbox the assistant builds in cannot build with Nix (the binary cache is blocked). It compiles the deck and the coordinator with cabal offline, compiles the page with purs, runs real MPD 0.23.14, and evaluates Nix modules without building them. Its copies of the source do not survive between sessions; the patches above are the record.
- The sandbox of the 22:50 session started with Nix and nothing else. What worked there: `git clone` of both repositories and of nixpkgs, nixos-hardware and sops-nix from GitHub; evaluating a room's host file with nixpkgs' `eval-config.nix`, the nixtune module, sops-nix and a stub for `roles.player.musicExport`, which is how the cleanup was checked; `apt-get install mpd mpc socat shellcheck` after `apt-get update`. GHC, cabal and purs were not installed and nothing in Haskell or PureScript was compiled in that session.
- A whole neoblade-config row cannot be evaluated in the sandbox: the flake's inputs do not all fetch. A change to `hosts/blade.nix` is parsed there and not evaluated.
