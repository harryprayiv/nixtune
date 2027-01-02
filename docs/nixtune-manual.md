# nixtune: how to use it

This is the manual for using nixtune day to day: the page, the rooms, and what to type when something is off. The README is the reference for provisioning a Pi, every option and the design. This file is the short way in.

It was written on 2027-01-01 from the README and the modules of the `music-assistant` branch at commit `3eb38ab`, and from the rooms as `neoblade-config` declares them. Nothing in it was tried on a room while writing it. Where this file and the code disagree, the code is right.

## 1. What is where

| Machine | What it is | What runs there |
| --- | --- | --- |
| `labtunes` | the lab's room, on a cable, leader of the zone "House" | the player |
| `nixtune` | the kitchen's room, on wifi | the player, and the YouTube helper |
| `livtunes` | the living room's room, on a cable, being brought in | the player |
| `blade` | the server | the library index every room asks (`nixtune-index`, port 6602), and filebort's music catalog with its read-only api, which the page uses for keys, tempo, sorting and smart playlists |

The music is the NAS export `/volume2/music/Music`, mounted read-only on every room at `/srv/music`. The rooms keep no library database of their own: they ask blade's index what there is and open the audio from their own mount.

On each room:

| Unit | What it does |
| --- | --- |
| `mpd` | holds the queue and the saved playlists, and decodes |
| `nixtune-deck` | carries the sound from MPD to the card, makes every fade and crossfade, and holds the level. It stands in front of MPD on port 6600, so every client goes through it |
| `nixtune-room` | the multiroom coordinator: who follows whom |
| `nixtune-player` | plays another room's stream when this room follows |
| `nixtune-websocket` | the page's line to MPD |
| `shairport-sync`, `nqptp` | AirPlay 2 |
| `nixtune-zone-airplay` | on the zone's leader only: the AirPlay receiver that plays in every room of the zone |
| `nixtune-lyrics` | looks up the lyrics of what plays, once per song |
| `nixtune-listenbrainz` | sends listens, on a room whose secrets file has a token |
| `nixtune-youtube@` | fetches a YouTube link, on the kitchen only |

## 2. The page

Each room serves its own page. `http://labtunes.lan/host` is the host page of the lab, with everything. `http://labtunes.lan/` is the guest page: what is playing, the library to browse, and adding to the queue. The QR view on the host page shows the code that takes a phone to the guest page. There is no sign-in. Anyone on the LAN can open either.

### The bar at the bottom

It is on every host view. It holds what is playing, the position with a seek bar, previous, play or pause, next, the switches and the level.

- **Previous and next** skip on a press and scrub while held.
- **The switches** are shuffle, the loop button and Kissaten mode. The loop button steps through off, repeat all, repeat one and stop after this track.
- **The level** is a fader in decibels. It moves by how far you drag it, never to where you touch it, so a thumb landing on it cannot jump the room. Mute is its own button.
- Nothing in the bar cuts. A skip, a pause and a seek all fade, because the deck makes them.

### Kissaten mode

It belongs to the room, not to the browser: every page of that room shows the same setting and it survives a restart. With it on:

- adds from the library go in as whole albums, each track once, from its best copy, in playing order;
- every change of track fades out and in over the mode's fade, and the natural crossfade is that long too;
- the level follows the fader along the chosen glide instead of at once.

Its window in the bar sets the fade's length, half a second to twelve, and the glide. The glides are sneak (about a decibel a second, so nobody notices), straight, ease, settle and linger.

### The lock

While it is on, nothing done on this screen starts another track, skips, seeks, or replaces or clears the queue. Adding, moving and removing other rows still work. It is this browser's own.

### Queue

The queue with the current track marked and the played ones dimmed. Drag rows to reorder, start one, remove one. Consume is here. Clear takes two presses within three seconds, because MPD has no undo for it. There is no Stop.

With the catalog answering, each row shows its key and tempo, neighbouring rows whose keys mix are marked, and a panel beside the queue shows what the catalog knows of the playing track. On a wide screen the lyrics are under that panel.

Above the queue are the field for a YouTube link (kitchen only) and the field that saves the queue as a playlist.

### Playlists

The other half of the Queue view. They are MPD's stored playlists and survive reboots. Each has a colour. Each can be played (replacing the queue), added to the end of the queue, opened, or deleted (two presses). An open playlist can be renamed and reordered, and adds from the library can go straight onto it. Every change is saved as it is made. There is no save button and no undo.

**Smart playlists** are built from a rule. What the rule finds follows every change to it. Keys are chosen on the Camelot wheel by pressing them. Saving writes what the rule found as an ordinary playlist and keeps the rule on it, so it can be run again after the library has grown.

### Library

Genre, album artist and album in columns, with the tracks they narrow to underneath. A click picks one value, shift extends, ctrl or cmd adds or removes one. The search box narrows everything as you type. The columns and the track table's columns can be shown, hidden, reordered and resized, and the arrangement is kept in the browser.

With the catalog the track list is one row for each sound, so a second copy of the same rip is not a second row, and a click on a heading sorts. Without it the list is MPD's own and no heading sorts.

### Radio, Rooms, QR

Radio plays the stations in `rooms/stations.nix`. Rooms is the house as a mixing board (section 3). QR is the code for the guest page.

### Party mode

It is on in every room. Guests see the queue read-only with a vote against each track. Three different guests voting against a track take it out of the queue. A guest's own request goes straight after the track playing and behind the requests already waiting. A guest has ten requests, one coming back every two minutes, and one boost, which moves a track to play next, coming back every twenty. The allowances are kept in the guest's own browser, so they are a courtesy and not a control.

### YouTube

On the kitchen's host page, paste a link into the field above the queue. A video link fetches that video; a playlist link fetches its videos in order. Each lands in `Music/_youtube` on the NAS, is tagged with album artist "YouTube", and is added to the end of the queue. They are part of the library from then on. To move one into the real library, retag it with its real album artist and keep the `[id]` in its file name, or the same link fetches it again.

When fetches start failing with extractor errors, yt-dlp is out of date: update nixtune's flake.

## 3. More than one room

### The zone

The three rooms are declared as one zone, "House", led by `labtunes`. A zone needs nobody to form it. Every room of it follows whatever the lab is playing, and it comes back together by itself after any restart. The zone is silent while its leader is down.

On the Rooms view the zone is one frame. Its first strip is the zone's own fader: it moves every room by the same number of decibels, so they keep their distances. Each room's own fader beside it is that room's trim.

While a room follows, the music is the leader's. Play, pause, skip and the queue are on the lab's page. A follower's own page shows its own paused queue.

### Taking a room out for a while

On the room's strip, Leave zone (two presses, since its music stops). The room goes back to its own queue and is a room like any other until Rejoin zone. Standing apart is kept through restarts. From a shell:

**the room** (after `ssh` to it)

```
nixtune-room ctl zone leave
```

```
nixtune-room ctl zone rejoin
```

Asked of the leader, `zone leave` splits the whole zone: every room goes back to itself. Split and Re-form on the zone's strip do the same.

### What a room is, in one word

| Role | Meaning |
| --- | --- |
| Leader | its music is playing in other rooms too |
| Follower | it is playing another room's music, in time with it |
| Alone | it is playing its own music to itself |
| Silent | its speaker is off, by request |
| Taken over | AirPlay has its speaker |

**the room**

```
nixtune-room ctl status
```

One line: what this room intends, what it follows, who follows it, and whether it stands apart from its zone. A room at home in the zone reads `intent=following source=labtunes` and `apart=no`. The leader reads `audience=` with the other rooms in it.

### Groups outside the zone

A room standing apart can still be grouped by hand, with the buttons on the Rooms view or:

```
nixtune-room ctl follow labtunes
```

```
nixtune-room ctl own
```

Each answers `ok` or `refused` with a reason. `in-zone` means the room's speaker is its zone's, so it goes where the leader goes: take it out of the zone first. `interrupted` means AirPlay holds the room. `source-unreachable` means the leader's coordinator did not answer. `player-unreachable` means this room's `nixtune-player` is not running.

### Levels and timing

A room's level is its own, alone or in a group. The master strip is the level of the loudest room of the group, and moving it moves every room by the same amount. It is on the Rooms view and nowhere else, so the volume anywhere else on the page is always one room's.

Mixes are under the board: a level for each room and the timings, under a name. One press recalls a mix, and every room goes to its level over Kissaten mode's fade.

Timing is the time one room's sound takes to reach the listening spot in another. The rooms file declares 1 ms each way between the kitchen and the lab. To find a number by ear, use the calibration on the Rooms view while the rooms play together: stand where you listen, pick the other room, and move the slider until the two clicks are heard as one. Done puts it in force until a room restarts. To keep it, put the line the page prints into `rooms/house.nix`.

## 4. Playing from other things

**AirPlay.** Every room is an AirPlay 2 receiver under its own name and plays in that room alone. The zone has a receiver of its own, "House", which plays in every room in time. AirPlay cuts in at once, leaves the queue untouched, and the room's music comes back where it was when the stream ends. While AirPlay has a room, pressing play on the page starts MPD with nowhere to play: stop the AirPlay stream first.

**Home Assistant.** Give its MPD integration the room's port, 6601, not 6600. On 6601 a room answers for what it is hearing, so a follower shows the leader's track. Skips and pauses from Home Assistant fade like the page's. A client that replaces the queue through 6601 on a following room replaces the leader's queue, for the whole house.

**Music Assistant.** Through Home Assistant's MPD players it shows and controls what nixtune plays. To play Music Assistant's own music in the rooms, send AirPlay to a room or to "House". The README's Music Assistant section has the table of what each route can do. It has not been tried against a running Music Assistant.

**From a shell**, with no program installed:

**winsmuth** (fish)

```
nix shell nixpkgs#mpc --command mpc --host labtunes.lan --port 6601 status
```

## 5. The library

- The rooms do not scan. blade's index walks the library ten minutes after boot and then daily. A file added to the NAS appears on the pages after the index's next walk.
- New music gets into the library through filebort on blade, which names it and copies it in. filebort's own manual covers that.
- While blade's index does not answer, a room goes on playing its queue and cannot browse, search or add from the library.
- While blade's catalog does not answer, the page still works from MPD's own listing: no keys, no tempo, no sorting by heading, no smart playlists.
- Cover art is a cache each room builds from the files, ten minutes after boot and every six hours.

To see whether the index answers:

**blade**

```
systemctl is-active nixtune-index.service
```

```
journalctl -u nixtune-index.service -n 50 --no-pager
```

## 6. Looking at a room

All of these print states and log lines and no secret.

**the room**

```
systemctl is-active mpd nixtune-deck nixtune-room nixtune-player
```

Must print `active` four times.

```
cat /proc/asound/cards
```

Must list the room's card. A room whose kernel has no sound card plays nothing in any mode, and the deck's journal then says `Cannot get card index` once a second.

```
journalctl -b -u nixtune-deck -u nixtune-room -u nixtune-player --no-pager -n 100
```

```
journalctl -u nixtune-deck -f -o short-precise
```

The second follows the deck live: every change of phase, every command as it goes to MPD, every crossfade, to the microsecond. It is the one to watch while reproducing a fade that sounds wrong.

```
journalctl -u nixtune-lyrics -n 30 --no-pager
```

```
journalctl -u nixtune-listenbrainz -n 30 --no-pager
```

The README's Troubleshooting section under Multiroom has a table of the journal lines that matter and what each means.

## 7. Changing something

The rooms are rows of `~/neoblade-config`. What all three share is in `rooms/house.nix`: the zone, the timings, party mode, lyrics, AirPlay, the stations. What one room alone has is in `hosts/nixtune.nix`, `hosts/labtunes.nix` and `hosts/livtunes.nix`.

**winsmuth** (fish)

```
cd ~/neoblade-config
./build check
./build deploy labtunes
```

A change to the zone, the peers or the timings has to reach every room: deploy each of them in the same sitting. A change to nixtune itself reaches the rooms only after it is pushed and the lock is moved with `nix flake update nixtune` in `~/neoblade-config`.

Adding or removing a room means new keys for the whole house and a deploy of every room. The README's "Adding or removing a room" has the steps. The keys in `secrets/<room>-multiroom.yaml` are never pasted into Home Assistant or Music Assistant, and `nixtune-room keys` is never run casually: it re-keys every room.

## 8. When something is wrong

| What you notice | What it usually is | Look at |
| --- | --- | --- |
| A room is silent and the page says playing | the card is missing, or AirPlay has it | `cat /proc/asound/cards`, then the Rooms view for "Taken over" |
| A follower stays silent | its player is not running, or cannot reach the leader | `nixtune-room ctl status` on it, then the journal of `nixtune-player` |
| A follower stutters, worst at the end of a song | a weak wifi link: the journal says `a second behind; a chunk was dropped` | the journal of `nixtune-room` on the leader |
| The whole house is silent | the zone's leader, the lab, is down | `systemctl is-active` on labtunes |
| A room will not leave or follow: `in-zone` | it is in the zone | Leave zone first |
| The library is empty or will not search | blade's index does not answer | section 5 |
| No key, tempo or sorting on the page | blade's catalog api does not answer | `systemctl is-active filebort-music-api.service` on blade |
| Play was pressed and nothing sounds after the deck restarted | the deck is the audio path: when it restarts MPD stops with an output error | press play again |
| The position shown is not where the song is | known, not yet diagnosed | follow the deck's journal while it happens and keep the lines |
| YouTube fetches fail | yt-dlp is out of date | update nixtune's flake |
| Lyrics do not show | a phone held upright has no room for the panel; or LRCLIB has none for the song | the journal of `nixtune-lyrics` |

## 9. Where the rest is written

- `README.md`: provisioning a Pi from nothing, every option, multiroom's keys and files, hardware, Home Assistant and Music Assistant, known issues.
- `.inference/nixtune.allium`, `nixtune-page.allium`, `nixtune-deck.allium`, `nixtune-multiroom.allium`: what each part is meant to do, and what was tried.
- `.inference/nixtune-handoff.md`: where the work stands.
