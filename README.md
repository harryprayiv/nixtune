# nixtune

A network music player for a Raspberry Pi, declared in NixOS. MPD decodes the library, and one program, nixtune-deck, carries the sound from MPD to the card, sets the level, and makes every change of what is audible a fade or a crossfade. Every HiFiBerry card can be named by product, and a Pi with no DAC plays through its own headphone jack or HDMI, or a USB DAC (see Hardware). Rooms can play in time with each other, each with its own level (see Multiroom). AirPlay 2 and UPnP renderers are modules you turn on. A web page served from the Pi speaks the MPD protocol itself over websockets, so there is no application server. A catalog of the library in PostgreSQL, kept on any machine that can read the library, is optional and gives the page sorting, tempo and key, and smart playlists (see The catalog). There is no settings database and no settings page: the configuration is the Nix declaration, and changing it means building a new generation, with the previous one a reboot away. The one exception is Kissaten mode and its fade, which the deck keeps on the player because they are changed by ear.

With `seamless.enable` off, MPD writes the card itself through ALSA, bit for bit, with hardware volume and nothing else in the chain.

It does what moOde audio player does for a Pi with a HiFiBerry, with none of moOde's code and none of its runtime configuration machinery.

## What the flake provides

`nixosModules.default` (also `nixosModules.nixtune`) is the whole player: `services.nixtune.*`. Import it and set options. It builds its own packages with the importing host's pkgs, so no overlay is needed.

`nixosModules.catalog` is `services.filebort.music.*`, the library as a PostgreSQL database. It is [filebort](https://github.com/harryprayiv/filebort)'s module, passed on from that input, and does not need `services.nixtune`: it runs on the player or on any other machine that can read the library (see The catalog).

`packages.<system>.nixtune-web` is the page. `packages.<system>.nixtune-deck` is the sound path, the level and the Conductor. `packages.<system>.nixtune-room` is the multiroom coordinator and Sendspin server, and `packages.<system>.sendspin` is the Sendspin player every room runs: sendspin-cli at a pinned release with nixtune's patches (see Multiroom and Maintenance). The catalog and its api are filebort's program, `filebort music`; nixtune no longer builds them. `packages.<system>.upmpdcli` is the UPnP renderer, which nixpkgs does not carry; its hashes are not filled in yet, so it does not build (see Known issues).

`overlays.sendspin` puts the same aiosendspin and sendspin releases into every Python package set of a host that applies it. The module does not need it; it is for a workstation that wants to run `sendspin` by hand against a room.

`nixosModules.raspberry-pi-02`, `raspberry-pi-3`, `raspberry-pi-4` and `raspberry-pi-5` are the Raspberry Pi layer for a Zero 2 W, a Pi 3, a Pi 4 or 400, and a Pi 5. Each brings [nixos-raspberrypi](https://github.com/nvmd/nixos-raspberrypi)'s board support: the Raspberry Pi kernel and firmware, the firmware partition and `config.txt`, and its binary cache, so the kernel is downloaded rather than compiled. Each also sets `hardware.board` for you. `nixosModules.sd-image` is nixos-raspberrypi's SD card image, partitions and all. `nix/raspberry-pi.nix` says what they do and why.

`packages.<system>.shairport-sync` is nixpkgs' AirPlay 2 build of shairport-sync with nixtune's one patch, which binds AirPlay 2's stream ports in a fixed range (see Renderers); the module uses it for AirPlay 2.

`checks.<system>.nixtune-web`, `nixtune-deck`, `nixtune-room`, `sendspin` and `shairport-sync` build the packages, which runs their test suites. `checks.x86_64-linux.rehearsal` builds a whole system for a QEMU-shaped host with `hardware.board = "other"` and `hardware.audio = "none"`, which is the quickest proof that a change to the module still produces a system; `rehearsal-multiroom` does the same for a room with multiroom on, `rehearsal-airplay` for a USB DAC with AirPlay 2, and `rehearsal-catalog` for a host that keeps a catalog. `checks.x86_64-linux.multiroom` boots two rooms in VMs and plays a group (see Testing a change to multiroom); it needs KVM. `checks.aarch64-linux.pi5-dac2hd`, `pi4-amp100`, `pi400-hdmi`, `pi3-headphones` and `zero2w-dacplus-zero` build a whole Raspberry Pi system for each board, with a different output on each. `checks.x86_64-linux.pi5-dac2hd-nixos-hardware` evaluates the reference player on nixos-hardware and builds none of it, because that kernel has no binary cache; it catches a change that breaks that path's options, not one that breaks its build. The flake's `nixos-hardware` input exists for this check alone.

`devShells.<system>.default` carries purescript, esbuild, nixfmt and spago for working on the page, and `devShells.<system>.room` carries GHC, cabal and the C libraries for working on `packages/nixtune-room` and `packages/nixtune-deck`. `formatter.<system>` is nixfmt. Systems are x86_64-linux and aarch64-linux.

The flake has no example host: the walkthrough below is one. nixos-hardware's Raspberry Pi modules still work in place of nixtune's, as they did before; the module writes `config.txt` for whichever of the two a host imports (see With nixos-hardware instead).

## Using it

Import `nixosModules.default` and set `services.nixtune.*`. The section after Options walks through a complete Raspberry Pi 5 from an empty SD card to a player on wifi, and the one after it adds more rooms that play in sync; this is the short version for a machine that already boots NixOS:

```nix
{
  imports = [
    nixtune.nixosModules.default
    nixtune.nixosModules.raspberry-pi-5
  ];

  services.nixtune = {
    enable = true;
    hardware.audio = "dac2hd";
    library.export = "192.168.1.10:/volume1/music/Music";
  };
}
```

A stock Raspberry Pi 4 with nothing added plays through its headphone jack with `nixosModules.raspberry-pi-4` and `audio = "headphones"`, and a Pi with a HiFiBerry DAC+ Pro on it with `audio = "hifiberry"` and `hifiberry = "dacplus-pro"`; Hardware lists every board, output and card.

The page is then at `http://<host>/` for guests and `http://<host>/host` for the host.

## Options

`enable` turns the player on. Every optional part below has its own enable flag that defaults to off, and a part that is off contributes no package, unit, firewall rule or tab. The two exceptions are `ui.enable` and `ui.albumArt`, which default to on because a player without them is not a useful default.

`hardware.board` is the computer: `pi5` (the default), `pi400`, `pi4`, `pi3`, `zero2w` or `other`; nixtune's raspberry-pi modules set it. `hardware.audio` is where the sound leaves it: `dac2hd` (the default), `hifiberry`, `headphones`, `hdmi`, `usb`, `hat` or `none`. `hardware.hifiberry` names the card for `hifiberry`, by product. `hardware.hdmiPort` (0) picks the port for `hdmi` on a board with two. `hardware.card.id`, `hardware.card.mixer`, `hardware.card.overlay` and `hardware.card.convert` (false) describe the card for `usb` and `hat`; `card.mixer` renames the headphone jack's control or a HiFiBerry card's, and `card.convert` lets MPD convert for a HiFiBerry card too. `hardware.profile` is the single option of earlier releases, kept so their hosts still build: `"pi5-dac2hd"` means board `pi5` with audio `dac2hd`, and `"none"` means board `other` with audio `none`. See Hardware.

`library.export` is the NFS export holding the music, as `host:/path`, or null for radio and renderers only.

`library.index.host` and `library.index.port` (6602) name the machine that keeps the library's index for this room, and `playlists.onIndex` (true on a room that names an index), `playlists.resume` (`position`, `track` or `off`) and `playlists.room` (the hostname) keep the room's saved playlists there too, both described under The library.

`wifi.ssid` and `wifi.pskFile` join a wifi network through NetworkManager. `pskFile` is a runtime path to an environment file holding one line, `PSK=<passphrase>`, so the secret never enters the store. With an SSID and no file, no profile is written and a warning says so, which lets a host boot on ethernet first.

`mpd.port` (6600), `mpd.roomPort` (6601), `mpd.backendPort` (6599), `mpd.exposeOnLan` (false), `mpd.maxVolume` (100), `mpd.maxOutputBuffer` (32768 KB), and `mpd.consume`, which is null to let MPD remember the last choice or true or false to set it at every start. On a host with a sound output and the page, `mpd.port` is nixtune-deck's Conductor and MPD itself listens on `mpd.backendPort` on loopback (see Volume, and every change of what is audible).

`seamless.enable` (true), `seamless.format` (`96000:24:2` on a DAC), `seamless.crossfade` (6 seconds), `seamless.replayGain` (`auto`), `transitions.fadeOutMs` (320) and `transitions.fadeInMs` (900) shape the sound path and its fades, described under Volume, and every change of what is audible.

`radio.stations` is a list of `{ name, url }`.

`ui.enable`, `ui.package`, `ui.port` (80), `ui.tls.certificateFile` with `ui.tls.keyFile` and `ui.tls.port` (443) to serve the page over HTTPS as well, which a browser requires before it gives a page the microphone, `ui.publicUrl` (what the QR code encodes), `ui.hostPath` (`/host`), `ui.albumArt` (true) and `ui.albumArtSize` (600 pixels on the long edge).

`party.enable`, `party.vetoes` (3), `party.requestsNext` (true), `party.requests.limit` (10) with `party.requests.refillMinutes` (2), and `party.boosts.limit` (1) with `party.boosts.refillMinutes` (20) turn on party mode, described under The page.

`youtube.enable`, `youtube.directory` (`_youtube`), `youtube.package` (yt-dlp), `youtube.artist` (`YouTube`), `youtube.maxMinutes` (20), `youtube.maxSize` (`300M`) and `youtube.maxPlaylistItems` (50) configure fetching from YouTube, described below.

`arbitration.resumeAfterRenderer` (true) resumes MPD after an AirPlay stream that paused it ends.

`renderers.airplay.{enable,name,version}`, where `version` is 2 (the default, AirPlay 2) or 1, and `renderers.upnp.{enable,friendlyName,package}`.

`catalog.url` is where the catalog's api (`services.filebort.music.api`) answers for this library, as `http://host:port`, or null. With it the page's nginx passes catalog questions on, and the page gains what The catalog describes.

`multiroom.enable` turns on multiroom, described under Multiroom. `multiroom.room` is this room's name (the hostname by default). `multiroom.peers.<room>` declares every room in the home, this one included, with `host`, `port` (80), `serverKey`, `playerKey` and `outputDelay` (0 milliseconds). `multiroom.acoustics.<focus>.<room>` is the travel time in milliseconds from `<room>`'s speakers to the listening spot in `<focus>`, found with the page's calibration. `multiroom.presets.<name>` is a mix the Rooms view offers by name: `levels.<room>` (0 to 100) and optionally `acoustics` in the same shape as above. `multiroom.streamFormat` is what a group streams: `48000:24:2` where the room's deck mixes at 48, 96 or 192 kHz, `44100:24:2` where it mixes at 44.1, 88.2 or 176.4 kHz and where MPD writes the card itself. `multiroom.playerCard` (the output card) and `multiroom.playerCardDevice` (0) are the ALSA device the player opens; on an output MPD converts for (headphones, HDMI) the player converts the same way. `multiroom.secrets.serverKeyFile`, `multiroom.secrets.playerKeyFile`, `multiroom.secrets.serverPskFiles.<room>` and `multiroom.secrets.playerPskFiles.<room>` are runtime paths to the room's keys. `multiroom.timing` holds `audienceGrace` (10000), `orphanTimeout` (180000), `playerReadyTimeout` (10000), `maxSuspension` (1800000), `reconcileInterval` (2000) and `peerTimeout` (2000), all milliseconds. `multiroom.package` and `multiroom.playerPackage` replace the two programs.

`listenbrainz.enable`, `listenbrainz.tokenFile` (a runtime path to a file holding the ListenBrainz user token) and `listenbrainz.api` send the room's listens to ListenBrainz, described under ListenBrainz.

`lyrics.enable` and `lyrics.api` (`https://lrclib.net/api`) show the lyrics of what is playing, described under Lyrics.

`persistPaths` is read-only output for an impermanence setup: the directories nixtune needs kept across a root wipe.

`services.filebort.music.*` is the catalog's own set of options, on whichever machine keeps it: `enable`, `roots` (the directories the library is under), `cpu.percent` (10), `cpu.idlePercent` (100), `cpu.idleBelow` (5) and `cpu.idleFor` (120 seconds), `hours`, `maxReadMbps`, `rescanMinutes` (30), `analysis.enable` and `analysis.maxMinutes` (30), `api.enable`, `api.address` (`127.0.0.1`) and `api.port` (8611), `database.createLocally` (true), `database.url` and `database.environmentFile`, `fetch.command` and `fetch.intake`, `status.enable` (true), and `supplementaryGroups`. See The catalog.

## Provisioning a Raspberry Pi 5, start to finish

This is the whole procedure for a Raspberry Pi 5 with a HiFiBerry DAC2 HD, on an SD card, on wifi, with its music on a NAS over NFS and its secrets in sops. It is how the reference player was built, with the names and addresses replaced. A different Pi, or a Pi with no DAC, follows the same steps with the few changes listed under On another board, or without a DAC, after the configuration files. Substitute your own for these:

| In this example | What it is |
| --- | --- |
| `player` | the machine's hostname |
| `player.lan` | the name your router's DNS gives it |
| `admin` | your account on it |
| `MyNetwork` | the wifi network |
| `192.168.1.10` | the NAS |
| `/volume1/music/Music` | the NFS export holding the music |
| `ssh-ed25519 AAAA... you@workstation` | your ssh public key |

Commands are marked with where they run: the **workstation** (a NixOS machine with flakes, using fish) or **player**.

### What you need first

- A supported Raspberry Pi (see Minimum hardware under Hardware), an SD card of 16 GB or more, and a power supply that meets the Pi's own rating.
- A NixOS workstation that can build for aarch64. Either set `boot.binfmt.emulatedSystems = [ "aarch64-linux" ];` on it and rebuild, or have an aarch64 machine as a remote builder. Give it nixos-raspberrypi's binary cache, so the Raspberry Pi kernel and firmware are downloaded rather than compiled under emulation (which takes hours). In the workstation's own configuration:

```nix
  nix.settings = {
    extra-substituters = [ "https://nixos-raspberrypi.cachix.org" ];
    extra-trusted-public-keys = [
      "nixos-raspberrypi.cachix.org-1:4iMO9LXa8BqhU+Rpg6LQKiGa2lsNh/j2oiYLNOQ5sPI="
    ];
  };
```

- An NFS export on the NAS that allows the player's subnet (the Pi's wired and wifi interfaces have different addresses, so allow the subnet, not one address). A missing entry shows up as a mount that times out, not as access denied.
- A router whose DNS names DHCP clients, so the player is reachable as `player.lan` on whichever interface holds the lease.
- An age key of your own for sops, if you do not have one:

**workstation**
```fish
mkdir -p ~/.config/sops/age
```
```fish
nix shell nixpkgs#age --command age-keygen -o ~/.config/sops/age/keys.txt
```
```fish
nix shell nixpkgs#age --command age-keygen -y ~/.config/sops/age/keys.txt
```

The last command prints your public key, `age1...`, which goes in `.sops.yaml` below.

### The configuration

Three files in a git repository. Flakes only see files git tracks, so `git add` every file, the secrets file included, before you build.

`flake.nix`:

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Not nixtune's nixos-raspberrypi input: leave that one alone, so the
    # kernel is the one in nixos-raspberrypi's binary cache.
    nixtune = {
      url = "github:harryprayiv/nixtune";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      sops-nix,
      nixtune,
    }:
    {
      nixosConfigurations.player = nixpkgs.lib.nixosSystem {
        modules = [
          nixtune.nixosModules.raspberry-pi-5
          sops-nix.nixosModules.sops
          nixtune.nixosModules.default

          # The SD image. The same configuration is the image and every
          # later deploy. The first-boot resize is OFF: on the reference
          # card nixpkgs' online resize corrupted directory blocks in the
          # store, so the root is grown offline before first boot.
          nixtune.nixosModules.sd-image
          {
            sdImage.compressImage = false;
            sdImage.expandOnBoot = false;
          }

          ./hosts/player.nix
        ];
      };

      packages.aarch64-linux.sd-image = self.nixosConfigurations.player.config.system.build.sdImage;
    };
}
```

`hosts/player.nix`:

```nix
{
  config,
  lib,
  ...
}:
let
  # The secrets are encrypted to this machine's ssh host key, which does
  # not exist until the image has booted once. Until the file exists the
  # player boots on ethernet with a throwaway password and no wifi.
  secretsFile = ../secrets/player.yaml;
  haveSecrets = builtins.pathExists secretsFile;
in
{
  networking.hostName = "player";
  nixpkgs.hostPlatform = "aarch64-linux";
  system.stateVersion = "26.11";

  # The boot path, the firmware partition, config.txt and both
  # filesystems come from nixosModules.raspberry-pi-5 and
  # nixosModules.sd-image.

  # No swap on the SD card; zram gives headroom without writes.
  swapDevices = [ ];
  zramSwap.enable = true;

  # Deploys build on the Pi itself. Four cores and 8 GB OOM at the
  # defaults.
  nix.settings = {
    experimental-features = [
      "nix-command"
      "flakes"
    ];
    trusted-users = [ "admin" ];
    max-jobs = 2;
    cores = 2;
  };

  # ---- Access ------------------------------------------------------------

  users.users.admin = {
    isNormalUser = true;
    extraGroups = [
      "wheel"
      "networkmanager"
    ];
    openssh.authorizedKeys.keys = [ "ssh-ed25519 AAAA... you@workstation" ];
    initialPassword = lib.mkIf (!haveSecrets) "change-me";
    hashedPasswordFile = lib.mkIf haveSecrets config.sops.secrets.user-password.path;
  };

  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      PermitRootLogin = "no";
    };
  };

  # ---- Secrets -----------------------------------------------------------

  # sops-nix decrypts with this machine's ssh host key by default.
  sops.secrets = lib.mkIf haveSecrets {
    # Read before users are created, so the password can come from it.
    user-password = {
      sopsFile = secretsFile;
      neededForUsers = true;
    };
    # An environment file holding PSK=<passphrase>, which NetworkManager's
    # profile refers to as $PSK.
    wifi-psk = {
      sopsFile = secretsFile;
      restartUnits = [ "NetworkManager-ensure-profiles.service" ];
    };
  };

  # ---- The player --------------------------------------------------------

  services.nixtune = {
    enable = true;
    hardware.audio = "dac2hd";

    # Music/ only: point the export at the folder that holds music, not at
    # a share that also holds audiobooks or other programs' playlists.
    library.export = "192.168.1.10:/volume1/music/Music";

    wifi.ssid = "MyNetwork";
    wifi.pskFile = lib.mkIf haveSecrets config.sops.secrets.wifi-psk.path;

    renderers.airplay = {
      enable = true;
      name = "player";
    };

    ui.publicUrl = "http://player.lan/";

    radio.stations = [
      {
        name = "GBH 89.7";
        url = "https://wgbh-live.streamguys1.com/wgbh";
      }
    ];

    # Optional; see YouTube for the NAS side.
    youtube.enable = true;
  };

  # Optional, with youtube.enable: the uid of the NAS user that owns the
  # download folder, when the export does no uid mapping. See YouTube.
  # users.users.nixtune-youtube.uid = 1026;
}
```

`.sops.yaml` (the player's key is filled in at step 4):

```yaml
keys:
  - &admin age1youragepublickey
  - &player age1theplayershostkey
creation_rules:
  - path_regex: secrets/player\.yaml$
    key_groups:
      - age:
          - *admin
          - *player
```

### On another board, or without a DAC

Everything above holds for every supported Raspberry Pi, with these changes.

In `flake.nix`, import the module for the board in place of `raspberry-pi-5`. It sets `hardware.board`:

| Board | nixtune module | `hardware.board` it sets |
| --- | --- | --- |
| Raspberry Pi 5, 500, Compute Module 5 | `nixtune.nixosModules.raspberry-pi-5` | `"pi5"` |
| Raspberry Pi 4 B, Compute Module 4 | `nixtune.nixosModules.raspberry-pi-4` | `"pi4"` |
| Raspberry Pi 400 | `nixtune.nixosModules.raspberry-pi-4`, and set `hardware.board = "pi400"` | `"pi4"` |
| Raspberry Pi 3 B, 3 B+, 3 A+ | `nixtune.nixosModules.raspberry-pi-3` | `"pi3"` |
| Raspberry Pi Zero 2 W | `nixtune.nixosModules.raspberry-pi-02` | `"zero2w"` |

In `hosts/player.nix`, set `hardware.audio` in `services.nixtune` for what you have. For a stock Pi 4 into an amplifier through the 3.5 mm jack:

```nix
  services.nixtune = {
    enable = true;
    hardware.audio = "headphones";
    # the rest as above
  };
```

For a stock Pi 5 into a TV or an AV receiver over HDMI, using the port next to the power connector:

```nix
    hardware = {
      audio = "hdmi";
      hdmiPort = 0;
    };
```

For a HiFiBerry card other than the DAC2 HD, by its product name (see HiFiBerry cards under Hardware):

```nix
    hardware = {
      audio = "hifiberry";
      hifiberry = "dacplus-pro";
    };
```

On a board with less than 4 GB of memory, a Pi 3, a Zero 2 W or a small Pi 4, do not build on the Pi. Leave `--build-host admin@player.lan` out of the `nixos-rebuild` command in step 5 and later, so the workstation builds and copies the result over, and delete the `nix.settings` block's `max-jobs` and `cores` lines, which only matter for building on the Pi.

The Pi 3 B's wifi is 2.4 GHz only. A Pi 400 and a Zero 2 W have no headphone jack, so use `hdmi`, `usb` or a HiFiBerry card on them; `audio = "headphones"` on either fails the build with a message saying so.

Changing `hardware.board` or `hardware.audio` on a running player changes `config.txt`, which the Pi's firmware reads only at power-on, so reboot after the `nixos-rebuild switch`.

### With nixos-hardware instead

The reference Pi 5 was first provisioned this way, and nixtune still supports it. Import `nixos-hardware.nixosModules.raspberry-pi-5` (or `-4`, or `-3` for a Pi 3 and a Zero 2 W) in place of nixtune's board module, set `hardware.board` yourself, and use nixpkgs' generic aarch64 SD image, `(modulesPath + "/installer/sd-card/sd-image-aarch64.nix")`, in place of `nixosModules.sd-image`. The host then also needs:

```nix
  # What a Pi 5 needs to reach an SD card root and nothing else. The
  # sd-image module's own list names modules the Raspberry Pi kernel does
  # not have, and the initrd build fails on the first one missing.
  boot.initrd.availableKernelModules = lib.mkForce [
    "mmc_block"
    "usbhid"
    "hid_generic"
    "usb_storage"
    "xhci_pci"
    "pcie_brcmstb"
    "reset-raspberrypi"
  ];
  boot.loader.grub.enable = false;
  boot.loader.generic-extlinux-compatible.enable = true;
  boot.loader.generic-extlinux-compatible.configurationLimit = 10;

  fileSystems."/" = {
    device = "/dev/disk/by-label/NIXOS_SD";
    fsType = "ext4";
    options = [ "noatime" ];
  };
```

nixtune turns on `hardware.raspberry-pi.firmware.uboot.enable`, which a board needs to boot on this path, and writes the card's overlay both into `config.txt` and onto the generation's device tree. The difference that matters: nixos-hardware has no binary cache, so the Raspberry Pi kernel is compiled from source, which takes hours under emulation.

Moving a running player from nixos-hardware to nixtune's board modules means a new SD card. nixos-raspberrypi keeps each generation's kernel, initrd and device trees on the firmware partition, which its image makes 1 GB, and the generic aarch64 image makes about 30 MB.

### 1. Build the image

**workstation**, in the repository:
```fish
nix build .#packages.aarch64-linux.sd-image
```
```fish
ls result/sd-image/
```

That lists one `.img`; use its name in place of `<name>.img` below. Then find the card:

```fish
lsblk
```

The card is the disk that was not there before you put it in; call it `sdX` below. Unmount its partitions if your desktop mounted them, then write the image:

```fish
sudo dd if=result/sd-image/<name>.img of=/dev/sdX bs=4M status=progress conv=fsync
```

### 2. Grow the root partition offline

The image's root partition is only as big as the system. Grow it to fill the card here, before the first boot, because the image is built with the online resize off.

**workstation**
```fish
udisksctl unmount -b /dev/sdX1
```
```fish
udisksctl unmount -b /dev/sdX2
```
```fish
echo ", +" | sudo sfdisk -N 2 /dev/sdX
```
```fish
sudo partx -u /dev/sdX
```
```fish
nix shell nixpkgs#e2fsprogs --command sudo e2fsck -fy /dev/sdX2
```
```fish
nix shell nixpkgs#e2fsprogs --command sudo resize2fs /dev/sdX2
```
```fish
nix shell nixpkgs#e2fsprogs --command sudo e2fsck -fn /dev/sdX2
```

The last check must print only its summary line and no `Clear?` questions. The unmounts fail harmlessly if nothing was mounted.

### 3. First boot, on ethernet

Put the card in the Pi, plug in an ethernet cable, and power it on. A fresh card has fresh host keys, so forget any old ones for the name, then log in with your ssh key:

**workstation**
```fish
ssh-keygen -R player.lan
```
```fish
ssh admin@player.lan "hostname; df -h /; systemctl --failed --no-pager"
```

That should print `player`, a root filesystem the size of the card, and no failed units. MPD and the page are already running: `http://player.lan/host` works now, on ethernet.

### 4. Encrypt the secrets to the player

Read the player's host key as an age key:

**workstation**
```fish
ssh admin@player.lan cat /etc/ssh/ssh_host_ed25519_key.pub | nix shell nixpkgs#ssh-to-age --command ssh-to-age
```

Put the printed `age1...` in `.sops.yaml` as `player`. Then make the secrets file without the plaintext ever touching a disk: it is staged in `$XDG_RUNTIME_DIR`, which is in memory, and every check prints a length, not a value.

**workstation**, in the repository:
```fish
nix shell nixpkgs#mkpasswd --command mkpasswd -m yescrypt > $XDG_RUNTIME_DIR/hash
```
```fish
string length < $XDG_RUNTIME_DIR/hash
```

That must print 73. Then the wifi passphrase:

```fish
read -s -P "MyNetwork passphrase: " psk
```
```fish
printf 'user-password: %s\nwifi-psk: PSK=%s\n' (cat $XDG_RUNTIME_DIR/hash) $psk > $XDG_RUNTIME_DIR/player.plain.yaml
```
```fish
mkdir -p secrets
```
```fish
nix shell nixpkgs#sops --command sops --encrypt --filename-override secrets/player.yaml $XDG_RUNTIME_DIR/player.plain.yaml > secrets/player.yaml
```
```fish
rm $XDG_RUNTIME_DIR/player.plain.yaml $XDG_RUNTIME_DIR/hash
```
```fish
set -e psk
```
```fish
nix shell nixpkgs#sops --command sops --decrypt --extract '["user-password"]' secrets/player.yaml | string length
```

That must print 73 again; sops-nix refuses an empty value. Then make the files visible to the flake:

```fish
git add .sops.yaml secrets/player.yaml
```

### 5. Deploy, still on ethernet

This builds on the Pi and switches to the new generation. `sudo` on the Pi asks for a password: on this first deploy it is still `change-me`, and from then on it is the one you hashed in step 4.

**workstation**, in the repository:
```fish
nixos-rebuild switch --flake .#player --target-host admin@player.lan --build-host admin@player.lan --sudo --ask-sudo-password
```
```fish
ssh admin@player.lan "nmcli -t -f NAME,DEVICE connection show --active"
```

The second command must list `MyNetwork` beside the wired connection. Deploy over the cable whenever the wifi settings change: the deploy itself travels over the network it is changing.

### 6. Unplug the cable

Power the Pi off, unplug the cable and power it on again. It comes up on wifi, and `player.lan` follows it, because the router names whichever interface holds the lease.

**workstation**
```fish
ssh admin@player.lan "ip -brief addr"
```

The wireless interface has an address and the wired one is down.

### 7. Use it

Open `http://player.lan/host` on the device you control the player from. Its QR tab shows a code that takes guests' phones to `http://player.lan/`. The first library scan starts two minutes after boot and runs in the background; on a large NFS library it can take days, and everything scanned so far is browsable while it runs.

### Changing it later

Edit `hosts/player.nix`, `git add` anything new, and run the same `nixos-rebuild switch` as step 5. To take a newer nixtune, run `nix flake update nixtune` first. Every deploy is a new generation, and the previous one is in the boot menu.

If the page fails to build with a segfault from `purs`, your nixpkgs is newer than the one the prebuilt PureScript compiler works with; pin your `nixpkgs` input to the revision in nixtune's own `flake.lock` until that is fixed upstream.

## Multiroom

With `services.nixtune.multiroom.enable`, a room can play another room's music in time with it, and serve its own music to other rooms. Each room is one nixtune host. There is no controller: every room runs the same two services, and grouping two rooms is a request to one of them.

A room playing alone is unchanged by multiroom: MPD plays into the deck and the deck writes the card. In a group one room leads. The leader's deck writes its mix, with every fade and crossfade in it and no level, to the room's stream instead of the card, and the leader's own Sendspin server sends that stream to the Sendspin player of every room in the group, its own included, with timestamps so they all play the same sample at the same moment. Because the fades are in the stream, every room hears the same crossfade at the same moment. MPD's output never changes for a group: it is the deck in every case.

Each room's level stays its own, alone or in a group, and is always the deck's. Alone, the deck applies it to the samples. In a group the player's samples do not pass through the deck, so the deck moves the level on a control of the card instead, in the same decibels and along the same motion: the card's own control where it has one, and on a card with none (HDMI, the headphone jack) a control named `nixtune` that the player's ALSA device adds with alsa-lib's softvol. The Sendspin player's own volume is held at 100, which leaves the samples alone, so nothing else in the chain scales them.

Two services run beside MPD and the deck on every room. `nixtune-room` is the room's coordinator and its Sendspin server in one process: it decides whose the room's card is, asks the deck's Conductor for it (`nixtune_group`), talks to the other rooms' coordinators through their nginx at `/room`, and reads the room's stream when the room leads. `nixtune-player` is sendspin-cli's player on the room's card, listening on port 8928 for the servers of the declared rooms and nothing else. The deck and the player never have the card open at once: the Conductor answers the coordinator only once the card is free, and the card goes back to the deck only after the player reports that it has closed the device.

Nothing a listener hears is cut. A room's card is handed over across a 40 ms ramp. A player's first sound is faded in over 300 ms by the server, since a room joins a group wherever the music is. Before a sounding player is let go, the deck takes the card's control down to silence over a quarter of a second. A pause in a group is the deck's own fade out, carried down the stream to every room. AirPlay is the exception by design: it cuts in at once.

On a room with `seamless.enable` off, where MPD writes the card itself, there is no deck in the sound path. MPD gains a second output, a fifo, and the coordinator switches MPD's two outputs instead. Such a room has no fades and no level of its own in a group.

Rooms authenticate each other with keys you generate once for the whole home. Every room has a server key and a player key, and every ordered pair of rooms (this room's server, that room's player) shares a pre-shared key. The public keys go in the Nix declaration; the private keys and the pre-shared keys go in each room's sops file. A server or player that does not hold the right keys for a pair is refused.

This section is the recommended way to set it up. It extends the Raspberry Pi walkthrough above, and uses two rooms, `kitchen` and `lab`; a home with more rooms differs only in the list of names.

### What you need first

- Every room set up as a single player with the walkthrough above, through step 6: booted, reachable over ssh, deployed from the repository, with its ssh host key's age key in `.sops.yaml`.
- Each room's hostname is its room name: lower case letters, digits and hyphens, starting with a letter. The coordinator takes the room name from `networking.hostName`. The walkthrough's `player` would become `kitchen` here.
- Every room can reach every other room by the name you give it, here `kitchen.lan` and `lab.lan`. The router's DNS names from the walkthrough are enough. A name that resolves to an IPv6 address first is fine.
- `ui.enable` left on (the default) on every room. The coordinators reach each other through the page's nginx.
- The rooms on one network with no firewall between them for ports 80 and 8928. The module opens both on each room.

### The files

Three new files in the repository, and two changes to existing ones:

```
rooms/keys.nix                 public keys, written by nixtune-room keys
rooms/peers.nix                every room and how to reach it
rooms/default.nix              the module every room imports
secrets/kitchen-multiroom.yaml the kitchen's private keys, encrypted
secrets/lab-multiroom.yaml     the lab's private keys, encrypted
.sops.yaml                     one new rule per room
flake.nix                      one host per room, each importing ./rooms
```

The multiroom secrets are kept in a file of their own per room rather than added to the room's existing secrets file, so that generating new keys for the home never touches anything else.

### 1. Generate the keys

`nixtune-room keys` makes every key and pre-shared key for the whole home in one run. It writes one plaintext file per room into the directory you give it, mode 0600, and refuses to overwrite anything, and it prints the public keys as a Nix attrset. Write the plaintext into `$XDG_RUNTIME_DIR`, which is in memory, and the public keys into the repository:

**workstation**, in the repository:
```fish
mkdir -p rooms
```
```fish
nix run github:harryprayiv/nixtune#nixtune-room -- keys --rooms kitchen,lab --out $XDG_RUNTIME_DIR/nixtune-room-keys > rooms/keys.nix
```

It prints `wrote` and a path for each room. `rooms/keys.nix` now holds `serverKey` and `playerKey` for each room. These are public keys, safe to commit.

### 2. Encrypt each room's keys to that room

Add one rule per room to `.sops.yaml`, beside the rules for the rooms' existing secrets files, each listing your key and that room's key:

```yaml
keys:
  - &admin age1youragepublickey
  - &kitchen age1thekitchenshostkey
  - &lab age1thelabshostkey
creation_rules:
  - path_regex: secrets/kitchen\.yaml$
    key_groups:
      - age:
          - *admin
          - *kitchen
  - path_regex: secrets/kitchen-multiroom\.yaml$
    key_groups:
      - age:
          - *admin
          - *kitchen
  - path_regex: secrets/lab\.yaml$
    key_groups:
      - age:
          - *admin
          - *lab
  - path_regex: secrets/lab-multiroom\.yaml$
    key_groups:
      - age:
          - *admin
          - *lab
```

Then encrypt each room's file and delete the plaintext. Every check prints a length, never a value.

**workstation**, in the repository:
```fish
nix shell nixpkgs#sops --command sops --encrypt --filename-override secrets/kitchen-multiroom.yaml $XDG_RUNTIME_DIR/nixtune-room-keys/kitchen.yaml > secrets/kitchen-multiroom.yaml
```
```fish
nix shell nixpkgs#sops --command sops --encrypt --filename-override secrets/lab-multiroom.yaml $XDG_RUNTIME_DIR/nixtune-room-keys/lab.yaml > secrets/lab-multiroom.yaml
```
```fish
rm -r $XDG_RUNTIME_DIR/nixtune-room-keys
```
```fish
nix shell nixpkgs#sops --command sops --decrypt --extract '["nixtune-room"]["server-key"]' secrets/kitchen-multiroom.yaml | string length
```
```fish
nix shell nixpkgs#sops --command sops --decrypt --extract '["nixtune-room"]["server-psk"]["lab"]' secrets/kitchen-multiroom.yaml | string length
```

Both must print 43, the length of a 32-byte key in unpadded base64url. Run the same two checks on `secrets/lab-multiroom.yaml`, with `kitchen` in place of `lab` in the second. Each room's file holds its server key, its player key, a `server-psk` for every room (this room's server with that room's player) and a `player-psk` for every room (this room's player with that room's server), its own pairing included.

### 3. Declare the rooms

`rooms/peers.nix` is every room in the home and how the others reach it. It is identical on every room, which is why it is one file every room imports:

```nix
# Every room in the home, identical on every room. serverKey and
# playerKey come from keys.nix, which `nixtune-room keys` wrote; host is
# how the other rooms reach this one.
let
  keys = import ./keys.nix;
in
{
  kitchen = keys.kitchen // {
    host = "kitchen.lan";
  };
  lab = keys.lab // {
    host = "lab.lan";
  };
}
```

A room's entry can also set `port`, when its page is not on port 80, and `outputDelay`, the milliseconds between its DAC's output and the sound leaving its speakers. That is 0 for a DAC feeding an amplifier with no DSP in between; a room with an active speaker or a DSP stage that delays the signal sets its delay here.

`rooms/default.nix` is the module every room imports. It takes the room from the hostname, the peers from `peers.nix`, and the room's own keys from its sops file, and turns multiroom on only once that file exists, so a new room plays alone until its keys are in place:

```nix
# Multiroom for every room. Every room imports this one file: the peers
# and the acoustics are the same everywhere, and each room takes its own
# keys from its own sops file. The room is the host's name.
{ config, lib, ... }:
let
  peers = import ./peers.nix;
  rooms = lib.attrNames peers;
  room = config.networking.hostName;

  # Encrypted to this room's ssh host key, so it can exist only after the
  # room has booted once. Until it does, the room plays alone.
  sopsFile = ../secrets + "/${room}-multiroom.yaml";
  haveKeys = builtins.pathExists sopsFile;

  # The server's key and PSKs are read by nixtune-room, the player's by
  # nixtune-player. A changed secret restarts the service that reads it.
  forServer = {
    inherit sopsFile;
    owner = "nixtune-room";
    restartUnits = [ "nixtune-room.service" ];
  };
  forPlayer = {
    inherit sopsFile;
    owner = "nixtune-player";
    restartUnits = [ "nixtune-player.service" ];
  };
  path = name: config.sops.secrets.${name}.path;

  # The account you log in with. It joins the nixtune-room group, so
  # `nixtune-room ctl` works over ssh without sudo.
  operator = "admin";
in
{
  config = lib.mkIf haveKeys {
    sops.secrets = {
      "nixtune-room/server-key" = forServer;
      "nixtune-room/player-key" = forPlayer;
    }
    // lib.genAttrs (map (r: "nixtune-room/server-psk/${r}") rooms) (_: forServer)
    // lib.genAttrs (map (r: "nixtune-room/player-psk/${r}") rooms) (_: forPlayer);

    users.users.${operator}.extraGroups = [ "nixtune-room" ];

    services.nixtune.multiroom = {
      enable = true;
      inherit room peers;
      # Milliseconds of sound travel, the same on every room; see
      # Acoustics below.
      acoustics = { };
      secrets = {
        serverKeyFile = path "nixtune-room/server-key";
        playerKeyFile = path "nixtune-room/player-key";
        serverPskFiles = lib.genAttrs rooms (r: path "nixtune-room/server-psk/${r}");
        playerPskFiles = lib.genAttrs rooms (r: path "nixtune-room/player-psk/${r}");
      };
    };
  };
}
```

The secret names are the paths inside the room's sops file, so `nixtune-room/server-psk/lab` is both the key sops-nix reads and the file it writes, `/run/secrets/nixtune-room/server-psk/lab`.

`flake.nix` makes one host per room, from the same list of names, each importing `./rooms` and its own `hosts/<room>.nix` (the walkthrough's `hosts/player.nix`, with the room's hostname and its own secrets file):

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixtune = {
      url = "github:harryprayiv/nixtune";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      sops-nix,
      nixtune,
    }:
    let
      lib = nixpkgs.lib;

      # One host per room, named after it; peers.nix is the list.
      rooms = lib.attrNames (import ./rooms/peers.nix);

      # Each room imports its own board's module from its hosts file, or
      # every room is a Pi 5 and this list says so once.
      room =
        name:
        lib.nixosSystem {
          modules = [
            nixtune.nixosModules.raspberry-pi-5
            sops-nix.nixosModules.sops
            nixtune.nixosModules.default
            nixtune.nixosModules.sd-image
            {
              sdImage.compressImage = false;
              sdImage.expandOnBoot = false;
            }
            ./rooms
            (./hosts + "/${name}.nix")
          ];
        };
    in
    {
      nixosConfigurations = lib.genAttrs rooms room;

      # nix build .#packages.aarch64-linux.kitchen is the kitchen's SD image.
      packages.aarch64-linux = lib.genAttrs rooms (
        name: self.nixosConfigurations.${name}.config.system.build.sdImage
      );
    };
}
```

A room added later is a new entry in `peers.nix`, a new `hosts/<room>.nix`, and the walkthrough for its card; the flake picks it up from the list. Its keys need the steps under Adding or removing a room.

### 4. Deploy every room

Make the new files visible to the flake, then deploy each room the way the walkthrough does. Deploy every room in the same sitting: a room's keys only work with the keys of the same run on the other rooms.

**workstation**, in the repository:
```fish
git add rooms secrets/kitchen-multiroom.yaml secrets/lab-multiroom.yaml .sops.yaml flake.nix
```
```fish
nixos-rebuild switch --flake .#kitchen --target-host admin@kitchen.lan --build-host admin@kitchen.lan --sudo --ask-sudo-password
```
```fish
nixos-rebuild switch --flake .#lab --target-host admin@lab.lan --build-host admin@lab.lan --sudo --ask-sudo-password
```

The first deploy builds nixtune-room (Haskell) and the Sendspin player (Python) on each Pi, running both test suites, which takes a while on a Pi.

### 5. Check each room

The group membership from `rooms/default.nix` takes effect on a new login, so these are fresh ssh sessions.

**workstation**
```fish
ssh admin@kitchen.lan "systemctl is-active nixtune-room nixtune-player; nixtune-room ctl status"
```

That prints `active` twice and a status line starting `status room=kitchen intent=own` with `path=direct` in it. Then check that the secrets arrived, by length only:

```fish
ssh -t admin@kitchen.lan "sudo wc -c /run/secrets/nixtune-room/server-key /run/secrets/nixtune-room/player-key"
```

Each is 43 bytes. Repeat both for `lab.lan`.

### 6. Group the rooms

Open the host page of any room and go to Rooms. Every declared room has a row there. Start music on the lab from its own page, then on the kitchen's page press Follow on the lab's row. The kitchen's row reads Follower and the lab's Leader, and the kitchen plays the lab's music. Leave on the kitchen's own row takes it back to its own queue.

The same from a shell, with `nixtune-room ctl` on the room that changes:

**workstation**
```fish
ssh admin@kitchen.lan "nixtune-room ctl follow lab"
```

It prints `ok` once the kitchen is playing the lab's music. To take the kitchen back to its own queue:

```fish
ssh admin@kitchen.lan "nixtune-room ctl own"
```

The lab keeps its stream up for ten seconds (`multiroom.timing.audienceGrace`) in case someone joins again, then takes its card back and plays alone.

### Using a group

The Rooms view says what each room is, in one word:

| Role | What it means |
| --- | --- |
| Leader | its music is playing in other rooms too |
| Follower | it is playing another room's music, in time with it |
| Alone | it is playing its own music to itself |
| Silent | its speaker is off, by request |
| Taken over | AirPlay or another renderer has its speaker |

Each button is one change of that, worded from the room whose page you have open ("this room"). On another room's row: Follow makes this room a follower of that room's group, Lead makes that room a follower of this room's, Bring here is Follow and then silences that room, Release sends that room back to being alone, and Silence turns that room's speaker off (two presses). On this room's own row: Leave, Lead all (every other room follows this one) and Silence.

The lead can change hands while music plays. Asking a leader to follow one of its own followers lets that follower go first and pauses the old leader's music, and the follower becomes the leader.

The view is drawn as a mixing board. Every room is a channel strip with its own fader, which talks to that room's deck: a room's level is its own, alone or in a group, and the same fader number gives the same loudness in a room whether it is alone, leading or following. Under the fader is the channel's timing, the time that room's sound is taken to need to reach the focus room, with a button either side to move it a millisecond at a time while the group plays.

The last strip is the master. It is the level of the loudest room of this room's group, leader or follower, shown again, and moving it moves every room of the group by the same number of decibels, so the rooms keep their distances. Nothing on a player holds a master level, and it is on this view and nowhere else, so the volume anywhere else on the page is always one room's own.

Under the board are the mixes. A mix is a level for each room and the group's timings under a name, and one press recalls it: every room goes to its level over Kissaten mode's fade, along its glide, whether or not the mode is on. Save keeps the board as it stands under the name typed, in this browser, and `nix` beside a saved mix shows the declaration that puts it in `multiroom.presets`, where every browser has it.

While a room follows another, the music is the leader's: play, pause, skip and the queue are on the leader's page. The follower's own page shows its own paused queue.

Every request goes to the coordinator of the room it is about, from the page or with `nixtune-room ctl <request>` on that room, and is answered `ok` or `refused <reason>`:

| Request | What it does |
| --- | --- |
| `follow <room>` | This room plays `<room>`'s music. Its own MPD pauses where it was. |
| `own` | This room goes back to its own queue, paused where it left it. |
| `silence` | This room's speakers go quiet. A room that others are following keeps serving them. |
| `pin <room>` | The room whose listening spot the group's timing is aligned to (see Acoustics), on the leader. `unpin` lets the leader choose again. |
| `calibrate <focus> <room> <ms>` | The click track to two rooms of a group, on the leader, with `<room>`'s click that many milliseconds early. `calibrate off` brings the music back. |
| `travel <focus> <room> <ms>` | Set the travel time from `<room>` to the listening spot in `<focus>` while the rooms run, over the declared one; `declared` in place of the number drops it. Any room takes it, and it is gone at a restart. |
| `zone leave` | This room stands apart from the zone it is declared in, on its own queue, until it is asked to rejoin. Kept through restarts. Asked of a zone's leader, it splits the zone (see Zones). |
| `zone rejoin` | This room is part of its zone again. |
| `status` | One line: what this room intends, what it follows, who follows it, the path its card is on, whether it stands apart from its zone, and whether its zone's AirPlay is playing through it. |

The refusals are `unknown-room` (not declared), `self`, `interrupted` (an AirPlay stream holds the room), `busy` (another request for this room is still waiting), `source-unreachable` (the leader's coordinator did not answer), `player-unreachable` (nothing listens on this room's player port: its `nixtune-player` is not running, or is still waiting for its card), `player-unpaired` (the player turned the leader's server away: the two rooms' keys are from different runs), `player-not-ready` (the player was reached and never reported itself available) `not-in-group` (a calibration named a room that is not playing in this group), `in-zone` (the room's speaker is its zone's, so it goes where the zone's leader goes), `no-zone` (the room is declared in no zone) and `renderer-playing` (AirPlay is playing to this room's zone, and the room stays where it is until that stops). The page shows each of these in words on the room's row.

A follower that loses its leader, because the leader rebooted or dropped off the network, keeps trying to reach it for three minutes (`multiroom.timing.orphanTimeout`), longer than a Pi takes to reboot, and then goes back to its own queue, paused. A room of a zone is the exception: it waits for its zone's leader for as long as it takes.

AirPlay still works on every room. Each room's own receiver plays in that room. When an AirPlay stream starts on a room that is following, the room steps out of the group for as long as the stream lasts, and goes back to following when it ends; the leader keeps its place for up to thirty minutes (`multiroom.timing.maxSuspension`). When AirPlay starts on a leader's own receiver, its followers keep playing the leader's music. To send AirPlay to several rooms at once, declare them as a zone and send to the zone's receiver (see Zones).

The `/room` websocket that pages and peers use speaks the same requests, one per line, and anyone on the LAN can send them, as anyone on the LAN can send MPD commands to the page's websocket. Port 8928, which carries the audio, accepts only the declared rooms' servers, through Noise with the pre-shared keys.

### Zones

A group is formed by asking, and lasts until a room leaves or restarts. A zone is rooms that are declared to play together. It needs nobody to form it, it comes back together by itself after any restart, it is one listing on the Rooms view with one fader for all of its rooms, and it has an AirPlay receiver of its own that plays in every room of it.

```nix
services.nixtune.multiroom.zones.downstairs = {
  title = "Downstairs";
  leader = "living-room";
  rooms = [ "living-room" "kitchen" ];
};
```

Put it beside `peers` in the file every room imports: like `peers`, the declaration is the same on every room. `rooms` is 2 to 16 rooms, each a key of `peers`, and a room is in one zone at most. `leader` is the room whose queue the zone plays; the others follow it. Choose a room that is wired and always on, because a zone is silent while its leader is down. `title` is what the page calls the zone, and defaults to its name.

How it holds together: every room of a zone that is not its leader looks to the leader at every reconcile interval (two seconds) and follows whatever the leader is playing. No room stores the zone and no room tells another what to be, so there is nothing to get out of step. A room that boots is in its zone within a few seconds of its services starting. A zone whose leader restarts is whole again as soon as the leader answers.

On the Rooms view a zone is one frame. Its first strip is the zone's own: its title, whether it is whole or split, and one fader. That fader is the level of the loudest room standing in the zone, and moving it moves every one of those rooms by the same number of decibels, so they keep their distances. Each room's own fader, beside it in the frame, is that room's trim within the zone. The mixes under the board still recall a level for each room by name.

A zone goes where its leader goes. To group a whole zone with another room or another zone, use the buttons on its leader's strip: Follow on the other room's row makes the zone follow that room, and Release, or Leave on the leader's own page, brings it back. The zone's other rooms follow within a reconcile interval. Lead zone on a follower's strip plays that room's queue in the zone for now, by having the leader follow it. These groupings are temporary, as every group is; the zone itself is what comes back after a restart.

A room whose speaker is its zone's cannot be sent elsewhere by itself: `follow`, `own` and `silence` asked of it are refused `in-zone`. What it can be asked is to stand apart. Leave zone on its strip (two presses, since its music stops), or from a shell:

**workstation**
```fish
ssh admin@kitchen.lan "nixtune-room ctl zone leave"
```

The kitchen goes back to its own queue and is a room like any other until it is asked back, with Rejoin zone or:

```fish
ssh admin@kitchen.lan "nixtune-room ctl zone rejoin"
```

Standing apart is kept through restarts, in `/var/lib/nixtune-room` (listed in `services.nixtune.persistPaths`), so a room taken out for an evening does not walk back in when it reboots. Asked of the zone's leader, `zone leave` splits the whole zone: every room of it goes back to itself within a reconcile interval. Split on the zone's strip does that (two presses), and Re-form puts it together.

**AirPlay to a zone.** A zone's leader that has `renderers.airplay.enable` with AirPlay 2 runs a second AirPlay receiver beside its own, under the zone's title (`zones.<name>.airplay.name` changes it, and `airplay.enable = false` leaves it out). An iPhone then lists both: the room's own name, which plays in that room alone as it always did, and the zone's, which plays in every room of the zone, in time, each room at its own level. The sender's volume slider turns the whole zone down under those levels. It cuts in at once, as AirPlay does on a room, and the leader's music comes back where it was cut when the AirPlay stream ends.

The zone's receiver has no sound card. It is shairport-sync writing the group's stream format to a pipe, which the leader's Sendspin server reads and sends to every room of the zone, the leader's own player included. shairport-sync writes each frame one second before it is to be heard, and the rooms play it that second after it arrives, so a video on the sender stays in step with the sound. The sender's clock and the leader's differ by a few parts in a hundred thousand; the server takes a frame out of the stream or puts one in, a frame or two a second at the most that is likely, to hold the two together. The rooms stay in time with each other whatever the sender's clock does, since they all play the same frames. The zone's receiver listens on TCP 7001 and uses UDP 6012 to 6021 and TCP and UDP 6232 to 6263, each the next range after the room's own; the firewall is opened for them.

To check a zone from a shell, with no secret in what is printed:

**workstation**
```fish
ssh admin@kitchen.lan "nixtune-room ctl status"
```

A room at home in its zone reads `intent=following source=<leader>` and `apart=no`. The leader reads `audience=` with the zone's other rooms in it, and `rendering=airplay` while the zone's receiver is playing. On the leader, the receiver is its own unit:

```fish
ssh admin@living-room.lan "systemctl is-active nixtune-zone-airplay.service"
```

```fish
ssh admin@living-room.lan "journalctl -u nixtune-zone-airplay.service -n 30 --no-pager"
```

Not built: choosing a zone's rooms from the page (they are declared, and changing them is a deploy of every room, as changing `peers` is); a zone's volume that Home Assistant or `setvol` can move, since the zone's fader is the page's and a level set any other way moves one room; and a leader that hands over when it is down.

### Acoustics

A group plays in time at each room's card. Sound then takes time to travel, about 2.9 milliseconds per metre, so a listener standing in one room hears that room's speakers before the speakers in the next room. `multiroom.acoustics` declares those travel times, and the leader has each room play early by its travel time, so the sound from every room arrives together at one listening spot, the focus. The room you stand in plays last.

`acoustics.<focus>.<room>` is the number of milliseconds from `<room>`'s speakers to the listening spot in `<focus>`. Each direction is its own number: the lab heard from the kitchen is `acoustics.kitchen.lab`, and the kitchen heard from the lab is `acoustics.lab.kitchen`. They need not be equal. Leave a room out of a focus where it cannot be heard.

```nix
acoustics = {
  kitchen.lab = 31;
  lab.kitchen = 28;
};
```

The numbers are found by ear, from the page. With this room playing in a group, the Rooms view offers a calibration: stand where you listen in this room, pick one other room of the group, and the music stops while the two rooms play a click every three quarters of a second on a faint bed of noise. Move the slider until the two clicks are heard as one. Two balls bounce with the clicks, each landing as its own room's click leaves its speakers. Done puts the time in force on every room at once, until a room restarts. To keep it, declare the line the page prints, `services.nixtune.multiroom.acoustics.<this room>.<other room> = <ms>;`. Turn this room down and the far room up while you do it, so the far room is not drowned. To measure the other direction, stand in the other room, open that room's page, and calibrate from there.

A slider under zero means this room's own sound is the late one, which a television or a receiver on its output does. Measure from the other room as well, then declare half the sum of the two numbers as the travel both ways and half their difference as the late room's `outputDelay`.

The focus is the room pinned with Pin focus on the Rooms view; with none pinned it is the leader while the leader plays its own stream, and otherwise the first room of the group by name. Declare the same table on every room, in `rooms/default.nix`: a leader aligns with its own copy, so a room that lacks a line aligns that pair at the card.

Without `acoustics` every room is aligned at its card, which is right for rooms you cannot hear from each other.

### Adding or removing a room, or replacing the keys

The pre-shared keys are per pair of rooms, so a change to the list of rooms is a new run of `nixtune-room keys` for the whole home: run step 1 with the new list into an empty directory (it writes `rooms/keys.nix` again), add or remove the `.sops.yaml` rules, run step 2 for every room, edit `peers.nix`, and deploy every room in the same sitting. A room still holding keys from the earlier run is refused by the others until it is deployed. The same procedure replaces every key, for instance after a card is lost.

### Troubleshooting

Every check here prints states and log lines, never a secret.

**workstation**
```fish
ssh admin@kitchen.lan "systemctl is-active mpd nixtune-deck nixtune-room nixtune-player; nixtune-room ctl status"
```
```fish
ssh admin@kitchen.lan "cat /proc/asound/cards"
```
```fish
ssh admin@kitchen.lan "journalctl -b -u nixtune-deck -u nixtune-room -u nixtune-player --no-pager -n 100"
```

The first must print `active` four times, and the second must list the room's card: a room whose kernel has no sound card plays nothing in any mode, and the deck's journal then says `Cannot get card index` once a second. The Rooms view shows a failed request's reason on the room's row. These are the journal lines that matter, and what each one means:

| Log line | Meaning |
| --- | --- |
| `group: the card is the player's, the stream is on` | The deck, on a leader: what the coordinator asked for is so. `the deck's` and `off` are a room alone. |
| `group: taking the card's sound down for a handover` | The deck is giving up a card that was sounding, over its 40 ms ramp. |
| `group: taking the card's control down before the player is let go` | The deck's hush before a sounding player is released. |
| `the server key's public half is ..., but this room is declared with ...` | nixtune-room refuses to start: the room's server key and its `serverKey` in `keys.nix` are from different runs of `nixtune-room keys`. |
| `PSK for <room>: ...` | A pre-shared key file is missing or is not a 32-byte key. Check the lengths as in step 5. |
| `<room>'s player: does not hold this server's PSK (it answered with the Sentinel); its pairing store needs provisioning` | That room's player has keys from a different run. Deploy every room from the same run. |
| `<room>'s player: answered with client_id ..., not the declared player key` | The player that answered is not the one `peers.nix` declares for that room: a wrong `host`, or keys from a different run. |
| `<room>'s player: ... (Connection refused); trying again while it is held` | Nothing listens on that room's port 8928 yet. Normal for a moment while a player restarts. If it lasts, that room's `nixtune-player` is failing: read its own journal. |
| `<room>'s player: said goodbye: another_server` | Another room's server took that player. Once, at a change of leader, is normal. Repeating every few seconds means two rooms each believe they lead the other. |
| `Audio device 'nixtune' not found. Waiting for it to become available.` | The player started while another program had the card open, and waits for it. |
| an `aplay` or `sendspin` line ending `Assertion ... failed` from alsa-lib | The player's ALSA device is one the card does not take. The player dumps core at every start and nothing listens on 8928. |
| `<source> did not answer hold <room>: ...` | The follower could not reach the leader's coordinator through `http://<leader's host>/room`: a name that does not resolve, a leader that is down, or one without multiroom enabled. |
| `the player did not report the DAC closed within 3 seconds; going on` | The player's stop hook did not reach the coordinator. The coordinator waits three seconds and goes on. |
| `nixtune_group ... was refused` or `failed` | The deck did not do what the coordinator asked; the coordinator asks again at its next tick, two seconds later. |
| `calibration: the click track is on` | A calibration is running; the music is paused and the clicks are the only sound. |
| `<room>'s player is a second behind; a chunk was dropped` | That room's network or player fell more than a second behind the group. A weak wifi link is the usual cause. |

On a card with no control of its own, `nix shell nixpkgs#alsa-utils --command amixer -D hw:CARD=<card id> sget nixtune` on the room shows the control the player's device adds. It exists from the player's first start.

### What the network carries

A group streams uncompressed PCM at `multiroom.streamFormat`. A deck on a DAC mixes at 96 kHz and brings its mix down to 48 kHz for the stream, by a whole factor only; an HDMI room mixes at 48 kHz already. That is 48 kHz, 24 bits, stereo, about 2.3 Mbit/s to each room in the group, the leader's own player included, which stays on the leader. Every room must use the same stream format, so rooms whose decks run at rates of the two families, 44.1 and 48 kHz, cannot share a group until `seamless.format` is set on one of them. FLAC in the stream is planned.

### Testing a change to multiroom

`checks.x86_64-linux.multiroom` boots two rooms in VMs, with the player on snd-aloop in place of a DAC, and checks a whole cycle: both rooms start alone, the lab plays, the kitchen follows, both players receive and play the stream for a minute with no underflow or dropped chunk, the kitchen goes back to its own queue, and a player started while something else holds the card waits for it. It needs a machine with KVM:

**workstation**, in a checkout of nixtune:
```fish
nix build .#checks.x86_64-linux.multiroom -L
```

`checks.x86_64-linux.zones` boots the same two rooms declared as one zone that the lab leads, and checks that the kitchen comes into the zone with nobody asking, is refused when asked to go elsewhere, comes back after either coordinator restarts, stands apart through a restart and rejoins, that the leader standing apart splits the zone and its return re-forms it, and that a renderer for the group (a tone written to the leader's pipe, standing in for the zone's AirPlay receiver, which needs a sound card the VMs lack) pauses the leader's music, plays in both rooms with no dropped chunk and gives the stream back:

```fish
nix build .#checks.x86_64-linux.zones -L
```

`checks.x86_64-linux.rehearsal-zone` builds the system of a zone's leader with a USB DAC and AirPlay 2, which is where the zone's receiver and its ports are evaluated; it needs no KVM.

The VM rooms have no sound card and so no deck: they take the path where the coordinator switches MPD's two outputs. The path every real room takes, through the deck's Conductor, is covered by the deck's and the coordinator's own test suites (`nix build .#nixtune-deck .#nixtune-room`) and by real rooms, not by a VM. `checks.x86_64-linux.rehearsal-multiroom` only builds a room's system, which is quicker and needs no KVM. Neither can show how well the rooms keep time with each other or whether a handover pops: that needs real rooms and ears.

## Hardware

The hardware is two choices: `hardware.board`, the computer, and `hardware.audio`, where the sound leaves it. A combination the board does not have, such as the headphone jack on a Pi 5 or HDMI on a machine that is not a Pi, fails the build with a message that says why. Where this README says the DAC, read the room's output.

Only the Raspberry Pi 5 has been run on hardware, with the HiFiBerry DAC2 HD and with HDMI, and only on the nixos-hardware path. Every other board, output and HiFiBerry card below, and every board on nixtune's own raspberry-pi modules, has been checked by evaluating its configuration to a system, against nixos-hardware's Raspberry Pi kernel 6.18.50 and nixos-raspberrypi's 6.18.59; the card names, control names, overlay parameters and device strings come from the kernel and alsa-lib sources. Expect to be the first to play through them, and see Finding a card's names if one does not appear as described.

### Minimum hardware

A 64-bit Raspberry Pi with at least 1 GB of memory:

| Board | `hardware.board` | Memory | Building on the Pi |
| --- | --- | --- | --- |
| Raspberry Pi 5, 500, Compute Module 5 | `pi5` | 1 GB or more | with 4 GB or more; done on 8 GB |
| Raspberry Pi 4 B, Compute Module 4 | `pi4` | 1 GB or more | with 4 GB or more; not yet tried |
| Raspberry Pi 400 | `pi400` | 4 GB | not yet tried |
| Raspberry Pi 3 B, 3 B+, 3 A+ | `pi3` | 1 GB (512 MB on the 3 A+) | no |
| Raspberry Pi Zero 2 W | `zero2w` | 512 MB | no |

The Pi 1, Pi 2, original Zero and Zero W are not supported. They are 32-bit, nixpkgs has no binary cache for them, so every package would compile on your workstation under emulation, and both Raspberry Pi layers' kernels for this setup are 64-bit. The Zero 2 W and the 3 A+, with 512 MB, are below the 1 GB this is meant for and have not been tried; a single room without multiroom is the most to expect of them.

Memory matters most for building. The reference Pi 5 has 8 GB and builds its own generations only with Nix's parallelism turned down (`max-jobs` and `cores` in the walkthrough), so a board with less than 4 GB should always be deployed from the workstation (see On another board, or without a DAC). Playing needs much less: MPD, nginx and the helpers are small, and multiroom adds the Sendspin player, a Python program.

An SD card of 16 GB or more: each generation keeps its own system, and a few of them are kept so you can roll back. Ethernet or wifi both work; a stereo stream is a few megabits even in a multiroom group.

Any computer that is not a Pi and runs NixOS works too, with `board = "other"` and a USB DAC.

### Outputs

| `hardware.audio` | Boards | What it is | Volume | Bit-perfect |
| --- | --- | --- | --- | --- |
| `dac2hd` | any Pi | HiFiBerry DAC2 HD, the reference | the card's `DAC` control | yes |
| `hifiberry` | any Pi | the HiFiBerry card `hardware.hifiberry` names | the card's control, where it has one | yes, on the DACs |
| `headphones` | Pi 3, Pi 4 B | the 3.5 mm jack | the card's `PCM` control | no: 16 bits, 48 kHz at most |
| `hdmi` | any Pi | the HDMI port, to a TV or AV receiver | MPD's software volume | no: converted by alsa-lib's HDMI plugin |
| `usb` | any | a USB DAC or sound card | its control, if `card.mixer` names one | yes, unless `card.convert` |
| `hat` | any Pi | any other DAC HAT | its control, if `card.mixer` names one | yes, unless `card.convert` |
| `none` | any | no sound, for a rehearsal VM | MPD's software volume | n/a |

The Volume column is where the level goes when MPD writes the card itself (`seamless.enable` off). With `seamless.enable` on, the default, nixtune-deck applies the level to the samples on every output and holds a card's control at 0 dB; in a multiroom group it moves the level on the card's control, or on a softvol control the player's device adds where the card has none (see Volume, and every change of what is audible, and Multiroom).

**dac2hd** is a Raspberry Pi with a HiFiBerry DAC2 HD. The DAC's overlay, `hifiberry-dacplushd`, goes into `config.txt`, where the GPU firmware applies it. On nixos-hardware it is also applied at build time onto the generation's device tree, with its compatible string rewritten for the board, because nixpkgs skips an overlay whose compatible string does not match the board, so that whichever device tree U-Boot is given carries it. On nixtune's raspberry-pi modules the firmware boots the kernel with the tree it built, and `config.txt` is the only place the overlay goes. The ALSA card is addressed by name, `sndrpihifiberry`, so the Pi's own audio devices cannot take its place by renumbering. Volume is the card's hardware control, `DAC`. This is the best output nixtune has, and the one to buy for if you are buying.

**hifiberry** is any HiFiBerry card, named by product in `hardware.hifiberry`; see HiFiBerry cards below. The card's overlay, with any parameter it needs, goes into `config.txt` the same way as the DAC2 HD's, and the card is `sndrpihifiberry` too. `audio = "dac2hd"` and `audio = "hifiberry"` with `hifiberry = "dac2hd"` are the same output.

On every output but `headphones`, the Pi's own analog audio is switched off in `config.txt` (`dtparam=audio=off`) and its driver, `snd_bcm2835`, is not loaded, so `/proc/asound/cards` lists only the card that plays.

**headphones** is the Pi's own 3.5 mm jack, on a Pi 3 B, 3 B+, 3 A+ and Pi 4 B. It is a PWM output from the SoC, not a DAC: it takes 16 bits at up to 48 kHz, so MPD resamples and reduces anything better, and its noise floor is audible on good speakers. It is fine for a kitchen radio or a first try, and it needs nothing but a cable. Volume is the card's `PCM` control; if `amixer` on your Pi shows another name, set `hardware.card.mixer` to it.

**hdmi** sends digital audio to a TV or an AV receiver over one of the Pi's HDMI ports: `hardware.hdmiPort` 0 (the default; next to the power connector on a Pi 4 and Pi 5) or 1. The Pi 3 and Zero 2 W have one port, 0. The TV or receiver must be connected, and on, when the Pi boots: the Pi only offers HDMI audio to a display that says it takes audio. The Pi's HDMI accepts audio only in IEC958 frames, so every program reaches it through alsa-lib's HDMI plugin, and MPD converts to what the plugin takes. The port has no volume control of its own, so the level is applied to the samples; leave the page at 100 and use the receiver's volume for the best result. On nixos-hardware this output turns on the Pi's display driver (`vc4-kms-v3d`), which the others leave off. nixos-raspberrypi keeps the display driver on for every output, and every output but this one turns its HDMI audio off (`noaudio`).

**usb** is a USB DAC or sound card, named by its ALSA card id in `hardware.card.id`. Most USB DACs take every rate and depth they advertise, so MPD hands them the file as it is. If MPD's log says it cannot open the output for some files, the card refuses those formats: set `hardware.card.convert = true` and MPD converts them. Set `hardware.card.mixer` to the card's volume control if it has one; without it, MPD's software volume is used. On a computer that is not a Pi, this is the output to use.

```nix
    hardware = {
      board = "pi4";
      audio = "usb";
      card = {
        id = "DAC";
        mixer = "PCM";
      };
    };
```

**hat** is any other sound card on the Pi's GPIO header, named by `hardware.card.id`, with `hardware.card.overlay` set to the device tree overlay its maker's instructions give for the `dtoverlay=` line in `config.txt`. A HAT that the firmware recognises from its own EEPROM needs no overlay; leave it null. The overlay is applied the same way as the DAC2 HD's. Check the card id and control on your Pi as below, since a maker can rename either. A HiFiBerry card is `hifiberry`, not `hat`.

```nix
    hardware = {
      board = "pi5";
      audio = "hat";
      card = {
        id = "IQaudIODAC";
        mixer = "Digital";
        overlay = "iqaudio-dacplus";
      };
    };
```

**none** plays into a null output, for a rehearsal VM where everything but the sound is exercised.

AirPlay and multiroom follow the output: AirPlay plays to the same device MPD does, with the card's control or, on HDMI, its own software volume, and a room's multiroom player converts on the outputs where MPD converts.

### HiFiBerry cards

`hardware.hifiberry` takes the card's product name. The overlay, the volume control and whether MPD converts come with it; the ALSA card is `sndrpihifiberry` for all of them. `nix/module/cards.nix` is the table, with the kernel source each fact comes from.

| `hardware.hifiberry` | Card | Overlay | Volume control | MPD converts |
| --- | --- | --- | --- | --- |
| `dac2hd` | DAC2 HD | `hifiberry-dacplushd` | `DAC` | no |
| `dacplus`, `amp2`, `amp4` | DAC+ (standard), Amp2, Amp4 | `hifiberry-dacplus-std` | `Digital` | no |
| `dacplus-pro`, `dac2-pro` | DAC+ Pro, DAC2 Pro | `hifiberry-dacplus-pro` | `Digital` | no |
| `dacplus-adc` | DAC+ ADC | `hifiberry-dacplusadc` | `Digital` | no |
| `dacplus-adc-pro`, `dac2-adc-pro` | DAC+ ADC Pro, DAC2 ADC Pro | `hifiberry-dacplusadcpro` | `Digital` | no |
| `dacplus-dsp` | DAC+ DSP | `hifiberry-dacplusdsp` | none | yes |
| `dac8x` | DAC8x (Pi 5 only) | `hifiberry-dac8x` | none | no |
| `dacplus-light`, `dacplus-zero`, `miniamp`, `beocreate` | DAC+ Light, DAC+ Zero, MiniAmp, Beocreate | `hifiberry-dac` | none | no |
| `digi` | Digi, Digi+ | `hifiberry-digi` | none | no |
| `digi-pro`, `digi2-pro` | Digi+ Pro, Digi2 Pro | `hifiberry-digi-pro` | none | no |
| `amp` | Amp+ | `hifiberry-amp` | `Master` | yes: 48 kHz at most |
| `amp3` | Amp3 | `hifiberry-amp3` | `A.Mstr Vol` | yes: 24 and 32 bits only |
| `amp4-pro` | Amp4 Pro | `hifiberry-amp4pro` | `Digital` | no |
| `amp100` | Amp100 | `hifiberry-amp100` with `auto_mute` | `Digital` | no |

A card with no volume control gets MPD's software volume. `hardware.card.mixer` replaces a card's control if yours shows another name, and `hardware.card.convert = true` turns conversion on if MPD's log says it cannot open the output for some files. The `Digital` control on the pcm512x cards stops at 0 dB unless the overlay's `24db_digital_gain` is set, which nixtune does not do. The Studio cards are not in the table, because they register as `Soundcard` rather than `sndrpihifiberry`; use `hat` for them.

### Finding a card's names

On the player, with the card connected:

**player**
```fish
cat /proc/asound/cards
```

Each card is one line with its id in square brackets, such as `[Headphones     ]`, `[vc4hdmi0       ]` or `[DAC            ]`; that id is `hardware.card.id`. Then list its controls, with the id in place of `DAC`:

**player**
```fish
nix shell nixpkgs#alsa-utils --command amixer -c DAC scontrols
```

A line such as `Simple mixer control 'PCM',0` names a control; use the name in the quotes for `hardware.card.mixer`. A card that lists none has no hardware volume; leave `card.mixer` null. `amixer -c Headphones scontrols` on a Pi 4 shows the jack's control the same way.

### Adding a card for everyone

A HiFiBerry card missing from the table is one entry in `nix/module/cards.nix`: the overlay, its parameters, the mixer control, and whether MPD must convert for it. A card from another maker that more than a few people use deserves its own `hardware.audio` value, which is one entry in `outputs` in `nix/module/hardware.nix` with the ALSA card id as well.

## The library

### One index for every room

By default each room's MPD walks the whole library and reads every file's tags to build its own database. On a Pi reading a NAS over wifi that takes days, competes with the audio for the radio, and is lost whenever the room reboots before the walk ends.

The walk can be done once, on a machine that is good at it. That machine imports this flake's `nixosModules.index` and sets:

```nix
services.nixtune-index = {
  enable = true;
  musicDirectory = "/mnt/music/Music";
};
```

`musicDirectory` is the same folder the rooms mount as their library, so that a path means the same file everywhere. Each room then names the machine:

```nix
services.nixtune.library.index.host = "blade.lan";
```

A room that names an index keeps no database and never scans; its rescan timer is not installed. It asks the index what there is and opens the audio from its own mount as before. Its queue and the stickers on songs stay its own. Its saved playlists are kept on the index too, unless the room says otherwise; the next section is about that. The index answers on port 6602 (`services.nixtune-index.port`, `services.nixtune.library.index.port`) and walks the library ten minutes after boot and then daily (`rescan`). Over the network it can be read and, with `roomsMayScan` (on by default), asked to walk the library again; that is how a YouTube download made by a room gets into it, and what the page's rescan button does on such a room. Nothing can be queued on it or changed in the library through it. The account it runs as (`user`, by default one made for it) has to be able to read `musicDirectory`.

The index writes down what it holds once a minute (`status.every`), in Prometheus's text format, at `/run/nixtune-index-status/index.prom` (`status.file`). Add `status.directory` to the node exporter's textfile directories and the series `nixtune_index_*` are in Prometheus: whether it answers (`nixtune_index_up`), whether it is walking the library (`nixtune_index_walking`), how many tracks the database lists now (`nixtune_index_tracks`), MPD's own counts of songs, albums and artists (`nixtune_index_stats`), and when the database last changed. `nixtune_index_tracks` is the one that rises during a walk; MPD works its own counts out when a walk ends. `status.enable = false` turns it off.

While the index does not answer, a room goes on playing what is in its queue and cannot browse, search or add from the library until it is back. A room with no index named scans for itself, which is what a house of Pis alone uses; one of the Pis can also be the index for the others.

### One set of playlists for every room

A saved playlist used to be a file in one room's MPD, so each room had its own set. A room that names an index keeps its saved playlists on the index instead. The index is an MPD and has a playlist directory of its own, and the room's deck sends it every command about a saved playlist. There is one copy, so a playlist saved, edited, renamed or removed in one room is so in every room: on the page, and for any MPD client at either of the room's ports.

```nix
services.nixtune.playlists = {
  onIndex = true;        # the default on a room that names an index
  resume = "position";   # or "track", or "off"
};
```

Nothing has to be set on the index's machine: `services.nixtune-index.playlists.enable` and `playlists.stickers` are on by default. The playlists are in `playlists/` under `/var/lib/nixtune-index` and the stickers on them in `sticker.sql` beside it, so whatever keeps that directory across a reboot keeps them.

**A playlist is taken up where it was left.** While a room plays a queue that was loaded whole from a playlist, the deck keeps where that playlist is: which track, and how far into it. It is taken when the room is paused, stopped or given a new queue, and it moves from track to track while the room plays on. It is kept on the index, so it is the same for every room. When a queue is next made from that playlist and started with a plain play, in any room, it starts there: the page's play button on a saved playlist does that, and so does Home Assistant's `media_player.select_source`. Four things follow from how it is decided:

- Starting a playlist at one of its rows starts it at that row.
- A playlist asked for again while it is playing starts from the top.
- A playlist played to its end starts from the top. So does one left in the last ten seconds of its last track.
- A track left in its first five seconds is taken up at its start, and a track left in its last ten seconds is taken up at the start of the track after it.

`resume = "track"` takes a playlist up at the start of the track it was left in. `resume = "off"` starts every playlist from the top and keeps nothing. If the power goes, a playlist is taken up at the start of the track it was in, because the moment is written when something happens and not on a timer.

**The playlists a room already has.** Turning this on moves nothing. What a room saved before is still in that room's own MPD, and is no longer listed. This copies them to the index, and changes nothing on the room:

**workstation**
```fish
ssh kitchen.lan nixtune-playlists-to-index
ssh kitchen.lan nixtune-playlists-to-index --apply
```

The first line writes nothing and prints what the second would do, one line for each playlist. A playlist the index already has under that name with the same tracks is left alone, so running it again copies nothing. One whose tracks differ is copied as `NAME (room)` and never over the other. A line of a playlist for a file that is no longer in the library is left out and counted. Each playlist's colour and rule go with it. Run it once on each room.

**What the index lets the network do.** MPD has four permissions. The index gives clients on the network `read` always; `control`, which saving and changing a playlist needs, with `playlists.enable` or `roomsMayScan`; and `admin` with `playlists.stickers`, because MPD gives its `sticker` command to nobody with less, and a playlist's colour, its rule and where it was left are all stickers. `admin` is the whole of MPD's last permission: a machine on the network can then also stop the index (systemd starts it again), turn its one null output off and on, and mount storage into its database. Every room's own MPD already gives the same network all of that when `mpd.exposeOnLan` is set. To keep it from the network, set `services.nixtune-index.playlists.stickers = false`: the playlists are still shared, every page works a playlist's colour out from its name, a smart playlist's rule is not kept, and a playlist always starts from the top. A firewall rule that admits only the rooms to the index's port, with `openFirewall = false`, narrows who the network is.

**While the index does not answer**, a room plays on and its saved playlists cannot be listed, loaded or changed. A client is told which machine did not answer. A pause, a skip and the level do not wait for the index.

What it does not do:

- A host without the deck (no sound output, or no page) keeps its own playlists whatever the option says: the deck's Conductor is what sends playlist commands to the index.
- `save` keeps only what the index has. A file the index has not walked to yet (a YouTube download made a moment ago) is left out of a saved playlist, and the deck's journal says how many were.
- A command list that changes a playlist and the player together is refused whole. The page sends none.
- `load NAME RANGE POSITION`, MPD 0.23.1's load to a place in the queue, is refused. `load NAME` and `load NAME RANGE` work.
- The page still says "Kept on the player" above the saved playlists. The page was not changed.
- The index needs MPD 0.24 for the colours, the rules and where a playlist was left. Sharing the playlists does not.


The export is mounted read-only at `/srv/music` over NFS, as an automount with `nofail`, so a NAS that is down does not block boot, and with `soft` timeouts, so a NAS that stops answering gives MPD an error instead of a process stuck in the kernel. MPD's own `auto_update` is off, because on a large NFS library it installs inotify watches over the whole tree before it reports ready, and inotify never fires for NFS writes anyway. A timer runs `mpc update` two minutes after boot and daily instead. A first scan of a large library runs for days in the background; everything already scanned is browsable while it runs.

MPD's URIs are relative to its music directory, so changing the export would leave a database full of entries whose files are somewhere else. The export in force is recorded beside the database and checked before every MPD start, and a mismatch removes the database so the next scan rebuilds it.

Of MPD's nine playlist plugins only m3u and extm3u are on, because MPD needs them to load and list its own saved playlists. The library's own playlist files are indexed as a result and the page leaves them out. The rest stay off, so an album ripped as one file with a `.cue` is one long track.

## Volume, and every change of what is audible

One process on the player, `nixtune-deck` (`packages/nixtune-deck`, Haskell), carries the sound from MPD to the card, moves the level, and makes every change of what is audible: play, pause, previous, next, a seek, a scrub, and replacing the queue. It replaces an earlier pair of a shell helper and a dip-and-rise protocol in the page (`.inference/nixtune-asbuilt-redesign.allium` says why that failed), and a first version of the deck that could only dip the card's level around MPD's own hard cut.

MPD has no fade for a skip, a pause or a seek, and it cannot crossfade on request: it only overlaps two tracks at the natural end of one. So with `seamless.enable` on, which is the default, MPD's one output is a pipe into the deck, at the one fixed format seamless already converts everything to. MPD hands the deck its sound faster than real time, and the deck keeps the next stretch of the track in hand: the longer of the fade out and the natural crossfade, plus half a second. When something changes what plays, the deck fades the track out using that stretch of its own sound, and fades the new sound in over it the moment MPD sends it. In Kissaten mode the two fades are the same length, so a skip is a true crossfade from the middle of one track into the next, from one MPD decoder. Outside Kissaten mode the old sound fades out over `transitions.fadeOutMs` and the new one in over `transitions.fadeInMs`, overlapping. Nothing of the old track comes back: what MPD sends while it is carrying out the change is discarded, and what is left in the pipe when it answers is drained. A held skip scrubs in silence and the sound fades back in when it is let go. A pause fades out, and play resumes from what the room last heard, not from where MPD had read ahead to. Every wait has an end: if MPD does not answer within ten seconds the deck says so and takes the stream again.

How a sound fades depends only on what it is doing, and nothing about it is chosen. Wherever two sounds overlap, one going and one coming, both fade by equal power (the sine and cosine of the same angle), so the room's loudness holds steady through the whole crossfade. A sound going to silence or coming up from it, such as a pause or the first track after silence, fades with even loudness: its gain follows t to the power 5/3, so half way through it is half as loud, and the fade has no sudden start or end.

The deck also makes the crossfade at the natural end of a track. MPD's own crossfade weighs the two tracks by sine squared and cosine squared, which leaves the room 3 dB quieter at its middle, so while the deck streams it holds MPD's crossfade at 0. When the stretch the deck holds reaches the start of the next song, it splits it there: the end of the one track fades out and the next fades in under it, both by equal power, over the Kissaten fade in Kissaten mode and over `seamless.crossfade` seconds outside it (0 or null for none). A crossfade is never longer than half of either track, and two tracks too short for 300 ms of it join as MPD streamed them. With `seamless.enable` off the deck carries no sound and any crossfade is MPD's own: in Kissaten mode the deck sets it to the Kissaten fade, and outside it MPD keeps whatever crossfade it last had, since tracks of different formats cannot crossfade on that path anyway.

A change of level is applied to the samples, smoothly from one block of sound to the next, and the card's own control is set to 0 dB whenever the deck opens the card and left there. The page sends where the level should be and nothing in between. Outside Kissaten mode the level moves promptly: along an S-curve in decibels, fast, but never more than half a decibel in 10 ms, so a fast or erratic hand is an even change in the room with no steps in it. In Kissaten mode it moves along the glide chosen beside the fade knob:

- sneak (the default): an S-curve in decibels at about 1 dB a second, between 2 and 20 seconds, to move the room from one level to another without anyone noticing
- straight: gain in a straight line
- ease: gain along an S-curve, easing out of the old level and into the new
- settle: gain along the square root, most of the way at once and then settling
- linger: gain along the square, holding back and then going most of the way late

The last four take about a tenth of a second per decibel, between 0.6 and 4 seconds. A new level asked for while the level is still moving the same way carries on along the curve from where it had got to, so dragging the fader never stalls the level at the slow start of a curve.

Kissaten mode lengthens the fades to its fade knob (half a second to twelve), makes the natural crossfade that long too, and moves the level along its glide. The mode and its settings belong to the player, not to a browser: every page shows the same ones and they survive a restart. Settings stored by an earlier version carry over, with the glide set to sneak.

While it streams, the deck tells the pages each sound the room is hearing: which song, how far into it, whether it is coming in, going out or steady, and how long its fade has left. The page uses this to show both tracks of a crossfade in the queue and to change the record and the title in time with it.

The deck also stands in front of MPD as the Conductor. It listens on `mpd.port`, and MPD moves to `mpd.backendPort` on loopback, so every MPD client goes through the deck: the page's own MPD connection, Home Assistant, the AirPlay hooks, upmpdcli, the multiroom coordinator, `mpc` on the command line. Requests pass through unchanged, with five exceptions. A skip, a pause, a seek or a clear while music plays fades exactly as it does from the page. `setvol`, `volume` and `getvol` are the deck's level, because MPD's own volume write mutes the DAC2 HD. `status` and `currentsong` say the song the room is hearing and how far into it, since MPD runs a few seconds ahead. And a client waiting in `idle` is woken when the song the room hears changes, so a title changes when the song does and not a few seconds before. A command is read against the song the room hears: `next` near the end of a track goes to the track after the one you are hearing, even though MPD may already be on it. The fifth exception is the Conductor's own command, `nixtune_yield`, which MPD never sees. It is how anything else gets the sound card, and the Conductor is the one place that decides who has it. It is a hard cut: the music stops where it is with no fade of any length, the deck kills its aplay so the card's buffer is not played out, and the answer comes as soon as the card is free, a few hundredths of a second, without waiting for MPD. MPD is paused meanwhile and put back to what the room was hearing. The answer says whether MPD was playing (`yielded: playing` or `yielded: silent`). `nixtune-deck yield --conductor 127.0.0.1:6600` sends it from a shell and prints `playing` or `silent`. A fade is for a change somebody chose by ear; a renderer taking the card is not one, and one that is kept waiting starts late.

With `seamless.enable` off, MPD writes the card directly and bit-perfect, and nothing may touch the samples. The deck then owns only the level, writing the card through one long-running `amixer -s` in its own half-decibel steps, and a skip is MPD's own cut. On an output without a control (HDMI, or a card declared with no mixer) it moves MPD's software volume instead. The level still moves promptly or along the glide. A host with no real card has no deck, and MPD is on `mpd.port` itself.

To watch what the deck does, `journalctl -u nixtune-deck -f -o short-precise` on the player shows every change of phase, every command as it goes to MPD and every natural crossfade, with the time of each to the microsecond.

The Conductor has further commands of its own, which MPD never sees either. `nixtune_fade LEVEL MS`, `nixtune_mute MS` and `nixtune_unmute MS` move the level over exactly the milliseconds given, whatever the mode, for a client that keeps its own time, such as Home Assistant fading a room's lights and its sound together. A mute keeps the level it left, and an unmute goes back to it if nothing has set the level since. Each is answered `OK` at once while the level moves, and each must be sent on its own, not inside a command list. A page has one more line of its own on the deck's socket, `sweep N MS NAME`: the level, reached in exactly MS milliseconds along the glide NAME, which is how the Rooms view recalls a mix. `nixtune_group CARD STREAM` is the multiroom coordinator's: CARD is `deck`, `player` or `away` (whose the card is) and STREAM is `on` or `off` (whether the deck's mix goes to the room's stream and not to the card). It is answered once that is so, which for a card that is no longer the deck's is once the card is free. `nixtune_group hush` takes the card's control down to silence ahead of a Sendspin player being let go.

In a multiroom group the deck is still the one place a level or a fade is made. A leader's deck writes its mix, fades and crossfades included and with no level in it, to the room's stream, brought down to the stream's rate by a whole factor where the deck mixes higher. While a room's card is the Sendspin player's, the deck writes the room's level to a control of the card in half-decibel steps along the same motion, so the fader, Home Assistant and the timed fades move a room in a group exactly as they move it alone. When the card comes back the level is in the samples again and the control is put to 0 dB. See Multiroom.

## Cover art

Most libraries keep the cover inside the files, which nginx cannot serve and MPD can only hand over as binary that a text websocket cannot carry. So the player builds a cache: one `cover.jpg` per album directory under `/var/lib/nixtune/art`, mirroring the library's layout, taken from a picture file beside the audio when there is one and extracted with ffmpeg from the first track otherwise. It runs ten minutes after boot and every six hours, niced and at idle IO priority, and after the first run it only touches album directories that changed. nginx serves only `.jpg` files from that tree, at `/art/`, so no audio is reachable over HTTP.

## The page

A Halogen application in `packages/nixtune-web/`. It opens three websockets to MPD through websocat (on a host with a sound output, through the deck's Conductor, so what it shows is what the room hears): one for commands and their replies, one parked in MPD's `idle` command so changes arrive as they happen instead of being polled, and one for the library, so a large library query never waits behind a queue read. A fourth goes to the deck itself, for the level, Kissaten mode and the deck's report of each sound the room is hearing. Every reply is collected outside the component's state, so a reply of any length costs one render. What the page may show comes from `capabilities.json`, which Nix writes beside it at build time, so a renderer that is off has no badge, a host with no library has no library tab, and a host with no catalog asks for none.

The page's behaviour is a pure core: a state, messages, and rules that answer each message with a new state and a list of things to do (`Core.purs`, `Flow.purs`). `Main.purs` does the effects and nothing else. The core is tested without a browser.

There are two pages from one bundle. The guest page, at `/`, shows what is playing and lets a guest browse the library and add to the end of the queue. Each guest browser makes up a nickname for itself, and what it adds is attributed to that nickname with an MPD sticker, which the host page shows beside each queue entry. The host page, at `ui.hostPath`, has everything, and a QR code that takes a phone to the guest page. The limit between the two is what each page offers: both reach the same websocket, and anyone on the LAN who opens a browser console can send any MPD command. That is the intended trust model for a room of invited people.

**The player bar** is pinned to the bottom of every host view, and there is no separate Now playing view on the host page. It holds what is playing, the position with a seek bar, previous, play or pause and next, the playback switches, and the level. What is playing is a record sleeve with the disc standing out of it, its label turning while music plays; the half of the disc out of the sleeve blurs as the track plays, a sweep from the top round to the bottom. The title and the artist and album are drawn as a row of LED cells. When the song the room hears changes, the record and the text change in the time the crossfade takes, each cell flapping through a short run of characters before it lands on the new one. Scripts whose letters join, such as Arabic, Hebrew, the Indic scripts and Thai, are drawn as one line and change by a wipe in their reading direction. Previous and next skip on a press and scrub while held. Nothing in the bar cuts: every change of what is playing goes to the deck, which crossfades it. On a narrow screen the bar shows the transport and one of its other groups at a time, chosen by small tabs, and the level sits above the transport, clear of a phone's own swipe gesture.

The switches are shuffle, the loop button and Kissaten mode. The loop button is one button for MPD's repeat and single: off, repeat all, repeat one, and stop after this track. Consume is on the Queue view.

**The level** is a fader whose travel is in decibels, sixty of them ending at `mpd.maxVolume`, so a room that sits at 20 has its useful range across most of the fader and not in its first fifth. It moves by how far it is dragged, never to where it is touched, so a thumb landing on it cannot jump the room to a new level. Mute is its own button.

**Kissaten mode** is the deck's, the same on every page, and survives a restart. With it on, adds from the library go in as whole albums, each track once, from its best copy, in playing order; the level follows the fader along the chosen glide; and every change of track fades out and in over the mode's fade. Its fade window opens in the bar and sets the fade's length and the glide.

**The lock** guards what is playing against the hand on this screen: while it is on, nothing done on this page starts another track, skips, seeks, or replaces or clears the queue. Adding, moving and removing other rows go on as usual. It is this browser's own.

**Queue** lists the queue with the current track marked and the played ones dimmed. The playing row is lit from its left as far as the track has played, and during a crossfade both rows have a playhead. Rows can be dragged to reorder, started and removed. With a catalog, each row shows its key and tempo, two neighbouring rows whose keys mix are marked, and a panel beside the queue shows everything the catalog knows of the playing track. A row also shows the saved playlists its track is in, each in the playlist's colour. A queue of a thousand rows draws only the rows near the screen in full. Above the queue the host has a field for a YouTube link and a field to save the queue as a playlist. Clear queue takes two presses within three seconds, because MPD has no undo for `clear`. There is no Stop.

**Playlists** is the other half of the Queue view: the playlists saved on the player, which are MPD's stored playlists and survive reboots. Each has a colour, given at random when first seen and kept as an MPD sticker so every page shows the same one. Each can be played (replacing the queue), added to the end of the queue, opened, or deleted (two presses). An open playlist can be renamed, reordered and have rows removed, and adds from the library can go straight onto the end of a playlist instead of the queue. Every change is one MPD command and the page shows the result only when MPD reports it, so two pages open on the same playlist stay in step.

**Smart playlists**, with a catalog, are built from a rule on the Playlists side. What the rule finds follows every change to it, with no button to press. Keys are chosen on a Camelot wheel, not typed: a press on a key puts it in the rule or takes it out, the patterns of keys that go together are offered beside it, and each wedge shows how many of the tracks found are in that key. Saving runs the rule once and writes what it found as an ordinary stored playlist, with the rule kept on it as a sticker so it can be made again when the library has grown.

**Library** is a column browser in the style of the old iTunes library view: genre, album artist and album, with the tracks they narrow to underneath. The columns can be shown, hidden, put in another order and dragged to other widths, as can the divider under them, and the arrangement is kept in the browser. The artist column is AlbumArtist, which MPD falls back to Artist for, so a compilation is one row. Columns are ordered using the `*Sort` tags where a file has them. A click picks one value, shift extends, and ctrl or cmd adds or removes one. A search box narrows every column and the track list as you type. The track table's columns are properties of a track, each of which can be switched on or off, moved and resized. With a catalog the track list is the catalog's: one row for each sound, so a second copy of the same rip is not a second row, with more about each file than MPD's listing carries, and a click on a heading sorts by it. Without one the list is MPD's own, the catalog-only columns are blank and no heading sorts. Only the rows on screen are in the page, and what is picked is kept as runs of rows, so select all on seventy thousand tracks is one run. A folder view shows the library as MPD indexes it.

**Radio** plays the stations declared in `radio.stations`. **Rooms**, with multiroom on, is the house as a mixing board: a strip for each room with its role, its fader and its timing, a master, the mixes that can be recalled, the buttons that group rooms, and the calibration (see Multiroom). **QR** shows the code for the guest page.

**Party mode**, with `party.enable`, gives guests the queue, read only, with a vote against each track. When `party.vetoes` different guests have voted against a track it leaves the queue. The tally is an MPD sticker, so every browser sees the same count and nothing on the Pi keeps score. It is not a voting system: a guest who clears their browser storage can vote again. With `party.requestsNext`, which is on unless you turn it off, a guest's track goes straight after the one playing and behind the requests already waiting, so requests are heard in the order they were asked for and your queue carries on after the last of them; at the end of a queue of thousands a request would never be heard. A track that is already coming up is not added twice, and the guest is told so. With random on, a place in the queue decides nothing, so a request is given a priority instead: it plays before the rest of the queue, though requests are then not in the order they were asked for, and an added folder gets the priority on its first track only. The host's own adds are not changed by any of this. A guest's browser has an allowance: `party.requests.limit` tracks (10), one coming back every `party.requests.refillMinutes` (2), and 0 for no limit. A guest out of requests is told how many minutes until the next. Each queue row that is still to play also has a Next button for a guest: a boost, which moves that track to play straight after the current one. A browser holds `party.boosts.limit` boosts (1) and one comes back every `party.boosts.refillMinutes` (20); 0 removes the button. Both allowances are kept by the page in the browser's own storage, so they are a courtesy and not a control, the same as the votes: a guest who clears the browser's storage starts full again. The allowance covers the single add of a track or a folder. Adding everything a filter matches, or whole albums from the tag browser, is not counted and goes to the end of the queue as before.

## The catalog

`services.filebort.music` (`nixosModules.catalog`, which is filebort's module; the program is `filebort music`, Haskell) keeps the music library as a PostgreSQL database. It was `services.nixtune-catalog` and lived in this repository until it moved to [filebort](https://github.com/harryprayiv/filebort), which also names and files new music, movies and TV; the options kept their names under the new path. It is separate from MPD's own database, which still does the playing, and nothing needs it to play music. It runs on whichever machine is given the job: the player, or another machine that can read the same library. A player on an SD card is better served by a catalog kept elsewhere, because a database writes constantly and an SD card wears.

It walks every directory in `roots`, which it only reads, and keeps a row for every audio file: where it is, every tag it carries, its format, and an id made from its sound alone, the SHA-256 of the audio packets, so a retag leaves the id unchanged and two copies of one rip share it. A root that is missing or empty marks nothing as gone, so a NAS that is down does not empty the catalog.

`cpu.percent` is its share of the whole machine while anything else is using it; when the machine has been quiet for `cpu.idleFor` seconds it goes up to `cpu.idlePercent`. `hours` limits it to part of the day and `maxReadMbps` limits what it reads from the library. The unit also runs at the kernel's lowest priority for processor and disk.

With `analysis.enable`, on x86 only, every recording is analysed with Essentia's music extractor for tempo, key and timbre, and measured for loudness the way broadcasters do (EBU R 128). One recording takes a good part of a minute of one processor, so a large library is weeks of work at a small share; the work is kept as it goes.

With `api.enable`, a second service answers a player's page over plain HTTP on `api.address` and `api.port`, reading only. It listens on its own machine until `api.address` says otherwise, and the module opens no firewall port. A player reaches it through its own nginx once `services.nixtune.catalog.url` names it. The catalog must read the same library, from the same root, as the player's MPD, because the page asks about files by the names MPD gives them.

`fetch.command` is a hook for tracks somebody wants that the library lacks: a program of your own, run once a pass for each wanted row, told what is wanted through `NIXTUNE_WANTED_*` variables and where to put it through `NIXTUNE_INTAKE`. The catalog knows nothing about where a track comes from.

A status file in the Prometheus text format, `/run/filebort-music/catalog.prom`, says how far the catalog has got, for the node exporter's textfile collector; its series are still named `nixtune_catalog_*`. filebort's `nix/module/music.nix` documents all of this at its top.

A catalog on a machine beside the player:

```nix
{
  imports = [ nixtune.nixosModules.catalog ];

  services.filebort.music = {
    enable = true;
    roots = [ "/srv/music" ];
    cpu.percent = 25;
    analysis.enable = true;
    api = {
      enable = true;
      address = "0.0.0.0";
    };
  };
  networking.firewall.allowedTCPPorts = [ 8611 ];
}
```

and on the player, `services.nixtune.catalog.url = "http://that-machine.lan:8611";`.

## YouTube

With `youtube.enable`, the host page's Queue tab has a field for a YouTube link. A video link fetches that video; a playlist link fetches up to `youtube.maxPlaylistItems` of its videos in order. Each one is downloaded with yt-dlp as the best audio stream YouTube offers, without re-encoding, tagged and given its thumbnail as a cover, copied into `youtube.directory` on the NAS, indexed by MPD and added to the end of the queue as soon as it lands. Pasting a link whose file is already there queues the existing file.

The downloads are part of the library. Every one is tagged with album artist `youtube.artist`, "YouTube" unless you set another, and the page pins that artist to the top of the artist column. The album is YouTube's album name when it has one and the channel name otherwise. Search finds them like anything else. Retag a file with a real album artist and it moves into the rest of the library; rename it, but keep the `[<id>]` in the name, or the same link fetches it again.

The helper is a socket-activated systemd unit, reached through the page's nginx at `/youtube`. It never hands the browser's URL to yt-dlp: it takes the video or playlist id out of a youtube.com or youtu.be link and builds the URL from the id alone, and refuses anything else. yt-dlp runs with `--ignore-config`, a length limit that also refuses live streams, a size limit, a fifteen-minute limit per video, and one download at a time. Anyone who can reach the page can use it.

Setting it up:

1. Create `youtube.directory` at the top of the library export on the NAS. Only that folder is mounted read-write, at `/srv/nixtune-youtube`; the library stays read-only.
2. The export has to let the player write to that folder. A Synology export with no uid mapping checks the client's uid against the folder's permissions, and its POSIX mode bits do not show what its ACLs allow. Either give the folder write permission for the uid the helper runs as (the `nixtune-youtube` user; set `users.users.nixtune-youtube.uid` to a uid the NAS knows), or map all users to admin on the export.
3. Set `services.nixtune.youtube.enable = true` and rebuild.

YouTube changes what yt-dlp has to do every few weeks. When fetches start failing with extractor errors, update the flake or point `youtube.package` at a newer yt-dlp.

## Renderers

**AirPlay** runs shairport-sync straight to the room's output, on the card's control where it has one. With `renderers.airplay.version = 2`, the default, it is nixpkgs' AirPlay 2 build with NQPTP, the PTP clock monitor it needs, beside it: the player shows up in the Home app and in multi-speaker AirPlay from an iPhone or a Mac, and buffered streams start at once and ride out wifi gaps. AirPlay 2 carries 44.1 or 48 kHz like the classic version, so it is never the bit-perfect path. NQPTP needs UDP 319 and 320 to itself, so nothing else on the player may run a PTP daemon. AirPlay 2 opens TCP 7000, UDP 319 and 320, UDP 6001 to 6011 for a sender that falls back to classic AirPlay, and TCP and UDP 6200 to 6231 for its streams. Upstream shairport-sync lets the kernel pick each stream's ports from its whole ephemeral range, 32768 to 60999, and documents opening all of it, which exposes anything else on the machine listening on such a port. nixtune builds shairport-sync with a patch (`packages/shairport-sync`) that adds two settings, `airplay_2_port_base` and `airplay_2_port_range`, and sets them to 6200 and 32, so the streams use only those ports. They are below the kernel's ephemeral range, so the kernel never hands them to another program. The patch is compiled wherever the system is built; its dependencies come from the binary cache. `version = 1` runs nixpkgs' classic build, unpatched, on TCP 5000 and UDP 6001 to 6011 only. A hook before its first frame takes the card from MPD, and a hook after its last resumes MPD if it was playing when the card was taken. AirPlay takes over with a hard cut. The first hook asks the deck's Conductor for the card (`nixtune-deck yield`): the music stops where it is with no fade, the card is dropped, and the hook returns in a few hundredths of a second, whatever the fades are set to and however long MPD takes to pause. The hook used to pause MPD like any client, which the deck faded for up to the whole Kissaten fade while shairport-sync waited for it, and on the reference player a video sent over AirPlay 2 would not start cleanly over playing music that way. The resume after AirPlay is an ordinary play and fades in. AirPlay sets its volume on the card's own control, and the deck puts that back to 0 dB when it next opens the card. With multiroom on, the hooks ask the room's coordinator instead, which takes the card from MPD with the same cut when the room is alone, and also frees the DAC from the group's player and takes the room out of its group for as long as the stream lasts (see Using a group). This receiver plays in its own room only. A room that leads a zone runs a second receiver under the zone's name, on TCP 7001, which plays in every room of the zone (see Zones).

**UPnP** runs upmpdcli, which drives MPD over the protocol rather than opening the card. Its package does not build yet.

## Home Assistant

`mpd.exposeOnLan = true` opens port 6600 on every address, and Home Assistant's MPD integration connects to it. On a host with a sound output that port is nixtune-deck's Conductor, so Home Assistant's skips, pauses and seeks fade like the page's, its volume slider moves the deck's level (it no longer mutes a DAC2 HD), and the track and position it shows are what the room is hearing. Transport, the queue and saved playlists work as before. The Conductor listens on IPv4 only, so point Home Assistant at the player's IPv4 address or a name that resolves to it.

For an automation that keeps its own time, the Conductor's `nixtune_fade LEVEL MS`, `nixtune_mute MS` and `nixtune_unmute MS` move the level over exactly the milliseconds given, so a room's sound can go down with its lights and come back to where it was (see Volume, and every change of what is audible). They work the same on a room in a multiroom group.

### Starting a playlist from Home Assistant

Home Assistant's MPD integration lists MPD's saved playlists as the player's sources, and reads the list again every two minutes. With the playlists on the index (The library, One set of playlists for every room) every room's player has the same sources. Selecting one sends the room `clear`, `load NAME` and `play`, which nixtune takes up where that playlist was left, in whichever room that was:

```yaml
action: media_player.select_source
target:
  entity_id: media_player.kitchen
data:
  source: "Evening"
```

`media_player.kitchen` stands for whatever Home Assistant named the room's player. Calling it a second time while that playlist is playing starts it from the top. The source selector on Home Assistant's media player card does the same thing by hand. This was read from Home Assistant's source (`homeassistant/components/mpd/media_player.py`, 2027-01-02) and its three commands were sent to the deck by hand; it has not been run from a Home Assistant.

### The room's port, for a house with more than one room

`mpd.exposeOnLan` also opens a second MPD port, `mpd.roomPort` (6601), and in a house with multiroom that is the one to give Home Assistant. Port 6600 is always this machine's own MPD. A room that follows another room is hearing that room's queue while its own MPD sits paused, so on 6600 it reports "paused", shows the wrong track, and a play pressed there starts different music in a room that is in a group. On 6601 the room answers for what it is hearing: while it follows, a client is connected through to the room that is playing, so the title, the position, the queue, play, pause, next and seek are the group's. Volume is the exception and stays where the listener is: `setvol`, `volume`, `getvol`, the timed fades above, and the volume shown in `status` are this room's own level on 6601 always. A room that plays its own queue answers the same on both ports.

When the room starts or stops following, every client on 6601 is disconnected, and finds the right room when it connects again. Home Assistant's MPD integration reconnects by itself. The Conductor's own commands for the card (`nixtune_yield`, `nixtune_group`, `nixtune_follow`) are refused on 6601.

Set `mpd.exposeOnLan = true` on every room of a group or on none. A following room connects its 6601 clients to the followed room's 6600, which has to be reachable. Nothing about the page changes: it and every service of the machine stay on 6600.

**workstation**
```fish
nix shell nixpkgs#mpc --command mpc --host kitchen.lan --port 6601 status
```

On a kitchen that follows the lab this prints the lab's track with the kitchen's volume.

What it does not do. A client that replaces the queue through 6601 on a following room (Home Assistant's `media_player.play_media`, which clears the queue first) replaces the queue of the room being followed, for the whole group. While AirPlay has interrupted a following room, 6601 goes back to the room's own MPD until AirPlay ends. And if `nixtune-deck` restarts by itself while the room follows, 6601 answers for the room's own MPD until the room next changes whom it follows; a restart of `nixtune-room` or a deploy puts it right.

## Music Assistant

nixtune is not a Music Assistant provider and is not folded into it. The two meet over MPD's protocol and AirPlay, so there is nothing of Music Assistant's in nixtune and nothing to install in Music Assistant beyond its own providers. What follows was read from Music Assistant's source on 2027-01-02 (commit 72a265f). It has not been tried against a running Music Assistant server.

Music Assistant is a music server. It has its own library, its own queue for each player, and it plays by handing a player an address of its own stream. A player it did not start is something it can pause and set the level of, and little more. nixtune is the other way round: the queue, the fades and the library are the room's. So Music Assistant can operate a nixtune room in a small way, and cannot be the place nixtune's own playlists are started from.

**A room as a player in Music Assistant.** Add Music Assistant's "MPD Players" provider and give it each room's port, `kitchen.lan:6601` (MPD players are added by address; they are not found by themselves). The room is then a player in Music Assistant with play, pause, stop, seek and the room's own volume, and they fade like the page's, because 6601 is the deck's Conductor. That provider reads MPD's state, level and position and nothing else, so it does not show the title of what nixtune is playing, and it has no next or previous. Its play is MPD's "pause 0", which resumes a paused room and does nothing to a stopped one.

**Not through Home Assistant, in current Music Assistant.** Home Assistant's own MPD player shows nixtune's title, artist, album and cover and has next and previous, and Music Assistant has a "Home Assistant MediaPlayers" provider that takes Home Assistant players in. But that provider now refuses a player that comes from Home Assistant's `mpd` integration: it is greyed out in the picker with "Music Assistant has native support for this player type" (`providers/hass_players/constants.py`, `NATIVE_SUPPORTED_HASS_INTEGRATIONS`). An earlier version of this section recommended that route. A release of Music Assistant from before that list was enforced may still accept it, with a warning.

**Starting one of nixtune's playlists is Home Assistant's to do, not Music Assistant's.** Music Assistant shows a source selector only for a player whose provider reports sources, and neither its MPD provider nor its Home Assistant provider reports MPD's playlists. Home Assistant does: see Home Assistant, Starting a playlist from Home Assistant. An automation, a script, a dashboard button or a voice command in Home Assistant starts or resumes a nixtune playlist in a room, and the room in Music Assistant then shows as playing and can be paused and turned down from there.

**To play Music Assistant's own music in the rooms.** Use AirPlay. Every room with `renderers.airplay.enable` is an AirPlay 2 target Music Assistant finds by itself, and a zone's receiver (see Zones) is one target that plays in every room of the zone. AirPlay cuts in, leaves nixtune's queue untouched and gives the room back when it ends. Choosing music in Music Assistant for the MPD player instead replaces the room's queue with one address, Music Assistant's stream (it sends `clear`, `add`, `play`), as WAV or MP3 because that provider leaves FLAC out; on a following room that is the followed room's queue. A playlist that was playing in the room is left where it was and can be taken up afterwards.

| | Music Assistant's MPD provider (6601) | Home Assistant's MPD player (6601) | AirPlay |
|---|---|---|---|
| Shows what nixtune plays | playing or not, and the position | title, artist, album, cover | no |
| Play and pause nixtune | yes | yes | no |
| Next and previous | no | yes | no |
| Volume of that room | yes | yes | the sender's volume, under the room's level |
| Starts a nixtune playlist where it was left | no | yes, as a source | no |
| Plays Music Assistant's music | yes, replaces the queue | n/a | yes, queue untouched |
| Rooms in time with each other | through nixtune's group or zone | through nixtune's group or zone | zone receiver, or Music Assistant's AirPlay sync |

Not built: the rooms as Sendspin players of Music Assistant's Sendspin server. Both sides speak Sendspin, and that would put nixtune rooms in sync with Music Assistant's other players with no AirPlay in between. It needs the room's player to accept a second server, pairing with Music Assistant, and the Conductor to treat that server like AirPlay when it wants the card.

## ListenBrainz

A room can tell ListenBrainz what it listened to. It is off unless you turn it on, and nothing is sent anywhere without a token of yours.

```nix
services.nixtune.listenbrainz = {
  enable = true;
  tokenFile = config.sops.secrets.listenbrainz-token.path;
};
```

The file holds the user token from listenbrainz.org (Settings, User token) and nothing else. With sops, declare `sops.secrets.listenbrainz-token = { };` and put the token under that key in the host's secrets file. The service takes the file as a systemd credential, so the secret needs no owner or mode set for it.

A listen is a song from the library heard for half its length or for four minutes, whichever is less, which is ListenBrainz's own rule. Heard means the time the room spent playing it. A pause does not count, the part a seek skipped does not count, and a song skipped before then is not sent. A song played twice is two listens. Radio stations are not sent, and neither is a file with no title or no artist in its tags. AirPlay and UPnP are not sent: there the phone or the computer is the player and does its own. MusicBrainz ids in the tags (recording, release, artists) are sent with the listen when the files have them, which is what filebort's renamer writes.

With more than one room, turn it on in each with the same token. A room following another in a group or a zone sends nothing, so a song the whole house heard is one listen.

Listens are kept in `/var/lib/nixtune-listenbrainz` until ListenBrainz has accepted them, so a room with no network sends them later with the time they happened. `journalctl -u nixtune-listenbrainz` says how many were sent, and says once when it is waiting and why.

## Lyrics

With `services.nixtune.lyrics.enable = true;` the page shows the lyrics of the track that is playing, under the track's facts beside the queue, on a screen wide enough to show that panel. A phone held upright does not show them.

They come from LRCLIB (lrclib.net), a free database that needs no account. Where it has timed lyrics, six lines are shown around the one being sung and that line is marked; the position is the one the room hears. Where it has only plain lyrics, all of them are shown in a box that scrolls. An instrumental says so. A track LRCLIB does not have shows nothing.

The player asks, not the page. A small process (`nixtune-lyrics.service`) watches what the room hears and looks up that song and the one after it, once, and keeps the answer in `/var/lib/nixtune/lyrics`; nginx serves that at `/lyrics`. So a song is looked up once for the house, phones on the page never talk to LRCLIB, and a wall display with no way out to the internet still shows lyrics. What leaves the house is one request a song the first time it plays: title, artist, album and length. A song with no lyrics there is asked about again after a week. Radio stations are never asked about, and neither is a file with no title or no artist in its tags.

`journalctl -u nixtune-lyrics` names each song as it is kept or found missing. The first time a song is played its lyrics can take a few seconds to appear; the next song's are usually there before it starts.

With more than one room, turn it on where you want lyrics shown. A room following another shows the lyrics only if the song's file is known to its own player, which it is for rooms sharing one library.

## First boot on wifi

The wifi passphrase is a secret, and a secret encrypted to the host needs the host's key, which does not exist until the image has booted once. So the first boot is on ethernet, the host key is read, the secret is written, and the next deploy brings the wifi profile. Steps 3 to 6 of the walkthrough above are exactly that.

## Building the page

The page is built from `packages/nixtune-web/spago.lock` with nothing but nixpkgs: each registry package in the lock is one fixed-output fetch of its registry tarball, checked against the lock's hash, then compiled with `purs` and bundled with esbuild into `index.html` and `index.js`. There is no network access during the build and no hand-written JavaScript. To change dependencies, run `spago install` or `spago upgrade` from the dev shell in `packages/nixtune-web` and commit `spago.yaml` and `spago.lock` together.

## Known issues

- `packages.<system>.upmpdcli` has placeholder hashes and does not build, so `renderers.upnp` cannot be enabled.
- The CI workflow runs `nix flake check` on an x86_64 runner and an aarch64 runner. No run of it has passed yet.
- The flake's nixpkgs is pinned because nixpkgs' prebuilt purs segfaults on newer revisions.
- MPD's `setvol` mutes the DAC2 HD. With the deck in front of MPD no client can reach it; on a host with no page (no deck) a client that sets volume still mutes the room.
- While the deck streams it is the audio path: if it stops, MPD stops playing with an output error, systemd restarts the deck within a second, and play has to be pressed again.
- The deck's Conductor listens on IPv4 only.
- Multiroom first ran on two real rooms on 2026-12-14, a Pi 5 with a DAC2 HD and a Pi 5 on HDMI, and has had one day of use. A group forms and plays, each room's fader moves its own level, and a delay was calibrated by ear. Several fixes made that day are tested in the suites and have not yet been heard on the rooms: the level matching between a room alone and in a group, the fade in of a player's first sound, the hush before a player is let go, a pause in a group, and a change of leader. `.inference/nixtune-multiroom.allium` records each with what would close it.
- A room that leads goes from its deck's rate to the stream's on its card (96 kHz to 48 kHz on a DAC), when the Sendspin player opens it. Whether the DAC2 HD pops at that change has not been settled; no fade in the samples reaches it.
- Starting and ending a calibration clears every player's buffer, which cuts whatever is sounding. It is the one place left where a group's sound stops without a fade.
- On an HDMI room the calibration's clicks were not heard until a bed of noise was added under them, on the reasoning that an HDMI sink mutes on digital silence and opens too slowly for a click. That change has not been heard yet.
- `multiroom.acoustics` must be the same table on every room, and nothing checks that it is.
- On 2026-12-14 the reference player's DAC2 HD was missing from the kernel after a reboot (`/proc/asound/cards` listed nothing) although its driver had loaded. The cause has not been found.
- The multiroom VM test runs rooms with no sound card, which switch MPD's outputs; the route real rooms take, through the deck, has no VM test.
- While AirPlay has the card, pressing play on the page starts MPD with nowhere to play: the deck cannot open the card and takes the track in silently. Stop the AirPlay stream first.
- The deck crossfades every two tracks at their natural end, including consecutive tracks of a live album or a classical work, as MPD's own crossfade did. Setting the crossfade to 0 turns it off.
- In a pretend setup the start of a natural crossfade carried a few tens of milliseconds of the old track at the very start of the new one's fade in, about 0.3 dB louder for that moment. This is to be measured on the player.
- Bit-perfect hosts (`seamless.enable` off) still use MPD's own crossfade, which dips 3 dB at its middle, and have no fades and no level of their own in a multiroom group.
- shairport-sync is given the hardware mixer, and nobody has yet checked whether its writes hold on the DAC2 HD.
- Only the Raspberry Pi 5 has run on hardware, with the DAC2 HD and with HDMI, on nixos-hardware. nixtune's own raspberry-pi modules, every other board, output and HiFiBerry card have been evaluated, not booted or played through (see Hardware).
- nixos-raspberrypi builds its kernels with its own nixpkgs, nixos-26.05, and nixos-unstable's modules read two kernel attributes that release does not set. nixtune's raspberry-pi modules add them (`nix/raspberry-pi.nix`) without changing the kernel's derivation, so it still comes from the cache. The shim steps aside on its own once nixos-raspberrypi moves to a nixpkgs that sets them.
- nixtune carries a patch to shairport-sync for AirPlay 2's ports. It is tested against socket binding on Linux and builds with no warnings. On the reference player, on 2026-11-18, two Apple devices streamed over IPv6 and took over from each other repeatedly, with every shairport-sync socket on 7000 or in 6200 to 6231. That test also showed upstream never closes each connection's event and data listening sockets, which would fill a 32-port range; the patch now closes them when a connection ends, and that part has not yet run on a player. `sudo ss -tlpn | grep -c convolver` on the player counts shairport-sync's listeners (it reports itself as `convolver`); the count should fall back toward 2 when senders disconnect instead of climbing.
- HDMI audio needs the TV or receiver connected and on when the Pi boots. What happens when it is turned on after boot has not been measured.
- `audio = "headphones"` builds for a Compute Module 4, which has no headphone jack, because `pi4` covers it; MPD then finds no card.
- The catalog's analysis runs on x86 only, because the extractor is a 2015 binary.
- Nothing on the root filesystem is ephemeral yet; `persistPaths` is published for when it is.
- A following room's page shows its own paused queue rather than the leader's.
- Adding or removing a room means new keys for the whole home and a deploy of every room.
- The player's start and stop hooks run as separate processes. When a player is handed straight from one room's server to another's, their reports to the coordinator can arrive out of order, and the coordinator may then hand the card back without waiting.
- AirPlay is the only interruption a room understands. A Sendspin server that is not one of the declared rooms cannot reach the player at all yet.
- A group streams PCM; FLAC in the stream, track metadata to followers, and one library shared by every room are planned.
- The Sendspin protocol is a preview, and a new sendspin-cli or aiosendspin release can change the wire format or the player's state files. Move to a new release only as described under Maintenance.

## Notes

I made massive changes to this to iterate on the complex task of an everyday-use audio interface. There are a lot of non-obvious properties of such a module that I had to arrive at through experimentation. I have lots of ambition here and will continue to iterate.

Screenshots:

![now playing](imgs/2026-10-31_22-42.png)
![queue](imgs/2026-10-31_22-44_1.png)
![browse](imgs/2026-10-31_22-44.png)
![broswe phone](imgs/2026-10-31_22-45.png)

## Maintenance

`nix flake update` on the `update` branch, the workflow in `.github/workflows/check.yml`, merge to `main`. Nothing else. The workflow runs `nix flake check` twice: on x86_64, which builds the packages, the rehearsal hosts and the two-room VM test and evaluates the nixos-hardware host, and on aarch64, which builds the packages and one Raspberry Pi system per board with the kernels from nixos-raspberrypi's cache. `nix flake update` moves `nixos-raspberrypi` too, and with it the kernel. When it moves nixpkgs' shairport-sync to a release the patch no longer applies to, `checks.<system>.shairport-sync` fails, and the patch is rebased against the new release.

Sendspin is the exception: its releases are pinned in `packages/sendspin/python-overrides.nix`, not taken from nixpkgs, because nixpkgs carries older ones. To move to a newer release, set `version` and `tag` for `aiosendspin` or `sendspin` there, set `hash` to `lib.fakeHash`, run `nix build .#sendspin`, and copy the hash Nix reports into the file. The build applies nixtune's three patches to sendspin-cli and runs its test suite. A patch that no longer applies has to be remade against the new release; patches are byte-exact, so edit them as files and never paste them through a web page or chat, which strips the single spaces that blank context lines carry. Then run `nix build .#checks.x86_64-linux.multiroom` before deploying to any room.

## Licence

AGPL-3.0-or-later.
