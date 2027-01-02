# nixtune: a network music player as one NixOS module.
#
# MPD on a sound card through ALSA, on a DAC with hardware volume and
# nothing else in the chain; AirPlay and UPnP renderers as sub-options
# that are off by default; a Halogen page (packages/nixtune-web) that
# speaks the MPD protocol over a websocket. There is no settings database
# and no settings page: the options below are the configuration, and
# changing them means a new generation with the previous one a reboot
# away.
#
# This file declares every option and the wiring that is not one service.
# The parts live beside it:
#
#   hardware.nix   the board and the audio output, the device tree
#                  overlay, and config.txt on whichever Raspberry Pi layer
#                  the host imported
#   cards.nix      the HiFiBerry cards by product: data hardware.nix reads,
#                  not a module
#   mpd.nix        the daemon on the card
#   library.nix    the NFS export, mounted read-only at /srv/music
#   database.nix   what MPD indexes, and dropping its database when the
#                  export changes
#   volume.nix     nixtune-deck: the sound between MPD and the card, the
#                  level, every fade and crossfade, and the Conductor
#                  every MPD client goes through
#   art.nix        pulling cover art out of the files into a served cache
#   ui.nix         nginx, websocat, capabilities.json, the page
#   youtube.nix    fetching a YouTube track into the library and queueing it
#   airplay.nix    shairport-sync, NQPTP for AirPlay 2, and the arbitration
#                  hooks
#   upnp.nix       upmpdcli
#   multiroom.nix  services.nixtune.multiroom: the coordinator, the room's
#                  Sendspin server and player, and the zones rooms are
#                  declared in. It declares its own options, being one
#                  subsystem that nothing here reads.
#   zone-airplay.nix
#                  a zone's own AirPlay receiver, on the zone's leader,
#                  which plays in every room of the zone
#
# The module knows nothing about where its inputs come from. The wifi
# passphrase is a path to an environment file; how that file gets onto the
# machine (sops, agenix, a file copied by hand) is the consumer's business.
# The library is one "host:/export" string. What the module needs kept
# across a root wipe is published as services.nixtune.persistPaths for an
# impermanence setup to read.
#
# ============================================================================
# THE WIFI SECRET
# ============================================================================
#
# The passphrase is an ENVIRONMENT FILE, not a bare value, because
# NetworkManager's ensureProfiles runs envsubst over the keyfile with that
# file loaded. The file holds one line:
#   PSK=the-passphrase
# and the profile refers to $PSK. An SSID with no pskFile writes no profile
# and warns, so a machine can be built and booted on ethernet before the
# secret exists.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkOption types;

  cfg = config.services.nixtune;

  wantWifi = cfg.wifi.ssid != null;
  haveWifi = wantWifi && cfg.wifi.pskFile != null;

  station = types.submodule {
    options = {
      name = mkOption {
        type = types.str;
        description = "Name shown on the page.";
      };
      url = mkOption {
        type = types.str;
        description = "Stream URL handed to MPD.";
      };
    };
  };
in
{
  imports = [
    ./hardware.nix
    ./mpd.nix
    ./library.nix
    ./database.nix
    ./volume.nix
    ./art.nix
    ./ui.nix
    ./youtube.nix
    ./airplay.nix
    ./upnp.nix
    ./multiroom.nix
    ./zone-airplay.nix
    ./listenbrainz.nix
    ./lyrics.nix
  ];

  options.services.nixtune = {
    enable = lib.mkEnableOption "nixtune, the network music player";

    library.index = {
      host = mkOption {
        type = types.nullOr types.str;
        default = null;
        example = "blade.lan";
        description = ''
          The machine that keeps the library's index for this room
          (services.nixtune-index, this flake's nixosModules.index), or
          null for a room that scans the library itself.

          With it, this room's MPD keeps no database and never walks the
          library: it asks that machine what there is, and opens the
          audio files from its own mount as before. That machine and
          this room must mount the same folder of the same library.

          While that machine does not answer, this room plays what is in
          its queue and cannot browse, search or add from the library.
        '';
      };
      port = mkOption {
        type = types.port;
        default = 6602;
        description = "The port the index answers on.";
      };
    };

    playlists = {
      onIndex = mkOption {
        type = types.bool;
        default = config.services.nixtune.library.index.host != null;
        defaultText = lib.literalExpression "config.services.nixtune.library.index.host != null";
        description = ''
          Keep saved playlists on the machine that keeps the library's
          index (library.index) and not on this room. Every room that
          does so has the same playlists: one saved, edited, renamed or
          removed in one room is so in all of them, on the page and for
          any MPD client (Home Assistant lists them as the room's
          sources). On by default wherever an index is named.

          The rooms change nothing by themselves when this turns on: a
          playlist saved on a room before is still in that room's own
          MPD, and no longer listed. `nixtune-playlists-to-index` on the
          room copies them to the index (it prints what it would do, and
          writes with --apply). Nothing on the room is removed.

          While the index does not answer, a room goes on playing and
          its saved playlists cannot be listed, loaded or changed. Only
          on a host where nixtune-deck runs (a sound output and the
          page): the deck's Conductor is what sends playlist commands to
          the index. The index has to allow it
          (services.nixtune-index.playlists).
        '';
      };
      resume = mkOption {
        type = types.enum [
          "position"
          "track"
          "off"
        ];
        default = "position";
        description = ''
          With playlists.onIndex: where a playlist starts when the queue
          is made from it and started with a plain play, which is what
          the page's play button on a saved playlist sends and what Home
          Assistant sends for `media_player.select_source`.

          "position": the track and the moment it was last left at, in
          whichever room that was. "track": the start of that track.
          "off": the top, always, and no room keeps where it was.

          A playlist is left where the room is when it is paused,
          stopped or the queue is replaced, and a room that plays on
          moves it from track to track. Played to its end it starts from
          the top. Asked for again while it is playing it starts from
          the top. Starting a playlist at one of its rows starts it at
          that row. It is kept as an MPD sticker on the playlist, on the
          index, which needs MPD 0.24 there and
          services.nixtune-index.playlists.stickers.
        '';
      };
      room = mkOption {
        type = types.str;
        default = config.networking.hostName;
        defaultText = lib.literalExpression "config.networking.hostName";
        description = ''
          The name this room writes beside where it left a playlist, for
          a person reading the sticker. Nothing reads it back.
        '';
      };
    };

    library.export = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "192.168.1.10:/volume1/music";
      description = ''
        The NFS export holding the library, as host:/path. Null means no
        library: radio and renderers only. Mounted read-only at /srv/music
        by library.nix, with nofail and automount, so a NAS that is down does
        not block boot.
      '';
    };

    wifi = {
      ssid = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = "The network the player joins over wifi. Null means wired only.";
      };
      pskFile = mkOption {
        type = types.nullOr types.str;
        default = null;
        example = "/run/secrets/wifi-psk";
        description = ''
          Path, at runtime, to an environment file holding PSK=<passphrase>.
          Not a Nix path: its contents must never enter the store. With an
          ssid and no pskFile the profile is not written and a warning says
          so.
        '';
      };
    };

    mpd = {
      port = mkOption {
        type = types.port;
        default = 6600;
        description = ''
          The port MPD clients connect to: the page's MPD bridge, Home
          Assistant, mpc, upmpdcli. On a host with a sound output and the
          page, this is nixtune-deck's Conductor, which crossfades every
          change of what is audible, moves the level along the chosen
          glide and says what the room is hearing; MPD itself then
          listens on mpd.backendPort.
        '';
      };
      roomPort = mkOption {
        type = types.port;
        default = 6601;
        description = ''
          A second MPD port, which answers for what the room is hearing:
          the port to give Home Assistant, Music Assistant or an MPD app
          when the house has more than one room. While this room plays
          its own queue it answers as mpd.port does. While it follows
          another room (multiroom), clients here are connected to that
          room's Conductor, so they see and control what is playing,
          and volume commands still set this room's own level. Open to
          the LAN with mpd.exposeOnLan. Only on a host with a sound
          output, where nixtune-deck runs.
        '';
      };
      backendPort = mkOption {
        type = types.port;
        default = 6599;
        description = ''
          Where MPD itself listens, on loopback only, while nixtune-deck
          stands in front of it on mpd.port. Only the deck connects here.
          Unused on a host without the deck.
        '';
      };
      exposeOnLan = mkOption {
        type = types.bool;
        default = false;
        description = ''
          Let MPD clients on the LAN (Home Assistant, Music Assistant, a
          phone app) connect on mpd.port and mpd.roomPort, in addition to
          the page. With nixtune-deck running they connect to its
          Conductor and MPD stays on loopback. With multiroom, set it on
          every room or on none: a room that follows another connects
          its mpd.roomPort clients to the followed room's mpd.port.
        '';
      };
      maxVolume = mkOption {
        type = types.ints.between 0 100;
        default = 100;
        description = "Upper bound the page allows for the volume.";
      };
      maxOutputBuffer = mkOption {
        type = types.str;
        default = "32768";
        description = ''
          MPD's max_output_buffer_size, in kilobytes. MPD assembles a
          reply in one buffer and closes the client when the reply will
          not fit; the default of 8192 is exceeded by `listall` over a
          library of seventy thousand tracks. The buffer grows on demand,
          so a larger ceiling costs nothing until a reply needs it.
        '';
      };
      consume = mkOption {
        type = types.nullOr types.bool;
        default = null;
        description = ''
          Consume mode at every MPD start, or null to leave whatever was
          last chosen.

          MPD remembers consume, random, repeat and single in its state
          file across restarts, so null means a change made on the page
          survives a reboot. A value here overrides that remembered state
          on every start, which is what makes it a default rather than a
          preference: with true, a queue is a list of things waiting to be
          played and each one leaves as it finishes, and the page's
          Consume toggle still turns it off until the next start.
        '';
      };
    };

    seamless = {
      enable = mkOption {
        type = types.bool;
        default = true;
        description = ''
          Keep the output device open at one format and convert every
          track to it, instead of handing each file to the DAC as it is.

          Handing files over as they are means the device is closed and
          reopened whenever the next track's sample rate or depth is
          different, and a DAC makes a noise when its clock relocks.
          That is the click between a 44.1 kHz album and a 96 kHz one,
          and between an MP3 and a FLAC. MPD can also only crossfade two
          tracks that share a format. With one fixed format neither
          happens: the device never reopens between tracks, and any two
          tracks can be crossfaded.

          It is also what lets nixtune-deck carry the sound: with one
          format, MPD's output is a stream into the deck, and the deck
          crossfades every skip, seek and new queue from the track's own
          sound, including from the middle of one track into another,
          crossfades each track's end into the next, and fades a pause
          to silence.

          The cost is that playback is no longer bit-perfect: a track
          whose rate is not the fixed one is resampled, by soxr at its
          highest quality, and the deck applies the level to the samples.
          Set this to false to get the bit-perfect path back, and with it
          the clicks, and skips that cut instead of fading.
        '';
      };
      format = mkOption {
        type = types.str;
        default = if config.services.nixtune.output.convert then "48000:16:2" else "96000:24:2";
        defaultText = lib.literalExpression ''"96000:24:2" on a DAC, "48000:16:2" on an output MPD has to convert for'';
        example = "88200:24:2";
        description = ''
          The one format everything is converted to, as MPD writes it:
          rate:bits:channels. It has to be one the output takes.
        '';
      };
      crossfade = mkOption {
        type = types.nullOr (types.ints.between 0 30);
        default = 6;
        description = ''
          Seconds of crossfade between one track and the next when a
          track reaches its end, outside Kissaten mode, or null (or 0)
          for none. While nixtune-deck carries the sound it does this
          crossfade itself, in equal power, and holds MPD's own crossfade
          at 0; in Kissaten mode it uses Kissaten mode's crossfade
          instead. On a host with seamless on and no deck (no page) it is
          MPD's own crossfade, set at every MPD start. With seamless off
          it is not used: MPD's crossfade is what MPD last remembered,
          and in Kissaten mode the deck sets it to Kissaten mode's
          crossfade.
        '';
      };
      replayGain = mkOption {
        type = types.enum [
          "off"
          "album"
          "track"
          "auto"
        ];
        default = "auto";
        description = ''
          MPD's replaygain mode while seamless is on. It only acts on
          files that carry ReplayGain tags; "auto" uses the album's gain
          while an album plays in order and the track's otherwise, so a
          quiet record after a loud one does not need a hand on the knob.
        '';
      };
    };

    transitions = {
      fadeOutMs = mkOption {
        type = types.ints.between 60 5000;
        default = 320;
        description = ''
          Outside Kissaten mode: how long what is playing takes to fade
          out when something changes what plays (a skip, a pause, a seek,
          a new queue), from its own sound: in equal power under the new
          sound, or with even loudness to silence for a pause. Only with
          seamless on, where the deck carries the sound.
        '';
      };
      fadeInMs = mkOption {
        type = types.ints.between 60 10000;
        default = 900;
        description = ''
          Outside Kissaten mode: how long the new sound takes to fade in.
          It starts the moment MPD sends it, while what was playing is
          still fading out, so the two overlap, in equal power; from
          silence it fades in with even loudness.
        '';
      };
    };

    radio.stations = mkOption {
      type = types.listOf station;
      default = [ ];
      description = "Stations offered on the page.";
    };
    ui = {
      enable = mkOption {
        type = types.bool;
        default = true;
        description = "Serve the page.";
      };
      package = mkOption {
        type = types.package;
        default = pkgs.callPackage ../../packages/nixtune-web { };
        defaultText = lib.literalExpression "nixtune's packages/nixtune-web, built with this host's pkgs";
        description = "The built page: a directory with index.html at its root.";
      };
      port = mkOption {
        type = types.port;
        default = 80;
      };
      tls = {
        certificateFile = mkOption {
          type = types.nullOr types.str;
          default = null;
          example = "/var/lib/acme/kitchen.example.org/fullchain.pem";
          description = ''
            A runtime path to the certificate chain the page is also served
            with over HTTPS, or null for HTTP only. Set together with
            keyFile. HTTP on ui.port stays as it is either way: the rooms
            reach each other there, and nothing is redirected.

            The reason to want HTTPS is the browser. A page served over
            plain HTTP is not given the microphone, which the measuring of
            the rooms from a phone needs. Where the certificate comes from
            is the consumer's business: an ACME client, or a certificate
            authority of your own that the phones have been told to trust.
          '';
        };
        keyFile = mkOption {
          type = types.nullOr types.str;
          default = null;
          example = "/var/lib/acme/kitchen.example.org/key.pem";
          description = "A runtime path to the certificate's private key, readable by nginx. Never a store path.";
        };
        port = mkOption {
          type = types.port;
          default = 443;
          description = "The port the page answers HTTPS on, when tls.certificateFile is set.";
        };
      };
      publicUrl = mkOption {
        type = types.str;
        default = "http://${config.networking.hostName}.lan/";
        defaultText = lib.literalExpression ''"http://''${config.networking.hostName}.lan/"'';
        description = ''
          The address the QR code on the host page encodes: how a guest's
          phone reaches the guest page. A name the LAN's DNS resolves, or
          an address with a reservation behind it.
        '';
      };
      albumArt = mkOption {
        type = types.bool;
        default = true;
        description = ''
          Show cover art beside what is playing.

          art.nix builds a cache: one cover.jpg per album directory, taken
          from a picture file beside the audio when there is one and pulled
          out of the tags with ffmpeg when there is not, since most
          libraries keep the cover inside the files. nginx serves that
          cache and nothing else, so no audio is reachable over HTTP. The
          first scan over a large library runs for a while at idle
          priority; afterwards only changed album directories cost
          anything.
        '';
      };
      albumArtSize = mkOption {
        type = types.ints.between 64 4096;
        default = 600;
        description = ''
          The longest edge, in pixels, a cached cover is scaled down to. A
          picture already smaller than this is left alone. 600 is about
          twice what the page draws on a phone, so it still looks right on
          a desktop and on a high-density screen.
        '';
      };
      hostPath = mkOption {
        type = types.strMatching "/.+";
        default = "/host";
        description = ''
          The path that opens the page in the host role, with the queue,
          transport, volume and the QR. Every other path is the guest
          page. A convention the page honours, not a credential: both
          roles reach the same websocket to MPD.
        '';
      };
    };

    party = {
      enable = lib.mkEnableOption ''
        party mode.

        The guest page gains the queue, read only, with a veto button on
        each entry. A guest's vote is written as an MPD sticker on the
        track's URI, so every browser sees the same count without
        anything on the player keeping score, and when the count reaches
        party.vetoes the track leaves the queue and its votes are
        cleared.

        This adds no security and removes none. The guest page already
        reaches the same websocket as the host page, so this is about
        what the page OFFERS a guest, not about what the player permits.
        A vote is one per browser per track, named by the nickname that
        browser made up for itself, and anyone who clears their browser
        storage votes again under a new name. For a room of invited
        people that is the right trade. It is not a voting system and
        should not be mistaken for one
      '';
      vetoes = mkOption {
        type = types.ints.positive;
        default = 3;
        description = ''
          How many distinct guests have to vote against a track before it
          leaves the queue.
        '';
      };
      requestsNext = mkOption {
        type = types.bool;
        default = true;
        description = ''
          Where a guest's track goes in party mode. True: straight after
          the track that is playing, behind the requests already waiting
          there, so requests are heard in the order they were asked for
          and the rest of the queue carries on after them. False: at the
          end of the queue, as outside party mode. With MPD's random on,
          a request is also given a priority, so it comes before the rest
          of the queue, though requests are then not in the order they
          were asked for. A track already waiting to be played is not
          added a second time. Read only in party mode, and only for a
          guest's add; the host's add is unchanged.
        '';
      };
      requests = {
        limit = mkOption {
          type = types.ints.unsigned;
          default = 10;
          description = ''
            How many tracks a guest's browser may ask for before it has
            to wait. 0 is no limit. Kept by the page in that browser's
            storage: a courtesy, like the votes, and not a control.
          '';
        };
        refillMinutes = mkOption {
          type = types.ints.positive;
          default = 2;
          description = "Minutes until one request comes back.";
        };
      };
      boosts = {
        limit = mkOption {
          type = types.ints.unsigned;
          default = 1;
          description = ''
            How many boosts a guest's browser holds. A boost moves a
            track that is waiting in the queue to play next. 0 offers
            guests no boosts.
          '';
        };
        refillMinutes = mkOption {
          type = types.ints.positive;
          default = 20;
          description = "Minutes until one boost comes back.";
        };
      };
    };

    catalog = {
      url = mkOption {
        type = types.nullOr (types.strMatching "http://[^/]+");
        default = null;
        example = "http://192.168.8.107:8611";
        description = ''
          Where the catalog's api answers (services.filebort.music.api,
          filebort's module, which this flake passes on as
          nixosModules.catalog), as
          http://host:port with no path, or null when no machine keeps a
          catalog for this library. The catalog must read the same
          library as this player, from the same root: the page asks it
          about files by the names MPD gives them.

          The page does not talk to that machine. This host's nginx
          proxies /catalog/ to it (nix/module/ui.nix), so the page asks
          its own origin. With the catalog unreachable the page works as
          it does without one.
        '';
      };
    };

    youtube = {
      enable = lib.mkEnableOption ''
        queueing tracks from a YouTube link.

        The host page gains a field for a YouTube video or playlist link.
        The player fetches the audio with yt-dlp into youtube.directory, a
        folder inside the library export on the NAS, has MPD index it, and
        adds it to the end of the queue: one track for a video, the
        playlist's tracks in order for a playlist. youtube.nix describes
        what the helper will and will not run.

        The folder has to exist on the NAS before the first fetch, and the
        export has to let this host write to it: either the export maps all
        users to admin, or the nixtune-youtube user's uid can write to the
        folder
      '';
      directory = mkOption {
        type = types.strMatching "[A-Za-z0-9_][A-Za-z0-9_.-]*";
        default = "_youtube";
        description = ''
          The folder the downloads go to, at the top of the library export:
          library.export with this appended is mounted read-write, and the
          tracks appear in MPD under this name. One path component, no
          spaces.
        '';
      };
      package = mkOption {
        type = types.package;
        default = pkgs.yt-dlp;
        defaultText = lib.literalExpression "pkgs.yt-dlp";
        description = ''
          The yt-dlp to run. YouTube changes what yt-dlp has to do every few
          weeks, so when fetches start failing with extractor errors, point
          this at a newer build or update the flake.
        '';
      };
      maxMinutes = mkOption {
        type = types.ints.between 1 600;
        default = 20;
        description = "The longest video, in minutes, the helper will fetch. Live streams are refused whatever this is.";
      };
      maxSize = mkOption {
        type = types.strMatching "[0-9]+[KMG]";
        default = "300M";
        description = "The largest audio stream the helper will download, in yt-dlp's notation.";
      };
      artist = mkOption {
        type = types.strMatching "[A-Za-z0-9][A-Za-z0-9 ._-]*";
        default = "YouTube";
        description = ''
          The album artist every download is tagged with. The page pins this
          row to the top of its artist column, so the downloads are one
          place to look until they are retagged. Letters, digits, spaces,
          dots, underscores and hyphens.
        '';
      };
      maxPlaylistItems = mkOption {
        type = types.ints.between 1 500;
        default = 50;
        description = ''
          How many videos of a playlist link the helper fetches, from the
          top. The limits above apply to each of them. The videos are fetched
          one after another, so a long playlist fills the queue over minutes.
        '';
      };
    };

    arbitration.resumeAfterRenderer = mkOption {
      type = types.bool;
      default = true;
      description = ''
        Resume MPD when a renderer that paused it stops streaming. With
        multiroom on, AirPlay's pause and resume go through the
        coordinator, which resumes what it paused; this then applies only
        when the coordinator did not answer and the hook paused MPD itself.
      '';
    };

    renderers = {
      airplay = {
        enable = lib.mkEnableOption "AirPlay through shairport-sync";
        name = mkOption {
          type = types.str;
          default = config.networking.hostName;
          defaultText = lib.literalExpression "config.networking.hostName";
          description = "Name advertised to AirPlay senders.";
        };
        version = mkOption {
          type = types.enum [
            1
            2
          ];
          default = 2;
          description = ''
            Which AirPlay to offer. 2 runs nixpkgs' shairport-sync-airplay2,
            patched to bind its stream sockets in a fixed range
            (packages/shairport-sync), with NQPTP beside it: the player
            appears in the Home app and in multi-speaker AirPlay, and opens
            TCP 7000, UDP 319 and 320, UDP 6001 to 6011, and TCP and UDP
            6200 to 6231. 1 runs nixpkgs' classic build alone, on TCP 5000
            and UDP 6001 to 6011. airplay.nix says what each port is for.
          '';
        };
      };
      upnp = {
        enable = lib.mkEnableOption "a UPnP renderer through upmpdcli";
        friendlyName = mkOption {
          type = types.str;
          default = config.networking.hostName;
          defaultText = lib.literalExpression "config.networking.hostName";
        };
        package = mkOption {
          type = types.package;
          default = pkgs.callPackage ../../packages/upmpdcli.nix { };
          defaultText = lib.literalExpression "nixtune's packages/upmpdcli.nix, built with this host's pkgs";
          description = "upmpdcli, which nixpkgs does not carry.";
        };
      };
    };

    # What nixtune writes and expects to find again after a reboot. Read by
    # an impermanence setup; nixtune itself does nothing with it.
    # Not readOnly: more than one part owns state, and each declares its
    # own, so the definitions merge into one list for the consumer to read.
    persistPaths = mkOption {
      type = types.listOf types.str;
      default = [ ];
      description = "Directories holding nixtune's state. Set by the parts that own them.";
    };

    # Set by hardware.nix from the board and the audio output; read by the
    # other files.
    output = {
      kind = mkOption {
        type = types.enum [
          "alsa"
          "null"
        ];
        readOnly = true;
        internal = true;
      };
      card = mkOption {
        type = types.nullOr types.str;
        readOnly = true;
        internal = true;
      };
      device = mkOption {
        type = types.nullOr types.str;
        readOnly = true;
        internal = true;
      };
      mixer = mkOption {
        type = types.nullOr types.str;
        readOnly = true;
        internal = true;
      };
      convert = mkOption {
        type = types.bool;
        readOnly = true;
        internal = true;
      };
    };
  };

  config = lib.mkIf cfg.enable {
    # Wifi needs NetworkManager; the profile below is written through it.
    # mkDefault, so a host that already made that choice keeps it.
    networking.networkmanager.enable = lib.mkIf wantWifi (lib.mkDefault true);

    # A Pi 5 on wifi with powersave on drops off the network for seconds at
    # a time, which a stream notices and a phone's AirPlay sender notices
    # more. Off the moment a wifi SSID is declared.
    networking.networkmanager.wifi.powersave = lib.mkIf wantWifi false;

    networking.networkmanager.ensureProfiles = lib.mkIf haveWifi {
      environmentFiles = [ cfg.wifi.pskFile ];
      profiles.${cfg.wifi.ssid} = {
        connection = {
          id = cfg.wifi.ssid;
          type = "wifi";
          autoconnect = true;
        };
        wifi = {
          mode = "infrastructure";
          ssid = cfg.wifi.ssid;
        };
        wifi-security = {
          key-mgmt = "wpa-psk";
          psk = "$PSK";
        };
        ipv4.method = "auto";
        ipv6 = {
          method = "auto";
          addr-gen-mode = "stable-privacy";
        };
      };
    };

    assertions = [
      {
        assertion = wantWifi -> config.networking.networkmanager.enable;
        message = "services.nixtune.wifi.ssid is set but networking.networkmanager.enable is false; the wifi profile is written through NetworkManager.";
      }
      {
        assertion = cfg.playlists.onIndex -> cfg.library.index.host != null;
        message = "services.nixtune.playlists.onIndex is set but services.nixtune.library.index.host is null: there is no index to keep the playlists on.";
      }
    ];

    warnings = lib.optional (wantWifi && !haveWifi) ''
      ${config.networking.hostName}: services.nixtune.wifi.ssid is set and
      services.nixtune.wifi.pskFile is null, so no wifi profile is written
      and the player is reachable over ethernet only. Provide the PSK file
      (one line, PSK=<passphrase>) and rebuild.
    '';

    environment.systemPackages = [
      pkgs.alsa-utils
      pkgs.mpc
    ];
  };
}