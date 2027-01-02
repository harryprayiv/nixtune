# The audio path, the level, and every change of what is audible:
# nixtune-deck.
#
# ============================================================================
# WHY THERE IS A PROCESS HERE AT ALL
# ============================================================================
#
# MPD cannot write the hardware volume on the DAC2 HD. It sets the level
# through snd_mixer_selem_set_playback_dB_all whenever the control's range
# is wider than 24 dB, and on this card every such write lands on raw 0,
# the TLV mute, and stays there (measured 2026-10-30; nixtune.allium
# decision 14). amixer writes the same card correctly.
#
# MPD also has no fade for a skip, a pause, a seek or a replaced queue:
# each one is a cut, mid-waveform, and the next sound starts at full level.
# And MPD cannot crossfade on request at all. Its crossfade only happens
# at the natural end of a track, its range command refuses the song that
# is playing, and it has one decoder. Even that crossfade is the wrong
# shape for two unrelated tracks: MPD weighs them by sin^2 and cos^2
# (pcm_mix), each at -6 dB half way, so the room dips 3 dB in the middle.
#
# ============================================================================
# THE DECK CARRIES THE SOUND (nixtune-deck.allium)
# ============================================================================
#
# With seamless on (the default), MPD's one output is a pipe output: MPD
# runs `nixtune-deck feed`, which hands the deck the read end of MPD's
# pipe and exits, and the deck reads MPD's samples directly, 32-bit float
# at the seamless rate. The deck mixes them and writes the card through
# aplay.
#
# MPD's pipe output has no clock of its own and writes as fast as it is
# read, so the deck keeps the next stretch of the track in hand: as long
# as the longest fade, plus 500 ms. A skip, a seek or a new queue then
# crossfades: the track fades out using that stretch of its own sound,
# while the new sound fades in over it the moment MPD sends it. A track's
# natural end crossfades into the next too, done by the deck: it splits
# MPD's stream where the next song begins and plays the two ends over
# each other, and MPD's own crossfade is held at 0.
#
# The fades follow their context: equal power wherever two sounds
# overlap, so the room's loudness holds through every crossfade, and
# even loudness where one sound goes to silence or comes up from it (a
# pause, play from silence). In Kissaten mode a crossfade's two halves
# are the same length, Kissaten mode's crossfade.
#
# The level is applied to the samples, in double precision; the card's
# own control is set to 0 dB each time the deck opens the card. A change
# of level moves promptly, or in Kissaten mode along the glide chosen on
# the page: sneak, straight, ease, settle or linger. The glide shapes the
# level only, never a crossfade.
#
# With seamless off (bit-perfect), nothing may touch the samples. The deck
# then owns the level only, writing the card's control through one
# long-running `amixer -s`, and a skip is MPD's own cut.
#
# ============================================================================
# THE CONDUCTOR
# ============================================================================
#
# The deck also takes MPD's port, as the Conductor. MPD itself moves to
# mpd.backendPort on loopback, where only the deck connects, and every MPD
# client goes through the Conductor: the page's MPD bridge, Home
# Assistant, mpc in the AirPlay hooks and the library timer, upmpdcli,
# the multiroom coordinator. Almost everything passes through byte for
# byte. A skip, a pause, a seek or a clear from any of them crossfades or
# fades exactly as one from the page does; setvol, volume and getvol are
# the deck's level and move along the same glide (so Home Assistant no
# longer mutes the DAC2 HD); and status and currentsong say the song the
# room is hearing and how far into it, not MPD's, which runs ahead by the
# stretch the deck holds. A pause is answered once the fade is over and
# the card is free.
#
# In a group of rooms (multiroom.nix) the coordinator asks the Conductor
# for the card and the stream with nixtune_group, and MPD's output stays
# what it is: the deck. While the room feeds a group the deck writes its
# mix to the room's stream and not to the card; while the card is the
# room's Sendspin player's, the deck moves the level on a control of
# the card, since the player's samples do not pass through it.
#
# The Conductor is also the one place that decides who has the card.
# Something else that wants it (AirPlay, through its hook in airplay.nix
# or through the multiroom coordinator) asks with the Conductor's own
# command, nixtune_yield, which `nixtune-deck yield` sends. It is a hard
# cut. The sound stops where it is, with no fade of any length; aplay is
# killed, so what the card still held is not played; and the answer
# comes as soon as the card is free, a few hundredths of a second, and
# says whether MPD was playing. None of it waits for MPD, which is
# paused meanwhile and put back to what the room was hearing, so the
# music picks up from there afterwards. The deck then leaves the card
# alone until MPD starts a stream again.
#
# ============================================================================
# THE ROOM'S PORT
# ============================================================================
#
# The Conductor listens a second time, on mpd.roomPort, for clients that
# want the room and not this machine's MPD: Home Assistant, Music
# Assistant, an MPD app on a phone. A room that plays its own queue
# answers alike on both ports. A room that follows another room
# (multiroom) is hearing that room's queue, and its own MPD is paused, so
# on mpd.port it says "paused" and a play there would start the wrong
# music. On the room's port a client is connected to the Conductor of the
# room that is playing: what is on, the queue, a skip and a pause are the
# group's, while setvol and the volume in status stay this room's own
# level. The multiroom coordinator tells the deck whom the room follows
# (nixtune_follow), and the deck disconnects the port's clients when that
# changes, so each finds the right room when it connects again.
#
# Both ports are open to the LAN with mpd.exposeOnLan and on loopback
# without it. A follower's deck connects to the followed room on that
# room's mpd.port, so in a group mpd.exposeOnLan is for every room or for
# none. The page and every service of this machine stay on mpd.port.
#
# ============================================================================
# THE PAGES' SIDE DOOR
# ============================================================================
#
# A page also talks to the deck directly, on a websocket at /volume:
#
#   level N            the level wanted
#   cut K + K lines    MPD commands that change what is audible, run as one
#                      change (a new queue: clear, add, play, in one fade)
#   hold / release     a scrub: what comes after the cuts stays silent
#                      until release
#   kissaten, fade,    Kissaten mode, its crossfade and its glide, held by
#   glide              the deck, the same for every page, kept across
#                      restarts
#
# and the deck tells every page what the room hears, sound by sound
# (voices), which is how the page draws a crossfade's two playheads and
# times its change of track.
#
# Anyone who can reach the page can use it. That is the same reach the MPD
# bridge already has, where a guest can queue and skip tracks, so it adds
# no access that was not there. A cut may only carry the commands listed
# in the deck's Requests module.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.nixtune;
  out = cfg.output;
  sm = cfg.seamless;

  # Whenever sound leaves the machine. The null output has nothing to ease.
  enabled = cfg.enable && cfg.ui.enable && out.kind == "alsa";
  streaming = enabled && sm.enable;
  hardware = out.mixer != null;

  deck = pkgs.callPackage ../../packages/nixtune-deck { };

  stateDir = "/var/lib/nixtune-deck";
  runtimeDir = "/run/nixtune-deck";
  feedSocket = "${runtimeDir}/feed.sock";

  pagesPort = 8601;
  bridgePort = 8602;

  # The card's buffer: how far behind the deck's writes the room hears.
  # Long enough that a garbage collection or a busy core never starves
  # the card, short enough that a press is heard at once.
  bufferMs = 150;

  # services.nixtune.seamless.format, as rate:bits:channels.
  formatParts = lib.splitString ":" sm.format;
  rate = lib.elemAt formatParts 0;
  bits = lib.elemAt formatParts 1;
  channels = lib.elemAt formatParts 2;

  # The crossfade at the natural end of a track outside Kissaten mode,
  # which the deck does itself while it streams (holding MPD's at 0).
  crossfadeOff = if sm.enable then sm.crossfade else null;

  conductorHost = if cfg.mpd.exposeOnLan then "0.0.0.0" else "127.0.0.1";

  deckArgs = [
    "run"
    "--pages"
    "127.0.0.1:${toString pagesPort}"
    "--conductor"
    "${conductorHost}:${toString cfg.mpd.port}"
    # The Conductor's second door: what the room is hearing.
    "--room"
    "${conductorHost}:${toString cfg.mpd.roomPort}"
    "--mpd"
    "127.0.0.1:${toString cfg.mpd.backendPort}"
    "--state-dir"
    stateDir
    "--fade-out-ms"
    (toString cfg.transitions.fadeOutMs)
    "--fade-in-ms"
    (toString cfg.transitions.fadeInMs)
  ]
  ++ lib.optionals (crossfadeOff != null) [
    "--crossfade-off"
    (toString crossfadeOff)
  ]
  ++ lib.optionals streaming [
    "--feed"
    feedSocket
    "--rate"
    rate
    "--channels"
    channels
    "--sample"
    (if bits == "16" then "s16" else "s32")
    "--device"
    out.device
    "--aplay"
    "${pkgs.alsa-utils}/bin/aplay"
    "--buffer-ms"
    (toString bufferMs)
  ]
  ++ lib.optionals hardware [
    "--amixer"
    "${pkgs.alsa-utils}/bin/amixer"
    "--card"
    out.card
    "--control"
    out.mixer
  ]
  # A room that can play in a group (multiroom.nix): where the deck
  # writes its mix while the room feeds one, and the control it moves
  # the room's level on while the card is the Sendspin player's.
  ++ lib.optionals grouped [
    "--group-stream"
    group.stream
    "--group-rate"
    group.rate
    "--group-sample"
    group.sample
    "--group-amixer"
    "${pkgs.alsa-utils}/bin/amixer"
    "--group-card"
    group.control.card
    "--group-control"
    group.control.name
  ]
  ++ lib.optionals shared [
    "--playlists"
    index
    "--playlists-room"
    cfg.playlists.room
    "--playlists-resume"
    cfg.playlists.resume
  ];

  grouped = streaming && cfg.multiroom.enable;
  group = cfg.multiroom.deck;

  # Saved playlists on the library's index (services.nixtune.playlists):
  # the Conductor sends every playlist command there.
  shared = cfg.playlists.onIndex && cfg.library.index.host != null;
  index = "${cfg.library.index.host}:${toString cfg.library.index.port}";

  # Copies the playlists this room's own MPD still holds to the index.
  # It asks MPD itself, on its own port behind the deck, since the deck's
  # port now answers for the index.
  playlistsToIndex = pkgs.writeShellScriptBin "nixtune-playlists-to-index" ''
    exec ${lib.getExe deck} playlists-to-index \
      --mpd 127.0.0.1:${toString cfg.mpd.backendPort} \
      --index ${lib.escapeShellArg index} \
      --room ${lib.escapeShellArg cfg.playlists.room} \
      "$@"
  '';
in
{
  options.services.nixtune = {
    volume.path = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      readOnly = true;
      internal = true;
      default = if enabled then "/volume" else null;
      description = ''
        Where the page reaches nixtune-deck, or null on a host with no
        sound output. Read by ui.nix for capabilities.json.
      '';
    };

    deck = {
      active = lib.mkOption {
        type = lib.types.bool;
        readOnly = true;
        internal = true;
        default = enabled;
        description = ''
          Whether nixtune-deck runs, and so stands in front of MPD on
          mpd.port as the Conductor. Read by mpd.nix.
        '';
      };
      streaming = lib.mkOption {
        type = lib.types.bool;
        readOnly = true;
        internal = true;
        default = streaming;
        description = ''
          Whether the deck carries the samples: MPD's output is a pipe
          into the deck, and the deck writes the card. Read by mpd.nix.
        '';
      };
      yieldCommand = lib.mkOption {
        type = lib.types.str;
        readOnly = true;
        internal = true;
        default = "${lib.getExe deck} yield --conductor 127.0.0.1:${toString cfg.mpd.port}";
        description = ''
          What a renderer's hook runs to take the card from the deck: MPD
          is paused and the sound cut with no fade, and the command
          returns once the card is free, printing playing or silent.
          Read by airplay.nix.
        '';
      };
      feedCommand = lib.mkOption {
        type = lib.types.str;
        readOnly = true;
        internal = true;
        default = "${lib.getExe deck} feed --socket ${feedSocket}";
        description = "What MPD's pipe output runs. Read by mpd.nix.";
      };
    };
  };

  config = lib.mkMerge [
    {
      services.nixtune.persistPaths = lib.mkIf enabled [ stateDir ];
    }

    (lib.mkIf enabled {
      users.users.nixtune-deck = {
        isSystemUser = true;
        group = "nixtune-deck";
      };
      users.groups.nixtune-deck = { };

      # MPD's pipe output runs `nixtune-deck feed` as MPD's user, which
      # connects to the feed socket in the deck's runtime directory.
      users.users.${config.services.mpd.user}.extraGroups = lib.mkIf streaming [ "nixtune-deck" ];

      networking.firewall.allowedTCPPorts = lib.mkIf cfg.mpd.exposeOnLan [
        cfg.mpd.port
        cfg.mpd.roomPort
      ];

      environment.systemPackages = lib.optional shared playlistsToIndex;

      assertions = [
        {
          assertion = cfg.mpd.roomPort != cfg.mpd.port && cfg.mpd.roomPort != cfg.mpd.backendPort;
          message = "services.nixtune.mpd.roomPort must differ from mpd.port and mpd.backendPort: the Conductor listens on each.";
        }
      ];

      systemd.services.nixtune-deck = {
        description = "nixtune: the audio path, the level and every change of what is audible";
        wantedBy = [ "multi-user.target" ];
        after = [
          "mpd.service"
          "sound.target"
        ];
        wants = [ "mpd.service" ];
        serviceConfig = {
          ExecStart = lib.escapeShellArgs ([ (lib.getExe deck) ] ++ deckArgs);
          Restart = "always";
          RestartSec = 1;
          User = "nixtune-deck";
          Group = "nixtune-deck";
          StateDirectory = "nixtune-deck";
          RuntimeDirectory = "nixtune-deck";
          RuntimeDirectoryMode = "0750";
          # The feed socket is made 0770, so MPD's user (in the group) can
          # connect to it.
          UMask = "0007";
          # The card and its control are owned by the audio group, and a
          # system service has no seat for logind to grant an ACL to. The
          # room's stream is a fifo in the multiroom coordinator's
          # directory, writable by its group.
          SupplementaryGroups = [ "audio" ] ++ lib.optional grouped "nixtune-room";
          # "-": the directory is made by tmpfiles (multiroom.nix), and a
          # deck started before it exists still starts.
          ReadWritePaths = lib.optional grouped "-${group.runtimeDir}";
          DeviceAllow = [ "char-alsa rw" ];
          # The deck writes the card every 10 ms while there is sound, and
          # aplay, its child, inherits this. A library scan or an art
          # extraction on the same four cores should not make it stutter.
          Nice = -10;
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          ProtectKernelTunables = true;
          ProtectControlGroups = true;
          LockPersonality = true;
          MemoryDenyWriteExecute = true;
          RestrictNamespaces = true;
          RestrictAddressFamilies = [
            "AF_UNIX"
            "AF_INET"
            "AF_INET6"
          ];
        };
      };

      # What reaches MPD as it starts reaches it through the deck's
      # Conductor, so it starts after the deck. nixtune-mpd-defaults is ordered
      # in mpd.nix, beside its own definition.
      systemd.services.upmpdcli = lib.mkIf cfg.renderers.upnp.enable {
        after = [ "nixtune-deck.service" ];
        wants = [ "nixtune-deck.service" ];
      };
      systemd.services.nixtune-room = lib.mkIf cfg.multiroom.enable {
        after = [ "nixtune-deck.service" ];
        wants = [ "nixtune-deck.service" ];
      };

      # One browser websocket to one TCP connection to the deck.
      systemd.services.nixtune-volume-ws = {
        description = "nixtune: websocket to nixtune-deck";
        wantedBy = [ "multi-user.target" ];
        after = [ "nixtune-deck.service" ];
        wants = [ "nixtune-deck.service" ];
        serviceConfig = {
          ExecStart = "${lib.getExe pkgs.websocat} -t -E ws-l:127.0.0.1:${toString bridgePort} tcp:127.0.0.1:${toString pagesPort}";
          Restart = "always";
          RestartSec = 2;
          DynamicUser = true;
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
        };
      };

      services.nginx.virtualHosts.nixtune.locations."/volume" = {
        proxyPass = "http://127.0.0.1:${toString bridgePort}";
        proxyWebsockets = true;
        extraConfig = ''
          proxy_read_timeout 1h;
        '';
      };
    })
  ];
}