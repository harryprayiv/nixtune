# Multiroom: services.nixtune.multiroom.*, specified in
# .inference/nixtune-multiroom.allium.
#
# Each room runs two services beside MPD:
#
#   nixtune-room    the coordinator and the room's Sendspin server, one
#                   process. It reads MPD's multiroom fifo and serves its
#                   control socket, both in /run/nixtune-room. Pages and
#                   peers reach it through nginx at /room.
#   nixtune-player  sendspin-cli's player on the DAC, listening on 8928 for
#                   the servers of the declared rooms and nothing else. Its
#                   credentials are written from the secret files before
#                   every start (rule PlayerCredentialsProvisioned).
#
# WHO SWITCHES WHAT (nixtune.allium decision 48 b, built 2026-12-14).
#
# On a room whose deck carries the sound (services.nixtune.seamless, the
# default), MPD's one output is the deck in every case and nothing about
# MPD changes for a group. The coordinator asks the deck's Conductor,
# with nixtune_group, whose the card is and whether the deck's mix goes
# to the room's stream:
#
#   alone             the card is the deck's, the stream is off
#   feeding a group   the deck writes its mix, every fade and crossfade
#                     in it and no level, to the fifo below, where the
#                     room's Sendspin server reads it; the card is the
#                     room's player's
#   following         the card is the room's player's, the stream is off
#
# The level stays each room's own. In a group the player's samples do
# not pass the deck, so the deck moves the level on a control instead:
# the card's own where it has one (services.nixtune.output.mixer), and
# on a card with none (HDMI, the headphone jack) one that the player's
# ALSA device adds, a softvol named "nixtune". The fader, Home Assistant
# and the timed fades move it exactly as they move the level of a room
# alone.
#
# On a room where MPD writes the card itself (seamless off), MPD gains a
# fifo output named "multiroom", off until the coordinator turns it on,
# and the coordinator switches MPD's two outputs as it always did.
#
# ZONES (multiroom.zones, built 2026-12-27). A zone is rooms declared to
# play together: one leader, whose queue the zone plays, and its
# followers. It is a declaration, the same on every room, like peers,
# so nothing has to be set up on the page and nothing has to be
# remembered by a room: a room that boots looks to its zone's leader
# and follows it, and a zone whose leader restarts comes back together
# by itself. What a room does remember, in /var/lib/nixtune-room, is
# whether it was asked to stand apart from its zone (`nixtune-room ctl
# zone leave`, or the page), which is how a zone is split for an evening
# without a rebuild. A zone's leader with AirPlay 2 also runs the zone's
# own AirPlay receiver (zone-airplay.nix), whose sound plays in every room of
# the zone; this file gives the coordinator the pipe it arrives on.
#
# Unlike the rest of the module, the options are declared here rather than
# in default.nix: they are one subsystem, off by default, and default.nix
# reads none of them.
#
# SECRETS. Every secret is a path at runtime to a file holding one
# base64url value, which is what `nixtune-room keys` writes and what a sops
# secret becomes. How the file gets onto the machine is the consumer's
# business, as with the wifi passphrase. The server's key and PSKs must be
# readable by the nixtune-room user, the player's by nixtune-player; with
# sops-nix that is `owner` on each secret.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkOption types;

  cfg = config.services.nixtune;
  mr = cfg.multiroom;
  out = cfg.output;

  roomName = types.strMatching "[a-z][a-z0-9-]*";
  key = types.strMatching "[A-Za-z0-9_-]{43}";

  zoneOf = types.submodule (
    { name, config, ... }:
    {
      options = {
        title = mkOption {
          type = types.str;
          default = name;
          example = "Downstairs";
          description = "What the zone is called on the page.";
        };
        rooms = mkOption {
          type = types.listOf roomName;
          example = [
            "kitchen"
            "living-room"
          ];
          description = "The rooms of the zone, 2 to 16 of them, each a key of peers. A room is in one zone at most.";
        };
        leader = mkOption {
          type = roomName;
          example = "living-room";
          description = ''
            The room whose queue the zone plays, and which runs the zone's
            AirPlay receiver. The other rooms follow it. Best a wired room
            that is always on: while it is down the zone is silent.
          '';
        };
        airplay = {
          enable = mkOption {
            type = types.bool;
            default = true;
            description = ''
              Whether the zone has an AirPlay receiver of its own, on its
              leader, whose sound plays in every room of the zone
              (zone-airplay.nix). It runs where the leader has
              renderers.airplay.enable with AirPlay 2, beside the leader's
              own receiver, which goes on playing in that room alone.
            '';
          };
          name = mkOption {
            type = types.str;
            default = config.title;
            defaultText = lib.literalExpression "the zone's title";
            description = "The name the zone's receiver advertises to AirPlay senders. Not the name of any room's own receiver.";
          };
        };
      };
    }
  );

  peer = types.submodule {
    options = {
      host = mkOption {
        type = types.str;
        example = "lab.lan";
        description = "The room's host, as this room reaches it.";
      };
      port = mkOption {
        type = types.port;
        default = 80;
        description = "The port the room's page is served on, where nginx proxies /room to its coordinator.";
      };
      serverKey = mkOption {
        type = key;
        description = "The room's Sendspin server_id: its server's public key, as `nixtune-room keys` prints it.";
      };
      playerKey = mkOption {
        type = key;
        description = "The room's Sendspin client_id: its player's public key, as `nixtune-room keys` prints it.";
      };
      outputDelay = mkOption {
        type = types.ints.between 0 5000;
        default = 0;
        description = ''
          Milliseconds between the room's DAC output and the sound leaving
          its speakers. 0 for every room so far: no DSP anywhere in the
          chains.
        '';
      };
    };
  };

  # The coordinator's websocket, behind nginx at /room.
  roomPort = 8605;
  playerPort = 8928;
  runtimeDir = "/run/nixtune-room";
  controlSocket = "${runtimeDir}/control.sock";
  fifo = "${runtimeDir}/fifo";
  playerState = "/var/lib/nixtune-player";
  # Where a room keeps the one thing it remembers: that it was asked to
  # stand apart from its zone.
  roomState = "/var/lib/nixtune-room";

  # The zone this room is declared in, if any. The assertions below make
  # sure there is at most one.
  zonesHere = lib.filterAttrs (_: z: lib.elem mr.room z.rooms) mr.zones;
  zoneName = if zonesHere == { } then null else lib.head (lib.attrNames zonesHere);
  thisZone =
    if zoneName == null then
      null
    else
      let
        z = mr.zones.${zoneName};
      in
      {
        name = zoneName;
        inherit (z) title leader rooms;
        leads = z.leader == mr.room;
        airplay = z.airplay;
      };

  # Whether this room runs its zone's AirPlay receiver: it leads the
  # zone, and it has AirPlay 2 of its own for the receiver to run beside.
  zoneAirplay =
    thisZone != null
    && thisZone.leads
    && thisZone.airplay.enable
    && cfg.renderers.airplay.enable
    && cfg.renderers.airplay.version == 2;

  # Where the zone's receiver writes its sound, for the room's Sendspin
  # server to read, and how long before a sample is to be heard it is
  # written. One second is shairport-sync's own figure for a pipe, and is
  # more than the send-ahead of a group with a wifi room in it, so what a
  # sender shows on its screen and what the rooms play stay together.
  rendererFifo = "${runtimeDir}/renderer";
  rendererLeadMs = 1000;

  duplicates = xs: lib.unique (lib.filter (x: lib.count (y: y == x) xs > 1) xs);

  alsaOutputName = if out.kind == "alsa" then out.card else "null";

  # Whether the deck carries this room's sound, and so whether the
  # coordinator asks the Conductor or switches MPD's outputs.
  deckCarries = cfg.deck.streaming;

  streamParts = lib.splitString ":" mr.streamFormat;
  streamRate = lib.elemAt streamParts 0;
  streamBits = lib.elemAt streamParts 1;
  streamChannels = lib.elemAt streamParts 2;
  seamlessParts = lib.splitString ":" cfg.seamless.format;
  seamlessRate = lib.toInt (lib.elemAt seamlessParts 0);

  # A group's stream is at 44.1 or 48 kHz, which is what every Sendspin
  # player takes. A deck on a DAC mixes at two or four times that, and
  # brings its mix down to the stream's rate on the way out: only by a
  # whole factor, so the stream's rate is the one of the two that the
  # deck's rate is a multiple of.
  streamFamily = if lib.mod seamlessRate 44100 == 0 then "44100" else "48000";
  streamFactor = seamlessRate / lib.toInt streamRate;

  # On a card with no control of its own the player's device carries
  # one, so that the room has a level in a group at all.
  softLevel = deckCarries && out.mixer == null;
  levelControl = "nixtune";

  # sendspin-cli finds its device among the ones PortAudio lists, by name
  # prefix; a bare hw:CARD=...,DEV=... name is not among them, and its
  # fallback for one needs aplay and then cannot check the stream's format
  # against the card. PortAudio does list the PCMs of the user's
  # ~/.asoundrc, so the player gets one, named nixtune, that is the card
  # MPD uses. On a DAC there is no plugin between them. On an output that
  # MPD converts for (the Pi's headphone jack, HDMI) the player's stream
  # needs the same conversion, so nixtune is a plug over MPD's device,
  # which for HDMI is the iec958 plugin.
  playerConverts = out.kind == "alsa" && out.convert && mr.playerCard == out.card;

  playerDevice =
    if playerConverts then
      ''
        type plug
        slave.pcm "${out.device}"
      ''
    else
      ''
        type hw
        card "${toString mr.playerCard}"
        device ${toString mr.playerCardDevice}
      '';

  # What softvol sits on: the output's own device where the card needs
  # one (HDMI's iec958 plugin), otherwise the card itself.
  softSlave =
    if playerConverts then
      ''slave.pcm "${out.device}"''
    else
      ''
        slave.pcm {
          type hw
          card "${toString mr.playerCard}"
          device ${toString mr.playerCardDevice}
        }
      '';

  # With softLevel, the player's stream passes ALSA's softvol on its way
  # to the card: a control named "nixtune" on the card, which exists
  # from the first time the device is opened and which the deck writes
  # with amixer like any card's own. Half-decibel steps down to -90 dB;
  # its lowest step is silence.
  #
  # ONE plug, in front, and softvol straight on the device: the shape of
  # alsa-lib's own default for vc4-hdmi (plug, softvol, iec958). A second
  # plug behind softvol aborts alsa-lib on that card when anything asks
  # the device what it can do (pcm_params.c, snd_interval_empty), which
  # killed the player at every start on labtunes on 2026-12-14. It is
  # one PCM with nothing else named, because PortAudio opens every named
  # PCM it finds when the player starts.
  playerAsoundrc = pkgs.writeText "nixtune-player-asoundrc" (
    if softLevel then
      ''
        pcm.nixtune {
          type plug
          slave.pcm {
            type softvol
            ${softSlave}
            control {
              name "${levelControl}"
              card "${toString mr.playerCard}"
            }
            min_dB -90.0
            max_dB 0.0
            resolution 181
          }
        }
      ''
    else
      ''
        pcm.nixtune {
          ${playerDevice}
        }
      ''
  );

  roomJson = pkgs.writeText "room.json" (
    builtins.toJSON {
      room = mr.room;
      peers = lib.mapAttrs (_: p: {
        inherit (p) host port serverKey playerKey;
        path = "/room";
        outputDelayMs = p.outputDelay;
      }) mr.peers;
      acoustics = mr.acoustics;
      timing = {
        audienceGraceMs = mr.timing.audienceGrace;
        orphanTimeoutMs = mr.timing.orphanTimeout;
        playerReadyTimeoutMs = mr.timing.playerReadyTimeout;
        maxSuspensionMs = mr.timing.maxSuspension;
        reconcileIntervalMs = mr.timing.reconcileInterval;
        peerTimeoutMs = mr.timing.peerTimeout;
      };
      listen = {
        websocketHost = "127.0.0.1";
        websocketPort = roomPort;
        inherit controlSocket;
      };
      mpd = {
        host = "127.0.0.1";
        port = cfg.mpd.port;
        # Where the other rooms' Conductors listen. One number for the
        # house, as peers and zones are one declaration for the house.
        peerPort = cfg.mpd.port;
        alsaOutput = alsaOutputName;
        fifoOutput = "multiroom";
        routing = if deckCarries then "conductor" else "outputs";
      };
      secrets = {
        serverKey = mr.secrets.serverKeyFile;
        playerKey = mr.secrets.playerKeyFile;
        serverPsks = mr.secrets.serverPskFiles;
        playerPsks = mr.secrets.playerPskFiles;
      };
      sendspin = {
        inherit playerPort;
        playerPath = "/sendspin";
        inherit fifo;
        format = mr.streamFormat;
        # A 24-bit sample from the deck is a full-scale 32-bit one; from
        # MPD's fifo output it is 24 bits in the low three bytes.
        container = if deckCarries then "s32" else "s24in32";
        # The pipe of the zone's AirPlay receiver, on the room that runs
        # it (zone-airplay.nix).
        renderer =
          if mr.rendererPipe then
            {
              fifo = rendererFifo;
              leadMs = rendererLeadMs;
            }
          else
            null;
      };
      # This room's zone. The whole table is on the page
      # (capabilities.json); a coordinator needs only its own.
      zone =
        if thisZone == null then
          null
        else
          {
            inherit (thisZone) name leader rooms;
          };
      stateDir = roomState;
    }
  );

  ctl = "${lib.getExe mr.package} ctl --socket ${controlSocket}";

  # The player's hooks carry the server_id. A declared room's server is a
  # peer the coordinator itself asked for: the hook only tells the
  # coordinator the player is about to open the DAC (start) or has closed
  # it (stop, run once the device is released, by the
  # stop-hook-after-release patch), which the coordinator waits for before
  # it gives the DAC to MPD or an interrupter. Any other server is an
  # interrupter. With unpaired access off and only the declared rooms in
  # the player's pairing store, no other server can get this far yet; the
  # interrupters option (stage 5) is what lets one.
  declaredServers = lib.concatStringsSep " " (lib.mapAttrsToList (_: p: p.serverKey) mr.peers);
  playerHook =
    event: output:
    pkgs.writeShellApplication {
      name = "nixtune-player-${event}";
      text = ''
        for known in ${declaredServers}; do
          if [ "''${SENDSPIN_SERVER_ID:-}" = "$known" ]; then
            exec ${ctl} player-output ${output}
          fi
        done
        exec ${ctl} interruption-${event} foreign-sendspin
      '';
    };
in
{
  options.services.nixtune.multiroom = {
    enable = lib.mkEnableOption ''
      multiroom: this room can play another room's music in sync, and
      serve its own to other rooms, over Sendspin. Off contributes nothing
    '';

    package = mkOption {
      type = types.package;
      default = pkgs.callPackage ../../packages/nixtune-room { };
      defaultText = lib.literalExpression "nixtune's packages/nixtune-room, built with this host's pkgs";
      description = "nixtune-room: the coordinator and the room's Sendspin server.";
    };

    playerPackage = mkOption {
      type = types.package;
      default = pkgs.callPackage ../../packages/sendspin { };
      defaultText = lib.literalExpression "nixtune's packages/sendspin: sendspin-cli at the tested release, patched";
      description = "The Sendspin player. Its `sendspin daemon` is what runs.";
    };

    room = mkOption {
      type = roomName;
      default = config.networking.hostName;
      defaultText = lib.literalExpression "config.networking.hostName";
      example = "kitchen";
      description = "This room's name, which must be a key of peers.";
    };

    peers = mkOption {
      type = types.attrsOf peer;
      default = { };
      description = ''
        Every room in the home, this one included, by room name. The same
        attrset on every room: put it in a file the hosts share. The keys
        are what `nixtune-room keys --rooms a,b,c --out DIR` prints.
      '';
    };

    acoustics = mkOption {
      type = types.attrsOf (types.attrsOf (types.ints.between 0 5000));
      default = { };
      example = {
        kitchen.lab = 9;
      };
      description = ''
        acoustics.<focus>.<room>: milliseconds of travel from <room>'s
        speakers to the listening spot in <focus>. Rooms that cannot be
        heard from <focus> are left out. Found by calibration, then
        declared here, identically on every room.
      '';
    };

    zones = mkOption {
      type = types.attrsOf zoneOf;
      default = { };
      example = lib.literalExpression ''
        {
          downstairs = {
            title = "Downstairs";
            leader = "living-room";
            rooms = [ "living-room" "kitchen" ];
          };
        }
      '';
      description = ''
        Rooms that are declared to play together, by zone name
        ([a-z][a-z0-9-]*). The same attrset on every room, like peers.

        A zone plays its leader's queue in all of its rooms, in time, and
        is one listing on the page's Rooms view: one fader that moves
        every room of it together, each room's own fader under it as that
        room's trim, and its timings. It needs nobody to form it. A room
        that boots follows its zone's leader by itself, and goes on
        looking for a leader that is away for as long as it takes, so a
        zone comes back together after any restart. Zones can be grouped
        with each other and with single rooms from the page, which is
        temporary, as every group is.

        A room can be asked to stand apart from its zone, from the page
        or with `nixtune-room ctl zone leave`, and back with `zone
        rejoin`. That is kept across restarts. Asked of the leader, it
        splits the whole zone.

        With airplay.enable (the default), a leader that has
        renderers.airplay.enable with AirPlay 2 runs a second AirPlay
        receiver under the zone's name, and what is sent to it plays in
        every room of the zone.
      '';
    };

    presets = mkOption {
      type = types.attrsOf (
        types.submodule {
          options = {
            levels = mkOption {
              type = types.attrsOf (types.ints.between 0 100);
              default = { };
              example = {
                kitchen = 20;
                lab = 35;
              };
              description = "The level each room goes to, 0 to 100, by room name. A room left out is left where it is.";
            };
            acoustics = mkOption {
              type = types.attrsOf (types.attrsOf (types.ints.between 0 5000));
              default = { };
              example = {
                kitchen.lab = 31;
              };
              description = "Travel times the mix puts in force when it is recalled, in the shape of multiroom.acoustics. They hold until a room restarts.";
            };
          };
        }
      );
      default = { };
      example = lib.literalExpression ''
        {
          "late" = {
            levels = { kitchen = 12; lab = 9; };
          };
        }
      '';
      description = ''
        Mixes the page's Rooms view offers by name, the same on every
        room: a level for each room, and optionally travel times.
        Recalling one sends every room it names to its level over
        Kissaten mode's fade, along its glide. A mix can also be saved
        from the page, in one browser, and the page prints the
        declaration that puts it here.
      '';
    };

    streamFormat = mkOption {
      type = types.enum [
        "44100:24:2"
        "48000:24:2"
        "44100:16:2"
        "48000:16:2"
      ];
      default = if deckCarries then "${streamFamily}:24:2" else "44100:24:2";
      defaultText = lib.literalExpression ''"48000:24:2" where the deck mixes at 48, 96 or 192 kHz, "44100:24:2" at 44.1, 88.2 or 176.4 kHz and where MPD writes the card'';
      description = ''
        What a group's stream is sent as, PCM (M19). The same on every
        room: a room's player takes the stream of whichever room leads.

        On a room whose deck carries the sound, the deck's mix goes out at
        this rate: its own (services.nixtune.seamless.format), or a half
        or a quarter of it, which the deck brings it down to. So a DAC at
        96 kHz and an HDMI output at 48 kHz both give a 48 kHz stream.
        The channels are the deck's. Rooms whose decks run at rates of
        the two families (44.1 and 48 kHz) cannot share a stream: set
        seamless.format on one of them.

        Where MPD writes the card, MPD resamples to this in group mode
        only. 24 bits so nothing is lost on the way.
      '';
    };

    deck = mkOption {
      type = types.attrs;
      readOnly = true;
      internal = true;
      default = {
        # The room's stream, which the deck writes while the room feeds
        # a group.
        stream = fifo;
        rate = streamRate;
        sample = if streamBits == "24" then "s32" else "s16";
        inherit runtimeDir;
        # Where the deck writes the room's level while the card is the
        # player's.
        control = {
          card = if softLevel then toString mr.playerCard else out.card;
          name = if softLevel then levelControl else out.mixer;
        };
      };
      description = ''
        What nixtune-deck needs to play its part in a group. Read by
        volume.nix.
      '';
    };

    zone = mkOption {
      type = types.nullOr types.attrs;
      readOnly = true;
      internal = true;
      default = thisZone;
      description = ''
        The zone this room is declared in, or null: its name, title,
        leader and rooms, whether this room leads it, and its airplay
        settings. Read by zone-airplay.nix and ui.nix.
      '';
    };

    rendererPipe = mkOption {
      type = types.bool;
      internal = true;
      default = zoneAirplay;
      description = ''
        Whether the room's Sendspin server reads a renderer's pipe, which
        is so wherever the zone's AirPlay receiver runs. Set by hand
        only by the zones rehearsal (nix/tests/zones.nix), whose rooms
        have no sound card for AirPlay and write the pipe themselves.
      '';
    };

    renderer = mkOption {
      type = types.attrs;
      readOnly = true;
      internal = true;
      default = {
        # Whether this room runs its zone's AirPlay receiver.
        enable = zoneAirplay;
        fifo = rendererFifo;
        leadMs = rendererLeadMs;
        # What the receiver writes: the group's stream format, a 24-bit
        # sample as a full-scale 32-bit one.
        rate = lib.toInt streamRate;
        format = if streamBits == "24" then "S32_LE" else "S16_LE";
        channels = lib.toInt streamChannels;
        inherit ctl;
      };
      description = ''
        What the zone's AirPlay receiver needs to play to this room's
        group. Read by zone-airplay.nix.
      '';
    };

    playerCard = mkOption {
      type = types.nullOr types.str;
      default = out.card;
      defaultText = lib.literalExpression "config.services.nixtune.output.card";
      description = ''
        The ALSA card id the player opens: the card MPD uses, which the
        two never hold at once. A rehearsal VM with no sound card points
        this at snd-aloop's "Loopback". Left at the default on an output
        MPD converts for (headphones, HDMI), the player converts the same
        way and playerCardDevice is not used.
      '';
    };

    playerCardDevice = mkOption {
      type = types.ints.unsigned;
      default = 0;
      description = "The PCM device number on playerCard.";
    };

    secrets = {
      serverKeyFile = mkOption {
        type = types.str;
        example = "/run/secrets/nixtune-room/server-key";
        description = "This room's server private key. Readable by nixtune-room.";
      };
      playerKeyFile = mkOption {
        type = types.str;
        example = "/run/secrets/nixtune-room/player-key";
        description = "This room's player private key. Readable by nixtune-player.";
      };
      serverPskFiles = mkOption {
        type = types.attrsOf types.str;
        default = { };
        example = lib.literalExpression ''{ lab = "/run/secrets/nixtune-room/server-psk/lab"; }'';
        description = ''
          For every room in peers, this one included: the PSK this room's
          server shares with that room's player. Readable by nixtune-room.
        '';
      };
      playerPskFiles = mkOption {
        type = types.attrsOf types.str;
        default = { };
        example = lib.literalExpression ''{ lab = "/run/secrets/nixtune-room/player-psk/lab"; }'';
        description = ''
          For every room in peers, this one included: the PSK this room's
          player shares with that room's server. Readable by nixtune-player.
        '';
      };
    };

    timing = {
      audienceGrace = mkOption {
        type = types.ints.positive;
        default = 10000;
        description = "Milliseconds a source keeps its server path after its last follower leaves.";
      };
      orphanTimeout = mkOption {
        type = types.ints.positive;
        default = 180000;
        description = "Milliseconds a follower waits for an unreachable source before going back to its own queue. Longer than a Pi takes to reboot.";
      };
      playerReadyTimeout = mkOption {
        type = types.ints.positive;
        default = 10000;
        description = "Milliseconds a hold waits for the player to report itself available.";
      };
      maxSuspension = mkOption {
        type = types.ints.positive;
        default = 1800000;
        description = "Milliseconds a source keeps an interrupted follower in its audience.";
      };
      reconcileInterval = mkOption {
        type = types.ints.positive;
        default = 2000;
        description = "Milliseconds between a coordinator's checks of what is against what it intends.";
      };
      peerTimeout = mkOption {
        type = types.ints.positive;
        default = 2000;
        description = "Milliseconds a coordinator waits for another room to answer.";
      };
    };
  };

  config = lib.mkMerge [
    {
      services.nixtune.persistPaths = lib.mkIf mr.enable [
        playerState
        roomState
      ];
    }

    (lib.mkIf (cfg.enable && mr.enable) {
      assertions = [
        {
          assertion = mr.peers ? ${mr.room};
          message = "services.nixtune.multiroom.peers must include this room, ${mr.room}.";
        }
        {
          assertion = mr.playerCard != null;
          message = "services.nixtune.multiroom needs a card for the player; with hardware.audio \"none\" set multiroom.playerCard.";
        }
        {
          assertion = cfg.ui.enable;
          message = "services.nixtune.multiroom reaches other rooms through the page's nginx at /room; services.nixtune.ui.enable must be true.";
        }
        {
          assertion = lib.attrNames mr.secrets.serverPskFiles == lib.attrNames mr.peers;
          message = "services.nixtune.multiroom.secrets.serverPskFiles needs exactly one file per room in peers.";
        }
        {
          assertion = lib.attrNames mr.secrets.playerPskFiles == lib.attrNames mr.peers;
          message = "services.nixtune.multiroom.secrets.playerPskFiles needs exactly one file per room in peers.";
        }
        {
          assertion =
            !deckCarries
            || (
              lib.mod seamlessRate (lib.toInt streamRate) == 0
              && lib.elem streamFactor [
                1
                2
                4
              ]
              && streamChannels == lib.elemAt seamlessParts 2
            );
          message = "services.nixtune.multiroom.streamFormat (${mr.streamFormat}) must have the channels of services.nixtune.seamless.format (${cfg.seamless.format}) and its rate, or a half or a quarter of it: the deck brings its mix down to the group's stream by a whole factor only.";
        }
        {
          assertion = lib.all (n: builtins.match "[a-z][a-z0-9-]*" n != null) (lib.attrNames mr.zones);
          message = "services.nixtune.multiroom.zones: a zone's name is lower-case letters, digits and hyphens, starting with a letter, like a room's. Its title can be anything.";
        }
        {
          assertion = duplicates (lib.concatMap (z: lib.unique z.rooms) (lib.attrValues mr.zones)) == [ ];
          message = "services.nixtune.multiroom.zones: a room is in one zone at most; in more than one: ${
            lib.concatStringsSep ", " (duplicates (lib.concatMap (z: lib.unique z.rooms) (lib.attrValues mr.zones)))
          }.";
        }
      ]
      ++ lib.concatLists (
        lib.mapAttrsToList (name: z: [
          {
            assertion = lib.all (r: mr.peers ? ${r}) z.rooms;
            message = "services.nixtune.multiroom.zones.${name}.rooms names a room that is not in peers.";
          }
          {
            assertion = lib.elem z.leader z.rooms;
            message = "services.nixtune.multiroom.zones.${name}.leader, ${z.leader}, must be one of its rooms.";
          }
          {
            assertion =
              duplicates z.rooms == [ ] && lib.length z.rooms >= 2 && lib.length z.rooms <= 16;
            message = "services.nixtune.multiroom.zones.${name}.rooms must be 2 to 16 different rooms.";
          }
        ]) mr.zones
      );

      users.groups.nixtune-room = { };
      users.users.nixtune-room = {
        isSystemUser = true;
        group = "nixtune-room";
        description = "nixtune multiroom coordinator";
      };
      users.users.nixtune-player = {
        isSystemUser = true;
        group = "nixtune-room";
        extraGroups = [ "audio" ];
        home = playerState;
        description = "nixtune Sendspin player";
      };
      # MPD writes the fifo, 0660 in a 0750 directory, both nixtune-room's.
      users.users.${config.services.mpd.user}.extraGroups = [ "nixtune-room" ];

      # MPD sets up its fifo output when it starts, enabled or not, and
      # makes the fifo itself when the path is missing, failing outright
      # when the directory is. MPD starts before nixtune-room, so the
      # directory and the fifo are made at boot rather than by either
      # service. A fifo MPD finds already there, MPD never removes. Not a
      # RuntimeDirectory of nixtune-room, which systemd would delete,
      # fifo included, every time that unit stops.
      systemd.tmpfiles.rules = [
        "d ${runtimeDir} 0750 nixtune-room nixtune-room -"
        "p ${fifo} 0660 nixtune-room nixtune-room -"
      ]
      # The pipe of the zone's AirPlay receiver, made here for the reason
      # the stream's is: its writer starts on its own schedule, and must
      # find it there.
      ++ lib.optional mr.rendererPipe "p ${rendererFifo} 0660 nixtune-room nixtune-room -";

      # Only where MPD writes the card itself. A room whose deck carries
      # the sound has one MPD output, the deck, and the deck writes the
      # fifo.
      services.mpd.settings.audio_output = lib.mkIf (!deckCarries) (
        lib.mkAfter [
          {
            type = "fifo";
            name = "multiroom";
            path = fifo;
            format = mr.streamFormat;
            # The coordinator turns it on when the room's first follower
            # arrives and off after the last leaves (RoomBoots, M4).
            enabled = "no";
          }
        ]
      );

      systemd.services.nixtune-room = {
        description = "nixtune: multiroom coordinator and Sendspin server";
        wantedBy = [ "multi-user.target" ];
        after = [
          "mpd.service"
          "network-online.target"
        ];
        wants = [ "network-online.target" ];
        requires = [ "mpd.service" ];
        serviceConfig = {
          ExecStart = "${lib.getExe mr.package} run --config ${roomJson}";
          User = "nixtune-room";
          Group = "nixtune-room";
          # ProtectSystem=strict makes /run read-only; the control socket
          # is created here.
          ReadWritePaths = [ runtimeDir ];
          # Whether the room stands apart from its zone.
          StateDirectory = "nixtune-room";
          StateDirectoryMode = "0750";
          UMask = "0007";
          Restart = "always";
          RestartSec = 2;
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
          PrivateDevices = true;
          RestrictAddressFamilies = [
            "AF_UNIX"
            "AF_INET"
            "AF_INET6"
          ];
        };
      };

      systemd.services.nixtune-player = {
        description = "nixtune: Sendspin player on the DAC";
        wantedBy = [ "multi-user.target" ];
        after = [
          "nixtune-room.service"
          "sound.target"
          "network-online.target"
        ];
        wants = [ "network-online.target" ];
        # A player that keeps failing is retried for as long as it fails: a
        # room without its player still plays alone, and nothing else
        # restarts it. A DAC that MPD holds is not a failure: the player
        # waits for it (the daemon-waits-for-device patch).
        startLimitIntervalSec = 0;
        environment.HOME = playerState;
        serviceConfig = {
          ExecStartPre = [
            # Written fresh from the secret files before every start, so
            # the player's own store never drifts from the declaration.
            "${lib.getExe mr.package} provision-player --config ${roomJson} --state-dir ${playerState}"
            "${pkgs.coreutils}/bin/ln -sfn ${playerAsoundrc} ${playerState}/.asoundrc"
            # A player that starts has the DAC closed, whatever its last
            # run reported before it died. "-": a coordinator that is not
            # up yet starts with that belief anyway.
            "-${ctl} player-output closed"
          ]
          # softvol makes its control the first time its device is opened,
          # and makes it at full level. A second of silence through it
          # here makes the control before any group does, so the deck has
          # it to put the room's level on before the player's first sound.
          # "-": with the card in use the open fails, and the control is
          # then there from an earlier start, or alsactl has restored it.
          ++ lib.optional softLevel "-${pkgs.alsa-utils}/bin/aplay -q -D nixtune -t raw -f S16_LE -c ${streamChannels} -r ${streamRate} -d 1 /dev/zero";
          ExecStart = lib.concatStringsSep " " [
            "${mr.playerPackage}/bin/sendspin daemon"
            "--settings-dir ${playerState}"
            "--name ${mr.room}"
            "--port ${toString playerPort}"
            "--audio-device nixtune"
            "--audio-format pcm:${mr.streamFormat}"
            "--output-delay-ms ${toString mr.peers.${mr.room}.outputDelay}"
            # sendspin-cli's hardware volume mutes the DAC2 HD; the
            # volume is MPD's, written by volume.nix.
            "--hardware-volume false"
            "--unpaired-access false"
            "--disable-mpris"
            "--hook-start ${lib.getExe (playerHook "starts" "opening")}"
            "--hook-stop ${lib.getExe (playerHook "ends" "closed")}"
          ];
          User = "nixtune-player";
          Group = "nixtune-room";
          StateDirectory = "nixtune-player";
          StateDirectoryMode = "0700";
          Restart = "always";
          RestartSec = 2;
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateTmp = true;
        };
      };

      services.nginx.virtualHosts.nixtune.locations."/room" = {
        proxyPass = "http://127.0.0.1:${toString roomPort}";
        proxyWebsockets = true;
        extraConfig = ''
          proxy_read_timeout 1h;
        '';
      };

      # The player is reached by the other rooms' servers. Noise with
      # per-pair PSKs is what keeps anything else out.
      networking.firewall.allowedTCPPorts = [ playerPort ];

      environment.systemPackages = [ mr.package ];
    })
  ];
}