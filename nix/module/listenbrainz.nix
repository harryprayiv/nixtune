# Listens for ListenBrainz.
#
# ============================================================================
# WHAT THIS IS
# ============================================================================
#
# `nixtune-deck scrobble` is a second, small process of the deck's program.
# It connects to the Conductor on loopback as any MPD client does, asks
# `status` and `playlistid` every two seconds, and tells ListenBrainz when
# the room has listened to a song. It sends nothing else to the Conductor,
# so it cannot change what plays, and the deck does not know it exists.
#
# A listen is a song from the library heard for half its length or for four
# minutes, whichever is less, which is ListenBrainz's own rule. Heard is the
# time the room spent playing it: a pause does not count and neither does
# the part a seek skipped. A radio station is not submitted. The rule and
# its tests are in the deck (Scrobble.hs, ScrobbleSpec.hs).
#
# ============================================================================
# WITH MORE THAN ONE ROOM
# ============================================================================
#
# Turn it on in every room, with the same token. What is watched is this
# machine's own MPD through the Conductor. A room that follows another, in
# a group or a zone, has its own MPD paused and submits nothing, so a song
# the whole house heard is one listen, sent by the room whose queue it was.
# AirPlay and UPnP are not submitted: the sender is the player there and
# does its own.
#
# ============================================================================
# THE TOKEN
# ============================================================================
#
# tokenFile is a runtime path to a file holding the ListenBrainz user token
# and nothing else (listenbrainz.org, Settings, User token). It is handed
# to the service as a systemd credential, so the service runs as a user of
# its own that can read nothing else, and the token is given to curl on its
# standard input, never on a command line.
#
# ============================================================================
# WITHOUT A NETWORK
# ============================================================================
#
# A listen is written to /var/lib/nixtune-listenbrainz before it is sent and
# taken out when ListenBrainz has accepted it. Listens made while the
# network is away are sent later, oldest first, with the time they happened.
# The directory is in persistPaths. At most 5000 wait; past that the oldest
# are let go.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.nixtune;
  lb = cfg.listenbrainz;
  deck = pkgs.callPackage ../../packages/nixtune-deck { };
  stateDir = "/var/lib/nixtune-listenbrainz";
in
{
  options.services.nixtune.listenbrainz = {
    enable = lib.mkEnableOption "telling ListenBrainz what this room listened to";

    tokenFile = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "/run/secrets/listenbrainz-token";
      description = ''
        A runtime path to a file holding the ListenBrainz user token and
        nothing else. Never a store path.
      '';
    };

    api = lib.mkOption {
      type = lib.types.str;
      default = "https://api.listenbrainz.org";
      description = ''
        The ListenBrainz server. Another address is for a server of your
        own that speaks the same API.
      '';
    };
  };

  config = lib.mkIf lb.enable {
    assertions = [
      {
        assertion = lb.tokenFile != null;
        message = "services.nixtune.listenbrainz.enable is set and services.nixtune.listenbrainz.tokenFile is null; the token has to come from a file.";
      }
      {
        assertion = cfg.deck.active;
        message = "services.nixtune.listenbrainz needs nixtune-deck, which runs on a host with a sound output.";
      }
    ];

    services.nixtune.persistPaths = [ stateDir ];

    systemd.services.nixtune-listenbrainz = {
      description = "nixtune: listens for ListenBrainz";
      wantedBy = [ "multi-user.target" ];
      after = [
        "nixtune-deck.service"
        "network-online.target"
      ];
      wants = [
        "nixtune-deck.service"
        "network-online.target"
      ];
      serviceConfig = {
        ExecStart = lib.escapeShellArgs [
          (lib.getExe deck)
          "scrobble"
          "--conductor"
          "127.0.0.1:${toString cfg.mpd.port}"
          "--token-file"
          "%d/token"
          "--spool"
          stateDir
          "--api"
          lb.api
          "--curl"
          (lib.getExe pkgs.curl)
        ];
        LoadCredential = "token:${lb.tokenFile}";
        Restart = "always";
        RestartSec = 10;
        DynamicUser = true;
        StateDirectory = "nixtune-listenbrainz";
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
        ];
      };
    };
  };
}
