# Lyrics for what is playing, from LRCLIB.
#
# ============================================================================
# WHAT THIS IS
# ============================================================================
#
# LRCLIB (lrclib.net) is a free database of lyrics, plain and timed, that
# needs no account and no key. `nixtune-deck lyrics` is a small process of
# the deck's program. It connects to the Conductor on loopback as any MPD
# client does, asks `status` and `playlistid` every two seconds, and looks
# up the song the room hears and the one after it. It sends the Conductor
# nothing else, so it cannot change what plays.
#
# What LRCLIB answers is kept as a file in a cache that mirrors the
# library's layout, one file a song, named for the song's file with .json
# added, the way art.nix keeps covers. nginx serves the cache at /lyrics
# and the page asks for exactly one path (Lyrics.purs).
#
# ============================================================================
# WHY THE PLAYER ASKS AND NOT THE PAGE
# ============================================================================
#
# A page could ask LRCLIB itself. Then every phone showing the page would
# ask it, at every song, and each would tell a third party what is playing
# and from which address; a wall display with no route to the internet
# would show nothing; and the page would depend on what LRCLIB allows a
# browser on another origin to read. Asked from here, a song is looked up
# once for the house and for good, and no browser talks to anyone but the
# player.
#
# ============================================================================
# WHAT LEAVES THE HOUSE
# ============================================================================
#
# One request a song the first time it is played: its title, artist, album
# and length, to api (https://lrclib.net/api by default). A song LRCLIB
# does not have is asked about again after a week. Streams are never asked
# about. Nothing is sent while this is off, which it is unless enabled.
#
# ============================================================================
# STATE
# ============================================================================
#
# /var/lib/nixtune/lyrics, owned by a fixed user so that nginx can read it
# (a DynamicUser's directory is under /var/lib/private, which it cannot).
# It is not added to persistPaths: art.nix already lists /var/lib/nixtune
# on a host with covers, and on a host without, a cache that a root wipe
# empties is fetched again song by song as each is played.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.nixtune;
  ly = cfg.lyrics;
  deck = pkgs.callPackage ../../packages/nixtune-deck { };
  cache = "/var/lib/nixtune/lyrics";
  enabled = ly.enable && cfg.ui.enable;
in
{
  options.services.nixtune.lyrics = {
    enable = lib.mkEnableOption "lyrics for what is playing, looked up at LRCLIB by the player and shown by the page";

    api = lib.mkOption {
      type = lib.types.str;
      default = "https://lrclib.net/api";
      description = ''
        Where lyrics are asked for. Another address is for an LRCLIB
        server of your own.
      '';
    };

    path = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      readOnly = true;
      internal = true;
      default = if enabled then "/lyrics" else null;
      description = ''
        Where the page reads the lyrics the player keeps, or null when it
        keeps none. Read by ui.nix for capabilities.json.
      '';
    };
  };

  config = lib.mkIf enabled {
    assertions = [
      {
        assertion = cfg.deck.active;
        message = "services.nixtune.lyrics needs nixtune-deck, which runs on a host with a sound output.";
      }
    ];

    users.users.nixtune-lyrics = {
      isSystemUser = true;
      group = "nixtune-lyrics";
      description = "nixtune lyrics cache";
    };
    users.groups.nixtune-lyrics = { };

    systemd.services.nixtune-lyrics = {
      description = "nixtune: lyrics for what is playing";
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
          "lyrics"
          "--conductor"
          "127.0.0.1:${toString cfg.mpd.port}"
          "--cache"
          cache
          "--api"
          ly.api
          "--curl"
          (lib.getExe pkgs.curl)
        ];
        Restart = "always";
        RestartSec = 10;
        User = "nixtune-lyrics";
        Group = "nixtune-lyrics";
        StateDirectory = "nixtune/lyrics";
        StateDirectoryMode = "0755";
        UMask = "0022";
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

    # A file that is not there yet is a 404 the page asks about again, so
    # nothing here may be kept by a browser.
    services.nginx.virtualHosts.nixtune.locations."~ ^/lyrics/(.+\\.json)$" = {
      extraConfig = ''
        alias ${cache}/$1;
        default_type application/json;
        add_header Cache-Control "no-store";
        access_log off;
      '';
    };
  };
}
