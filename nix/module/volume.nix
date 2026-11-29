# The level, and every change of what is audible: nixtune-deck.
#
# ============================================================================
# WHY THERE IS A PROCESS HERE AT ALL
# ============================================================================
#
# MPD cannot write the hardware volume on the DAC2 HD. It sets the level
# through snd_mixer_selem_set_playback_dB_all whenever the control's range
# is wider than 24 dB, and on this card every such write lands on raw 0,
# the TLV mute, and stays there (measured 2026-10-30; nixtune.allium
# decision 14). amixer writes the same card correctly. MPD still READS the
# control correctly and reports every change through its "mixer" idle
# event.
#
# MPD also has no fade for a skip, a pause, a seek or a replaced queue:
# each one is a cut, mid-waveform, and the next sound starts at full level.
#
# ============================================================================
# ONE AUTHORITY, ON THE PLAYER (nixtune-deck.allium)
# ============================================================================
#
# nixtune-deck is the only thing that moves the level and the only thing
# that sends MPD a command that changes what is audible. A page says what
# it wants on a websocket at /volume and the deck decides when it happens:
#
#   level N            the level wanted; the deck moves the card there in
#                      its own decibel steps, like a weight on a spring
#   cut K + K lines    MPD commands that change what is audible; the deck
#                      fades the level down, runs them on its own MPD
#                      connection, waits until MPD is seen playing the new
#                      sound, and fades back up
#   hold / release     a scrub: stay down until it is over
#   kissaten, fade,    Kissaten mode and its fade, held by the deck, the
#   curve              same for every page, kept across restarts
#
# This replaces the shell helper and the page's own dip and rise (the
# `soft` machinery). That design had two state machines with their own
# timers, one in the browser and one in the shell, controlling one level,
# and it let the level come back before MPD had carried the skip out:
# the fade out, a moment of the old track at level, then the new one.
#
# The deck runs on the player, so a phone that locks, a tab that closes or
# a wifi that roams half way through a change cannot leave the room silent
# or half way: every wait in the deck has an end (nixtune-deck.allium,
# config).
#
# The card is written through one long-running `amixer -s` (one process
# for the life of the deck, not one per step). A host with no control of
# its own (HDMI) gets MPD's software mixer through setvol instead.
#
# ============================================================================
# WHO CAN USE IT
# ============================================================================
#
# Anyone who can reach the page. That is the same reach the MPD websocket
# already has, where a guest can queue and skip tracks, so this adds no
# access that was not there. It is not a credential boundary and it is not
# meant to be one. A cut may only carry the commands listed in the deck's
# src/proto.rs, so a page cannot disturb the deck's own MPD connection.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.nixtune;
  out = cfg.output;

  # Whenever sound leaves the machine. The null output has nothing to ease.
  enabled = cfg.enable && cfg.ui.enable && out.kind == "alsa";
  hardware = out.mixer != null;

  deck = pkgs.callPackage ../../packages/nixtune-deck { };

  stateDir = "/var/lib/nixtune-deck";

  deckPort = 8601;
  bridgePort = 8602;

  # The crossfade at the natural end of a track outside Kissaten mode. The
  # deck sets MPD's crossfade to it whenever MPD reports anything else, and
  # to Kissaten mode's fade while that mode is on; nixtune-mpd-defaults sets
  # the same number at each MPD start.
  crossfadeOff = if cfg.seamless.enable then cfg.seamless.crossfade else null;

  deckArgs = [
    "--listen"
    "127.0.0.1:${toString deckPort}"
    "--mpd"
    "127.0.0.1:${toString cfg.mpd.port}"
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
  ++ (
    if hardware then
      [
        "--amixer"
        "${pkgs.alsa-utils}/bin/amixer"
        "--card"
        out.card
        "--control"
        out.mixer
      ]
    else
      [ "--software" ]
  );
in
{
  options.services.nixtune.volume.path = lib.mkOption {
    type = lib.types.nullOr lib.types.str;
    readOnly = true;
    internal = true;
    default = if enabled then "/volume" else null;
    description = ''
      Where the page reaches nixtune-deck, or null on a host with no sound
      output. Read by ui.nix for capabilities.json.
    '';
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

      systemd.services.nixtune-deck = {
        description = "nixtune: the level and every change of what is audible";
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
          # The control device is owned by the audio group, and a system
          # service has no seat for logind to grant an ACL to.
          SupplementaryGroups = [ "audio" ];
          DeviceAllow = [ "char-alsa rw" ];
          # The level is stepped every 10 ms while it moves. A library scan
          # or an art extraction on the same four cores should not make it
          # stutter.
          Nice = -5;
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
          ];
        };
      };

      # One browser websocket to one TCP connection to the deck.
      systemd.services.nixtune-volume-ws = {
        description = "nixtune: websocket to nixtune-deck";
        wantedBy = [ "multi-user.target" ];
        after = [ "nixtune-deck.service" ];
        wants = [ "nixtune-deck.service" ];
        serviceConfig = {
          ExecStart = "${lib.getExe pkgs.websocat} -t -E ws-l:127.0.0.1:${toString bridgePort} tcp:127.0.0.1:${toString deckPort}";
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