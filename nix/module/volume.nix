# Writing the hardware volume, because MPD cannot write this one.
#
# ============================================================================
# WHY THIS EXISTS
# ============================================================================
#
# MPD's ALSA mixer reads the control correctly and reports every change
# through its "mixer" idle event, which is how the page learns the level.
# Its WRITES are the problem. MPD sets volume through
# snd_mixer_selem_set_playback_dB_all (src/mixer/plugins/VolumeMapping.cxx),
# and it takes that path whenever the control's dB range is wider than 24 dB,
# which the HiFiBerry DAC2 HD's is: 0 to 240 in 0.5 dB steps, 120 dB, with
# raw 0 reported as the TLV mute sentinel. On this card every setvol through
# that path lands on raw 0, which is a hard mute, and once muted it stays
# muted. Measured on 2026-10-30: five consecutive setvol commands at 30, 60,
# 90, 40 and 75 all left the control at 0 and MPD reporting 0%.
#
# The same card takes writes without complaint from amixer, both the raw
# form and the mapped form, and they hold. So the DAC and the driver are
# fine and MPD's write path is not usable here.
#
# The helper is used for every card with a hardware control, not only the
# DAC2 HD: the Pi's headphone jack and most USB DACs also have controls
# wider than 24 dB, so MPD takes the same write path on them, and amixer's
# mapped write is correct on every card. That is untested on hardware for
# anything but the DAC2 HD.
#
# This is the split moOde uses, without moOde's database or PHP: MPD keeps
# the mixer for reading, and writes go through a helper that uses amixer.
# The page sends one line per change to a
# websocket, nginx hands it to websocat, websocat opens a TCP connection,
# and systemd socket activation runs the script below for that connection.
#
# The scale is the one MPD reports, so the number the page sends and the
# number MPD sends back mean the same thing: amixer -M and MPD both use
# ALSA's normalized mapping, where the percentage is 10^(dB/60). 100 is
# 0 dB, 70 is -9.5 dB, 50 is -18 dB, 25 is -36 dB, and 0 is mute.
#
# ============================================================================
# NO CHANGE OF LEVEL IS SUDDEN (set, dip, hush, rise)
# ============================================================================
#
# The page sends four requests, one line each:
#
#   set N  the level wanted, 0 to 100 on MPD's scale
#   dip    go quiet, because what is playing is about to change. Answered
#          with "ok dip" once the level is down, and the page sends its
#          command to MPD then.
#   hush   be quiet at once, for when nothing is playing and something is
#          about to
#   rise   come back to the level wanted
#
# None of them moves the level. Each writes down what is wanted, and one
# process, nixtune-volume-follow, moves the card toward it: in the card's
# own decibel steps, with the motion of a damped weight, so that however
# fast the requests arrive the level trails them and settles. That file,
# volume-helper.sh, says how and why; the short version is that equal
# steps of the 0 to 100 scale are not equal to the ear, and the level is
# never walked through them.
#
# The follower runs on the player and not in the browser, because a
# phone that locks, a tab that closes or a wifi that roams in the middle
# of a change must not leave the room silent or the level half way. A
# connection that dips and then says nothing for watchSeconds gets its
# rise anyway, and so does one that closes while dipped.
#
# The follower is started by a path unit when there is somewhere to go
# (the file `moving` exists) and stops itself two seconds after arriving.
#
# On an output with no control of its own (HDMI) the same requests are
# carried out through MPD's software mixer, with mpc, in whole steps of
# the 0 to 100 scale.
#
# ============================================================================
# WHO CAN USE IT
# ============================================================================
#
# Anyone who can reach the page. That is the same reach the MPD websocket
# already has, where a guest can queue and skip tracks, so this adds no
# access that was not there. It is not a credential boundary and it is not
# meant to be one.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.nixtune;
  out = cfg.output;

  # Whenever sound leaves the machine. With a control on the card the level
  # is written with amixer; without one (HDMI) through MPD's software
  # mixer. The null output has nothing to ease.
  enabled = cfg.enable && cfg.ui.enable && out.kind == "alsa";
  hardware = out.mixer != null;

  runtimeName = "nixtune-volume";
  runtimeDir = "/run/${runtimeName}";

  # How long a connection may stay dipped and silent before the helper
  # brings the level back on its own.
  watchSeconds = 4;

  socketPort = 8601;
  bridgePort = 8602;

  helper = pkgs.writeShellApplication {
    name = "nixtune-volume";
    runtimeInputs = [
      pkgs.alsa-utils
      pkgs.gawk
      pkgs.coreutils
      pkgs.util-linux
      pkgs.mpc
    ];
    # Functions reached only through `locked NAME` and the exit trap are
    # reported as never invoked.
    excludeShellChecks = [
      "SC2317"
      "SC2329"
    ];
    text = ''
      card_id=${lib.escapeShellArg (if hardware then out.card else "")}
      control=${lib.escapeShellArg (if hardware then out.mixer else "")}
      hardware=${if hardware then "1" else "0"}
      mpd_port=${toString cfg.mpd.port}
      out_ms=${toString cfg.transitions.fadeOutMs}
      in_ms=${toString cfg.transitions.fadeInMs}
      watch=${toString watchSeconds}
      state_dir=${lib.escapeShellArg runtimeDir}

      ${builtins.readFile ./volume-helper.sh}
    '';
  };
in
{
  options.services.nixtune.volume.path = lib.mkOption {
    type = lib.types.nullOr lib.types.str;
    readOnly = true;
    internal = true;
    default = if enabled then "/volume" else null;
    description = ''
      Where the page sends volume changes and asks for the eases around a
      transition, or null on a host with no sound output. Read by ui.nix
      for capabilities.json.
    '';
  };

  config = lib.mkIf enabled {
    users.users.nixtune-volume = {
      isSystemUser = true;
      group = "nixtune-volume";
    };
    users.groups.nixtune-volume = { };

    systemd.sockets.nixtune-volume = {
      description = "nixtune: volume helper socket";
      wantedBy = [ "sockets.target" ];
      socketConfig = {
        ListenStream = "127.0.0.1:${toString socketPort}";
        Accept = "yes";
      };
    };

    # The one process that moves the level. Started when a request has
    # written down somewhere to go, and gone two seconds after arriving.
    systemd.paths.nixtune-volume-follow = {
      description = "nixtune: the level has somewhere to go";
      wantedBy = [ "paths.target" ];
      pathConfig = {
        PathExists = "${runtimeDir}/moving";
        Unit = "nixtune-volume-follow.service";
      };
    };

    systemd.services.nixtune-volume-follow = {
      description = "nixtune: move the level to where it was asked to be";
      serviceConfig = {
        ExecStart = "${lib.getExe helper} follow";
        User = "nixtune-volume";
        Group = "nixtune-volume";
        RuntimeDirectory = runtimeName;
        RuntimeDirectoryPreserve = "yes";
        SupplementaryGroups = [ "audio" ];
        DeviceAllow = [ "char-alsa rw" ];
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
        ];
      };
    };

    systemd.services."nixtune-volume@" = {
      description = "nixtune: take requests for the level";
      serviceConfig = {
        ExecStart = lib.getExe helper;
        StandardInput = "socket";
        StandardOutput = "socket";
        StandardError = "journal";
        # A fixed user, not a dynamic one: every connection is its own
        # instance of this unit, and they share the files under /run that
        # say what level to come back to. Dynamic users would each get a
        # different id and could not read one another's.
        User = "nixtune-volume";
        Group = "nixtune-volume";
        RuntimeDirectory = runtimeName;
        RuntimeDirectoryPreserve = "yes";
        # The control device is owned by the audio group, and over a
        # network login there is no seat for logind to grant an ACL to.
        SupplementaryGroups = [ "audio" ];
        DeviceAllow = [ "char-alsa rw" ];
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        PrivateNetwork = false;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
        ];
      };
    };

    # One browser websocket to one TCP connection, which socket activation
    # turns into one run of the helper.
    systemd.services.nixtune-volume-ws = {
      description = "nixtune: websocket to the volume helper";
      wantedBy = [ "multi-user.target" ];
      after = [ "nixtune-volume.socket" ];
      wants = [ "nixtune-volume.socket" ];
      serviceConfig = {
        ExecStart = "${lib.getExe pkgs.websocat} -t -E ws-l:127.0.0.1:${toString bridgePort} tcp:127.0.0.1:${toString socketPort}";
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
  };
}