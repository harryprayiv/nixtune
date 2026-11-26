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
# the mixer for reading, and writes go through a helper that performs the
# same mapped write amixer does. The page sends one line per change to a
# websocket, nginx hands it to websocat, websocat opens a TCP connection,
# and systemd socket activation runs the script below for that connection.
#
# The scale is the one MPD reports, so the number the page sends and the
# number MPD sends back mean the same thing: amixer -M and MPD both use
# ALSA's normalized mapping, where the percentage is 10^(dB/60). 100 is
# 0 dB, 70 is -9.5 dB, 50 is -18 dB, 25 is -36 dB, and 0 is mute.
#
# ============================================================================
# NOTHING STARTS OR STOPS AT FULL LEVEL (dip, hush, rise)
# ============================================================================
#
# A track cut off mid-waveform is a click, and a track that begins at full
# level in a quiet room is a jolt. MPD does both whenever a person skips,
# pauses, seeks or replaces the queue: it has no fade of its own for any of
# them. So the page does not send those commands bare. It asks this helper
# to ease the level to nothing, sends the command while nothing is audible,
# and asks for the level back once MPD is playing again:
#
#   dip    ease from the present level to zero over transitions.fadeOutMs
#   hush   go to zero at once, for when nothing is playing and something
#          is about to
#   rise   ease back to the level that was set before the dip, over
#          transitions.fadeInMs
#
# The eases follow x*x*(3-2x): slow to leave, slow to arrive, with no step
# at either end. They are run on the player and not in the browser, because
# a phone that locks, a tab that closes or a wifi that roams in the middle
# of one must not leave the room silent. Three things make sure of that:
#
#   - The level to come back to is written to a file under /run before the
#     level moves, so it is known to every connection and survives this
#     script being killed.
#   - A connection that dips and then says nothing for watchSeconds gets
#     its rise anyway.
#   - A connection that closes while dipped gets its rise on the way out.
#
# A new request overtakes one in progress. Every ease checks a generation
# counter at each step and stops when it has moved on, and the next ease
# starts from wherever the level actually is. Three skips in a second are
# one dip and one rise, not three of each.
#
# While dipped, `set N` changes the level that rise will return to and
# leaves the card alone, so moving the slider during a transition does what
# was meant.
#
# On an output with no control of its own (HDMI) the same requests are
# carried out through MPD's software mixer, with mpc. The steps are then
# MPD's, a hundred of them from silence to full, which is coarser than a
# DAC's attenuator and still far from a cut.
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
    text = ''
      card_id=${lib.escapeShellArg (if hardware then out.card else "")}
      control=${lib.escapeShellArg (if hardware then out.mixer else "")}
      hardware=${if hardware then "1" else "0"}
      mpd_port=${toString cfg.mpd.port}
      out_ms=${toString cfg.transitions.fadeOutMs}
      in_ms=${toString cfg.transitions.fadeInMs}
      watch=${toString watchSeconds}

      cd ${lib.escapeShellArg runtimeDir}

      card=""
      if [ "$hardware" = 1 ]; then
        # amixer wants the card's index. Resolving it from /proc/asound/cards
        # rather than passing the id to -c, which only resolves through
        # alsa-lib's config and reports a missing control device as an
        # invalid card number.
        card=$(awk -v id="$card_id" '$0 ~ "\\[" id "[ ]*\\]" { print $1; exit }' /proc/asound/cards)
        if [ -z "$card" ]; then
          echo "err no card called $card_id"
          exit 1
        fi
      fi

      # The level, 0 to 100 on MPD's scale, read and written through
      # whichever of the two this host has.
      level_get() {
        if [ "$hardware" = 1 ]; then
          amixer -M -c "$card" sget "$control" 2>/dev/null | awk -F'[][%]' '/%/ { print $2; exit }'
        else
          mpc --host 127.0.0.1 --port "$mpd_port" volume 2>/dev/null | awk -F'[:% ]+' '/^volume/ && $2 ~ /^[0-9]+$/ { print $2; exit }'
        fi
      }

      level_set() {
        if [ "$hardware" = 1 ]; then
          amixer -M -c "$card" sset "$control" "$1%" >/dev/null 2>&1
        else
          mpc --host 127.0.0.1 --port "$mpd_port" volume "$1" >/dev/null 2>&1
        fi
      }

      # Run one of the functions below with the lock held. Each call opens
      # the lock file afresh: a lock taken on a descriptor a background
      # ease inherited would be held by both and would exclude neither.
      locked() {
        (
          flock 9
          "$@"
        ) 9>>lock
      }

      # Move the generation on and print the new one. Every ease in
      # progress, on any connection, stops at its next step.
      next_gen() {
        local g=0
        if [ -r gen ]; then
          read -r g < gen || g=0
        fi
        g=$((g + 1))
        printf '%s\n' "$g" > gen
        printf '%s\n' "$g"
      }

      # Record the level to come back to, unless a dip is already under
      # way and has recorded it. Prints the generation, or "unknown" when
      # the level cannot be read, in which case nothing is moved.
      begin_dip() {
        local now
        if [ ! -s held ]; then
          now=$(level_get)
          case "$now" in
            "" | *[!0-9]*)
              echo unknown
              return 0
              ;;
          esac
          printf '%s\n' "$now" > held
        fi
        next_gen
      }

      begin_rise() {
        if [ -s held ]; then
          next_gen
        else
          echo none
        fi
      }

      # A plain level. While dipped it becomes the level rise returns to.
      plain_set() {
        if [ -s held ]; then
          printf '%s\n' "$1" > held
        else
          next_gen >/dev/null
          level_set "$1"
        fi
      }

      # The rise ran to its end. If nothing has overtaken it, land exactly
      # on the level held, which a `set` may have changed on the way up,
      # and stop holding.
      end_rise() {
        local g=0 to
        read -r g < gen || g=0
        if [ "$g" = "$1" ] && [ -s held ]; then
          read -r to < held
          level_set "$to"
          rm -f held
        fi
      }

      # Ease the level from $1 to $2 over $3 milliseconds, as generation
      # $4. Fails, having stopped where it was, once the generation has
      # moved on. Twenty milliseconds a step; a step that would write the
      # level already there writes nothing.
      ease() {
        local from=$1 to=$2 ms=$3 mine=$4
        local n=$((ms / 20)) i=1 t s v last=$from g
        if [ "$n" -lt 1 ]; then
          n=1
        fi
        while [ "$i" -le "$n" ]; do
          read -r g < gen || g=""
          if [ "$g" != "$mine" ]; then
            return 1
          fi
          t=$((i * 1000 / n))
          s=$((t * t * (3000 - 2 * t) / 1000000))
          v=$((from + (to - from) * s / 1000))
          if [ "$v" != "$last" ]; then
            level_set "$v" || true
            last=$v
          fi
          sleep 0.02
          i=$((i + 1))
        done
        return 0
      }

      dip() {
        local g now
        g=$(locked begin_dip)
        if [ "$g" = unknown ]; then
          echo "err level unknown"
          return 0
        fi
        now=$(level_get)
        if [ "$1" = hush ]; then
          level_set 0 || true
        else
          ease "''${now:-0}" 0 "$out_ms" "$g" || true
        fi
        echo "ok dip"
      }

      rise() {
        local g now to
        g=$(locked begin_rise)
        if [ "$g" = none ]; then
          echo "ok rise"
          return 0
        fi
        read -r to < held || to=0
        now=$(level_get)
        if ease "''${now:-0}" "$to" "$in_ms" "$g"; then
          locked end_rise "$g"
        fi
        echo "ok rise"
      }

      # Whether this connection has dipped and not yet asked for the rise.
      # It is what the watch below and the way out act on.
      mine=0

      leave() {
        if [ "$mine" = 1 ]; then
          mine=0
          rise >/dev/null 2>&1 || true
        fi
      }
      trap leave EXIT

      # One line per request. A line that is not understood is answered
      # and ignored, so a stray message cannot move the volume. Eases run
      # in the background so the next request is read while one is under
      # way, and can overtake it.
      while true; do
        verb=""
        value=""
        rest=""
        if [ "$mine" = 1 ]; then
          status=0
          read -r -t "$watch" verb value rest || status=$?
          if [ "$status" -gt 128 ]; then
            # Dipped, and nothing since. Bring the level back.
            mine=0
            rise >/dev/null &
            continue
          elif [ "$status" -ne 0 ]; then
            break
          fi
        else
          read -r verb value rest || break
        fi
        if [ -n "$rest" ]; then
          echo "err expected: set N, dip, hush or rise"
          continue
        fi
        case "$verb" in
          dip | hush)
            if [ -n "$value" ]; then
              echo "err $verb takes nothing"
              continue
            fi
            mine=1
            dip "$verb" &
            ;;
          rise)
            if [ -n "$value" ]; then
              echo "err rise takes nothing"
              continue
            fi
            mine=0
            rise &
            ;;
          set)
            case "$value" in
              "" | *[!0-9]*)
                echo "err not a number: $value"
                continue
                ;;
            esac
            if [ "$value" -gt 100 ]; then
              echo "err out of range: $value"
              continue
            fi
            if locked plain_set "$value"; then
              echo "ok $value"
            else
              echo "err could not set the level"
            fi
            ;;
          *)
            echo "err expected: set N, dip, hush or rise"
            ;;
        esac
      done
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

    systemd.services."nixtune-volume@" = {
      description = "nixtune: set the level and ease it around transitions";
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