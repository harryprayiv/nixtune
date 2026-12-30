# The library's index, kept on one machine for every room.
#
# ============================================================================
# WHY THIS EXISTS
# ============================================================================
#
# MPD plays only what is in its database, and it builds that database by
# walking the whole library and reading every file's tags. On a player that
# is a Raspberry Pi reading a NAS over wifi, the first walk takes days, it
# competes with the audio for the same radio, and MPD keeps none of it
# until the walk is over, so a reboot part way through starts it again.
#
# So the walk is done once, by a machine that is good at it: on a cable,
# near the NAS, always on. That machine runs this module: an MPD that plays
# nothing and only keeps the database. Each room's MPD is told to use it
# (services.nixtune.library.index, MPD's "proxy" database plugin) and then
# never scans anything. A room still opens the audio files itself, from its
# own mount of the library; only the index is shared.
#
# ============================================================================
# WHAT HAS TO MATCH
# ============================================================================
#
# musicDirectory here and the rooms' library export must be the same
# folder of the same library, because the database names files by their
# path under it and a room opens that path under its own mount.
#
# The playlist plugins are the ones the rooms use (nix/module/database.nix),
# so the index holds what a room's own scan would have held.
#
# ============================================================================
# WHO MAY DO WHAT
# ============================================================================
#
# A client on the network can browse and search, and (roomsMayScan, on by
# default) ask for the library to be walked again. A room needs that for
# anything it writes into the library itself: the YouTube helper's
# download cannot be queued until the index has seen it. MPD has no
# permission for a scan alone. The one that carries it is "control", which
# also lets a client press play and stop on a daemon with an empty queue
# and no sound output. Nothing can be queued over the network, and outputs
# and the daemon itself answer only to the socket on this machine,
# /run/nixtune-index/socket, which is also how the daily rescan asks.
#
# With roomsMayScan off the port is read and nothing else, and what a room
# writes into the library turns up at the next rescan here.
#
# ============================================================================
# WHEN THIS MACHINE IS OFF
# ============================================================================
#
# A room keeps playing its queue: the files come from the NAS. Browsing,
# searching and adding fail on the rooms until the index answers again,
# with an error that names this machine. Radio and AirPlay are not touched.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.nixtune-index;
  stateDir = "/var/lib/nixtune-index";
  socket = "/run/nixtune-index/socket";

  # As nix/module/database.nix has them on the rooms.
  playlistPlugins = {
    extm3u = true;
    m3u = true;
    pls = false;
    xspf = false;
    asx = false;
    rss = false;
    flac = false;
    cue = false;
    embcue = false;
  };

  conf = pkgs.writeText "nixtune-index-mpd.conf" ''
    music_directory "${cfg.musicDirectory}"
    db_file "${stateDir}/tag_cache"
    state_file "${stateDir}/state"
    sticker_file "${stateDir}/sticker.sql"
    playlist_directory "${stateDir}/playlists"
    bind_to_address "${cfg.address}"
    bind_to_address "${socket}"
    port "${toString cfg.port}"
    default_permissions "${if cfg.roomsMayScan then "read,control" else "read"}"
    local_permissions "read,add,control,admin"
    auto_update "no"
    zeroconf_enabled "no"
    max_output_buffer_size "${toString cfg.maxOutputBuffer}"
    audio_output {
      type "null"
      name "none"
    }
    ${lib.concatStringsSep "\n" (
      lib.mapAttrsToList (name: enabled: ''
        playlist_plugin {
          name "${name}"
          enabled "${if enabled then "yes" else "no"}"
        }
      '') playlistPlugins
    )}
  '';
  mpc = "${lib.getExe pkgs.mpc} --host ${socket}";
in
{
  options.services.nixtune-index = {
    enable = lib.mkEnableOption "the music library's index for nixtune rooms: an MPD that plays nothing and keeps the database the rooms read";

    musicDirectory = lib.mkOption {
      type = lib.types.str;
      example = "/mnt/music/Music";
      description = ''
        The library on this machine: the same folder the rooms mount as
        their library. Read only is enough.
      '';
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 6602;
      description = "The port the rooms read the index on.";
    };

    address = lib.mkOption {
      type = lib.types.str;
      default = "0.0.0.0";
      description = "The address the index listens on.";
    };

    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Whether the port is opened in the firewall.";
    };

    user = lib.mkOption {
      type = lib.types.str;
      default = "nixtune-index";
      description = ''
        The account the index runs as. It has to be able to read
        musicDirectory. The default account is made here; another one is
        the consumer's to make.
      '';
    };

    group = lib.mkOption {
      type = lib.types.str;
      default = "nixtune-index";
      description = "The group the index runs as.";
    };

    roomsMayScan = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Whether a room may ask the index to walk the library again. On,
        because a room that downloads into the library (YouTube links)
        can play the download only once the index has seen it, and the
        page's rescan button asks the same way. It is MPD's "control"
        permission for clients on the network; nix/index/default.nix,
        "Who may do what", says what else that covers.
      '';
    };

    rescan = lib.mkOption {
      type = lib.types.str;
      default = "daily";
      description = ''
        When the library is walked again for changes, as a systemd calendar
        expression. It is also walked ten minutes after boot. A walk of an
        unchanged library compares times and reads no file.
      '';
    };

    maxOutputBuffer = lib.mkOption {
      type = lib.types.ints.positive;
      default = 32768;
      description = "MPD's largest reply, in KB. As services.nixtune.mpd.maxOutputBuffer on the rooms.";
    };
  };

  config = lib.mkIf cfg.enable {
    users.users = lib.mkIf (cfg.user == "nixtune-index") {
      nixtune-index = {
        isSystemUser = true;
        group = cfg.group;
        description = "nixtune library index";
      };
    };
    users.groups = lib.mkIf (cfg.group == "nixtune-index") { nixtune-index = { }; };

    networking.firewall.allowedTCPPorts = lib.mkIf cfg.openFirewall [ cfg.port ];

    systemd.services.nixtune-index = {
      description = "nixtune: the library's index";
      wantedBy = [ "multi-user.target" ];
      after = [
        "network-online.target"
        "remote-fs.target"
      ];
      wants = [ "network-online.target" ];
      unitConfig.RequiresMountsFor = [ cfg.musicDirectory ];
      serviceConfig = {
        ExecStartPre = "${pkgs.coreutils}/bin/mkdir -p ${stateDir}/playlists";
        # MPD says READY once its sockets are bound. Until then the unit
        # is still starting, so the rescan, ordered after it, does not
        # ask a socket that is not there yet.
        Type = "notify";
        ExecStart = "${lib.getExe pkgs.mpd} --no-daemon ${conf}";
        Restart = "always";
        RestartSec = 5;
        User = cfg.user;
        Group = cfg.group;
        StateDirectory = "nixtune-index";
        RuntimeDirectory = "nixtune-index";
        # The library is often an automount that is taken down again
        # after a while unused, and RequiresMountsFor above then stops
        # this unit with it. An index between walks has no file open in
        # the library, so it stands in it: a mount with a process's
        # working directory inside is in use.
        WorkingDirectory = cfg.musicDirectory;
        # A first walk reads every file's tags. It yields to everything
        # else on the machine.
        Nice = 10;
        IOSchedulingClass = "idle";
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = "read-only";
        PrivateTmp = true;
        PrivateDevices = true;
      };
    };

    systemd.services.nixtune-index-rescan = {
      description = "nixtune: walk the library for changes";
      after = [ "nixtune-index.service" ];
      requires = [ "nixtune-index.service" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${mpc} update";
        User = cfg.user;
        Group = cfg.group;
      };
    };

    systemd.timers.nixtune-index-rescan = {
      description = "nixtune: walk the library for changes after boot and on a schedule";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "10min";
        OnCalendar = cfg.rescan;
        Persistent = true;
        Unit = "nixtune-index-rescan.service";
      };
    };
  };
}
