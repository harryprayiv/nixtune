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
# THE ROOMS' SAVED PLAYLISTS
# ============================================================================
#
# The index is an MPD, so it has a playlist directory of its own
# (playlists under its state directory) and a sticker database. A room
# with services.nixtune.playlists.onIndex, which is every room that names
# an index unless it says otherwise, keeps its saved playlists here and
# not on itself: its deck sends this machine every command about a saved
# playlist. That is what makes a playlist the same in every room. The
# deck also keeps, as a sticker on each playlist, where it was last left,
# so it can be taken up there from any room; the page keeps each
# playlist's colour and rule the same way.
#
# Both are in the state directory with the database, so whatever keeps
# that across a reboot keeps them.
#
# ============================================================================
# WHO MAY DO WHAT
# ============================================================================
#
# MPD has four permissions and this module gives clients on the network
# three of them or fewer:
#
#   read      always. Browse, search, list the saved playlists.
#   control   with roomsMayScan or playlists.enable, both on by default.
#             Ask for the library to be walked again, which a room needs
#             for anything it writes into the library itself (the YouTube
#             helper's download cannot be queued until the index has seen
#             it); and save, change, rename and remove a saved playlist.
#             MPD has no permission for either alone. "control" also lets
#             a client press play and stop on a daemon with an empty
#             queue and no sound output.
#   admin     with playlists.stickers, on by default. MPD gives its
#             sticker command to nobody with less, and a playlist's
#             colour, its rule and where it was left are stickers. It is
#             the whole of MPD's last permission, so a machine on the
#             network can also stop this daemon (systemd starts it
#             again), turn its one null output off and on, and mount
#             storage into its database, which would put files in the
#             index that no room can open. Every room's own MPD already
#             grants all of that to the same network when its port is
#             open. With playlists.stickers off nothing on the network
#             has it: the playlists are still shared, every page works
#             out a playlist's colour from its name, a smart playlist's
#             rule is not kept, and a playlist always starts from the top.
#   add       never. Nothing can be queued over the network.
#
# The socket on this machine, /run/nixtune-index/socket, has all four,
# which is how the daily rescan asks.
#
# With roomsMayScan and playlists.enable both off the port is read and
# nothing else: what a room writes into the library turns up at the next
# rescan here, and the playlists kept here can be listed and loaded by
# the rooms and changed by none.
#
# ============================================================================
# HOW FAR IT HAS GOT
# ============================================================================
#
# Once a minute (status.every) a small unit asks the index, over its own
# socket, what it holds and whether it is walking, and writes the answers
# to status.file in Prometheus's text format: the series nixtune_index_*.
# Add status.directory to the node exporter's textfile directories
# (--collector.textfile.directory) and they are in Prometheus.
#
#   nixtune_index_up                            1 if the index answered
#   nixtune_index_written_timestamp_seconds     when the file was written
#   nixtune_index_walking                       1 while it walks the library
#   nixtune_index_tracks                        tracks the database lists now
#   nixtune_index_stats{what="songs"}           MPD's own counts, also for
#                                               "albums" and "artists"
#   nixtune_index_db_update_timestamp_seconds   when the database last changed
#   nixtune_index_db_playtime_seconds           the length of all of it
#   nixtune_index_uptime_seconds                how long the index has run
#
# Two counts of tracks, because MPD works its `stats` out when a walk ends
# and holds them until the next one does. nixtune_index_tracks is counted
# from `listall`, which answers from the database as it is, so it is the one
# that moves during a walk. Measured with MPD 0.23.14 on a walk from 2,000
# tracks to 42,000: tracks read 2,039, 6,891, 13,671, 22,663, 33,483 and
# 42,000 at looks 1.5 s apart, and stats said 2,000 until the walk ended.
#
# When the index does not answer, the file has up 0 and when it was
# written, and nothing else: a count from before it stopped is not shown as
# the count now. The unit only reads. It asks for no walk and changes
# nothing in the database.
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
    default_permissions "${lib.concatStringsSep "," networkMay}"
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

  # What a client on the network may do. "Who may do what", above.
  networkMay = [
    "read"
  ]
  ++ lib.optional (cfg.roomsMayScan || cfg.playlists.enable) "control"
  ++ lib.optional (cfg.playlists.enable && cfg.playlists.stickers) "admin";

  # Asks the index what it holds and writes it down for Prometheus. See
  # "How far it has got" above for the series.
  #
  # One connection, and each reply is read to its closing "OK" before the
  # next question is sent. Not `printf 'listall\nclose\n' | nc`: MPD drops
  # whatever of a reply it has not yet sent when it reads `close`, and a
  # long listing came back cut short that way (455 of 2,000 tracks, every
  # time, with MPD 0.23.14).
  writeStatus = pkgs.writeShellApplication {
    name = "nixtune-index-status";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.netcat-openbsd
    ];
    text = ''
      socket="$1"
      out="$2"
      tmp="$out.tmp"

      up=0
      walking=0
      tracks=0
      declare -A said=()

      # One reply: lines up to "OK". A refusal is one line that starts "ACK".
      # "key: value" lines are kept in said; "file: " lines are counted.
      files=0
      reply() {
        local line
        files=0
        while IFS= read -r -t 120 -u "$from" line; do
          case "$line" in
            OK) return 0 ;;
            ACK*) return 1 ;;
            "file: "*) files=$((files + 1)) ;;
            *": "*) said["''${line%%: *}"]="''${line#*: }" ;;
          esac
        done
        return 1
      }

      if [ -S "$socket" ]; then
        coproc MPD { exec nc -U "$socket" 2>/dev/null; }
        from="''${MPD[0]}"
        to="''${MPD[1]}"
        pid="$MPD_PID"

        hello=""
        if IFS= read -r -t 20 -u "$from" hello && [[ "$hello" == "OK MPD "* ]]; then
          if printf 'stats\n' 1>&"$to" && reply && printf 'status\n' 1>&"$to" && reply; then
            up=1
            if [ -n "''${said[updating_db]:-}" ]; then
              walking=1
            fi
            if printf 'listall\n' 1>&"$to" && reply; then
              tracks="$files"
            else
              up=0
            fi
          fi
        fi

        printf 'close\n' 1>&"$to" 2>/dev/null || true
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
      fi

      {
        echo '# HELP nixtune_index_up Whether the index answered every question at the last look.'
        echo '# TYPE nixtune_index_up gauge'
        echo "nixtune_index_up $up"
        echo '# HELP nixtune_index_written_timestamp_seconds When this file was written.'
        echo '# TYPE nixtune_index_written_timestamp_seconds gauge'
        echo "nixtune_index_written_timestamp_seconds $(date +%s)"
        if [ "$up" -eq 1 ]; then
          echo '# HELP nixtune_index_walking Whether the index is walking the library.'
          echo '# TYPE nixtune_index_walking gauge'
          echo "nixtune_index_walking $walking"
          echo '# HELP nixtune_index_tracks Tracks the database lists now. It rises during a walk.'
          echo '# TYPE nixtune_index_tracks gauge'
          echo "nixtune_index_tracks $tracks"
          echo '# HELP nixtune_index_stats What MPD counts for the database. It works these out when a walk ends.'
          echo '# TYPE nixtune_index_stats gauge'
          echo "nixtune_index_stats{what=\"songs\"} ''${said[songs]:-0}"
          echo "nixtune_index_stats{what=\"albums\"} ''${said[albums]:-0}"
          echo "nixtune_index_stats{what=\"artists\"} ''${said[artists]:-0}"
          echo '# HELP nixtune_index_db_update_timestamp_seconds When the database last changed.'
          echo '# TYPE nixtune_index_db_update_timestamp_seconds gauge'
          echo "nixtune_index_db_update_timestamp_seconds ''${said[db_update]:-0}"
          echo '# HELP nixtune_index_db_playtime_seconds The length of everything in the database.'
          echo '# TYPE nixtune_index_db_playtime_seconds gauge'
          echo "nixtune_index_db_playtime_seconds ''${said[db_playtime]:-0}"
          echo '# HELP nixtune_index_uptime_seconds How long the index has been running.'
          echo '# TYPE nixtune_index_uptime_seconds gauge'
          echo "nixtune_index_uptime_seconds ''${said[uptime]:-0}"
        fi
      } > "$tmp"

      chmod 0644 "$tmp"
      mv "$tmp" "$out"
    '';
  };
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
        "Who may do what", says what else that covers. playlists.enable
        gives the same permission, so turning this off alone does not
        take it away.
      '';
    };

    playlists = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Whether a room may save, change, rename and remove the saved
          playlists kept here (services.nixtune.playlists.onIndex on the
          rooms). It is MPD's "control" permission for clients on the
          network, the same one roomsMayScan gives. Off, with
          roomsMayScan off too, the rooms can list and load the playlists
          here and change none.
        '';
      };
      stickers = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Whether a room may keep stickers on the playlists here: each
          playlist's colour and rule, which the page keeps, and where it
          was last left, which the deck keeps so a playlist is taken up
          there from any room (services.nixtune.playlists.resume).

          MPD gives its sticker command only to a client with its "admin"
          permission, so this gives "admin" to every client on the
          network. nix/index/default.nix, "Who may do what", says what
          else that lets such a client do to this daemon. Off, the
          playlists are still shared and always start from the top.
          Needs playlists.enable.
        '';
      };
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

    status = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Keep a file of what the index holds in Prometheus's text format:
          whether it answers, whether it is walking, how many tracks the
          database lists, MPD's own counts, and when the database last
          changed. Add status.directory to the node exporter's textfile
          directories (--collector.textfile.directory) and the series
          nixtune_index_* are in Prometheus. nix/index/default.nix, "How
          far it has got", lists them.
        '';
      };

      directory = lib.mkOption {
        type = lib.types.str;
        default = "/run/nixtune-index-status";
        readOnly = true;
        description = "Where the file of counts is. The status unit's runtime directory, kept between its runs.";
      };

      file = lib.mkOption {
        type = lib.types.str;
        default = "/run/nixtune-index-status/index.prom";
        readOnly = true;
        description = "The file of counts.";
      };

      every = lib.mkOption {
        type = lib.types.str;
        default = "1min";
        description = ''
          How often the index is asked, as a systemd time span. Each look
          lists every track once over the index's own socket, which took a
          tenth of a second for 2,000 tracks and a second and a half for
          42,000.
        '';
      };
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

    # Reads only, as the index's own account, which is the one that may
    # open the socket. Ordered after the index and not bound to it: with the
    # index stopped this still runs and writes that it did not answer.
    systemd.services.nixtune-index-status = lib.mkIf cfg.status.enable {
      description = "nixtune: write down what the library's index holds";
      after = [ "nixtune-index.service" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${lib.getExe writeStatus} ${socket} ${cfg.status.file}";
        User = cfg.user;
        Group = cfg.group;
        RuntimeDirectory = "nixtune-index-status";
        RuntimeDirectoryMode = "0755";
        RuntimeDirectoryPreserve = true;
        Nice = 10;
      };
    };

    systemd.timers.nixtune-index-status = lib.mkIf cfg.status.enable {
      description = "nixtune: look at the library's index";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "1min";
        OnUnitActiveSec = cfg.status.every;
        AccuracySec = "5s";
        Unit = "nixtune-index-status.service";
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
