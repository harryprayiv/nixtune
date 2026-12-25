# The catalog: the music library as a PostgreSQL database, kept by
# nixtune-catalog (packages/nixtune-catalog, .inference/nixtune-catalog.allium).
#
# This is its own module, services.nixtune-catalog, and does not need
# services.nixtune. The catalog runs on whichever machine is given the
# job: the player itself, or another machine that can read the same
# library. A player on an SD card is better served by a catalog kept
# elsewhere, because a database writes constantly and an SD card wears;
# a household with one machine runs both on it and sets cpu.percent low.
#
# ============================================================================
# WHAT IT DOES
# ============================================================================
#
# It walks every root and keeps a row for every
# audio file: where it is, every tag it carries, its format, and an id
# made from its sound alone. Tags and format come from ffprobe; the id is
# the SHA-256 of the audio packets, from ffmpeg, so a retag leaves it
# unchanged and two copies of one rip share it. A root that is missing
# or empty marks nothing as gone, so a NAS that is down does not empty
# the catalog.
#
# ============================================================================
# HOW HARD IT WORKS
# ============================================================================
#
# cpu.percent is its share of the whole machine while anything else is
# using it. The program earns processor time at that rate and spends
# what it and its children are measured to have used, so the share is
# held whatever ffmpeg does. When everything else on the machine has
# used less than cpu.idleBelow percent for cpu.idleFor seconds it goes
# up to cpu.idlePercent, and drops back at the first sign of other
# work. cpu.percent = 0 means it works only when the machine is quiet.
# hours limits it to part of the day.
#
# Under that, the unit runs at the lowest priority the kernel has for
# both processor and disk (SCHED_IDLE, the idle IO class), so whatever
# share it is given it never takes a processor from anything else that
# wants one.
#
# The program looks at the machine when it starts and says in the
# journal what it found: how many processors, how much memory, and what
# each root is mounted from. A root on a network mount is read by at
# most two workers however many processors there are.
#
# ============================================================================
# THE ANALYSIS
# ============================================================================
#
# With analysis.enable, every recording is also analysed for its tempo,
# its key and a description of its timbre, which is what lets a player's
# page find tracks that mix with one another (the api's bpm_from, bpm_to,
# key and like, in packages/nixtune-catalog/src/Nixtune/Catalog/Api.hs).
#
# It is also measured for loudness the way broadcasters do (EBU R 128):
# the loudness of the whole recording, its range, its peak, how long it
# is silent at each end, how loud it comes in and goes out, and its
# loudness at sixty four points from start to finish. ffmpeg does that
# in the pass that decodes the file, so it costs no second reading, and
# about two seconds of one processor for a five minute recording.
#
# Everything the extractor measures is kept, not only what is used
# today, so a new use of the analysis does not mean analysing the
# library again (Sound.hs says what is left out). A recording analysed
# before the analysis measured what it now does is analysed again, after
# every recording that has never been analysed, and is counted as
# "outdated" until then.
#
# The analysis is Essentia's music extractor, nixpkgs' essentia-extractor.
# That package is not built from source: it is the program the
# AcousticBrainz project published in 2015, fetched as it was built then,
# for x86 only. So analysis.enable is refused on any other kind of
# machine, and the catalog never hands that program a music file. ffmpeg
# decodes each file to plain 16 bit sound in analysis.scratch, and the
# extractor reads that.
#
# analysis.scratch is in the service's runtime directory, which is
# memory, so decoding wears no disk. A recording is about ten megabytes a
# minute there for as long as it is being analysed, and one longer than
# analysis.maxMinutes is not analysed at all.
#
# One recording takes a good part of a minute of one processor. A large
# library is weeks of work at a small cpu.percent. The catalog does it
# between passes: after a walk and probe it analyses until the next walk
# is due, so new files are still found and read on time. Each sound is
# analysed once, however many files hold it, and the work is kept as it
# goes, so stopping the service loses at most the few recordings in hand.
#
# ============================================================================
# THE CHECK AGAINST THE TAGS
# ============================================================================
#
# With verify.enable, every file is checked against the MusicBrainz
# recording id in its tags: is this file believably that recording? A
# tagger can give a concert recording the id of the studio take of the
# same song, and every name on the file is then the studio album's.
# packages/nixtune-catalog/src/Nixtune/Catalog/Verdict.hs says how the
# evidence is weighed. There are three witnesses:
#
#   the length   MusicBrainz is asked how long the recording is, and the
#                file should run about that long. Needs verify.contact.
#   the sound    AcoustID is sent the file's fingerprint and asked which
#                recordings that sound is linked to. Needs
#                verify.acoustidKeyFile.
#   the twins    other files tagged as the same recording are compared
#                with this one by fingerprint. Needs nothing.
#
# Each file gets a verdict: verified, plausible, suspect, unchecked or
# untagged. The check renames nothing and writes no tag: it
# only reads the library.
#
#   nixtune-catalog suspects     lists the suspect files, why each is
#                                one, and what AcoustID calls a sound of
#                                that length
#   nixtune-catalog check FILE   checks one file and writes nothing
#
# Run either as the catalog's account, which is the one the database
# admits: sudo -u nixtune-catalog nixtune-catalog suspects
#
# WHAT LEAVES THE MACHINE. To MusicBrainz, the recording ids in the tags.
# To AcoustID, a fingerprint of the first two minutes of each recording
# and its length. No file name, tag or path. MusicBrainz is asked once a
# second and AcoustID three times in two, which is under what each
# allows, so a library of 80,000 recordings is asked about in about a
# day, whatever cpu.percent is.
#
# verify.contact is put in the name the catalog gives MusicBrainz, which
# asks every program to say how its owner can be reached. An address or
# a page of yours.
#
# verify.acoustidKeyFile holds an application key, which is free and is
# registered at https://acoustid.org/new-application. The file is read
# by systemd as root and handed to the service as a credential, so it
# can be a secret only root reads. The key goes to curl on its standard
# input and is never on a command line, in the journal or in the
# database.
#
# verify.acoustidUserKeyFile holds your own AcoustID user key, which is
# on your page at acoustid.org when you are signed in. AcoustID's page
# on its web service (https://acoustid.org/webservice) says a lookup
# without one is refused from 1 January 2027, with error 21,
# user_key_required. It is handled exactly as the application key is.
#
# Fingerprinting is about a second of one processor a recording, and is
# done before the analysis in the time between two walks.
#
# ============================================================================
# PUTTING NEW MUSIC AWAY
# ============================================================================
#
# Everything above only reads the music. With shelving.enable the
# catalog also puts new music into the library, and that is the one
# thing it does that writes to it. It is off unless turned on, and it
# writes in shelving.queue, shelving.renamed and shelving.library and
# nowhere else.
#
# Before each walk:
#
#   1. Every audio file under shelving.queue that has been left alone
#      for shelving.settleSeconds is read for its tags and moved to
#      shelving.renamed as
#        AlbumArtist/Album (Year)/NN [Artist_Album] Title ~uid.ext
#      where uid is the first eight characters of its MusicBrainz
#      recording id. packages/nixtune-catalog/src/Nixtune/Catalog/Name.hs
#      has the whole rule. A file that cannot be named stays in the
#      queue, and the reason is kept.
#
#      WHAT NAMES A FILE. When verify gives the catalog fpcalc, an
#      AcoustID key and a contact (verify.enable, verify.acoustidKeyFile,
#      verify.contact), a file is named from its sound and not from the
#      tags it arrives with. This is the work MusicBrainz Picard did by
#      hand until 2026-12-25. Each file is fingerprinted, AcoustID is
#      asked what recordings that sound is, MusicBrainz is asked what
#      releases those recordings are on, and the files of one folder are
#      placed together: on the release that has the most of them, each
#      on the track that is its recording
#      (packages/nixtune-catalog/src/Nixtune/Catalog/Identify.hs). A
#      recording or release id already in a file's tags is believed only
#      when the sound agrees with it.
#
#      A file whose tags do not already say what it was placed as is
#      written out again with the tags that do, by ffmpeg, as a copy of
#      every stream with nothing decoded or encoded (Retag.hs says what
#      a copy keeps and what it does not). The new file is written in
#      shelving.renamed under a temporary name and read back, and the
#      download is removed from the queue only when the new file's
#      sound is the download's to the last packet and its tags give the
#      name it was written under. Tags are written to FLAC, MP3, Ogg
#      and Opus. A file of another kind is taken in only if its tags
#      already agree with its sound, and is otherwise held with what it
#      is said to be.
#
#      A file AcoustID does not know is named from its own tags if they
#      can name it, and the journal says so. One that neither its sound
#      nor its tags can name stays in the queue.
#
#      Without all three of those settings nothing is looked up and no
#      tag is written: a file is named from the tags it arrives with,
#      and one whose tags cannot name it (no recording id, no title, no
#      artist) stays in the queue.
#   2. Every file under shelving.renamed with such a name is copied into
#      the same folder of shelving.library with the CRC-32 of the whole
#      file added to its name (name ~uid_~crc.ext). The copy is written
#      under a temporary name, read back, its checksum compared, and
#      only then given its name. A file already there is passed over; a
#      file whose checksum that library folder already holds under
#      another name is a duplicate and is not copied. Nor is a file
#      whose audio the library already holds under other bytes, the
#      same sound with its tags written differently, unless
#      shelving.byChecksumOnly is set: it is told once, with where its
#      sound is, and left in shelving.renamed. Each folder keeps
#      its checksums in a file called .checksums, and the library keeps
#      a line for every copy in .sync_log at its root.
#
#      When files are named from their sound, a file in shelving.renamed
#      that this run did not put there itself is asked about before it
#      is copied. One whose sound AcoustID knows as other recordings
#      than the one its tags name is held where it is: moved back to
#      shelving.queue, it is named from its sound. One AcoustID does not
#      know is copied on its tags, unless other files in its folder
#      have its name with " (1)", " (2)" after it, and then it is held
#      too.
#
# A file that was held is not fingerprinted and asked about again on
# every pass. It is tried again when it changes, and all of them are
# tried again when the service starts.
#
# Nothing in the library is ever deleted or written over. The files in
# shelving.renamed are left there, unless shelving.removeRenamed is on:
# then a renamed file is removed once it has been read side by side
# with its copy in the library and every byte is the same.
#
# A DIRECTORY THAT IS NOT THERE. The three directories are named to
# systemd so the service may write in them. One that does not exist
# when the service starts is passed over there, and the catalog then
# says in the journal on every pass which directory is missing and
# puts nothing away; everything else it does goes on. (Until 2026-12-24
# a missing directory stopped the whole service from starting, with
# status 226/NAMESPACE.)
#
# What became of each file is in the journal once, and in the catalog:
#
#   sudo -u nixtune-catalog nixtune-catalog shelved   what was left in
#                                 the queue, failed, or was a duplicate
#   sudo -u nixtune-catalog nixtune-catalog names     names every file
#                                 already in the catalog from its tags
#                                 and counts how many are called exactly
#                                 that; writes nothing
#
# shelving.dryRun says in the journal what would be done and writes
# nothing, not even a checksum file. It is done once, on the first pass
# after the service starts: it keeps nothing, so a later pass would
# fingerprint and ask about the same files to say the same thing.
#
# The catalog's account has to be able to write in all three
# directories, and the file system they are on has to be mounted for
# writing on this machine. When it cannot, the journal says which
# directory and nothing is done. List shelving.library among the roots,
# so what is put there is catalogued on the walk that follows.
#
# ============================================================================
# THE STATUS FILE
# ============================================================================
#
# The database admits only the catalog's own account, so nothing else on
# the machine can ask it how far the catalog has got. The catalog writes
# the answer to status.file instead, a few lines in the text format
# Prometheus reads, which anyone on the machine may read:
#
#   nixtune_catalog_files{stage="found"}     seen and not read yet
#   nixtune_catalog_files{stage="probed"}    read and in the catalog
#   nixtune_catalog_files{stage="failed"}    could not be read
#   nixtune_catalog_files{stage="gone"}      no longer in the library
#   nixtune_catalog_sound{state="waiting"}   recordings still to analyse
#   nixtune_catalog_sound{state="analysed"}  recordings analysed
#   nixtune_catalog_sound{state="outdated"}  recordings analysed before the
#                                            analysis measured what it now
#                                            does; in use, and waiting again
#   nixtune_catalog_sound{state="failed"}    recordings that could not be
#   nixtune_catalog_wanted{state="..."}      wanted, asked, arrived, failed
#   nixtune_catalog_verdict{verdict="..."}   files that are verified,
#                                            plausible, suspect, unchecked,
#                                            untagged
#   nixtune_catalog_work{what="..."}          how far the slower jobs have got:
#                                            sounds (how many there are),
#                                            fingerprinted, fingerprint_failed,
#                                            acoustid_asked, levels_measured,
#                                            levels_failed, albums_tagged,
#                                            albums_asked, albums_known,
#                                            recordings_tagged, recordings_asked,
#                                            suspect_by_sound, suspect_by_length,
#                                            new_shelved, new_duplicate,
#                                            new_held, new_failed,
#                                            new_same_sound
#   nixtune_catalog_pace_percent             its share now; 0 while resting
#   nixtune_catalog_last_pass_timestamp_seconds   when a whole pass last ended
#   nixtune_catalog_written_timestamp_seconds     when the file was written
#
# It is written again after every batch read, whenever the pace changes,
# and at least once a minute, so a file more than a few minutes old means
# the catalog has stopped. status.directory is the node exporter's to
# read: add it there as a textfile directory and the numbers are in
# Prometheus with no new port
# (--collector.textfile.directory=/run/nixtune-catalog).
#
# ============================================================================
# THE API
# ============================================================================
#
# With api.enable, a second service, nixtune-catalog-api, answers a
# player's page over HTTP on api.address and api.port
# (packages/nixtune-catalog/src/Nixtune/Catalog/Api.hs says what it
# answers). It runs as the catalog's account, because that is the one
# account the database admits. It sends no statement that writes, and
# its session is read-only by default; it is not held to reading by the
# database's grants, since that account owns the tables. It cannot see
# the library or a home directory.
#
# It speaks plain HTTP and asks no password. It listens on this machine
# only until api.address says otherwise, and opening a port in the
# firewall is left to whoever sets that, who knows which machines the
# players are. A player reaches it through its own nginx
# (services.nixtune.catalog.url, nix/module/ui.nix).
#
# ============================================================================
# THE FETCH COMMAND
# ============================================================================
#
# The `wanted` table lists tracks somebody wants that the library lacks.
# With fetch.command set, each wanted row is handed to that program
# once a pass, as environment variables:
#
#   NIXTUNE_WANTED_ID         the row's id
#   NIXTUNE_WANTED_RECORDING  its MusicBrainz recording id, if known
#   NIXTUNE_WANTED_ISRC       its ISRC, if known
#   NIXTUNE_WANTED_ARTIST, _TITLE, _ALBUM
#   NIXTUNE_WANTED_SOURCE     what asked for it (a playlist import, "hand")
#   NIXTUNE_WANTED_REF        that source's own reference for it
#   NIXTUNE_INTAKE            fetch.intake, where to put the file
#
# Exit 0 says the request was taken, and the row becomes `asked`. Any
# other exit is counted, and the third marks the row `failed`. The row
# becomes `arrived` when a file with its recording id or ISRC is in the
# catalog. The program is the owner's own: the catalog knows nothing
# about where a track comes from. It runs as the catalog's user, inside
# the catalog's sandbox, with fetch.intake the one place it can write.
# List fetch.intake among the roots so what lands there is catalogued.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.nixtune-catalog;
  catalog = pkgs.callPackage ../../packages/nixtune-catalog { };
  localUrl = "postgresql:///nixtune-catalog?host=/run/postgresql";

  # Whether the extractor is built for this kind of machine. Where it is
  # not, the assertion below says so, and the package is never asked for,
  # so that is the message a person sees.
  canAnalyse = lib.meta.availableOn pkgs.stdenv.hostPlatform cfg.analysis.package;

  # Where systemd puts the AcoustID key for the service to read
  # (LoadCredential, below).
  acoustidKey = "/run/credentials/nixtune-catalog.service/acoustid";
  acoustidUserKey = "/run/credentials/nixtune-catalog.service/acoustid-user";

  # The three directories the service may write in when it puts new
  # music away, and none when it does not.
  shelved = lib.optionals cfg.shelving.enable [
    cfg.shelving.queue
    cfg.shelving.renamed
    cfg.shelving.library
  ];

  args = [
    "run"
    "--database"
    cfg.database.url
    "--percent"
    (toString cfg.cpu.percent)
    "--idle-percent"
    (toString cfg.cpu.idlePercent)
    "--idle-below"
    (toString cfg.cpu.idleBelow)
    "--idle-for"
    (toString cfg.cpu.idleFor)
    "--rescan-minutes"
    (toString cfg.rescanMinutes)
    "--psql"
    "${pkgs.postgresql}/bin/psql"
    "--ffprobe"
    "${pkgs.ffmpeg-headless}/bin/ffprobe"
    "--ffmpeg"
    "${pkgs.ffmpeg-headless}/bin/ffmpeg"
  ]
  ++ lib.concatMap (r: [
    "--root"
    r
  ]) cfg.roots
  ++ lib.optionals (cfg.hours != null) [
    "--hours"
    cfg.hours
  ]
  ++ lib.optionals (cfg.maxReadMbps != null) [
    "--max-read-mbps"
    (toString cfg.maxReadMbps)
  ]
  ++ lib.optionals cfg.status.enable [
    "--status-file"
    cfg.status.file
  ]
  ++ lib.optionals (cfg.analysis.enable && canAnalyse) [
    "--extractor"
    (lib.getExe cfg.analysis.package)
    "--scratch"
    cfg.analysis.scratch
    "--analyse-max-minutes"
    (toString cfg.analysis.maxMinutes)
  ]
  ++ lib.optionals cfg.verify.enable [
    "--fpcalc"
    "${cfg.verify.package}/bin/fpcalc"
    "--curl"
    "${pkgs.curl}/bin/curl"
  ]
  ++ lib.optionals (cfg.verify.enable && cfg.verify.contact != null) [
    "--contact"
    cfg.verify.contact
  ]
  ++ lib.optionals (cfg.verify.enable && cfg.verify.acoustidKeyFile != null) [
    "--acoustid-key-file"
    acoustidKey
  ]
  ++ lib.optionals (cfg.verify.enable && cfg.verify.acoustidUserKeyFile != null) [
    "--acoustid-user-key-file"
    acoustidUserKey
  ]
  ++ lib.optionals cfg.shelving.enable (
    [
      "--shelve-queue"
      cfg.shelving.queue
      "--shelve-renamed"
      cfg.shelving.renamed
      "--shelve-library"
      cfg.shelving.library
      "--settle-seconds"
      (toString cfg.shelving.settleSeconds)
    ]
    ++ lib.optionals cfg.shelving.dryRun [ "--dry-run" ]
    ++ lib.optionals cfg.shelving.removeRenamed [ "--remove-renamed" ]
    ++ lib.optionals cfg.shelving.byChecksumOnly [ "--by-checksum-only" ]
  )
  ++ lib.optionals (cfg.fetch.command != null) [
    "--fetch-command"
    (toString cfg.fetch.command)
  ]
  ++ lib.optionals (cfg.fetch.intake != null) [
    "--intake"
    cfg.fetch.intake
  ];
in
{
  options.services.nixtune-catalog = {
    enable = lib.mkEnableOption "nixtune-catalog, the music library as a PostgreSQL database";

    package = lib.mkOption {
      type = lib.types.package;
      default = catalog;
      defaultText = lib.literalExpression "pkgs.callPackage ./packages/nixtune-catalog { }";
      description = "The nixtune-catalog package.";
    };

    roots = lib.mkOption {
      type = lib.types.listOf (lib.types.strMatching "/.*");
      example = [ "/srv/music" ];
      description = ''
        The directories the library is under, as absolute paths. They are
        only read, except the one shelving.library names when shelving
        is on. A root that is not there, or holds no audio
        files, marks nothing in the catalog as gone.
      '';
    };

    database = {
      createLocally = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Run PostgreSQL on this machine with a database and a role both
          called nixtune-catalog, reached over the local socket with no
          password. Turn it off to use a database on another machine and
          set database.url.
        '';
      };
      url = lib.mkOption {
        type = lib.types.str;
        default = localUrl;
        description = ''
          The database, as a PostgreSQL connection URI that psql takes.
          Do not put a password in it: it is on the command line. Put
          PGPASSWORD in database.environmentFile.
        '';
      };
      environmentFile = lib.mkOption {
        type = lib.types.nullOr lib.types.path;
        default = null;
        description = ''
          A file of environment variables for the service, read by
          systemd as root: PGPASSWORD=... for a database that asks for
          one. How it gets onto the machine is the consumer's business.
        '';
      };
    };

    cpu = {
      percent = lib.mkOption {
        type = lib.types.ints.between 0 100;
        default = 10;
        description = ''
          The share of the whole machine, all processors together, the
          catalog may use while anything else is using the machine. 0
          means it works only when the machine is quiet.
        '';
      };
      idlePercent = lib.mkOption {
        type = lib.types.ints.between 0 100;
        default = 100;
        description = ''
          The share it may use while the machine is quiet. Set it equal
          to cpu.percent for one steady pace whatever else is going on.
        '';
      };
      idleBelow = lib.mkOption {
        type = lib.types.ints.between 1 100;
        default = 5;
        description = ''
          The machine is quiet when everything on it except the catalog
          uses less than this percent of the processors.
        '';
      };
      idleFor = lib.mkOption {
        type = lib.types.ints.unsigned;
        default = 120;
        description = "How many seconds it has to stay quiet before the catalog speeds up.";
      };
    };

    hours = lib.mkOption {
      type = lib.types.nullOr (lib.types.strMatching "[0-9]{2}:[0-9]{2}-[0-9]{2}:[0-9]{2}");
      default = null;
      example = "01:00-06:30";
      description = ''
        The part of the day the catalog may work in, in the machine's
        own time zone; it may cross midnight. null is any time.
      '';
    };

    maxReadMbps = lib.mkOption {
      type = lib.types.nullOr lib.types.ints.positive;
      default = null;
      description = ''
        The most megabytes a second the catalog reads from the library,
        on average. For a library on a link that something else needs,
        such as the wifi a player streams over.
      '';
    };

    rescanMinutes = lib.mkOption {
      type = lib.types.ints.positive;
      default = 30;
      description = "How long after one pass over the library the next one starts.";
    };

    supplementaryGroups = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "users" ];
      description = "Groups the service needs to be in to read the roots.";
    };

    status = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Keep a file of counts in status.directory, for the node
          exporter's textfile collector and for a status bar. See "The
          status file" at the top of nix/module/catalog.nix.
        '';
      };
      directory = lib.mkOption {
        type = lib.types.str;
        default = "/run/nixtune-catalog";
        readOnly = true;
        description = ''
          Where the status file is kept: the service's runtime directory,
          which anyone may read. Read it; it cannot be set.
        '';
      };
      file = lib.mkOption {
        type = lib.types.str;
        default = "/run/nixtune-catalog/catalog.prom";
        readOnly = true;
        description = "The status file. Read it; it cannot be set.";
      };
    };

    analysis = {
      enable = lib.mkEnableOption ''
        analysing every recording for its tempo, key and timbre with
        Essentia's music extractor. x86 only. See "The analysis" at the
        top of nix/module/catalog.nix
      '';
      package = lib.mkOption {
        type = lib.types.package;
        default = pkgs.essentia-extractor;
        defaultText = lib.literalExpression "pkgs.essentia-extractor";
        description = ''
          The extractor: a package whose main program takes a sound file
          and the name of a JSON file to write, as
          streaming_extractor_music does.
        '';
      };
      maxMinutes = lib.mkOption {
        type = lib.types.ints.between 1 1440;
        default = 30;
        description = ''
          A recording longer than this many minutes is not analysed. A
          recording is decoded into memory to be analysed, at about ten
          megabytes a minute, and the tempo and key of an hour-long file
          say little about any part of it.
        '';
      };
      scratch = lib.mkOption {
        type = lib.types.str;
        default = "/run/nixtune-catalog/scratch";
        readOnly = true;
        description = ''
          Where a recording is decoded to while it is analysed: a
          directory of the catalog's own inside its runtime directory,
          which is memory. Read it; it cannot be set.
        '';
      };
    };

    verify = {
      enable = lib.mkEnableOption ''
        checking every file against the recording its tags say it is,
        by fingerprint, length and the other files tagged the same. See
        "The check against the tags" at the top of nix/module/catalog.nix
      '';
      package = lib.mkOption {
        type = lib.types.package;
        default = pkgs.chromaprint;
        defaultText = lib.literalExpression "pkgs.chromaprint";
        description = "The package whose bin/fpcalc makes the fingerprints.";
      };
      contact = lib.mkOption {
        type = lib.types.nullOr (lib.types.strMatching "[^[:cntrl:]]+");
        default = null;
        example = "you@example.org";
        description = ''
          An address or a page you can be reached at. MusicBrainz asks
          every program that uses it to say, and is asked how long each
          recording is only when this is set. It is sent to MusicBrainz
          and AcoustID with every question and is on the service's
          command line.
        '';
      };
      acoustidKeyFile = lib.mkOption {
        type = lib.types.nullOr (lib.types.strMatching "/.*");
        default = null;
        example = "/run/secrets/acoustid";
        description = ''
          A file holding an AcoustID application key and nothing else.
          AcoustID is asked what each sound is only when this is set.
          systemd reads the file as root, so it need not be readable by
          the catalog's account. How it gets onto the machine is the
          consumer's business.
        '';
      };
      acoustidUserKeyFile = lib.mkOption {
        type = lib.types.nullOr (lib.types.strMatching "/.*");
        default = null;
        example = "/run/secrets/acoustid-user";
        description = ''
          A file holding your own AcoustID user key and nothing else. It
          is sent with every lookup beside the application key. AcoustID
          says it refuses lookups without one from 1 January 2027. Read
          by systemd as root, as the application key is.
        '';
      };
    };

    api = {
      enable = lib.mkEnableOption ''
        nixtune-catalog-api, which answers players' pages over HTTP from
        the catalog and only reads it. See "The api" at the top of
        nix/module/catalog.nix
      '';
      address = lib.mkOption {
        type = lib.types.str;
        default = "127.0.0.1";
        example = "0.0.0.0";
        description = ''
          The address the api listens on. The default is reachable from
          this machine only. Set it to an address players can reach, and
          open api.port to them in the firewall: this module opens
          nothing.
        '';
      };
      port = lib.mkOption {
        type = lib.types.port;
        default = 8611;
        description = "The port the api listens on.";
      };
    };

    shelving = {
      enable = lib.mkEnableOption ''
        putting new music into the library: naming each file in
        shelving.queue from its tags and copying it into
        shelving.library with its checksum in its name. This is the one
        thing the catalog does that writes to the music. See "Putting
        new music away" at the top of nix/module/catalog.nix
      '';
      queue = lib.mkOption {
        type = lib.types.strMatching "/.*";
        example = "/srv/music/RenameQueue";
        description = "Where new music is put. Files are moved out of it.";
      };
      renamed = lib.mkOption {
        type = lib.types.strMatching "/.*";
        example = "/srv/music/Renamed";
        description = ''
          Where a new file is moved to under the name its tags give it,
          and kept. On the same file system as the queue the move is a
          rename.
        '';
      };
      library = lib.mkOption {
        type = lib.types.strMatching "/.*";
        example = "/srv/music/Music";
        description = ''
          The library new files are copied into. Files are only ever
          added to it. List it in roots as well.
        '';
      };
      dryRun = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Say in the journal what would be moved and copied, once after
          each start of the service, and write nothing at all.
        '';
      };
      byChecksumOnly = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Copy a new file into the library even when the library already
          holds the same sound under other bytes: the same audio with
          its tags written differently. That was music.sh's rule, and it
          is how one track comes to be in a library three times. Left
          off, such a file is not copied; `nixtune-catalog shelved`
          lists it with where its sound already is.
        '';
      };
      removeRenamed = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Remove a file from shelving.renamed once the library holds it.
          The two files are read side by side and the renamed one is
          removed only if every byte is the same; a checksum is not
          taken as proof. Files from before this was turned on are
          worked through for ten minutes a pass.
        '';
      };
      settleSeconds = lib.mkOption {
        type = lib.types.ints.between 0 86400;
        default = 120;
        description = ''
          A new file changed less than this many seconds ago is left for
          the next pass, so one still being written is not taken.
        '';
      };
    };

    fetch = {
      command = lib.mkOption {
        type = lib.types.nullOr lib.types.path;
        default = null;
        description = ''
          A program run once a pass for each wanted track, told what is
          wanted through NIXTUNE_WANTED_* and where to put it through
          NIXTUNE_INTAKE. See the top of nix/module/catalog.nix.
        '';
      };
      intake = lib.mkOption {
        type = lib.types.nullOr (lib.types.strMatching "/.*");
        default = null;
        description = ''
          The one directory the fetch command can write to. List it in
          roots as well so what lands there is catalogued.
        '';
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.roots != [ ];
        message = "services.nixtune-catalog.roots is empty: the catalog needs at least one directory to read.";
      }
      {
        assertion = cfg.fetch.command == null || cfg.fetch.intake != null;
        message = "services.nixtune-catalog.fetch.command is set without fetch.intake, so the command would have nowhere to write.";
      }
      {
        assertion =
          cfg.shelving.enable
          -> (
            cfg.shelving.queue != cfg.shelving.renamed
            && cfg.shelving.queue != cfg.shelving.library
            && cfg.shelving.renamed != cfg.shelving.library
          );
        message = "services.nixtune-catalog.shelving: queue, renamed and library have to be three different directories.";
      }
      {
        assertion = cfg.analysis.enable -> canAnalyse;
        message = "services.nixtune-catalog.analysis.enable is on, and ${cfg.analysis.package.name} is not built for ${pkgs.stdenv.hostPlatform.system}. nixpkgs' essentia-extractor is x86 only. Turn analysis off on this machine, or set analysis.package to an extractor that runs on it.";
      }
      {
        assertion = cfg.database.createLocally -> cfg.database.url == localUrl;
        message = "services.nixtune-catalog.database.url is set while database.createLocally is on. Turn createLocally off to use another database.";
      }
    ];

    # So `nixtune-catalog status`, `suspects` and `check` can be run by
    # hand on the machine that keeps the catalog.
    environment.systemPackages = [ cfg.package ];

    users.users.nixtune-catalog = {
      isSystemUser = true;
      group = "nixtune-catalog";
    };
    users.groups.nixtune-catalog = { };

    services.postgresql = lib.mkIf cfg.database.createLocally {
      enable = true;
      ensureDatabases = [ "nixtune-catalog" ];
      ensureUsers = [
        {
          name = "nixtune-catalog";
          ensureDBOwnership = true;
        }
      ];
    };

    systemd.services.nixtune-catalog-api = lib.mkIf cfg.api.enable {
      description = "nixtune: the catalog, read over HTTP";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ] ++ lib.optionals cfg.database.createLocally [ "postgresql.target" ];
      # Wants and not Requires: the api answers 503 while the database
      # is away and asks again on the next request, so a database that
      # restarts does not take the api down with it.
      wants = lib.optionals cfg.database.createLocally [ "postgresql.target" ];
      serviceConfig = {
        ExecStart = lib.escapeShellArgs [
          (lib.getExe cfg.package)
          "api"
          "--database"
          cfg.database.url
          "--listen"
          "${if lib.hasInfix ":" cfg.api.address then "[${cfg.api.address}]" else cfg.api.address}:${toString cfg.api.port}"
          "--psql"
          "${pkgs.postgresql}/bin/psql"
        ];
        EnvironmentFile = lib.mkIf (cfg.database.environmentFile != null) cfg.database.environmentFile;
        Restart = "always";
        RestartSec = 5;
        User = "nixtune-catalog";
        Group = "nixtune-catalog";
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        # Unlike the catalog itself, this never opens a music file.
        ProtectHome = true;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        LockPersonality = true;
        RestrictNamespaces = true;
        MemoryMax = "256M";
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
        ];
      };
    };

    systemd.services.nixtune-catalog = {
      description = "nixtune: the music library as a PostgreSQL database";
      wantedBy = [ "multi-user.target" ];
      # postgresql.target is reached once the server is up AND its setup
      # unit has made the database and the role. After postgresql.service
      # alone the first start could come before the role exists.
      after = [ "network-online.target" ] ++ lib.optionals cfg.database.createLocally [ "postgresql.target" ];
      wants = [ "network-online.target" ];
      requires = lib.optionals cfg.database.createLocally [ "postgresql.target" ];
      serviceConfig = {
        ExecStart = lib.escapeShellArgs ([ (lib.getExe cfg.package) ] ++ args);
        EnvironmentFile = lib.mkIf (cfg.database.environmentFile != null) cfg.database.environmentFile;
        LoadCredential = lib.mkIf cfg.verify.enable (
          lib.optional (cfg.verify.acoustidKeyFile != null) "acoustid:${cfg.verify.acoustidKeyFile}"
          ++ lib.optional (cfg.verify.acoustidUserKeyFile != null) "acoustid-user:${cfg.verify.acoustidUserKeyFile}"
        );
        # A database that is restarting, or a NAS that is down at boot:
        # try again in half a minute, for ever. Every stage keeps its
        # place in the tables.
        Restart = "always";
        RestartSec = 30;
        User = "nixtune-catalog";
        Group = "nixtune-catalog";
        SupplementaryGroups = cfg.supplementaryGroups;
        # The lowest priority there is for processor and disk. The share
        # in cpu.percent is kept by the program; this makes sure that
        # whatever it is given it never delays anything else.
        Nice = 19;
        CPUSchedulingPolicy = "idle";
        IOSchedulingClass = "idle";
        CPUWeight = 1;
        IOWeight = 1;
        # The program reads its own processor time from its control
        # group, which counts ffmpeg while it is still running.
        CPUAccounting = true;
        # /run/nixtune-catalog, for the status file. Readable by anyone,
        # and kept while the service is stopped or restarting, so the
        # node exporter is never pointed at a directory that is not
        # there and a reader sees the last file, old, and can tell.
        RuntimeDirectory = "nixtune-catalog";
        RuntimeDirectoryMode = "0755";
        RuntimeDirectoryPreserve = "yes";
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        # Read-only and not hidden: a library is often under a home
        # directory.
        ProtectHome = "read-only";
        # Every root is read-only to the service except the library new
        # music is put into, when shelving is on.
        ReadOnlyPaths = lib.subtractLists shelved cfg.roots;
        # The "-" has systemd pass over a shelving directory that is
        # not there, where it would otherwise refuse to start the
        # service at all (226/NAMESPACE). The catalog says which one is
        # missing and goes on with the rest of its work.
        ReadWritePaths = lib.optionals (cfg.fetch.intake != null) [ cfg.fetch.intake ] ++ map (d: "-${d}") shelved;
        PrivateTmp = true;
        PrivateDevices = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        LockPersonality = true;
        RestrictNamespaces = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
        ];
      };
    };
  };
}