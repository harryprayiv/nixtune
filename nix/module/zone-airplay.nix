# A zone's own AirPlay receiver, on the zone's leader
# (services.nixtune.multiroom.zones.<name>.airplay), specified in
# .inference/nixtune-multiroom.allium (rule RendererStarts).
#
# ============================================================================
# WHAT IT IS FOR
# ============================================================================
#
# A room's AirPlay receiver (airplay.nix) plays in that room: it takes
# the room's card, and a group the room was leading plays on without
# it. So AirPlay sent to one room of several was heard in one room.
#
# A zone has a receiver of its own, under the zone's name, and what is
# sent to it plays in every room of the zone, in time, each room at its
# own level. It is a second shairport-sync beside the room's own, which
# upstream documents (ADVANCED TOPICS/RunningMultipleInstances.md in
# shairport-sync 5.6): each instance takes its AirPlay 2 identity and
# its own clock from its name, so the two differ in name and port and
# share one NQPTP and one Avahi. The room's own receiver is untouched
# and still plays in that room alone.
#
# ============================================================================
# HOW THE SOUND GETS TO THE ROOMS
# ============================================================================
#
# This instance has no sound card. Its back end is shairport-sync's
# pipe, written in the group's stream format (multiroom.streamFormat;
# the AirPlay 2 build converts rate and depth itself), into a fifo in
# the coordinator's directory. The room's Sendspin server reads that
# fifo. When play begins, the hook below tells the room's coordinator
# (`nixtune-room ctl renderer-starts airplay`), which cuts the room's
# own music with no fade, as AirPlay does on a room alone, and puts the
# pipe's sound on the room's stream in the music's place. From there it
# is the group's sound like any other: the leader's own speaker plays it
# from the stream through the room's Sendspin player, and so does every
# room the leader feeds. When play ends, the other hook gives the
# stream back, and the music plays again if it was playing.
#
# TIMING. shairport-sync writes each frame to a pipe one second before
# it is to be heard (audio_backend_buffer_desired_length_in_seconds,
# 1.0 for a pipe, set here so nothing depends on a default). The server
# plays each frame that same second after it arrives, so a video on
# the sender stays in step with the rooms, and holds the pipe's rate to
# its own clock a frame at a time (nixtune-room's Sendspin.Audio,
# steer). A group whose send-ahead is longer than a second plays the
# difference late.
#
# VOLUME. With no card there is no mixer, so the sender's volume is
# applied to the samples by shairport-sync, under each room's own
# level: the sender's slider turns the whole zone down, and the rooms
# keep their distances.
#
# PORTS. The room's own receiver has TCP 7000, classic AirPlay's UDP
# 6001 to 6011 and AirPlay 2's 6200 to 6231 (airplay.nix). This one
# takes the next of each: TCP 7001, UDP 6012 to 6021, and TCP and UDP
# 6232 to 6263, bound in that range by nixtune's patch.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.nixtune;
  mr = cfg.multiroom;
  zone = mr.zone;
  renderer = mr.renderer;

  on = cfg.enable && mr.enable && renderer.enable;

  libconfig = pkgs.formats.libconfig { };

  port = 7001;
  airplay2Ports = {
    from = 6232;
    to = 6263;
  };
  classicPorts = {
    from = 6012;
    to = 6021;
  };

  # "-": a coordinator that is down, or that says no (the room is a
  # follower of its own zone for now), is not this receiver's failure.
  # Its sound then goes into a pipe nobody plays.
  hook =
    event:
    pkgs.writeShellApplication {
      name = "nixtune-zone-airplay-${event}";
      text = ''
        ${renderer.ctl} renderer-${event} airplay > /dev/null || true
      '';
    };

  conf = libconfig.generate "nixtune-zone-airplay.conf" {
    general = {
      name = zone.airplay.name;
      output_backend = "pipe";
      inherit port;
      udp_port_base = classicPorts.from;
      udp_port_range = classicPorts.to - classicPorts.from + 1;
      airplay_2_port_base = airplay2Ports.from;
      airplay_2_port_range = airplay2Ports.to - airplay2Ports.from + 1;
      audio_backend_buffer_desired_length_in_seconds = libconfig.lib.mkFloat (
        lib.strings.floatToString (renderer.leadMs / 1000.0)
      );
    };
    pipe = {
      name = renderer.fifo;
      output_rate = renderer.rate;
      output_format = renderer.format;
      output_channels = renderer.channels;
    };
    sessioncontrol = {
      run_this_before_play_begins = lib.getExe (hook "starts");
      run_this_after_play_ends = lib.getExe (hook "ends");
      wait_for_completion = "yes";
    };
    diagnostics.log_verbosity = 0;
  };
in
{
  config = lib.mkIf on {
    assertions = [
      {
        assertion = zone.airplay.name != cfg.renderers.airplay.name;
        message = "services.nixtune.multiroom.zones.${zone.name}.airplay.name (${zone.airplay.name}) is also this room's own AirPlay name (services.nixtune.renderers.airplay.name). The two receivers run side by side and take their identities from their names, so the names must differ.";
      }
      {
        assertion = builtins.stringLength zone.airplay.name <= 50 && zone.airplay.name != "";
        message = "services.nixtune.multiroom.zones.${zone.name}.airplay.name must be 1 to 50 characters, which is what shairport-sync advertises.";
      }
    ];

    systemd.services.nixtune-zone-airplay = {
      description = "nixtune: the AirPlay receiver of the zone ${zone.title}";
      wantedBy = [ "multi-user.target" ];
      wants = [ "nqptp.service" ];
      after = [
        "network.target"
        "avahi-daemon.service"
        "nqptp.service"
        # The pipe is the coordinator's to read. shairport-sync writes
        # only to a pipe that has a reader and looks for one again at
        # every packet, so the order is not needed for it to work; it
        # is so that the very first session finds its reader there.
        "nixtune-room.service"
      ];
      serviceConfig = {
        ExecStart = "${lib.getExe config.services.shairport-sync.package} -c ${conf}";
        # The room's own receiver's user, which is already in the
        # coordinator's group for its hooks (airplay.nix), and so can
        # write the pipe.
        User = config.services.shairport-sync.user;
        Group = config.services.shairport-sync.group;
        RuntimeDirectory = "nixtune-zone-airplay";
        Restart = "always";
        RestartSec = 2;
      };
    };

    networking.firewall = {
      allowedTCPPorts = [ port ];
      allowedTCPPortRanges = [ airplay2Ports ];
      allowedUDPPortRanges = [
        airplay2Ports
        classicPorts
      ];
    };
  };
}
