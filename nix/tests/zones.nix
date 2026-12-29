# ZonesRehearsal: two rooms in VMs, kitchen and lab, declared as one zone
# that the lab leads, built as MultiroomRehearsal's rooms are (MPD on a
# null output, the player on snd-aloop in place of a DAC).
#
# What it proves: with nobody asking, the kitchen finds its zone's leader
# and follows it, and PCM reaches both players; the kitchen is not a
# request's to send elsewhere; it comes back into the zone after its
# coordinator restarts, and after the leader's does; asked to stand
# apart it goes back to itself and stays apart through a restart, and
# rejoins when asked; the leader standing apart splits the zone and its
# return puts it together; and a renderer for the group (the zone's
# AirPlay receiver, stood in for here by a tone written to its pipe at
# the pace of real time) cuts the leader's music, plays in both rooms
# from the stream, and gives the stream back with the music playing
# again.
#
# What it cannot prove: that shairport-sync's second instance is seen
# and played to by an AirPlay sender (the VMs have no sound card for
# AirPlay and no sender), or how well the rooms are in time, which needs
# the real rooms.
#
# Run: nix build .#checks.x86_64-linux.zones (needs KVM).
{
  self,
  pkgs,
}:
let
  keys = import ./multiroom-keys.nix;
  rooms = [
    "kitchen"
    "lab"
  ];
  leader = "lab";

  # Ten minutes of a quiet 440 Hz tone, 44.1 kHz, 16 bits, stereo.
  tone = pkgs.runCommand "tone.flac" { nativeBuildInputs = [ pkgs.sox ]; } ''
    sox -n -r 44100 -b 16 -c 2 -t flac $out synth 600 sine 440 gain -20
  '';

  # What a renderer writes to its pipe: the group's stream format, a
  # 24-bit sample as a full-scale 32-bit one, at the pace it is to be
  # played. sox writes as fast as it is read, so pv holds it to the
  # stream's byte rate: 44100 frames of two 4-byte samples a second.
  fakeRenderer = pkgs.writeShellApplication {
    name = "fake-renderer";
    runtimeInputs = [
      pkgs.sox
      pkgs.pv
    ];
    text = ''
      sox -n -r 44100 -e signed -b 32 -c 2 -t raw - synth 40 sine 660 gain -20 \
        | pv -q -L 352800 > /run/nixtune-room/renderer
    '';
  };

  secret = owner: value: {
    text = value;
    user = owner;
    mode = "0400";
  };

  room =
    name:
    { ... }:
    {
      imports = [ self.nixosModules.default ];
      boot.kernelModules = [ "snd-aloop" ];
      boot.extraModprobeConfig = "options snd-aloop pcm_substreams=1";
      virtualisation.memorySize = 1536;

      environment.etc =
        {
          "nixtune-test/server-key" = secret "nixtune-room" keys.${name}.serverSecret;
          "nixtune-test/player-key" = secret "nixtune-player" keys.${name}.playerSecret;
        }
        // builtins.listToAttrs (
          map (r: {
            name = "nixtune-test/server-psk-${r}";
            value = secret "nixtune-room" keys.${name}.serverPsks.${r};
          }) rooms
          ++ map (r: {
            name = "nixtune-test/player-psk-${r}";
            value = secret "nixtune-player" keys.${name}.playerPsks.${r};
          }) rooms
        );

      services.nixtune = {
        enable = true;
        hardware.profile = "none";
        multiroom = {
          enable = true;
          room = name;
          playerCard = "Loopback";
          peers = lib.genAttrs rooms (r: {
            host = r;
            inherit (keys.${r}) serverKey playerKey;
          });
          zones.house = {
            title = "House";
            inherit leader rooms;
          };
          # The leader reads a renderer's pipe as it would with the
          # zone's AirPlay receiver beside it.
          rendererPipe = name == leader;
          secrets = {
            serverKeyFile = "/etc/nixtune-test/server-key";
            playerKeyFile = "/etc/nixtune-test/player-key";
            serverPskFiles = lib.genAttrs rooms (r: "/etc/nixtune-test/server-psk-${r}");
            playerPskFiles = lib.genAttrs rooms (r: "/etc/nixtune-test/player-psk-${r}");
          };
        };
      };
    };

  inherit (pkgs) lib;
in
pkgs.testers.runNixOSTest {
  name = "nixtune-zones";

  nodes = lib.genAttrs rooms room;

  testScript = ''
    from datetime import timedelta

    def status(machine):
        return machine.succeed("nixtune-room ctl status")

    def says(machine, what, seconds=30):
        machine.wait_until_succeeds(
            f"nixtune-room ctl status | grep -q '{what}'",
            timeout=timedelta(seconds=seconds),
        )

    # The kitchen following the lab, and the lab holding it.
    def together():
        says(kitchen, "intent=following source=lab")
        says(kitchen, "path=peer-server")
        says(lab, "audience=kitchen")
        says(lab, "path=own-server")

    start_all()
    for machine in (kitchen, lab):
        machine.wait_for_unit("nixtune-room.service")
        machine.wait_for_unit("nixtune-player.service")
        machine.wait_for_open_port(8928)
        machine.wait_for_open_port(80)

    with subtest("the kitchen comes into its zone by itself"):
        together()
        print(status(kitchen))
        print(status(lab))

    with subtest("the zone plays the lab's queue in both rooms"):
        lab.succeed("install -m 0644 ${tone} /var/lib/mpd/music/tone.flac")
        # On repeat, so the lab is still playing at the end of the test.
        lab.succeed("mpc update --wait && mpc add tone.flac && mpc repeat on && mpc play")
        for machine in (kitchen, lab):
            machine.wait_until_succeeds(
                "journalctl -u nixtune-player.service | grep -q 'Stream STARTED'",
                timeout=timedelta(seconds=90),
            )

    with subtest("a room of the zone is not a request's to send elsewhere"):
        # ctl exits 1 for a refusal, and commands run under pipefail.
        kitchen.fail("nixtune-room ctl own")
        kitchen.succeed("(nixtune-room ctl own || true) | grep -q 'refused in-zone'")
        kitchen.succeed("(nixtune-room ctl silence || true) | grep -q 'refused in-zone'")
        kitchen.succeed("(nixtune-room ctl follow lab || true) | grep -q 'refused in-zone'")
        says(kitchen, "path=peer-server")

    with subtest("the kitchen comes back after its coordinator restarts"):
        kitchen.succeed("systemctl restart nixtune-room.service")
        kitchen.wait_for_unit("nixtune-room.service")
        together()

    with subtest("the kitchen is held again after the leader's coordinator restarts"):
        lab.succeed("systemctl restart nixtune-room.service")
        lab.wait_for_unit("nixtune-room.service")
        together()
        lab.succeed("mpc play")

    with subtest("asked to stand apart, the kitchen is on its own, through a restart"):
        kitchen.succeed("nixtune-room ctl zone leave")
        says(kitchen, "path=direct")
        says(kitchen, "apart=yes")
        kitchen.succeed("test -e /var/lib/nixtune-room/apart")
        kitchen.succeed("systemctl restart nixtune-room.service")
        kitchen.wait_for_unit("nixtune-room.service")
        kitchen.sleep(duration=timedelta(seconds=8))
        says(kitchen, "apart=yes")
        says(kitchen, "path=direct")
        # Apart, it is a room like any other.
        kitchen.succeed("nixtune-room ctl own")

    with subtest("asked to rejoin, it is back in the zone"):
        kitchen.succeed("nixtune-room ctl zone rejoin")
        kitchen.fail("test -e /var/lib/nixtune-room/apart")
        together()
        says(kitchen, "apart=no")

    with subtest("the leader standing apart splits the zone, and its return puts it together"):
        lab.succeed("nixtune-room ctl zone leave")
        says(kitchen, "path=direct")
        says(kitchen, "apart=no")
        lab.succeed("nixtune-room ctl zone rejoin")
        together()

    with subtest("a renderer for the group plays in both rooms and gives the stream back"):
        lab.succeed("mpc play")
        lab.succeed("mpc status | grep -q '^\\[playing\\]'")
        dropped = lab.succeed("journalctl -u nixtune-room.service | grep -c 'chunk was dropped' || true").strip()
        lab.succeed("nixtune-room ctl renderer-starts airplay")
        lab.succeed("systemd-run --unit=fake-renderer ${lib.getExe fakeRenderer}")
        says(lab, "rendering=airplay")
        # The room's own music was cut for it, and stays cut.
        lab.wait_until_succeeds("mpc status | grep -q '^\\[paused\\]'", timeout=timedelta(seconds=10))
        lab.wait_until_succeeds(
            "journalctl -u nixtune-room.service | grep -q \"the stream carries the renderer's sound\"",
            timeout=timedelta(seconds=10),
        )
        lab.sleep(duration=timedelta(seconds=20))
        lab.succeed("systemctl is-active fake-renderer.service")
        lab.succeed("mpc status | grep -q '^\\[paused\\]'")
        says(kitchen, "path=peer-server")
        says(lab, "path=own-server")
        lab.fail("journalctl -u nixtune-room.service | grep 'renderer pipe:'")
        after = lab.succeed("journalctl -u nixtune-room.service | grep -c 'chunk was dropped' || true").strip()
        assert after == dropped, f"chunks were dropped while the renderer played: {dropped} before, {after} after"
        # A renderer's hooks are for the room's own services: not for a
        # page or a peer, which come in through nginx.
        lab.succeed("nixtune-room ctl renderer-ends airplay")
        lab.succeed("systemctl stop fake-renderer.service")
        says(lab, "rendering=-")
        lab.wait_until_succeeds("mpc status | grep -q '^\\[playing\\]'", timeout=timedelta(seconds=10))
        together()

    with subtest("no coordinator gave up on an effect"):
        for machine in (kitchen, lab):
            machine.fail("journalctl -u nixtune-room.service | grep -E 'effect .* failed'")
  '';
}
