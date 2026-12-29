# nixpkgs' shairport-sync-airplay2 with nixtune's patches applied.
#
# airplay-2-port-range.patch, on every release. Upstream binds AirPlay 2's
# event, control and audio sockets to port 0, so the kernel picks any free
# port in 32768 to 60999 and a firewall has to open that whole range. The
# patch adds two settings to the general section, airplay_2_port_base and
# airplay_2_port_range. With a range set, those sockets are bound in it
# instead, TCP and UDP alike, walking from one place further on at every bind
# so ports are reused as late as possible, and setting SO_REUSEADDR on TCP
# sockets so a port whose earlier connections are still in TIME_WAIT can be
# bound again. With no range set, port choice is exactly upstream's.
# airplay.nix sets 6200 and 32, and zone-airplay.nix 6232 and 32.
#
# close-listening-sockets.patch, on releases before 5.9 only. Up to 5.8.2
# upstream never closes two listening sockets: each RTSP connection's event
# port and, when a remote-control stream is set up, its data port. Both stay
# listening until the process exits, which nobody notices among 28,000
# ephemeral ports. In a range of 32 the leak fills the range after a dozen or
# so connections, and the next SETUP then fails to bind and shairport-sync
# exits (systemd restarts it). Seen on the kitchen player on 2026-11-18: 13
# listeners in the range after a few switches between two senders with three
# connections alive. The patch closes them when the connection is torn down,
# after its event thread has been joined. 5.9 closes them itself, at the same
# place, so there the patch no longer applies and is not needed.
#
# The two were one patch until 2026-12-29, when a fleet whose nixpkgs had
# moved to 5.9 failed to build on the rtsp.c hunk. Checked with patch(1)
# against upstream's tags: the port range patch applies to 5.6.2, 5.6.3,
# 5.8, 5.8.1, 5.8.2 and 5.9, and the socket patch to all of those but 5.9.
# nixtune's own lock builds 5.6.3. A nixpkgs update that moves
# shairport-sync on and breaks either fails this package's build, which CI
# builds on both architectures.
#
# Not cached: this derivation is compiled wherever the system is built. Its
# dependencies are nixpkgs' and come from the binary cache.
{
  lib,
  shairport-sync-airplay2,
}:
shairport-sync-airplay2.overrideAttrs (old: {
  patches =
    (old.patches or [ ])
    ++ [ ./airplay-2-port-range.patch ]
    ++ lib.optional (lib.versionOlder old.version "5.9") ./close-listening-sockets.patch;
})
