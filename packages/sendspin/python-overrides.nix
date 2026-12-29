# The Sendspin Python packages at the releases nixtune is built and tested
# against, newer than nixpkgs carries. A Python package-set extension
# (pyFinal: pyPrev: { ... }), used two ways: packages/sendspin builds the
# player from a Python set extended with it, so nothing else on a host
# changes, and the flake's overlays.sendspin adds it to every Python set
# for a host that wants these versions everywhere.
#
# Sendspin has no stable branch: releases are tags cut from main, often
# several a week. nixtune follows the tags. To move to a newer release, set
# version and tag, set hash to lib.fakeHash, build, and copy the hash Nix
# reports; then run the rehearsal before deploying, because the spec is a
# preview (KnownIssue spec_is_preview) and a release can change the wire
# format or the player's state files (KnownIssue
# player_store_is_private_format).
{ fetchFromGitHub }:
pyFinal: pyPrev: {
  aiosendspin = pyPrev.aiosendspin.overridePythonAttrs (_: {
    version = "10.2.2";
    src = fetchFromGitHub {
      owner = "Sendspin";
      repo = "aiosendspin";
      tag = "10.2.2";
      hash = "sha256-Y8DXmuoQHXA3dtnQVGjp0sQX3R4NYjQVU2JtpsorqRQ=";
    };
    # The dependencies of this release, from its own pyproject.toml, and
    # not those of whichever release the host's nixpkgs carries. This
    # override changes the source only, so a nixpkgs whose aiosendspin is
    # older than the release that began to need orjson built 10.2.2 with
    # the older list, and the build stopped at "orjson not installed".
    # When version changes, read the new tag's [project] dependencies and
    # make this list match.
    dependencies = with pyFinal; [
      aiohttp
      cpace
      cryptography
      mashumaro
      noiseprotocol
      orjson
      zeroconf
    ];
  });

  sendspin = pyPrev.sendspin.overridePythonAttrs (old: {
    version = "9.1.0";
    src = fetchFromGitHub {
      owner = "Sendspin";
      repo = "sendspin-cli";
      tag = "9.1.0";
      hash = "sha256-cEISCLSmu5IgvlJ6Dsuc2rk04OL5+Ic0pErApnoT93c=";
    };
    # Three patches, each to be offered upstream on its own:
    #
    # hook-start-waits: the daemon runs its start hook in the background,
    # so the player could open the DAC while MPD still holds it. Audio is
    # held back until the hook returns.
    #
    # stop-hook-after-release: the stop hook ran as stream/end arrived,
    # before the player had closed the device on its audio threads. It now
    # runs once the device is released, so nixtune's coordinator can wait
    # for it before giving the DAC to MPD.
    #
    # daemon-waits-for-device: a daemon started while MPD played on the
    # DAC exited, because PortAudio leaves a device it cannot open out of
    # its list, and a listed one that is busy cannot have its formats
    # checked. The daemon now waits while the device is held elsewhere and
    # asks PortAudio for the list again every two seconds.
    patches = (old.patches or [ ]) ++ [
      ./hook-start-waits.patch
      ./stop-hook-after-release.patch
      ./daemon-waits-for-device.patch
    ];
  });
}