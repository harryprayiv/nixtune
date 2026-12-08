# upmpdcli and its two libraries, which nixpkgs does not carry.
#
# THE SOURCES ARE UPSTREAM'S GIT TAGS, not the tar files in
# https://www.lesbonscomptes.com/upmpdcli/downloads/. That folder keeps
# the current release of each and drops older ones: libnpupnp-6.2.1.tar.gz
# answered 404 on 2026-12-08, with 6.3.2 current. A tag stays. The archive
# of a tag is made by the git host (framagit.org, a GitLab) when asked.
#
# Each sha256 is what this prints on its last line, for the url built
# below with the version filled in:
#
#   nix-prefetch-url --unpack <url>
#
# Three derivations in one file because they move together: libupnpp pins a
# libnpupnp, upmpdcli pins a libupnpp.
{
  lib,
  stdenv,
  fetchzip,
  meson,
  ninja,
  pkg-config,
  curl,
  expat,
  libmicrohttpd,
  jsoncpp,
  libmpdclient,
  python3,
}:
let
  # The archive of one tag of one of upstream's repositories. The tag is
  # the package's name, "-v" and the version: libnpupnp-v6.2.1.
  tagged =
    {
      repo,
      pname,
      version,
      sha256,
    }:
    fetchzip {
      url = "https://framagit.org/medoc92/${repo}/-/archive/${pname}-v${version}/${repo}-${pname}-v${version}.tar.gz";
      inherit sha256;
    };

  libnpupnp = stdenv.mkDerivation (finalAttrs: {
    pname = "libnpupnp";
    version = "6.2.1";

    src = tagged {
      repo = "npupnp";
      inherit (finalAttrs) pname version;
      sha256 = "0nsj1897gjsnqv2zlsrh2hfyda8ixxxbk74rnlyi0ir05xm643xx";
    };

    nativeBuildInputs = [
      meson
      ninja
      pkg-config
    ];

    buildInputs = [
      curl
      expat
      libmicrohttpd
    ];

    meta = {
      description = "UPnP base library, a rewrite of libupnp without the threads and the exports";
      homepage = "https://www.lesbonscomptes.com/upmpdcli/";
      license = lib.licenses.bsd3;
      platforms = lib.platforms.linux;
    };
  });

  libupnpp = stdenv.mkDerivation (finalAttrs: {
    pname = "libupnpp";
    version = "1.0.2";

    src = tagged {
      repo = "libupnpp";
      inherit (finalAttrs) pname version;
      sha256 = "1n8p3kzpd8ldp0isvvpavxmgq97ws5i3nhm946dvyz9i2lrvcjl2";
    };

    nativeBuildInputs = [
      meson
      ninja
      pkg-config
    ];

    buildInputs = [
      libnpupnp
      curl
      expat
    ];

    meta = {
      description = "C++ wrapper over libnpupnp for UPnP devices and control points";
      homepage = "https://www.lesbonscomptes.com/upmpdcli/";
      license = lib.licenses.lgpl21Plus;
      platforms = lib.platforms.linux;
    };
  });

  upmpdcli = stdenv.mkDerivation (finalAttrs: {
    pname = "upmpdcli";
    version = "1.9.4";

    src = tagged {
      repo = "upmpdcli";
      inherit (finalAttrs) pname version;
      sha256 = "1sqxp97r0y15mx1jn4870c9xqknzhmhgh24x81q2i37xmq4ldsvs";
    };

    nativeBuildInputs = [
      meson
      ninja
      pkg-config
    ];

    buildInputs = [
      libupnpp
      libnpupnp
      libmpdclient
      libmicrohttpd
      jsoncpp
      curl
      expat
      python3
    ];

    # UPSTREAM INSTALLS upmpdcli.conf-dist TO /etc WHATEVER THE PREFIX IS.
    # With the prefix a store path the install still wrote to /etc, which
    # the build may not touch: "Permission denied: '/etc/upmpdcli.conf-dist'"
    # (2026-12-08). So the install goes into a scratch folder first
    # (DESTDIR), and from there the store path's own contents are copied
    # to the output as they are, and what was sent to /etc is copied to
    # the output's etc. nixtune's module writes its own upmpdcli.conf
    # (nix/module/upnp.nix) and does not read this one; it is kept as the
    # reference it is. Anything else upstream places outside the prefix is
    # listed in the build log and left behind.
    preInstall = ''
      export DESTDIR="$NIX_BUILD_TOP/staged"
    '';

    postInstall = ''
      mkdir -p "$out"
      cp -a "$DESTDIR$out/." "$out/"
      if [ -d "$DESTDIR/etc" ]; then
        mkdir -p "$out/etc"
        cp -a "$DESTDIR/etc/." "$out/etc/"
      fi
      echo "files upstream installed outside the prefix:"
      (cd "$DESTDIR" && find . -type f -not -path "./nix/*")
      unset DESTDIR
    '';

    passthru = {
      inherit libnpupnp libupnpp;
    };

    meta = {
      description = "UPnP Media Renderer front end for MPD";
      homepage = "https://www.lesbonscomptes.com/upmpdcli/";
      license = lib.licenses.lgpl21Plus;
      platforms = lib.platforms.linux;
      mainProgram = "upmpdcli";
    };
  });
in
upmpdcli