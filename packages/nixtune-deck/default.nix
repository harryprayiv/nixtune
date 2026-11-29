# nixtune-deck, the transition authority (src/main.rs says what it is),
# built with nixpkgs' Rust. It has no dependencies beyond the standard
# library, so Cargo.lock names only the crate itself and nothing is
# fetched.
#
# The tests run in the build, so a package that builds has passed them:
# the state machine against a pretend MPD over hundreds of random
# sessions (src/core/tests.rs), and the MPD worker against a pretend MPD
# on loopback, which the build sandbox allows.
{
  lib,
  rustPlatform,
}:
rustPlatform.buildRustPackage {
  pname = "nixtune-deck";
  version = "0.1.0";

  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./Cargo.toml
      ./Cargo.lock
      ./src
    ];
  };

  cargoLock.lockFile = ./Cargo.lock;

  meta = {
    description = "nixtune's transition authority: moves the level and changes what is audible";
    license = lib.licenses.agpl3Plus;
    mainProgram = "nixtune-deck";
    platforms = lib.platforms.linux;
  };
}