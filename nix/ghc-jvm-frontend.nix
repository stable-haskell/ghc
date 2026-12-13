# SPDX-License-Identifier: Apache-2.0
#
# Goal 0022 / ADR 0010: the JSTG v2 frontend.
#
# Built by the Goal 0020 oracle's own `ghc` against its own `ghc` library.
# `oracle` is the store path bound in artifacts/native-ghc/manifest.json,
# passed in through builtins.storePath (flake.nix). This derivation builds no
# GHC; if Nix ever tries to, the reference is wrong.
#
# The oracle's lib/settings names clang, ld, ar, ranlib, otool and
# install_name_tool by bare command name, so the build needs a C toolchain on
# PATH: stdenv, not stdenvNoCC.
{ lib, stdenv, oracle }:

stdenv.mkDerivation {
  pname = "ghc-jvm-frontend";
  version = "0.1";

  src = lib.fileset.toSource {
    root = ../frontend;
    fileset = ../frontend;
  };

  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    export HOME="$TMPDIR"
    # Bake the oracle's library directory into the binary, so the installed
    # frontend needs no --ghc-libdir flag and its closure keeps the oracle.
    printf '%s\n' \
      '-- SPDX-License-Identifier: Apache-2.0' \
      'module GhcJvm.Frontend.Paths (ghcLibdir) where' \
      'ghcLibdir :: Maybe FilePath' \
      'ghcLibdir = Just "${oracle}/lib"' \
      > src/GhcJvm/Frontend/Paths.hs
    # Link with -rtsopts (like upstream ghc-bin, which links
    # -rtsopts=all): both JVM drivers forward +RTS ... -RTS brackets
    # verbatim to the frontend, and without an rtsopts-linked RTS the
    # binary refuses every such argv at startup (``Most RTS options are
    # disabled``) where ghc compiles it -- e.g. testsuite rows passing
    # a harmless heap cap or a tiny-heap overflow cap.
    ${oracle}/bin/ghc -O1 -Wall -rtsopts -package ghc -package exceptions -isrc -iapp -outputdir build \
      -o ghc-jvm-frontend app/Main.hs
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -Dm755 ghc-jvm-frontend "$out/bin/ghc-jvm-frontend"
    runHook postInstall
  '';
}
