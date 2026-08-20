# SPDX-License-Identifier: Apache-2.0
# Offline cabal-install 3.17.0.1 from flake-locked cabal-src 01d053ac.
# Uses cabal-src bootstrap/linux-9.8.4.json with exe:alex and exe:hsc2hs
# removed (P-ALEX-TOOL). Pinned nixpkgs alex 3.5.4.2 is the Lexer.x tool;
# GHC 9.8.4 supplies hsc2hs. No VCS, no Hackage index refresh, no floating
# IOG devx action. Not a GHC Makefile patch. Does not rewrite Paths_*.
{
  lib,
  stdenv,
  fetchurl,
  cabal-src,
  bootstrapGhc,
  python3,
  pkg-config,
  zlib,
  alex,
}:

let
  hackage = import ./cabal-bootstrap-hackage.nix { inherit fetchurl; };
  bootstrapSources = stdenv.mkDerivation {
    name = "cabal-317-bootstrap-sources";
    nativeBuildInputs = [ python3 ];
    dontUnpack = true;
    buildCommand = ''
      mkdir -p work
      ${lib.concatStringsSep "\n" (
        lib.mapAttrsToList (name: src: ''
          cp ${src} work/${name}.tar.gz
        '') hackage.tarballs
      )}
      ${lib.concatStringsSep "\n" (
        lib.mapAttrsToList (name: src: ''
          cp ${src} work/${name}.cabal
        '') hackage.cabalFiles
      )}
      python3 ${../scripts/filter_cabal_bootstrap_plan.py} \
        ${cabal-src}/bootstrap/linux-9.8.4.json \
        work/plan-bootstrap.json
      cp ${cabal-src}/bootstrap/linux-9.8.4.json work/plan-bootstrap.original.json
      mkdir -p $out
      tar -czf $out/bootstrap-sources.tar.gz -C work .
    '';
  };
in
stdenv.mkDerivation {
  pname = "cabal-install";
  version = "3.17.0.1";
  src = cabal-src;

  nativeBuildInputs = [
    bootstrapGhc
    python3
    pkg-config
    alex
  ];
  buildInputs = [
    zlib
  ];

  dontConfigure = true;
  enableParallelBuilding = true;

  buildPhase = ''
    runHook preBuild
    export HOME="$TMPDIR"
    python3 bootstrap/bootstrap.py \
      --with-compiler ${bootstrapGhc}/bin/ghc \
      --bootstrap-sources ${bootstrapSources}/bootstrap-sources.tar.gz \
      --no-archive \
      -j $NIX_BUILD_CORES
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p $out/bin $out/share/cabal-install-317
    cp -a _build/bin/cabal $out/bin/cabal
    cp ${cabal-src}/bootstrap/linux-9.8.4.json $out/share/cabal-install-317/plan-bootstrap.json
    cat > $out/share/cabal-install-317/source.json <<EOF
    {
      "cabal_src_rev": "01d053ac98e93b24f2f93234f0dbf185c63f1a88",
      "cabal_src_nar_hash": "sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0=",
      "cabal_version": "3.17.0.1",
      "bootstrap_plan": "bootstrap/linux-9.8.4.json",
      "network": "disabled"
    }
    EOF
    runHook postInstall
  '';

  passthru = {
    bootstrapSources = bootstrapSources;
  };

  meta = {
    description = "Pinned cabal-install 3.17.0.1 from flake-locked cabal-src (offline bootstrap)";
    license = lib.licenses.bsd3;
    mainProgram = "cabal";
  };
}
