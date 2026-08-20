# SPDX-License-Identifier: Apache-2.0
# CI cache-hit path: make QUIET=1 DYNAMIC=0 USE_SYSTEM_CABAL=1, flake-locked
# SRPs, no stage0 cabal-install bootstrap, no floating IOG devx action.
{
  lib,
  stdenv,
  fetchurl,
  ghc-src,
  cabal-src,
  hsc2hs-src,
  hackage-security-src,
  hpc-bin-src,
  bootstrapGhc,
  cabal-install,
  autoconf,
  automake,
  libtool,
  pkg-config,
  python3,
  gmp,
  ncurses,
  zlib,
}:

let
  tarballs = import ./hackage-tarballs.nix { inherit fetchurl; };
  tarballDir = stdenv.mkDerivation {
    name = "ghc-hackage-offline-tarballs";
    dontUnpack = true;
    buildCommand = ''
      mkdir -p $out
      ${lib.concatStringsSep "\n" (
        lib.mapAttrsToList (name: src: ''
          cp ${src} $out/${name}.tar.gz
        '') tarballs
      )}
    '';
  };
in
stdenv.mkDerivation {
  pname = "ghc-jvm-native-oracle";
  version = "9.14";
  src = ghc-src;

  nativeBuildInputs = [
    bootstrapGhc
    cabal-install
    autoconf
    automake
    libtool
    pkg-config
    python3
  ];
  buildInputs = [
    gmp
    ncurses
    zlib
  ];

  dontConfigure = true;
  enableParallelBuilding = true;

  postPatch = ''
    python3 ${./patch-cabal-projects.py} \
      --cabal-src ${cabal-src} \
      --hsc2hs-src ${hsc2hs-src} \
      --hackage-security-src ${hackage-security-src} \
      --hpc-bin-src ${hpc-bin-src} \
      --tarball-dir ${tarballDir} \
      --root "$PWD"
  '';

  buildPhase = ''
    runHook preBuild
    export HOME="$TMPDIR"
    export CABAL_DIR="$TMPDIR/cabal-home"
    mkdir -p "$CABAL_DIR" _build/cabal/bin _build/packages/hackage.haskell.org
    # CI cache-hit equivalent: system cabal at the Makefile CABAL path.
    cat > _build/cabal/bin/cabal <<EOF
    #!/bin/sh
    exec ${cabal-install}/bin/cabal --offline "\$@"
    EOF
    chmod +x _build/cabal/bin/cabal
    # Satisfy Makefile 'hackage' order-only prereq without cabal update.
    python3 -c 'import tarfile; tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()'
    # stable-cabal does not touch the stamp when USE_SYSTEM_CABAL=1.
    touch _build/.stamp-stage0
    make \
      QUIET=1 \
      DYNAMIC=0 \
      USE_SYSTEM_CABAL=1 \
      GHC0=${bootstrapGhc}/bin/ghc \
      CABAL0=_build/cabal/bin/cabal \
      THREADS=$NIX_BUILD_CORES
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p $out/bin
    cp -a _build/dist/bin/ghc $out/bin/ghc
    if [ -e _build/dist/lib ]; then
      mkdir -p $out/lib
      cp -a _build/dist/lib/. $out/lib/
    fi
    runHook postInstall
  '';

  meta = {
    description = "Pinned Stable Haskell GHC 9.14 native oracle (CI cache-hit make path)";
    license = lib.licenses.bsd3;
  };
}
