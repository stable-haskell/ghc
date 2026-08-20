# SPDX-License-Identifier: Apache-2.0
# Offline native GHC oracle compiler from pinned stable-haskell/ghc.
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

  GIT_COMMIT_ID = "2c2ebfa8a18a017f023d3681efc98e6731281abd";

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
    mkdir -p "$CABAL_DIR"
    cat > "$TMPDIR/cabal-offline" <<EOF
    #!/bin/sh
    exec ${cabal-install}/bin/cabal --offline "\$@"
    EOF
    chmod +x "$TMPDIR/cabal-offline"
    make \
      GHC0=${bootstrapGhc}/bin/ghc \
      CABAL0="$TMPDIR/cabal-offline" \
      THREADS=$NIX_BUILD_CORES \
      all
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
    description = "Pinned Stable Haskell GHC 9.14 native oracle compiler (Goal 0020)";
    license = lib.licenses.bsd3;
  };
}
