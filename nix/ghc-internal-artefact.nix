# SPDX-License-Identifier: Apache-2.0
#
# Goal 0026 (XUNIT remainder), NX-5 core: real ghc-internal JSTG packaging.
#
# One offline instantiation per GHC pin x platform runs a REAL GHC build:
# the pinned ghc-jvm-frontend compiles every ghc-internal module the
# installed build compiled (module list = the oracle's installed .hi
# files, enumerated at build time) with the traced XU-3 flag set, and
# $out/jstg carries one JSTG v2 document per module. $out/classes stays
# empty: JVM codegen over library JSTG is a later slice, not NX-5 core.
# Per-module ABI-hash manifests (M4) are likewise out of scope here:
# manifests/artefact.json records the module list and flag set, while
# jstg_abi/rts_abi stay null until the M4 schema revision.
#
# Flag trace (LINK-NOTE §4, from the pin, not guesses):
#   -O1                     Cabal NormalOptimisation -> ["-O"] -> -O1
#                           (Session.hs: missing number means 1)
#   -this-unit-id ghc-internal
#                           ghc-internal.cabal.in "magic" unit id
#   -DBIGNUM_NATIVE         +bignum-native (cabal.project.stage2.common)
#   -Wcompat -Wnoncanonical-monad-instances
#                           ghc-internal.cabal.in ghc-options (warning-only)
#   -XHaskell2010 -XNoImplicitPrelude
#                           ghc-internal.cabal.in:80-82 default-language /
#                           default-extensions (42 modules lack the pragma;
#                           without these, .hs-boot kinds mismatch)
# Mechanical wiring (paths, not STG shape): -i/-I for the pinned sources,
# the oracle build tree's generated sources (Prim.hs/PrimopWrappers.hs,
# which exist nowhere else) and generated headers, plus the rts include
# dir for MachDeps.h (mirrors the build-depends: rts include-dirs).
# hsc2hs is the oracle's own stage2 binary, the tool the installed build
# used for these same .hsc files. Never -fno-code (hook is stgToCmmHook;
# frontend exits 3 without documents) and never -j>1 (refused).
#
# Inputs (all pinned, --offline-clean):
#   - nixpkgs stdenv closure (flake input, locked in flake.lock);
#   - ghcPin: the flake ghc-src revision (40-hex), passed by the caller;
#   - ghcSrc: the flake ghc-src source tree (locked rev);
#   - frontend: the flake ghc-jvm-frontend output (Goal 0022 / ADR 0010);
#   - oracle: the Goal 0020 oracle store path (builtins.storePath of
#     artifacts/native-ghc/manifest.json nix_output_path, as in flake.nix).
# There is no fetcher and no network access.
#
# Determinism: the module list is sorted; JSTG documents embed no GHC
# uniques, and SrcLoc/HasCallStack literals carry relative src/... paths
# (the builder cds into the source tree, matching the installed build;
# no absolute store paths). The manifest is fixed content. Nix
# normalizes output mtimes, so two builds
# from the same inputs are byte-identical (verified by
# tests/nix-artefact/two_build_gate.py, including --rebuild).
#
# Standalone evaluation (offline; used by the gate until the governor
# wires a flake output at integration):
#   nix build --offline --impure --expr \
#     'let f = builtins.getFlake (toString ./.); \
#       pkgs = import f.inputs.nixpkgs { system = builtins.currentSystem; }; \
#      in pkgs.callPackage ./nix/ghc-internal-artefact.nix \
#        { ghcPin = f.inputs.ghc-src.rev; ghcSrc = f.inputs.ghc-src; \
#          frontend = f.packages.${builtins.currentSystem}.ghc-jvm-frontend; \
#          oracle = builtins.storePath (builtins.fromJSON \
#            (builtins.readFile ./artifacts/native-ghc/manifest.json)).nix_output_path; }'
# Governor flake wiring (integration-time suggestion, not this slice):
#   ghc-internal-artefact = pkgs.callPackage
#     ./nix/ghc-internal-artefact.nix { ghcPin = ghc-src.rev; inherit ghc-src; ... };
#
# Budget (re-measured 2026-10-01 at batch-5b close, aarch64-darwin, nix
# 2.35.2, two offline from-scratch builds, NX-CLOSEOUT run 3):
# wall=3344.6s (builds + hashing) peak_rss_child_bytes=205225984
# output_bytes=116397449 (files=269) nar=sha256-5MSi4VrHz2YWxjM5ZIwyIrEItsuRuJzKMcVMMIK4SKU=
# store path /nix/store/q1zsnaa0gl1dc6ihl264sj9mmz35w59y-ghc-internal-artefact-0.2
# (both builds) tree=a0794d063f6001dc08fde731c8533d4de601afe2adcfbf5451b071f749ae7585.
# Per-pass walls: build1=2085.0s (from scratch; prior output GC'd) build2=1259.6s
# (--rebuild). Prior line (2026-09-30: 116415057 B, nar sha256-Yyir…) is stale
# because the in-src-tree build change moved the output bytes; comment-only change
# here does not alter build actions, so the run-3 NAR stands for this tree.
# peak_rss_child_bytes is max RSS of direct nix-client children only
# (evaluator + client); daemon-side builder RSS is not captured.
{ lib, stdenv, ghcPin, ghcSrc, frontend, oracle }:

assert lib.assertMsg (builtins.match "[0-9a-f]{40}" ghcPin != null)
  "ghc-internal-artefact: ghcPin must be a 40-hex commit revision";

stdenv.mkDerivation {
  pname = "ghc-internal-artefact";
  version = "0.2";

  # No `src` to unpack: the pinned trees are referenced directly below,
  # which keeps them as opaque store inputs (no fetcher, offline-clean).
  dontUnpack = true;
  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    set -u
    fail() { echo "ghc-internal-artefact: $1" >&2; exit 1; }

    ghcLibs=( ${oracle}/lib/*/ghc-internal-*/GHC )
    [ "''${#ghcLibs[@]}" -eq 1 ] && [ -d "''${ghcLibs[0]}" ] \
      || fail "expected exactly one installed ghc-internal .hi tree, found: ''${ghcLibs[*]}"
    ghcLib="$(dirname "''${ghcLibs[0]}")"

    genBuilds=( ${oracle}/stage2/build/host/*/ghc-internal-*/build )
    [ "''${#genBuilds[@]}" -eq 1 ] && [ -f "''${genBuilds[0]}/GHC/Internal/Prim.hs" ] \
      || fail "expected exactly one oracle ghc-internal build dir with generated Prim.hs, found: ''${genBuilds[*]}"
    genBuild="''${genBuilds[0]}"

    rtsInc=""
    for cand in ${oracle}/lib/*/rts-*/include; do
      [ -f "$cand/MachDeps.h" ] && { rtsInc="$cand"; break; }
    done
    [ -n "$rtsInc" ] || fail "no rts include dir with MachDeps.h under ${oracle}/lib"

    hscBins=( ${oracle}/cabal-store/stage2/host/*/bin/hsc2hs )
    [ "''${#hscBins[@]}" -eq 1 ] && [ -x "''${hscBins[0]}" ] \
      || fail "expected exactly one stage2 hsc2hs, found: ''${hscBins[*]}"
    hscDir="$(dirname "''${hscBins[0]}")"

    libSrc="${ghcSrc}/libraries/ghc-internal"
    [ -f "$libSrc/ghc-internal.cabal.in" ] || fail "ghcSrc has no libraries/ghc-internal"

    # Ground-truth module set: what the installed build compiled.
    ( cd "$ghcLib" && find GHC -name '*.hi' ) \
      | sed -e 's|\.hi$||' -e 's|/|.|g' | sort -u > modules.txt
    [ -s modules.txt ] || fail "no installed .hi files under $ghcLib"
    mapfile -t MODS < modules.txt
    echo "ghc-internal-artefact: ''${#MODS[@]} modules from $ghcLib" >&2

    export HOME="$TMPDIR"
    export PATH="$hscDir:${oracle}/bin:$PATH"
    mkdir -p work/jstg obj
    # NX5-1: compile from inside the source tree so JSTG SrcLoc
    # literals carry relative src/... paths like the installed build.
    jstgOut="$PWD/work/jstg"
    objDir="$PWD/obj"
    ( cd "$libSrc" && ${frontend}/bin/ghc-jvm-frontend --jstg-out "$jstgOut" \
      -O1 -this-unit-id ghc-internal -DBIGNUM_NATIVE \
      -Wcompat -Wnoncanonical-monad-instances \
      -XHaskell2010 -XNoImplicitPrelude \
      -i"$genBuild" -isrc \
      -Iinclude -I"$genBuild/include" -I"$rtsInc" \
      -outputdir "$objDir" \
      "''${MODS[@]}" )

    docs=$(find work/jstg -name '*.jstg.json' | wc -l)
    [ "$docs" -eq "''${#MODS[@]}" ] \
      || fail "frontend wrote $docs documents for ''${#MODS[@]} modules"

    mkdir -p work/classes work/manifests
    cp modules.txt work/manifests/modules.txt
    cat > work/manifests/artefact.json <<ARTEFACT_EOF
    {
      "schema": "ghc-internal-artefact/0",
      "shell": false,
      "ghc_pin": "${ghcPin}",
      "ghc_source_profile": "stable-ghc-9.14",
      "platform": "${stdenv.hostPlatform.system}",
      "jvm_version": "25",
      "machine_model": "64-bit",
      "jstg_abi": null,
      "rts_abi": null,
      "jstg_unit": "ghc-internal",
      "jstg_modules": $docs,
      "jstg_flags": ["-O1", "-this-unit-id ghc-internal", "-DBIGNUM_NATIVE", "-Wcompat", "-Wnoncanonical-monad-instances", "-XHaskell2010", "-XNoImplicitPrelude"],
      "notes": "NX-5 core (Goal 0026): real frontend build of every installed ghc-internal module at the traced XU-3 flag set. classes/ is empty (JVM codegen is a later slice); jstg_abi/rts_abi unassigned until the M4 schema revision."
    }
    ARTEFACT_EOF
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    cp -a work/jstg work/classes work/manifests "$out/"
    runHook postInstall
  '';

  passthru = {
    inherit ghcPin;
    artefactShell = false;
  };

  meta = with lib; {
    description = "Prebuilt ghc-internal JSTG artefact (Goal 0026 NX-5 core: real frontend build at XU-3 flags)";
    license = licenses.asl20;
    platforms = platforms.all;
  };
}
