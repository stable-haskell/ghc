# SPDX-License-Identifier: Apache-2.0
# CI cache-hit path: make QUIET=1 DYNAMIC=0 USE_SYSTEM_CABAL=1, flake-locked
# SRPs, no stage0 cabal-install bootstrap, no floating IOG devx action.
# Makefile CABAL is flake cabal-install-317 (cabal-src 01d053ac / 3.17.0.1).
# Stage1 bind for CI index units: patch-cabal-projects.py injects hashed
# hpc-0.7.0.2.tar.gz, happy-lib-2.1.7.tar.gz, happy-2.1.7.tar.gz, and
# alex-3.5.4.0.tar.gz into cabal.project.stage1 packages:. Stage2 keeps
# URL pins happy-2.1.5 / alex-3.5.2.0. Empty 01-index remains a Makefile
# stamp only; it is not the package bind.
# Do not hardcode Nix store paths. Do not patch the GHC Makefile.
# GIT_COMMIT_ID is the ghc-boot Setup skip (P-GHCBOOT-GITENV): flake
# ghc-src.rev only, not a handwritten pin and not a binary bind.
# P-DET-STOREDIR E1: cabal wrapper rewrites --store-dir to
# $out/cabal-store/stageN. Makefile GHC1 still reads _build/stage1/store
# via a symlink.
# P-DET-BUILDDIR E2: wrapper also rewrites --builddir to $out/stageN.
# Cabal distStoreDirLayout is builddir/store; $out/stageN/store is a
# symlink onto the E1 cabal-store so GHC1 still resolves.
# P-DET-C-FILEMAP E3: wrapper injects
# -optc-ffile-prefix-map=${NIX_BUILD_TOP}=/build on cabal build.
# C compiler only.
# P-DET-HOST-GHC-FARM E4: wrapper materializes $out/e4-host-ghc/bin
# from realpath($out/cabal-store/stage1) tools. Host wrap ghc execs
# nix/optp_out_stable.py (P-DET-OPTP-OUT-STABLE, review e318414 MAY)
# which prepends -fobject-determinism and rewrites $out -optP paths.
# DX1 fwrite is removed. Do not add -I. / -iquote . Do not override
# host or build hc-pkg. Rev48: bootstrap ghc-9.8.4 wraps at
# $out/e4-bootstrap-ghc/bin with --no-object-determinism.
# C3: bootstrap wrap coerces GHC -jN→-j1 in optp ghc_argv_after_transform;
# cabal.project.common -j text remains (E5). P-DET-THREADS E5: THREADS=1
# and enableParallelBuilding = false. Do not add E6-E7.
# P-DET-OPTP-HSC2HS-DIAG (162700Z): optpHsc2hsDiagBuild exports
# GHC_JVM_OPTP_HSC2HS_DIAG=1 and a writable $out/hsc2hs-diag dir. Diagnostic
# only; off by default. No source-discovery / bare-i semantic change.
# P-DET-OPTP-CG-ARGV-CAPTURE (111000Z): optpCgArgvCaptureBuild exports
# GHC_JVM_OPTP_CG_ARGV_CAPTURE=1 and $out/cg-argv-capture. One-module
# stage1 Cabal ComponentsGraph post-rewrite argv/rsp only; off by default.
{
  lib,
  stdenv,
  fetchurl,
  ghc-src,
  ghcSrcRev,
  cabal-src,
  hsc2hs-src,
  hackage-security-src,
  hpc-bin-src,
  bootstrapGhc,
  cabalInstall317,
  autoconf,
  automake,
  libtool,
  pkg-config,
  python3,
  gmp,
  ncurses,
  zlib,
  optpHsc2hsDiagBuild ? false,
  optpCgArgvCaptureBuild ? false,
}:

assert builtins.match "[0-9a-f]{40}" ghcSrcRev != null;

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
  # Setup.hs lookupEnv skip; corroboration only. Identity is src + FODs.
  GIT_COMMIT_ID = ghcSrcRev;

  nativeBuildInputs = [
    bootstrapGhc
    cabalInstall317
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
  enableParallelBuilding = false;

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
    export GIT_COMMIT_ID=${ghcSrcRev}
    ${lib.optionalString optpHsc2hsDiagBuild ''
      export GHC_JVM_OPTP_HSC2HS_DIAG=1
      export GHC_JVM_OPTP_HSC2HS_DIAG_DIR="$out/hsc2hs-diag"
      mkdir -p "$GHC_JVM_OPTP_HSC2HS_DIAG_DIR"
    ''}
    ${lib.optionalString optpCgArgvCaptureBuild ''
      export GHC_JVM_OPTP_CG_ARGV_CAPTURE=1
      export GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR="$out/cg-argv-capture"
      mkdir -p "$GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR"
    ''}
    mkdir -p "$CABAL_DIR" _build/cabal/bin _build/packages/hackage.haskell.org
    # Ensure offline Cabal 3.17 never calls initSecureRepo / DNS lookup on hackage.haskell.org
    printf 'active-repositories: :none\n' > "$CABAL_DIR/config"
    # P-DET-STOREDIR E1: nonce-free Cabal store under $out. Symlink the
    # Makefile STORE_DIR so GHC1/STAGE1_PATH still resolve.
    mkdir -p "$out/cabal-store/stage1" "$out/cabal-store/stage2"
    mkdir -p _build/stage1 _build/stage2
    ln -sfn "$out/cabal-store/stage1" _build/stage1/store
    ln -sfn "$out/cabal-store/stage2" _build/stage2/store
    # P-DET-BUILDDIR E2: nonce-free Cabal --builddir under $out.
    # distStoreDirLayout = builddir/store; keep that on the E1 store.
    mkdir -p "$out/stage1" "$out/stage2"
    ln -sfn "$out/cabal-store/stage1" "$out/stage1/store"
    ln -sfn "$out/cabal-store/stage2" "$out/stage2/store"
    # CI cache-hit equivalent: cabal-install 3.17.0.1 at the Makefile CABAL path.
    cat > _build/cabal/bin/cabal <<EOF
    #!/bin/sh
    export GHC_JVM_CABAL=${cabalInstall317}/bin/cabal
    export GHC_JVM_OPTP_HELPER=${./optp_out_stable.py}
    export GHC_JVM_PATHS_OUT_PLACEHOLDER=${./paths_out_placeholder.py}
    export GHC_JVM_TOOL_PATHS_NORMALIZE=${./tool_paths_out_normalize.py}
    exec python3 ${./cabal-e1-storedir-wrapper.py} --offline "\$@"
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
      THREADS=1
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p $out/bin $out/share/native-ghc
    cp -a _build/dist/bin/ghc $out/bin/ghc
    # T17171a/b: ship a relocatable bin/runghc.  The inplace stage2
    # runghc wrapper execs a ghc-stage2 that does not exist in the
    # installed tree, so testsuite recipes deriving RUNGHC from
    # TEST_HC's bindir die with ".../runghc/ghc-stage2: No such file".
    # Resolve the sibling installed ghc (relocatable: no store path
    # baked in); the absolute $out fallback covers argv[0] lookups
    # without a slash.
    cat > $out/bin/runghc <<EOF
    #!/bin/sh
    # runghc for the ghc-jvm-native-oracle bindist (T17171a/b): run
    # scripts with the sibling installed ghc, never the inplace
    # ghc-stage2 the stage2 build tree references.
    case "\$0" in
      */*) bindir=\$(dirname "\$0");;
      *) bindir=".";;
    esac
    if [ -x "\$bindir/ghc" ]; then
      exec "\$bindir/ghc" --run "\$@"
    fi
    exec $out/bin/ghc --run "\$@"
    EOF
    chmod +x $out/bin/runghc
    # T14028: the installed compiler's settings reference
    # lib/../bin/ghc-iserv, which the bindist install leaves behind
    # (posix_spawnp: does not exist).  Install each iserv flavor the
    # build produced (vanilla/dyn/prof as built); missing flavors are
    # skipped so DYNAMIC=0-style builds keep working.
    for prog in ghc-iserv ghc-iserv-dyn ghc-iserv-prof; do
      if [ -e "_build/dist/bin/$prog" ]; then
        cp -a "_build/dist/bin/$prog" "$out/bin/$prog"
      fi
    done
    if [ -e _build/dist/lib ]; then
      mkdir -p $out/lib
      cp -a _build/dist/lib/. $out/lib/
    fi
    # w262 (job-1710): GHC -fllvm reads <libdir>/llvm-targets at
    # compile time (openFile ENOENT when absent), but the dist
    # install above does not ship llvm-targets/llvm-passes into
    # $out/lib alongside settings. Copy both from the pinned GHC
    # source root (falling back to any dist lib layout); fail the
    # build closed when neither exists so a broken LLVM oracle is
    # never installed silently. llc/opt are discovered by GHC on
    # PATH at -fllvm time (settings programs); callers preflight
    # them (run_linux9_stratified_perf.llvm_toolchain_gap).
    mkdir -p $out/lib
    for f in llvm-targets llvm-passes; do
      if [ -e "$PWD/$f" ]; then
        cp "$PWD/$f" $out/lib/$f
      elif [ -e "_build/dist/lib/$f" ]; then
        cp "_build/dist/lib/$f" $out/lib/$f
      else
        found=""
        for cand in _build/dist/lib/*/$f; do
          if [ -e "$cand" ]; then found="$cand"; break; fi
        done
        if [ -n "$found" ]; then
          cp "$found" $out/lib/$f
        else
          echo "native-ghc: $f not found in the pinned GHC source or dist install; refusing to install an oracle whose -fllvm backend cannot read \$out/lib/$f" >&2
          exit 1
        fi
      fi
    done
    # job-1714: GHC -fllvm drives its LLVM assembler step with C-driver flags
    # (-fPIC -x assembler -c); configure's fallback "llvm-as" fails on them,
    # so rewrite it to "gcc" when settings still records "llvm-as".
    if [ -e "$out/lib/settings" ]; then
      sed -i 's/("LLVM llvm-as command","llvm-as")/("LLVM llvm-as command","gcc")/g; s/("LLVM llvm-as command", "llvm-as")/("LLVM llvm-as command", "gcc")/g' "$out/lib/settings"
    fi
    cp ${cabalInstall317}/share/cabal-install-317/source.json $out/share/native-ghc/cabal-input.json
    cat > $out/share/native-ghc/source.json <<EOF
    {
      "ghc_src_rev": "${ghcSrcRev}",
      "ghc_src_nar_hash": "sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=",
      "cabal_tool": "cabal-install-317",
      "cabal_src_rev": "01d053ac98e93b24f2f93234f0dbf185c63f1a88",
      "cabal_version": "3.17.0.1",
      "network": "disabled"
    }
    EOF
    runHook postInstall
  '';

  passthru = {
    cabalInstall317 = cabalInstall317;
    hackageTarballs = tarballDir;
  };

  meta = {
    description = "Pinned Stable Haskell GHC 9.14 native oracle (CI cache-hit make path)";
    license = lib.licenses.bsd3;
  };
}
# T1 declared-out: self drvPath cannot be baked (finalAttrs infinite recursion;
# overrideAttrs binds a *different* drv's out). Runtime resolves via .drv parse
# after matching $out to Derive(out) or Nix makeFallbackPath scratch (Darwin
# --check). See nix/tool_paths_out_normalize.py.
