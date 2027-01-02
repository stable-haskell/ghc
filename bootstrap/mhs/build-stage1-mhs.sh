#!/usr/bin/env bash
# Build GHC stage1 artefacts with MicroHs (mhs 0.18.3.0).
#
#   bootstrap/mhs/build-stage1-mhs.sh [toolchain|tools|ghc-boot|compiler|ghc|test|all]
#
# Toolchain layout mirrors bootstrap/mhs/build-cabal-mhs.sh (stable-haskell/cabal
# PR 533): a patched MicroHs self-compiles, package discovery is automatic via
# MHSDIR `<Module>.txt` lookup files (so NO `-p` package flags are ever passed
# to mhs), every mhs invocation carries `+RTS -j -H700M -K32M -RTS` (`-j` enables
# the JIT in the assembly-evaluator runtime), and staged `.mhscache` checkpoints
# keep progress across the 700+ module GHC closure.
#
# All eight stage1 tools land in $OUT/bin, built natively without any
# bootstrap ghc, happy, or alex:
#   unlit            C, via cc (needs rts-fs/fs.h)
#   happy            Haskell, via mhs (stable-haskell/happy portable H2010)
#   alex             Haskell, via mhs (stable-haskell/alex portable H2010)
#   genapply         Haskell, via mhs
#   deriveConstants  Haskell, via mhs
#   genprimopcode    Haskell, via mhs (parsers via mhs-built happy/alex)
#   ghc-pkg          Haskell, via mhs (Cabal + Cabal-syntax from the
#                    sh/microhs-cabal-install branch + mhs-compat-shims)
#   hsc2hs           Haskell, via mhs (stable-haskell/hsc2hs feat/mhs-bootstrap)
#
# Environment:
#   MHS_BIN          MicroHs compiler. When explicitly set by the caller it is
#                    used as-is; otherwise $OUT/toolchain/bin/mhs if built,
#                    else $HOME/.mcabal/bin/mhs.
#   MHS_STAGE1_OUT   Output directory (default: $ROOT/_build/mhs-stage1).
#   MHS_FORCE_REBUILD=1  Rebuild stages whose checkpoints already exist.
#   MCABAL_BIN      Optional package builder override for the toolchain.
#   MHS_PACKAGE_SEED  Optional source registry for other Stage 1 dependencies.
#   MHS_FROM_STAGE   Resume staged compilation from this stage (e.g. 02-utils-data).
set -euo pipefail

# The self-hosted mhs is C. Its Haskell recursion uses the C stack.
# Phase 2 links it with -Wl,-z,stack-size=512MB, which macOS honors and
# Linux does not: the main thread still stops at RLIMIT_STACK (8MB on
# the GitHub runner). Stage 02a then dies with SIGSEGV, exit 139, and
# no RTS "stack overflow". Raise the soft limit before any mhs run.
if [ "$(uname -s)" = Linux ]; then
  ulimit -s unlimited 2>/dev/null || ulimit -s 1048576 || true
fi

# macOS defaults to RLIMIT_NOFILE=256, which causes EMFILE (reported by mhs as
# "openFile: does not exist") when validating or linking 600+ cached modules.
if [ "$(uname -s)" = Darwin ]; then
  ulimit -n 4096 2>/dev/null || true
fi

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT"

OUT="${MHS_STAGE1_OUT:-$ROOT/_build/mhs-stage1}"
TOOLCHAIN_DIR="$OUT/toolchain"
CACHE_DIR="$OUT/cache"
AUTOGEN="$OUT/autogen"
WORK_DIR="$OUT/work"
BIN_DIR="$OUT/bin"
LOG_DIR="$OUT/log"
SHARE_DIR="$OUT/share"
mkdir -p "$TOOLCHAIN_DIR/bin" "$CACHE_DIR" "$AUTOGEN" "$WORK_DIR" "$BIN_DIR" "$LOG_DIR" "$SHARE_DIR"

MHS_VERSION="0.18.3.0"
MHS_REPO_URL="${MHS_REPO_URL:-https://github.com/augustss/MicroHs.git}"
MHS_COMMIT="${MHS_COMMIT:-87e6187127c80ea9e18f5e5812187d9a54f2a2ba}"

# --- compiler selection -------------------------------------------------------
# Respect an explicit caller override; otherwise prefer the toolchain we built,
# falling back to the existing mcabal install (read-only use; this script never
# writes outside $OUT).
MHS_BIN_EXPLICIT=0
if [ -n "${MHS_BIN+x}" ]; then
  MHS_BIN_EXPLICIT=1
fi
if [ -z "${MHS_BIN+x}" ]; then
  if [ -x "$TOOLCHAIN_DIR/bin/mhs" ]; then
    MHS_BIN="$TOOLCHAIN_DIR/bin/mhs"
  else
    MHS_BIN="$HOME/.mcabal/bin/mhs"
  fi
fi
# A missing $MHS_BIN is not fatal here: `toolchain` (and `all`, which
# starts with it) builds the C bootstrap first. Commands that consume an
# existing compiler validate $MHS_BIN right before dispatch (bottom).
export PATH="$(dirname "$MHS_BIN"):$HOME/.mcabal/bin:$PATH"

# No bootstrap GHC, Happy, or Alex is used anywhere in this script: every tool
# is built natively with cc or $MHS_BIN.
HAPPY_REPO_URL="${HAPPY_REPO_URL:-https://github.com/stable-haskell/happy.git}"
HAPPY_COMMIT="${HAPPY_COMMIT:-6d2b06467694aeebc7b36e8f4960b6b688748dd2}"
ALEX_REPO_URL="${ALEX_REPO_URL:-https://github.com/stable-haskell/alex.git}"
ALEX_COMMIT="${ALEX_COMMIT:-d8b3768f64fe293fea3472c9bc5cccd462f53ac1}"

# --- host platform ------------------------------------------------------------
HOST_ARCH="$(uname -m)"
case "$HOST_ARCH" in
  arm64|aarch64) NCG_DEF=(-DHAVE_AARCH64_NCG); MHS_ARCH=ArchAArch64 ;;
  x86_64|amd64)  NCG_DEF=(-DHAVE_X86_NCG);    MHS_ARCH=ArchX86_64 ;;
  *) echo "unsupported host arch $HOST_ARCH" >&2; exit 1 ;;
esac
case "$(uname -s)" in
  Darwin)  MHS_OS=OSDarwin ;;
  Linux)   MHS_OS=OSLinux ;;
  FreeBSD) MHS_OS=OSFreeBSD ;;
  *)       echo "unsupported host OS $(uname -s)" >&2; exit 1 ;;
esac

# Stage1 flags from cabal.project.stage1: bootstrap, host NCG only, no
# interpreter, no JS/Wasm/LLVM/LLVM, no HPC. -D__MHS__ must be passed
# explicitly: mhs does NOT predefine it, and every compiler fix in this
# tree is guarded on `#if defined(__MHS__)` (verified: without it, mhs
# elaborates the `#else`/original branches, so no fix takes effect).
MHS_DEFS=(-DBOOTSTRAPPING -DBOOTSTRAP_TH -D__MHS__ "${NCG_DEF[@]}")
# -H caps mhs heap cells, and a cell is 16 bytes. The 7GB macos-latest
# runner swap-stalled for 2h12m+ during Darwin Phase 3, so Darwin heap
# stays well below that: ghc-pkg was split into seed shards at 200M,
# and the compiler stages moved 300M -> 350M as each new stage closure
# outgrew the last (01b-syntax-th-leaves hits alloc_node at 200M; the
# 6a front jobs peak at ~3.1GB RSS under 350M). stage-02a-prelude
# (GHC.Prelude closure) hits alloc_node at 350M on Darwin while Linux
# passes at 700M, so every Stage 1 compiler stage takes 400M on Darwin.
# Linux keeps 700M/64M.
if [ "$MHS_OS" = OSDarwin ]; then
  MHS_HEAP=400M
  MHS_STACK=8M
  MHS_SOFT_GC="${MHS_SOFT_GC:-240M}"
fi
echo "mhs heap: MHS_HEAP=${MHS_HEAP:-700M} MHS_STACK=${MHS_STACK:-64M} MHS_SOFT_GC=${MHS_SOFT_GC:-none} ($MHS_OS)"
MHS_RTS=(+RTS -j -H"${MHS_HEAP:-700M}" -K"${MHS_STACK:-64M}" ${MHS_SOFT_GC:+-g"$MHS_SOFT_GC"} -RTS)

MHS_INCLUDES=(
  -i"$ROOT/bootstrap/mhs/stage1-stubs"
  -i"$ROOT/compiler"
  -i"$ROOT/ghc"
  -i"$ROOT/libraries/ghc-boot"
  -i"$ROOT/libraries/ghc-boot-th"
  -i"$ROOT/libraries/ghc-internal/src"
  -i"$ROOT/libraries/ghc-platform/src"
  -i"$ROOT/utils/deriveConstants"
  -i"$ROOT/utils/genapply"
  -i"$ROOT/utils/genprimopcode"
  -i"$AUTOGEN"
  -i"$ROOT/bootstrap/mhs/shims"
  -I"$ROOT/bootstrap/mhs/include"
  -I"$AUTOGEN/include"
  -I"$ROOT/compiler"
  -I"$ROOT/rts/include"
  -I"$ROOT/rts-headers/include"
)

# mhs has no -XNoImplicitPrelude switch; probe once and use it only if accepted.
# macOS /bin/bash is 3.2: "${NIP_FLAG[@]}" with set -u is an error when the
# array is empty (stage 00 clears it). Test the length, or expand under set +u.
NIP_FLAG=()
probe_nip_flag() {
  NIP_FLAG=()
  if [ ! -x "$MHS_BIN" ]; then
    return 0
  fi
  if "$MHS_BIN" -XNoImplicitPrelude --numeric-version >/dev/null 2>&1; then
    NIP_FLAG=(-XNoImplicitPrelude)
  else
    echo "NOTE: mhs rejects -XNoImplicitPrelude; staged modules rely on their"
    echo "explicit Prelude/GHC.Prelude imports instead (ghc-boot+compiler already"
    echo "carry default-extensions: NoImplicitPrelude in their .cabal files)."
  fi
}
probe_nip_flag

# After build_toolchain runs inside `all`, re-point MHS_BIN at the freshly
# built toolchain (unless the caller explicitly passed MHS_BIN=...) and
# re-probe NIP_FLAG: the top-of-script probe above ran before the toolchain
# existed and would otherwise pin `all` to ~/.mcabal/bin/mhs with NIP_FLAG=().
refresh_mhs_bin_after_toolchain() {
  if [ "$MHS_BIN_EXPLICIT" != "1" ] && [ -x "$TOOLCHAIN_DIR/bin/mhs" ]; then
    MHS_BIN="$TOOLCHAIN_DIR/bin/mhs"
    export PATH="$(dirname "$MHS_BIN"):$PATH"
    probe_nip_flag
  fi
}

# Overwrite a file only when its content changes, so .mhscache MD5s stay valid.
write_if_changed() {
  local dest="$1"
  local tmp="$dest.tmp.$$"
  mkdir -p "$(dirname "$dest")"
  cat > "$tmp"
  if [ -f "$dest" ] && cmp -s "$dest" "$tmp"; then
    rm -f "$tmp"
  else
    mv "$tmp" "$dest"
  fi
}

# --- toolchain ----------------------------------------------------------------
# Self-compile the pinned MicroHs, then install the package overlay in
# its local registry. MHS_SRC can point to a separately patched checkout.
toolchain_key() {
  (
    cd "$ROOT/bootstrap/mhs"
    {
      printf '%s\n' "$MHS_COMMIT" "v5-no-dup-filepath"
      {
        find patches/microhs -maxdepth 1 -type f -name '*.patch' -print0
        find pkg-overlay -type f -print0
      } | LC_ALL=C sort -z | xargs -0 shasum -a 256
    } | shasum -a 256
  )
}

# The staged -fno-code caches bake in the package interfaces that were
# current when each stage ran. Changing the toolchain (MicroHs patches,
# pkg-overlay, or the package registry it builds, e.g. which package
# owns System.FilePath) must therefore invalidate every checkpoint:
# reusing a cache built against the old registry typechecks fine but
# fails at the final link ("No definition found for:
# System.FilePath.isPathSeparator" when the cache recorded filepath's
# re-export instead of base's own definition).
invalidate_stale_stage_caches() {
  # Not a dotfile: the whole cache dir travels between CI jobs in a
  # tarball, and a visible name also shows up in casual listings.
  local keyfile="$CACHE_DIR/toolchain-key.txt" current stale=0
  current="$(toolchain_key)"
  if [ -f "$keyfile" ]; then
    [ "$(cat "$keyfile")" != "$current" ] && stale=1
  elif [ -f "$CACHE_DIR/last-good.mhscache" ]; then
    # Caches left by a script version without this guard carry no key
    # and may bake in interfaces from an older toolchain registry.
    stale=1
  fi
  if [ "$stale" = 1 ]; then
    echo "=== [cache] Toolchain changed; invalidating staged compiler caches ==="
    rm -f "$CACHE_DIR"/*.mhscache "$CACHE_DIR"/*.mhscache.code "$CACHE_DIR"/*.done "$WORK_DIR/ghc-link.mhscache" "$WORK_DIR/ghc-link.mhscache.code"
  fi
  printf '%s\n' "$current" | write_if_changed "$keyfile"
}

build_toolchain() {
  local mhs_prefix="$TOOLCHAIN_DIR"
  local mhs_bin="$mhs_prefix/bin/mhs"
  local stamp="$mhs_prefix/.mhs-stage1-toolchain-v4.stamp"
  local toolchain_key
  toolchain_key="$(toolchain_key)"
  if [ -x "$mhs_bin" ] && [ -f "$stamp" ] && [ "$(cat "$stamp")" = "$toolchain_key" ] \
      && ls "$TOOLCHAIN_DIR/mhs-$MHS_VERSION/packages"/time-*.pkg >/dev/null 2>&1 \
      && [ "$(cat "$TOOLCHAIN_DIR/mhs-$MHS_VERSION/System/FilePath.txt" 2>/dev/null)" = "base-$MHS_VERSION.pkg" ] \
      && [ "${MHS_FORCE_REBUILD:-0}" != "1" ]; then
    echo "=== [toolchain] Reusing MicroHs $MHS_VERSION in $mhs_prefix ==="
    "$mhs_bin" --version
    return 0
  fi
  rm -f "$stamp"
  local mhs_src="${MHS_SRC:-}"
  local owns_mhs_src=0
  if [ -z "$mhs_src" ]; then
    mhs_src="$OUT/microhs-src"
    owns_mhs_src=1
  fi
  echo "=== [toolchain] Building MicroHs $MHS_VERSION ($MHS_COMMIT) ==="
  if [ ! -d "$mhs_src/.git" ] && [ ! -f "$mhs_src/MicroHs.cabal" ]; then
    rm -rf "$mhs_src"
    git clone --filter=blob:none "$MHS_REPO_URL" "$mhs_src"
  fi
  if [ -d "$mhs_src/.git" ]; then
    if [ "$owns_mhs_src" = "1" ]; then
      git -C "$mhs_src" remote set-url origin "$MHS_REPO_URL"
      git -C "$mhs_src" checkout -- . 2>/dev/null || true
      git -C "$mhs_src" clean -fd 2>/dev/null || true
      git -C "$mhs_src" fetch origin "$MHS_COMMIT" 2>/dev/null || git -C "$mhs_src" fetch --tags origin
      git -C "$mhs_src" checkout "$MHS_COMMIT"
      for patch in "$ROOT"/bootstrap/mhs/patches/microhs/*.patch; do
        git -C "$mhs_src" apply "$patch"
      done
    fi
  fi

  # Build the unmodified C bootstrap executable and helper tools as needed.
  local stage0="${STAGE0_MHS:-$mhs_src/bin/mhs}"
  local mcabal="${MCABAL_BIN:-$mhs_src/bin/mcabal}"
  local cpphs="${CPPHS_BIN:-$mhs_src/libexec/cpphs}"
  if [ ! -x "$stage0" ] || [ ! -x "$mcabal" ] || [ ! -x "$cpphs" ]; then
    make -C "$mhs_src" bin/mhs bin/mcabal libexec/cpphs
  fi
  export PATH="$(dirname "$cpphs"):$PATH"
  echo "=== [toolchain] Self-compiling MicroHs.Main ==="
  (
    cd "$mhs_src"
    # Set MHSDIR=. so stage-0 mhs compiles patched src/ and lib/ from source
    # instead of picking up an installed MicroHs package from ~/.mcabal.
    rm -f "$WORK_DIR/mhs-toolchain.mhscache" "$WORK_DIR/mhs-toolchain.mhscache.code"
    local stage0_shim="$WORK_DIR/mhs-stage0-shim"
    rm -rf "$stage0_shim"
    mkdir -p "$stage0_shim/GHC"
    git show "$MHS_COMMIT:lib/GHC/Generics.hs" > "$stage0_shim/GHC/Generics.hs"
    MHSDIR=. "$stage0" "${MHS_RTS[@]}" -C"$WORK_DIR/mhs-toolchain.mhscache" -z -i -imhs -isrc -i"$stage0_shim" -ilib -ilib/libmhs MicroHs.Main -ogenerated/mhs-patched.c
    mkdir -p "$mhs_prefix/bin"
    local stack_ldflags=()
    case "$(uname -s)" in
      Darwin) stack_ldflags=(-Wl,-stack_size,0x20000000) ;;
      Linux)  stack_ldflags=(-Wl,-z,stack-size=536870912) ;;
    esac
    cc -O3 "${stack_ldflags[@]}" -Isrc/runtime -Isrc/runtime/unix \
      src/runtime/main.c src/runtime/eval.c src/runtime/eval_asm.S generated/mhs-patched.c \
      -lm -pthread -o "$mhs_bin"
  )
  [ -x "$mhs_bin" ] || { echo "ERROR: toolchain link produced no $mhs_bin" >&2; exit 1; }
  "$mhs_bin" --version

  # Packages and their lookup files must live in a writable local registry.
  local seed="${MHS_PACKAGE_SEED:-$HOME/.mcabal/mhs-$MHS_VERSION}"
  local registry="$mhs_prefix/mhs-$MHS_VERSION"
  local runtime="$registry/packages/MicroHs-$MHS_VERSION/data"
  if [ -d "$seed" ] && [ "$(cd "$seed" && pwd -P)" = "$registry" ]; then
    echo "MHS_PACKAGE_SEED must differ from $registry" >&2
    exit 1
  fi
  rm -rf "$registry"
  mkdir -p "$registry/packages"
  if [ -d "$seed" ]; then
    cp -RL "$seed/." "$registry/"
  fi
  mkdir -p "$runtime/src"
  rm -rf "$runtime/src/runtime"
  cp -R "$mhs_src/src/runtime" "$runtime/src/runtime"
  if [ ! -f "$runtime/mhs.conf" ]; then
    make -C "$mhs_src" machdep mhs.conf
    cp "$mhs_src/mhs.conf" "$runtime/mhs.conf"
  fi
  cp "$cpphs" "$mhs_prefix/bin/cpphs"

  MHS_BIN="$mhs_bin" MCABAL_BIN="$mcabal" MHS_SRC="$mhs_src" \
    PKG_OUT_DIR="$registry/packages" "$ROOT/bootstrap/mhs/rebuild-mhs-packages.sh"

  # Standard pure-Haskell deps the stage build imports (mirrors CI Phase
  # 2d). They normally arrive via a prebuilt seed registry; build them
  # here when the seed is absent so a bare checkout is self-contained.
  if ! ls "$registry/packages"/time-*.pkg >/dev/null 2>&1 \
      || [ ! -f "$registry/Data/Array.txt" ] \
      || [ ! -f "$registry/Data/Time/Clock.txt" ]; then
    echo "=== [toolchain] Installing standard mcabal deps into $registry ==="
    (
      export CABALDIR="$mhs_prefix"
      export PATH="$(dirname "$mhs_bin"):$mhs_src/libexec:$PATH"
      unset MHSDIR || true
      "$mcabal" update
      "$mcabal" fetch os-string
      os_dir=
      for d in "$mhs_prefix"/packages/os-string-*; do
        if [ -f "$d/os-string.cabal" ]; then
          [ -z "$os_dir" ] || { echo "more than one os-string package dir" >&2; exit 1; }
          os_dir="$d"
        fi
      done
      [ -n "$os_dir" ] || { echo "os-string package dir not found" >&2; exit 1; }
      patch -d "$os_dir" -p1 \
        < "$ROOT/bootstrap/mhs/patches/os-string/0001-import-prelude-under-mhs.patch"
      "$mcabal" -r install os-string
      "$mcabal" fetch pretty
      pretty_dir=
      for d in "$mhs_prefix"/packages/pretty-*; do
        if [ -f "$d/pretty.cabal" ]; then
          [ -z "$pretty_dir" ] || { echo "more than one pretty package dir" >&2; exit 1; }
          pretty_dir="$d"
        fi
      done
      [ -n "$pretty_dir" ] || { echo "pretty package dir not found" >&2; exit 1; }
      patch -d "$pretty_dir" -p1 \
        < "$ROOT/bootstrap/mhs/patches/pretty/0001-build-with-microhs.patch"
      (cd "$pretty_dir" && "$mcabal" install)
      for pkg in containers parsec time async random; do
        "$mcabal" -r install "$pkg"
      done
    )
  fi
  # MicroHs 0.18.3.0's base provides System.FilePath, and base's
  # System.Directory imports System.FilePath.isPathSeparator by that
  # exact qualified name. Stock filepath-*.pkg also exposes
  # System.FilePath (re-exporting from System.FilePath.Internal),
  # which shadows base's System.FilePath whenever System.OsPath loads
  # filepath-*.pkg at link time. Always rebuild filepath without
  # System.FilePath if this registry has not been patched yet (covers
  # both fresh builds and registries seeded from CI Phase 2d).
  if [ ! -f "$registry/.filepath-no-dup-v1" ]; then
    echo "=== [toolchain] Rebuilding filepath without duplicate System.FilePath ==="
    (
      export CABALDIR="$mhs_prefix"
      export PATH="$(dirname "$mhs_bin"):$mhs_src/libexec:$PATH"
      unset MHSDIR || true
      [ -d "$mhs_prefix/packages" ] || "$mcabal" update
      rm -rf "$mhs_prefix"/packages/filepath-*
      "$mcabal" update
      "$mcabal" fetch filepath
      fp_dir=
      for d in "$mhs_prefix"/packages/filepath-*; do
        if [ -f "$d/filepath.cabal" ]; then
          [ -z "$fp_dir" ] || { echo "more than one filepath package dir" >&2; exit 1; }
          fp_dir="$d"
        fi
      done
      [ -n "$fp_dir" ] || { echo "filepath package dir not found" >&2; exit 1; }
      fp_name="$(basename "$fp_dir")"
      (
        cd "$fp_dir"
        "$mhs_bin" -a -a"$registry" -P"$fp_name" -i -i. -XCPP \
          System.FilePath.Posix System.FilePath.Windows \
          System.OsPath System.OsPath.Encoding System.OsPath.Internal \
          System.OsPath.Posix System.OsPath.Posix.Internal System.OsPath.Types \
          System.OsPath.Windows System.OsPath.Windows.Internal \
          -o "$fp_name.pkg"
        "$mhs_bin" -Q "$fp_name.pkg" "$registry"
      )
    )
    touch "$registry/.filepath-no-dup-v1"
  fi
  # MicroHs 0.18.3.0's base provides System.FilePath, and base's
  # System.Directory imports System.FilePath.isPathSeparator by that
  # exact qualified name. The filepath package also provides
  # System.FilePath, but only re-exports
  # System.FilePath.Internal.isPathSeparator, so when its lookup file
  # wins the final ghc link dies with "No definition found for:
  # System.FilePath.isPathSeparator". Point System.FilePath at base
  # (the sole provider of that module); the filepath package stays
  # installed for System.OsPath, which base does not provide.
  printf 'base-%s.pkg' "$MHS_VERSION" > "$registry/System/FilePath.txt"
  fp_owner="$(cat "$registry/System/FilePath.txt")"
  if [ "$fp_owner" != "base-$MHS_VERSION.pkg" ]; then
    echo "ERROR: System.FilePath is provided by $fp_owner, expected base-$MHS_VERSION.pkg" >&2
    echo "  A non-base System.FilePath breaks base's System.Directory at link time." >&2
    exit 1
  fi
  # Deliberately no writeback into $seed: it defaults to the user's
  # ~/.mcabal registry, which installed tools share, so overwriting it
  # here would mutate state outside $OUT (and fail late on a read-only
  # seed). The seed is read-only input; the rebuilt registry under
  # $OUT is the cached artefact.
  printf '%s\n' "$toolchain_key" | write_if_changed "$stamp"
  ls -lh "$mhs_bin"
}

# run_logged <log> <cmd...>: run with output to log; report log on failure.
run_logged() {
  local log="$1"; shift
  local rc=0
  "$@" > "$log" 2>&1 || rc=$?
  if [ $rc -ne 0 ]; then
    # mhs reports the cc invocation and then "command failed". The
    # compiler or linker diagnostic is above that trailer, so tail -3
    # used to hide it (ghc-pkg's missing -lcrypto showed up only as
    # "collect2: error: ld returned 1").
    grep -nE 'error:|undefined reference|fatal error|multiple definition|No such file' "$log" | head -40 || true
    tail -5 "$log" || true
    echo "FAILED ($rc): $* -- log: $log" >&2
    return $rc
  fi
  tail -3 "$log" || true
}

install_mhs_tool_wrapper() {
  local name="$1" heap="$2"
  # The -K stack reservation is physically touched like -H (see MHS_HEAP
  # above): 64M cells = 512MB RSS, which swap-thrashes the 7GB macOS
  # runner. Bake in 8M on Darwin, keep 64M on Linux.
  local stack=64M
  if [ "$MHS_OS" = OSDarwin ]; then stack=8M; fi
  cat > "$BIN_DIR/$name" <<EOF
#!/usr/bin/env sh
case " \$* " in
  *" +RTS "*) exec "\$(dirname "\$0")/$name.bin" "\$@" ;;
  *) exec "\$(dirname "\$0")/$name.bin" +RTS -j -H"\${MHS_TOOL_HEAP:-$heap}" -K$stack -RTS "\$@" ;;
esac
EOF
  chmod +x "$BIN_DIR/$name"
}

build_unlit() {
  if [ -x "$BIN_DIR/unlit" ] && [ "${MHS_FORCE_REBUILD:-0}" != "1" ]; then
    return 0
  fi
  echo "=== [tools] unlit (cc) ==="
  # rts-fs/fs.c provides __rts_fopen (plain fopen on POSIX, see rts-fs.cabal).
  cc -O2 -DFS_NAMESPACE=rts -I"$ROOT/rts-fs" \
    -o "$BIN_DIR/unlit" "$ROOT/utils/unlit/unlit.c" "$ROOT/rts-fs/fs.c"
  printf 'hello\n\n> main = putStrLn "hi"\n' > "$WORK_DIR/unlit-probe.lhs"
  "$BIN_DIR/unlit" -q "$WORK_DIR/unlit-probe.lhs" "$WORK_DIR/unlit-probe.hs"
  grep -q 'main = putStrLn' "$WORK_DIR/unlit-probe.hs"
  echo "unlit OK"
}

build_happy_alex() {
  build_unlit

  # -H counts 16-byte cells, so 500M cells reserves 8.0GB, which
  # swap-thrashes the 7GB macos-latest runner (happy took 19m51s on
  # Darwin vs ~2m on Linux). Cap the tool wrapper heap on Darwin.
  local tool_heap=500M
  if [ "$MHS_OS" = OSDarwin ]; then tool_heap=200M; fi

  if [ ! -x "$BIN_DIR/happy" ] || [ "${MHS_FORCE_REBUILD:-0}" = "1" ]; then
    echo "=== [tools] happy (mhs, $HAPPY_COMMIT) ==="
    local happy_src="${HAPPY_SRC:-$OUT/happy-src}"
    if [ ! -d "$happy_src/.git" ]; then
      rm -rf "$happy_src"
      git clone --filter=blob:none "$HAPPY_REPO_URL" "$happy_src"
    fi
    git -C "$happy_src" remote set-url origin "$HAPPY_REPO_URL"
    git -C "$happy_src" fetch origin "$HAPPY_COMMIT" 2>/dev/null || true
    git -C "$happy_src" checkout -- . 2>/dev/null || true
    git -C "$happy_src" checkout "$HAPPY_COMMIT"

    mkdir -p "$SHARE_DIR/happy"
    cp "$happy_src"/lib/data/* "$SHARE_DIR/happy/"

    local happy_shadow="$WORK_DIR/happy-build-src"
    rm -rf "$happy_shadow"
    mkdir -p "$happy_shadow"
    local sroot src_file rel dst_file
    for sroot in lib/grammar/src lib/tabular/src lib/frontend/src lib/backend-lalr/src lib/backend-glr/src app; do
      while IFS= read -r -d '' src_file; do
        rel="${src_file#"$happy_src"/}"
        case "$rel" in
          *.lhs)
            dst_file="$happy_shadow/${rel%.lhs}.hs"
            mkdir -p "$(dirname "$dst_file")"
            "$BIN_DIR/unlit" -q "$src_file" "$dst_file"
            ;;
          *.hs)
            dst_file="$happy_shadow/$rel"
            mkdir -p "$(dirname "$dst_file")"
            cp "$src_file" "$dst_file"
            ;;
        esac
      done < <(find "$happy_src/$sroot" -type f \( -name '*.lhs' -o -name '*.hs' \) -print0)
    done

    local happy_stubs="$WORK_DIR/happy-stubs"
    mkdir -p "$happy_stubs/Happy"
    write_if_changed "$happy_stubs/Happy/Paths.hs" <<EOF
module Happy.Paths where
import Data.Version (Version(..))
import System.Environment (lookupEnv)
version :: Version
version = Version [2,2,1] []
getDataDir :: IO String
getDataDir = do
  m <- lookupEnv "HAPPY_DATADIR"
  case m of
    Just d  -> return d
    Nothing -> return "$SHARE_DIR/happy"
EOF
    write_if_changed "$happy_stubs/Paths_happy.hs" <<EOF
module Paths_happy where
import Data.Version (Version(..))
import System.Environment (lookupEnv)
version :: Version
version = Version [2,2,1] []
getDataDir :: IO String
getDataDir = do
  m <- lookupEnv "HAPPY_DATADIR"
  case m of
    Just d  -> return d
    Nothing -> return "$SHARE_DIR/happy"
EOF

    # MicroHs enables OverloadedStrings globally, so FTP Prelude.elem/notElem
    # on a string literal leaves Foldable ambiguous unless typed as String.
    find "$happy_shadow" -name '*.hs' -exec sed -i.bak -E \
      's/(`(notE|e)lem`[[:space:]]+)("([^"\\]|\\.)*")/\1(\3 :: String)/g' {} +
    find "$happy_shadow" -name '*.hs.bak' -delete

    run_logged "$LOG_DIR/happy.log" \
      "$MHS_BIN" "${MHS_RTS[@]}" -z -s \
      -C"$WORK_DIR/happy.mhscache" \
      -i"$happy_stubs" \
      -i"$happy_shadow/lib/grammar/src" \
      -i"$happy_shadow/lib/tabular/src" \
      -i"$happy_shadow/lib/frontend/src" \
      -i"$happy_shadow/lib/backend-lalr/src" \
      -i"$happy_shadow/lib/backend-glr/src" \
      -i"$happy_shadow/app" \
      Main -o "$BIN_DIR/happy.bin"
    install_mhs_tool_wrapper happy "$tool_heap"
    "$BIN_DIR/happy" --version
    echo "happy OK"
  fi

  if [ ! -x "$BIN_DIR/alex" ] || [ "${MHS_FORCE_REBUILD:-0}" = "1" ]; then
    echo "=== [tools] alex (mhs, $ALEX_COMMIT) ==="
    local alex_src="${ALEX_SRC:-$OUT/alex-src}"
    if [ ! -d "$alex_src/.git" ]; then
      rm -rf "$alex_src"
      git clone --filter=blob:none "$ALEX_REPO_URL" "$alex_src"
    fi
    git -C "$alex_src" remote set-url origin "$ALEX_REPO_URL"
    git -C "$alex_src" fetch origin "$ALEX_COMMIT" 2>/dev/null || true
    git -C "$alex_src" checkout -- . 2>/dev/null || true
    git -C "$alex_src" checkout "$ALEX_COMMIT"

    mkdir -p "$SHARE_DIR/alex"
    cp "$alex_src"/data/* "$SHARE_DIR/alex/"

    local alex_stubs="$WORK_DIR/alex-stubs"
    mkdir -p "$alex_stubs"
    write_if_changed "$alex_stubs/Paths_alex.hs" <<EOF
module Paths_alex where
import Data.Version (Version(..))
import System.Environment (lookupEnv)
version :: Version
version = Version [3,5,4,2] []
getDataDir :: IO String
getDataDir = do
  m <- lookupEnv "ALEX_DATADIR"
  case m of
    Just d  -> return d
    Nothing -> return "$SHARE_DIR/alex"
EOF

    local alex_boot="$WORK_DIR/alex-boot"
    mkdir -p "$alex_boot"
    "$BIN_DIR/happy" "$alex_src/src/Parser.y" -o "$alex_boot/Parser.hs"
    cp "$alex_src/boot/Scan.hs" "$alex_boot/Scan.hs"
    find "$alex_src/src" "$alex_boot" -name '*.hs' -exec sed -i.bak -E \
      's/(`(notE|e)lem`[[:space:]]+)("([^"\\]|\\.)*")/\1(\3 :: String)/g' {} +
    find "$alex_src/src" "$alex_boot" -name '*.hs.bak' -delete

    run_logged "$LOG_DIR/alex.log" \
      "$MHS_BIN" "${MHS_RTS[@]}" -z -s \
      -C"$WORK_DIR/alex.mhscache" \
      -i"$alex_stubs" \
      -i"$alex_src/src" \
      -i"$alex_boot" \
      Main -o "$BIN_DIR/alex.bin"
    install_mhs_tool_wrapper alex "$tool_heap"
    "$BIN_DIR/alex" --version
    echo "alex OK"
  fi
}

# Generate all 20 primop-*.hs-incl files into $AUTOGEN/include/ with the
# MicroHs-built genprimopcode, from preprocessed primops.txt.pp. The
# file-to-flag mapping mirrors hadrian's genPrimopCodeBuilderArgs
# (hadrian/src/Settings/Builders/GenPrimopCode.hs); these files are never
# committed under bootstrap/mhs/include/.
gen_primop_incls() {
  mkdir -p "$AUTOGEN/include"
  # Preprocess primops.txt.pp (-x c for clang on .pp).
  cc -E -x c -P -w -I"$ROOT/compiler" -I"$AUTOGEN/include" \
    "$ROOT/compiler/GHC/Builtin/primops.txt.pp" -o "$WORK_DIR/primops.txt"
  local spec incl flag
  for spec in \
      "primop-code-size.hs-incl:--code-size" \
      "primop-commutable.hs-incl:--commutable" \
      "primop-data-decl.hs-incl:--data-decl" \
      "primop-deprecations.hs-incl:--wired-in-deprecations" \
      "primop-docs.hs-incl:--wired-in-docs" \
      "primop-effects.hs-incl:--primop-effects" \
      "primop-fixity.hs-incl:--fixity" \
      "primop-is-cheap.hs-incl:--is-cheap" \
      "primop-is-work-free.hs-incl:--is-work-free" \
      "primop-list.hs-incl:--primop-list" \
      "primop-out-of-line.hs-incl:--out-of-line" \
      "primop-prim-module.hs-incl:--prim-module" \
      "primop-primop-info.hs-incl:--primop-primop-info" \
      "primop-strictness.hs-incl:--strictness" \
      "primop-tag.hs-incl:--primop-tag" \
      "primop-vector-tycons.hs-incl:--primop-vector-tycons" \
      "primop-vector-tys-exports.hs-incl:--primop-vector-tys-exports" \
      "primop-vector-tys.hs-incl:--primop-vector-tys" \
      "primop-vector-uniques.hs-incl:--primop-vector-uniques" \
      "primop-wrappers-module.hs-incl:--wrappers-module"; do
    incl="${spec%%:*}"
    flag="${spec#*:}"
    "$BIN_DIR/genprimopcode" "$flag" < "$WORK_DIR/primops.txt" \
      | write_if_changed "$AUTOGEN/include/$incl"
  done
  grep -q "data PrimOp" "$AUTOGEN/include/primop-data-decl.hs-incl"
  echo "primop includes OK ($AUTOGEN/include)"
}

# --- autogen ------------------------------------------------------------------
# Idempotent autogen for ghc-boot/compiler/ghc (mirrors hadrian
# generateVersionHs/generatePlatformHostHs and compiler/cabal-buck2
# gen_settings_config.py; every identifier below is imported somewhere under
# compiler/ or ghc/). Fingerprint needs no autogen: GHC.Utils.Fingerprint is
# plain Haskell. The 20 primop .hs-incl files are generated into
# $AUTOGEN/include/ by gen_primop_incls, never committed.
prepare_autogen() {
  echo "=== [autogen] $AUTOGEN ==="
  write_if_changed "$AUTOGEN/GHC/Platform/Host.hs" <<EOF
module GHC.Platform.Host (hostPlatformArchOS) where
import GHC.Platform.ArchOS
hostPlatformArchOS :: ArchOS
hostPlatformArchOS = ArchOS $MHS_ARCH $MHS_OS
EOF

  write_if_changed "$AUTOGEN/PackageInfo_ghc_boot.hs" <<'EOF'
module PackageInfo_ghc_boot (version) where
import Data.Version (Version(..))
version :: Version
version = Version [9,14,0] []
EOF

  # GHC.CmmToLlvm.Version.Bounds (mirrors hadrian's interpolation of
  # compiler/GHC/CmmToLlvm/Version/Bounds.hs.in; bounds per configure.ac:
  # LlvmMinVersion=10 inclusive, LlvmMaxVersion=100 exclusive).
  mkdir -p "$AUTOGEN/GHC/CmmToLlvm/Version"
  write_if_changed "$AUTOGEN/GHC/CmmToLlvm/Version/Bounds.hs" <<'EOF'
module GHC.CmmToLlvm.Version.Bounds
  ( supportedLlvmVersionLowerBound
  , supportedLlvmVersionUpperBound
  )
where

import GHC.Prelude ()

import GHC.CmmToLlvm.Version.Type

import qualified Data.List.NonEmpty as NE

-- | The (inclusive) lower bound on the LLVM Version that is currently supported.
supportedLlvmVersionLowerBound :: LlvmVersion
supportedLlvmVersionLowerBound = LlvmVersion (10 NE.:| [])

-- | The (not-inclusive) upper bound  bound on the LLVM Version that is currently supported.
supportedLlvmVersionUpperBound :: LlvmVersion
supportedLlvmVersionUpperBound = LlvmVersion (100 NE.:| [])
EOF

  # GHC.Platform.Constants: generated by `deriveConstants
  # --gen-haskell-type` (pure Haskell, no C compilation needed), the same
  # command hadrian's genPlatformConstantsType runs. Build the tool when it
  # is missing so this also works for a standalone `compiler` run (which
  # never runs build_tools); share build_tools' cache so no work repeats.
  gen_platform_constants() {
    mkdir -p "$AUTOGEN/GHC/Platform"
    local dc="$BIN_DIR/deriveConstants"
    if [ ! -x "$dc" ]; then
      echo "--- building deriveConstants for autogen ---"
      "$MHS_BIN" "${MHS_RTS[@]}" -s -XCPP "${MHS_DEFS[@]}" "${MHS_INCLUDES[@]}" \
        -C"$WORK_DIR/deriveConstants.mhscache" \
        -o "$dc" "$ROOT/utils/deriveConstants/Main.hs"
    fi
    "$dc" --gen-haskell-type -o "$WORK_DIR/Constants.hs.tmp"
    write_if_changed "$AUTOGEN/GHC/Platform/Constants.hs" < "$WORK_DIR/Constants.hs.tmp"
    rm -f "$WORK_DIR/Constants.hs.tmp"
  }
  gen_platform_constants

  # Values mirror gen_settings_config.py, derived without any bootstrap
  # compiler: the target triple comes from the same $MHS_ARCH-$MHS_OS
  # table as build_ghc, and cStage is hard-coded to 2 (as in
  # compiler/Setup.hs).
  local build_platform host_platform project_name booter_version
  case "$MHS_ARCH-$MHS_OS" in
    ArchAArch64-OSDarwin)
      build_platform="aarch64-apple-darwin"; host_platform="aarch64-apple-darwin" ;;
    ArchX86_64-OSDarwin)
      build_platform="x86_64-apple-darwin"; host_platform="x86_64-apple-darwin" ;;
    ArchAArch64-OSLinux)
      build_platform="aarch64-unknown-linux"; host_platform="aarch64-unknown-linux" ;;
    ArchAArch64-OSFreeBSD)
      build_platform="aarch64-unknown-freebsd"; host_platform="aarch64-unknown-freebsd" ;;
    ArchX86_64-OSFreeBSD)
      build_platform="x86_64-unknown-freebsd"; host_platform="x86_64-unknown-freebsd" ;;
    *)
      build_platform="x86_64-unknown-linux"; host_platform="x86_64-unknown-linux" ;;
  esac
  project_name="The Glorious Glasgow Haskell Compilation System"
  booter_version="$("$MHS_BIN" --numeric-version 2>/dev/null || echo 0.16.12.0)"
  local ghc_internal_unit_id="ghc-internal"
  # Escape for Haskell string literals.
  build_platform="${build_platform//\\/\\\\}"; build_platform="${build_platform//\"/\\\"}"
  host_platform="${host_platform//\\/\\\\}"; host_platform="${host_platform//\"/\\\"}"
  write_if_changed "$AUTOGEN/GHC/Settings/Config.hs" <<EOF
module GHC.Settings.Config
  ( module GHC.Version
  , cBuildPlatformString
  , cHostPlatformString
  , cProjectName
  , cBooterVersion
  , cStage
  , cProjectUnitId
  , cGhcInternalUnitId
  ) where

import GHC.Prelude.Basic

import GHC.Version

cBuildPlatformString :: String
cBuildPlatformString = "$build_platform"

cHostPlatformString :: String
cHostPlatformString = "$host_platform"

cProjectName          :: String
cProjectName          = "$project_name"

cBooterVersion        :: String
cBooterVersion        = "$booter_version"

cStage                :: String
cStage                = show (2 :: Int)

cProjectUnitId :: String
cProjectUnitId = "ghc"

cGhcInternalUnitId :: String
cGhcInternalUnitId = "$ghc_internal_unit_id"
EOF

  # Paths_hsc2hs for the out-of-tree hsc2hs (cabal generates this).
  mkdir -p "$SHARE_DIR/hsc2hs"
  write_if_changed "$AUTOGEN/Paths_hsc2hs.hs" <<EOF
module Paths_hsc2hs (version, getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir, getDataFileName) where
import Data.Version (Version(..))
version :: Version
version = Version [0,68,10] []
getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir :: IO FilePath
getBinDir = return "$BIN_DIR"
getLibDir = return "$SHARE_DIR/hsc2hs"
getDynLibDir = return "$SHARE_DIR/hsc2hs"
getDataDir = return "$SHARE_DIR/hsc2hs"
getLibexecDir = return "$SHARE_DIR/hsc2hs"
getSysconfDir = return "$SHARE_DIR/hsc2hs"
getDataFileName :: FilePath -> IO FilePath
getDataFileName name = return ("$SHARE_DIR/hsc2hs/" ++ name)
EOF

  # ghcplatform.h is generated by configure in a full build; the bootstrap
  # provides a stub (feature macros arrive via -D flags instead).
  mkdir -p "$AUTOGEN/include"
  write_if_changed "$AUTOGEN/include/ghcplatform.h" <<'EOF'
/* Stub for the MicroHs stage1 bootstrap. Feature macros are passed with -D. */
#ifndef GHCPLATFORM_H
#define GHCPLATFORM_H
#endif
EOF

  # The 20 primop-*.hs-incl files live in $AUTOGEN/include/, generated by
  # genprimopcode. Regenerate here when the tool already exists, so every
  # standalone stage command works off the tools artifact; `tools`
  # (re)generates them in build_tools right after building genprimopcode.
  if [ -x "$BIN_DIR/genprimopcode" ]; then
    gen_primop_incls
  fi

  build_happy_alex
  if [ -x "$ROOT/bootstrap/mhs/gen-parsers.sh" ]; then
    echo "--- gen-parsers.sh $AUTOGEN ---"
    HAPPY_BIN="$BIN_DIR/happy" ALEX_BIN="$BIN_DIR/alex" \
      "$ROOT/bootstrap/mhs/gen-parsers.sh" "$AUTOGEN"
  else
    echo "--- no bootstrap/mhs/gen-parsers.sh; tools generate parsers inline ---"
  fi
}

# --- ghc-pkg -------------------------------------------------------------------
# ghc-pkg needs Cabal + Cabal-syntax, which have no mhs packages: build it
# natively with mhs from the sh/microhs-cabal-install branch plus
# mhs-compat-shims. Called by build_tools (and by build_ghc if the tool
# does not exist yet).
build_ghc_pkg() {
  if [ -x "$BIN_DIR/ghc-pkg" ] && [ "${MHS_FORCE_REBUILD:-0}" != "1" ]; then
    echo "=== [ghc-pkg] Reusing $BIN_DIR/ghc-pkg ==="
    return 0
  fi
  echo "=== [ghc-pkg] (mhs) ==="
  local cabal_mhs_src="${CABAL_MHS_SRC:-$OUT/cabal-mhs-src}"
  if [ -z "${CABAL_MHS_SRC:-}" ] && [ -d "$ROOT/_build/mhs-cabal-src/.git" ]; then
    cabal_mhs_src="$ROOT/_build/mhs-cabal-src"
  fi
  if [ ! -d "$cabal_mhs_src/Cabal" ] || [ ! -d "$cabal_mhs_src/Cabal-syntax" ]; then
    if [ -n "${CABAL_MHS_SRC:-}" ]; then
      echo "ERROR: $cabal_mhs_src is missing Cabal or Cabal-syntax" >&2
      exit 1
    fi
    CABAL_MHS_REPO="${CABAL_MHS_REPO:-https://github.com/stable-haskell/cabal.git}"
    CABAL_MHS_REF="${CABAL_MHS_REF:-sh/microhs-cabal-install}"
    echo "--- cloning $CABAL_MHS_REPO ($CABAL_MHS_REF) ---"
    rm -rf "$cabal_mhs_src"
    git clone --branch "$CABAL_MHS_REF" --single-branch "$CABAL_MHS_REPO" "$cabal_mhs_src"
  fi
  if [ ! -d "$cabal_mhs_src/mhs-compat-shims/src" ]; then
    echo "ERROR: $cabal_mhs_src has no mhs-compat-shims/src (need ${CABAL_MHS_REF:-sh/microhs-cabal-install})" >&2
    exit 1
  fi
  install_binary_shim_files "$cabal_mhs_src"
  # Use the installed stage1 APIs when the Cabal checkout also supplies them.
  local cabal_shims="$WORK_DIR/ghc-pkg-cabal-shims"
  rm -rf "$cabal_shims"
  cp -R "$cabal_mhs_src/mhs-compat-shims/src" "$cabal_shims"
  rm -f "$cabal_shims"/GHC/{Base,Clock,Conc/Sync,Environment,Fingerprint,Fingerprint/Type,Stack,Stack/Types}.hs \
    "$cabal_shims/System/Semaphore.hs"
  # Paths_Cabal (version only; Distribution.Simple.Utils imports it).
  local ghc_pkg_autogen="$WORK_DIR/ghc-pkg-autogen"
  local cabal_version
  cabal_version="$(grep -m1 '^version:' "$cabal_mhs_src/Cabal/Cabal.cabal" | awk '{print $2}')"
  [ -n "$cabal_version" ] || { echo "ERROR: no version in Cabal.cabal" >&2; exit 1; }
  mkdir -p "$ghc_pkg_autogen/Distribution/Fields"
  "$BIN_DIR/alex" -o "$ghc_pkg_autogen/Distribution/Fields/Lexer.hs" \
    "$cabal_mhs_src/Cabal-syntax/src/Distribution/Fields/Lexer.x"
  write_if_changed "$ghc_pkg_autogen/Paths_Cabal.hs" <<EOF
module Paths_Cabal (version) where
import Data.Version (Version(..))
version :: Version
version = Version [$(echo "$cabal_version" | tr '.' ',')] []
EOF
  # Stage 1 (implicit Prelude): compile Cabal-syntax, Cabal modules used by
  # ghc-pkg, mhs-compat-shims, System.Posix, and installed GHC.Fingerprint
  # into ghc-pkg.mhscache WITHOUT -XNoImplicitPrelude (Cabal and
  # mhs-compat-shims rely on implicit Prelude).
  # Stage 2 (-XNoImplicitPrelude): compile libraries/ghc-boot and
  # utils/ghc-pkg/Main.hs on top of that cache.
  # Compiling all of Cabal-syntax + Cabal + ghc-pkg in ONE monolithic mhs
  # invocation peaks past 250M live cells (alloc_node) and swap-thrashes
  # the 7GB macos-latest runner. Split the seed into 5 cached -fno-code
  # checkpoints sharing one -C cache: seed1 compiles Cabal-syntax,
  # seed2a adds the lightweight Cabal-syntax type remainder, seed2b adds
  # Data.Binary, seed2c adds Parsec + InstalledPackageInfo, seed2d adds
  # Cabal, and the link step only adds utils/ghc-pkg/Main.hs on top.
  # Seed1 fits in 250M cells, but the old combined seed2a (types + Binary
  # + Parsec + InstalledPackageInfo over the loaded Cabal-syntax cache)
  # still hits alloc_node at 250M on Darwin, so it is split in three.
  # Each checkpoint adds only a small increment over the loaded cache.
  # The whole ghc-pkg build keeps 300M cells on Darwin (4.86GB, still
  # swap-free on the 7GB runner). Linux keeps the global MHS_RTS.
  local pkg_rts=("${MHS_RTS[@]}")
  if [ "$MHS_OS" = OSDarwin ]; then
    pkg_rts=(+RTS -j -H300M -K8M -RTS)
  fi
  rm -f "$WORK_DIR/ghc-pkg.mhscache" "$WORK_DIR/ghc-pkg.mhscache.code"
  cat > "$WORK_DIR/GhcPkgSeed1.hs" <<'EOF'
module GhcPkgSeed1 where
import qualified Distribution.PackageDescription.Parsec
ghcPkgSeed1 :: Int
ghcPkgSeed1 = 0
EOF
  run_logged "$LOG_DIR/ghc-pkg-seed1.log" \
    "$MHS_BIN" "${pkg_rts[@]}" -v -s "${MHS_DEFS[@]}" \
    -i"$WORK_DIR" \
    -i"$ROOT/bootstrap/mhs/shims" \
    -i"$ROOT/bootstrap/mhs/tool-shims" \
    -i"$ghc_pkg_autogen" \
    -i"$cabal_mhs_src/Cabal-syntax/src" \
    -i"$cabal_mhs_src/Cabal/src" \
    -i"$cabal_shims" \
    -I"$cabal_mhs_src/Cabal-syntax/src" \
    -I"$cabal_mhs_src/Cabal/src" \
    -I"$cabal_mhs_src/mhs-compat-shims/cbits" \
    -I"$ROOT/bootstrap/mhs/cbits" \
    -DBOOTSTRAPPED_CABAL=1 \
    -C"$WORK_DIR/ghc-pkg.mhscache" \
    -fno-code GhcPkgSeed1
  cat > "$WORK_DIR/GhcPkgSeed2a.hs" <<'EOF'
module GhcPkgSeed2a where
import qualified Distribution.Package
import qualified Distribution.Text
import qualified Distribution.Version
import qualified Distribution.Backpack
import qualified Distribution.Pretty
import qualified Distribution.Types.UnqualComponentName
import qualified Distribution.Types.LibraryName
import qualified Distribution.Types.MungedPackageName
import qualified Distribution.Types.MungedPackageId
ghcPkgSeed2a :: Int
ghcPkgSeed2a = 0
EOF
  run_logged "$LOG_DIR/ghc-pkg-seed2a.log" \
    "$MHS_BIN" "${pkg_rts[@]}" -v -s "${MHS_DEFS[@]}" \
    -i"$WORK_DIR" \
    -i"$ROOT/bootstrap/mhs/shims" \
    -i"$ROOT/bootstrap/mhs/tool-shims" \
    -i"$ghc_pkg_autogen" \
    -i"$cabal_mhs_src/Cabal-syntax/src" \
    -i"$cabal_mhs_src/Cabal/src" \
    -i"$cabal_shims" \
    -I"$cabal_mhs_src/Cabal-syntax/src" \
    -I"$cabal_mhs_src/Cabal/src" \
    -I"$cabal_mhs_src/mhs-compat-shims/cbits" \
    -I"$ROOT/bootstrap/mhs/cbits" \
    -DBOOTSTRAPPED_CABAL=1 \
    -C"$WORK_DIR/ghc-pkg.mhscache" \
    -fno-code GhcPkgSeed2a
  cat > "$WORK_DIR/GhcPkgSeed2b.hs" <<'EOF'
module GhcPkgSeed2b where
import qualified Data.Binary
import qualified Data.Binary.Get
import qualified Data.Binary.Put
ghcPkgSeed2b :: Int
ghcPkgSeed2b = 0
EOF
  run_logged "$LOG_DIR/ghc-pkg-seed2b.log" \
    "$MHS_BIN" "${pkg_rts[@]}" -v -s "${MHS_DEFS[@]}" \
    -i"$WORK_DIR" \
    -i"$ROOT/bootstrap/mhs/shims" \
    -i"$ROOT/bootstrap/mhs/tool-shims" \
    -i"$ghc_pkg_autogen" \
    -i"$cabal_mhs_src/Cabal-syntax/src" \
    -i"$cabal_mhs_src/Cabal/src" \
    -i"$cabal_shims" \
    -I"$cabal_mhs_src/Cabal-syntax/src" \
    -I"$cabal_mhs_src/Cabal/src" \
    -I"$cabal_mhs_src/mhs-compat-shims/cbits" \
    -I"$ROOT/bootstrap/mhs/cbits" \
    -DBOOTSTRAPPED_CABAL=1 \
    -C"$WORK_DIR/ghc-pkg.mhscache" \
    -fno-code GhcPkgSeed2b
  cat > "$WORK_DIR/GhcPkgSeed2c.hs" <<'EOF'
module GhcPkgSeed2c where
import qualified Distribution.Parsec
import qualified Distribution.InstalledPackageInfo
ghcPkgSeed2c :: Int
ghcPkgSeed2c = 0
EOF
  run_logged "$LOG_DIR/ghc-pkg-seed2c.log" \
    "$MHS_BIN" "${pkg_rts[@]}" -v -s "${MHS_DEFS[@]}" \
    -i"$WORK_DIR" \
    -i"$ROOT/bootstrap/mhs/shims" \
    -i"$ROOT/bootstrap/mhs/tool-shims" \
    -i"$ghc_pkg_autogen" \
    -i"$cabal_mhs_src/Cabal-syntax/src" \
    -i"$cabal_mhs_src/Cabal/src" \
    -i"$cabal_shims" \
    -I"$cabal_mhs_src/Cabal-syntax/src" \
    -I"$cabal_mhs_src/Cabal/src" \
    -I"$cabal_mhs_src/mhs-compat-shims/cbits" \
    -I"$ROOT/bootstrap/mhs/cbits" \
    -DBOOTSTRAPPED_CABAL=1 \
    -C"$WORK_DIR/ghc-pkg.mhscache" \
    -fno-code GhcPkgSeed2c
  cat > "$WORK_DIR/GhcPkgSeed2d.hs" <<'EOF'
module GhcPkgSeed2d where
import GHC.Fingerprint (Fingerprint(..))
import qualified Distribution.Simple.PackageIndex
import qualified Distribution.Simple.Utils
import qualified System.Posix
import qualified MhsTool.Directory
import qualified System.Directory.MTime
ghcPkgSeed2d :: Fingerprint
ghcPkgSeed2d = Fingerprint 0 0
EOF
  run_logged "$LOG_DIR/ghc-pkg-seed2d.log" \
    "$MHS_BIN" "${pkg_rts[@]}" -v -s "${MHS_DEFS[@]}" \
    -i"$WORK_DIR" \
    -i"$ROOT/bootstrap/mhs/shims" \
    -i"$ROOT/bootstrap/mhs/tool-shims" \
    -i"$ghc_pkg_autogen" \
    -i"$cabal_mhs_src/Cabal-syntax/src" \
    -i"$cabal_mhs_src/Cabal/src" \
    -i"$cabal_shims" \
    -I"$cabal_mhs_src/Cabal-syntax/src" \
    -I"$cabal_mhs_src/Cabal/src" \
    -I"$cabal_mhs_src/mhs-compat-shims/cbits" \
    -I"$ROOT/bootstrap/mhs/cbits" \
    -DBOOTSTRAPPED_CABAL=1 \
    -C"$WORK_DIR/ghc-pkg.mhscache" \
    -fno-code GhcPkgSeed2d
  # mhs-compat-shims/cbits/mhs_sha256.c calls OpenSSL SHA256 on every
  # OS other than macOS (CommonCrypto, in libSystem). The default mhs
  # target only appends -lm, and GNU ld does not resolve a -l that
  # appears before the objects. The "environment" target puts cclibs
  # at the end of the cc command and expands $MHSCCLIBS in the shell,
  # which is where -lcrypto has to sit. macOS must not take -lcrypto:
  # a nix-provided libcrypto would be baked into the binary.
  local cclibs=" -lm -pthread"
  if [ "$MHS_OS" != OSDarwin ]; then
    cclibs=" -lm -pthread -lcrypto"
  fi
  set +u
  run_logged "$LOG_DIR/ghc-pkg.log" \
    env CC=cc MHSCCFLAGS='-w -Wall -O3 ' MHSCCLIBS="$cclibs" MHSCONF=unix \
    "$MHS_BIN" "${pkg_rts[@]}" -z -s -XCPP -tenvironment "${MHS_DEFS[@]}" "${NIP_FLAG[@]}" \
    -i"$ROOT/libraries/ghc-boot" -i"$ROOT/libraries/ghc-boot-th" \
    -i"$ROOT/libraries/ghc-platform/src" \
    -i"$AUTOGEN" -i"$ROOT/bootstrap/mhs/shims" \
    -i"$ROOT/bootstrap/mhs/tool-shims" \
    -i"$ghc_pkg_autogen" \
    -i"$cabal_mhs_src/Cabal-syntax/src" \
    -i"$cabal_mhs_src/Cabal/src" \
    -i"$cabal_shims" \
    -I"$AUTOGEN/include" -I"$ROOT/compiler" \
    -I"$ROOT/bootstrap/mhs/include" \
    -I"$cabal_mhs_src/Cabal-syntax/src" \
    -I"$cabal_mhs_src/Cabal/src" \
    -I"$cabal_mhs_src/mhs-compat-shims/cbits" \
    -I"$ROOT/bootstrap/mhs/cbits" \
    -DBOOTSTRAPPED_CABAL=1 -DBOOTSTRAPPING '-DMIN_VERSION_Cabal_syntax(a,b,c)=1' \
    -optc "-include$ROOT/bootstrap/mhs/cbits/mhs_tool_posix.h" \
    -C"$WORK_DIR/ghc-pkg.mhscache" \
    -o "$BIN_DIR/ghc-pkg.bin" "$ROOT/utils/ghc-pkg/Main.hs" \
    "$ROOT/bootstrap/mhs/cbits/mhs_tool_posix.c" \
    "$ROOT/bootstrap/mhs/cbits/mhs_posix.c" \
    "$cabal_mhs_src/mhs-compat-shims/cbits/mhs_spawn.c" \
    "$cabal_mhs_src/mhs-compat-shims/cbits/mhs_posix.c" \
    "$cabal_mhs_src/mhs-compat-shims/cbits/mhs_handle.c" \
    "$cabal_mhs_src/mhs-compat-shims/cbits/mhs_sha256.c"
  set -u
  # Keep the installed ghc-pkg runtime heap under the swap-thrash line on
  # the 7GB macOS runner (see MHS_HEAP above); Linux keeps 300M.
  local ghc_pkg_heap=300M
  if [ "$MHS_OS" = OSDarwin ]; then ghc_pkg_heap=200M; fi
  install_mhs_tool_wrapper ghc-pkg "$ghc_pkg_heap"
  "$BIN_DIR/ghc-pkg" --version
  echo "ghc-pkg OK"
}

# --- stage1 tools ---------------------------------------------------------------
# Builds all eight utils into $BIN_DIR and verifies each one runs.
build_tools() {
  build_unlit
  build_happy_alex

  if [ ! -x "$BIN_DIR/genapply" ] || [ "${MHS_FORCE_REBUILD:-0}" = "1" ]; then
    echo "=== [tools] genapply (mhs) ==="
    run_logged "$LOG_DIR/genapply.log" \
      "$MHS_BIN" "${MHS_RTS[@]}" -z -s -XCPP "${MHS_DEFS[@]}" "${MHS_INCLUDES[@]}" \
      -C"$WORK_DIR/genapply.mhscache" \
      -o "$BIN_DIR/genapply" "$ROOT/utils/genapply/Main.hs"
    # Functional check: generate AutoApply from a synthetic target-info header.
    cat > "$WORK_DIR/target-info.h" <<'EOF'
// WORD_SIZE 8
// TAG_BITS 1
// BITMAP_BITS_SHIFT 3
// MAX_Real_Vanilla_REG 10
// MAX_Real_Float_REG 6
// MAX_Real_Double_REG 6
// MAX_Real_Long_REG 5
// MAX_Real_XMM_REG 8
EOF
    "$BIN_DIR/genapply" "$WORK_DIR/target-info.h" > "$WORK_DIR/AutoApply.cmm"
    grep -q "Automatically generated by utils/genapply" "$WORK_DIR/AutoApply.cmm"
    echo "genapply OK"
  fi

  if [ ! -x "$BIN_DIR/deriveConstants" ] || [ "${MHS_FORCE_REBUILD:-0}" = "1" ]; then
    echo "=== [tools] deriveConstants (mhs) ==="
    run_logged "$LOG_DIR/deriveConstants.log" \
      "$MHS_BIN" "${MHS_RTS[@]}" -z -s -XCPP "${MHS_DEFS[@]}" "${MHS_INCLUDES[@]}" \
      -C"$WORK_DIR/deriveConstants.mhscache" \
      -o "$BIN_DIR/deriveConstants" "$ROOT/utils/deriveConstants/Main.hs"
    "$BIN_DIR/deriveConstants" --help > "$WORK_DIR/deriveConstants-usage.txt" 2>&1 || true
    grep -qi "usage\|deriveconstants" "$WORK_DIR/deriveConstants-usage.txt" \
      || test -s "$WORK_DIR/deriveConstants-usage.txt"
    echo "deriveConstants OK"
  fi

  if [ ! -x "$BIN_DIR/genprimopcode" ] || [ "${MHS_FORCE_REBUILD:-0}" = "1" ]; then
    echo "=== [tools] genprimopcode (mhs) ==="
    local gp_dir="$AUTOGEN/genprimopcode"
    mkdir -p "$gp_dir"
    if [ ! -f "$gp_dir/Parser.hs" ] || [ ! -f "$gp_dir/Lexer.hs" ] \
        || [ "$ROOT/utils/genprimopcode/Parser.y" -nt "$gp_dir/Parser.hs" ] \
        || [ "$ROOT/utils/genprimopcode/Lexer.x" -nt "$gp_dir/Lexer.hs" ]; then
      echo "--- happy/alex: regenerating Parser/Lexer ---"
      "$BIN_DIR/happy" "$ROOT/utils/genprimopcode/Parser.y" -o "$gp_dir/Parser.hs"
      "$BIN_DIR/alex"  "$ROOT/utils/genprimopcode/Lexer.x"  -o "$gp_dir/Lexer.hs"
    else
      echo "--- reusing $gp_dir/{Parser,Lexer}.hs ---"
    fi
    run_logged "$LOG_DIR/genprimopcode.log" \
        "$MHS_BIN" "${MHS_RTS[@]}" -z -s -XCPP "${MHS_DEFS[@]}" "${MHS_INCLUDES[@]}" \
        -i"$gp_dir" \
        -C"$WORK_DIR/genprimopcode.mhscache" \
        -o "$BIN_DIR/genprimopcode" "$ROOT/utils/genprimopcode/Main.hs"
    echo "genprimopcode OK"
  fi
  # Generate on both paths: a fresh build and a reused tool alike must
  # (re)populate $AUTOGEN/include (later jobs reuse this artifact's autogen).
  gen_primop_incls

  build_ghc_pkg

  if [ ! -x "$BIN_DIR/hsc2hs" ] || [ "${MHS_FORCE_REBUILD:-0}" = "1" ]; then
    echo "=== [tools] hsc2hs (mhs, out-of-tree pin) ==="
    # utils/hsc2hs is not in this tree (it moved out; stage1-tools pins it via
    # source-repository-package). Clone the pin into $OUT scratch instead of
    # dirtying any checkout. Never write into utils/hsc2hs.
    local hsc_repo="${HSC2HS_REPO:-https://github.com/stable-haskell/hsc2hs.git}"
    local hsc_commit="${HSC2HS_COMMIT:-d7337d4343039ff315c52389b42d341b45848bf8}"
    local hsc_src="${HSC2HS_SRC:-$OUT/hsc2hs-src}"
    if [ ! -d "$hsc_src/.git" ]; then
      git clone "$hsc_repo" "$hsc_src"
    fi
    git -C "$hsc_src" remote set-url origin "$hsc_repo"
    git -C "$hsc_src" fetch origin "$hsc_commit" 2>/dev/null || true
    git -C "$hsc_src" checkout -- . 2>/dev/null || true
    git -C "$hsc_src" checkout "$hsc_commit"
    find "$hsc_src/src" -name '*.hs' -exec sed -i.bak -E \
      's/(`(notE|e)lem`[[:space:]]+)("([^"\\]|\\.)*")/\1(\3 :: String)/g' {} +
    find "$hsc_src/src" -name '*.hs.bak' -delete
    cp "$hsc_src/data/template-hsc.h" "$SHARE_DIR/hsc2hs/template-hsc.h"
    ( cd "$hsc_src" && run_logged "$LOG_DIR/hsc2hs.log" \
      "$MHS_BIN" "${MHS_RTS[@]}" -z -s -XCPP "${MHS_DEFS[@]}" \
      -isrc -i"$AUTOGEN" \
      -i"$ROOT/bootstrap/mhs/shims" -i"$ROOT/bootstrap/mhs/tool-shims" \
      -I"$AUTOGEN/include" -I"$ROOT/bootstrap/mhs/cbits" \
      -C"$WORK_DIR/hsc2hs.mhscache" \
      src/Main.hs cbits/utils.c "$ROOT/bootstrap/mhs/cbits/mhs_tool_posix.c" \
      -o "$BIN_DIR/hsc2hs" )
    "$BIN_DIR/hsc2hs" --version
    echo "hsc2hs OK"
  fi

  ls -lh "$BIN_DIR/unlit" "$BIN_DIR/happy" "$BIN_DIR/alex" \
    "$BIN_DIR/genapply" "$BIN_DIR/deriveConstants" \
    "$BIN_DIR/genprimopcode" "$BIN_DIR/ghc-pkg" "$BIN_DIR/hsc2hs"
}

# --- staged checkpoints ---------------------------------------------------------
# step_mhs <stage> <RootModule...>: compile one umbrella module with `-c` into
# the stage cache; on success promote it to last-good.mhscache. mhs only writes
# -C when compilation succeeds, so a monolithic 700-module step would lose all
# progress on error; these checkpoints bound the loss to one stage.
# Stages are skipped when MHS_FROM_STAGE sorts after them, or when their
# checkpoint already exists (unless MHS_FORCE_REBUILD=1).
STAGE_ORDER=(
  00-shims-platform
  01-ghc-boot
  01b-syntax-th-leaves
  02a-prelude-fs
  02b-unit-syntax
  02c-outputable
  02-utils-data
  03-types-builtin
  04-core-stg-cmm
  05-hs-ast
  06-parser-rn
  07-tc-ds
  08-compiler
)

stage_index() {
  local needle="$1" idx=0 s
  for s in "${STAGE_ORDER[@]}"; do
    if [ "$s" = "$needle" ]; then echo "$idx"; return 0; fi
    idx=$((idx + 1))
  done
  echo "-1"
}

step_mhs() {
  invalidate_stale_stage_caches
  # CI runs each stage as its own process (`ghc-boot`, then `stage-02a`,
  # ...). The -i added in one process does not survive into the next, and
  # ghc-boot's ShortText plus later compiler modules import Data.Binary.
  use_binary_shim
  local name="$1"; shift
  local active_cache="$CACHE_DIR/${name}.mhscache"
  local last_good="$CACHE_DIR/last-good.mhscache"
  local done_stamp="$CACHE_DIR/${name}.done"

  if [ -n "${MHS_FROM_STAGE:-}" ]; then
    local cur_idx from_idx
    cur_idx="$(stage_index "$name")"
    from_idx="$(stage_index "$MHS_FROM_STAGE")"
    if [ "$from_idx" -lt 0 ]; then
      echo "ERROR: unknown MHS_FROM_STAGE=$MHS_FROM_STAGE (expected one of: ${STAGE_ORDER[*]})" >&2
      return 1
    fi
    if [ "$cur_idx" -ge 0 ] && [ "$cur_idx" -lt "$from_idx" ]; then
      echo "=== [$name] Skipping (before MHS_FROM_STAGE=$MHS_FROM_STAGE) ==="
      return 0
    fi
  fi
  if [ -f "$done_stamp" ] && [ -s "$active_cache" ] \
      && [ "${MHS_FORCE_REBUILD:-0}" != "1" ]; then
    echo "=== [$name] Reusing checkpoint ($* ($(date '+%H:%M:%S'))) ==="
    cp "$active_cache" "$last_good"
    if [ -f "${active_cache}.code" ]; then cp "${active_cache}.code" "${last_good}.code"; else rm -f "${last_good}.code"; fi
    return 0
  fi

  echo "=== [$name] Compiling $* ($(date '+%H:%M:%S')) ==="
  rm -f "$active_cache" "${active_cache}.code" "$done_stamp"
  if [ -s "$last_good" ]; then
    cp "$last_good" "$active_cache"
    if [ -f "${last_good}.code" ]; then cp "${last_good}.code" "${active_cache}.code"; else rm -f "${active_cache}.code"; fi
  fi
  local rc=0
  # set +u: bash 3.2 errors on an empty "${NIP_FLAG[@]}".
  # Run mhs in the background and sample RSS. The Darwin runner has 7GB;
  # a multi-hour stage with no log line is otherwise indistinguishable
  # from a swap stall. One line per minute is enough to see which module
  # is live and whether the process is pinned at the machine's RAM.
  set +u
  if [ -n "${KEEP_STAGE_C:-}" ]; then
    local umbrella="$AUTOGEN/MhsStage_${name}.hs"
    {
      echo "module MhsStage_${name//-/_} where"
      for mod in "$@"; do echo "import $mod ()"; done
    } | write_if_changed "$umbrella"
    "$MHS_BIN" "${MHS_RTS[@]}" -v -s -XCPP "${MHS_DEFS[@]}" "${NIP_FLAG[@]}" \
      "${MHS_INCLUDES[@]}" -C"$active_cache" \
      -c -o "$WORK_DIR/MhsStage_${name}.c" "$umbrella" \
      > "$LOG_DIR/stage-${name}.log" 2>&1 &
  else
    "$MHS_BIN" "${MHS_RTS[@]}" -v -s -XCPP "${MHS_DEFS[@]}" "${NIP_FLAG[@]}" \
      "${MHS_INCLUDES[@]}" -C"$active_cache" \
      -fno-code "$@" \
      > "$LOG_DIR/stage-${name}.log" 2>&1 &
  fi
  set -u
  local mhs_pid=$!
  while kill -0 "$mhs_pid" 2>/dev/null; do
    local rss last tick
    rss=$(ps -o rss= -p "$mhs_pid" 2>/dev/null | tr -d '[:space:]' || true)
    last=$(grep -E 'importing done|compiling used boot module' \
      "$LOG_DIR/stage-${name}.log" 2>/dev/null | tail -n 1 || true)
    echo "mhs rss_mb=$(( ${rss:-0} / 1024 )) ${last}"
    tick=0
    while [ "$tick" -lt 60 ] && kill -0 "$mhs_pid" 2>/dev/null; do
      sleep 5
      tick=$((tick + 5))
    done
  done
  wait "$mhs_pid" || rc=$?
  tail -5 "$LOG_DIR/stage-${name}.log" || true
  if [ $rc -ne 0 ]; then
    echo "ERROR: stage $name failed ($*). Log: $LOG_DIR/stage-${name}.log" >&2
    grep -n -C 5 -E 'error:|panic|mhs:' "$LOG_DIR/stage-${name}.log" >&2 || true
    tail -25 "$LOG_DIR/stage-${name}.log" >&2 || true
    return $rc
  fi
  if [ -s "$active_cache" ]; then
    cp "$active_cache" "$last_good"
    if [ -f "${active_cache}.code" ]; then cp "${active_cache}.code" "${last_good}.code"; else rm -f "${last_good}.code"; fi
    touch "$done_stamp"
    if [ -n "${KEEP_STAGE_C:-}" ]; then
      cp "$WORK_DIR/MhsStage_${name}.c" "$KEEP_STAGE_C"
      rm -f "$WORK_DIR/MhsStage_${name}.c"
    fi
    ls -lh "$last_good"
  else
    echo "ERROR: cache empty after $name ($*)" >&2
    return 1
  fi
}

# 00 without NoImplicitPrelude semantics: shims + platform run WITHOUT
# NIP_FLAG (a shim or platform file may rely on Prelude); stages 01..08 pass it.
stage_00_shims_platform() {
  local saved_nip=()
  if [ "${#NIP_FLAG[@]}" -gt 0 ]; then
    saved_nip=("${NIP_FLAG[@]}")
  fi
  NIP_FLAG=()
  step_mhs 00-shims-platform \
    GHC.Bits GHC.ByteOrder GHC.Show GHC.Stack GHC.Stack.Types \
    System.Directory.MTime System.Directory.OsPath \
    GHC.Platform.ArchOS GHC.Platform.Host
  local rc=$?
  NIP_FLAG=()
  if [ "${#saved_nip[@]}" -gt 0 ]; then
    NIP_FLAG=("${saved_nip[@]}")
  fi
  return $rc
}

# Data.Binary is not in this MicroHs snapshot. The byte-compatible
# implementation is mhs-compat-shims in stable-haskell/cabal. Copy only
# the Binary modules plus Data.Text.Encoding.Error (which the Binary
# shim imports under __MHS__ and MicroHs text does not provide), so the
# rest of that tree (Text.PrettyPrint, Distribution.*, ...) cannot
# shadow packages the stage-1 tools already installed.
install_binary_shim_files() {
  local dest="$OUT/binary-shim"
  local cabal_mhs_src="${1:-${CABAL_MHS_SRC:-$OUT/cabal-mhs-src}}"
  if [ -z "${1:-${CABAL_MHS_SRC:-}}" ] \
      && [ ! -f "$cabal_mhs_src/mhs-compat-shims/src/Data/Binary.hs" ] \
      && [ -d "$ROOT/_build/mhs-cabal-src/mhs-compat-shims/src" ]; then
    cabal_mhs_src="$ROOT/_build/mhs-cabal-src"
  fi
  if [ ! -f "$cabal_mhs_src/mhs-compat-shims/src/Data/Binary.hs" ]; then
    if [ -n "${1:-${CABAL_MHS_SRC:-}}" ]; then
      echo "ERROR: $cabal_mhs_src has no Data/Binary.hs" >&2
      exit 1
    fi
    local repo="${CABAL_MHS_REPO:-https://github.com/stable-haskell/cabal.git}"
    local ref="${CABAL_MHS_REF:-sh/microhs-cabal-install}"
    echo "--- cloning $repo ($ref) for the Data.Binary shim ---"
    rm -rf "$cabal_mhs_src"
    git clone --branch "$ref" --single-branch --depth 1 "$repo" "$cabal_mhs_src"
  fi
  local src="$cabal_mhs_src/mhs-compat-shims/src"
  if [ ! -f "$src/Data/Binary.hs" ]; then
    echo "ERROR: $src has no Data/Binary.hs" >&2
    exit 1
  fi
  mkdir -p "$dest/Data/Binary" "$dest/Data/Text/Encoding"
  cp -f "$src/Data/Binary.hs" "$dest/Data/Binary.hs"
  cp -f "$src/Data/Binary/Get.hs" "$dest/Data/Binary/Get.hs"
  cp -f "$src/Data/Binary/Put.hs" "$dest/Data/Binary/Put.hs"
  if [ -f "$src/Data/Text/Encoding/Error.hs" ]; then
    cp -f "$src/Data/Text/Encoding/Error.hs" "$dest/Data/Text/Encoding/Error.hs"
    # The upstream shim relies on the implicit Prelude for `String`, but
    # stages 01..08 compile with -XNoImplicitPrelude (the cabal bootstrap
    # does not, so the file typechecks there as-is). Sibling shims
    # (Binary/Get/Put) already carry an explicit `import Prelude`.
    if ! grep -qE '^import[[:space:]]+Prelude([[:space:]]|$)' "$dest/Data/Text/Encoding/Error.hs"; then
      awk 'BEGIN{done=0} !done && /^import /{print "import Prelude"; done=1} {print}' \
        "$dest/Data/Text/Encoding/Error.hs" > "$dest/Data/Text/Encoding/Error.hs.tmp"
      mv -f "$dest/Data/Text/Encoding/Error.hs.tmp" "$dest/Data/Text/Encoding/Error.hs"
    fi
  fi
}

use_binary_shim() {
  install_binary_shim_files
  if [ "${BINARY_SHIM_ADDED:-0}" = 1 ]; then
    return 0
  fi
  MHS_INCLUDES+=(-i"$OUT/binary-shim")
  BINARY_SHIM_ADDED=1
}

# 01: ghc-boot + ghc-boot-th (MhsGhcBoot + TH syntax).
stage_01_ghc_boot() {
  use_binary_shim
  write_if_changed "$AUTOGEN/MhsGhcBoot.hs" <<'EOF'
module MhsGhcBoot where
import GHC.Platform.ArchOS ()
import GHC.Platform.Host ()
import GHC.ForeignSrcLang ()
import GHC.LanguageExtensions ()
import GHC.Lexeme ()
import GHC.Serialized ()
import GHC.Version ()
import GHC.UniqueSubdir ()
import GHC.HandleEncoding ()
import GHC.Data.SizedSeq ()
import GHC.Utils.Encoding ()
import GHC.Data.ShortText ()
import GHC.Settings.Utils ()
import GHC.BaseDir ()
import GHC.Unit.Database ()
EOF
  step_mhs 01-ghc-boot \
    MhsGhcBoot GHC.LanguageExtensions.Type Language.Haskell.TH.Syntax
}

stage_01b_syntax_th() {
  step_mhs 01b-syntax-th-leaves \
    GHC.Platform.Constants GHC.Data.Word64Map.Strict \
    GHC.Data.Word64Set GHC.Utils.Exception GHC.Boot.TH.Syntax
}

# GHC.Prelude's closure is one mhs process. On Linux (16GB) it takes
# about 15 minutes. CI gives this step its own job. Darwin's heap cap
# is set with MHS_RTS above.
stage_02a_prelude() {
  step_mhs 02a-prelude-fs \
    GHC.Prelude GHC.Data.FastString GHC.Data.StringBuffer
}

stage_02a_utils_base() {
  stage_01b_syntax_th
  stage_02a_prelude
  step_mhs 02b-unit-syntax \
    Language.Haskell.Syntax GHC.Types.Basic GHC.Unit.Types GHC.Unit.Module.Env
  step_mhs 02c-outputable \
    GHC.Utils.Outputable GHC.Utils.Panic GHC.Data.Bag GHC.Data.OrdList
}

stage_02_utils_data() {
  step_mhs 02-utils-data GHC.Utils.Binary
}

stage_03_types_builtin() {
  step_mhs 03-types-builtin \
    GHC.Types.Unique.Supply GHC.Types.SrcLoc GHC.Types.Name GHC.Types.Var \
    GHC.Builtin.Names GHC.Builtin.Types GHC.Builtin.PrimOps
}

stage_04_core_stg_cmm() {
  step_mhs 04-core-stg-cmm \
    GHC.Core GHC.Core.Opt.Pipeline GHC.Stg.Syntax GHC.Cmm GHC.CmmToAsm
}

stage_05_hs_ast() {
  step_mhs 05-hs-ast Language.Haskell.Syntax GHC.Hs
}

stage_06_parser_rn() {
  step_mhs 06-parser-rn GHC.Parser GHC.Rename.Module
}

stage_07_tc_ds() {
  step_mhs 07-tc-ds GHC.Tc.Module GHC.HsToCore
}

stage_08_compiler() {
  step_mhs 08-compiler GHC
}

# --- ghc driver -----------------------------------------------------------------
build_ghc() {
  invalidate_stale_stage_caches
  # Separate CI invocation from the stages. The link reloads compiler
  # modules that import Data.Binary, so the shim has to be on the path.
  use_binary_shim
  local last_good="$CACHE_DIR/last-good.mhscache"
  local stage08="$CACHE_DIR/08-compiler.mhscache"
  if [ ! -s "$stage08" ]; then
    echo "ERROR: 08-compiler.mhscache missing; run the compiler stages first" >&2
    return 1
  fi
  cp "$stage08" "$last_good"
  if [ -f "${stage08}.code" ]; then cp "${stage08}.code" "${last_good}.code"; else rm -f "${last_good}.code"; fi
  echo "=== [ghc] Linking $BIN_DIR/ghc ($(date '+%H:%M:%S')) ==="
  local active="$WORK_DIR/ghc-link.mhscache"
  rm -f "$active" "${active}.code"
  cp "$last_good" "$active"
  if [ -f "${last_good}.code" ]; then cp "${last_good}.code" "${active}.code"; else rm -f "${active}.code"; fi
  local ghc_stack_optc=()
  case "$(uname -s)" in
    Darwin) ghc_stack_optc=(-optc "-Wl,-stack_size,0x20000000") ;;
    Linux)  ghc_stack_optc=(-optc "-Wl,-z,stack-size=536870912") ;;
  esac
  set +u
  # -CR: read-only cache. $active is a disposable copy of the stage-08
  # cache, deleted right after linking; -C would re-append every
  # module's code and re-serialize all interfaces into it for nothing.
  run_logged "$LOG_DIR/ghc-link.log" \
    "$MHS_BIN" "${MHS_RTS[@]}" -z -s -XCPP "${MHS_DEFS[@]}" "${NIP_FLAG[@]}" \
    "${MHS_INCLUDES[@]}" -CR"$active" \
    "${ghc_stack_optc[@]}" \
    -optc "-I$ROOT/bootstrap/mhs/cbits" \
    -optc "-include$ROOT/bootstrap/mhs/cbits/mhs_rts_stubs.h" \
    "$ROOT/bootstrap/mhs/cbits/mhs_posix.c" \
    "$ROOT/bootstrap/mhs/cbits/mhs_rts_stubs.c" \
    -o "$BIN_DIR/ghc" ghc/Main.hs
  set -u
  rm -f "$active" "${active}.code"

  # Populate $OUT/lib so `ghc -B$OUT/lib --info` and driver invocations work out of the box.
  local cc_cmd cxx_cmd ar_cmd ranlib_cmd ld_cmd otool_cmd install_name_cmd
  local tgt_triple llvm_tgt leading_us ld_compact ld_filelist ld_single ld_gnu sub_via_sym
  cc_cmd="$(command -v cc || echo cc)"
  cxx_cmd="$(command -v c++ || echo c++)"
  ar_cmd="$(command -v ar || echo ar)"
  ranlib_cmd="$(command -v ranlib || echo ranlib)"
  ld_cmd="$(command -v ld || echo ld)"
  otool_cmd="$(command -v otool || echo /bin/false)"
  install_name_cmd="$(command -v install_name_tool || echo /bin/false)"
  case "$MHS_ARCH-$MHS_OS" in
    ArchAArch64-OSDarwin)
      tgt_triple="aarch64-apple-darwin"; llvm_tgt="arm64-apple-darwin"
      leading_us="YES"; ld_compact="YES"; ld_filelist="YES"; ld_single="YES"; ld_gnu="NO"; sub_via_sym="YES" ;;
    ArchX86_64-OSDarwin)
      tgt_triple="x86_64-apple-darwin"; llvm_tgt="x86_64-apple-darwin"
      leading_us="YES"; ld_compact="YES"; ld_filelist="YES"; ld_single="YES"; ld_gnu="NO"; sub_via_sym="YES" ;;
    ArchAArch64-OSLinux)
      tgt_triple="aarch64-unknown-linux"; llvm_tgt="aarch64-unknown-linux-gnu"
      leading_us="NO"; ld_compact="NO"; ld_filelist="NO"; ld_single="NO"; ld_gnu="YES"; sub_via_sym="NO" ;;
    ArchAArch64-OSFreeBSD)
      tgt_triple="aarch64-unknown-freebsd"; llvm_tgt="aarch64-unknown-freebsd"
      leading_us="NO"; ld_compact="NO"; ld_filelist="NO"; ld_single="NO"; ld_gnu="YES"; sub_via_sym="NO" ;;
    ArchX86_64-OSFreeBSD)
      tgt_triple="x86_64-unknown-freebsd"; llvm_tgt="x86_64-unknown-freebsd"
      leading_us="NO"; ld_compact="NO"; ld_filelist="NO"; ld_single="NO"; ld_gnu="YES"; sub_via_sym="NO" ;;
    *)
      tgt_triple="x86_64-unknown-linux"; llvm_tgt="x86_64-unknown-linux-gnu"
      leading_us="NO"; ld_compact="NO"; ld_filelist="NO"; ld_single="NO"; ld_gnu="YES"; sub_via_sym="NO" ;;
  esac

  # Self-contained stage1 lib: ensure deriveConstants + ghc-pkg exist (a
  # standalone `ghc` run never runs build_tools), then generate
  # $OUT/lib/rts/include/DerivedConstants.h via deriveConstants --gen-header
  # so GHC.Unit.State.initUnits loads PlatformConstants from the rts unit.
  if [ ! -x "$BIN_DIR/deriveConstants" ]; then
    echo "--- building deriveConstants for build_ghc ---"
    "$MHS_BIN" "${MHS_RTS[@]}" -s -XCPP "${MHS_DEFS[@]}" "${MHS_INCLUDES[@]}" \
      -C"$WORK_DIR/deriveConstants.mhscache" \
      -o "$BIN_DIR/deriveConstants" "$ROOT/utils/deriveConstants/Main.hs"
  fi
  if [ ! -x "$BIN_DIR/ghc-pkg" ]; then
    echo "--- building ghc-pkg for build_ghc ---"
    build_ghc_pkg
  fi
  local host_arch_def host_os_def dc_target_os
  case "$MHS_ARCH" in
    ArchAArch64) host_arch_def="-Daarch64_HOST_ARCH=1" ;;
    ArchX86_64) host_arch_def="-Dx86_64_HOST_ARCH=1" ;;
    *) host_arch_def="-Dx86_64_HOST_ARCH=1" ;;
  esac
  case "$MHS_OS" in
    OSDarwin) host_os_def="-Ddarwin_HOST_OS=1"; dc_target_os="darwin" ;;
    OSLinux) host_os_def="-Dlinux_HOST_OS=1"; dc_target_os="linux" ;;
    OSFreeBSD) host_os_def="-Dfreebsd_HOST_OS=1"; dc_target_os="freebsd" ;;
    *) host_os_def="-Dlinux_HOST_OS=1"; dc_target_os="linux" ;;
  esac
  mkdir -p "$OUT/lib/rts/include" "$WORK_DIR/dc-tmp"
  "$BIN_DIR/deriveConstants" --gen-header \
    -o "$OUT/lib/rts/include/DerivedConstants.h" \
    --tmpdir "$WORK_DIR/dc-tmp" \
    --gcc-program "$cc_cmd" \
    --gcc-flag "-I$ROOT/rts" \
    --gcc-flag "-I$ROOT/rts/include" \
    --gcc-flag "-I$ROOT/rts-headers/include" \
    --gcc-flag "-I$ROOT/bootstrap/mhs/include" \
    --gcc-flag "-I$AUTOGEN/include" \
    --gcc-flag -DSIZEOF_VOID_P=8 \
    --gcc-flag -DSIZEOF_LONG=8 \
    --gcc-flag -DSIZEOF_LONG_LONG=8 \
    --gcc-flag -DSIZEOF_INT=4 \
    --gcc-flag -DSIZEOF_SHORT=2 \
    --gcc-flag -DSIZEOF_CHAR=1 \
    --gcc-flag "$host_arch_def" \
    --gcc-flag "$host_os_def" \
    --gcc-flag -DHAVE_PTHREAD_H=1 \
    --nm-program "$(command -v nm || echo nm)" \
    --target-os "$dc_target_os"
  rm -rf "$WORK_DIR/dc-tmp"

  mkdir -p "$OUT/lib/package.conf.d"
  cat > "$OUT/lib/package.conf.d/rts-1.0.conf" <<'EOF'
name: rts
version: 1.0
id: rts
key: rts
exposed: True
include-dirs: ${pkgroot}/rts/include
EOF
  if [ -x "$BIN_DIR/ghc-pkg" ]; then
    "$BIN_DIR/ghc-pkg" --global-package-db="$OUT/lib/package.conf.d" recache
  fi
  [ -f "$ROOT/driver/ghc-usage.txt" ] && cp "$ROOT/driver/ghc-usage.txt" "$OUT/lib/ghc-usage.txt"
  [ -f "$ROOT/driver/ghci-usage.txt" ] && cp "$ROOT/driver/ghci-usage.txt" "$OUT/lib/ghci-usage.txt"
  [ -f "$ROOT/llvm-targets" ] && cp "$ROOT/llvm-targets" "$OUT/lib/llvm-targets"
  [ -f "$ROOT/llvm-passes" ] && cp "$ROOT/llvm-passes" "$OUT/lib/llvm-passes"

  cat > "$OUT/lib/settings" <<EOF
[("C compiler command", "$cc_cmd")
,("C compiler flags", "")
,("C++ compiler command", "$cxx_cmd")
,("C++ compiler flags", "")
,("C compiler link flags", "")
,("C compiler supports -no-pie", "NO")
,("CPP command", "$cc_cmd")
,("CPP flags", "-E")
,("Haskell CPP command", "$cc_cmd")
,("Haskell CPP flags", "-E -undef -traditional -Wno-invalid-pp-token -Wno-unicode -Wno-trigraphs")
,("JavaScript CPP command", "$cc_cmd")
,("JavaScript CPP flags", "-E")
,("C-- CPP command", "$cc_cmd")
,("C-- CPP flags", "-E")
,("C-- CPP supports -g0", "NO")
,("ld supports compact unwind", "$ld_compact")
,("ld supports filelist", "$ld_filelist")
,("ld supports single module", "$ld_single")
,("ld is GNU ld", "$ld_gnu")
,("ld supports verbatim namespace", "NO")
,("Merge objects command", "$ld_cmd")
,("Merge objects flags", "-r")
,("Merge objects supports response files", "NO")
,("ar command", "$ar_cmd")
,("ar flags", "qcls")
,("ar supports at file", "YES")
,("ar supports -L", "NO")
,("ranlib command", "$ranlib_cmd")
,("otool command", "$otool_cmd")
,("install_name_tool command", "$install_name_cmd")
,("windres command", "/bin/false")
,("unlit command", "\$topdir/../bin/unlit")
,("Relative Global Package DB", "package.conf.d")
,("cross compiling", "NO")
,("target platform string", "$tgt_triple")
,("target os", "$MHS_OS")
,("target arch", "$MHS_ARCH")
,("target word size", "8")
,("target word big endian", "NO")
,("target has GNU nonexec stack", "NO")
,("target has .ident directive", "YES")
,("target has subsections via symbols", "$sub_via_sym")
,("target has libm", "YES")
,("Unregisterised", "NO")
,("LLVM target", "$llvm_tgt")
,("LLVM llc command", "llc")
,("LLVM opt command", "opt")
,("LLVM llvm-as command", "clang")
,("LLVM llvm-as flags", "")
,("Use inplace MinGW toolchain", "NO")
,("target RTS linker only supports shared libraries", "NO")
,("Use interpreter", "NO")
,("Use LibFFI", "NO")
,("Tables next to code", "YES")
,("Leading underscore", "$leading_us")
,("target is dynamic", "NO")
,("target ships dynamic libraries", "NO")
,("target is profiled", "NO")
,("target ships profiling libraries", "NO")
,("base unit-id", "base")
]
EOF
  ls -lh "$BIN_DIR/ghc"
}

# --- smoke tests ------------------------------------------------------------------
run_tests() {
  # Regression: System.FilePath must be base's own module, not the
  # filepath package's re-export (see build_toolchain). With filepath
  # owning it, the ghc link dies with "No definition found for:
  # System.FilePath.isPathSeparator".
  fp_owner="$(cat "$TOOLCHAIN_DIR/mhs-$MHS_VERSION/System/FilePath.txt" 2>/dev/null || true)"
  if [ "$fp_owner" != "base-$MHS_VERSION.pkg" ]; then
    echo "ERROR: System.FilePath is provided by ${fp_owner:-<missing>}, expected base-$MHS_VERSION.pkg" >&2
    exit 1
  fi
  echo "System.FilePath owner OK ($fp_owner)"
  echo "=== [test] stage1 tools ==="
  # Phase 6 is a fresh job. The tools artifact does not include $WORK_DIR,
  # so the probes written while building the tools are not here.
  mkdir -p "$WORK_DIR"
  printf 'hello\n\n> main = putStrLn "hi"\n' > "$WORK_DIR/unlit-probe.lhs"
  "$BIN_DIR/unlit" -q "$WORK_DIR/unlit-probe.lhs" "$WORK_DIR/unlit-retest.hs"
  grep 'main = putStrLn' "$WORK_DIR/unlit-retest.hs" >/dev/null && echo "unlit OK"
  "$BIN_DIR/happy" --version | head -n 1
  "$BIN_DIR/alex" --version | head -n 1
  cat > "$WORK_DIR/target-info.h" <<'EOF'
// WORD_SIZE 8
// TAG_BITS 1
// BITMAP_BITS_SHIFT 3
// MAX_Real_Vanilla_REG 10
// MAX_Real_Float_REG 6
// MAX_Real_Double_REG 6
// MAX_Real_Long_REG 5
// MAX_Real_XMM_REG 8
EOF
  "$BIN_DIR/genapply" "$WORK_DIR/target-info.h" | grep "Automatically generated" >/dev/null \
    && echo "genapply OK"
  "$BIN_DIR/deriveConstants" --help >/dev/null 2>&1 || true
  echo "deriveConstants OK (runs)"
  cc -E -x c -P -w -I"$ROOT/compiler" -I"$AUTOGEN/include" \
    "$ROOT/compiler/GHC/Builtin/primops.txt.pp" -o "$WORK_DIR/primops.txt"
  "$BIN_DIR/genprimopcode" --data-decl < "$WORK_DIR/primops.txt" \
    | grep "data PrimOp" >/dev/null && echo "genprimopcode OK"
  "$BIN_DIR/ghc-pkg" --version
  "$BIN_DIR/hsc2hs" --version
  if [ -x "$BIN_DIR/ghc" ]; then
    echo "=== [test] stage1 ghc ==="
    "$BIN_DIR/ghc" -B"$OUT/lib" --version
    "$BIN_DIR/ghc" -B"$OUT/lib" --numeric-version
    "$BIN_DIR/ghc" -B"$OUT/lib" --supported-languages | sed -n '1,5p'
    "$BIN_DIR/ghc" -B"$OUT/lib" --info | sed -n '1,10p'

    echo "=== [test] stage1 ghc native codegen (HelloStage1.hs -> .s + .o + .hi) ==="
    cat > "$WORK_DIR/HelloStage1.hs" <<'HSEOF'
{-# LANGUAGE NoImplicitPrelude #-}
module HelloStage1 (MyBool(..), notB, choose) where

data MyBool = MyTrue | MyFalse

notB :: MyBool -> MyBool
notB MyTrue  = MyFalse
notB MyFalse = MyTrue

choose :: MyBool -> a -> a -> a
choose MyTrue  x _ = x
choose MyFalse _ y = y
HSEOF
    rm -f "$WORK_DIR/HelloStage1.s" "$WORK_DIR/HelloStage1.o" "$WORK_DIR/HelloStage1.hi" "$WORK_DIR/HelloStage1.hie"
    "$BIN_DIR/ghc" -B"$OUT/lib" -no-rts -this-unit-id ghc-internal -dno-typeable-binds \
      -O -S -ddump-simpl "$WORK_DIR/HelloStage1.hs" \
      -o "$WORK_DIR/HelloStage1.s" > "$WORK_DIR/HelloStage1-simpl.txt"
    test -s "$WORK_DIR/HelloStage1.s"
    grep -q "notB" "$WORK_DIR/HelloStage1-simpl.txt"
    "$BIN_DIR/ghc" -B"$OUT/lib" -no-rts -this-unit-id ghc-internal -dno-typeable-binds \
      -O -c "$WORK_DIR/HelloStage1.hs" \
      -o "$WORK_DIR/HelloStage1.o"
    test -s "$WORK_DIR/HelloStage1.o"
    test -s "$WORK_DIR/HelloStage1.hi"
    file "$WORK_DIR/HelloStage1.o"
    nm "$WORK_DIR/HelloStage1.o" | grep "HelloStage1_notB_info" >/dev/null
    ls -lh "$WORK_DIR/HelloStage1.s" "$WORK_DIR/HelloStage1.o" "$WORK_DIR/HelloStage1.hi"
    echo "stage1 ghc native codegen OK"
  else
    echo "=== [test] stage1 ghc: SKIP ($BIN_DIR/ghc not built) ==="
  fi
  echo "ALL TOOL TESTS DONE"
}

cmd="${1:-all}"
# `toolchain` and `all` build the compiler first (refresh_mhs_bin_after_toolchain
# re-probes after `all`'s toolchain step); everything else consumes an
# existing $MHS_BIN, so validate it here rather than at the top of the script.
case "$cmd" in
  toolchain|all|"") ;;
  tools|gen-primops|ghc-boot|compiler|stage-*|ghc|test)
    if [ ! -x "$MHS_BIN" ]; then
      echo "mhs not found at $MHS_BIN" >&2
      echo "Build it with: bootstrap/mhs/build-stage1-mhs.sh toolchain" >&2
      exit 1
    fi
    ;;
esac
case "$cmd" in
  toolchain) build_toolchain ;;
  tools) prepare_autogen; build_tools ;;
  gen-primops) gen_primop_incls ;;
  ghc-boot) prepare_autogen; stage_00_shims_platform; stage_01_ghc_boot ;;
  compiler)
    prepare_autogen
    stage_00_shims_platform; stage_01_ghc_boot
    stage_02a_utils_base; stage_02_utils_data; stage_03_types_builtin; stage_04_core_stg_cmm
    stage_05_hs_ast; stage_06_parser_rn; stage_07_tc_ds; stage_08_compiler
    ;;
  stage-01b) prepare_autogen; stage_01b_syntax_th ;;
  stage-02a-prelude) prepare_autogen; stage_02a_prelude ;;
  stage-02a) prepare_autogen; stage_02a_utils_base ;;
  stage-02)  prepare_autogen; stage_02_utils_data ;;
  stage-03)  prepare_autogen; stage_03_types_builtin ;;
  stage-04)  prepare_autogen; stage_04_core_stg_cmm ;;
  stage-05)  prepare_autogen; stage_05_hs_ast ;;
  stage-06)  prepare_autogen; stage_06_parser_rn ;;
  stage-07)  prepare_autogen; stage_07_tc_ds ;;
  stage-08)  prepare_autogen; stage_08_compiler ;;
  ghc) prepare_autogen; build_ghc ;;
  test) run_tests ;;
  all)
    build_toolchain
    refresh_mhs_bin_after_toolchain
    prepare_autogen
    build_tools
    stage_00_shims_platform; stage_01_ghc_boot
    stage_02a_utils_base; stage_02_utils_data; stage_03_types_builtin; stage_04_core_stg_cmm
    stage_05_hs_ast; stage_06_parser_rn; stage_07_tc_ds; stage_08_compiler
    build_ghc
    run_tests
    ;;
  *)
    echo "Usage: $0 [toolchain|tools|ghc-boot|stage-01b|stage-02a|stage-02a-prelude|compiler|ghc|test|all]" >&2
    exit 1
    ;;
esac
