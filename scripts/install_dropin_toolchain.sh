#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# install_dropin_toolchain.sh: unified zero-Python prefix installer for the
# Goal 0036 drop-in stock toolchain backed by `ghcd`.
#
# Installs a complete, self-locating `$PREFIX/bin/` layout from the
# `native-hs/ghcd/bin/` wrappers plus a caller-supplied `ghcd` binary:
#
#   $PREFIX/bin/ghcd                            (copied from --ghcd)
#   $PREFIX/bin/haskell-language-server-wrapper (stock-HLS drop-in)
#   $PREFIX/bin/haskell-language-server         (symlink -> wrapper)
#   $PREFIX/bin/hls                             (symlink -> wrapper)
#   $PREFIX/bin/ghc                             (stock-GHC drop-in)
#   $PREFIX/bin/ghc-pkg                         (stock ghc-pkg drop-in)
#   $PREFIX/bin/cabal                           (stock cabal-install drop-in)
#   $PREFIX/bin/jvm-unknown-java25-ghc-java     (only with --ghc-java)
#   $PREFIX/install-manifest.txt                (deterministic SHA-256 list)
#
# The installed wrappers resolve the prefix from their own path, so the
# installer copies them verbatim (no substitution step to get wrong).
# Zero Python on this path (INV-COMP-006): POSIX sh plus `install`,
# `ln`, `mkdir`, `sort`, and `sha256sum`/`shasum` only.
#
# All argument and source validation happens BEFORE anything is created,
# so a bad invocation fails closed with a nonzero exit and leaves zero
# partial junk behind. Re-running over an existing prefix is idempotent:
# files are overwritten in place and the manifest is byte-identical.
set -eu

usage() {
  # $1 (optional): error line printed before the usage text.
  if [ "${1-}" != "" ]; then
    printf '%s\n' "install_dropin_toolchain.sh: $1" >&2
  fi
  cat >&2 <<'EOF'
usage: install_dropin_toolchain.sh --prefix <dir> --ghcd <bin> [--ghc-java <bin>]
  --prefix <dir>   destination prefix (created; $PREFIX/bin/ holds the tools)
  --ghcd <bin>     ghcd binary to install as $PREFIX/bin/ghcd (required)
  --ghc-java <bin> optional compilation backend installed as
                   $PREFIX/bin/jvm-unknown-java25-ghc-java
EOF
  if [ "${1-}" != "" ]; then exit 2; else exit 0; fi
}

PREFIX=""
GHCD_SRC=""
GHCD_JAVA_SRC=""

while [ "$#" -gt 0 ]; do
  case "$1" in
    --prefix)
      if [ "${2-}" = "" ]; then usage "missing directory for --prefix"; fi
      PREFIX="$2"; shift 2 ;;
    --prefix=*) PREFIX="${1#--prefix=}"; shift ;;
    --ghcd)
      if [ "${2-}" = "" ]; then usage "missing binary for --ghcd"; fi
      GHCD_SRC="$2"; shift 2 ;;
    --ghcd=*) GHCD_SRC="${1#--ghcd=}"; shift ;;
    --ghc-java)
      if [ "${2-}" = "" ]; then usage "missing binary for --ghc-java"; fi
      GHCD_JAVA_SRC="$2"; shift 2 ;;
    --ghc-java=*) GHCD_JAVA_SRC="${1#--ghc-java=}"; shift ;;
    -h|--help) usage ;;
    --) shift; break ;;
    --*) usage "refusing unknown flag $1" ;;
    -*) usage "refusing unknown flag $1" ;;
    *) usage "refusing unexpected argument $1" ;;
  esac
done

if [ "$#" -gt 0 ]; then
  usage "refusing unexpected argument $1"
fi

# Fail closed before creating anything: every source must resolve first.
if [ "$PREFIX" = "" ]; then
  usage "--prefix <dir> is required"
fi
if [ "$GHCD_SRC" = "" ]; then
  usage "--ghcd <bin> is required"
fi
if [ ! -f "$GHCD_SRC" ]; then
  printf '%s\n' "install_dropin_toolchain.sh: ghcd binary not found: $GHCD_SRC" >&2
  exit 1
fi
if [ "$GHCD_JAVA_SRC" != "" ] && [ ! -f "$GHCD_JAVA_SRC" ]; then
  printf '%s\n' "install_dropin_toolchain.sh: --ghc-java binary not found: $GHCD_JAVA_SRC" >&2
  exit 1
fi

SCRIPT_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
SRC_BIN="$SCRIPT_DIR/../native-hs/ghcd/bin"
for name in ghc ghc-pkg cabal haskell-language-server-wrapper; do
  if [ ! -f "$SRC_BIN/$name" ]; then
    printf '%s\n' "install_dropin_toolchain.sh: wrapper source not found: $SRC_BIN/$name" >&2
    exit 1
  fi
done

if command -v sha256sum >/dev/null 2>&1; then
  HASH_PROG="sha256sum"
elif command -v shasum >/dev/null 2>&1; then
  HASH_PROG="shasum -a 256"
else
  printf '%s\n' "install_dropin_toolchain.sh: no SHA-256 tool found (need sha256sum or shasum)" >&2
  exit 1
fi

BIN="$PREFIX/bin"
mkdir -p "$BIN"

install -m 755 "$GHCD_SRC" "$BIN/ghcd"
for name in ghc ghc-pkg cabal haskell-language-server-wrapper; do
  install -m 755 "$SRC_BIN/$name" "$BIN/$name"
done
if [ "$GHCD_JAVA_SRC" != "" ]; then
  install -m 755 "$GHCD_JAVA_SRC" "$BIN/jvm-unknown-java25-ghc-java"
fi
# Relative targets keep the prefix relocatable; `ln -sf` keeps
# re-installs idempotent.
ln -sf haskell-language-server-wrapper "$BIN/haskell-language-server"
ln -sf haskell-language-server-wrapper "$BIN/hls"

# Deterministic manifest: sorted `<sha256>  bin/<name>` lines over the
# installed payload, no timestamps, so re-installs are byte-identical.
MANIFEST="$PREFIX/install-manifest.txt"
if [ "$GHCD_JAVA_SRC" != "" ]; then
  ENTRIES="bin/cabal bin/ghc bin/ghc-pkg bin/ghcd bin/haskell-language-server-wrapper bin/jvm-unknown-java25-ghc-java"
else
  ENTRIES="bin/cabal bin/ghc bin/ghc-pkg bin/ghcd bin/haskell-language-server-wrapper"
fi
# shellcheck disable=SC2086
(cd "$PREFIX" && $HASH_PROG $ENTRIES) | LC_ALL=C sort >"$MANIFEST.tmp"
mv "$MANIFEST.tmp" "$MANIFEST"

printf '%s\n' "install_dropin_toolchain.sh: installed drop-in toolchain to $PREFIX"
