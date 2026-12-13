#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
#
# Install the already-built unified exe:ghc and validated production
# assets under PREFIX. mk/goal0037-install.mk only exports the make
# variables (values reach this script through the environment, so
# spaces are preserved and no shell ever re-expands them) and runs:
#
#   make -f mk/goal0037-install.mk install-unified PREFIX=/abs/path
#
# Inputs (PREFIX must be non-empty and absolute):
#   EXE_GHC / GHC_JVM_EXE_GHC       built exe:ghc; fallback
#                                   <repo>/.build/goal0037/stage1/ghc.
#                                   An explicitly named missing fails.
#   GHC_LIBDIR / GHC_JVM_GHC_LIBDIR pinned libdir; both set must agree.
#                                   Else validated --print-libdir.
#   GHC_JVM_PRODUCTION_BOOT_JAR     boot jar; else built by
#                                   scripts/production_boot_jar.sh.
#   GHC_JVM_RTS_CLASSES, GHC_JVM_BCPROV_JAR, GHC_JVM_NATIVE_DIR,
#   GHC_JVM_LICENSES_DIR            production assets: all or none.
#                                   None: staged by
#                                   scripts/prepare_production_assets.sh
#                                   (--build-root "$BUILD_ROOT" when set);
#                                   its stdout is parsed, never evaluated.
#                                   The bcprov jar must match the pinned
#                                   bcprov 1.83 SHA-256 (same pin as
#                                   JvmProductionJarInputs and
#                                   prepare_production_assets.sh),
#                                   checked before staging/publishing.
#
# Installed layout (exact):
#   PREFIX/bin/ghc  (byte copy of the real exe; never symlink/wrapper)
#   PREFIX/libexec/ghc-jvm/lib -> pinned libdir (symlink allowed)
#   PREFIX/libexec/ghc-jvm/boot.jar
#   PREFIX/libexec/ghc-jvm/boot.jar.producer-sha256 (only when a
#                                   producer sidecar accompanies the
#                                   boot jar; validated then carried
#                                   byte-identical, never fabricated
#                                   for legacy supplied boot jars)
#   PREFIX/libexec/ghc-jvm/rts-classes/
#   PREFIX/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar
#   PREFIX/libexec/ghc-jvm/nativedir/
#   PREFIX/libexec/ghc-jvm/licenses/
#
# Safety: all inputs are validated before anything is created. The
# tree is staged beside PREFIX and verified before publishing. A fresh
# PREFIX is published by a single rename; into an existing PREFIX only
# collision-free owned paths are renamed in, and any failure rolls
# back exactly those paths and any directories created for them, so
# no partial valid components survive and unrelated content is kept.
# PREFIX containment and the self-copy check use the physical path
# (existing ancestor resolved, symlinked parents included), never the
# lexical spelling. Every path this run creates is recorded by
# device:inode identity and rollback removes only paths still
# carrying that identity, so content raced in or swapped under a
# published path is never deleted.
# Bash only (no Python). Copies prefer APFS CoW (cp -c / cp -Rc) when
# a probe on the staging filesystem proves it; otherwise plain cp.
set -euo pipefail
export LC_ALL=C

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
ROOT="$(dirname "$SCRIPT_DIR")"

BCPROV_PINNED_SHA256="82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb"
fail() { printf 'error: goal0037-install: %s\n' "$*" >&2; exit 1; }
sha256_of() {
  if command -v shasum >/dev/null 2>&1; then shasum -a 256 "$1" | cut -d' ' -f1
  elif command -v sha256sum >/dev/null 2>&1; then sha256sum "$1" | cut -d' ' -f1
  else fail "neither shasum nor sha256sum available to verify pinned bcprov"; fi
}
canon_dir() { (cd "$1" 2>/dev/null && pwd -P); }
count_files() { find "$1" -type f -print | wc -l | tr -d ' '; }
# Device:inode identity of a path (GNU stat, else BSD stat). Rollback
# and publish verification delete only paths still carrying the exact
# identity recorded when this run created them, so a path replaced by
# racing or unrelated content is left untouched, never rm -rf'd.
ino_of() {
  local v
  v=$(stat -c '%d:%i' "$1" 2>/dev/null) || v=$(stat -f '%d:%i' "$1" 2>/dev/null) || return 1
  [ -n "$v" ] || return 1
  printf '%s\n' "$v"
}

# Detached producer sidecar for a boot jar: exactly three
# LF-terminated ASCII lines (ghc-jvm-link=3 / exe_sha256=<64 lowercase
# hex> / jar_sha256=<64 lowercase hex>) over the exact exe and jar
# bytes. $1 = sidecar, $2 = exe, $3 = jar. Fail closed on deviation.
validate_producer_sidecar() {
  local side=$1 exe=$2 jar=$3 line="" n=0 want_e="" want_j=""
  local -a lines=()
  [ -f "$side" ] && [ ! -L "$side" ] && [ -s "$side" ] \
    || fail "producer sidecar '$side' is not a regular non-empty file (symlink refused)"
  if grep -q $'\r' "$side"; then fail "producer sidecar '$side' contains CR line endings; refusing"; fi
  [ -z "$(tail -c 1 "$side")" ] \
    || fail "producer sidecar '$side' does not end with LF; refusing"
  while IFS= read -r line || [ -n "$line" ]; do
    lines+=("$line"); n=$((n + 1))
    [ "$n" -le 3 ] || fail "producer sidecar '$side' has more than 3 lines; refusing"
  done < "$side"
  [ "$n" -eq 3 ] \
    || fail "producer sidecar '$side' must have exactly 3 lines, found $n; refusing"
  [ "${lines[0]}" = "ghc-jvm-link=3" ] \
    || fail "producer sidecar '$side' first line must be exactly ghc-jvm-link=3; refusing"
  [[ "${lines[1]}" =~ ^exe_sha256=([0-9a-f]{64})$ ]] \
    || fail "producer sidecar '$side' second line must be exe_sha256=<64 lowercase hex>; refusing"
  want_e="${BASH_REMATCH[1]}"
  [[ "${lines[2]}" =~ ^jar_sha256=([0-9a-f]{64})$ ]] \
    || fail "producer sidecar '$side' third line must be jar_sha256=<64 lowercase hex>; refusing"
  want_j="${BASH_REMATCH[1]}"
  [ "$(sha256_of "$exe")" = "$want_e" ] \
    || fail "producer sidecar '$side' exe_sha256 does not match exe '$exe'; refusing"
  [ "$(sha256_of "$jar")" = "$want_j" ] \
    || fail "producer sidecar '$side' jar_sha256 does not match jar '$jar'; refusing"
}

# Resolve a path's directory physically, then follow a final symlink
# chain, so the exe/prefix checks below see the real file.
abs_existing() {
  local p=$1 d t i=0
  d=$(cd "$(dirname "$p")" 2>/dev/null && pwd -P) || return 1
  p="$d/$(basename "$p")"
  while [ -L "$p" ]; do
    [ "$i" -lt 40 ] || return 1; i=$((i + 1))
    t=$(readlink "$p") || return 1
    case "$t" in /*) p="$t" ;; *) p="$(dirname "$p")/$t" ;; esac
    [ -e "$p" ] || break
    d=$(cd "$(dirname "$p")" 2>/dev/null && pwd -P) || return 1
    p="$d/$(basename "$p")"
  done
  printf '%s\n' "$p"
}

# Publish tracking for rollback. PUBLISHED holds owned paths renamed
# into PREFIX by this run (verified absent beforehand); CREATED_DIRS
# holds scaffold directories created for them, shallow first.
STAGE=""; STAGE_INO=""; FRESH_PUBLISHED=0; FRESH_INO=""
declare -a PUBLISHED=() PUBLISHED_INO=() CREATED_DIRS=()
# Remove $1 only if it still is the exact object recorded in $2.
# A mismatch (replaced, renamed-in by someone else, now a symlink to
# foreign content) is left alone: rollback must never delete paths
# this run did not publish, or whose identity no longer matches.
rm_owned() {
  local p=$1 want=$2 got=""
  [ -n "$want" ] || return 0
  [ -e "$p" ] || [ -L "$p" ] || return 0
  got=$(ino_of "$p") || return 0
  [ "$got" = "$want" ] || return 0
  rm -rf -- "$p" 2>/dev/null || true
}
rollback() {
  local i
  for ((i = ${#PUBLISHED[@]} - 1; i >= 0; i--)); do
    rm_owned "${PUBLISHED[i]}" "${PUBLISHED_INO[i]:-}"
  done
  PUBLISHED=(); PUBLISHED_INO=()
  if [ "$FRESH_PUBLISHED" -eq 1 ] && [ -n "${PREFIX:-}" ] && [ ! -L "${PREFIX:-}" ]; then
    rm_owned "$PREFIX" "$FRESH_INO"; FRESH_PUBLISHED=0
  fi
  for ((i = ${#CREATED_DIRS[@]} - 1; i >= 0; i--)); do
    rmdir -- "${CREATED_DIRS[i]}" 2>/dev/null || true
  done
  CREATED_DIRS=()
}
on_exit() {
  local rc=$?
  if [ "$rc" -ne 0 ]; then rollback; fi
  if [ -n "$STAGE" ]; then rm_owned "$STAGE" "$STAGE_INO"; fi
  exit "$rc"
}
trap on_exit EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# APFS CoW copies, probed (and content-checked) on the staging fs.
USE_COW=-1
probe_cow() {
  [ "$USE_COW" -lt 0 ] || return 0
  USE_COW=0
  local probe="$STAGE/.cow-probe"
  mkdir -p "$probe/src/sub" "$probe/dst" "$probe/dst2" 2>/dev/null || return 0
  printf 'cow-probe\n' > "$probe/src/f.txt"
  printf 'cow-probe-sub\n' > "$probe/src/sub/g.txt"
  if cp -c "$probe/src/f.txt" "$probe/dst/f.txt" 2>/dev/null \
     && cmp -s "$probe/src/f.txt" "$probe/dst/f.txt" \
     && cp -Rc "$probe/src/." "$probe/dst2/" 2>/dev/null \
     && cmp -s "$probe/src/sub/g.txt" "$probe/dst2/sub/g.txt"; then
    USE_COW=1
  fi
  rm -rf -- "$probe"
}
copy_file() {
  probe_cow
  if [ "$USE_COW" -eq 1 ]; then cp -c "$1" "$2"; else cp "$1" "$2"; fi
}
copy_tree() { # $1 = source dir, $2 = existing empty dest dir
  probe_cow
  if [ "$USE_COW" -eq 1 ]; then cp -Rc "$1/." "$2/"; else cp -R "$1/." "$2/"; fi
}

# Refuse if any existing component of $1 at or below PREFIX is a
# symlink. Publish must never write through a swapped-in link that
# escapes PREFIX; ancestors above PREFIX (e.g. /tmp) are not checked.
check_no_symlink_components() {
  local cur=$PREFIX rest=$1 comp
  if [ -L "$cur" ]; then fail "installed component '$cur' is a symlink; refusing"; fi
  [ "$rest" = "$PREFIX" ] && return 0
  rest="${rest#"$PREFIX"/}"
  while [ -n "$rest" ]; do
    comp="${rest%%/*}"
    if [ "$rest" = "$comp" ]; then rest=""; else rest="${rest#*/}"; fi
    cur="$cur/$comp"
    if [ -L "$cur" ]; then fail "installed component '$cur' is a symlink; refusing"; fi
  done
}

# Create $1 (and missing parents), recording each directory created.
ensure_dir() {
  local target=$1 cur=$1 i
  check_no_symlink_components "$target"
  if [ -d "$target" ]; then check_no_symlink_components "$target"; return 0; fi
  local -a missing=()
  while [ ! -d "$cur" ]; do
    if [ -e "$cur" ] || [ -L "$cur" ]; then
      fail "installed component '$cur' exists and is not a directory; refusing"
    fi
    missing+=("$cur"); cur=$(dirname "$cur")
  done
  for ((i = ${#missing[@]} - 1; i >= 0; i--)); do
    mkdir "${missing[i]}" || fail "cannot create directory '${missing[i]}'"
    CREATED_DIRS+=("${missing[i]}")
  done
}

# --- PREFIX ---
PREFIX_RAW="${PREFIX:-}"
[ -n "$PREFIX_RAW" ] || fail "PREFIX is unset or empty (usage: make -f mk/goal0037-install.mk install-unified PREFIX=/abs/path)"
case "$PREFIX_RAW" in /*) ;; *) fail "PREFIX='$PREFIX_RAW' is not an absolute path" ;; esac
case "$PREFIX_RAW" in */../*|*/..|*/./*|*/.|*//*) fail "PREFIX='$PREFIX_RAW' contains a dot or empty path component" ;; esac
PREFIX="$PREFIX_RAW"
while [ "$PREFIX" != "/" ] && [ "${PREFIX%/}" != "$PREFIX" ]; do PREFIX="${PREFIX%/}"; done
[ "$PREFIX" != "/" ] || fail "PREFIX is the filesystem root; refusing"
if [ -e "$PREFIX" ] && [ ! -d "$PREFIX" ]; then fail "PREFIX='$PREFIX' exists and is not a directory"; fi

# Physical PREFIX: resolve the existing ancestor (symlinked parents
# such as /tmp aliases included) and append the not-yet-existing
# suffix verbatim (dot/empty components already refused above, so
# suffix components are plain names). All containment and self-copy
# checks use this physical path, never the lexical spelling: a
# lexical guard is bypassed by any symlinked parent aliasing PREFIX
# into or around the repository.
phys_prefix() {
  local p=$1 suf="" d
  while [ ! -d "$p" ]; do
    suf="/${p##*/}$suf"; p=$(dirname "$p")
  done
  d=$(canon_dir "$p") || return 1
  printf '%s%s\n' "$d" "$suf"
}
guard_phys_prefix() { # $1 = physical PREFIX
  local pp=$1
  [ "$pp" != "/" ] || fail "PREFIX is the filesystem root; refusing"
  [ "$pp" != "$ROOT" ] || fail "PREFIX='$PREFIX' is this repository; refusing to install into it"
  case "$ROOT/" in "$pp"/*) fail "PREFIX='$PREFIX' (physical '$pp') contains this repository; refusing to install into it" ;; esac
  case "$pp" in "$ROOT"/*) fail "PREFIX='$PREFIX' (physical '$pp') is inside this repository; refusing to install into it" ;; esac
}
PREFIX_PHYS="$(phys_prefix "$PREFIX")" || fail "PREFIX='$PREFIX' cannot be resolved physically; refusing"
guard_phys_prefix "$PREFIX_PHYS"
if [ -L "$PREFIX" ]; then fail "PREFIX='$PREFIX' is a symlink; refusing"; fi

# --- compiler exe: a real, non-empty, executable regular file ---
EXE="${EXE_GHC:-}"
[ -n "$EXE" ] || EXE="${GHC_JVM_EXE_GHC:-}"
[ -n "$EXE" ] || EXE="$ROOT/.build/goal0037/stage1/ghc"
case "$EXE" in /*) ;; *) EXE="$PWD/$EXE" ;; esac
[ -f "$EXE" ] || fail "compiler exe '$EXE' (EXE_GHC) is not a regular file; build exe:ghc first or set EXE_GHC/GHC_JVM_EXE_GHC"
EXE_ABS="$(abs_existing "$EXE")" || fail "compiler exe '$EXE' cannot be resolved"
[ -f "$EXE_ABS" ] && [ -x "$EXE_ABS" ] && [ -s "$EXE_ABS" ] \
  || fail "compiler exe '$EXE_ABS' (EXE_GHC) is not a real non-empty executable file"
[ "$EXE_ABS" != "$PREFIX_PHYS/bin/ghc" ] || fail "EXE_GHC resolves to PREFIX/bin/ghc itself; refusing self-copy"

# --- pinned libdir ---
LIBDIR="${GHC_LIBDIR:-}" LIBDIR_JVM="${GHC_JVM_GHC_LIBDIR:-}"
if [ -n "$LIBDIR" ] && [ -n "$LIBDIR_JVM" ]; then
  [ -d "$LIBDIR" ] || fail "GHC_LIBDIR='$LIBDIR' is not a directory"
  [ -d "$LIBDIR_JVM" ] || fail "GHC_JVM_GHC_LIBDIR='$LIBDIR_JVM' is not a directory"
  [ "$(canon_dir "$LIBDIR")" = "$(canon_dir "$LIBDIR_JVM")" ] \
    || fail "GHC_LIBDIR='$LIBDIR' and GHC_JVM_GHC_LIBDIR='$LIBDIR_JVM' disagree; refusing mismatched libdir"
fi
[ -n "$LIBDIR" ] || LIBDIR="$LIBDIR_JVM"
if [ -z "$LIBDIR" ]; then
  command -v timeout >/dev/null || fail "no GHC_LIBDIR/GHC_JVM_GHC_LIBDIR set and no 'timeout' command to bound '--print-libdir'; set GHC_LIBDIR to the pinned GHC libdir"
  LIBDIR="$(timeout 60 "$EXE_ABS" --print-libdir 2>/dev/null)" || LIBDIR=""
  [ -n "$LIBDIR" ] || fail "no GHC_LIBDIR/GHC_JVM_GHC_LIBDIR set and '$EXE_ABS --print-libdir' gave no libdir; set GHC_LIBDIR to the pinned GHC libdir"
fi
case "$LIBDIR" in /*) ;; *) LIBDIR="$PWD/$LIBDIR" ;; esac
[ -d "$LIBDIR" ] || fail "libdir '$LIBDIR' (GHC_LIBDIR/GHC_JVM_GHC_LIBDIR) is not a directory"
LIBDIR_ABS="$(canon_dir "$LIBDIR")" || fail "libdir '$LIBDIR' cannot be resolved"
[ -s "$LIBDIR_ABS/settings" ] || fail "libdir '$LIBDIR_ABS' has no non-empty settings file; not a pinned GHC libdir"
[ -d "$LIBDIR_ABS/package.conf.d" ] || fail "libdir '$LIBDIR_ABS' has no package.conf.d directory; not a pinned GHC libdir"
# Match InstalledLayout's startup check before copying anything into PREFIX.
pkg_entries="$(ls -A "$LIBDIR_ABS/package.conf.d")" || fail "cannot list $LIBDIR_ABS/package.conf.d"
[ -n "$pkg_entries" ] || fail "libdir '$LIBDIR_ABS' has an empty package.conf.d directory"

# --- production assets: explicit complete set, or staged+validated ---
RTS="${GHC_JVM_RTS_CLASSES:-}" BCPROV="${GHC_JVM_BCPROV_JAR:-}"
NATIVE="${GHC_JVM_NATIVE_DIR:-}" LICENSES="${GHC_JVM_LICENSES_DIR:-}"
if [ -n "$RTS$BCPROV$NATIVE$LICENSES" ]; then
  [ -n "$RTS" ] && [ -n "$BCPROV" ] && [ -n "$NATIVE" ] && [ -n "$LICENSES" ] \
    || fail "partial production asset set (GHC_JVM_RTS_CLASSES/GHC_JVM_BCPROV_JAR/GHC_JVM_NATIVE_DIR/GHC_JVM_LICENSES_DIR must be supplied together or not at all)"
else
  if [ -n "${BUILD_ROOT:-}" ]; then
    PREP_OUT="$(bash "$ROOT/scripts/prepare_production_assets.sh" --build-root "$BUILD_ROOT")" \
      || fail "scripts/prepare_production_assets.sh failed; refusing to install unvalidated assets"
  else
    PREP_OUT="$(bash "$ROOT/scripts/prepare_production_assets.sh")" \
      || fail "scripts/prepare_production_assets.sh failed; refusing to install unvalidated assets"
  fi
  # Parse its four export lines strictly; never eval script output.
  # Values are single-quote escaped by the producer (' -> '\''), which
  # is undone here by literal substitution of that exact sequence.
  PREP_RTS=""; PREP_BCPROV=""; PREP_NATIVE=""; PREP_LICENSES=""
  SQUOTE="'"; BACKSLASH=$'\x5c'; NEEDLE="${SQUOTE}${BACKSLASH}${SQUOTE}${SQUOTE}"
  while IFS= read -r line; do
    if [[ "$line" =~ ^export\ (GHC_JVM_RTS_CLASSES|GHC_JVM_BCPROV_JAR|GHC_JVM_NATIVE_DIR|GHC_JVM_LICENSES_DIR)=\'(.*)\'$ ]]; then
      VALUE="${BASH_REMATCH[2]//"$NEEDLE"/"$SQUOTE"}"
      case "${BASH_REMATCH[1]}" in
        GHC_JVM_RTS_CLASSES) [ -z "$PREP_RTS" ] || fail "prepare_production_assets.sh repeated GHC_JVM_RTS_CLASSES; refusing"; PREP_RTS="$VALUE" ;;
        GHC_JVM_BCPROV_JAR) [ -z "$PREP_BCPROV" ] || fail "prepare_production_assets.sh repeated GHC_JVM_BCPROV_JAR; refusing"; PREP_BCPROV="$VALUE" ;;
        GHC_JVM_NATIVE_DIR) [ -z "$PREP_NATIVE" ] || fail "prepare_production_assets.sh repeated GHC_JVM_NATIVE_DIR; refusing"; PREP_NATIVE="$VALUE" ;;
        GHC_JVM_LICENSES_DIR) [ -z "$PREP_LICENSES" ] || fail "prepare_production_assets.sh repeated GHC_JVM_LICENSES_DIR; refusing"; PREP_LICENSES="$VALUE" ;;
      esac
    else
      fail "prepare_production_assets.sh wrote an unexpected stdout line; refusing"
    fi
  done <<< "$PREP_OUT"
  [ -n "$PREP_RTS" ] && [ -n "$PREP_BCPROV" ] && [ -n "$PREP_NATIVE" ] && [ -n "$PREP_LICENSES" ] \
    || fail "prepare_production_assets.sh output lacks a non-empty asset path; refusing"
  RTS="$PREP_RTS" BCPROV="$PREP_BCPROV" NATIVE="$PREP_NATIVE" LICENSES="$PREP_LICENSES"
fi
[ -d "$RTS" ] || fail "GHC_JVM_RTS_CLASSES='$RTS' is not a directory"
[ -s "$RTS/ghcjvm/rts/JarMain.class" ] || fail "GHC_JVM_RTS_CLASSES='$RTS' lacks a non-empty ghcjvm/rts/JarMain.class"
[ -n "$(find "$RTS" -type f -name '*.class' -print | head -n 1)" ] || fail "GHC_JVM_RTS_CLASSES='$RTS' contains no .class files"
[ -s "$BCPROV" ] || fail "GHC_JVM_BCPROV_JAR='$BCPROV' is not a non-empty file"
BCPROV_SHA256="$(sha256_of "$BCPROV")" || fail "cannot sha256 GHC_JVM_BCPROV_JAR='$BCPROV'; refusing"
[ "$BCPROV_SHA256" = "$BCPROV_PINNED_SHA256" ] \
  || fail "GHC_JVM_BCPROV_JAR='$BCPROV' sha256 $BCPROV_SHA256 != pinned bcprov 1.83 $BCPROV_PINNED_SHA256; refusing"
[ -d "$NATIVE" ] || fail "GHC_JVM_NATIVE_DIR='$NATIVE' is not a directory"
[ -s "$NATIVE/native.json" ] || fail "GHC_JVM_NATIVE_DIR='$NATIVE' lacks a non-empty native.json"
[ -d "$LICENSES" ] || fail "GHC_JVM_LICENSES_DIR='$LICENSES' is not a directory"
[ -n "$(find "$LICENSES" -type f -print | head -n 1)" ] || fail "GHC_JVM_LICENSES_DIR='$LICENSES' contains no files"
RTS_COUNT="$(count_files "$RTS")" NATIVE_COUNT="$(count_files "$NATIVE")"
LICENSES_COUNT="$(count_files "$LICENSES")"

BOOT="${GHC_JVM_PRODUCTION_BOOT_JAR:-}" BOOT_GENERATED=0
if [ -n "$BOOT" ]; then
  [ -s "$BOOT" ] || fail "GHC_JVM_PRODUCTION_BOOT_JAR='$BOOT' is not a non-empty file"
else BOOT_GENERATED=1; fi
# Producer sidecar accompanying an externally supplied boot jar: if
# present it must validate against this exe and jar, and is carried
# unchanged. If absent the legacy/trusted supplied jar installs with
# no sidecar fabricated (the installed harness preflight refuses
# absent producer evidence where that proof is required).
BOOT_SIDECAR=""; BOOT_SIDECAR_SHIP=0
if [ "$BOOT_GENERATED" -eq 0 ]; then
  CAND_SIDE="${BOOT}.producer-sha256"
  if [ -e "$CAND_SIDE" ] || [ -L "$CAND_SIDE" ]; then
    BOOT_SIDECAR="$CAND_SIDE"; BOOT_SIDECAR_SHIP=1
    validate_producer_sidecar "$BOOT_SIDECAR" "$EXE_ABS" "$BOOT"
  fi
fi

# --- collision preflight: never overwrite, preserve every byte ---
LIBEXEC="$PREFIX/libexec/ghc-jvm"
check_prefix_components() {
  local d p
  for d in "$PREFIX/bin" "$PREFIX/libexec" "$LIBEXEC" "$LIBEXEC/deps"; do
    if [ -L "$d" ]; then fail "installed component '$d' is a symlink; refusing"; fi
    if [ -e "$d" ] && [ ! -d "$d" ]; then fail "installed component '$d' exists and is not a directory; refusing"; fi
  done
  for p in "$PREFIX/bin/ghc" "$LIBEXEC/lib" "$LIBEXEC/boot.jar" "$LIBEXEC/rts-classes" \
           "$LIBEXEC/deps/bcprov-jdk18on-1.83.jar" "$LIBEXEC/nativedir" "$LIBEXEC/licenses"; do
    if [ -e "$p" ] || [ -L "$p" ]; then fail "collision: '$p' already exists; refusing to overwrite (original retained)"; fi
  done
  if [ "$BOOT_SIDECAR_SHIP" -eq 1 ] \
     && { [ -e "$LIBEXEC/boot.jar.producer-sha256" ] || [ -L "$LIBEXEC/boot.jar.producer-sha256" ]; }; then
    fail "collision: '$LIBEXEC/boot.jar.producer-sha256' already exists; refusing to overwrite (original retained)"
  fi
}
if [ -d "$PREFIX" ]; then check_prefix_components; fi

# --- stage beside PREFIX (same filesystem, so publish is rename) ---
PARENT="$(dirname "$PREFIX")"
mkdir -p "$PARENT" || fail "cannot create PREFIX parent '$PARENT'"
STAGE="$(mktemp -d "$PARENT/.goal0037-install.XXXXXX")" || fail "cannot create staging directory under '$PARENT'"
STAGE_INO="$(ino_of "$STAGE")" || fail "cannot record staging directory identity"

if [ "$BOOT_GENERATED" -eq 1 ]; then
  mkdir -p "$STAGE/.incoming" || fail "cannot create boot-jar staging directory"
  GHC_JVM_EXE_GHC="$EXE_ABS" GHC_JVM_GHC_LIBDIR="$LIBDIR_ABS" \
    bash "$ROOT/scripts/production_boot_jar.sh" --out "$STAGE/.incoming/boot.jar" >/dev/null \
    || fail "scripts/production_boot_jar.sh failed to build the production boot jar; refusing to install"
  BOOT="$STAGE/.incoming/boot.jar"
  BOOT_SIDECAR="$BOOT.producer-sha256"; BOOT_SIDECAR_SHIP=1
  validate_producer_sidecar "$BOOT_SIDECAR" "$EXE_ABS" "$BOOT"
fi
[ -s "$BOOT" ] || fail "production boot jar '$BOOT' is missing or empty"

mkdir -p "$STAGE/bin" "$STAGE/libexec/ghc-jvm/deps" "$STAGE/libexec/ghc-jvm/rts-classes" \
         "$STAGE/libexec/ghc-jvm/nativedir" "$STAGE/libexec/ghc-jvm/licenses" \
  || fail "cannot create staging directories"

copy_file "$EXE_ABS" "$STAGE/bin/ghc" || fail "cannot copy compiler exe into staging"
chmod 755 "$STAGE/bin/ghc" || fail "cannot chmod staged bin/ghc"
cmp -s "$EXE_ABS" "$STAGE/bin/ghc" || fail "staged bin/ghc is not byte-identical to EXE_GHC"
ln -s "$LIBDIR_ABS" "$STAGE/libexec/ghc-jvm/lib" || fail "cannot link pinned libdir into staging"
copy_file "$BOOT" "$STAGE/libexec/ghc-jvm/boot.jar" || fail "cannot copy production boot jar into staging"
cmp -s "$BOOT" "$STAGE/libexec/ghc-jvm/boot.jar" || fail "staged boot.jar differs from the production boot jar"
if [ "$BOOT_SIDECAR_SHIP" -eq 1 ]; then
  copy_file "$BOOT_SIDECAR" "$STAGE/libexec/ghc-jvm/boot.jar.producer-sha256" \
    || fail "cannot copy producer sidecar into staging"
  cmp -s "$BOOT_SIDECAR" "$STAGE/libexec/ghc-jvm/boot.jar.producer-sha256" \
    || fail "staged producer sidecar differs from the supplied producer sidecar"
fi
rm -rf -- "$STAGE/.incoming"
copy_tree "$RTS" "$STAGE/libexec/ghc-jvm/rts-classes" || fail "cannot copy RTS classes into staging"
copy_file "$BCPROV" "$STAGE/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar" || fail "cannot copy bcprov jar into staging"
copy_tree "$NATIVE" "$STAGE/libexec/ghc-jvm/nativedir" || fail "cannot copy native assets into staging"
copy_tree "$LICENSES" "$STAGE/libexec/ghc-jvm/licenses" || fail "cannot copy licenses into staging"

if [ -x "$STAGE/bin/ghc" ] && cmp -s "$EXE_ABS" "$STAGE/bin/ghc"; then :; else fail "staged bin/ghc failed verification"; fi
[ -s "$STAGE/libexec/ghc-jvm/lib/settings" ] || fail "staged lib does not resolve to the pinned libdir"
[ -s "$STAGE/libexec/ghc-jvm/boot.jar" ] || fail "staged boot.jar is missing or empty"
if [ "$BOOT_SIDECAR_SHIP" -eq 1 ]; then
  validate_producer_sidecar "$STAGE/libexec/ghc-jvm/boot.jar.producer-sha256" \
    "$STAGE/bin/ghc" "$STAGE/libexec/ghc-jvm/boot.jar"
fi
[ -s "$STAGE/libexec/ghc-jvm/rts-classes/ghcjvm/rts/JarMain.class" ] || fail "staged rts-classes lacks JarMain.class"
[ -s "$STAGE/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar" ] || fail "staged bcprov jar is missing or empty"
[ "$(sha256_of "$STAGE/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar")" = "$BCPROV_PINNED_SHA256" ] \
  || fail "staged bcprov jar sha256 != pinned bcprov 1.83; refusing"
[ -s "$STAGE/libexec/ghc-jvm/nativedir/native.json" ] || fail "staged nativedir lacks native.json"
[ "$(count_files "$STAGE/libexec/ghc-jvm/rts-classes")" = "$RTS_COUNT" ] || fail "staged rts-classes file count differs from source"
[ "$(count_files "$STAGE/libexec/ghc-jvm/nativedir")" = "$NATIVE_COUNT" ] || fail "staged nativedir file count differs from source"
[ "$(count_files "$STAGE/libexec/ghc-jvm/licenses")" = "$LICENSES_COUNT" ] || fail "staged licenses file count differs from source"
[ ! -e "$STAGE/libexec/ghc-jvm/jvm" ] && [ ! -e "$STAGE/libexec/ghc-jvm/frontend" ] \
  && [ ! -e "$STAGE/libexec/ghc-jvm/ghc-jvm-compiler.jar" ] \
  || fail "staging accidentally contains a Java compiler or bootstrap frontend; refusing"
EXTRA_LINKS=""
while IFS= read -r -d '' link; do EXTRA_LINKS="$EXTRA_LINKS $link"; done \
  < <(find "$STAGE" -type l ! -path "$STAGE/libexec/ghc-jvm/lib" -print0)
[ -z "$EXTRA_LINKS" ] || fail "staging contains unexpected symlinks:$EXTRA_LINKS"

# --- publish: fresh PREFIX by one rename; existing PREFIX by renames
# of collision-free owned paths, rolled back on any failure ---
publish_one() {
  local src=$1 dst=$2 sino=""
  if [ -e "$dst" ] || [ -L "$dst" ]; then
    fail "collision: '$dst' already exists; refusing to overwrite (original retained)"
  fi
  sino=$(ino_of "$src") || fail "cannot record identity of staged '$src'"
  mv "$src" "$dst" || fail "cannot publish '$dst'"
  # Ownership check: if a racer created $dst between the test above
  # and mv, mv renamed $src *into* that foreign directory instead of
  # onto $dst, and $dst still carries the foreign identity. Refuse
  # and record nothing: rollback deletes only recorded identities,
  # so the foreign path and its contents stay untouched.
  if [ "$(ino_of "$dst" 2>/dev/null)" != "$sino" ]; then
    fail "published '$dst' identity mismatch (appeared during install); refusing (foreign content retained)"
  fi
  PUBLISHED+=("$dst"); PUBLISHED_INO+=("$sino")
}
# Revalidate immediately before publishing: the physical location
# must be unchanged and still outside the repository, and (existing
# PREFIX) no component or owned path may have appeared or been
# swapped for a symlink since preflight.
PREFIX_PHYS2="$(phys_prefix "$PREFIX")" || fail "PREFIX='$PREFIX' cannot be resolved physically; refusing"
[ "$PREFIX_PHYS2" = "$PREFIX_PHYS" ] \
  || fail "PREFIX physical location changed during install ('$PREFIX_PHYS' -> '$PREFIX_PHYS2'); refusing"
guard_phys_prefix "$PREFIX_PHYS2"
if [ ! -d "$PREFIX" ]; then
  if [ -e "$PREFIX" ] || [ -L "$PREFIX" ]; then
    fail "collision: '$PREFIX' appeared during install; refusing to overwrite (original retained)"
  fi
  mv "$STAGE" "$PREFIX" || fail "cannot publish installed tree to PREFIX='$PREFIX'"
  if [ "$(ino_of "$PREFIX" 2>/dev/null)" != "$STAGE_INO" ]; then
    fail "published PREFIX identity mismatch (appeared during install); refusing (foreign content retained)"
  fi
  FRESH_PUBLISHED=1; FRESH_INO="$STAGE_INO"; STAGE=""; STAGE_INO=""
else
  check_prefix_components
  ensure_dir "$PREFIX/bin"
  ensure_dir "$LIBEXEC/deps"
  check_prefix_components
  publish_one "$STAGE/bin/ghc" "$PREFIX/bin/ghc"
  publish_one "$STAGE/libexec/ghc-jvm/lib" "$LIBEXEC/lib"
  publish_one "$STAGE/libexec/ghc-jvm/boot.jar" "$LIBEXEC/boot.jar"
  if [ "$BOOT_SIDECAR_SHIP" -eq 1 ]; then
    publish_one "$STAGE/libexec/ghc-jvm/boot.jar.producer-sha256" "$LIBEXEC/boot.jar.producer-sha256"
  fi
  publish_one "$STAGE/libexec/ghc-jvm/rts-classes" "$LIBEXEC/rts-classes"
  publish_one "$STAGE/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar" "$LIBEXEC/deps/bcprov-jdk18on-1.83.jar"
  publish_one "$STAGE/libexec/ghc-jvm/nativedir" "$LIBEXEC/nativedir"
  publish_one "$STAGE/libexec/ghc-jvm/licenses" "$LIBEXEC/licenses"
fi

if [ -x "$PREFIX/bin/ghc" ] && cmp -s "$EXE_ABS" "$PREFIX/bin/ghc"; then :; else fail "installed bin/ghc failed post-publish verification"; fi
if [ -s "$LIBEXEC/lib/settings" ] && [ -s "$LIBEXEC/boot.jar" ] \
  && [ -s "$LIBEXEC/rts-classes/ghcjvm/rts/JarMain.class" ] \
  && [ -s "$LIBEXEC/deps/bcprov-jdk18on-1.83.jar" ] \
  && [ -s "$LIBEXEC/nativedir/native.json" ]; then :; else fail "installed layout failed post-publish verification"; fi
if [ "$BOOT_SIDECAR_SHIP" -eq 1 ]; then
  validate_producer_sidecar "$LIBEXEC/boot.jar.producer-sha256" "$PREFIX/bin/ghc" "$LIBEXEC/boot.jar"
fi

# Published and verified: disarm rollback, drop the staging skeleton.
PUBLISHED=(); PUBLISHED_INO=(); CREATED_DIRS=(); FRESH_PUBLISHED=0; FRESH_INO=""; trap - EXIT INT TERM
if [ -n "$STAGE" ]; then rm_owned "$STAGE" "$STAGE_INO"; fi
printf 'goal0037-install: installed %s/bin/ghc (byte-identical to %s)\n' "$PREFIX" "$EXE_ABS"
printf 'goal0037-install: libdir=%s boot=%s rts=%s bcprov=%s native=%s licenses=%s\n' \
  "$LIBDIR_ABS" "$LIBEXEC/boot.jar" "$RTS" "$BCPROV" "$NATIVE" "$LICENSES"
