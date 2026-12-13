#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Pure-shell production RTS classes leg (Goal 0037): compile every
# jvm/rts/src/**/*.java with the pinned JDK 25 javac and the hash-pinned
# bcprov jar, using exactly the flags of the rts leg in
# scripts/jvm_module_build_fast.py. No jar, no test compilation, no
# Python. --out must be a NEW absolute directory whose parent already
# exists (the caller owns the staging parent): an existing output path
# or symlink is refused, never overwritten or followed. Compilation
# happens in an owned temporary staging directory beside --out; on any
# failure nothing outside that staging tree (and a just-created --out
# being rolled back) is written, and the staging tree is removed.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "${SCRIPT_DIR}/.." && pwd)"
# Same pin as scripts/prepare_production_assets.sh / jvm_module_build_fast.py.
BCPROV_PINNED_SHA256="82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb"
JAVAC_TIMEOUT_SECONDS=1200

fail() { printf 'error: %s\n' "$*" >&2; exit 1; }

usage() {
  cat >&2 <<'EOF'
usage: build_production_rts.sh --out NEW_ABSOLUTE_DIR --bcprov-jar PINNED_JAR
--out must be absolute and not yet exist (existing paths and symlinks are
  refused); its parent must already exist and is never created here.
--bcprov-jar must be an existing regular file matching the pinned sha256
  82cf3a2a...daaafb. Set JAVA_HOME to the pinned JDK 25.
EOF
  exit 2
}

abs_existing() { # path must exist; prints absolute path
  local p="$1"
  [ -e "$p" ] || [ -L "$p" ] || return 1
  (cd "$(dirname "$p")" >/dev/null 2>&1 && printf '%s/%s\n' "$(pwd)" "$(basename "$p")")
}

sha256_of() {
  if command -v shasum >/dev/null 2>&1; then shasum -a 256 "$1" | cut -d' ' -f1
  elif command -v sha256sum >/dev/null 2>&1; then sha256sum "$1" | cut -d' ' -f1
  else fail "neither shasum nor sha256sum available"; fi
}

NL=$'\n'
CR=$'\r'
no_newline() { case "$1" in *"$NL"*|*"$CR"*) return 1 ;; *) return 0 ;; esac; }

command -v timeout >/dev/null 2>&1 || fail "timeout is required to build the RTS"

OUT_ARG=""
BCPROV_ARG=""
EXPECTED_BCPROV_SHA256="$BCPROV_PINNED_SHA256"
SEEN_OUT=0
SEEN_BCPROV=0

while [ $# -gt 0 ]; do
  case "$1" in
    --out) [ $# -ge 2 ] || usage; [ "$SEEN_OUT" -eq 0 ] || usage; SEEN_OUT=1; OUT_ARG="$2"; [ -n "$OUT_ARG" ] || usage; shift 2 ;;
    --out=*) [ "$SEEN_OUT" -eq 0 ] || usage; SEEN_OUT=1; OUT_ARG="${1#--out=}"; [ -n "$OUT_ARG" ] || usage; shift ;;
    --bcprov-jar) [ $# -ge 2 ] || usage; [ "$SEEN_BCPROV" -eq 0 ] || usage; SEEN_BCPROV=1; BCPROV_ARG="$2"; [ -n "$BCPROV_ARG" ] || usage; shift 2 ;;
    --bcprov-jar=*) [ "$SEEN_BCPROV" -eq 0 ] || usage; SEEN_BCPROV=1; BCPROV_ARG="${1#--bcprov-jar=}"; [ -n "$BCPROV_ARG" ] || usage; shift ;;
    -h|--help) usage ;;
    *) printf 'error: unknown argument: %s\n' "$1" >&2; usage ;;
  esac
done
[ "$SEEN_OUT" -eq 1 ] || usage
[ "$SEEN_BCPROV" -eq 1 ] || usage

no_newline "$OUT_ARG" || fail "--out contains a newline"
no_newline "$BCPROV_ARG" || fail "--bcprov-jar contains a newline"

# --- --out: absolute, new, parent pre-owned by the caller ---
case "$OUT_ARG" in /*) ;; *) fail "--out must be an absolute path: ${OUT_ARG}" ;; esac
while [ "$OUT_ARG" != "/" ]; do
  case "$OUT_ARG" in */) OUT_ARG="${OUT_ARG%/}" ;; *) break ;; esac
done
[ -n "$OUT_ARG" ] && [ "$OUT_ARG" != "/" ] || fail "--out must name a new directory below an existing parent"
case "$OUT_ARG" in */.|*/..) fail "--out must name a new directory, not a dot component: ${OUT_ARG}" ;; esac
OUT_PARENT="$(dirname "$OUT_ARG")"
OUT_BASE="$(basename "$OUT_ARG")"
[ -n "$OUT_BASE" ] && [ "$OUT_BASE" != "." ] && [ "$OUT_BASE" != ".." ] \
  || fail "--out must name a new directory: ${OUT_ARG}"
[ -d "$OUT_PARENT" ] \
  || fail "parent of --out does not exist or is not a directory: ${OUT_PARENT} (caller owns the staging parent; refusing to create it)"
if [ -e "$OUT_ARG" ] || [ -L "$OUT_ARG" ]; then
  fail "--out already exists (refusing to overwrite or follow): ${OUT_ARG}"
fi

# --- bcprov: existing regular file matching the pinned hash ---
[ -f "$BCPROV_ARG" ] && [ ! -L "$BCPROV_ARG" ] && [ -s "$BCPROV_ARG" ] \
  || fail "bcprov jar must be an existing non-empty regular file (not a symlink): ${BCPROV_ARG}"
case "$EXPECTED_BCPROV_SHA256" in *[!0-9a-f]*|"") fail "bcprov sha256 must be 64 lowercase hex digits" ;; esac
[ "${#EXPECTED_BCPROV_SHA256}" -eq 64 ] || fail "bcprov sha256 must be 64 lowercase hex digits"
BCPROV_ABS="$(abs_existing "$BCPROV_ARG")" || fail "bcprov jar not found: ${BCPROV_ARG}"
BCPROV_ACTUAL_SHA256="$(sha256_of "$BCPROV_ABS")"
[ "$BCPROV_ACTUAL_SHA256" = "$EXPECTED_BCPROV_SHA256" ] \
  || fail "bcprov sha256 ${BCPROV_ACTUAL_SHA256} != expected ${EXPECTED_BCPROV_SHA256} (pinned artifact required); refusing"

if [ -n "${JAVA_HOME:-}" ]; then
  JAVAC_BIN="${JAVA_HOME}/bin/javac"
else
  JAVAC_BIN="$(command -v javac)" || fail "set JAVA_HOME to the pinned JDK 25"
fi
[ -x "$JAVAC_BIN" ] || fail "javac is not executable: ${JAVAC_BIN}"

# --- sources: every actual RTS .java file, sorted (mirrors the Python leg) ---
SRC_ROOT="${REPO}/jvm/rts/src"
[ -d "$SRC_ROOT" ] && [ ! -L "$SRC_ROOT" ] || fail "RTS sources missing or symlinked: ${SRC_ROOT}"
SOURCES=()
while IFS= read -r src; do
  case "$src" in "${SRC_ROOT}"/*) ;; *) fail "source outside RTS src root: ${src}" ;; esac
  [ -f "$src" ] || fail "RTS source is not a regular file: ${src}"
  SOURCES+=("$src")
done < <(find "$SRC_ROOT" -type f -name '*.java' -print | LC_ALL=C sort)
[ "${#SOURCES[@]}" -gt 0 ] || fail "no .java sources under ${SRC_ROOT}"

# --- owned temporary staging beside --out; bounded cleanup on failure ---
STAGE=""
PUBLISHED=0
OUT_CREATED=0
cleanup() {
  if [ "$PUBLISHED" -eq 0 ]; then
    if [ "$OUT_CREATED" -eq 1 ] && [ -d "$OUT_ARG" ] && [ ! -L "$OUT_ARG" ]; then
      rm -rf "$OUT_ARG" 2>/dev/null || true
    fi
    if [ -n "${STAGE:-}" ] && [ -d "$STAGE" ] && [ ! -L "$STAGE" ]; then
      rm -rf "$STAGE" 2>/dev/null || true
    fi
  fi
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
STAGE="$(mktemp -d "${OUT_PARENT}/.build-production-rts.XXXXXX")" \
  || fail "could not create owned staging directory under ${OUT_PARENT}"
CLASSES="${STAGE}/classes"
mkdir "$CLASSES" || fail "could not create staging classes directory under ${STAGE}"

# Exactly the rts javac argv of scripts/jvm_module_build_fast.py (no jar leg).
timeout -k 10 "$JAVAC_TIMEOUT_SECONDS" "$JAVAC_BIN" \
  -J-Xmx1g \
  -J-XX:ActiveProcessorCount=4 \
  --release 25 \
  -Xlint:all \
  -Werror \
  -d "$CLASSES" \
  -cp "$BCPROV_ABS" \
  "${SOURCES[@]}" \
  || fail "javac failed for production RTS classes; refusing to publish"

[ -f "${CLASSES}/ghcjvm/rts/JarMain.class" ] \
  || fail "compiled RTS classes lack ghcjvm/rts/JarMain.class; refusing to publish"
CLASS_COUNT="$(find "$CLASSES" -type f -name '*.class' | wc -l | tr -d ' ')"
case "$CLASS_COUNT" in *[!0-9]*|"") fail "could not count compiled RTS classes" ;; esac
[ "$CLASS_COUNT" -gt 0 ] || fail "compiled RTS classes contain no .class files; refusing to publish"

# Publish only into a directory created exclusively here (mkdir fails on
# any pre-existing path or symlink, so a raced --out is never followed).
mkdir "$OUT_ARG" || fail "--out appeared or cannot be created exclusively; refusing: ${OUT_ARG}"
OUT_CREATED=1
cp -R "${CLASSES}/." "${OUT_ARG}/" || fail "failed to install RTS classes into ${OUT_ARG}"
[ -f "${OUT_ARG}/ghcjvm/rts/JarMain.class" ] || fail "installed RTS classes lack ghcjvm/rts/JarMain.class"

PUBLISHED=1
trap - EXIT INT TERM
rm -rf "$STAGE" || printf 'warning: could not remove staging work dir %s\n' "$STAGE" >&2

printf 'build-production-rts: ok out=%s class_files=%s sources=%s\n' \
  "$OUT_ARG" "$CLASS_COUNT" "${#SOURCES[@]}"
