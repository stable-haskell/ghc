#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Stage pinned production assets (RTS classes, bcprov, native signal
# asset, licenses) under <build-root>/production-stage,
# independently of any legacy Java compiler. Builds no boot jar and no
# compiler; the only build legs are the pinned JDK
# (when no RTS classes are supplied) and build_native_assets.sh (when
# no native asset is supplied). Fail closed on any missing input or
# hash mismatch or missing required libposixsignal exported symbol
# (bounded host nm, names only); a failed run leaves prior stage untouched.
# On success prints export-ready env for the four production inputs.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "${SCRIPT_DIR}/.." && pwd)"
BCPROV_PINNED_SHA256="82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb"
BCPROV_JAR_NAME="bcprov-jdk18on-1.83.jar"
GHC_PINNED_SRC_DEFAULT="/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"

fail() { printf 'error: %s\n' "$*" >&2; exit 1; }

usage() {
  cat >&2 <<'EOF'
usage: prepare_production_assets.sh [--build-root DIR]
  [--rts-classes DIR] [--skip-rts-build] [--bcprov-jar FILE]
  [--bcprov-sha256 HEX] [--native-asset FILE] [--native-builder SCRIPT]
  [--ghc-pinned-src DIR]
defaults: build-root=$BUILD_ROOT or <repo>/.build; bcprov=<build-root>/deps/bcprov-jdk18on-1.83.jar
  (pinned sha256 82cf3a2a...daaafb); ghc-pinned-src=$GHC_PINNED_SRC or the pinned Nix store source.
  RTS is built with scripts/build_production_rts.sh unless --rts-classes/--skip-rts-build is given.
  --bcprov-sha256 overrides the expected bcprov hash (fixture seam; production default is the pin).
  Empty option values are rejected. Relative --build-root resolves against the caller's cwd.
EOF
  exit 2
}

BUILD_ROOT_ARG="${BUILD_ROOT:-}"
RTS_CLASSES_ARG=""
SKIP_RTS_BUILD=0
BCPROV_JAR_ARG=""
BCPROV_SHA256_ARG=""
NATIVE_ASSET_ARG=""
NATIVE_BUILDER_ARG=""
GHC_PINNED_SRC_ARG="${GHC_PINNED_SRC:-}"

while [ $# -gt 0 ]; do
  case "$1" in
    --build-root) [ $# -ge 2 ] || usage; BUILD_ROOT_ARG="$2"; [ -n "$BUILD_ROOT_ARG" ] || usage; shift 2 ;;
    --build-root=*) BUILD_ROOT_ARG="${1#--build-root=}"; [ -n "$BUILD_ROOT_ARG" ] || usage; shift ;;
    --rts-classes) [ $# -ge 2 ] || usage; RTS_CLASSES_ARG="$2"; [ -n "$RTS_CLASSES_ARG" ] || usage; shift 2 ;;
    --rts-classes=*) RTS_CLASSES_ARG="${1#--rts-classes=}"; [ -n "$RTS_CLASSES_ARG" ] || usage; shift ;;
    --skip-rts-build) SKIP_RTS_BUILD=1; shift ;;
    --bcprov-jar) [ $# -ge 2 ] || usage; BCPROV_JAR_ARG="$2"; [ -n "$BCPROV_JAR_ARG" ] || usage; shift 2 ;;
    --bcprov-jar=*) BCPROV_JAR_ARG="${1#--bcprov-jar=}"; [ -n "$BCPROV_JAR_ARG" ] || usage; shift ;;
    --bcprov-sha256) [ $# -ge 2 ] || usage; BCPROV_SHA256_ARG="$2"; [ -n "$BCPROV_SHA256_ARG" ] || usage; shift 2 ;;
    --bcprov-sha256=*) BCPROV_SHA256_ARG="${1#--bcprov-sha256=}"; [ -n "$BCPROV_SHA256_ARG" ] || usage; shift ;;
    --native-asset) [ $# -ge 2 ] || usage; NATIVE_ASSET_ARG="$2"; [ -n "$NATIVE_ASSET_ARG" ] || usage; shift 2 ;;
    --native-asset=*) NATIVE_ASSET_ARG="${1#--native-asset=}"; [ -n "$NATIVE_ASSET_ARG" ] || usage; shift ;;
    --native-builder) [ $# -ge 2 ] || usage; NATIVE_BUILDER_ARG="$2"; [ -n "$NATIVE_BUILDER_ARG" ] || usage; shift 2 ;;
    --native-builder=*) NATIVE_BUILDER_ARG="${1#--native-builder=}"; [ -n "$NATIVE_BUILDER_ARG" ] || usage; shift ;;
    --ghc-pinned-src) [ $# -ge 2 ] || usage; GHC_PINNED_SRC_ARG="$2"; [ -n "$GHC_PINNED_SRC_ARG" ] || usage; shift 2 ;;
    --ghc-pinned-src=*) GHC_PINNED_SRC_ARG="${1#--ghc-pinned-src=}"; [ -n "$GHC_PINNED_SRC_ARG" ] || usage; shift ;;
    -h|--help) usage ;;
    *) printf 'error: unknown argument: %s\n' "$1" >&2; usage ;;
  esac
done

abs_existing() { # DIR-or-FILE must exist; prints absolute path
  local p="$1"
  [ -e "$p" ] || [ -L "$p" ] || return 1
  (cd "$(dirname "$p")" >/dev/null 2>&1 && printf '%s/%s\n' "$(pwd)" "$(basename "$p")")
}
abs_dir_create() { # prints absolute path, creating the directory
  local p="$1"
  case "$p" in /*) ;; *) p="${PWD}/${p}" ;; esac
  mkdir -p "$p"
  (cd "$p" && pwd)
}
NL=$'\n'
CR=$'\r'
no_newline() { case "$1" in *"$NL"*|*"$CR"*) return 1 ;; *) return 0 ;; esac; }

sha256_of() {
  if command -v shasum >/dev/null 2>&1; then shasum -a 256 "$1" | cut -d' ' -f1
  elif command -v sha256sum >/dev/null 2>&1; then sha256sum "$1" | cut -d' ' -f1
  else fail "neither shasum nor sha256sum available"; fi
}

# --- resolve build root (default <repo>/.build) ---
[ -n "$BUILD_ROOT_ARG" ] || BUILD_ROOT_ARG="${REPO}/.build"
no_newline "$BUILD_ROOT_ARG" || fail "--build-root contains a newline"
if [ -e "$BUILD_ROOT_ARG" ] && [ ! -d "$BUILD_ROOT_ARG" ]; then
  fail "--build-root '${BUILD_ROOT_ARG}' exists and is not a directory"
fi
BUILD_ROOT="$(abs_dir_create "$BUILD_ROOT_ARG")"
STAGE="${BUILD_ROOT}/production-stage"
if [ -L "$STAGE" ]; then fail "production stage '${STAGE}' is a symlink; refusing"; fi
if [ -e "$STAGE" ] && [ ! -d "$STAGE" ]; then fail "production stage '${STAGE}' exists and is not a directory"; fi

# --- expected native asset for this host (mirrors build_native_assets.sh) ---
HOST_OS="$(uname -s)"; HOST_ARCH="$(uname -m)"
case "${HOST_OS}/${HOST_ARCH}" in
  Darwin/arm64|Darwin/aarch64|Darwin/x86_64|Darwin/amd64) NATIVE_KEY="darwin64"; NATIVE_FILE="libposixsignal.dylib" ;;
  Linux/x86_64|Linux/amd64) NATIVE_KEY="linux-x86_64"; NATIVE_FILE="libposixsignal.so" ;;
  Linux/aarch64|Linux/arm64) NATIVE_KEY="linux-aarch64"; NATIVE_FILE="libposixsignal.so" ;;
  *) fail "unsupported host for native assets: ${HOST_OS}/${HOST_ARCH}" ;;
esac

# --- signal-library ABI gate (PosixSignalOps POSI_NAMES) ---
# A stale libposixsignal can be hash-consistent with native.json yet lack
# symbols the RTS binds eagerly (e.g. posi_install_with_nocldstop), so
# verify exported names with the bounded host nm before staging. Names
# only; the library is never executed. Darwin nm prefixes symbols with
# '_' and may list undefined references ('U'); Linux may suffix '@@ver'.
check_signal_symbols() { # FILE must define every required posi_* symbol
  local file="$1"
  local nm_out="" normalized="" sym=""
  command -v nm >/dev/null 2>&1 \
    || fail "nm not found on PATH (required to verify exported symbols of ${file}); refusing"
  case "$HOST_OS" in
    Darwin)
      nm_out="$(timeout 15 nm -gU "$file" 2>/dev/null | head -n 100000)" \
        || fail "nm -gU failed for signal library: ${file}; refusing"
      ;;
    Linux)
      nm_out="$(timeout 15 nm -D --defined-only "$file" 2>/dev/null | head -n 100000)" \
        || fail "nm -D --defined-only failed for signal library: ${file}; refusing"
      ;;
    *) fail "unsupported host for signal symbol check: ${HOST_OS}" ;;
  esac
  normalized="$(printf '%s\n' "$nm_out" | awk -v host="$HOST_OS" '
    NF >= 3 && $(NF - 1) == "T" {
      n = $NF
      if (host == "Darwin") {
        if (!sub(/^_/, "", n)) next
      } else sub(/@@.*/, "", n)
      if (n ~ /^posi_/) print n
    }')"
  for sym in posi_abi_version posi_install_with_nocldstop posi_restore \
             posi_describe posi_mask_snapshot posi_lost_eagain posi_lost_error; do
    # Here-string, not `printf | grep -q`: grep exits on the first match,
    # SIGPIPEing a pipeline producer, and pipefail would then report that
    # 141 as a missing symbol on a valid library (transient false negative).
    grep -qx "$sym" <<< "$normalized" \
      || fail "signal library ${file} missing required exported symbol ${sym} (stale or incompatible libposixsignal); refusing"
  done
}

# --- pinned inputs (validate before any build or staging mutation) ---
[ -n "$GHC_PINNED_SRC_ARG" ] || GHC_PINNED_SRC_ARG="$GHC_PINNED_SRC_DEFAULT"
no_newline "$GHC_PINNED_SRC_ARG" || fail "--ghc-pinned-src contains a newline"
GHC_PINNED_SRC="$(abs_existing "$GHC_PINNED_SRC_ARG")" || fail "pinned GHC source not found: ${GHC_PINNED_SRC_ARG} (Nix-pinned source required)"
[ -d "$GHC_PINNED_SRC" ] || fail "pinned GHC source '${GHC_PINNED_SRC}' is not a directory"
for f in LICENSE libraries/base/LICENSE libraries/ghc-internal/LICENSE libraries/ghc-prim/LICENSE libraries/ghc-bignum/LICENSE; do
  [ -s "${GHC_PINNED_SRC}/${f}" ] || fail "pinned GHC license missing or empty: ${GHC_PINNED_SRC}/${f}"
done
[ -s "${REPO}/LICENSE" ] || fail "repository LICENSE missing or empty: ${REPO}/LICENSE"
[ -s "${REPO}/nix/bcprov-1.83.LICENSE.txt" ] || fail "bcprov license missing or empty: nix/bcprov-1.83.LICENSE.txt"

EXPECTED_BCPROV_SHA256="${BCPROV_SHA256_ARG:-$BCPROV_PINNED_SHA256}"
case "$EXPECTED_BCPROV_SHA256" in *[!0-9a-f]*|"") fail "bcprov sha256 must be 64 lowercase hex digits" ;; esac
[ "${#EXPECTED_BCPROV_SHA256}" -eq 64 ] || fail "bcprov sha256 must be 64 lowercase hex digits"

if [ -n "$BCPROV_JAR_ARG" ]; then
  no_newline "$BCPROV_JAR_ARG" || fail "--bcprov-jar contains a newline"
fi
BCPROV_JAR="${BCPROV_JAR_ARG:-${BUILD_ROOT}/deps/${BCPROV_JAR_NAME}}"
# --- stage in a temp tree on the same filesystem, then publish ---
WORK="$(mktemp -d "${BUILD_ROOT}/.production-stage-work.XXXXXX")"
TREE="${WORK}/tree"
PUBLISHED=0
BACKUP=""
cleanup() {
  if [ "$PUBLISHED" -eq 0 ]; then
    rm -rf "$WORK" 2>/dev/null || true
    if [ -n "$BACKUP" ] && [ -e "$BACKUP" ] && [ ! -e "$STAGE" ]; then mv "$BACKUP" "$STAGE" 2>/dev/null || true; fi
  fi
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# Resolve the same hash-pinned Nix input as the development build.
# Keep the GC root in this private work directory until publication.
if [ ! -f "$BCPROV_JAR" ]; then
  if [ -n "$BCPROV_JAR_ARG" ] || [ -n "$RTS_CLASSES_ARG" ] || [ "$SKIP_RTS_BUILD" -eq 1 ]; then
    fail "bcprov jar not found: ${BCPROV_JAR}"
  fi
  (cd "$REPO" && timeout 120 nix build .#bcprov-jdk18on-1-83 --offline --max-jobs 0 --no-write-lock-file -o "$WORK/bcprov-link") >&2 \
    || fail "pinned bcprov is unavailable offline"
  BCPROV_JAR="$WORK/$BCPROV_JAR_NAME"
  cp -L "$WORK/bcprov-link" "$BCPROV_JAR" || fail "cannot stage pinned bcprov"
fi
[ -s "$BCPROV_JAR" ] || fail "bcprov jar missing or empty: ${BCPROV_JAR}"
BCPROV_ABS="$(abs_existing "$BCPROV_JAR")" || fail "bcprov jar not found: ${BCPROV_JAR}"
BCPROV_SHA256="$(sha256_of "$BCPROV_ABS")"
[ "$BCPROV_SHA256" = "$EXPECTED_BCPROV_SHA256" ] \
  || fail "bcprov sha256 ${BCPROV_SHA256} != expected ${EXPECTED_BCPROV_SHA256} (pinned artifact required); refusing"

# The release build must work with no Python interpreter on PATH.
RTS_SRC=""
if [ -n "$RTS_CLASSES_ARG" ]; then
  no_newline "$RTS_CLASSES_ARG" || fail "--rts-classes contains a newline"
  RTS_SRC="$(abs_existing "$RTS_CLASSES_ARG")" || fail "RTS classes dir not found: ${RTS_CLASSES_ARG}"
elif [ "$SKIP_RTS_BUILD" -eq 1 ]; then
  RTS_SRC="${BUILD_ROOT}/jvm/rts"
else
  [ -d "${REPO}/jvm/rts/src" ] || fail "RTS sources missing: ${REPO}/jvm/rts/src"
  RTS_SRC="$WORK/rts"
  bash "$REPO/scripts/build_production_rts.sh" --out "$RTS_SRC" --bcprov-jar "$BCPROV_ABS" >&2 \
    || fail "building production RTS classes failed; refusing to stage"
fi
[ -d "$RTS_SRC" ] || fail "RTS classes dir missing after build: ${RTS_SRC}"
[ -f "${RTS_SRC}/ghcjvm/rts/JarMain.class" ] || fail "RTS classes='${RTS_SRC}' lacks ghcjvm/rts/JarMain.class"
[ -n "$(find "$RTS_SRC" -type f -name '*.class' -print | head -n 1)" ] || fail "RTS classes='${RTS_SRC}' contains no .class files"

mkdir -p "${TREE}/rts-classes" "${TREE}/deps" "${TREE}/nativedir/native/${NATIVE_KEY}" \
  "${TREE}/licenses/ghcjvm" "${TREE}/licenses/bcprov-jdk18on-1.83" "${TREE}/licenses/ghc-9.14/libraries"
cp -R "${RTS_SRC}/." "${TREE}/rts-classes/"
cp "$BCPROV_ABS" "${TREE}/deps/${BCPROV_JAR_NAME}"

# native asset: supplied file, or built by the existing native builder
if [ -n "$NATIVE_ASSET_ARG" ]; then
  no_newline "$NATIVE_ASSET_ARG" || fail "--native-asset contains a newline"
  [ -s "$NATIVE_ASSET_ARG" ] || fail "native asset missing or empty: ${NATIVE_ASSET_ARG}"
  [ "$(basename "$NATIVE_ASSET_ARG")" = "$NATIVE_FILE" ] \
    || fail "native asset must be named ${NATIVE_FILE} for this host: ${NATIVE_ASSET_ARG}"
  [ "$(basename "$(dirname "$NATIVE_ASSET_ARG")")" = "$NATIVE_KEY" ] \
    || fail "native asset must live under a ${NATIVE_KEY}/ directory for this host: ${NATIVE_ASSET_ARG}"
  cp "$NATIVE_ASSET_ARG" "${TREE}/nativedir/native/${NATIVE_KEY}/${NATIVE_FILE}"
else
  BUILDER_ARG="${NATIVE_BUILDER_ARG:-${REPO}/scripts/build_native_assets.sh}"
  no_newline "$BUILDER_ARG" || fail "--native-builder contains a newline"
  BUILDER="$(abs_existing "$BUILDER_ARG")" || fail "native asset builder not found: ${BUILDER_ARG}"
  [ -f "$BUILDER" ] || fail "native asset builder is not a regular file: ${BUILDER}"
  BUILD_OUT="${WORK}/native-build"
  ASSET_LINE="$(sh "$BUILDER" --out "$BUILD_OUT" | grep '^ASSET ')" \
    || fail "native builder produced no ASSET line"
  [ "$(printf '%s\n' "$ASSET_LINE" | wc -l | tr -d ' ')" -eq 1 ] || fail "native builder produced multiple ASSET lines"
  # Real builder prints: ASSET path=<path> sha256=<64 hex>. Anchor the path
  # on the trailing sha256 field so paths containing spaces survive.
  BUILT_PATH="$(printf '%s\n' "$ASSET_LINE" | sed -n 's/^ASSET path=\(.*\) sha256=\([0-9a-f]*\)$/\1/p')"
  BUILT_SHA="$(printf '%s\n' "$ASSET_LINE" | sed -n 's/^ASSET path=\(.*\) sha256=\([0-9a-f]*\)$/\2/p')"
  [ -n "$BUILT_PATH" ] && [ -n "$BUILT_SHA" ] \
    || fail "native builder ASSET line malformed (want 'ASSET path=... sha256=...'): ${ASSET_LINE}"
  case "$BUILT_SHA" in *[!0-9a-f]*|"") fail "native builder sha256 is not lowercase hex: ${BUILT_SHA}" ;; esac
  [ "${#BUILT_SHA}" -eq 64 ] || fail "native builder sha256 must be 64 hex digits: ${BUILT_SHA}"
  [ -s "$BUILT_PATH" ] || fail "native builder output missing or empty: ${BUILT_PATH}"
  [ "$(basename "$BUILT_PATH")" = "$NATIVE_FILE" ] && [ "$(basename "$(dirname "$BUILT_PATH")")" = "$NATIVE_KEY" ] \
    || fail "native builder output is not ${NATIVE_KEY}/${NATIVE_FILE}: ${BUILT_PATH}"
  [ "$(sha256_of "$BUILT_PATH")" = "$BUILT_SHA" ] || fail "native builder sha256 mismatch for ${BUILT_PATH}"
  cp "$BUILT_PATH" "${TREE}/nativedir/native/${NATIVE_KEY}/${NATIVE_FILE}"
fi
check_signal_symbols "${TREE}/nativedir/native/${NATIVE_KEY}/${NATIVE_FILE}"
NATIVE_SHA256="$(sha256_of "${TREE}/nativedir/native/${NATIVE_KEY}/${NATIVE_FILE}")"
[ -s "${TREE}/nativedir/native/${NATIVE_KEY}/${NATIVE_FILE}" ] || fail "staged native asset is empty"
printf '{"schema":1,"assets":[{"path":"native/%s/%s","sha256":"%s","role":"signal"}]}' \
  "$NATIVE_KEY" "$NATIVE_FILE" "$NATIVE_SHA256" > "${TREE}/nativedir/native.json"

# licenses (same layout as the established demo/jar-hello staging)
cp "${REPO}/LICENSE" "${TREE}/licenses/ghcjvm/LICENSE"
cp "${REPO}/nix/bcprov-1.83.LICENSE.txt" "${TREE}/licenses/bcprov-jdk18on-1.83/LICENSE.txt"
for f in LICENSE libraries/base/LICENSE libraries/ghc-internal/LICENSE libraries/ghc-prim/LICENSE libraries/ghc-bignum/LICENSE; do
  d="${TREE}/licenses/ghc-9.14/$(dirname "$f")"
  mkdir -p "$d"
  cp "${GHC_PINNED_SRC}/${f}" "${d}/"
done
{
  echo "# Bundled license texts (build-time copies; the runtime jar needs no store path)"
  echo "# ghcjvm/LICENSE: Apache-2.0 (this repository)"
  echo "# bcprov-jdk18on-1.83/LICENSE.txt: Bouncy Castle MIT-style (see text)"
  echo "# ghc-9.14/*: GHC libraries BSD-3-Clause (see texts)"
  echo "# Pinned GHC source: ${GHC_PINNED_SRC}"
  (cd "${TREE}/licenses" && find . -type f ! -name 'README.md' | LC_ALL=C sort | while IFS= read -r f; do printf '%s  %s\n' "$(sha256_of "${f}")" "$f"; done)
} > "${TREE}/licenses/README.md"

# receipt: relative paths and hashes only (no host paths)
{
  printf 'bcprov_jar=%s\n' "$BCPROV_JAR_NAME"
  printf 'bcprov_sha256=%s\n' "$BCPROV_SHA256"
  printf 'native_path=native/%s/%s\n' "$NATIVE_KEY" "$NATIVE_FILE"
  printf 'native_sha256=%s\n' "$NATIVE_SHA256"
  printf 'rts_jarmain_sha256=%s\n' "$(sha256_of "${TREE}/rts-classes/ghcjvm/rts/JarMain.class")"
  printf 'rts_class_files=%s\n' "$(find "${TREE}/rts-classes" -type f -name '*.class' | wc -l | tr -d ' ')"
  printf 'license_files=%s\n' "$(find "${TREE}/licenses" -type f | wc -l | tr -d ' ')"
} > "${TREE}/production-assets.txt"

# staged-tree verification (fail closed before publication)
[ -f "${TREE}/rts-classes/ghcjvm/rts/JarMain.class" ] || fail "staged RTS lacks ghcjvm/rts/JarMain.class"
[ "$(sha256_of "${TREE}/deps/${BCPROV_JAR_NAME}")" = "$EXPECTED_BCPROV_SHA256" ] || fail "staged bcprov hash mismatch"
grep -q "\"sha256\":\"${NATIVE_SHA256}\"" "${TREE}/nativedir/native.json" || fail "staged native.json hash mismatch"
for f in ghcjvm/LICENSE bcprov-jdk18on-1.83/LICENSE.txt ghc-9.14/LICENSE \
         ghc-9.14/libraries/base/LICENSE ghc-9.14/libraries/ghc-internal/LICENSE \
         ghc-9.14/libraries/ghc-prim/LICENSE ghc-9.14/libraries/ghc-bignum/LICENSE README.md; do
  [ -s "${TREE}/licenses/${f}" ] || fail "staged license missing or empty: licenses/${f}"
done

# Publish under the build lock. Keep the old tree for rollback until the second rename succeeds.
if [ -e "$STAGE" ]; then
  BACKUP="$(mktemp -d "${BUILD_ROOT}/.production-stage-old.XXXXXX")"
  rmdir "$BACKUP"
  mv "$STAGE" "$BACKUP"
fi
if ! mv "$TREE" "$STAGE"; then
  if [ -n "$BACKUP" ] && [ -e "$BACKUP" ] && [ ! -e "$STAGE" ]; then mv "$BACKUP" "$STAGE" || true; BACKUP=""; fi
  fail "failed to publish production stage to ${STAGE}"
fi
PUBLISHED=1
# Publication is committed and the tree was verified above; leftover
# cleanup failures must not turn this success into a reported failure.
if [ -n "$BACKUP" ]; then
  rm -rf "$BACKUP" || printf 'warning: could not remove superseded stage %s\n' "$BACKUP" >&2
  BACKUP=""
fi
trap - EXIT
rm -rf "$WORK" || printf 'warning: could not remove staging work dir %s\n' "$WORK" >&2

printf 'prepare-production-assets: staged %s\n' "$STAGE" >&2
for kv in \
  "GHC_JVM_RTS_CLASSES=${STAGE}/rts-classes" \
  "GHC_JVM_BCPROV_JAR=${STAGE}/deps/${BCPROV_JAR_NAME}" \
  "GHC_JVM_NATIVE_DIR=${STAGE}/nativedir" \
  "GHC_JVM_LICENSES_DIR=${STAGE}/licenses"; do
  name="${kv%%=*}"; value="${kv#*=}"
  escaped="$(printf '%s' "$value" | sed "s/'/'\\\\''/g")"
  printf "export %s='%s'\n" "$name" "$escaped"
done
