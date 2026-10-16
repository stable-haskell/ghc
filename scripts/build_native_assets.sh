#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
#
# Build the current-platform libposixsignal asset for packaged-native jars
# (Goal 0028 packaging, queue 2). Compiles jvm/rts/native/posix_signal.c
# with the pinned Clang route into an owned out dir and prints the pinned
# sha256. No network, no Nix client prerequisite (uses $CC from the
# environment, pinned to clang-wrapper-21 in the dev shell), one bounded
# compiler invocation, sanitized env (credential-bearing variables unset;
# the toolchain env itself is kept so the pinned wrapper keeps working).
#
# Proven argv mirrored (SignalInstallOpsCheck): cc -dynamiclib -O2 -o .../dylib
# posix_signal.c, extended with -std=c11 -Wall -Wextra -Werror (verified
# warning-free) and a bare-filename install-id/soname (no build path baked
# into the link surface).
#
# Usage: scripts/build_native_assets.sh [--out DIR]
#   default DIR: ./build/native-assets
# Prints: toolchain line + ASSET path=... sha256=... (the index pin).

set -eu

OUT=""
while [ $# -gt 0 ]; do
  case "$1" in
    --out)
      OUT="$2"
      shift 2
      ;;
    -h|--help)
      echo "usage: scripts/build_native_assets.sh [--out DIR]" >&2
      exit 0
      ;;
    *)
      echo "REFUSED: unknown argument: $1" >&2
      exit 2
      ;;
  esac
done

# --- sanitized env: unset credential-bearing variables (best effort) ---
# shellcheck disable=SC2086
unset AWS_ACCESS_KEY_ID AWS_SECRET_ACCESS_KEY AWS_SESSION_TOKEN \
  GITHUB_TOKEN GH_TOKEN NPM_TOKEN CARGO_REGISTRY_TOKEN \
  SSH_AUTH_SOCK SSH_AGENT_PID GOOGLE_APPLICATION_CREDENTIALS \
  APPLE_ID_PASSWORD 2>/dev/null || true
for v in $(env | cut -d= -f1); do
  case "$v" in
    *_TOKEN|*_SECRET|*_PASSWORD|*_PASSWD|*_PRIVATE_KEY|*_API_KEY|*_ACCESS_KEY)
      unset "$v" || true
      ;;
  esac
done

ROOT=$(cd "$(dirname "$0")/.." && pwd)
OUT=${OUT:-"$ROOT/build/native-assets"}
SRC="$ROOT/jvm/rts/native/posix_signal.c"

if [ ! -f "$SRC" ]; then
  echo "REFUSED: missing C source: $SRC" >&2
  exit 1
fi

CC=${CC:-clang}
if ! command -v "$CC" >/dev/null 2>&1; then
  echo "REFUSED: no C compiler: CC=$CC not found" >&2
  exit 1
fi

OS=$(uname -s)
ARCH=$(uname -m)
case "$OS/$ARCH" in
  Darwin/arm64|Darwin/aarch64|Darwin/x86_64|Darwin/amd64)
    KEY=darwin64
    FILE=libposixsignal.dylib
    ;;
  Linux/x86_64|Linux/amd64)
    KEY=linux-x86_64
    FILE=libposixsignal.so
    ;;
  Linux/aarch64|Linux/arm64)
    KEY=linux-aarch64
    FILE=libposixsignal.so
    ;;
  *)
    echo "REFUSED: unsupported host for native assets: $OS/$ARCH" >&2
    exit 1
    ;;
esac

DEST="$OUT/native/$KEY/$FILE"
mkdir -p "$OUT/native/$KEY"

echo "toolchain: $("$CC" --version | head -n 1)"
if [ "$KEY" = "darwin64" ]; then
  # shellcheck disable=SC2086
  "$CC" -std=c11 -O2 -Wall -Wextra -Werror -dynamiclib \
    -install_name "$FILE" \
    -o "$DEST" "$SRC"
else
  # shellcheck disable=SC2086
  "$CC" -std=c11 -O2 -Wall -Wextra -Werror -shared -fPIC \
    -Wl,-soname,"$FILE" \
    -o "$DEST" "$SRC"
fi

if [ ! -f "$DEST" ] || [ ! -s "$DEST" ]; then
  echo "REFUSED: build produced no bytes at $DEST" >&2
  exit 1
fi

if command -v shasum >/dev/null 2>&1; then
  SHA=$(shasum -a 256 "$DEST" | cut -d' ' -f1)
elif command -v sha256sum >/dev/null 2>&1; then
  SHA=$(sha256sum "$DEST" | cut -d' ' -f1)
else
  echo "REFUSED: neither shasum nor sha256sum available" >&2
  exit 1
fi

case "$SHA" in
  *[!0-9a-f]*|"")
    echo "REFUSED: bad sha256: $SHA" >&2
    exit 1
    ;;
esac
if [ "${#SHA}" -ne 64 ]; then
  echo "REFUSED: bad sha256 length: $SHA" >&2
  exit 1
fi

echo "ASSET path=$DEST sha256=$SHA"
