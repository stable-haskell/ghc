#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# Pinned-native oracle capture for the PrimFloatEncodeSlice corpus (Goal 0028).
# HEAVY-LEASE GATED: run only after the integrator explicitly releases the
# single heavy lease; never alongside the production Main.main4 window.
# Usage:
#   ./capture-native.sh [out-dir]
# Builds PrimFloatEncodeSliceNativeMain.hs with the pinned oracle GHC and runs
# it, writing "<lane> <observed>" lines (lanes 0..85) for byte-for-byte
# comparison with the JVM leg. Fails loudly unless exactly 86 lines capture.
set -eu
FIXTURE_DIR="$(cd "$(dirname "$0")" && pwd)"
ORACLE_GHC="${ORACLE_GHC:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc}"
# Direct pinned route: RTS link needs -liconv; use the declared nix-store
# input only (no nix develop, no ambient SDK). Overridable for qualification.
LIBICONV_DIR="${LIBICONV_DIR:-/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib}"
OUT_DIR="${1:-/tmp/primfloatencode-native}"
LANES=86

mkdir -p "$OUT_DIR"
BIN="$OUT_DIR/primfloatencode-native"
TXT="$OUT_DIR/primfloatencode-native.txt"

echo "oracle GHC: $ORACLE_GHC"
echo "libiconv dir: $LIBICONV_DIR"
"$ORACLE_GHC" --version
timeout 1200 "$ORACLE_GHC" -O1 -L"$LIBICONV_DIR" -i"$FIXTURE_DIR" \
  "$FIXTURE_DIR/PrimFloatEncodeSliceNativeMain.hs" -o "$BIN"
timeout 300 "$BIN" > "$TXT"
LINES="$(wc -l < "$TXT")"
if [ "$LINES" -ne "$LANES" ]; then
  echo "capture incomplete: $LINES lines, expected $LANES" >&2
  exit 1
fi
(cd "$OUT_DIR" && sha256sum primfloatencode-native.txt | tee primfloatencode-native.sha256)
echo "captured $LINES lanes -> $TXT"
