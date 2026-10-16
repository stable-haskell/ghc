#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# STAGED HEAVY: native oracle capture for the OffAddr lane-exact sweep.
# DO NOT RUN during prep. Heavy window only, with VEC_SWEEP_HEAVY=1.
#
# Exact argv mirrors tests/primops/reg_suite.py leg_native (native kind):
#   <oracle-ghc> --make -O1 -outputdir out -o prog <Main> -L<libiconv>
# run with cwd=<staging tmp holding Entry+Main copies>, then ./prog.
# Caps: build wall 180s (HEAVY_TIMEOUT), run wall 60s (NATIVE_RUN_TIMEOUT).
set -eu
if [ "${VEC_SWEEP_HEAVY:-}" != "1" ]; then
  echo "refused: heavy capture; rerun with VEC_SWEEP_HEAVY=1 in the heavy window" >&2
  exit 2
fi
if [ "$#" -ne 1 ]; then echo "usage: $0 OUTROOT" >&2; exit 2; fi
OUTROOT=$1
ROOT=$(cd "$(dirname "$0")/../../../../.." && pwd)
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
LIBICONV=/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib
FIX=$ROOT/tests/primops/fixtures/vecoffaddr-exact
WANT_GHC=4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483
GOT_GHC=$(sha256sum "$GHC" | cut -d' ' -f1)
[ "$GOT_GHC" = "$WANT_GHC" ] || { echo "oracle digest mismatch" >&2; exit 1; }
[ -d "$LIBICONV" ] || { echo "pinned libiconv dir missing" >&2; exit 1; }
mkdir -p "$OUTROOT"
TMP=$(mktemp -d /tmp/vecsweep-lane-native-XXXXXX)
trap 'rm -rf "$TMP"' EXIT INT TERM
cp "$FIX/VecOffAddrLaneEntry.hs" "$FIX/VecOffAddrLaneNativeMain.hs" "$TMP/"
cd "$TMP"
"$GHC" --make -O1 -outputdir out -o prog VecOffAddrLaneNativeMain.hs "-L$LIBICONV" \
  >"$OUTROOT/native-lane.build.log" 2>&1
./prog >"$OUTROOT/native-lane.out" 2>"$OUTROOT/native-lane.run.err"
sha256sum prog >"$OUTROOT/native-lane.prog.sha256"
wc -l "$OUTROOT/native-lane.out"
