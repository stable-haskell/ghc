#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# STAGED HEAVY: JSTG re-export for VecOffAddrByteEntry at -O0 and -O1.
# DO NOT RUN during prep. Heavy window only, with VEC_SWEEP_HEAVY=1.
#
# Exact frontend step mirrors scripts/ghc_jvm.py build_steps ("frontend"):
#   <BUILD_ROOT>/frontend/bin/ghc-jvm-frontend --jstg-out <jstg> <opt>
#     -no-link -outputdir <ghc> <Module.hs...>
# run with cwd=<staging src dir holding module copies>. The validator step
# (python3 -m jstg2) is mandatory and cannot be skipped. Requires
# `make frontend` artifacts. Fresh docs are compared against the committed
# response-file set informationally (frontend uniques may differ run to
# run); the sweep consumes the committed docs.
set -eu
if [ "${VEC_SWEEP_HEAVY:-}" != "1" ]; then
  echo "refused: heavy export; rerun with VEC_SWEEP_HEAVY=1 in the heavy window" >&2
  exit 2
fi
if [ "$#" -ne 1 ]; then echo "usage: $0 OUTROOT" >&2; exit 2; fi
OUTROOT=$1
ROOT=$(cd "$(dirname "$0")/../../../../.." && pwd)
BUILD_ROOT=${BUILD_ROOT:-$ROOT/.build}
FE=$BUILD_ROOT/frontend/bin/ghc-jvm-frontend
FIX=$ROOT/tests/primops/fixtures/vecoffaddr-exact
[ -x "$FE" ] || { echo "frontend missing: $FE (run make frontend)" >&2; exit 1; }
mkdir -p "$OUTROOT"
for OPT in O0 O1; do
  TMP=$(mktemp -d /tmp/vecsweep-byte-export-$OPT-XXXXXX)
  trap 'rm -rf "$TMP"' EXIT INT TERM
  mkdir -p "$TMP/src" "$TMP/jstg"
  cp "$FIX/VecOffAddrByteEntry.hs" "$TMP/src/"
  (cd "$TMP/src" && "$FE" --jstg-out "$TMP/jstg" "-$OPT" \
    -no-link -outputdir "$TMP/ghc" VecOffAddrByteEntry.hs \
    >"$OUTROOT/export-byte-$OPT.fe.log" 2>&1)
  (cd "$ROOT" && python3 -m jstg2 "$TMP"/jstg/*.jstg.json \
    >"$OUTROOT/export-byte-$OPT.jstg2.log" 2>&1)
  for D in "$TMP"/jstg/*.jstg.json; do
    cp "$D" "$OUTROOT/export-byte-$OPT-$(basename "$D")"
  done
  sha256sum "$OUTROOT"/export-byte-$OPT-*.jstg.json \
    >"$OUTROOT/export-byte-$OPT.sha256"
  rm -rf "$TMP"
  trap - EXIT INT TERM
done
echo "wrote $OUTROOT/export-byte-O{0,1}-*.jstg.json"
