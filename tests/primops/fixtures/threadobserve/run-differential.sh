#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# threadobserve compiled-Haskell differential driver (Goal 0024, listThreads#).
#
# Phase N: rebuild the 4 captured corpus cases x O0/O1 with the pinned
#   oracle GHC, run with recorded RTS flags, byte-compare against
#   expected/. Any mismatch fails; outputs are never normalized or
#   weakened. The 4 M1 probe sources (ListThreadsMvarGated/DoneKept/
#   ArrayKeeps/Dropped) have no captured outputs and are NOT built here
#   (coordinator-owned capture).
# Phase J: narrow-build the ThreadObserve JVM legs and require
#   threadobserve-checks 72 + threadobserve-emit-checks 30.
# Phase D: probe ThreadObserveEmitCheck `registered` on the narrow-built
#   classes (feeds Phase J outputs). Pre-registration red is reported as
#   an explicit SKIP of the full Haskell path; any other failure fails.
#
# Usage: OUTROOT=/tmp/obs-hs-out tests/primops/fixtures/threadobserve/run-differential.sh
# Writes only under OUTROOT. No network, no nix, no commits.
set -eu

ROOT=$(cd "$(dirname "$0")/../../../.." && pwd)
FIX="$ROOT/tests/primops/fixtures/threadobserve"
OUTROOT=${OUTROOT:-/tmp/obs-hs-out}
export TMPDIR="$OUTROOT/tmp"
mkdir -p "$OUTROOT/tmp"

fail() { echo "DIFFERENTIAL-FAIL: $1" >&2; exit 1; }

# --- Oracle GHC provenance (read-only manifest bind) ---
MANIFEST="$ROOT/artifacts/native-ghc/manifest.json"
GHC=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["binary_path"])' "$MANIFEST")
WANT=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["binary_sha256"])' "$MANIFEST")
[ -x "$GHC" ] || fail "oracle GHC missing: $GHC"
GOT=$(python3 -c 'import hashlib,sys; print(hashlib.sha256(open(sys.argv[1],"rb").read()).hexdigest())' "$GHC")
[ "$GOT" = "$WANT" ] || fail "oracle GHC sha256 skew: $GOT != $WANT"
echo "oracle-ghc $GHC"
"$GHC" --numeric-version

SDK_LIB=/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib
[ -d "$SDK_LIB" ] || fail "macOS SDK lib dir missing: $SDK_LIB"

# --- Phase N: native corpus rebuild + strict byte compare ---
echo "== phase N: native corpus =="
for c in Single Multi CrossCap Snapshot; do
  for l in O0 O1; do
    d="$OUTROOT/diff-native/ListThreads$c-$l"
    mkdir -p "$d/out"
    timeout 300 "$GHC" --make "-$l" -threaded -optl-L"$SDK_LIB" \
      -outputdir "$d/out" -o "$d/prog" "$FIX/ListThreads$c.hs" >"$d/build.log" 2>&1 \
      || fail "native build $c $l (see $d/build.log)"
    if [ "$c" = CrossCap ]; then
      timeout 60 "$d/prog" +RTS -N2 -RTS >"$d/got.out" 2>"$d/got.err" \
        || fail "native run $c $l exit=$?"
    else
      timeout 60 "$d/prog" >"$d/got.out" 2>"$d/got.err" \
        || fail "native run $c $l exit=$?"
    fi
    [ -s "$d/got.err" ] && fail "native run $c $l wrote to stderr"
    cmp -s "$d/got.out" "$FIX/expected/ListThreads$c-$l.out" \
      || fail "native output skew $c $l: $(cat "$d/got.out" | tr '\n' ' ')"
    echo "ok native ListThreads$c-$l"
  done
done

# --- Phase J: narrow JVM legs (retained 24/30) ---
echo "== phase J: narrow JVM feed =="
mkdir -p "$OUTROOT/diff-classes-rts" "$OUTROOT/diff-classes-compiler"
timeout 300 javac --release 25 -Xlint:all -Werror \
  -sourcepath "$ROOT/jvm/rts/src" -d "$OUTROOT/diff-classes-rts" \
  "$ROOT/jvm/rts/src/ghcjvm/rts/ThreadCensus.java" \
  "$ROOT/jvm/rts/src/ghcjvm/rts/ThreadObserveOps.java" \
  "$ROOT/jvm/rts/test/ghcjvm/rts/ThreadObserveCheck.java" \
  || fail "narrow RTS build"
timeout 300 javac --release 25 -Xlint:all -Werror \
  -cp "$OUTROOT/diff-classes-rts" -sourcepath "$ROOT/jvm/compiler/src" \
  -d "$OUTROOT/diff-classes-compiler" \
  "$ROOT/jvm/compiler/src/ghcjvm/compiler/ThreadObserveFamily.java" \
  "$ROOT/jvm/compiler/test/ghcjvm/compiler/ThreadObserveEmitCheck.java" \
  || fail "narrow compiler build"
timeout 120 java -Xmx1g -Xverify:all -cp "$OUTROOT/diff-classes-rts" \
  ghcjvm.rts.ThreadObserveCheck >"$OUTROOT/diff-rts.log" 2>&1 \
  || fail "ThreadObserveCheck run (see $OUTROOT/diff-rts.log)"
grep -q "threadobserve-checks 72" "$OUTROOT/diff-rts.log" \
  || fail "ThreadObserveCheck count skew"
echo "ok narrow ThreadObserveCheck 72"
timeout 120 java -Xmx1g -Xverify:all \
  -cp "$OUTROOT/diff-classes-compiler:$OUTROOT/diff-classes-rts" \
  ghcjvm.compiler.ThreadObserveEmitCheck family "$ROOT" \
  >"$OUTROOT/diff-emit.log" 2>&1 \
  || fail "ThreadObserveEmitCheck family run (see $OUTROOT/diff-emit.log)"
grep -q "threadobserve-emit-checks 30" "$OUTROOT/diff-emit.log" \
  || fail "ThreadObserveEmitCheck family count skew"
echo "ok narrow ThreadObserveEmitCheck family 30"

# --- Phase D: full-path probe on the narrow-built classes ---
echo "== phase D: full Haskell path probe =="
set +e
timeout 120 java -Xmx1g -Xverify:all \
  -cp "$OUTROOT/diff-classes-compiler:$OUTROOT/diff-classes-rts" \
  ghcjvm.compiler.ThreadObserveEmitCheck registered "$ROOT" \
  >"$OUTROOT/diff-registered.log" 2>&1
rc=$?
set -e
if [ $rc -eq 0 ]; then
  echo "DIFFERENTIAL-VERDICT: SKIP full Haskell path (registered; Haskell-entry JVM runner not in slice)"
elif grep -q "registered-supported" "$OUTROOT/diff-registered.log"; then
  echo "DIFFERENTIAL-VERDICT: SKIP full Haskell path (precondition missing: coordinator listThreads# Spec registration)"
else
  fail "registered probe failed unexpectedly (rc=$rc, see $OUTROOT/diff-registered.log)"
fi
echo "DIFFERENTIAL-NATIVE: PASS 8/8 strict byte compares"
echo "DIFFERENTIAL-NARROW: PASS 72/30 retained"
