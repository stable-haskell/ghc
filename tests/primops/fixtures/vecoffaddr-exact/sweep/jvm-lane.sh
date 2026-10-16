#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# STAGED HEAVY (BLOCKED): JVM sweep run for the OffAddr lane-exact corpus.
# DO NOT RUN during prep. Blocked until the Main-owned consumer
# ghcjvm.compiler.VecOffAddrLaneCheck lands (no lane consumer exists today;
# cf. jvm/compiler/test/ghcjvm/compiler/VecOffAddrByteCheck.java). When it
# lands with the same CLI shape (direct mode:
#   --haskell O0.jstg.json O1.jstg.json native.out
# linking VecOffAddrLaneEntry.entry over 925 rows via the owned checking
# scheduler), remove the BLOCKED guard below and run with VEC_SWEEP_HEAVY=1.
#
# JVM argv mirrors run_java: heap 512m, tmpdir={work}, -Xverify:all,
# -XX:-UsePerfData, -XX:ErrorFile={work}/hs_err_pid%p.log, classpath
# rts:compiler:compiler-test under BUILD_ROOT.
# Caps: wall 120s (JAVA_TIMEOUT), cpu 240s (JAVA_CPU_SECONDS).
set -eu
echo "BLOCKED: VecOffAddrLaneCheck consumer not implemented (Main-owned)" >&2
exit 3
if [ "${VEC_SWEEP_HEAVY:-}" != "1" ]; then
  echo "refused: heavy JVM run; rerun with VEC_SWEEP_HEAVY=1 in the heavy window" >&2
  exit 2
fi
if [ "$#" -ne 2 ]; then echo "usage: $0 NATIVE_OUT OUTROOT" >&2; exit 2; fi
NATIVE_OUT=$1
OUTROOT=$2
ROOT=$(cd "$(dirname "$0")/../../../../.." && pwd)
SWEEP=$ROOT/tests/primops/fixtures/vecoffaddr-exact/sweep
BUILD_ROOT=${BUILD_ROOT:-$ROOT/.build}
if [ -n "${JAVA_HOME:-}" ]; then JAVA=$JAVA_HOME/bin/java; else JAVA=java; fi
CP=$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/compiler:$BUILD_ROOT/jvm/compiler-test
RSP=$SWEEP/lane.jstg.rsp
O0=$(awk '!/^#/ && /O0/ {print $2}' "$RSP")
O1=$(awk '!/^#/ && /O1/ {print $2}' "$RSP")
(cd "$ROOT" && sha256sum -c "$RSP" >/dev/null)
mkdir -p "$OUTROOT"
WORK=$(mktemp -d /tmp/vecsweep-lane-jvm-XXXXXX)
trap 'rm -rf "$WORK"' EXIT INT TERM
[ -f "$NATIVE_OUT" ] || { echo "native capture missing: $NATIVE_OUT" >&2; exit 1; }
"$JAVA" -Xmx512m "-Djava.io.tmpdir=$WORK" -Xverify:all -XX:-UsePerfData \
  "-XX:ErrorFile=$WORK/hs_err_pid%p.log" \
  -cp "$CP" ghcjvm.compiler.VecOffAddrLaneCheck --haskell \
  "$ROOT/$O0" "$ROOT/$O1" "$NATIVE_OUT" \
  >"$OUTROOT/jvm-lane.out" 2>"$OUTROOT/jvm-lane.err"
echo "wrote $OUTROOT/jvm-lane.out"
