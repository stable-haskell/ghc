#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# STAGED HEAVY: JVM sweep run for the OffAddr byte-exact corpus (direct-JSTG).
# DO NOT RUN during prep. Heavy window only, with VEC_SWEEP_HEAVY=1.
#
# Consumes the response-file JSTG set (sweep/byte.jstg.rsp, hashes enforced)
# plus the heavy-window native capture. Exact JVM argv mirrors
# tests/primops/reg_suite.py run_java: heap 512m, tmpdir={work},
# -Xverify:all, -XX:-UsePerfData, -XX:ErrorFile={work}/hs_err_pid%p.log,
# classpath rts:compiler:compiler-test under BUILD_ROOT, entry
# ghcjvm.compiler.VecOffAddrByteCheck in direct mode:
#   --haskell O0.jstg.json O1.jstg.json native.out
# (Main.compile + Linker normal path, owned checking scheduler via
# VecOffAddrHaskellBridge; oracle rows frozen before any JVM arm runs.)
# Caps: wall 120s (JAVA_TIMEOUT), cpu 240s (JAVA_CPU_SECONDS).
set -eu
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
RSP=$SWEEP/byte.jstg.rsp
O0=$(awk '!/^#/ && /O0/ {print $2}' "$RSP")
O1=$(awk '!/^#/ && /O1/ {print $2}' "$RSP")
(cd "$ROOT" && sha256sum -c "$RSP" >/dev/null)
mkdir -p "$OUTROOT"
WORK=$(mktemp -d /tmp/vecsweep-byte-jvm-XXXXXX)
trap 'rm -rf "$WORK"' EXIT INT TERM
[ -f "$NATIVE_OUT" ] || { echo "native capture missing: $NATIVE_OUT" >&2; exit 1; }
"$JAVA" -Xmx512m "-Djava.io.tmpdir=$WORK" -Xverify:all -XX:-UsePerfData \
  "-XX:ErrorFile=$WORK/hs_err_pid%p.log" \
  -cp "$CP" ghcjvm.compiler.VecOffAddrByteCheck --haskell \
  "$ROOT/$O0" "$ROOT/$O1" "$NATIVE_OUT" \
  >"$OUTROOT/jvm-byte.out" 2>"$OUTROOT/jvm-byte.err"
echo "wrote $OUTROOT/jvm-byte.out"
