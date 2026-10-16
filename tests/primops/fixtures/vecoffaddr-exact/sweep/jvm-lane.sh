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
# JVM argv mirrors run_java with native_access=true: heap 512m,
# tmpdir={work}, -Xverify:all, -XX:-UsePerfData,
# -XX:ErrorFile={work}/hs_err_pid%p.log, --enable-native-access=ALL-UNNAMED,
# classpath rts:compiler:compiler-test under BUILD_ROOT.
#
# ENFORCED caps (not comments): heap = --xmx (default 512m, fixed 512m
# maximum, lower allowed); wall = --timeout (default 120s JAVA_TIMEOUT,
# above-max refused); CPU 240s (JAVA_CPU_SECONDS, RLIMIT_CPU); 16MB/stream
# output caps; deny-default sandbox-exec (no network, no fork); fixed
# minimal env; stdin closed. All via scripts/jvm_sandbox.py launch
# (exactly the declared generated-program route).
# Usage: jvm-lane.sh [--xmx MB] [--timeout S] NATIVE_OUT OUTROOT
set -eu
echo "BLOCKED: VecOffAddrLaneCheck consumer not implemented (Main-owned)" >&2
exit 3
if [ "${VEC_SWEEP_HEAVY:-}" != "1" ]; then
  echo "refused: heavy JVM run; rerun with VEC_SWEEP_HEAVY=1 in the heavy window" >&2
  exit 2
fi
HEAP_MB=512
JAVA_TIMEOUT=120
while [ "$#" -gt 0 ]; do
  case "$1" in
    --xmx)
      [ "$#" -ge 2 ] || { echo "usage: $0 [--xmx MB] [--timeout S] NATIVE_OUT OUTROOT" >&2; exit 2; }
      HEAP_MB=$2; shift 2;;
    --xmx=*)
      HEAP_MB=${1#--xmx=}; shift;;
    --timeout)
      [ "$#" -ge 2 ] || { echo "usage: $0 [--xmx MB] [--timeout S] NATIVE_OUT OUTROOT" >&2; exit 2; }
      JAVA_TIMEOUT=$2; shift 2;;
    --timeout=*)
      JAVA_TIMEOUT=${1#--timeout=}; shift;;
    --) shift; break;;
    --*) echo "unknown flag: $1" >&2; exit 2;;
    *) break;;
  esac
done
if [ "$#" -ne 2 ]; then echo "usage: $0 [--xmx MB] [--timeout S] NATIVE_OUT OUTROOT" >&2; exit 2; fi
case "$HEAP_MB" in
  ''|*[!0-9]*) echo "refused: --xmx must be a positive integer (got '$HEAP_MB')" >&2; exit 2;;
esac
case "$JAVA_TIMEOUT" in
  ''|*[!0-9]*) echo "refused: --timeout must be a positive integer (got '$JAVA_TIMEOUT')" >&2; exit 2;;
esac
if [ "$HEAP_MB" -le 0 ] || [ "$HEAP_MB" -gt 512 ]; then
  echo "refused: --xmx $HEAP_MB exceeds fixed 512m suite-contract maximum (lower values allowed)" >&2
  exit 2
fi
if [ "$JAVA_TIMEOUT" -le 0 ] || [ "$JAVA_TIMEOUT" -gt 120 ]; then
  echo "refused: --timeout $JAVA_TIMEOUT exceeds fixed 120s JAVA_TIMEOUT maximum (lower values allowed)" >&2
  exit 2
fi
NATIVE_OUT=$1
OUTROOT=$2
ROOT=$(cd "$(dirname "$0")/../../../../.." && pwd)
SWEEP=$ROOT/tests/primops/fixtures/vecoffaddr-exact/sweep
BUILD_ROOT=${BUILD_ROOT:-$ROOT/.build}
if [ -n "${JAVA_HOME:-}" ]; then JAVA=$JAVA_HOME/bin/java; else JAVA=$(command -v java || true); fi
[ -n "$JAVA" ] && [ -x "$JAVA" ] || { echo "no executable java (JAVA_HOME/bin/java or PATH java)" >&2; exit 1; }
JDK=$(dirname "$(dirname "$JAVA")")
CP_RTS=$BUILD_ROOT/jvm/rts
CP_COMPILER=$BUILD_ROOT/jvm/compiler
CP_TEST=$BUILD_ROOT/jvm/compiler-test
for M in "$CP_RTS" "$CP_COMPILER" "$CP_TEST"; do
  [ -d "$M" ] || { echo "packaged module missing: $M (heavy window builds rts/compiler/compiler-test first)" >&2; exit 1; }
done
CP=$CP_RTS:$CP_COMPILER:$CP_TEST
command -v python3 >/dev/null 2>&1 || { echo "python3 missing (declared sandbox route)" >&2; exit 1; }
[ -f "$ROOT/scripts/jvm_sandbox.py" ] || { echo "declared sandbox missing" >&2; exit 1; }
RSP=$SWEEP/lane.jstg.rsp
O0=$(awk '!/^#/ && /O0/ {print $2}' "$RSP")
O1=$(awk '!/^#/ && /O1/ {print $2}' "$RSP")
[ -n "$O0" ] && [ -n "$O1" ] || { echo "response file lacks O0/O1 pair" >&2; exit 1; }
mkdir -p "$OUTROOT"
if ! (cd "$ROOT" && sha256sum -c "$RSP" >"$OUTROOT/jvm-lane.rspcheck.log" 2>&1); then
  cat "$OUTROOT/jvm-lane.rspcheck.log" >&2
  echo "response-file hash check failed" >&2
  exit 1
fi
[ -f "$NATIVE_OUT" ] || { echo "native capture missing: $NATIVE_OUT" >&2; exit 1; }
[ -f "$ROOT/$O0" ] && [ -f "$ROOT/$O1" ] || { echo "response-file JSTG doc missing" >&2; exit 1; }
echo "jvm: ghcjvm.compiler.VecOffAddrLaneCheck --haskell (heap ${HEAP_MB}m, wall ${JAVA_TIMEOUT}s, cpu 240s, sandboxed)"
if ! python3 - "$ROOT" "$JAVA" "$JDK" "$CP" "$HEAP_MB" "$JAVA_TIMEOUT" \
    "$ROOT/$O0" "$ROOT/$O1" "$NATIVE_OUT" \
    "$OUTROOT/jvm-lane.out" "$OUTROOT/jvm-lane.err" "$OUTROOT/jvm-lane.hs_err.log" <<'PYEOF'
import sys
from pathlib import Path
sys.path.insert(0, str(Path(sys.argv[1]) / "scripts"))
import jvm_sandbox as sb
(_, root, java, jdk, cp, heap, timeout, o0, o1, native, out_p, err_p,
 hs_err_p) = sys.argv
cp_entries = cp.split(":")
argv = [java, "-Xmx%dm" % int(heap), "-Djava.io.tmpdir={work}",
        "-Xverify:all", "-XX:-UsePerfData",
        "-XX:ErrorFile={work}/hs_err_pid%p.log",
        "--enable-native-access=ALL-UNNAMED",
        "-cp", cp,
        "ghcjvm.compiler.VecOffAddrLaneCheck", "--haskell", o0, o1, native]
readable = [Path(p) for p in cp_entries + [o0, o1, native]]
rec = sb.launch(argv, readable=readable, timeout=float(timeout),
                cpu_seconds=240, jdk=Path(jdk), sandbox=True)
Path(out_p).write_bytes(rec.stdout)
Path(err_p).write_bytes(rec.stderr)
sys.stderr.write("jvm run: status=%r ended=%r stdout=%d stderr=%d fatal_report=%r\n"
                 % (rec.status, rec.ended, len(rec.stdout), len(rec.stderr),
                    rec.fatal_error_report is not None))
if rec.fatal_error_report is not None:
    Path(hs_err_p).write_text(rec.fatal_error_report, encoding="utf-8")
    sys.stderr.write("jvm run: fatal error report written\n")
    sys.exit(1)
if rec.ended is not None or rec.status != 0:
    if b"sandbox_apply" in rec.stderr:
        sys.stderr.write("ENVIRONMENTAL: sandbox-exec denied here; re-run where nested sandboxing works\n")
    sys.exit(1)
PYEOF
then
  echo "JVM run failed (see $OUTROOT/jvm-lane.err)" >&2
  exit 1
fi
echo "wrote $OUTROOT/jvm-lane.out"
