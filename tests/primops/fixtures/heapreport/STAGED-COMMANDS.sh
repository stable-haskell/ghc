#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Heap-overflow report acceptance: QUEUED native capture + JVM execution.
#
# STATUS: staged only, NOT run. Runs behind the integrator's heavy window:
# it refuses to do anything unless HEAVY_WINDOW=1 is set in the environment.
# Shape mirrors tests/primops/test_plusaddr_exec.py (native oracle --make
# -threaded build, then frontend --jstg-out, compiler --jar, launcher --io).
#
# Usage (integrator heavy window only):
#   HEAVY_WINDOW=1 ./staged-commands.sh [-O0|-O1]
# Verdict lines go to stdout; per-stage captures stay under the printed
# work directories on failure and are removed on success.
set -euo pipefail

if [ "${HEAVY_WINDOW:-}" != "1" ]; then
  echo "QUEUED: native capture + JVM execution run behind the integrator's heavy window (set HEAVY_WINDOW=1)" >&2
  exit 2
fi

LEVEL="${1:--O0}"
case "$LEVEL" in
  -O0|-O1) ;;
  *) echo "usage: STAGED-COMMANDS.sh [-O0|-O1]" >&2; exit 2 ;;
esac

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
SRC="$ROOT/tests/primops/fixtures/heapreport/HeapReportMain.hs"
ORACLE_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
export JAVA_HOME=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3
JAVA="$JAVA_HOME/bin/java"
BUILD_ROOT="${BUILD_ROOT:-$ROOT/.build}"
FRONTEND="$BUILD_ROOT/frontend/bin/ghc-jvm-frontend"
RTS_JAR="$BUILD_ROOT/jvm/ghc-jvm-rts.jar"
COMPILER_JAR="$BUILD_ROOT/jvm/ghc-jvm-compiler.jar"

# PREDICTED (confirm against the integrator's Main slice): the JVM stderr
# is the Main.jarBase(program.jar) prefix plus the native double-LF body.
# The report leg only renders the configured programName.
EXPECTED_STDERR='program: Out of memory

'
EXPECTED_STDOUT='heapreport-continued
'

fail=0
native_work="$(mktemp -d -t heapreport-native-XXXXXX)"
jvm_work="$(mktemp -d -t heapreport-jvm-XXXXXX)"
cleanup() {
  rc=$?
  if [ "$fail" -eq 0 ] && [ "$rc" -eq 0 ]; then
    rm -rf "$native_work" "$jvm_work"
  else
    echo "captures kept: $native_work $jvm_work"
  fi
}
trap cleanup EXIT

# Toolchain (heavy): frontend + JVM modules, exactly as the exec tests do.
make --no-print-directory -C "$ROOT" frontend jvm

# --- Native capture: build must succeed; run outcome is recorded truth. ---
cp "$SRC" "$native_work/Main.hs"
(cd "$native_work" && timeout 180 "$ORACLE_GHC" --make "$LEVEL" -threaded \
  -outputdir out -o prog Main.hs >build.log 2>&1)
native_rc=0
(cd "$native_work" && timeout 30 ./prog >stdout.bin 2>stderr.bin) || native_rc=$?
echo "native: exit=$native_rc stdout_bytes=$(wc -c <"$native_work/stdout.bin") stderr_bytes=$(wc -c <"$native_work/stderr.bin")"
echo "native stderr:"; od -c "$native_work/stderr.bin"
echo "native stdout:"; od -c "$native_work/stdout.bin"

# --- JVM execution: stdout marker exact, stderr exact, exit recorded. ---
mkdir -p "$jvm_work/src" "$jvm_work/jstg"
cp "$SRC" "$jvm_work/src/Main.hs"
(cd "$jvm_work/src" && timeout 180 "$FRONTEND" --jstg-out "$jvm_work/jstg" \
  "$LEVEL" -no-link -outputdir "$jvm_work/ghc" Main.hs >"$jvm_work/frontend.log" 2>&1)
timeout 180 "$JAVA" -Xmx1g -cp "$COMPILER_JAR:$RTS_JAR" ghcjvm.compiler.Main \
  --jar "$jvm_work/program.jar" "$jvm_work"/jstg/*.jstg.json >"$jvm_work/compiler.log" 2>&1
jvm_rc=0
timeout 60 "$JAVA" -Xmx1g -cp "$RTS_JAR" ghcjvm.rts.Main --io \
  "$jvm_work/program.jar" Main.main >"$jvm_work/stdout.bin" 2>"$jvm_work/stderr.bin" || jvm_rc=$?
echo "jvm: exit=$jvm_rc (recorded, not asserted)"
printf '%s' "$EXPECTED_STDOUT" | cmp -s "$jvm_work/stdout.bin" - \
  && echo "jvm stdout: exact marker" \
  || { echo "jvm stdout MISMATCH:"; od -c "$jvm_work/stdout.bin"; fail=1; }
printf '%s' "$EXPECTED_STDERR" | cmp -s "$jvm_work/stderr.bin" - \
  && echo "jvm stderr: exact report bytes" \
  || { echo "jvm stderr MISMATCH:"; od -c "$jvm_work/stderr.bin"; fail=1; }

if [ "$fail" -eq 0 ]; then
  echo "heapreport-staged: PASS level=$LEVEL native_exit=$native_rc jvm_exit=$jvm_rc"
else
  echo "heapreport-staged: FAIL level=$LEVEL"
fi
exit "$fail"
