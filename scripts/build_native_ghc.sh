#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Bootstrap the pinned Stable Haskell GHC. One heavy job. Hard wall-clock cap.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
BUILD_DIR="${GHC_BUILD_DIR:-$ROOT/.cache/ghc-native}"
SRC="$BUILD_DIR/src"
LOG="$BUILD_DIR/build.log"
TIMEOUT_SECS="${GHC_BOOTSTRAP_TIMEOUT:-14400}"
JOBS="${GHC_JOBS:-4}"
GHC0="${GHC0:-}"
CABAL0="${CABAL0:-$(command -v cabal || true)}"
CABAL_SRP_REV="01d053ac98e93b24f2f93234f0dbf185c63f1a88"

if [[ -z "${GHC0}" ]]; then
  echo "GHC0 is unset; enter nix develop first" >&2
  exit 1
fi
if [[ -z "${GHC_JVM_SRC:-}" ]]; then
  echo "GHC_JVM_SRC is unset; enter nix develop first" >&2
  exit 1
fi
if [[ -z "$CABAL0" ]]; then
  echo "bootstrap cabal-install (CABAL0) not found" >&2
  exit 1
fi

mkdir -p "$BUILD_DIR"
if [[ ! -d "$SRC/compiler" ]]; then
  echo "copying pinned GHC source from $GHC_JVM_SRC"
  rm -rf "$SRC"
  mkdir -p "$SRC"
  cp -R "$GHC_JVM_SRC"/. "$SRC/"
  chmod -R u+w "$SRC"
fi
# Freeze the floating Cabal SRP branch to the Goal 0000 pin.
# Only the GHC tree's project files; do not walk Cabal's own test fixtures.
for proj in \
  "$SRC"/cabal.project.stage0 \
  "$SRC"/cabal.project.stage1 \
  "$SRC"/cabal.project.stage2.common \
  "$SRC"/cabal.project.stage2.static \
  "$SRC"/cabal.project.stage2.dynamic \
  "$SRC"/cabal.project.stage3
do
  if [[ -f "$proj" ]]; then
    sed -i.bak -e "s/tag: stable-haskell\\/master/tag: ${CABAL_SRP_REV}/g" "$proj"
  fi
done

{
  echo "=== native GHC bootstrap $(date -u +%Y-%m-%dT%H:%M:%SZ) ==="
  echo "src=$SRC"
  echo "GHC0=$GHC0"
  echo "CABAL0=$CABAL0"
  echo "timeout=${TIMEOUT_SECS}s jobs=$JOBS"
} | tee "$LOG"

# python timeout wrapper: kill the make process group on expiry; tee the log.
export SRC JOBS GHC0 CABAL0 LOG TIMEOUT_SECS
python3 - <<'PY'
import os, signal, subprocess, sys, time
src = os.environ["SRC"]
log_path = os.environ["LOG"]
timeout = int(os.environ["TIMEOUT_SECS"])
jobs = os.environ["JOBS"]
argv = [
    "make",
    f"GHC0={os.environ['GHC0']}",
    f"CABAL0={os.environ['CABAL0']}",
    "THREADS=" + jobs,
    "all",
]
start = time.monotonic()
with open(log_path, "ab") as log:
    proc = subprocess.Popen(
        argv,
        cwd=src,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        start_new_session=True,
    )
    assert proc.stdout is not None
    try:
        while True:
            line = proc.stdout.readline()
            if line:
                sys.stdout.buffer.write(line)
                sys.stdout.buffer.flush()
                log.write(line)
                log.flush()
            elif proc.poll() is not None:
                break
            if time.monotonic() - start > timeout:
                for sig in (signal.SIGTERM, signal.SIGKILL):
                    try:
                        os.killpg(proc.pid, sig)
                    except (ProcessLookupError, PermissionError, OSError):
                        try:
                            proc.kill()
                        except Exception:
                            pass
                    time.sleep(1)
                raise SystemExit(f"GHC bootstrap exceeded {timeout}s")
    finally:
        if proc.poll() is None:
            try:
                os.killpg(proc.pid, signal.SIGTERM)
            except (ProcessLookupError, PermissionError, OSError):
                try:
                    proc.kill()
                except Exception:
                    pass
    sys.exit(proc.returncode or 0)
PY
