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
CABAL="${CABAL:-$(command -v cabal || true)}"

if [[ -z "${GHC0}" ]]; then
  echo "GHC0 is unset; enter nix develop first" >&2
  exit 1
fi
if [[ -z "${GHC_JVM_SRC:-}" ]]; then
  echo "GHC_JVM_SRC is unset; enter nix develop first" >&2
  exit 1
fi
if [[ -z "$CABAL" ]]; then
  echo "cabal-install not found" >&2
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

{
  echo "=== native GHC bootstrap $(date -u +%Y-%m-%dT%H:%M:%SZ) ==="
  echo "src=$SRC"
  echo "GHC0=$GHC0"
  echo "CABAL=$CABAL"
  echo "timeout=${TIMEOUT_SECS}s jobs=$JOBS"
} | tee "$LOG"

# python timeout wrapper: kill the make process group on expiry; tee the log.
export SRC JOBS GHC0 CABAL LOG TIMEOUT_SECS
python3 - <<'PY'
import os, signal, subprocess, sys, time
src = os.environ["SRC"]
log_path = os.environ["LOG"]
timeout = int(os.environ["TIMEOUT_SECS"])
jobs = os.environ["JOBS"]
argv = [
    "make",
    f"-j{jobs}",
    f"GHC0={os.environ['GHC0']}",
    "USE_SYSTEM_CABAL=1",
    f"CABAL={os.environ['CABAL']}",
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
