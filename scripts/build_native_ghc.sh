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
import os, selectors, signal, subprocess, sys, time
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
    # R04, Goal 0021. This loop called proc.stdout.readline() FIRST, which
    # blocks, and only checked the deadline afterwards -- so a child producing
    # no output was never measured against the cap at all, and `make native-ghc`
    # did not enforce the wall bound it advertises. The exit branch could also
    # break out before the cap was examined. Measured: a silent child outlived a
    # 2s cap by 30s and the wrapper still exited 0.
    #
    # Now the deadline is checked FIRST, every iteration, and the read waits on
    # a selector with a bounded timeout so the loop wakes whether or not the
    # child says anything. Raw reads are used rather than readline(), because a
    # partial line with no newline would block readline() past the deadline for
    # the same reason.
    sel = selectors.DefaultSelector()
    sel.register(proc.stdout, selectors.EVENT_READ)
    pending = b""
    eof = False

    def emit(chunk):
        sys.stdout.buffer.write(chunk)
        sys.stdout.buffer.flush()
        log.write(chunk)
        log.flush()

    try:
        while True:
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
                if pending:
                    emit(pending + b"\n")
                raise SystemExit(f"GHC bootstrap exceeded {timeout}s")
            remaining = timeout - (time.monotonic() - start)
            data = b""
            if not eof:
                if sel.select(timeout=max(0.0, min(1.0, remaining))):
                    data = os.read(proc.stdout.fileno(), 65536)
                    if not data:
                        # M1b: EOF while the child may still be RUNNING. A closed
                        # pipe stays permanently readable, so continuing to select
                        # on it spins at full CPU until the wall cap. Stop
                        # selecting and fall back to a polite poll.
                        eof = True
                        sel.unregister(proc.stdout)
            else:
                time.sleep(min(0.1, max(0.0, remaining)))
            if data:
                pending += data
                *lines, pending = pending.split(b"\n")
                for ln in lines:
                    emit(ln + b"\n")
                continue
            if proc.poll() is not None:
                # M1a: DRAIN before leaving. Reaching here through a select
                # timeout used to break immediately, so bytes the child wrote and
                # flushed between that timeout and this poll were dropped -- and
                # what a build writes last is its error text. Bounded, and
                # select-guarded, because a surviving grandchild can still hold
                # the write end open and an unguarded read would block on it.
                drain_until = time.monotonic() + 5.0
                while not eof and time.monotonic() < drain_until:
                    if not sel.select(timeout=0.2):
                        break
                    chunk = os.read(proc.stdout.fileno(), 65536)
                    if not chunk:
                        break
                    pending += chunk
                    *lines, pending = pending.split(b"\n")
                    for ln in lines:
                        emit(ln + b"\n")
                if pending:
                    emit(pending + b"\n")
                    pending = b""
                break
    finally:
        sel.close()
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
