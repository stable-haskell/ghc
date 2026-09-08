#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
#
# The authorised invocation. NOT RUN: this exists so the caps are enforced by
# something, not asserted in a docstring. A helper sitting beside the driver
# is not enforcement until something calls it.
#
#   sh run_verification.sh <sequence A|B|C> <repo> <commit> <attempt-dir>
#
# CAPS. The binding number is the wall-clock maximum, and it is 3030s:
#
#   driver aggregate (in-process) .... 2400s   TOTAL_BUDGET_S
#   driver cleanup   (in-process) ....  180s   CLEANUP_BUDGET_S
#   driver external TERM ............. 2700s   leaves the driver room to
#                                              finish its own cleanup first
#   driver external KILL grace .......   60s   -> driver worst case 2760s
#   reaper external TERM .............  240s
#   reaper external KILL grace .......   30s   -> reaper  worst case  270s
#   ------------------------------------------------------------------
#   TOTAL wall clock, worst case ..... 3030s   (2760 + 270, serial)
#
# On the CANCELLATION path the bound is different and is stated separately:
# up to 210s to retire the controller (its own cleanup budget is 180s) plus
# the 270s reaper, so 480s after the signal.
#
# The driver's in-process deadline cannot bound a process in an
# uninterruptible wait, and an external KILL runs none of its cleanup. That
# is why the reaper runs on every exit path below, including cancellation.

set -u

SEQ="${1:?usage: run_verification.sh <A|B|C> <repo> <commit> <attempt-dir>}"
REPO="${2:?repo}"
COMMIT="${3:?commit}"
OUT="${4:?attempt-dir}"

HERE=$(cd "$(dirname "$0")" && pwd)
TIMEOUT=$(command -v timeout || true)
if [ -z "$TIMEOUT" ]; then
  echo "no timeout(1) on PATH; refusing to run without an external cap" >&2
  exit 3
fi

R06_PATCH="$HERE/../2026-09-08-r06-unmeasured/r06-swaptup.patch"
MR_PATCH="$HERE/../2026-09-08-medium-r-withheld-fix/medium-r.patch"

CONTROLLER_RETIRE_S=210       # covers the driver's own 180s cleanup budget

driver_pid=""
driver_rc=""
reaper_pid=""
reap_rc=""
reap_started=0
controller_retired="unknown"

# The controller's PID, published by the driver itself. Killing driver_pid
# only kills timeout(1); the controller may still be running its own bounded
# cleanup behind it, and reaping concurrently with a live controller is
# signalling a group whose ownership was never established.
controller_pid() {
  python3 - "$OUT/registered-groups.json" <<'PY' 2>/dev/null || true
import json, sys
try:
    d = json.load(open(sys.argv[1]))
    pid = d.get("controller_pid") if isinstance(d, dict) else None
    print(int(pid) if isinstance(pid, int) and pid > 0 else "")
except Exception:
    print("")
PY
}

# Wait for a PID to actually disappear. Verified, not assumed.
await_exit() {
  pid="$1"; limit="$2"; i=0
  while [ "$i" -lt "$limit" ]; do
    kill -0 "$pid" 2>/dev/null || return 0
    sleep 1
    i=$((i + 1))
  done
  return 1
}

run_reaper() {
  [ "$reap_started" -eq 0 ] || return 0
  reap_started=1
  "$TIMEOUT" --kill-after=30 240 python3 "$HERE/reap_leftovers.py" \
    "$OUT" --cap 180 &
  reaper_pid=$!
  wait "$reaper_pid"
  reap_rc=$?
  echo "reaper_pid=$reaper_pid reap_rc=$reap_rc"
  return 0
}

# Cancellation ownership. Without this, cancelling the wrapper leaves the
# timeout, the controller and the child SESSIONS alive and never invokes the
# reaper -- stranding exactly what the reaper is for.
on_cancel() {
  # Mask repeats FIRST. A second INT/TERM used to re-enter this function and
  # exit while the reaper was still running, because the guard flag was set
  # before the work completed.
  trap '' INT TERM HUP

  echo "wrapper cancelled by $1"
  cpid=$(controller_pid)

  if [ -n "$driver_pid" ]; then
    kill -TERM "$driver_pid" 2>/dev/null || true
  fi

  # Retire the CONTROLLER, not just the timeout in front of it, and confirm
  # it is gone before touching the registry it owns.
  if [ -n "$cpid" ]; then
    if await_exit "$cpid" "$CONTROLLER_RETIRE_S"; then
      controller_retired="terminated"
    else
      kill -KILL "$cpid" 2>/dev/null || true
      [ -n "$driver_pid" ] && kill -KILL "$driver_pid" 2>/dev/null || true
      if await_exit "$cpid" 10; then
        controller_retired="killed"
      else
        controller_retired="STILL-ALIVE"
      fi
    fi
  else
    # No published PID: either the controller died before its first write, or
    # it never started. Either way its ownership is not established, so say so
    # rather than reaping on an assumption.
    controller_retired="unknown-no-published-pid"
    [ -n "$driver_pid" ] && kill -KILL "$driver_pid" 2>/dev/null || true
  fi

  echo "controller_retired=$controller_retired"
  run_reaper
  echo "driver_rc=${driver_rc:-cancelled}"

  if [ "$controller_retired" = "terminated" ] || \
     [ "$controller_retired" = "killed" ]; then
    if [ "${reap_rc:-2}" -eq 0 ]; then
      echo "VERDICT: CANCELLED"
      exit 130
    fi
  fi
  echo "VERDICT: CANCELLED-UNRESOLVED (controller=$controller_retired, reap_rc=${reap_rc:-unset})"
  exit 2
}
trap 'on_cancel INT'  INT
trap 'on_cancel TERM' TERM
trap 'on_cancel HUP'  HUP

set -- --sequence "$SEQ" --repo "$REPO" --commit "$COMMIT" --out "$OUT"
case "$SEQ" in
  A) set -- "$@" --r06-patch "$R06_PATCH" ;;
  B) set -- "$@" --mr-patch "$MR_PATCH" ;;
  C) set -- "$@" --r06-patch "$R06_PATCH" --mr-patch "$MR_PATCH" ;;
  *) echo "bad sequence: $SEQ" >&2; exit 3 ;;
esac

# Backgrounded so the shell keeps a PID to cancel, and so traps are serviced
# promptly rather than only after a foreground child returns.
"$TIMEOUT" --kill-after=60 2700 python3 "$HERE/run_bounded.py" "$@" &
driver_pid=$!
wait "$driver_pid"
driver_rc=$?
echo "driver_rc=$driver_rc"

run_reaper

# Both statuses are preserved, and neither hides the other.
#   driver: 0 pass, 1 failed, 2 void, 3 unauthorised, 124 externally killed
#   reaper: 0 clean, 1 leftover, 2 unresolved
if [ "${reap_rc:-2}" -ne 0 ]; then
  echo "VERDICT: UNRESOLVED (cleanup reap_rc=${reap_rc:-unset}, driver_rc=$driver_rc)"
  exit 2
fi
case "$driver_rc" in
  0) echo "VERDICT: PASS" ; exit 0 ;;
  1) echo "VERDICT: FAIL-IMPLEMENTATION" ; exit 1 ;;
  *) echo "VERDICT: UNRESOLVED (driver_rc=$driver_rc)" ; exit 2 ;;
esac
