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
# An earlier version of this file said 2940s. That dropped both KILL graces.
# The proposal requested 2400s in-process; 3030s wall clock is a LARGER ask
# and the goal amendment must bind 3030s explicitly rather than let the
# request grow quietly behind an in-process number.
#
# The driver's in-process deadline cannot bound a process in an
# uninterruptible wait, and an external KILL runs none of its cleanup. That
# is why the reaper runs on every exit path below, including cancellation:
# the case it exists for is exactly the one where the driver did not get to
# clean up after itself.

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

driver_pid=""
driver_rc=""
reaped=0

run_reaper() {
  # Bounded, and safe to call more than once.
  [ "$reaped" -eq 0 ] || return 0
  reaped=1
  "$TIMEOUT" --kill-after=30 240 python3 "$HERE/reap_leftovers.py" \
    "$OUT" --cap 180
  reap_rc=$?
  echo "reap_rc=$reap_rc"
  return 0
}

# Cancellation ownership. Without a trap, cancelling this shell leaves the
# timeout, the controller and the child SESSIONS alive, and never invokes the
# reaper -- so cancellation would strand exactly what the reaper is for.
on_cancel() {
  sig="$1"
  echo "wrapper cancelled by $sig"
  if [ -n "$driver_pid" ]; then
    # timeout(1) forwards TERM to the controller, which raises on its main
    # thread and runs its own bounded cleanup.
    kill -TERM "$driver_pid" 2>/dev/null || true
    i=0
    while [ "$i" -lt 60 ] && kill -0 "$driver_pid" 2>/dev/null; do
      sleep 1
      i=$((i + 1))
    done
    kill -KILL "$driver_pid" 2>/dev/null || true
  fi
  run_reaper
  echo "driver_rc=${driver_rc:-cancelled}"
  echo "VERDICT: CANCELLED"
  exit 130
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
