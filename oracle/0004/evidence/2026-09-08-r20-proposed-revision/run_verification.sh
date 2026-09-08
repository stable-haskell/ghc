#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
#
# The authorised invocation. NOT RUN: this exists so the caps are enforced by
# something, not asserted in a docstring. A helper sitting beside the driver
# is not enforcement until something calls it.
#
#   sh run_verification.sh <sequence A|B|C> <repo> <commit> <attempt-dir>
#
# BUDGET. A single wall-clock deadline is fixed at start and every later
# bound is derived from what remains. The figure below is the NORMAL path.
#
#   driver aggregate (in-process) .... 2400s   TOTAL_BUDGET_S
#   driver cleanup   (in-process) ....  180s   CLEANUP_BUDGET_S
#   driver external TERM ............. 2700s
#   driver external KILL grace .......   60s   -> driver worst case 2760s
#   reaper external TERM .............  240s   (clamped to remaining)
#   reaper external KILL grace .......   30s   -> reaper  worst case  270s
#   normal path ...................... 3030s
#
# The earlier claim that 3030s bounds EVERY path is WITHDRAWN. It does not
# follow, for reasons found in review and still OPEN here:
#   * `remaining()` reads wall-clock `date`, not a monotonic clock, so a
#     clock step changes the bound;
#   * `START` is taken after setup, not at process start;
#   * each `capped N` is followed by an unclamped KILL grace, which is added
#     AFTER the remaining budget rather than inside it;
#   * the three READ_CAP_S helper reads are neither clamped to remaining nor
#     given a KILL grace.
# Until those are closed the true worst case is larger than 3030s and has not
# been computed. Do not quote 3030s as an all-path bound.
#
# Also open: `owns_controller` validates the PID once and then waits up to
# CONTROLLER_RETIRE_S before KILL without revalidating, and it matches on a
# command substring with no parent or start-time identity, so the PID may be
# reused during that wait.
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

TOTAL_WALL_S=3030
CONTROLLER_RETIRE_S=210       # covers the driver's own 180s cleanup budget
READ_CAP_S=10                 # any helper read; none may be unbounded
START=$(date +%s)

driver_pid=""
driver_rc=""
reaper_pid=""
reap_rc=""
reap_started=0
controller_retired="unknown"

# What is left of the single deadline. Never returns less than 1.
# NOTE: wall clock, not monotonic. Recorded as an open defect above.
remaining() {
  echo $(( START + TOTAL_WALL_S - $(date +%s) ))
}

# min(a, remaining). Prints 0 and returns 1 when the budget is spent, so a
# caller cannot start new work on an expired deadline; flooring this to 1
# was exactly that bug.
capped() {
  want="$1"; left=$(remaining)
  if [ "$left" -le 0 ]; then echo 0; return 1; fi
  [ "$want" -gt "$left" ] && want="$left"
  echo "$want"
}

# The controller's PID, published by the driver. Killing driver_pid only kills
# timeout(1); the controller may still be running its own bounded cleanup
# behind it. BOUNDED -- this is a filesystem read on the cancellation path.
controller_pid() {
  "$TIMEOUT" "$READ_CAP_S" python3 - "$OUT/registered-groups.json" <<'PY' 2>/dev/null || true
import json, sys
try:
    d = json.load(open(sys.argv[1]))
    pid = d.get("controller_pid") if isinstance(d, dict) else None
    print(int(pid) if isinstance(pid, int) and pid > 0 else "")
except Exception:
    print("")
PY
}

# A published PID is not proof of current ownership: PIDs are reused, and
# signalling a stale one hits an unrelated process. Require the live command
# line to name this driver AND this attempt directory before any signal.
owns_controller() {
  pid="$1"
  cmd=$("$TIMEOUT" "$READ_CAP_S" ps -o command= -p "$pid" 2>/dev/null || true)
  [ -n "$cmd" ] || return 1
  case "$cmd" in
    *run_bounded.py*"$OUT"*) return 0 ;;
    *) return 1 ;;
  esac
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

reap_verdict_file() {
  "$TIMEOUT" "$READ_CAP_S" python3 - "$OUT/reap.status" <<'PY' 2>/dev/null || echo UNKNOWN
import json, sys
try:
    print(json.load(open(sys.argv[1])).get("verdict", "UNKNOWN"))
except Exception:
    print("UNKNOWN")
PY
}

run_reaper() {
  if [ "$reap_started" -eq 1 ]; then
    # A cancellation landed while the reaper was ALREADY running. Returning
    # here as though cleanup were finished was the defect: wait for the one
    # in flight, bounded by what is left of the single deadline.
    if [ -n "$reaper_pid" ]; then
      if await_exit "$reaper_pid" "$(capped 270)"; then
        # The PROCESS status, not the file. Substituting reap.status here
        # let a CLEAN file written before a crash or a KILL become rc 0 --
        # the same "read the artefact instead of the outcome" defect this
        # driver exists to avoid.
        wait "$reaper_pid" 2>/dev/null
        reap_rc=$?
      else
        kill -KILL "$reaper_pid" 2>/dev/null || true
        reap_rc=2
      fi
      # Evidence is checked SEPARATELY and can only make things worse.
      reap_evidence=$(reap_verdict_file)
      if [ "$reap_rc" -eq 0 ] && [ "$reap_evidence" != "CLEAN" ]; then
        echo "reaper exited 0 but reap.status says $reap_evidence"
        reap_rc=2
      fi
      echo "reaper_pid=$reaper_pid (awaited in flight) reap_rc=$reap_rc"
    fi
    return 0
  fi
  reap_started=1
  "$TIMEOUT" --kill-after=30 "$(capped 240)" python3 \
    "$HERE/reap_leftovers.py" "$OUT" --cap "$(capped 180)" &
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
  # Mask repeats FIRST, so a second signal cannot re-enter and exit while
  # cleanup is still running.
  trap '' INT TERM HUP

  echo "wrapper cancelled by $1"
  cpid=$(controller_pid)

  if [ -n "$driver_pid" ]; then
    kill -TERM "$driver_pid" 2>/dev/null || true
  fi

  # Retire the CONTROLLER, not just the timeout in front of it, and only when
  # provenance says this PID is still ours.
  if [ -z "$cpid" ]; then
    controller_retired="unknown-no-published-pid"
    [ -n "$driver_pid" ] && kill -KILL "$driver_pid" 2>/dev/null || true
  elif ! owns_controller "$cpid"; then
    # Either it already exited (and the PID may now be someone else's), or it
    # never was ours. Do not signal it.
    controller_retired="unverified-pid-not-signalled"
  elif await_exit "$cpid" "$(capped "$CONTROLLER_RETIRE_S")"; then
    controller_retired="terminated"
  else
    kill -KILL "$cpid" 2>/dev/null || true
    [ -n "$driver_pid" ] && kill -KILL "$driver_pid" 2>/dev/null || true
    if await_exit "$cpid" "$(capped 10)"; then
      controller_retired="killed"
    else
      controller_retired="STILL-ALIVE"
    fi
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
"$TIMEOUT" --kill-after=60 "$(capped 2700)" python3 "$HERE/run_bounded.py" "$@" &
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
