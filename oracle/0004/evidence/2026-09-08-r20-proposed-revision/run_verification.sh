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
#   normal path ...................... 3030s + clock-read overhead (below)
#
# The earlier claim that 3030s bounds EVERY path was WITHDRAWN, and the
# reasons are now addressed in source but NOT reviewed:
#   * `remaining()` uses a MONOTONIC clock (`time.monotonic`), not `date`;
#     an unreadable clock returns 0, never "budget available";
#   * the baseline is taken before argument parsing, so setup is inside it;
#   * each phase is `capped` to what remains and its KILL grace is taken
#     from INSIDE that phase, so graces cannot fall outside the budget;
#   * the helper reads are clamped to remaining and have a KILL grace.
# A regression found in review is fixed here: `capped` returning 0 inside a
# command substitution did NOT stop the command, and `timeout 0` DISABLES
# the timeout -- so an expired budget started an UNBOUNDED job. Every budget
# is now a separate checked assignment that refuses to launch.
#
# Do not quote 3030s as an all-path bound until this is reviewed.
#
# The controller is no longer signalled by this wrapper at all, and
# `controller_ident`/`CONTROLLER_RETIRE_S` are deleted. See the deletion note
# further down: the wrapper never parented the controller, so it never had an
# identity for it to revalidate.
#
# The driver's in-process deadline cannot bound a process in an
# uninterruptible wait, and an external KILL runs none of its cleanup. That
# is why the reaper is invoked below on the paths that can reach it.

set -u

# Resolved first: every later read is bounded by it.
TIMEOUT=$(command -v timeout || true)
if [ -z "$TIMEOUT" ]; then
  echo "no timeout(1) on PATH; refusing to run without an external cap" >&2
  exit 3
fi

# MONOTONIC baseline, taken before any setup work. Wall clock was wrong here:
# an NTP step or a DST change moved the deadline. `date +%s` is never used for
# budgeting now. Taken before argument parsing so setup is inside the budget.
MONO_START=$("$TIMEOUT" --kill-after=2 8 python3 -c 'import time; print(int(time.monotonic()))' 2>/dev/null || echo "")
if [ -z "$MONO_START" ]; then
  echo "cannot read a monotonic clock; refusing to run unbudgeted" >&2
  exit 3
fi

SEQ="${1:?usage: run_verification.sh <A|B|C> <repo> <commit> <attempt-dir>}"
REPO="${2:?repo}"
COMMIT="${3:?commit}"
OUT="${4:?attempt-dir}"

HERE=$(cd "$(dirname "$0")" && pwd)

R06_PATCH="$HERE/../2026-09-08-r06-unmeasured/r06-swaptup.patch"
MR_PATCH="$HERE/../2026-09-08-medium-r-withheld-fix/medium-r.patch"

TOTAL_WALL_S=3030
READ_CAP_S=10                 # any helper read; none may be unbounded

driver_pid=""
driver_rc=""
driver_waited=0
reaper_pid=""
reap_rc=""
reap_started=0

# What is left of the single deadline. 0 means spent.
remaining() {
  # Fixed bound, not `capped`: this read is how `capped` learns the time.
  # Its cost is DECLARED overhead, at most 7s per call, not inside the budget.
  now=$("$TIMEOUT" --kill-after=2 5 python3 -c 'import time; print(int(time.monotonic()))' 2>/dev/null || echo "")
  # An unreadable clock must not read as "budget available".
  if [ -z "$now" ]; then echo 0; return; fi
  echo $(( MONO_START + TOTAL_WALL_S - now ))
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

# TERM duration for a phase that must contain BOTH its TERM and its KILL
# grace inside the remaining budget. Fails when the phase is too short to
# honour its own grace, rather than emitting a floor.
#
# Deducting the grace and flooring TERM to 1 does NOT contain the phase:
# 5s remaining gave term=1 plus a fixed 30s grace, so 31s were spent against
# a 5s budget; 20s remaining gave 1+60=61s. Refusing is the only bound.
launch_term() {
  want="$1"; grace="$2"
  phase=$(capped "$want") || return 1
  if [ "$phase" -le "$grace" ]; then return 1; fi
  echo $(( phase - grace ))
}

# NOTE: controller_pid(), controller_ident(), owns_controller() and
# await_exit() were DELETED here.
#
# They existed to let the wrapper kill the controller. The wrapper never
# parented the controller: `driver_pid` is timeout(1) and the controller is
# its child, so the wrapper held no identity for it and had to authenticate a
# number by resemblance -- a substring match over `ps` output, with up to
# CONTROLLER_RETIRE_S between the check and the KILL it authorised. That is
# the defect six repair rounds died on, and it cannot be repaired, only
# removed: no amount of revalidation supplies a capability the process never
# had.
#
# await_exit went with them. It polled `kill -0`, which SUCCEEDS on a zombie
# (measured), so it could spin its whole limit against a process that had
# already exited.
#
# Containment does not come from here. It comes from the driver's own
# `timeout --kill-after=60` and the reaper's, both of which are in source
# below. Deleting these costs cancellation LATENCY, not containment.
#
# NO MAGNITUDE IS RESTATED HERE, deliberately. An earlier version of this
# comment gave one and it was wrong three ways: it said `dterm + 60` was
# about 2820s, when `launch_term` subtracts the grace so `dterm` is 2700 and
# the sum is 2760 -- the figure the header table already carries; it added
# the reaper's full 270s when that phase is clamped to what remains; and it
# said only SIGKILL escapes the mask, when INT/TERM/HUP are the only signals
# ignored, leaving QUIT, USR1, USR2 and others to terminate by default. The
# header table above is the single source for these numbers.

reap_verdict_file() {
  rcap=$(launch_term "$READ_CAP_S" 2) || { echo UNKNOWN; return; }
  "$TIMEOUT" --kill-after=2 "$rcap" python3 - "$OUT/reap.status" <<'PY' 2>/dev/null || echo UNKNOWN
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
      # Plain wait: this reaper was launched under its own
      # `timeout --kill-after=30`, so it is already bounded and needs no
      # second escalation here. The KILL that used to be here targeted
      # `reaper_pid`, which is itself a timeout(1) -- so it killed the
      # timeout and ORPHANED the reaper, the same defect as the controller
      # case at a site nobody had noticed.
      wait "$reaper_pid" 2>/dev/null
      reap_rc=$?
      if [ "$reap_rc" -eq 127 ]; then
        # 127 means "no status", from either an already-consumed wait or a
        # reaper that failed to exec. The wrapper cannot tell which, so it
        # names neither -- an earlier version asserted "already reaped",
        # which is a cause it does not know.
        echo "reaper status unavailable (wait returned 127); reporting unresolved"
        reap_rc=2
      fi
      awaited_pid="$reaper_pid"
      reaper_pid=""
      # Evidence is checked SEPARATELY and can only make things worse.
      reap_evidence=$(reap_verdict_file)
      if [ "$reap_rc" -eq 0 ] && [ "$reap_evidence" != "CLEAN" ]; then
        echo "reaper exited 0 but reap.status says $reap_evidence"
        reap_rc=2
      fi
      # Logged LAST, so the line carries the pid AND the final rc. Logging it
      # before the cross-check printed an rc the run then overrode.
      echo "reaper_pid=$awaited_pid (awaited in flight) reap_rc=$reap_rc"
    fi
    return 0
  fi
  reap_started=1
  # The phase is capped to what remains, and the KILL grace is taken from
  # INSIDE that phase, not added after it. Previously each `capped N` was
  # followed by an unclamped grace, so the graces fell outside the budget.
  term=$(launch_term 270 30) || {
    echo "budget too short for a reaper phase plus its 30s grace; not starting"
    reap_rc=2
    return 1
  }
  "$TIMEOUT" --kill-after=30 "$term" python3 \
    "$HERE/reap_leftovers.py" "$OUT" --cap "$term" &
  reaper_pid=$!
  wait "$reaper_pid"
  reap_rc=$?
  echo "reaper_pid=$reaper_pid reap_rc=$reap_rc"
  reaper_pid=""          # waited for: never signal this number again
  return 0
}

# Cancellation ownership. Without this, cancelling the wrapper leaves the
# timeout, the controller and the child SESSIONS alive and never invokes the
# reaper -- stranding exactly what the reaper is for.
on_cancel() {
  # Mask repeats FIRST, so a second signal cannot re-enter and exit while
  # cleanup is still running.
  trap '' INT TERM HUP

  # The TERM is the FIRST statement, before any command substitution, and it
  # is the only signal this wrapper sends.
  #
  # NARROWS, does not close: an earlier version of this comment said the
  # shell reaps "at every $( )", implying the ordering closes the reuse
  # window. It does not. macOS /bin/sh reaps asynchronously in its SIGCHLD
  # handler, so the pid can be released at any point, not only at a
  # substitution. Going first narrows the window; it does not eliminate it,
  # and this signal can still in principle land on a stranger. No magnitude
  # is claimed -- an earlier version said "sub-millisecond", which was
  # unmeasured. Closing it needs a capability the wrapper does not have.
  if [ -n "$driver_pid" ]; then
    kill -TERM "$driver_pid" 2>/dev/null || true
  fi
  echo "wrapper cancelled by $1"

  # The controller is NOT signalled. See the deletion note above: the wrapper
  # never parented it, so it has no identity for it. The driver's own
  # `timeout --kill-after=60` bounds it.
  if [ -n "$driver_pid" ]; then
    # This runs INSIDE the trap that interrupted the wait at the bottom of
    # the file. If that wait already consumed the status, `wait` here returns
    # 127 for "not a known child" -- which is not a status and must never be
    # recorded as one. A real 127 (command not found) is folded in with it
    # deliberately: both mean "no trustworthy driver result", and the safe
    # reading of an unavailable result is UNRESOLVED, not CANCELLED.
    wait "$driver_pid" 2>/dev/null
    driver_rc=$?
    if [ "$driver_rc" -eq 127 ]; then
      driver_rc=""       # no status available; do not fabricate one
      echo "driver status unavailable (wait returned 127)"
    else
      driver_waited=1    # a status this function actually obtained
    fi
    driver_pid=""        # waited for: never signal this number again
  fi
  run_reaper
  echo "driver_rc=${driver_rc:-unreturned}"

  # Gate on a FLAG THIS FUNCTION SET, not on the value of driver_rc.
  #
  # The previous gate tested `[ -n "$driver_rc" ]`. That is satisfied by a
  # value the MAIN path assigned -- including 127 from a driver that never
  # launched, and 2/3/124 which the non-cancellation block maps to
  # UNRESOLVED. Cancelling during the reaper phase then printed CANCELLED
  # with exit 130 for a run that had already failed. Guarding the assignment
  # (the earlier repair) does not help: on that path the guard is skipped,
  # because `driver_pid` was already cleared.
  if [ "$driver_waited" -eq 1 ] && [ "${reap_rc:-2}" -eq 0 ]; then
    echo "VERDICT: CANCELLED"
    exit 130
  fi
  echo "VERDICT: CANCELLED-UNRESOLVED (driver=${driver_rc:-unreturned}, reap_rc=${reap_rc:-unset})"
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
dterm=$(launch_term 2760 60) || {
  echo "budget too short for a driver phase plus its 60s grace" >&2; exit 2; }
"$TIMEOUT" --kill-after=60 "$dterm" python3 "$HERE/run_bounded.py" "$@" &
driver_pid=$!
wait "$driver_pid"
driver_rc=$?
driver_pid=""            # waited for: never signal this number again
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
