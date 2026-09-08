#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
#
# The authorised invocation. NOT RUN: this exists so the caps are enforced by
# something, not asserted in a docstring. A helper sitting beside the driver
# is not enforcement until something calls it.
#
#   sh run_verification.sh <sequence A|B|C> <repo> <commit> <attempt-dir>
#
# Caps, explicitly:
#   driver aggregate (in-process) .... 2400s   TOTAL_BUDGET_S
#   driver cleanup   (in-process) ....  180s   CLEANUP_BUDGET_S
#   driver external wrapper .......... 2700s   leaves the driver room to
#                                              finish its own cleanup first,
#                                              so the external kill is the
#                                              backstop, not the normal path
#   external KILL after TERM .........   60s
#   reaper cap .......................  180s
#   TOTAL execution + cleanup ........ 2940s   worst case, all serial
#
# The driver's in-process deadline cannot bound a process in an
# uninterruptible wait, and an external KILL runs none of its cleanup. That
# is why the reaper runs UNCONDITIONALLY below: the case it exists for is
# exactly the one where the driver did not get to clean up after itself.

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

set -- --sequence "$SEQ" --repo "$REPO" --commit "$COMMIT" --out "$OUT"
case "$SEQ" in
  A) set -- "$@" --r06-patch "$R06_PATCH" ;;
  B) set -- "$@" --mr-patch "$MR_PATCH" ;;
  C) set -- "$@" --r06-patch "$R06_PATCH" --mr-patch "$MR_PATCH" ;;
  *) echo "bad sequence: $SEQ" >&2; exit 3 ;;
esac

"$TIMEOUT" --kill-after=60 2700 python3 "$HERE/run_bounded.py" "$@"
driver_rc=$?
echo "driver_rc=$driver_rc"

# Unconditional. A driver that was KILLed left its children behind, and that
# is precisely when this matters.
"$TIMEOUT" --kill-after=30 240 python3 "$HERE/reap_leftovers.py" "$OUT" --cap 180
reap_rc=$?
echo "reap_rc=$reap_rc"

# Report both, and never let a clean reap hide a failed run or the reverse.
#   driver: 0 pass, 1 failed, 2 void, 3 unauthorised, 124 externally killed
#   reaper: 0 clean, 1 leftover, 2 unresolved
if [ "$reap_rc" -ne 0 ]; then
  echo "VERDICT: UNRESOLVED (cleanup reap_rc=$reap_rc, driver_rc=$driver_rc)"
  exit 2
fi
case "$driver_rc" in
  0) echo "VERDICT: PASS" ; exit 0 ;;
  1) echo "VERDICT: FAIL-IMPLEMENTATION" ; exit 1 ;;
  *) echo "VERDICT: UNRESOLVED (driver_rc=$driver_rc)" ; exit 2 ;;
esac
