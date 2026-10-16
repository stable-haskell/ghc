#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# STAGED HEAVY: JSTG re-export for VecOffAddrLaneEntry at -O0 and -O1.
# DO NOT RUN during prep. Heavy window only, with VEC_SWEEP_HEAVY=1.
#
# INFORMATIONAL ONLY: fresh docs are compared against the committed
# response-file set (frontend uniques may differ run to run); the sweep
# consumes the committed docs after sha256sum -c. Rebuilding Nix/frontend
# is NOT a prerequisite: when the frontend is absent this script fails
# closed without running anything.
#
# Exact frontend step mirrors scripts/ghc_jvm.py build_steps ("frontend"):
#   <BUILD_ROOT>/frontend/bin/ghc-jvm-frontend --jstg-out <jstg> <opt>
#     -no-link -outputdir <ghc> <Module.hs...>
# run with cwd=<staging src dir holding module copies>. The validator step
# (python3 -m jstg2) is mandatory and cannot be skipped.
#
# ENFORCED caps (not comments): every step wall = --timeout (default 180s,
# HEAVY_TIMEOUT; above-max refused) via timeout(1) -k 10, foreground-only,
# credential-stripped ambient env (all scripts/agent_env.py deny patterns
# + NIX_CONFIG/NIX_REMOTE unset), observed exit, trap cleanup. The
# supervisor's no-output/proc-count/log-cap/group-cleanup sub-bounds are
# unenforceable where `ps` is sandbox-denied; wall + foreground reaping is
# the enforced bound there (accepted llvmtrial pattern).
# Usage: export-lane.sh [--timeout S] OUTROOT
set -eu
if [ "${VEC_SWEEP_HEAVY:-}" != "1" ]; then
  echo "refused: heavy export; rerun with VEC_SWEEP_HEAVY=1 in the heavy window" >&2
  exit 2
fi
STEP_TIMEOUT=180
while [ "$#" -gt 0 ]; do
  case "$1" in
    --timeout)
      [ "$#" -ge 2 ] || { echo "usage: $0 [--timeout S] OUTROOT" >&2; exit 2; }
      STEP_TIMEOUT=$2; shift 2;;
    --timeout=*)
      STEP_TIMEOUT=${1#--timeout=}; shift;;
    --) shift; break;;
    --*) echo "unknown flag: $1" >&2; exit 2;;
    *) break;;
  esac
done
if [ "$#" -ne 1 ]; then echo "usage: $0 [--timeout S] OUTROOT" >&2; exit 2; fi
case "$STEP_TIMEOUT" in
  ''|*[!0-9]*) echo "refused: --timeout must be a positive integer (got '$STEP_TIMEOUT')" >&2; exit 2;;
esac
if [ "$STEP_TIMEOUT" -le 0 ] || [ "$STEP_TIMEOUT" -gt 180 ]; then
  echo "refused: --timeout $STEP_TIMEOUT exceeds fixed 180s HEAVY_TIMEOUT maximum (lower values allowed)" >&2
  exit 2
fi
OUTROOT=$1
ROOT=$(cd "$(dirname "$0")/../../../../.." && pwd)
BUILD_ROOT=${BUILD_ROOT:-$ROOT/.build}
FE=$BUILD_ROOT/frontend/bin/ghc-jvm-frontend
FIX=$ROOT/tests/primops/fixtures/vecoffaddr-exact
[ -x "$FE" ] || { echo "frontend missing: $FE (run make frontend)" >&2; exit 1; }
command -v timeout >/dev/null 2>&1 || { echo "timeout(1) missing (wall enforcement)" >&2; exit 1; }
command -v python3 >/dev/null 2>&1 || { echo "python3 missing (jstg2 validator step)" >&2; exit 1; }
PY3=$(command -v python3)
strip_credentials() {
  for _V in $(env | cut -d= -f1); do
    _U=$(printf '%s' "$_V" | tr 'a-z' 'A-Z')
    case "$_U" in
      *API_KEY*|*APIKEY*|*API-KEY*|*ACCESS_TOKEN*|*ACCESSTOKEN*|*ACCESS-TOKEN*|\
*AUTH_TOKEN*|*AUTHTOKEN*|*AUTH-TOKEN*|*SECRET*|*PASSWORD*|*PRIVATE_KEY*|\
*PRIVATEKEY*|*PRIVATE-KEY*|*SSH_AUTH_SOCK*|*SSH_AGENT_PID*|SSH_KEY*|\
*GITHUB_TOKEN*|GH_TOKEN|*GITLAB_TOKEN*|*GITLAB_PRIVATE_TOKEN*|AWS_*|\
*GOOGLE_APPLICATION_CREDENTIALS*|*OPENAI_*|*ANTHROPIC_*|*XAI_API*|*GROK_API*|\
*CACHIX_AUTH*|*NIX_USER_CONF*|*BROWSER*|*CHROME_*|*GNUPGHOME*|NIX_CONFIG|NIX_REMOTE)
        unset "$_V";;
    esac
  done
}
strip_credentials
mkdir -p "$OUTROOT"
STAGE=""
cleanup() { [ -z "$STAGE" ] || rm -rf "$STAGE"; }
trap 'cleanup' EXIT INT TERM
run_bounded() {
  _tag=$1; _cwd=$2; _log=$3; _err=$4; shift 4
  _rc=0
  (cd "$_cwd" && timeout -k 10 "$STEP_TIMEOUT" "$@" >"$_log" 2>"$_err") || _rc=$?
  if [ "$_rc" -eq 124 ]; then
    echo "$_tag exceeded ${STEP_TIMEOUT}s wall (see $_log + $_err)" >&2
    return 1
  fi
  if [ "$_rc" -ne 0 ]; then
    echo "$_tag failed rc=$_rc (see $_log + $_err)" >&2
    return 1
  fi
}
for OPT in O0 O1; do
  STAGE=$(mktemp -d /tmp/vecsweep-lane-export-$OPT-XXXXXX)
  mkdir -p "$STAGE/src" "$STAGE/jstg"
  cp "$FIX/VecOffAddrLaneEntry.hs" "$STAGE/src/"
  run_bounded "export-lane-$OPT frontend" "$STAGE/src" \
    "$OUTROOT/export-lane-$OPT.fe.log" "$OUTROOT/export-lane-$OPT.fe.err" \
    "$FE" --jstg-out "$STAGE/jstg" "-$OPT" \
    -no-link -outputdir "$STAGE/ghc" VecOffAddrLaneEntry.hs || exit 1
  DOCS=$(find "$STAGE/jstg" -maxdepth 1 -name '*.jstg.json' | sort)
  [ -n "$DOCS" ] || { echo "export-lane-$OPT: frontend produced no JSTG docs" >&2; exit 1; }
  # shellcheck disable=SC2086
  run_bounded "export-lane-$OPT jstg2" "$ROOT" \
    "$OUTROOT/export-lane-$OPT.jstg2.log" "$OUTROOT/export-lane-$OPT.jstg2.err" \
    "$PY3" -m jstg2 $DOCS || exit 1
  for D in $DOCS; do
    cp "$D" "$OUTROOT/export-lane-$OPT-$(basename "$D")"
  done
  sha256sum "$OUTROOT"/export-lane-$OPT-*.jstg.json \
    >"$OUTROOT/export-lane-$OPT.sha256"
  rm -rf "$STAGE"
  STAGE=""
done
echo "wrote $OUTROOT/export-lane-O{0,1}-*.jstg.json"
