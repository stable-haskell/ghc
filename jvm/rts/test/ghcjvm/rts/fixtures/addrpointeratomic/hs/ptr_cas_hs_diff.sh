#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# JVM differential driver for the pointer-CAS Haskell corpus.
#
# Compares JVM execution outputs against the native expected outputs
# produced by run_native.sh. Two JVM-leg modes:
#
#   1. --jvm-actual <dir>: compare <prog>.<opt>.actual files from a JVM
#      run of the corpus against <prog>.<opt>.expected. This is the
#      normal mode once the frontend path can execute the corpus.
#   2. --probe-frontend <repo-root>: report whether the full Haskell path
#      (pinned GHC + frontend .hs -> JVM execution without nix/network)
#      is available from this tree. Informational only; a failed probe
#      never counts as a comparison.
#
# Exit codes: 0 every expected file had a JVM actual and all bytes
# matched; 1 at least one mismatch or a missing actual for a claimed
# comparison; 2 JVM leg unavailable (no --jvm-actual dir, or the dir has
# no actuals): nothing was compared. The driver never exits 0 without a
# real byte comparison, and a failing differential is never weakened.
#
# Usage: ptr_cas_hs_diff.sh --expected <dir> [--jvm-actual <dir>]
#                            [--probe-frontend <repo-root>]
set -euo pipefail
EXPECTED=""; JVM_ACTUAL=""; PROBE_ROOT=""
while [ $# -gt 0 ]; do
  case "$1" in
    --expected) EXPECTED="${2:?}"; shift 2 ;;
    --jvm-actual) JVM_ACTUAL="${2:?}"; shift 2 ;;
    --probe-frontend) PROBE_ROOT="${2:?}"; shift 2 ;;
    *) echo "unknown arg: $1" >&2; exit 2 ;;
  esac
done
[ -n "$EXPECTED" ] || { echo "missing --expected <dir>" >&2; exit 2; }

if [ -n "$PROBE_ROOT" ]; then
  # Full-path probe: every documented corpus-execution route in this
  # tree runs inside 'nix develop' (see Makefile frontend/goal0005-tests
  # targets) or needs a network fetch; neither is permitted to the
  # differential slice. A future in-tree .hs->JVM runner would be
  # detected here first.
  echo "probe: full Haskell path from $PROBE_ROOT"
  if [ -x "$PROBE_ROOT/.build/frontend/ghc-jvm-frontend" ]; then
    echo "probe: frontend binary present (execution route still needs review)"
  else
    echo "probe: no in-tree .hs->JVM execution route (frontend build requires nix develop)"
  fi
fi

compared=0; mismatched=0; missing=0
for exp in "$EXPECTED"/*.expected; do
  [ -e "$exp" ] || { echo "no expected files under $EXPECTED" >&2; exit 2; }
  base="$(basename "$exp" .expected)"
  act="${JVM_ACTUAL:+$JVM_ACTUAL/$base.actual}"
  if [ -z "$JVM_ACTUAL" ] || [ ! -f "$act" ]; then
    echo "BLOCKED $base: no JVM actual (JVM leg unavailable)"
    missing=$((missing + 1))
    continue
  fi
  compared=$((compared + 1))
  if cmp -s "$exp" "$act"; then
    echo "PASS $base"
  else
    echo "MISMATCH $base:"
    diff "$exp" "$act" | head -n 10 || true
    mismatched=$((mismatched + 1))
  fi
done
echo "compared=$compared mismatched=$mismatched missing=$missing"
if [ "$missing" -gt 0 ] && [ "$compared" -eq 0 ]; then
  exit 2
elif [ "$mismatched" -gt 0 ] || [ "$missing" -gt 0 ]; then
  exit 1
else
  exit 0
fi
