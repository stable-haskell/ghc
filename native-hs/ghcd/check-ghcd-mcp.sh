#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# check-ghcd-mcp.sh: build and run the @ghcd --mcp@ acceptance suite.
#
# Builds ghcd-mcp + ghcd-mcp-check with the pinned GHC 9.14
# (-O1 -Wall -Werror, exact -i closure, separate owned obj/bin) and runs
# ghcd-mcp-check, enforcing >= 500 assertions, 0 failures, 0 skips.
# A second run under a poisoned PATH (failing shims for iserv,
# ghc-iserv, python, java, dotnet) proves zero-toolchain hermeticity.
# A stdio end-to-end probe and the batch --diagnostics-json emitter are
# exercised with byte-stability checks.
#
# Usage: native-hs/ghcd/check-ghcd-mcp.sh [--keep-going]
# Environment: PINNED_GHC (default: nix oracle ghc-9.14),
#   BUILD_ROOT (default: <repo>/.build).
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
BUILD_ROOT="${BUILD_ROOT:-${REPO_ROOT}/.build}"
PINNED_GHC="${PINNED_GHC:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc}"

OUTDIR="${BUILD_ROOT}/native-cli/ghcdmcp-obj"
BINDIR="${BUILD_ROOT}/native-cli/bin"
SERVER="${BINDIR}/ghcd-mcp"
CHECK="${BINDIR}/ghcd-mcp-check"
SEED="${REPO_ROOT}/native-hs/ghcd/seed-demo.ws"
DIAGWS="${REPO_ROOT}/native-hs/ghcd/demo-diag.ws"

if [ ! -x "${PINNED_GHC}" ]; then
  echo "check-ghcd-mcp: pinned GHC not found: ${PINNED_GHC}" >&2
  echo "check-ghcd-mcp: set PINNED_GHC to a GHC 9.14 binary" >&2
  exit 2
fi
if ! "${PINNED_GHC}" --version 2>&1 | grep -q "9\\.14"; then
  echo "check-ghcd-mcp: refusing non-9.14 GHC: $("${PINNED_GHC}" --version 2>&1)" >&2
  exit 2
fi

mkdir -p "${OUTDIR}" "${BINDIR}"

bounded() {
  if command -v timeout >/dev/null 2>&1; then
    timeout -k 60 600 "$@"
  elif command -v gtimeout >/dev/null 2>&1; then
    gtimeout -k 60 600 "$@"
  else
    "$@"
  fi
}

STRICT_FLAGS="-Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists"
# GHC-API sessions (GhcdMcpHs) resolve the compiler library directory
# relative to the executable ('GHC.runGhc' with a 'Nothing' libdir looks
# in <exe-dir>/../lib); link that directory at the pinned libdir.
ln -sfn "$("${PINNED_GHC}" --print-libdir)" "$(dirname "${BINDIR}")/lib"

echo "check-ghcd-mcp: building ghcd-mcp + ghcd-mcp-check with ${PINNED_GHC}"
# shellcheck disable=SC2086
bounded "${PINNED_GHC}" --make -O1 ${STRICT_FLAGS} -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers -package unix \
  -package ghc -package ghc-boot \
  -inative-hs/ghcd \
  -inative-hs/codegen \
  -inative-hs/declscc \
  native-hs/ghcd/GhcdMcpMain.hs \
  -outputdir "${OUTDIR}" -o "${SERVER}"
# shellcheck disable=SC2086
bounded "${PINNED_GHC}" --make -O1 ${STRICT_FLAGS} -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers -package directory -package unix \
  -package ghc -package ghc-boot \
  -inative-hs/ghcd \
  -inative-hs/codegen \
  -inative-hs/declscc \
  native-hs/ghcd/GhcdMcpCheck.hs \
  -outputdir "${OUTDIR}" -o "${CHECK}"

run_gate() {
  local label="$1"
  local min_assertions="$2"
  shift 2
  local out status
  out="$("$@" 2>&1)" || status=$?
  status=${status:-0}
  echo "${out}"
  if [ ${status} -ne 0 ]; then
    echo "check-ghcd-mcp: ${label} run failed with exit ${status}" >&2
    return 1
  fi
  local assertions failures skips
  assertions="$(printf '%s\n' "${out}" | sed -n 's/^assertions: //p' | tail -1)"
  failures="$(printf '%s\n' "${out}" | sed -n 's/^failures: //p' | tail -1)"
  skips="$(printf '%s\n' "${out}" | sed -n 's/^skips: //p' | tail -1)"
  if [ -z "${assertions}" ] || [ -z "${failures}" ] || [ -z "${skips}" ]; then
    echo "check-ghcd-mcp: ${label} run did not report counts" >&2
    return 1
  fi
  if [ "${assertions}" -lt "${min_assertions}" ] || [ "${failures}" -ne 0 ] || [ "${skips}" -ne 0 ]; then
    echo "check-ghcd-mcp: ${label} gate FAILED: assertions=${assertions} failures=${failures} skips=${skips} (want >=${min_assertions}/0/0)" >&2
    return 1
  fi
  echo "check-ghcd-mcp: ${label} gate GREEN: assertions=${assertions} failures=${failures} skips=${skips}"
}

cd "${REPO_ROOT}"
# +RTS -N2: the concurrency and transport tests fork real threads.
run_gate "hermetic" 500 "${CHECK}" +RTS -N2 -RTS
run_gate "poisoned-path" 500 env "PATH=/nonexistent-poison" "${CHECK}" +RTS -N2 -RTS

echo "check-ghcd-mcp: stdio end-to-end probe"
SEED_REL="native-hs/ghcd/seed-demo.ws"
REQ='{"jsonrpc":"2.0","id":1,"method":"ghcd.speculate_patch","params":{"base_epoch":0,"edits":[{"file":"native-hs/ghcd/seed-demo.ws","start_line":3,"end_line":3,"replacement":["def inc x = (+ x 9)"]}]}}'
RESP="$(printf '%s\n' "${REQ}" | "${SERVER}" --stdio --seed "${SEED_REL}")"
printf '%s\n' "${RESP}"
case "${RESP}" in
  *'"verdicts"'*) echo "check-ghcd-mcp: stdio probe GREEN" ;;
  *) echo "check-ghcd-mcp: stdio probe FAILED" >&2; exit 1 ;;
esac

echo "check-ghcd-mcp: batch --diagnostics-json probe"
DIAG1="$("${SERVER}" --diagnostics-json "${DIAGWS}")"
DIAG2="$("${SERVER}" --diagnostics-json "${DIAGWS}")"
if [ "${DIAG1}" != "${DIAG2}" ]; then
  echo "check-ghcd-mcp: diagnostics not byte-stable" >&2
  exit 1
fi
printf '%s\n' "${DIAG1}" | while IFS= read -r line; do
  case "${line}" in
    '{"code":"GHC-'*) ;;
    *) echo "check-ghcd-mcp: bad JSONL line: ${line}" >&2; exit 1 ;;
  esac
done
echo "${DIAG1}" | grep -q '"code":"GHC-00003"' || { echo "check-ghcd-mcp: expected GHC-00003 hole diagnostic" >&2; exit 1; }
echo "${DIAG1}" | grep -q '"code":"GHC-00005"' || { echo "check-ghcd-mcp: expected GHC-00005 arity diagnostic" >&2; exit 1; }
echo "check-ghcd-mcp: diagnostics probe GREEN"

echo "check-ghcd-mcp: stdio .hs probe (real GHC parser)"
HS_RESP="$(printf '%s\n' '{"jsonrpc":"2.0","id":7,"method":"ghcd.inspect_holes","params":{"epoch":0}}' | "${SERVER}" --stdio --seed "native-hs/ghcd/HsHoles.hs")"
printf '%s\n' "${HS_RESP}"
case "${HS_RESP}" in
  *'"id":"h0"'*'"expected":"Int"'*) echo "check-ghcd-mcp: stdio .hs probe GREEN" ;;
  *) echo "check-ghcd-mcp: stdio .hs probe FAILED" >&2; exit 1 ;;
esac

echo "check-ghcd-mcp: batch --diagnostics-json .hs probe (real GHC errors)"
DIAGHS="$("${SERVER}" --diagnostics-json "native-hs/ghcd/HsBroken.hs")"
printf '%s\n' "${DIAGHS}"
case "${DIAGHS}" in
  *'"code":"GHC-00013"'*'parse error'*) echo "check-ghcd-mcp: diagnostics .hs probe GREEN" ;;
  *) echo "check-ghcd-mcp: diagnostics .hs probe FAILED" >&2; exit 1 ;;
esac
echo "check-ghcd-mcp: ALL GREEN"
