#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# check-pure-th.sh: build and run the PureTH end-to-end acceptance suite.
#
# Builds ghc-pure-th + pure-th-check with the pinned GHC 9.14
# (-Wall -Werror, exact -i closure, separate owned obj/bin) and runs
# pure-th-check, enforcing >= 1000 assertions, 0 failures, 0 skips.
# A second run under a poisoned PATH (failing shims for iserv,
# ghc-iserv, python, java, dotnet, wasmtime, qemu-*) proves zero-iserv
# hermeticity: evaluation stays inside the in-process BCOv2 interpreter.
#
# Usage: native-hs/pure-th/check-pure-th.sh [--keep-going]
# Environment: PINNED_GHC (default: nix oracle ghc-9.14),
#   BUILD_ROOT (default: <repo>/.build).
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
BUILD_ROOT="${BUILD_ROOT:-${REPO_ROOT}/.build}"
PINNED_GHC="${PINNED_GHC:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc}"

OUTDIR="${BUILD_ROOT}/native-cli/pureth-obj"
BINDIR="${BUILD_ROOT}/native-cli/bin"
DRIVER="${BINDIR}/ghc-pure-th"
CHECK="${BINDIR}/pure-th-check"
PIPELINE_CHECK="${BINDIR}/pure-th-pipeline-check"

if [ ! -x "${PINNED_GHC}" ]; then
  echo "check-pure-th: pinned GHC not found: ${PINNED_GHC}" >&2
  echo "check-pure-th: set PINNED_GHC to a GHC 9.14 binary" >&2
  exit 2
fi
if ! "${PINNED_GHC}" --version 2>&1 | grep -q "9\.14"; then
  echo "check-pure-th: refusing non-9.14 GHC: $("${PINNED_GHC}" --version 2>&1)" >&2
  exit 2
fi

# Extra linker input for MstgCasHasher: OpenSSL libcrypto everywhere
# except Darwin (CommonCrypto lives in libSystem, no extra flag).
CRYPTO=""
if [ "$(uname -s)" != "Darwin" ]; then
  CRYPTO="-optl-lcrypto"
fi

mkdir -p "${OUTDIR}" "${BINDIR}"

# Bounded execution: GNU timeout when present (Linux CI), plain exec on
# hosts without it (macOS runners rely on the caller's wall clock).
bounded() {
  if command -v timeout >/dev/null 2>&1; then
    timeout -k 60 600 "$@"
  elif command -v gtimeout >/dev/null 2>&1; then
    gtimeout -k 60 600 "$@"
  else
    "$@"
  fi
}

echo "check-pure-th: building ghc-pure-th + pure-th-check with ${PINNED_GHC}"
# shellcheck disable=SC2086
bounded "${PINNED_GHC}" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers -package directory -package filepath -package process \
  -inative-hs/pure-th -inative-hs/bcov2 -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas \
  native-hs/pure-th/PureThMain.hs \
  ${CRYPTO} \
  -outputdir "${OUTDIR}" -o "${DRIVER}"
# shellcheck disable=SC2086
bounded "${PINNED_GHC}" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers -package directory -package filepath -package process \
  -inative-hs/pure-th -inative-hs/bcov2 -inative-hs/mstg-ir -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas \
  native-hs/pure-th/PureThCheck.hs \
  ${CRYPTO} \
  -outputdir "${OUTDIR}" -o "${CHECK}"
# shellcheck disable=SC2086
bounded "${PINNED_GHC}" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers -package directory -package filepath \
  -inative-hs/pure-th -inative-hs/bcov2 -inative-hs/mstg-ir -inative-hs/stg-to-mstg -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-cas \
  native-hs/pure-th/PureThPipelineCheck.hs \
  ${CRYPTO} \
  -outputdir "${OUTDIR}" -o "${PIPELINE_CHECK}"

run_gate() {
  local label="$1"
  local min_assertions="$2"
  shift 2
  local out status
  # A failing check binary must report its counts, not kill the script:
  # `set -e` ignores failures only with `||` or in condition position.
  out="$("$@" 2>&1)" || status=$?
  status=${status:-0}
  echo "${out}"
  if [ ${status} -ne 0 ]; then
    echo "check-pure-th: ${label} run failed with exit ${status}" >&2
    return 1
  fi
  local assertions failures skips
  assertions="$(printf '%s\n' "${out}" | sed -n 's/^assertions: //p' | tail -1)"
  failures="$(printf '%s\n' "${out}" | sed -n 's/^failures: //p' | tail -1)"
  skips="$(printf '%s\n' "${out}" | sed -n 's/^skips: //p' | tail -1)"
  if [ -z "${assertions}" ] || [ -z "${failures}" ] || [ -z "${skips}" ]; then
    echo "check-pure-th: ${label} run did not report counts" >&2
    return 1
  fi
  if [ "${assertions}" -lt "${min_assertions}" ] || [ "${failures}" -ne 0 ] || [ "${skips}" -ne 0 ]; then
    echo "check-pure-th: ${label} gate FAILED: assertions=${assertions} failures=${failures} skips=${skips} (want >=${min_assertions}/0/0)" >&2
    return 1
  fi
  echo "check-pure-th: ${label} gate GREEN: assertions=${assertions} failures=${failures} skips=${skips}"
}

cd "${REPO_ROOT}"
export PURE_TH_DRIVER="${DRIVER}"
run_gate "hermetic" 1000 "${CHECK}"
run_gate "poisoned-path" 1000 env "PATH=/nonexistent-poison" "${CHECK}"
run_gate "pipeline" 150 "${PIPELINE_CHECK}"
run_gate "pipeline-poisoned-path" 150 env "PATH=/nonexistent-poison" "${PIPELINE_CHECK}"
echo "check-pure-th: ALL GREEN"
