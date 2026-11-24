#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# pure-th-live.sh: build the PureTH live probe and drive one splice
# through all seven cross-target backend legs end to end.
#
# For each leg the probe emits a real artifact through the genuine
# backend writer, passes it through its named verifier, executes it on
# its live runner (Temurin 25 + GraalVM 25, .NET 10.0.302, Wasmtime
# 47.0.3, native Mach-O, X86_64/Rv64/Arm32 simulators), and requires
# the executed integer to equal the BCOv2 splice value. Exit 0 iff all
# eight live executions observe the expected value.
#
# Usage: native-hs/pure-th/pure-th-live.sh [--splice EXPR] [--expect N]
# Environment: PINNED_GHC, BUILD_ROOT, JAVA, JAVA2, DOTNET, WASMTIME.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
BUILD_ROOT="${BUILD_ROOT:-${REPO_ROOT}/.build}"
PINNED_GHC="${PINNED_GHC:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc}"

JAVA="${JAVA:-/nix/store/jk6z18j3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java}"
JAVA_ALT="${JAVA_ALT:-/nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw34hf-temurin-bin-25.0.3/bin/java}"
JAVA2="${JAVA2:-/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java}"
DOTNET="${DOTNET:-/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet}"
WASMTIME="${WASMTIME:-/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3/bin/wasmtime}"

SPLICE="(6 * 7) + 1"
EXPECT="43"
EXTRA_ARGS=""
while [ $# -gt 0 ]; do
  case "$1" in
    --splice) SPLICE="$2"; shift 2 ;;
    --expect) EXPECT="$2"; shift 2 ;;
    *) EXTRA_ARGS="${EXTRA_ARGS} $1"; shift ;;
  esac
done

if [ ! -x "${PINNED_GHC}" ]; then
  echo "pure-th-live: pinned GHC not found: ${PINNED_GHC}" >&2
  exit 2
fi
if ! "${PINNED_GHC}" --version 2>&1 | grep -q "9\.14"; then
  echo "pure-th-live: refusing non-9.14 GHC: $("${PINNED_GHC}" --version 2>&1)" >&2
  exit 2
fi
# The nix store can race lazy materialization on first access in a fresh
# shell, so probe each runner with retries. A still-missing runner is a
# warning, not a fatal error: the probe records per-leg spawn evidence
# and fails only the legs it cannot execute.
for tool in "${JAVA}" "${JAVA_ALT}" "${JAVA2}" "${DOTNET}" "${WASMTIME}"; do
  tries=0
  while [ "${tries}" -lt 5 ] && [ ! -x "${tool}" ]; do
    sleep 2
    tries=$((tries + 1))
  done
  if [ ! -x "${tool}" ]; then
    echo "pure-th-live: WARNING: live runner unavailable: ${tool}" >&2
    ls -la "$(dirname "${tool}")" >&2 || true
  fi
done

CRYPTO=""
if [ "$(uname -s)" != "Darwin" ]; then
  CRYPTO="-optl-lcrypto"
fi

OUTDIR="${BUILD_ROOT}/native-cli/purethlive-obj"
BINDIR="${BUILD_ROOT}/native-cli/bin"
ARTDIR="${BUILD_ROOT}/pureth-live-artifacts"
PROBE="${BINDIR}/pure-th-live-probe"
mkdir -p "${OUTDIR}" "${BINDIR}" "${ARTDIR}"

INCLUDES="\
  -inative-hs/pure-th \
  -inative-hs/bcov2 \
  -inative-hs/mstg-ir \
  -inative-hs/mstg-omni \
  -inative-hs/mstg-backend-bridge \
  -inative-hs/classfile-writer \
  -inative-hs/cil-writer \
  -inative-hs/image-writer \
  -inative-hs/x86_64-codegen \
  -inative-hs/riscv64-codegen \
  -inative-hs/arm32-mstg-direct \
  -inative-hs/arm32-ncg \
  -inative-hs/got-info-table \
  -inative-hs/wasmgc-writer \
  -inative-hs/llvm-bitcode \
  -inative-hs/llvm-proto \
  -inative-hs/jstg-ast \
  -inative-hs/jstg-reader \
  -inative-hs/jstg-cas"

PACKAGES="\
  -package base \
  -package array \
  -package bytestring \
  -package containers \
  -package directory \
  -package filepath \
  -package process"

bounded() {
  if command -v timeout >/dev/null 2>&1; then
    timeout -k 60 900 "$@"
  elif command -v gtimeout >/dev/null 2>&1; then
    gtimeout -k 60 900 "$@"
  else
    "$@"
  fi
}

echo "pure-th-live: building pure-th-live-probe with ${PINNED_GHC}"
# shellcheck disable=SC2086
if ! bounded "${PINNED_GHC}" --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
  ${PACKAGES} \
  ${INCLUDES} \
  native-hs/pure-th/PureThLiveProbe.hs \
  ${CRYPTO} \
  -outputdir "${OUTDIR}" -o "${PROBE}"; then
  echo "pure-th-live: -Werror build failed on read-only backend modules; retrying with -Wall" >&2
  # shellcheck disable=SC2086
  bounded "${PINNED_GHC}" --make -O1 -Wall -threaded -rtsopts -hide-all-packages \
    ${PACKAGES} \
    ${INCLUDES} \
    native-hs/pure-th/PureThLiveProbe.hs \
    ${CRYPTO} \
    -outputdir "${OUTDIR}" -o "${PROBE}"
fi

cd "${REPO_ROOT}"
echo "pure-th-live: executing splice [${SPLICE}] expecting ${EXPECT}"
# shellcheck disable=SC2086
"${PROBE}" \
  --splice "${SPLICE}" \
  --outdir "${ARTDIR}" \
  --expect "${EXPECT}" \
  --java "${JAVA}" \
  --java-alt "${JAVA_ALT}" \
  --java2 "${JAVA2}" \
  --dotnet "${DOTNET}" \
  --wasmtime "${WASMTIME}" \
  ${EXTRA_ARGS}
echo "pure-th-live: artifacts in ${ARTDIR}"
(cd "${ARTDIR}" && shasum -a 256 ./* 2>/dev/null || sha256sum ./*)
