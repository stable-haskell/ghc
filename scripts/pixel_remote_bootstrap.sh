#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
#
# Idempotent fast remote pixel bootstrap with `ghcd` speedup (Slice A2).
#
# Single entrypoint for remote Mac pixel runs (darwin-3/4/5). Run this ON the
# remote checkout (typically via `scripts/remote_ssh.sh <host> ...`), or
# locally against any checkout: it sanitizes the environment, resolves the
# pinned GHC 9.14 toolchain, stages the boot-archive + bound native receipt,
# and hands off to `scripts/pixel.sh`.
#
# Usage:
#   pixel_remote_bootstrap.sh --variant <v> --way <w> [--out-dir DIR]
#     [--prefix DIR] [--install-prefix DIR] [--snapshot-from DIR]
#     [--no-daemon] [--dry-run] [--timeout-s SECS]
#
# Seams (env overrides, used by hermetic tests):
#   PIXEL_SH   path to the pixel.sh wrapper (default: <script-dir>/pixel.sh)
#   MAKE_BIN   make binary (default: `make` on PATH)
#   GHC_PKG    explicit ghc-pkg (verified: must report 9.14, never 9.8.4)
#   GHC_SRC    extracted GHC source tree (verified: configure.ac or VERSION,
#              never a *-raw-src checkout)
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PIXEL_SH="${PIXEL_SH:-${SCRIPT_DIR}/pixel.sh}"
MAKE_BIN="${MAKE_BIN:-make}"

VARIANT="" WAY="" OUT_DIR="" PREFIX=".build" INSTALL_PREFIX="" SNAPSHOT_FROM=""
DAEMON_MODE="on" DRY_RUN=0 TIMEOUT_S=21600

PIXEL_VARIANTS="temurin-jar graal-jar stock stock-stable-ghc ghc-ng-ncg ghc-ng-llvm"
PIXEL_WAYS="normal opt optasm optllvm O1 O2 prof profasm profthreaded threaded1 threaded2 threaded2_O2 ghci ghci-opt -O -O1"

usage() {
  cat >&2 <<'EOF'
usage: pixel_remote_bootstrap.sh --variant <v> --way <w> [--out-dir DIR] [--prefix DIR] [--install-prefix DIR] [--snapshot-from DIR] [--no-daemon] [--dry-run] [--timeout-s SECS]
  variant: temurin-jar | graal-jar | stock | stock-stable-ghc | ghc-ng-ncg | ghc-ng-llvm
  way:     normal | opt | optasm | optllvm | O1 | O2 | prof | profasm | profthreaded | threaded1 | threaded2 | threaded2_O2 | ghci | ghci-opt
  defaults: --prefix .build, --install-prefix /tmp/ghc-jvm-install-<variant>-<way>, --timeout-s 21600 (6h cap), daemon ON (ghcd speedup)
EOF
  exit 2
}

fail() {
  printf 'pixel_remote_bootstrap: error: %s\n' "$*" >&2
  exit 1
}

log() {
  printf 'pixel_remote_bootstrap: %s\n' "$*" >&2
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --variant) VARIANT="${2:-}"; shift 2 ;;
    --way) WAY="${2:-}"; shift 2 ;;
    --out-dir) OUT_DIR="${2:-}"; shift 2 ;;
    --prefix) PREFIX="${2:-}"; shift 2 ;;
    --install-prefix) INSTALL_PREFIX="${2:-}"; shift 2 ;;
    --snapshot-from) SNAPSHOT_FROM="${2:-}"; shift 2 ;;
    --no-daemon) DAEMON_MODE="off"; shift ;;
    --dry-run) DRY_RUN=1; shift ;;
    --timeout-s) TIMEOUT_S="${2:-}"; shift 2 ;;
    --help | -h) usage ;;
    --*) fail "unknown flag '$1'" ;;
    *) fail "unexpected argument '$1'" ;;
  esac
done

[[ -n "${VARIANT}" ]] || fail "--variant is required"
[[ -n "${WAY}" ]] || fail "--way is required"
case " ${PIXEL_VARIANTS} " in
  *" ${VARIANT} "*) ;;
  *) fail "unknown variant '${VARIANT}' (want one of: ${PIXEL_VARIANTS})" ;;
esac
case " ${PIXEL_WAYS} " in
  *" ${WAY} "*) ;;
  *) fail "unknown way '${WAY}' (want one of: ${PIXEL_WAYS})" ;;
esac
case "${TIMEOUT_S}" in
  '' | *[!0-9]* | 0*) fail "--timeout-s must be a positive integer (got '${TIMEOUT_S}')" ;;
esac
if [[ "${TIMEOUT_S}" -gt 21600 ]]; then
  fail "--timeout-s ${TIMEOUT_S} exceeds the 6h cap (21600)"
fi
[[ -n "${OUT_DIR}" ]] || OUT_DIR="pixel-out/${VARIANT}"
[[ -n "${INSTALL_PREFIX}" ]] || INSTALL_PREFIX="/tmp/ghc-jvm-install-${VARIANT}-${WAY}"

# ---- Environment sanitization: stale PYTHONPATH breaks nix python ----
# (No module named 'rpds.rpds' / missing jsonschema from a leaked host env).
# When already inside nix develop ($IN_NIX_SHELL), nix's own PYTHONPATH provides
# jsonschema and friends for stage_receipt, so preserve it cleanly.
if [[ -z "${IN_NIX_SHELL:-}" ]]; then
  if [[ -n "${PYTHONPATH:-}" ]]; then
    log "unsetting stale PYTHONPATH before entering nix develop"
  fi
  unset PYTHONPATH || true
fi

# ---- git identity: upstream runtests.py `git notes` warns otherwise ----
if ! git rev-parse --git-dir >/dev/null 2>&1; then
  fail "no .git in '$(pwd)': run from the remote checkout (rsynced host? re-clone first)"
fi
if ! git config user.name >/dev/null 2>&1; then
  git config user.name "Pixel Bootstrap"
  log "set local git user.name=Pixel Bootstrap"
fi
if ! git config user.email >/dev/null 2>&1; then
  git config user.email "pixel-bootstrap@localhost"
  log "set local git user.email=pixel-bootstrap@localhost"
fi

# ---- Pinned GHC 9.14 ghc-pkg (refuses 9.8.4 and other skewed majors) ----
GHC_PKG_CANDIDATE="${GHC_PKG:-}"
if [[ -z "${GHC_PKG_CANDIDATE}" ]]; then
  GHC_PKG_CANDIDATE="$(command -v ghc-pkg 2>/dev/null || true)"
fi
[[ -n "${GHC_PKG_CANDIDATE}" ]] || fail "no ghc-pkg: set GHC_PKG to the pinned 9.14 ghc-pkg"
[[ -x "${GHC_PKG_CANDIDATE}" ]] || fail "GHC_PKG='${GHC_PKG_CANDIDATE}' is missing or not executable"
GHC_PKG_VERSION="$("${GHC_PKG_CANDIDATE}" --version 2>/dev/null || true)"
case "${GHC_PKG_VERSION}" in
  *9.14*) ;;
  *9.8.4*) fail "GHC_PKG='${GHC_PKG_CANDIDATE}' reports 9.8.4, want pinned 9.14 (refusing version-skewed package db)" ;;
  *) fail "GHC_PKG='${GHC_PKG_CANDIDATE}' reports '${GHC_PKG_VERSION:-unknown}', want pinned 9.14" ;;
esac
GHC_PKG="${GHC_PKG_CANDIDATE}"

# ---- Real extracted GHC_SRC (refuses *-raw-src tarballs) ----
GHC_SRC_DIR="${GHC_SRC:-}"
[[ -n "${GHC_SRC_DIR}" ]] || fail "no GHC source tree: set GHC_SRC to the extracted pinned 9.14 tree"
case "${GHC_SRC_DIR}" in
  *-raw-src | *-raw-src/) fail "GHC_SRC='${GHC_SRC_DIR}' is a raw tarball checkout (*-raw-src); use the extracted tree" ;;
esac
[[ -d "${GHC_SRC_DIR}" ]] || fail "GHC_SRC='${GHC_SRC_DIR}' is not a directory"
if [[ ! -f "${GHC_SRC_DIR}/configure.ac" && ! -f "${GHC_SRC_DIR}/VERSION" ]]; then
  fail "GHC_SRC='${GHC_SRC_DIR}' has no configure.ac or VERSION (not a GHC source tree)"
fi

# ---- PYTHON that will run under nix develop ----
if command -v python3 >/dev/null 2>&1; then
  PYTHON="$(command -v python3)"
else
  fail "no python3 on PATH"
fi

# ---- Idempotent boot-archive + bound native receipt staging ----
# Read-only receipt prefixes fail cleanup with `Permission denied`, so grant
# owner-write before any re-staging (chmod -R u+w is a no-op when absent).
stage_receipt() {
  if [[ -d "${PREFIX}/demo-bootlib" ]]; then
    chmod -R u+w "${PREFIX}/demo-bootlib" 2>/dev/null || true
  fi
  if [[ -d "${PREFIX}/boot-archive" ]]; then
    chmod -R u+w "${PREFIX}/boot-archive" 2>/dev/null || true
  fi
  if [[ -d "${INSTALL_PREFIX}" ]]; then
    chmod -R u+w "${INSTALL_PREFIX}" 2>/dev/null || true
  fi
  if [[ -n "${SNAPSHOT_FROM}" ]]; then
    [[ -f "${SNAPSHOT_FROM}/bootlib.index.json" ]] \
      || fail "--snapshot-from '${SNAPSHOT_FROM}' lacks bootlib.index.json"
    "${MAKE_BIN}" prepare-demo-stage "DEMO_SNAPSHOT_FROM=${SNAPSHOT_FROM}" "BUILD_ROOT=${PREFIX}"
  else
    "${MAKE_BIN}" prepare-demo-stage "BUILD_ROOT=${PREFIX}"
  fi
  "${MAKE_BIN}" prepare-boot-archive "BUILD_ROOT=${PREFIX}"
  "${MAKE_BIN}" install-demo "BUILD_ROOT=${PREFIX}" "PREFIX=${INSTALL_PREFIX}"
  "${MAKE_BIN}" native-jar-build supervisor-build install-native-cli "BUILD_ROOT=${PREFIX}" "PREFIX=${INSTALL_PREFIX}" "NATIVE_CMD_NAME=jvm-unknown-java25-ghc"
}

# ---- Resolve the pixel.sh handoff (ghcd daemon mode travels via env) ----
GITREV="$(git rev-parse HEAD 2>/dev/null || true)"
[[ -n "${GITREV}" ]] || fail "cannot read git HEAD for the pixel.sh @<gitrev> freshness guard"
PIXEL_ARGS=("${PIXEL_SH}" "${VARIANT}@${GITREV}" "${WAY}" --out-dir "${OUT_DIR}")
PIXEL_CMD="env -u PYTHONPATH nix develop --command ${PIXEL_SH} ${VARIANT}@${GITREV} ${WAY} --out-dir ${OUT_DIR}"

if [[ "${DRY_RUN}" == "1" ]]; then
  cat <<EOF
PYTHON=${PYTHON}
GHC_PKG=${GHC_PKG}
GHC_SRC=${GHC_SRC_DIR}
DAEMON_MODE=${DAEMON_MODE}
TIMEOUT_S=${TIMEOUT_S}
CMD: timeout ${TIMEOUT_S} ${PIXEL_CMD}
EOF
  exit 0
fi

log "staging boot-archive + bound native receipt under ${PREFIX}"
stage_receipt

export GHC_SRC="${GHC_SRC_DIR}"
export GHC_PKG
export TEST_HC="${TEST_HC:-${INSTALL_PREFIX}/bin/jvm-unknown-java25-ghc}"
if [[ "${DAEMON_MODE}" == "on" ]]; then
  export GHC_JVM_USE_GHCD="${GHC_JVM_USE_GHCD:-1}"
fi
mkdir -p "${OUT_DIR}"
log "handing off: timeout ${TIMEOUT_S} ${PIXEL_CMD}"
if [[ -n "${IN_NIX_SHELL:-}" ]]; then
  exec timeout "${TIMEOUT_S}" "${PIXEL_ARGS[@]}"
fi
unset PYTHONPATH || true
exec timeout "${TIMEOUT_S}" nix develop --command "${PIXEL_ARGS[@]}"
