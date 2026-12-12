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
#     [--repo-sync-bundle FILE] [--allow-raw-src-symlink]
#     [--no-daemon] [--dry-run] [--timeout-s SECS]
#
# Host-agnostic (Speed S1): with no d3/d4/d5 paths baked in, one
# `--host mac-pool` submission runs on any darwin-3/4/5 host by auto-detecting
# the clean checkout, the boot snapshot, and the frontend store path.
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

# job-1635 RCA: `git reset --hard` in the --repo-sync-bundle block below can
# rewrite this very file while bash is still executing it at a fixed byte
# offset, so newly added lines (e.g. the seatbelt block) are silently skipped
# (`GHC_JVM_TEST_COMPILER_PROFILE is unset`). Capture the original argv now so
# the post-sync re-exec preserves every caller flag verbatim while reading the
# freshly synced script cleanly from byte 0.
ORIG_ARGS=("$@")

VARIANT="" WAY="" OUT_DIR="" PREFIX=".build" INSTALL_PREFIX="" SNAPSHOT_FROM=""
DAEMON_MODE="on" DRY_RUN=0 TIMEOUT_S=21600 SHARD=""
REPO_SYNC_BUNDLE="${REPO_SYNC_BUNDLE:-}" ALLOW_RAW_SRC_SYMLINK=0

PIXEL_VARIANTS="temurin-jar graal-jar stock stock-stable-ghc ghc-ng-ncg ghc-ng-llvm"
PIXEL_WAYS="normal opt optasm optllvm O1 O2 prof profasm profthreaded threaded1 threaded2 threaded2_O2 ghci ghci-opt -O -O1"

usage() {
  cat >&2 <<'EOF'
usage: pixel_remote_bootstrap.sh --variant <v> --way <w> [--out-dir DIR] [--prefix DIR] [--install-prefix DIR] [--snapshot-from DIR] [--repo-sync-bundle FILE] [--allow-raw-src-symlink] [--no-daemon] [--dry-run] [--timeout-s SECS] [--shard K/N]
  variant: temurin-jar | graal-jar | stock | stock-stable-ghc | ghc-ng-ncg | ghc-ng-llvm
  way:     normal | opt | optasm | optllvm | O1 | O2 | prof | profasm | profthreaded | threaded1 | threaded2 | threaded2_O2 | ghci | ghci-opt
  shard:   optional K/N (1-based, 1 <= K <= N) forwarded as `-- --shard K/N` to pixel.sh for 3-Mac sharded sweeps; heap defaults to JAVA_TOOL_OPTIONS=-Xmx4g
  defaults: --prefix .build, --install-prefix /private/tmp/ghc-jvm-install-<variant>-<way>, --timeout-s 21600 (6h cap), daemon ON (ghcd speedup)
  host-agnostic: --snapshot-from defaults to the first /private/tmp/d{3,4,5}-boot-snap carrying validation-receipt.json + bootlib.index.json;
    the checkout defaults to the first live /private/tmp/jvm-ghc-d{3,4,5}-clean (or /tmp/...) repo; ${PREFIX}/frontend auto-links to the newest /nix/store/*-ghc-jvm-frontend-0.1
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
    --repo-sync-bundle) REPO_SYNC_BUNDLE="${2:-}"; shift 2 ;;
    --allow-raw-src-symlink) ALLOW_RAW_SRC_SYMLINK=1; shift ;;
    --no-daemon) DAEMON_MODE="off"; shift ;;
    --dry-run) DRY_RUN=1; shift ;;
    --timeout-s) TIMEOUT_S="${2:-}"; shift 2 ;;
    --shard)
      [[ -n "${2:-}" ]] || fail "--shard needs a K/N value (got empty; want K/N, e.g. 1/3)"
      SHARD="${2}"; shift 2 ;;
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
# ---- Optional --shard K/N for 3-Mac sharded sweeps (w257-06) ----
# Validated fail-closed: shape ^\d+/\d+$ (bash: ^[0-9]+/[0-9]+$) and
# 1 <= K <= N. Forwarded verbatim as `-- --shard K/N` to pixel.sh, which
# passes it through to run_upstream_runtests.py.
if [[ -n "${SHARD}" ]]; then
  if [[ ! "${SHARD}" =~ ^[0-9]+/[0-9]+$ ]]; then
    fail "--shard '${SHARD}' is malformed (want K/N, 1-based, e.g. 1/3)"
  fi
  _shard_k="${SHARD%%/*}"
  _shard_n="${SHARD##*/}"
  # Strip leading zeros safely in base 10 (08 would trip octal parsing).
  _shard_k="$((10#${_shard_k}))"
  _shard_n="$((10#${_shard_n}))"
  if [[ "${_shard_n}" -lt 1 || "${_shard_k}" -lt 1 || "${_shard_k}" -gt "${_shard_n}" ]]; then
    fail "--shard '${SHARD}' out of range (want 1 <= K <= N, N >= 1)"
  fi
  SHARD="${_shard_k}/${_shard_n}"
  unset _shard_k _shard_n
fi

# ---- INV-COMP-008: stale-daemon refusal; bootstrap NEVER signals ----
# A daemon/worker serving a previous compiler/RTS epoch must never
# survive into a new bootstrap run (INV-COMP-008.1). Correct owned
# lifecycle lives with the spawners, never here: bootstrap spawns no
# daemon -- ghcd auto-spawns socket-scoped under
# /tmp/ghc-daemon-<uid>/<target>/<compiler-id>/ghcd.sock and stops via
# `<compiler> --daemon-stop --socket <sock>`; Python spawners hold the
# Popen handle and stop their own child/socket. Nothing writes
# ${PREFIX}/.ghcd.pid or .resident-worker.pid, so a pid recorded there
# can never prove ownership: a bare pid is recyclable and a cmdline
# substring match (`ghcd` in an editor's argv) is not identity.
# Bootstrap therefore sends NO signal to any process. It only fails
# closed (abort) when a stale record or a stale-shaped daemon is
# present, and clears records whose pid is provably dead.
# Seam: PIXEL_BOOTSTRAP_NO_STALE_KILL=1 skips the refusal entirely.

_refuse_unverifiable_pidrecord() {
  local _pidfile="$1" _pid
  [[ -f "${_pidfile}" ]] || return 0
  _pid="$(awk 'NR==1{print $1}' "${_pidfile}" 2>/dev/null || true)"
  case "${_pid}" in
    '' | *[!0-9]*)
      fail "owned-daemon record '${_pidfile}' has malformed pid '${_pid}'; refusing to guess which process to signal (fail-closed, INV-COMP-008)"
      ;;
  esac
  if [[ "$((10#${_pid}))" -lt 2 || "$((10#${_pid}))" -eq "$$" ]]; then
    fail "owned-daemon record '${_pidfile}' pid ${_pid} is not a verifiable daemon pid; refusing (fail-closed, INV-COMP-008)"
  fi
  if ! kill -0 "${_pid}" 2>/dev/null; then
    log "removing stale owned-daemon record ${_pidfile} (pid ${_pid} not running)"
    rm -f "${_pidfile}"
    return 0
  fi
  fail "pid ${_pid} recorded in '${_pidfile}' is still running but bootstrap cannot verify it is the daemon that wrote the record (no writer, recyclable pid, cmdline is not identity); refusing to signal it based on the record alone -- stop it via its owner/socket --daemon-stop (fail-closed, INV-COMP-008)"
}

stop_stale_daemons() {
  if [[ "${PIXEL_BOOTSTRAP_NO_STALE_KILL:-0}" == "1" ]]; then
    return 0
  fi
  if [[ "${DRY_RUN}" == "1" ]]; then
    log "dry-run: owned-daemon shutdown skipped; a dry run never signals any process (INV-COMP-008)"
    return 0
  fi
  _refuse_unverifiable_pidrecord "${PREFIX}/.ghcd.pid"
  _refuse_unverifiable_pidrecord "${PREFIX}/.resident-worker.pid"
  if command -v pgrep >/dev/null 2>&1; then
    local _stale=""
    _stale="$(pgrep -f '^([^[:space:]]*/)?ghcd?[[:space:]]+.*--daemon([[:space:]]|$)' 2>/dev/null || true)"
    if [[ -n "${_stale}" ]]; then
      fail "stale ghcd daemon(s) not owned by this PREFIX are running (pids: $(printf '%s' "${_stale}" | tr '\n' ' ')); refusing to signal unowned processes -- stop them via their owner (fail-closed, INV-COMP-008)"
    fi
    _stale="$(pgrep -f '^([^[:space:]]*/)?java[[:space:]]+.*[.[:space:]]ResidentSourceWorker([[:space:]]|$)' 2>/dev/null || true)"
    if [[ -n "${_stale}" ]]; then
      fail "stale ResidentSourceWorker process(es) not owned by this PREFIX are running (pids: $(printf '%s' "${_stale}" | tr '\n' ' ')); refusing to signal unowned processes -- stop them via their owner (fail-closed, INV-COMP-008)"
    fi
  fi
}
stop_stale_daemons

[[ -n "${OUT_DIR}" ]] || OUT_DIR="pixel-out/${VARIANT}"
[[ -n "${INSTALL_PREFIX}" ]] || INSTALL_PREFIX="/private/tmp/ghc-jvm-install-${VARIANT}-${WAY}"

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

# ---- Host-agnostic checkout (S1): never hardcode a d3/d4/d5 path ----
# Any `--host mac-pool` submission runs this script on whichever darwin-3/4/5
# host picks it up, so when a bundle sync is requested (or there is no usable
# checkout here at all) probe the per-host clean checkouts and cd into the
# first live repo. Seam: PIXEL_CLEAN_REPO_CANDIDATES (colon-separated).
if [[ -n "${REPO_SYNC_BUNDLE}" ]] || ! git rev-parse --git-dir >/dev/null 2>&1; then
  CLEAN_CANDIDATES="${PIXEL_CLEAN_REPO_CANDIDATES:-/private/tmp/jvm-ghc-d3-clean:/private/tmp/jvm-ghc-d4-clean:/private/tmp/jvm-ghc-d5-clean:/tmp/jvm-ghc-d3-clean:/tmp/jvm-ghc-d4-clean:/tmp/jvm-ghc-d5-clean}"
  IFS=':' read -ra CLEAN_DIRS <<< "${CLEAN_CANDIDATES}"
  for cand in "${CLEAN_DIRS[@]}"; do
    [[ -n "${cand}" ]] || continue
    if [[ -d "${cand}" ]] && git -C "${cand}" rev-parse --git-dir >/dev/null 2>&1; then
      cd "${cand}" || fail "cannot cd into clean repo '${cand}'"
      log "using clean repo '${cand}'"
      break
    fi
  done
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

# ---- Repo bundle sync (S1): pin the checkout to the submitted master ----
# Real mutation only; a dry run merely reports the bundle. `.build`/`.cache`
# survive the clean so prewarmed remotes keep their edge.
if [[ -n "${REPO_SYNC_BUNDLE}" && "${DRY_RUN}" != "1" && "${PIXEL_BOOTSTRAP_RESYNCED:-0}" != "1" ]]; then
  [[ -f "${REPO_SYNC_BUNDLE}" ]] || fail "--repo-sync-bundle '${REPO_SYNC_BUNDLE}' is not a file"
  git fetch "${REPO_SYNC_BUNDLE}" refs/heads/master \
    || fail "git fetch refs/heads/master from '${REPO_SYNC_BUNDLE}' failed"
  git reset --hard FETCH_HEAD || fail "git reset --hard FETCH_HEAD failed"
  git clean -fdx -e .build -e .cache -e pixel-out || fail "git clean -fdx failed"
  log "synced checkout to bundle '${REPO_SYNC_BUNDLE}' (refs/heads/master)"
  # job-1635 fix: the reset above may have rewritten this very script file, so
  # the current bash image (fixed byte offset) is stale. Re-exec the freshly
  # synced script from byte 0 with the original argv verbatim; the resynced
  # run skips this block via PIXEL_BOOTSTRAP_RESYNCED=1 (no duplicate fetch).
  export PIXEL_BOOTSTRAP_RESYNCED=1 PIXEL_AUTO_STORE_DISCOVER=1
  _resync_top="$(git rev-parse --show-toplevel 2>/dev/null || true)"
  _resynced_sh="${SCRIPT_DIR}/pixel_remote_bootstrap.sh"
  if [[ -n "${_resync_top}" && -f "${_resync_top}/scripts/pixel_remote_bootstrap.sh" ]]; then
    _resynced_sh="${_resync_top}/scripts/pixel_remote_bootstrap.sh"
  fi
  log "re-execing resynced script '${_resynced_sh}' from byte 0"
  exec bash "${_resynced_sh}" "${ORIG_ARGS[@]+"${ORIG_ARGS[@]}"}"
fi

# ---- Pinned GHC 9.14 ghc-pkg (refuses 9.8.4 and other skewed majors) ----
# In remote bare-SSH mode (--repo-sync-bundle or PIXEL_AUTO_STORE_DISCOVER=1),
# bare PATH lacks /nix/store/* and /nix/var/nix/profiles/default/bin; discover
# the provisioned 9.14 ghc-pkg and GHC_SRC from /nix/store automatically.
if [[ -n "${REPO_SYNC_BUNDLE}" || "${PIXEL_AUTO_STORE_DISCOVER:-0}" == "1" ]]; then
  if [[ -d "/nix/var/nix/profiles/default/bin" ]]; then
    # Guarded append (job-1726): an already-present profile bin must not
    # duplicate on re-exec, or downstream stage-input PATH checks refuse.
    case ":${PATH}:" in
      *":/nix/var/nix/profiles/default/bin:"*) ;;
      *) export PATH="${PATH}:/nix/var/nix/profiles/default/bin" ;;
    esac
  fi
  if [[ -S "/nix/var/nix/daemon-socket/socket" && -z "${NIX_REMOTE:-}" ]]; then
    export NIX_REMOTE="daemon"
  fi
fi
GHC_PKG_EXPLICIT=0
if [[ -n "${GHC_PKG:-}" ]]; then
  GHC_PKG_EXPLICIT=1
fi
GHC_PKG_CANDIDATE="${GHC_PKG:-}"
if [[ -z "${GHC_PKG_CANDIDATE}" ]]; then
  GHC_PKG_CANDIDATE="$(command -v ghc-pkg 2>/dev/null || true)"
fi
if [[ "${GHC_PKG_EXPLICIT}" == "0" ]] && [[ -n "${REPO_SYNC_BUNDLE}" || "${PIXEL_AUTO_STORE_DISCOVER:-0}" == "1" ]]; then
  cand_ver=""
  if [[ -n "${GHC_PKG_CANDIDATE}" && -x "${GHC_PKG_CANDIDATE}" ]]; then
    cand_ver="$("${GHC_PKG_CANDIDATE}" --version 2>/dev/null || true)"
  fi
  case "${cand_ver}" in
    *9.14*) ;;
    *)
      pkg_glob="${PIXEL_GHC_PKG_STORE_GLOB:-/nix/store/*-ghc-9.14*/bin/ghc-pkg}"
      # shellcheck disable=SC2086
      for cand in ${pkg_glob}; do
        case "${cand}" in *wasm*) continue ;; esac
        if [[ -x "${cand}" ]]; then
          GHC_PKG_CANDIDATE="${cand}"
          log "auto-detected GHC_PKG='${GHC_PKG_CANDIDATE}' from store (overriding non-9.14 PATH)"
          break
        fi
      done
      ;;
  esac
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
# Explicit `GHC_SRC=*raw-src` is always refused at preflight unless the
# caller passes --allow-raw-src-symlink. The host-provisioned
# /tmp/ghc-9.14.1-src symlink is accepted as-is when no pinned
# *-ghc-9.14.1-source store path exists (its literal path never matches
# *-raw-src, and the target is never re-examined).
GHC_SRC_DIR="${GHC_SRC:-}"
if [[ -z "${GHC_SRC_DIR}" ]] && [[ -n "${REPO_SYNC_BUNDLE}" || "${PIXEL_AUTO_STORE_DISCOVER:-0}" == "1" ]]; then
  src_glob="${PIXEL_GHC_SRC_STORE_GLOB:-/nix/store/*-ghc-9.14*-source}"
  # shellcheck disable=SC2086
  for cand in ${src_glob}; do
    # job-1653: only a full extracted tree carrying the testsuite driver
    # qualifies. A nofib-only/partial *-source checkout without
    # testsuite/driver/runtests.py (e.g. d3's) is skipped so discovery
    # falls through to the *-raw-src auto-link below instead of handing
    # pixel.sh a tree its preflight refuses.
    if [[ -d "${cand}" && -f "${cand}/testsuite/driver/runtests.py" ]]; then
      GHC_SRC_DIR="${cand}"
      log "auto-detected GHC_SRC='${GHC_SRC_DIR}' from store"
      break
    fi
  done
  if [[ -z "${GHC_SRC_DIR}" ]]; then
    raw_glob="${PIXEL_GHC_RAW_SRC_STORE_GLOB:-/nix/store/*-ghc-9.14*-raw-src}"
    # shellcheck disable=SC2086
    for cand in ${raw_glob}; do
      if [[ -d "${cand}" && -f "${cand}/testsuite/driver/runtests.py" ]]; then
        ln -sfn "${cand}" /tmp/ghc-9.14.1-src 2>/dev/null || true
        if [[ -d "/tmp/ghc-9.14.1-src" ]]; then
          GHC_SRC_DIR="/tmp/ghc-9.14.1-src"
          log "auto-linked GHC_SRC='${GHC_SRC_DIR}' -> '${cand}'"
          break
        fi
      fi
    done
  fi
  if [[ -z "${GHC_SRC_DIR}" ]]; then
    fail "no GHC source tree with testsuite/driver/runtests.py in store (refusing nofib-only or partial checkout; set GHC_SRC to the extracted pinned 9.14 tree)"
  fi
fi
[[ -n "${GHC_SRC_DIR}" ]] || fail "no GHC source tree: set GHC_SRC to the extracted pinned 9.14 tree"
PROVISIONED_SRC_SYMLINK=0
if [[ "${GHC_SRC_DIR}" == "/tmp/ghc-9.14.1-src" && -L "${GHC_SRC_DIR}" ]]; then
  # job-1653: a store *-source match supersedes the provisioned symlink only
  # when it is a usable full tree carrying testsuite/driver/runtests.py; a
  # nofib-only/partial *-source checkout (e.g. d3's) never does.
  # Seam: PIXEL_GHC_SRC_STORE_SUPERSEDE_GLOB (default store glob).
  _store_src_usable=0
  _supersede_glob="${PIXEL_GHC_SRC_STORE_SUPERSEDE_GLOB:-/nix/store/*-ghc-9.14.1-source*}"
  # shellcheck disable=SC2086
  for _ss in ${_supersede_glob}; do
    if [[ -f "${_ss}/testsuite/driver/runtests.py" ]]; then
      _store_src_usable=1
      break
    fi
  done
  unset _ss _supersede_glob
  if [[ "${_store_src_usable}" != "1" ]]; then
    PROVISIONED_SRC_SYMLINK=1
    log "accepting provisioned GHC_SRC symlink '${GHC_SRC_DIR}' (no usable store source with testsuite/driver/runtests.py present)"
  fi
  unset _store_src_usable
fi
if [[ "${PROVISIONED_SRC_SYMLINK}" != "1" ]]; then
  case "${GHC_SRC_DIR}" in
    *-raw-src | *-raw-src/)
      if [[ "${ALLOW_RAW_SRC_SYMLINK}" == "1" ]]; then
        log "accepting raw-src GHC_SRC='${GHC_SRC_DIR}' via --allow-raw-src-symlink"
      else
        fail "GHC_SRC='${GHC_SRC_DIR}' is a raw tarball checkout (*-raw-src); use the extracted tree"
      fi
      ;;
  esac
fi
[[ -d "${GHC_SRC_DIR}" ]] || fail "GHC_SRC='${GHC_SRC_DIR}' is not a directory"
if [[ ! -f "${GHC_SRC_DIR}/configure.ac" && ! -f "${GHC_SRC_DIR}/VERSION" ]]; then
  fail "GHC_SRC='${GHC_SRC_DIR}' has no configure.ac or VERSION (not a GHC source tree)"
fi

# ---- Pinned Nix store nix PATH-order fix (job-1663/job-1666 RCA) ----
# `remote_ssh.py` launches `bash -lc` even inside `nix develop`, so macOS
# /etc/profile (`path_helper` + /etc/paths.d/nix) moves `/sbin` and
# `/nix/var/nix/profiles/default/bin` AHEAD of the devShell `/nix/store/*`
# bins on PATH. On d4 that profile nix is a standalone wrapper binary (not
# a symlink into /nix/store), so plain `command -v nix` resolves non-store
# and `make install-tool-runtime-roots` fails closed ("resolved nix is not
# a Nix store binary"). Resolve the current nix through symlinks (readlink
# loop mirroring `Makefile:5444-5450`); when it does NOT land in
# /nix/store/*, prefer a store nix and move its bin/ to the FRONT of PATH
# so stage makes and validators inherit it. Discovery is a PATH scan for
# *nix* bins that themselves resolve to store, then PIXEL_NIX_STORE_GLOB
# (skipping -dev/-doc/-man). The glob fallback runs when already inside
# `nix develop` (the job-1663 shape: devShell store bins sit behind the
# wrapper on PATH), when the caller pins PIXEL_NIX_STORE_GLOB explicitly
# (hermetic tests), or when nix is missing entirely on a bundle/discover
# run (bare-SSH staging, which must re-enter `nix develop`); otherwise a
# foreign non-store nix already on PATH (e.g. a test stub) — and a missing
# nix with neither timeout nor bundle/discover (the fail-closed contract) —
# is left alone, and only a PATH-present store bin is promoted by reorder.
# Seam: PIXEL_NIX_STORE_GLOB (default store glob).
_nix_raw="$(command -v nix 2>/dev/null || true)"
_nix_resolved="${_nix_raw}"
if [[ -n "${_nix_raw}" ]]; then
  _nix_depth=0
  while [[ "${_nix_depth}" -lt 16 && -L "${_nix_resolved}" ]]; do
    _nix_link="$(readlink "${_nix_resolved}" 2>/dev/null || true)"
    [[ -n "${_nix_link:-}" ]] || break
    case "${_nix_link}" in
      /*) _nix_resolved="${_nix_link}" ;;
      *) _nix_resolved="$(dirname "${_nix_resolved}")/${_nix_link}" ;;
    esac
    _nix_depth=$((_nix_depth + 1))
  done
  unset _nix_link _nix_depth
fi
case "${_nix_resolved}" in
  /nix/store/*) ;;
  *)
    _nix_store=""
    IFS=':' read -ra _nix_dirs <<< "${PATH:-}" || true
    for _d in ${_nix_dirs[@]+"${_nix_dirs[@]}"}; do
      [[ -n "${_d:-}" ]] || continue
      case "${_d}" in
        *nix*)
          if [[ -x "${_d}/nix" ]]; then
            _cand_res="${_d}/nix"; _cand_depth=0
            while [[ "${_cand_depth}" -lt 16 && -L "${_cand_res}" ]]; do
              _cand_link="$(readlink "${_cand_res}" 2>/dev/null || true)"
              [[ -n "${_cand_link:-}" ]] || break
              case "${_cand_link}" in
                /*) _cand_res="${_cand_link}" ;;
                *) _cand_res="$(dirname "${_cand_res}")/${_cand_link}" ;;
              esac
              _cand_depth=$((_cand_depth + 1))
            done
            case "${_cand_res}" in
              /nix/store/*)
                case "${_d}" in
                  *-dev*|*-doc*|*-man*) ;;
                  *) _nix_store="${_d}/nix"; break ;;
                esac
                ;;
            esac
            unset _cand_res _cand_depth _cand_link
          fi
          ;;
      esac
    done
    unset _d
    if [[ -z "${_nix_store}" ]] && { [[ -n "${IN_NIX_SHELL:-}" ]] || [[ -n "${PIXEL_NIX_STORE_GLOB:-}" ]] || { [[ -z "${_nix_raw}" ]] && { [[ -n "${REPO_SYNC_BUNDLE}" ]] || [[ "${PIXEL_AUTO_STORE_DISCOVER:-0}" == "1" ]]; }; }; }; then
      _nix_glob="${PIXEL_NIX_STORE_GLOB:-/nix/store/*-nix-*/bin/nix}"
      # shellcheck disable=SC2086
      for _cand in ${_nix_glob}; do
        case "${_cand}" in *-dev*|*-doc*|*-man*) continue ;; esac
        if [[ -x "${_cand}" ]]; then
          _nix_store="${_cand}"
          break
        fi
      done
      unset _cand _nix_glob
    fi
    if [[ -n "${_nix_store}" ]]; then
      log "selected Nix store nix='${_nix_store}' over wrapper '${_nix_raw:-<missing>}' (job-1666 PATH-order fix)"
      _nix_bindir="$(dirname "${_nix_store}")"
      _nix_rest=""
      IFS=':' read -ra _nix_path <<< "${PATH:-}" || true
      for _p in ${_nix_path[@]+"${_nix_path[@]}"}; do
        [[ -n "${_p:-}" && "${_p}" != "${_nix_bindir}" ]] || continue
        if [[ -z "${_nix_rest}" ]]; then
          _nix_rest="${_p}"
        else
          _nix_rest="${_nix_rest}:${_p}"
        fi
      done
      if [[ -z "${_nix_rest}" ]]; then
        export PATH="${_nix_bindir}"
      else
        export PATH="${_nix_bindir}:${_nix_rest}"
      fi
      unset _nix_bindir _nix_rest _nix_path _p
    fi
    unset _nix_dirs _nix_store
    ;;
esac
unset _nix_raw _nix_resolved

# ---- Pinned Nix coreutils sha256sum (job-1638 RCA) ----
# login `bash -lc` invokes macOS /etc/profile path_helper, moving
# /sbin:/usr/bin ahead of /nix/store/*-coreutils-*/bin on PATH, so plain
# `command -v sha256sum` picks /sbin/sha256sum and
# `make prepare-boot-archive` fails closed ("not the pinned Nix coreutils").
# When sha256sum resolves outside /nix/store/*, prefer the Nix coreutils
# binary (PATH scan for *coreutils*, else store glob) and move its bin/ to
# the FRONT of PATH so validator and make subprocesses inherit it.
# Runs BEFORE the PYTHON fix so the Nix python bin/ still leads PATH.
# Seam: PIXEL_COREUTILS_STORE_GLOB (default store glob).
_sha_default="$(command -v sha256sum 2>/dev/null || true)"
case "${_sha_default}" in
  /nix/store/*) ;;
  *)
    _cu_nix=""
    IFS=':' read -ra _cu_dirs <<< "${PATH:-}" || true
    for _d in ${_cu_dirs[@]+"${_cu_dirs[@]}"}; do
      [[ -n "${_d:-}" ]] || continue
      case "${_d}" in
        *coreutils*)
          if [[ -x "${_d}/sha256sum" ]]; then
            _cu_nix="${_d}/sha256sum"
            break
          fi
          ;;
      esac
    done
    unset _d
    if [[ -z "${_cu_nix}" ]]; then
      _cu_glob="${PIXEL_COREUTILS_STORE_GLOB:-/nix/store/*-coreutils-*/bin/sha256sum}"
      # shellcheck disable=SC2086
      for _cand in ${_cu_glob}; do
        if [[ -x "${_cand}" ]]; then
          _cu_nix="${_cand}"
          break
        fi
      done
      unset _cand _cu_glob
    fi
    if [[ -n "${_cu_nix}" ]]; then
      log "selected Nix sha256sum='${_cu_nix}' over default '${_sha_default:-<missing>}' (job-1638 PATH-order fix)"
      _cu_bindir="$(dirname "${_cu_nix}")"
      _cu_rest=""
      IFS=':' read -ra _cu_path <<< "${PATH:-}" || true
      for _p in ${_cu_path[@]+"${_cu_path[@]}"}; do
        [[ -n "${_p:-}" && "${_p}" != "${_cu_bindir}" ]] || continue
        if [[ -z "${_cu_rest}" ]]; then
          _cu_rest="${_p}"
        else
          _cu_rest="${_cu_rest}:${_p}"
        fi
      done
      if [[ -z "${_cu_rest}" ]]; then
        export PATH="${_cu_bindir}"
      else
        export PATH="${_cu_bindir}:${_cu_rest}"
      fi
      unset _cu_bindir _cu_rest _cu_path _p
    fi
    unset _cu_dirs _cu_nix
    ;;
esac
unset _sha_default

# ---- PYTHON that will run under nix develop (job-1631 RCA) ----
# macOS /etc/profile (path_helper) puts /usr/bin ahead of Nix store bins on
# PATH while PYTHONPATH points at /nix/store/*-python3.12-*/site-packages
# (Python 3.12 binary C-extensions like rpds.rpds). Plain
# `command -v python3` then picks Apple /usr/bin/python3 (3.9), which cannot
# import them: `prepare-demo: validator python cannot import jsonschema`.
# Prefer the Nix python3.12 binary whenever the default is not one, pin it
# via exported PYTHON, and pass PYTHON= explicitly to every stage make so
# `make prepare-demo-stage` (Makefile `PYTHON ?= python3`) cannot fall back
# to the Apple python. Seams: PIXEL_PYTHON (explicit override, wins over
# everything), PIXEL_PYTHON_STORE_GLOB (default store glob).
if [[ -n "${PIXEL_PYTHON:-}" ]]; then
  [[ -f "${PIXEL_PYTHON}" && -x "${PIXEL_PYTHON}" ]] || fail "PIXEL_PYTHON='${PIXEL_PYTHON}' is missing or not executable"
  PYTHON="${PIXEL_PYTHON}"
else
  _py_default="$(command -v python3 2>/dev/null || true)"
  [[ -n "${_py_default}" ]] || fail "no python3 on PATH"
  case "${_py_default}" in
    /nix/store/*) PYTHON="${_py_default}" ;;
    *)
      _py_nix=""
      IFS=':' read -ra _py_dirs <<< "${PATH:-}" || true
      for _d in ${_py_dirs[@]+"${_py_dirs[@]}"}; do
        [[ -n "${_d:-}" ]] || continue
        case "${_d}" in
          *python3*/bin | *python3*)
            if [[ -x "${_d}/python3" ]]; then
              _py_nix="${_d}/python3"
              break
            fi
            ;;
        esac
      done
      unset _d
      if [[ -z "${_py_nix}" ]]; then
        _py_glob="${PIXEL_PYTHON_STORE_GLOB:-/nix/store/*-python3-3.12*/bin/python3}"
        # shellcheck disable=SC2086
        for _cand in ${_py_glob}; do
          if [[ -x "${_cand}" ]]; then
            _py_nix="${_cand}"
            break
          fi
        done
        unset _cand _py_glob
      fi
      if [[ -n "${_py_nix}" ]]; then
        PYTHON="${_py_nix}"
        log "selected Nix PYTHON='${PYTHON}' over default '${_py_default}' (job-1631 PATH-order fix)"
      else
        PYTHON="${_py_default}"
      fi
      unset _py_nix _py_dirs
      ;;
  esac
  unset _py_default
fi
export PYTHON
# Move the selected python's bin/ to the FRONT of PATH (not merely
# present): in the job-1631 shape the Nix bin dir is already on PATH but
# behind /usr/bin, so an absent-only prepend would leave the Apple python
# first for every validator subprocess.
_py_bindir="$(dirname "${PYTHON}")"
_py_rest=""
IFS=':' read -ra _py_path <<< "${PATH:-}" || true
for _p in ${_py_path[@]+"${_py_path[@]}"}; do
  [[ -n "${_p:-}" && "${_p}" != "${_py_bindir}" ]] || continue
  if [[ -z "${_py_rest}" ]]; then
    _py_rest="${_p}"
  else
    _py_rest="${_py_rest}:${_p}"
  fi
done
if [[ -z "${_py_rest}" ]]; then
  export PATH="${_py_bindir}"
else
  export PATH="${_py_bindir}:${_py_rest}"
fi
unset _py_bindir _py_rest _py_path _p

# ---- Explicit TIMEOUT_BIN resolution (job-1664 RCA) ----
# Bare macOS PATH carries no GNU `timeout`, so a bare `exec timeout ...`
# died with rc=127 (`exec: timeout: not found`). Resolve one explicit outer
# timeout, in order: $TIMEOUT_BIN / $PIXEL_TIMEOUT_BIN override (must exist
# and be executable), `command -v timeout`, a PATH scan for *coreutils*
# bin/timeout, the $PIXEL_COREUTILS_STORE_GLOB candidate (default
# /nix/store/*-coreutils-*/bin/timeout; a sha256sum-shaped custom glob
# resolves its sibling timeout in the same bin/), then
# /opt/homebrew/bin/timeout. A discovered store/homebrew candidate has its
# bin/ moved to the FRONT of PATH so stage makes inherit it, and the handoff
# runs "${TIMEOUT_BIN}" "${TIMEOUT_S}". When no timeout exists anywhere the
# script keeps the job-1636 contract (HAVE_TIMEOUT=0 delegates inside
# `nix develop`, failing closed only when neither timeout nor nix exists).
# Seams: TIMEOUT_BIN, PIXEL_TIMEOUT_BIN (explicit override, wins),
# PIXEL_COREUTILS_STORE_GLOB.
if [[ -n "${TIMEOUT_BIN:-}" || -n "${PIXEL_TIMEOUT_BIN:-}" ]]; then
  _to_want="${TIMEOUT_BIN:-${PIXEL_TIMEOUT_BIN:-}}"
  [[ -f "${_to_want}" && -x "${_to_want}" ]] || fail "TIMEOUT_BIN='${_to_want}' is missing or not executable (explicit timeout override)"
  TIMEOUT_BIN="${_to_want}"
  unset _to_want
  _to_bindir="$(dirname "${TIMEOUT_BIN}")"
  case ":${PATH}:" in
    "${_to_bindir}:"* | *":${_to_bindir}:"* | *":${_to_bindir}") ;;
    *)
      log "selected explicit timeout='${TIMEOUT_BIN}' (job-1664 override)"
      export PATH="${_to_bindir}:${PATH}"
      ;;
  esac
  unset _to_bindir
else
  TIMEOUT_BIN="$(command -v timeout 2>/dev/null || true)"
  if [[ -z "${TIMEOUT_BIN}" ]]; then
    _to_found=""
    IFS=':' read -ra _to_dirs <<< "${PATH:-}" || true
    for _d in ${_to_dirs[@]+"${_to_dirs[@]}"}; do
      [[ -n "${_d:-}" ]] || continue
      case "${_d}" in
        *coreutils*)
          if [[ -x "${_d}/timeout" ]]; then
            _to_found="${_d}/timeout"
            break
          fi
          ;;
      esac
    done
    unset _d
    if [[ -z "${_to_found}" ]]; then
      _to_glob="${PIXEL_COREUTILS_STORE_GLOB:-/nix/store/*-coreutils-*/bin/timeout}"
      # shellcheck disable=SC2086
      for _cand in ${_to_glob}; do
        if [[ "${_cand}" == */sha256sum ]]; then
          _sib="$(dirname "${_cand}")/timeout"
          if [[ -x "${_sib}" ]]; then
            _to_found="${_sib}"
            break
          fi
          continue
        fi
        case "${_cand}" in *-dev*|*-doc*|*-man*) continue ;; esac
        if [[ "${_cand}" == */timeout && -x "${_cand}" ]]; then
          _to_found="${_cand}"
          break
        fi
      done
      unset _cand _to_glob _sib
    fi
    if [[ -z "${_to_found}" && -x /opt/homebrew/bin/timeout ]]; then
      _to_found="/opt/homebrew/bin/timeout"
    fi
    if [[ -n "${_to_found}" ]]; then
      TIMEOUT_BIN="${_to_found}"
      log "selected timeout='${TIMEOUT_BIN}' (job-1664 PATH-order fix)"
      _to_bindir="$(dirname "${TIMEOUT_BIN}")"
      _to_rest=""
      IFS=':' read -ra _to_path <<< "${PATH:-}" || true
      for _p in ${_to_path[@]+"${_to_path[@]}"}; do
        [[ -n "${_p:-}" && "${_p}" != "${_to_bindir}" ]] || continue
        if [[ -z "${_to_rest}" ]]; then
          _to_rest="${_p}"
        else
          _to_rest="${_to_rest}:${_p}"
        fi
      done
      if [[ -z "${_to_rest}" ]]; then
        export PATH="${_to_bindir}"
      else
        export PATH="${_to_bindir}:${_to_rest}"
      fi
      unset _to_bindir _to_rest _to_path _p
    else
      TIMEOUT_BIN=""
    fi
    unset _to_dirs _to_found
  fi
fi
if [[ -n "${TIMEOUT_BIN}" ]]; then
  export TIMEOUT_BIN
else
  unset TIMEOUT_BIN || true
fi

# ---- Pinned Nix gnumake MAKE (job-1667 RCA) ----
# `pixel.sh` `entry_resolve_make` fails closed ("no make: $MAKE unset and no
# non-SIP gmake/make on PATH ...") when MAKE is unset and `command -v make`
# resolves to SIP-gated Apple /usr/bin/make: the bare-SSH handoff re-enters
# `nix develop --offline` through a login shell where macOS path_helper moves
# /usr/bin ahead of the devShell store bins. Resolve one explicit non-SIP
# make here and export it BEFORE stage_receipt and the `nix develop`
# handoff (the graal-jar `bash -c` wrapper re-exports it inside the shell),
# so every downstream `entry_resolve_make` takes the explicit path.
# Explicit $MAKE wins when it exists, is executable, and is not SIP-gated
# (else fail closed); otherwise the first non-SIP gmake/make on PATH wins,
# else a PATH scan for Nix gnumake bins, else the store glob. A resolved
# candidate has its bin/ moved to the FRONT of PATH. Fail closed when
# nothing non-SIP exists (same contract as entry_resolve_make).
# Seam: PIXEL_GNUMAKE_STORE_GLOB (default store glob).
if [[ -n "${MAKE:-}" ]]; then
  [[ -f "${MAKE}" && -x "${MAKE}" ]] || fail "MAKE='${MAKE}' is missing or not executable (explicit make override; point MAKE at a Nix gmake or unset it)"
  case "${MAKE}" in
    /usr/bin/* | /bin/* | /sbin/*) fail "MAKE='${MAKE}' is SIP-gated (point MAKE at a Nix gmake or unset it)" ;;
  esac
  export MAKE
  _make_bindir="$(dirname "${MAKE}")"
  case ":${PATH}:" in
    "${_make_bindir}:"* | *":${_make_bindir}:"* | *":${_make_bindir}") ;;
    *)
      log "selected explicit make='${MAKE}' (job-1667 override)"
      export PATH="${_make_bindir}:${PATH}"
      ;;
  esac
  unset _make_bindir
else
  _make_found=""
  for _mcand_name in gmake make; do
    _mcand_path="$(command -v "${_mcand_name}" 2>/dev/null || true)"
    if [[ -n "${_mcand_path}" && -x "${_mcand_path}" ]]; then
      case "${_mcand_path}" in
        /usr/bin/* | /bin/* | /sbin/*) ;;
        *) _make_found="${_mcand_path}"; break ;;
      esac
    fi
  done
  unset _mcand_name _mcand_path
  if [[ -z "${_make_found}" ]]; then
    IFS=':' read -ra _make_dirs <<< "${PATH:-}" || true
    for _d in ${_make_dirs[@]+"${_make_dirs[@]}"}; do
      [[ -n "${_d:-}" ]] || continue
      case "${_d}" in
        *gnumake*)
          for _b in gmake make; do
            if [[ -x "${_d}/${_b}" ]]; then
              case "${_d}/${_b}" in
                /usr/bin/* | /bin/* | /sbin/*) ;;
                *) _make_found="${_d}/${_b}"; break 2 ;;
              esac
            fi
          done
          ;;
      esac
    done
    unset _d _b _make_dirs
  fi
  if [[ -z "${_make_found}" ]]; then
    _make_glob="${PIXEL_GNUMAKE_STORE_GLOB:-/nix/store/*-gnumake-*/bin/make}"
    # shellcheck disable=SC2086
    for _cand in ${_make_glob}; do
      # Prefer a sibling gmake when the glob names make and both exist.
      if [[ "${_cand}" == */make ]]; then
        _sib="$(dirname "${_cand}")/gmake"
        if [[ -x "${_sib}" ]]; then
          case "${_sib}" in
            /usr/bin/* | /bin/* | /sbin/*) ;;
            *) _make_found="${_sib}"; break ;;
          esac
        fi
        unset _sib
      fi
      case "${_cand}" in *-dev* | *-doc* | *-man*) continue ;; esac
      if [[ -x "${_cand}" ]]; then
        case "${_cand}" in
          /usr/bin/* | /bin/* | /sbin/*) ;;
          *) _make_found="${_cand}"; break ;;
        esac
      fi
    done
    unset _cand _make_glob
  fi
  [[ -n "${_make_found}" ]] || fail "no make: \$MAKE unset and no non-SIP gmake/make on PATH or the Nix dirs (export MAKE=<nix gmake>)"
  MAKE="${_make_found}"
  export MAKE
  log "selected Nix make='${MAKE}' (job-1667 PATH-order fix)"
  _make_bindir="$(dirname "${MAKE}")"
  _make_rest=""
  IFS=':' read -ra _make_path <<< "${PATH:-}" || true
  for _p in ${_make_path[@]+"${_make_path[@]}"}; do
    [[ -n "${_p:-}" && "${_p}" != "${_make_bindir}" ]] || continue
    if [[ -z "${_make_rest}" ]]; then
      _make_rest="${_p}"
    else
      _make_rest="${_make_rest}:${_p}"
    fi
  done
  if [[ -z "${_make_rest}" ]]; then
    export PATH="${_make_bindir}"
  else
    export PATH="${_make_bindir}:${_make_rest}"
  fi
  unset _make_bindir _make_rest _make_path _p _make_found
fi
# Stage makes go through MAKE_BIN (default `make`); point the default at the
# resolved Nix make so `nix develop --offline --command` invokes it directly.
if [[ "${MAKE_BIN}" == "make" && -n "${MAKE:-}" ]]; then
  MAKE_BIN="${MAKE}"
fi

# ---- Host-agnostic snapshot auto-detect (S1): never hardcode d3/d4/d5 ----
# When --snapshot-from is omitted, probe the per-host boot snapshots and take
# the first carrying BOTH validation-receipt.json AND bootlib.index.json.
# Candidates lacking the receipt are skipped, never selected; when none
# qualifies, SNAPSHOT_FROM stays empty and `make prepare-demo-stage` falls
# back to DEMO_BOOTLIB_SEED_LIST. Seam: PIXEL_SNAPSHOT_CANDIDATES.
if [[ -z "${SNAPSHOT_FROM}" ]]; then
  SNAPSHOT_CANDIDATES="${PIXEL_SNAPSHOT_CANDIDATES:-/private/tmp/d3-boot-snap:/private/tmp/d4-boot-snap:/private/tmp/d5-boot-snap}"
  IFS=':' read -ra SNAPSHOT_DIRS <<< "${SNAPSHOT_CANDIDATES}"
  for snap in "${SNAPSHOT_DIRS[@]}"; do
    [[ -n "${snap}" ]] || continue
    [[ -e "${snap}" ]] || continue
    if [[ -f "${snap}/validation-receipt.json" && -f "${snap}/bootlib.index.json" ]]; then
      SNAPSHOT_FROM="${snap}"
      log "auto-detected --snapshot-from '${SNAPSHOT_FROM}'"
      break
    else
      log "snapshot auto-probe skipping '${snap}' (needs validation-receipt.json + bootlib.index.json)"
    fi
  done
fi

# ---- Host-agnostic .build/frontend auto-link (S1 + INV-COMP-008) ----
# When SNAPSHOT_FROM carries bootlib.index.json with profile.frontend_sha256,
# select the exact /nix/store/*-ghc-jvm-frontend-0.1 whose bin/ghc-jvm-frontend
# matches that SHA-256 (even if a stale .build/frontend symlink already exists).
# Otherwise keep an existing frontend or link the newest store candidate.
# Seam: PIXEL_FRONTEND_STORE_GLOB.
_sha256_file() {
  local f="$1"
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$f" | awk '{print $1}'
  elif command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$f" | awk '{print $1}'
  fi
}

# ---- INV-COMP-008: deterministic source boot epoch ----
# SHA-256 over the sorted "<file-sha256>  <repo-relative-path>" lines of
# every epoch source: jvm/rts/src, jvm/compiler/src, jvm/validator/src
# (*.java) and every live unified-compiler tree (*.hs / *.cabal):
# native-hs/mstg (Goal 0037 unified ghc + emitters), jstg, codegen,
# clr, llvm, wasmgc, declscc (the hs-source-dirs of the locked
# `exe:ghc` in native-hs/ghcd and mstg-omni), plus driver and ghcd.
# Missing trees (sparse checkouts) contribute nothing, so
# the epoch stays deterministic per checked-out source set. The epoch
# is compared against ${PREFIX}/boot-archive/.boot-epoch.sha256 (and
# the snapshot receipt epoch); stale cached boot-archive JARs are
# refused (removed) so `prepare-boot-archive` rebuilds and re-stamps.
compute_boot_epoch() {
  local _root _d _files="" _line _sha _lines=""
  _root="$(git rev-parse --show-toplevel 2>/dev/null || pwd)"
  for _d in jvm/rts/src jvm/compiler/src jvm/validator/src; do
    [[ -d "${_root}/${_d}" ]] || continue
    _files+="$(cd "${_root}" && find "${_d}" -type f -name '*.java' -print | LC_ALL=C sort)"$'\n'
  done
  for _d in native-hs/driver native-hs/codegen native-hs/ghcd native-hs/mstg native-hs/jstg native-hs/clr native-hs/llvm native-hs/wasmgc native-hs/declscc; do
    [[ -d "${_root}/${_d}" ]] || continue
    _files+="$(cd "${_root}" && find "${_d}" -type f \( -name '*.hs' -o -name '*.cabal' \) -print | LC_ALL=C sort)"$'\n'
  done
  while IFS= read -r _line; do
    [[ -n "${_line}" ]] || continue
    _sha="$(_sha256_file "${_root}/${_line}" || true)"
    _lines+="${_sha}  ${_line}"$'\n'
  done <<< "${_files}"
  if command -v shasum >/dev/null 2>&1; then
    printf '%s' "${_lines}" | shasum -a 256 | awk '{print $1}'
  elif command -v sha256sum >/dev/null 2>&1; then
    printf '%s' "${_lines}" | sha256sum | awk '{print $1}'
  else
    printf '%s' "${_lines}" | shasum -a 256 2>/dev/null | awk '{print $1}' || true
  fi
}

# Snapshot receipt epoch: .boot-epoch.sha256 stamp (snapshot root or
# its boot-archive/) wins, else the validation-receipt.json
# boot_epoch_sha256 field (top level or one nesting level). Empty
# when the snapshot carries no epoch (legacy snapshots).
snapshot_boot_epoch() {
  local _snap="${SNAPSHOT_FROM:-}" _f
  [[ -n "${_snap}" ]] || return 0
  for _f in "${_snap}/.boot-epoch.sha256" "${_snap}/boot-archive/.boot-epoch.sha256"; do
    if [[ -f "${_f}" ]]; then
      awk 'NR==1{print $1}' "${_f}"
      return 0
    fi
  done
  if [[ -f "${_snap}/validation-receipt.json" ]]; then
    "${PYTHON}" -c '
import json, sys
try:
    doc = json.load(open(sys.argv[1]))
except Exception:
    raise SystemExit(0)
keys = ("boot_epoch_sha256", "bootEpochSha256", "epoch_sha256", "boot_epoch")
def find(d):
    if isinstance(d, dict):
        for k in keys:
            v = d.get(k)
            if isinstance(v, str) and v.strip():
                return v.strip()
        for v in d.values():
            r = find(v)
            if r:
                return r
    return ""
print(find(doc))
' "${_snap}/validation-receipt.json" 2>/dev/null || true
  fi
  return 0
}

ensure_frontend_link() {
  local want_sha=""
  if [[ -n "${SNAPSHOT_FROM}" && -f "${SNAPSHOT_FROM}/bootlib.index.json" ]]; then
    want_sha="$("${PYTHON}" -c 'import json,sys; d=json.load(open(sys.argv[1])); print((d.get("profile") or {}).get("frontend_sha256") or "")' "${SNAPSHOT_FROM}/bootlib.index.json" 2>/dev/null || true)"
  fi
  if [[ -f "${PREFIX}/frontend/bin/ghc-jvm-frontend" ]]; then
    if [[ -z "${want_sha}" ]]; then
      return 0
    fi
    local cur_sha
    cur_sha="$(_sha256_file "${PREFIX}/frontend/bin/ghc-jvm-frontend" || true)"
    if [[ "${cur_sha}" == "${want_sha}" ]]; then
      return 0
    fi
    log "existing ${PREFIX}/frontend sha=${cur_sha:-unknown} != snapshot ${want_sha}; searching store for exact match"
  fi
  local store_glob="${PIXEL_FRONTEND_STORE_GLOB:-/nix/store/*-ghc-jvm-frontend-0.1}"
  local newest="" matched="" cand cand_sha
  # shellcheck disable=SC2086
  for cand in ${store_glob}; do
    [[ -e "${cand}" ]] || continue
    newest="${cand}"
    if [[ -n "${want_sha}" && -f "${cand}/bin/ghc-jvm-frontend" ]]; then
      cand_sha="$(_sha256_file "${cand}/bin/ghc-jvm-frontend" || true)"
      if [[ "${cand_sha}" == "${want_sha}" ]]; then
        matched="${cand}"
        break
      fi
    fi
  done
  local chosen="${matched:-${newest}}"
  if [[ -n "${chosen}" ]]; then
    mkdir -p "${PREFIX}" || true
    ln -sfn "${chosen}" "${PREFIX}/frontend" 2>/dev/null || true
    log "auto-linked ${PREFIX}/frontend -> ${chosen}"
  fi
  return 0
}

# ---- Idempotent boot-archive + bound native receipt staging ----
# Read-only receipt prefixes fail cleanup with `Permission denied`, so grant
# owner-write before any re-staging (chmod -R u+w is a no-op when absent).
# Bare-SSH staging (job-1639 RCA) must re-enter `nix develop`: outside a Nix
# shell, both `--repo-sync-bundle` AND bare `PIXEL_AUTO_STORE_DISCOVER=1`
# runs lack JAVA_HOME and inherit Apple Make 3.81, so every stage make goes
# through `nix develop --offline --command` when either is set (and `nix`
# is available; otherwise fall back to a direct make with a warning).
run_stage_make() {
  if [[ -z "${IN_NIX_SHELL:-}" ]] && [[ -n "${REPO_SYNC_BUNDLE}" || "${PIXEL_AUTO_STORE_DISCOVER:-0}" == "1" ]]; then
    if command -v nix >/dev/null 2>&1; then
      env -u PYTHONPATH nix develop --offline --command "${MAKE_BIN}" "PYTHON=${PYTHON}" "$@"
    else
      log "warning: nix not on PATH; running stage make directly without nix develop"
      "${MAKE_BIN}" "PYTHON=${PYTHON}" "$@"
    fi
  else
    "${MAKE_BIN}" "PYTHON=${PYTHON}" "$@"
  fi
}

# TH-support staging note (w271-s1a): the snapshot carries only the 207
# boot docs, so referenced ghc-internal TH ref-docs (Syntax/Lib/Lift) are
# absent here. Staging them via refresh_boot_archive.py --stage-th-support
# would rewrite boot-archive.jar/manifest after prepare-boot-archive
# minted the bound native receipt, breaking that binding; instead this
# bootstrap warn-not-fails and build_testsuite_closure_jar.py
# warns-and-proceeds by default (it refuses only under
# --require-th-support / $GHC_JVM_REQUIRE_TH_SUPPORT=1, e.g. a dedicated
# --stage-th-support validation run). Already-staged TH docs are silent.
stage_th_support() {
  local _idx="${PREFIX}/boot-archive/bootlib.index.json"
  if [[ -f "${_idx}" ]] && ! grep -q "GHC.Internal.TH.Syntax" "${_idx}" 2>/dev/null; then
    log "warning: ghc-internal TH support docs not staged (207-doc boot snapshot); closure-jar builds warn-and-proceed without TH ref-docs (stage manually via refresh_boot_archive.py --stage-th-support)"
  fi
}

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
  run_stage_make rts-build-fast validator-build-fast compiler-build-fast "BUILD_ROOT=${PREFIX}"
  if [[ -n "${SNAPSHOT_FROM}" ]]; then
    [[ -f "${SNAPSHOT_FROM}/bootlib.index.json" ]] \
      || fail "--snapshot-from '${SNAPSHOT_FROM}' lacks bootlib.index.json"
    run_stage_make prepare-demo-stage "DEMO_SNAPSHOT_FROM=${SNAPSHOT_FROM}" "BUILD_ROOT=${PREFIX}"
  else
    run_stage_make prepare-demo-stage "BUILD_ROOT=${PREFIX}"
  fi
  run_stage_make prepare-boot-archive "BUILD_ROOT=${PREFIX}"
  stage_th_support
  run_stage_make install-demo "BUILD_ROOT=${PREFIX}" "PREFIX=${INSTALL_PREFIX}"
  run_stage_make install-native-envelope "BUILD_ROOT=${PREFIX}" "PREFIX=${INSTALL_PREFIX}"
  run_stage_make native-jar-build supervisor-build install-native-cli "BUILD_ROOT=${PREFIX}" "PREFIX=${INSTALL_PREFIX}" "NATIVE_CMD_NAME=jvm-unknown-java25-ghc"
  run_stage_make install-native-command-mint-receipt "BUILD_ROOT=${PREFIX}" "PREFIX=${INSTALL_PREFIX}"
}

# ---- GraalVM 25 JDK selection for graal-jar (job-1620 RCA) ----
# `pixel.sh` resolves its JDK via `entry_resolve_jdk graal`, which fails
# closed with "is not a GraalVM JDK" when $JAVA_HOME points at a non-Graal
# JDK. The default devShell exports a Temurin JAVA_HOME, and
# `remote_queue.py` enters that shell before this script runs
# (`nix develop --offline . -c bash -lc`, so $IN_NIX_SHELL is set) -- that
# is exactly how job-1620 died: the graal-jar handoff inherited Temurin
# JAVA_HOME. Bare-SSH mode is no better: plain
# `nix develop --offline --command` re-enters the default (Temurin) shell
# and would clobber any outer fix. So for graal-jar resolve the pinned
# *graalvm*25* store JDK here, export it (+ PATH) for the direct
# (IN_NIX_SHELL) handoff, and re-export it *inside* the nix shell for the
# bare handoff. Fail closed when no GraalVM 25 JDK exists, except dry-run
# which stays hermetic (warn only). Temurin/native variants untouched.
# Seam: PIXEL_GRAAL_JDK_STORE_GLOB.
GRAAL_JDK_FOUND=""
if [[ "${VARIANT}" == "graal-jar" ]]; then
  _graal_ok=0
  if [[ -n "${JAVA_HOME:-}" && -x "${JAVA_HOME}/bin/java" ]]; then
    case "${JAVA_HOME}" in
      *[Gg]raal*)
        _graal_ok=1
        GRAAL_JDK_FOUND="${JAVA_HOME}"
        ;;
    esac
  fi
  if [[ "${_graal_ok}" != "1" ]]; then
    _graal_glob="${PIXEL_GRAAL_JDK_STORE_GLOB:-/nix/store/*graalvm*25*}"
    # shellcheck disable=SC2086
    for _graal_cand in ${_graal_glob}; do
      [[ -e "${_graal_cand}" ]] || continue
      if [[ -x "${_graal_cand}/bin/java" ]]; then
        GRAAL_JDK_FOUND="${_graal_cand}"
        break
      fi
    done
    unset _graal_cand _graal_glob
  fi
  if [[ -n "${GRAAL_JDK_FOUND}" ]]; then
    export JAVA_HOME="${GRAAL_JDK_FOUND}"
    case ":${PATH}:" in
      *:"${GRAAL_JDK_FOUND}/bin":*) ;;
      *) export PATH="${GRAAL_JDK_FOUND}/bin:${PATH}" ;;
    esac
    log "selected GraalVM 25 JDK '${GRAAL_JDK_FOUND}' for graal-jar (overriding Temurin devShell)"
  elif [[ "${DRY_RUN}" != "1" ]]; then
    fail "no GraalVM 25 JDK: set JAVA_HOME to /nix/store/*graalvm*25* (need bin/java); refusing Temurin JAVA_HOME='${JAVA_HOME:-<unset>}' for --variant graal-jar"
  else
    log "warning: no GraalVM 25 JDK in store (dry-run continues hermetically)"
  fi
  unset _graal_ok
fi

# ---- Sub-JVM heap default via JAVA_TOOL_OPTIONS (w256-01/w257-06) ----
# Heap-bounds the ResidentSourceWorker pool JVM on every shard, mirroring
# `scripts/pixel_3mac_orchestrator.py` (`WORKER_XMX=-Xmx4g`). Default when
# unset/blank; an explicit caller value always wins (never overwritten).
if [[ -z "${JAVA_TOOL_OPTIONS:-}" ]]; then
  export JAVA_TOOL_OPTIONS="-Xmx4g"
else
  export JAVA_TOOL_OPTIONS="${JAVA_TOOL_OPTIONS}"
fi

# ---- Arm the Unix-socket ResidentSourceWorker warm fallback (w263b-01) ----
# Sharded jar sweeps carry GHC_JVM_RESIDENT_WORKER=1 so the runner spawns
# one persistent ResidentSourceWorker JVM (-Xmx4g via JAVA_TOOL_OPTIONS
# above) behind its Unix-socket relay and pins the socket path into the
# run env: when ghcd misses its readiness bound under load, compiles fall
# back to the warm pool instead of 4.5h cold unsharded runs (job-1706/1707).
# A caller-preset value (truthy spawn shorthand or an operator-pinned
# socket path) always wins untouched; non-jar/non-sharded runs unchanged.
if [[ -n "${SHARD}" && "${VARIANT}" == *-jar && -z "${GHC_JVM_RESIDENT_WORKER:-}" ]]; then
  export GHC_JVM_RESIDENT_WORKER="1"
  log "armed resident worker warm fallback for shard ${SHARD} (GHC_JVM_RESIDENT_WORKER=1, JAVA_TOOL_OPTIONS=${JAVA_TOOL_OPTIONS})"
fi

# ---- PATH dedupe before handoff (job-1726 Graal -O2 RCA) ----
# The PATH-order blocks above prepend/append toolchain bins; a re-exec or a
# login-shell path_helper pass can leave the same bin twice, and macOS
# firmlink spellings (/tmp vs /private/tmp, /var vs /private/var) hide the
# duplicate from a literal compare. Stage-input policy then refuses the
# Graal -O2 run. Drop later duplicates (canonical-spelling key, first
# spelling wins) and empty entries so the handoff PATH is clean.
dedupe_path_env() {
  local _out="" _seen="" _entry _key
  local -a _entries=()
  IFS=':' read -ra _entries <<< "${PATH:-}" || true
  for _entry in ${_entries[@]+"${_entries[@]}"}; do
    [[ -n "${_entry}" ]] || continue
    case "${_entry}" in
      /tmp | /tmp/*) _key="/private/tmp${_entry#/tmp}" ;;
      /var | /var/*) _key="/private/var${_entry#/var}" ;;
      *) _key="${_entry}" ;;
    esac
    case ":${_seen}:" in
      *":${_key}:"*) continue ;;
    esac
    _seen="${_seen:+${_seen}:}${_key}"
    _out="${_out:+${_out}:}${_entry}"
  done
  if [[ -n "${_out}" && "${_out}" != "${PATH:-}" ]]; then
    log "deduped PATH before pixel handoff (job-1726 duplicate-entry fix)"
    export PATH="${_out}"
  fi
  unset _out _seen _entry _key _entries
}
dedupe_path_env

# ---- Resolve the pixel.sh handoff (ghcd daemon mode travels via env) ----
GITREV="$(git rev-parse HEAD 2>/dev/null || true)"
[[ -n "${GITREV}" ]] || fail "cannot read git HEAD for the pixel.sh @<gitrev> freshness guard"
PIXEL_ARGS=("${PIXEL_SH}" "${VARIANT}@${GITREV}" "${WAY}" --out-dir "${OUT_DIR}")
PIXEL_CMD="env -u PYTHONPATH nix develop --offline --command ${PIXEL_SH} ${VARIANT}@${GITREV} ${WAY} --out-dir ${OUT_DIR}"
if [[ -n "${SHARD}" ]]; then
  PIXEL_ARGS+=(-- --shard "${SHARD}")
  PIXEL_CMD="${PIXEL_CMD} -- --shard ${SHARD}"
fi
if [[ "${VARIANT}" == "graal-jar" && -n "${GRAAL_JDK_FOUND:-}" && -z "${IN_NIX_SHELL:-}" ]]; then
  PIXEL_CMD="env -u PYTHONPATH nix develop --offline --command bash -c 'export JAVA_HOME=\"${GRAAL_JDK_FOUND}\"; export MAKE=\"${MAKE}\"; case \":\$PATH:\" in *\":${GRAAL_JDK_FOUND}/bin:\"*) ;; *) export PATH=\"${GRAAL_JDK_FOUND}/bin:\$PATH\" ;; esac; exec \"\$@\"' -- ${PIXEL_SH} ${VARIANT}@${GITREV} ${WAY} --out-dir ${OUT_DIR}"
  if [[ -n "${SHARD}" ]]; then
    PIXEL_CMD="${PIXEL_CMD} -- --shard ${SHARD}"
  fi
fi

# ---- INV-COMP-008: boot-epoch state vs cached archive + snapshot ----
BOOT_EPOCH="$(compute_boot_epoch || true)"
BOOT_EPOCH_FILE="${PREFIX}/boot-archive/.boot-epoch.sha256"
BOOT_ARCHIVE_JAR="${PREFIX}/boot-archive/boot-archive.jar"
BOOT_EPOCH_CACHED=""
if [[ -f "${BOOT_EPOCH_FILE}" ]]; then
  BOOT_EPOCH_CACHED="$(awk 'NR==1{print $1}' "${BOOT_EPOCH_FILE}" 2>/dev/null || true)"
fi
if [[ -f "${BOOT_ARCHIVE_JAR}" ]]; then
  if [[ -n "${BOOT_EPOCH}" && "${BOOT_EPOCH_CACHED}" == "${BOOT_EPOCH}" ]]; then
    BOOT_EPOCH_STATE="fresh"
  else
    BOOT_EPOCH_STATE="stale"
  fi
else
  BOOT_EPOCH_STATE="absent"
fi
SNAPSHOT_BOOT_EPOCH_VALUE="$(snapshot_boot_epoch || true)"
if [[ -z "${SNAPSHOT_BOOT_EPOCH_VALUE}" ]]; then
  SNAPSHOT_BOOT_EPOCH_STATE="unknown"
elif [[ -n "${BOOT_EPOCH}" && "${SNAPSHOT_BOOT_EPOCH_VALUE}" == "${BOOT_EPOCH}" ]]; then
  SNAPSHOT_BOOT_EPOCH_STATE="fresh"
else
  SNAPSHOT_BOOT_EPOCH_STATE="stale"
fi
if [[ -n "${BOOT_EPOCH}" ]]; then
  export GHC_JVM_BOOT_EPOCH_SHA="${BOOT_EPOCH}"
fi

if [[ "${DRY_RUN}" == "1" ]]; then
  cat <<EOF
PYTHON=${PYTHON}
GHC_PKG=${GHC_PKG}
GHC_SRC=${GHC_SRC_DIR}
SNAPSHOT_FROM=${SNAPSHOT_FROM:-<seed>}
REPO_SYNC_BUNDLE=${REPO_SYNC_BUNDLE:-<none>}
DAEMON_MODE=${DAEMON_MODE}
TIMEOUT_S=${TIMEOUT_S}
TIMEOUT_BIN=${TIMEOUT_BIN:-<none>}
MAKE=${MAKE:-<none>}
SHARD=${SHARD:-<none>}
BOOT_EPOCH=${BOOT_EPOCH:-<none>}
BOOT_EPOCH_STATE=${BOOT_EPOCH_STATE}
BOOT_EPOCH_CACHED=${BOOT_EPOCH_CACHED:-<none>}
SNAPSHOT_BOOT_EPOCH=${SNAPSHOT_BOOT_EPOCH_VALUE:-<none>}
SNAPSHOT_BOOT_EPOCH_STATE=${SNAPSHOT_BOOT_EPOCH_STATE}
JAVA_TOOL_OPTIONS=${JAVA_TOOL_OPTIONS}
RESIDENT_WORKER=${GHC_JVM_RESIDENT_WORKER:-<unset>}
CMD: ${TIMEOUT_BIN:-timeout} ${TIMEOUT_S} ${PIXEL_CMD}
EOF
  exit 0
fi
export JAVA_TOOL_OPTIONS

log "staging boot-archive + bound native receipt under ${PREFIX}"
# ---- INV-COMP-008: refuse stale cached boot-archive JARs ----
# On epoch mismatch (or a JAR with no epoch stamp) the cached archive
# is never reused: remove it + its manifest/stamp so the
# `prepare-boot-archive` stage below cleanly rebuilds, then stamp the
# freshly computed epoch. A snapshot whose receipt epoch mismatches
# the current sources is likewise refused (cleared; seed fallback).
if [[ "${BOOT_EPOCH_STATE}" == "stale" ]]; then
  log "refusing stale cached boot-archive JARs under ${PREFIX}/boot-archive (epoch ${BOOT_EPOCH_CACHED:-<missing>} != current ${BOOT_EPOCH:-<unknown>}); prepare-boot-archive will rebuild + stamp .boot-epoch.sha256"
  chmod -R u+w "${PREFIX}/boot-archive" 2>/dev/null || true
  rm -f "${BOOT_ARCHIVE_JAR}" "${BOOT_ARCHIVE_JAR}.sha256" \
    "${PREFIX}/boot-archive/boot-archive-manifest.json" \
    "${BOOT_EPOCH_FILE}" 2>/dev/null || true
fi
if [[ "${SNAPSHOT_BOOT_EPOCH_STATE}" == "stale" ]]; then
  log "refusing stale --snapshot-from '${SNAPSHOT_FROM}' (snapshot epoch ${SNAPSHOT_BOOT_EPOCH_VALUE} != current ${BOOT_EPOCH:-<unknown>}); falling back to seed rebuild"
  SNAPSHOT_FROM=""
fi
ensure_frontend_link
stage_receipt
# Stamp the epoch the freshly rebuilt boot-archive was produced from
# (INV-COMP-008.3): subsequent runs reuse the cache only on match.
if [[ -n "${BOOT_EPOCH}" ]]; then
  mkdir -p "${PREFIX}/boot-archive" || fail "cannot create '${PREFIX}/boot-archive' for epoch stamp"
  printf '%s\n' "${BOOT_EPOCH}" > "${BOOT_EPOCH_FILE}" \
    || fail "cannot stamp boot epoch '${BOOT_EPOCH_FILE}'"
  log "stamped boot epoch ${BOOT_EPOCH} -> ${BOOT_EPOCH_FILE}"
fi

# ---- INV-COMP-008 ghcd/.pkg-cas epoch (Speed S4) ----
# Fingerprint the freshly staged compiler/RTS jars; a ghcd serving a previous
# epoch must never survive a compiler/RTS edit, and .pkg-cas entries keyed to
# the old epoch must never be reused. The epoch travels as GHC_JVM_EPOCH_SHA;
# only a mismatching previous .ghcd-epoch stops the stale daemon (once),
# then the new epoch is recorded.
if [[ "${DAEMON_MODE}" == "on" && "${DRY_RUN}" != "1" ]]; then
  _epoch_hex=""
  for _jar in "${PREFIX}/jvm/ghc-jvm-compiler.jar" "${PREFIX}/jvm/ghc-jvm-rts.jar"; do
    if [[ -f "${_jar}" ]]; then
      if command -v shasum >/dev/null 2>&1; then
        _epoch_hex+="$(shasum -a 256 "${_jar}" | awk '{print $1}')"
      elif command -v sha256sum >/dev/null 2>&1; then
        _epoch_hex+="$(sha256sum "${_jar}" | awk '{print $1}')"
      fi
    fi
  done
  if [[ -n "${_epoch_hex}" ]]; then
    if command -v shasum >/dev/null 2>&1; then
      GHC_JVM_EPOCH_SHA="$(printf '%s' "${_epoch_hex}" | shasum -a 256 | cut -c1-16)"
    else
      GHC_JVM_EPOCH_SHA="$(printf '%s' "${_epoch_hex}" | sha256sum | cut -c1-16)"
    fi
    export GHC_JVM_EPOCH_SHA
    log "ghcd epoch ${GHC_JVM_EPOCH_SHA}"
    _epoch_file="${PREFIX}/.ghcd-epoch"
    _prev_epoch=""
    if [[ -f "${_epoch_file}" ]]; then
      _prev_epoch="$(cat "${_epoch_file}" 2>/dev/null || true)"
    fi
    if [[ -n "${_prev_epoch}" && "${_prev_epoch}" != "${GHC_JVM_EPOCH_SHA}" ]]; then
      log "stale ghcd epoch ${_prev_epoch} != ${GHC_JVM_EPOCH_SHA}; refusing any live stale daemon (bootstrap never signals)"
      stop_stale_daemons
    fi
    printf '%s' "${GHC_JVM_EPOCH_SHA}" > "${_epoch_file}" 2>/dev/null || true
  fi
  unset _epoch_hex _epoch_file _prev_epoch _jar
fi

export GHC_SRC="${GHC_SRC_DIR}"
export GHC_PKG
export TEST_HC="${TEST_HC:-${INSTALL_PREFIX}/bin/jvm-unknown-java25-ghc}"
export GHC_JVM_DEMO_CMD="${GHC_JVM_DEMO_CMD:-${TEST_HC}}"
if [[ "${VARIANT}" == *-jar && -z "${GHC_JVM_WORKER_CLASSPATH:-}" ]]; then
  _rw_base="$(cd "${INSTALL_PREFIX}/libexec/ghc-jvm" 2>/dev/null && pwd -P || true)"
  if [[ -n "${_rw_base}" ]]; then
    _rw_cp=""
    for _rw_jar in "${_rw_base}"/jvm/*.jar "${_rw_base}"/deps/*.jar; do
      if [[ -f "${_rw_jar}" ]]; then
        _rw_cp="${_rw_cp:+${_rw_cp}:}${_rw_jar}"
      fi
    done
    if [[ -n "${_rw_cp}" ]]; then
      export GHC_JVM_WORKER_CLASSPATH="${_rw_cp}"
      log "resolved GHC_JVM_WORKER_CLASSPATH under '${_rw_base}'"
    fi
    unset _rw_jar _rw_cp
  fi
  unset _rw_base
fi
if [[ "${DAEMON_MODE}" == "on" ]]; then
  export GHC_JVM_USE_DAEMON="${GHC_JVM_USE_DAEMON:-1}"
  export GHC_JVM_USE_GHCD="${GHC_JVM_USE_GHCD:-1}"
fi
# ---- Caller-owned chmod-600 seatbelt profiles for jar lanes (job-1632 RCA) ----
# pixel.sh jar lanes fail closed unless GHC_JVM_TEST_{COMPILER,RUNTIME}_PROFILE
# point to absolute, caller-owned, mode-600 .sb files outside the writable
# pixel-out work-root. Preserve caller-supplied paths untouched (so invalid
# overrides still fail closed in pixel.sh); otherwise provision them under
# ${INSTALL_PREFIX}/seatbelt/ (canonicalized via pwd -P).
if [[ "${VARIANT}" == *-jar ]]; then
  _sb_dir="${INSTALL_PREFIX}/seatbelt"
  mkdir -p "${_sb_dir}" || fail "cannot create seatbelt profile dir '${_sb_dir}'"
  _sb_dir_real="$(cd "${_sb_dir}" && pwd -P)"
  if [[ -z "${GHC_JVM_TEST_COMPILER_PROFILE:-}" ]]; then
    _sb_c="${_sb_dir_real}/compiler.sb"
    if [[ ! -f "${_sb_c}" ]]; then
      printf '(version 1)\n(allow default)\n' > "${_sb_c}"
    fi
    chmod 600 "${_sb_c}" || fail "cannot chmod 600 '${_sb_c}'"
    export GHC_JVM_TEST_COMPILER_PROFILE="${_sb_c}"
  fi
  if [[ -z "${GHC_JVM_TEST_RUNTIME_PROFILE:-}" ]]; then
    _sb_r="${_sb_dir_real}/runtime.sb"
    if [[ ! -f "${_sb_r}" ]]; then
      printf '(version 1)\n(allow default)\n' > "${_sb_r}"
    fi
    chmod 600 "${_sb_r}" || fail "cannot chmod 600 '${_sb_r}'"
    export GHC_JVM_TEST_RUNTIME_PROFILE="${_sb_r}"
  fi
  unset _sb_dir _sb_dir_real _sb_c _sb_r
fi
mkdir -p "${OUT_DIR}"
log "handing off: ${TIMEOUT_BIN:-timeout} ${TIMEOUT_S} ${PIXEL_CMD}"
if [[ -n "${IN_NIX_SHELL:-}" ]]; then
  exec "${TIMEOUT_BIN:-timeout}" "${TIMEOUT_S}" "${PIXEL_ARGS[@]}"
fi
unset PYTHONPATH || true
# job-1636/job-1664 RCA: bare macOS (/usr/bin:/bin, outside nix develop with
# $IN_NIX_SHELL unset) has NO `timeout` on PATH, so a bare `exec timeout ...`
# dies with `exec: timeout: not found` (job-1664 rc=127). The TIMEOUT_BIN
# block above already resolved and promoted a store/homebrew timeout; Nix
# coreutils inside `nix develop` always provides `timeout`, so delegate it
# inside only when no outer timeout exists anywhere. Fail closed only when
# neither an outer timeout nor nix exists (existing HAVE_TIMEOUT contract).
if [[ -z "${TIMEOUT_BIN:-}" ]] && command -v timeout >/dev/null 2>&1; then
  TIMEOUT_BIN="$(command -v timeout)"
fi
if [[ -n "${TIMEOUT_BIN:-}" ]]; then
  HAVE_TIMEOUT=1
else
  HAVE_TIMEOUT=0
fi
if [[ "${HAVE_TIMEOUT}" != "1" ]]; then
  command -v nix >/dev/null 2>&1 \
    || fail "need 'timeout' or 'nix' on PATH for the pixel handoff (bare macOS ships no timeout; enter nix develop or install coreutils/nix)"
fi
if [[ "${VARIANT}" == "graal-jar" && -n "${GRAAL_JDK_FOUND:-}" ]]; then
  # Re-export the pinned Graal JDK *inside* the default (Temurin) devShell,
  # which would otherwise clobber JAVA_HOME on entry (job-1620 bare-SSH
  # shape). `env`-style prefixing cannot work here: baking the outer PATH
  # would drop the shell's own bins, so prepend at runtime inside instead.
  # Guarded prepend (job-1726): a devShell already carrying the Graal bin
  # must not gain a duplicate entry from this re-export.
  if [[ "${HAVE_TIMEOUT}" == "1" ]]; then
    exec "${TIMEOUT_BIN}" "${TIMEOUT_S}" nix develop --offline --command bash -c \
      'export JAVA_HOME="$1"; export MAKE="$2"; case ":$PATH:" in *":$1/bin:"*) ;; *) export PATH="$1/bin:$PATH" ;; esac; shift 2; exec "$@"' \
      _ "${GRAAL_JDK_FOUND}" "${MAKE}" "${PIXEL_ARGS[@]}"
  else
    exec nix develop --offline --command timeout "${TIMEOUT_S}" bash -c \
      'export JAVA_HOME="$1"; export MAKE="$2"; case ":$PATH:" in *":$1/bin:"*) ;; *) export PATH="$1/bin:$PATH" ;; esac; shift 2; exec "$@"' \
      _ "${GRAAL_JDK_FOUND}" "${MAKE}" "${PIXEL_ARGS[@]}"
  fi
fi
if [[ "${HAVE_TIMEOUT}" == "1" ]]; then
  exec "${TIMEOUT_BIN}" "${TIMEOUT_S}" nix develop --offline --command "${PIXEL_ARGS[@]}"
else
  exec nix develop --offline --command timeout "${TIMEOUT_S}" "${PIXEL_ARGS[@]}"
fi
