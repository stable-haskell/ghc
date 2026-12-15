#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
#
# Cold-generate the 207 production boot JSTG documents (plus the
# GHC.Internal.Prim.Panic sibling) from the pinned ghc-internal
# sources through exe:ghc --jstg-out only. Mirrors the generated-first
# ghc-internal recipe and batch argv in
# scripts/build_testsuite_closure.py (_ghc_internal_recipe, line
# 2781). The module inventory is the tracked
# scripts/production_boot_modules.txt; no existing boot-docs directory
# is read at build time. Output is published only after every expected
# document is emitted with a valid header; implicitly emitted
# dependency documents stay in the disposable staging area.
set -euo pipefail
export LC_ALL=C

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/_entrypoint_common.sh
source "${SCRIPT_DIR}/_entrypoint_common.sh"

# Canonical absolute forms (resolved from the caller's cwd) for every
# path the capture compiler still receives in absolute form. The
# compiler runs in a subshell rooted at the pinned GHC source tree
# (see the batch below), so caller-relative values must not leak
# there; only source-tree Haskell targets and the source-tree -i
# stay relative, recording libraries/ghc-internal/src/... spans.
abs_dir() {
  (cd -- "$1" && pwd -P)
}
abs_file() {
  local _dir _base
  _dir="$(dirname -- "$1")"
  _base="$(basename -- "$1")"
  printf '%s/%s' "$(cd -- "${_dir}" && pwd -P)" "${_base}"
}

usage() {
  cat >&2 <<'EOF'
usage: production_boot_docs.sh --out <NEWDIR>
  env: GHC_JVM_EXE_GHC (required), GHC_JVM_GHC_LIBDIR,
       GHC_PINNED_SRC, GHC_JVM_SANDBOX_PROFILE,
       PRODUCTION_BOOT_DOCS_TIMEOUT
  creates <NEWDIR>/docs/<module>.jstg.json (207 modules from
  scripts/production_boot_modules.txt) and
  <NEWDIR>/GHC.Internal.Prim.Panic.jstg.json; NEWDIR must not exist
EOF
  exit 2
}

OUT=""
while [[ $# -gt 0 ]]; do
  case "$1" in
    --out) [[ $# -ge 2 ]] || usage; OUT="$2"; shift 2 ;;
    --out=*) OUT="${1#--out=}"; shift ;;
    --help | -h) usage ;;
    *) printf 'error: unexpected argument %s\n' "$1" >&2; usage ;;
  esac
done
[[ -n "${OUT}" ]] || usage
while [[ "${OUT}" == */ && "${OUT}" != / ]]; do OUT="${OUT%/}"; done
[[ "${OUT}" != / && "${OUT}" != *$'\n'* ]] \
  || entry_fail "--out '${OUT}' is not a usable new directory path"
case "${OUT}" in
  *[![:space:]]*) ;;
  *) entry_fail "empty --out" ;;
esac

# --- Tracked inventory: exactly 207 sorted dotted names, no Panic. ---
MODULES_FILE="${SCRIPT_DIR}/production_boot_modules.txt"
[[ -f "${MODULES_FILE}" ]] \
  || entry_fail "module inventory '${MODULES_FILE}' is missing (tracked scripts/production_boot_modules.txt required)"
if grep -q $'\r' "${MODULES_FILE}"; then
  entry_fail "module inventory '${MODULES_FILE}' contains CR line endings (want LF)"
fi
MODULES=()
while IFS= read -r line || [[ -n "${line}" ]]; do
  [[ -n "${line}" ]] \
    || entry_fail "module inventory '${MODULES_FILE}' has a blank line"
  [[ "${line}" =~ ^[A-Za-z][A-Za-z0-9_]*(\.[A-Za-z0-9_]+)*$ ]] \
    || entry_fail "module inventory entry '${line}' is not a dotted module name"
  [[ "${line}" != "GHC.Internal.Prim.Panic" ]] \
    || entry_fail "module inventory must exclude GHC.Internal.Prim.Panic (it is published as the sibling doc)"
  MODULES+=("${line}")
done < "${MODULES_FILE}"
[[ "${#MODULES[@]}" -eq 207 ]] \
  || entry_fail "module inventory '${MODULES_FILE}': want exactly 207 modules, found ${#MODULES[@]}; refusing"
printf '%s\n' "${MODULES[@]}" | LC_ALL=C sort -c - \
  || entry_fail "module inventory '${MODULES_FILE}' is not sorted (LC_ALL=C); refusing"
dupes="$(printf '%s\n' "${MODULES[@]}" | LC_ALL=C sort | uniq -d)"
[[ -z "${dupes}" ]] \
  || entry_fail "module inventory '${MODULES_FILE}' has duplicate entries: ${dupes}; refusing"

# --- Producer and pinned oracle preflight (fail closed, no fallback). ---
EXE="${GHC_JVM_EXE_GHC:-}"
[[ -n "${EXE}" ]] || entry_fail "GHC_JVM_EXE_GHC is unset (export GHC_JVM_EXE_GHC=<exe:ghc binary>)"
[[ -f "${EXE}" && -x "${EXE}" ]] || entry_fail "GHC_JVM_EXE_GHC='${EXE}' is not executable"
EXE="$(abs_file "${EXE}")"
command -v timeout >/dev/null || entry_fail "timeout is required"

LIBDIR="${GHC_JVM_GHC_LIBDIR:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib}"
while [[ "${LIBDIR}" == */ && "${LIBDIR}" != / ]]; do LIBDIR="${LIBDIR%/}"; done
[[ -d "${LIBDIR}" ]] || entry_fail "GHC_JVM_GHC_LIBDIR='${LIBDIR}' is not a directory"
LIBDIR="$(abs_dir "${LIBDIR}")"
ORACLE_ROOT="$(dirname "${LIBDIR}")"
PINNED_SRC="${GHC_PINNED_SRC:-/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source}"
while [[ "${PINNED_SRC}" == */ && "${PINNED_SRC}" != / ]]; do PINNED_SRC="${PINNED_SRC%/}"; done
[[ -d "${PINNED_SRC}" ]] || entry_fail "GHC_PINNED_SRC='${PINNED_SRC}' is not a directory"
PINNED_SRC="$(abs_dir "${PINNED_SRC}")"
SRC_REL_DIR="libraries/ghc-internal/src"
SRC_DIR="${PINNED_SRC}/libraries/ghc-internal/src"
SRC_INCLUDE="${PINNED_SRC}/libraries/ghc-internal/include"
[[ -d "${SRC_DIR}" && -d "${SRC_INCLUDE}" ]] \
  || entry_fail "pinned ghc-internal sources missing under '${PINNED_SRC}/libraries/ghc-internal' (src/include required)"

# Recipe host triple: uname-derived, else the unique lib/<host> tree
# carrying rts-1.0.3/include.
case "$(uname -s)/$(uname -m)" in
  Darwin/arm64 | Darwin/aarch64) HOST="aarch64-apple-darwin" ;;
  Darwin/x86_64) HOST="x86_64-apple-darwin" ;;
  Linux/aarch64 | Linux/arm64) HOST="aarch64-unknown-linux-gnu" ;;
  Linux/x86_64) HOST="x86_64-unknown-linux-gnu" ;;
  *) HOST="" ;;
esac
RTS_INCLUDE=""
if [[ -n "${HOST}" && -d "${LIBDIR}/${HOST}/rts-1.0.3/include" ]]; then
  RTS_INCLUDE="${LIBDIR}/${HOST}/rts-1.0.3/include"
else
  shopt -s nullglob
  RTS_CANDIDATES=("${LIBDIR}"/*/rts-1.0.3/include)
  shopt -u nullglob
  [[ "${#RTS_CANDIDATES[@]}" -eq 1 ]] \
    || entry_fail "cannot locate exactly one lib/<host>/rts-1.0.3/include under '${LIBDIR}' (found ${#RTS_CANDIDATES[@]}); refusing"
  RTS_INCLUDE="${RTS_CANDIDATES[0]}"
  HOST="$(basename "$(dirname "$(dirname "${RTS_INCLUDE}")")")"
fi

# _ghc_internal_recipe() required dirs/files (no plain fallback).
GEN_BUILD="${ORACLE_ROOT}/stage2/build/host/${HOST}/ghc-internal-9.1400.0/build"
GEN_INCLUDE="${GEN_BUILD}/include"
CABAL_MACROS="${GEN_BUILD}/autogen/cabal_macros.h"
[[ -d "${GEN_BUILD}" && -f "${GEN_BUILD}/GHC/Internal/Prim.hs" \
   && -d "${GEN_INCLUDE}" && -f "${CABAL_MACROS}" ]] \
  || entry_fail "ghc-internal recipe incomplete under '${GEN_BUILD}' (generated build, GHC/Internal/Prim.hs, include/ and autogen/cabal_macros.h required); refusing"

# --- Generated-first source resolution for every module + Panic. ---
PANIC_MODULE="GHC.Internal.Prim.Panic"
TARGETS=()
for module in "${MODULES[@]}" "${PANIC_MODULE}"; do
  rel="${module//.//}.hs"
  if [[ -f "${GEN_BUILD}/${rel}" ]]; then
    TARGETS+=("${GEN_BUILD}/${rel}")
  elif [[ -f "${SRC_DIR}/${rel}" ]]; then
    # Relative to the pinned source root the compiler runs from, so
    # baked SrcSpan/HasCallStack paths read libraries/... exactly as
    # in a native bindist instead of an absolute Nix store prefix.
    TARGETS+=("${SRC_REL_DIR}/${rel}")
  else
    entry_fail "no source for ${module} (looked in '${GEN_BUILD}/${rel}' then '${SRC_DIR}/${rel}')"
  fi
done

# --- No overwrite; sandbox; dedicated HOME/TMPDIR/outputdir staging. ---
[[ ! -e "${OUT}" && ! -L "${OUT}" ]] \
  || entry_fail "output '${OUT}' already exists (stale output); refusing to overwrite"
OUT_DIR="$(dirname "${OUT}")"
[[ -d "${OUT_DIR}" ]] || entry_fail "output directory '${OUT_DIR}' does not exist"
OUT_DIR="$(abs_dir "${OUT_DIR}")"

SANDBOX=()
if [[ -n "${GHC_JVM_SANDBOX_PROFILE:-}" ]]; then
  entry_ensure_profile GHC_JVM_SANDBOX_PROFILE >/dev/null
  command -v sandbox-exec >/dev/null 2>&1 \
    || entry_fail "GHC_JVM_SANDBOX_PROFILE is set but sandbox-exec is unavailable; refusing unsandboxed run"
  SANDBOX=(sandbox-exec -f "${GHC_JVM_SANDBOX_PROFILE}")
fi

WORK=""
cleanup() { [[ -n "${WORK}" && -d "${WORK}" ]] && rm -rf "${WORK}" || true; }
trap cleanup EXIT
WORK="$(mktemp -d "${OUT_DIR}/.production-boot-docs.XXXXXX")"
STAGE="${WORK}/stage"
OBJ_DIR="${WORK}/obj"
HOME_DIR="${WORK}/home"
WORK_TMP="${WORK}/tmp"
CANDIDATE="${WORK}/publish"
LOG="${WORK}/build.log"
mkdir -p "${STAGE}" "${OBJ_DIR}" "${HOME_DIR}" "${WORK_TMP}" "${CANDIDATE}/docs"

TIMEOUT_SECS="${PRODUCTION_BOOT_DOCS_TIMEOUT:-1800}"
[[ "${TIMEOUT_SECS}" =~ ^[1-9][0-9]{0,3}$ && "${TIMEOUT_SECS}" -le 3600 ]] \
  || entry_fail "PRODUCTION_BOOT_DOCS_TIMEOUT must be in 1..3600 seconds"

# Note [Match optimized boot imports to the capture compiler]
# Generated headers come from the oracle tree. The release compiler
# reads a different package database and sees workers exported only by
# its optimized ghc-internal interfaces. Preserve the oracle profile
# when using that compiler. Never pair a release client with oracle
# interfaces, even if an explicit capture directory was supplied.
CAPTURE_LIBDIR="${GHC_JVM_CAPTURE_LIBDIR:-}"
capture_opt=-O1
if [[ -f "${LIBDIR}/package.conf.d/package.cache" ]]; then
  exe_ver="$(timeout 30 "${EXE}" --numeric-version)" || entry_fail "cannot determine capture compiler version"
  case "${exe_ver}" in
    9.14.1)
      if [[ -z "${CAPTURE_LIBDIR}" ]]; then
        [[ "$(timeout 30 ghc --numeric-version)" == "${exe_ver}" ]] \
          || entry_fail "need ghc ${exe_ver} on PATH or a matching GHC_JVM_CAPTURE_LIBDIR"
        CAPTURE_LIBDIR="$(timeout 30 ghc --print-libdir)" || entry_fail "cannot resolve compiler libdir"
      fi
      internal_version=9.1401.0
      capture_opt=-O2
      ;;
    9.14|9.14.0)
      CAPTURE_LIBDIR="${CAPTURE_LIBDIR:-${LIBDIR}}"
      internal_version=9.1400.0
      ;;
    *) entry_fail "unsupported capture compiler version '${exe_ver}'" ;;
  esac
  db="${CAPTURE_LIBDIR}/package.conf.d"
  [[ -f "${CAPTURE_LIBDIR}/settings" && -f "${db}/package.cache" ]] \
    || entry_fail "incomplete ghc-internal-${internal_version} database in '${CAPTURE_LIBDIR}'"
  shopt -s nullglob
  registrations=("${db}"/ghc-internal-*.conf)
  shopt -u nullglob
  [[ ${#registrations[@]} -eq 1 ]] \
    || entry_fail "expected one ghc-internal-${internal_version} registration in '${db}'"
  registration="${registrations[0]}"
  unit_id="$(basename "${registration}" .conf)"
  case "${unit_id}" in
    "ghc-internal-${internal_version}"|"ghc-internal-${internal_version}"-?*) ;;
    *) entry_fail "expected ghc-internal-${internal_version} in '${db}', found '${unit_id}'" ;;
  esac
  awk -v ver="${internal_version}" -v unit="${unit_id}" '
    $1 == "name:" { names++; if (NF != 2 || $2 != "ghc-internal") bad=1 }
    $1 == "version:" { versions++; if (NF != 2 || $2 != ver) bad=1 }
    $1 == "id:" { ids++; if (NF != 2 || $2 != unit) bad=1 }
    END { exit (bad || names != 1 || versions != 1 || ids != 1) }
  ' "${registration}" || entry_fail "inconsistent ghc-internal-${internal_version} registration '${registration}'"
fi
CAPTURE_LIBDIR="${CAPTURE_LIBDIR:-${LIBDIR}}"
[[ -d "${CAPTURE_LIBDIR}" ]] || entry_fail "capture libdir '${CAPTURE_LIBDIR}' does not exist"
CAPTURE_LIBDIR="$(abs_dir "${CAPTURE_LIBDIR}")"

printf 'production-boot-docs: compiling %s modules + Panic via %s\n' "${#MODULES[@]}" "${EXE}" >&2
# Batch argv mirrors _ghc_internal_recipe (build_testsuite_closure.py
# ghc-internal batch). Use one --ghc-libdir/--jstg-out invocation,
# generated-first -i dirs, BIGNUM_NATIVE, pinned -I headers and forced
# cabal_macros.h. Bounds: timeout wall clock and the RTS heap cap.
# Run from the pinned GHC source root so source-tree targets and
# the source-tree -i in this argv resolve relatively and bake
# libraries/ghc-internal/src/... spans. Every other path in this
# argv (compiler, sandbox profile, --jstg-out, --ghc-libdir,
# generated -i/-I/-optP, -outputdir, HOME/TMPDIR) is absolute and
# resolved from the caller's cwd before this subshell, so the
# generated trees and the publish staging stay identical.
if ! (cd -- "${PINNED_SRC}" && env HOME="${HOME_DIR}" TMPDIR="${WORK_TMP}" \
      timeout -k 10 "${TIMEOUT_SECS}" ${SANDBOX[@]+"${SANDBOX[@]}"} \
      "${EXE}" +RTS -M9600m -RTS \
      --ghc-libdir "${CAPTURE_LIBDIR}" \
      --jstg-out "${STAGE}" \
      "${capture_opt}" -no-link -this-unit-id ghc-internal \
      "-i${GEN_BUILD}" "-i${SRC_REL_DIR}" "-i${GEN_BUILD}/autogen" \
      -XHaskell2010 -XNoImplicitPrelude \
      -Wcompat -Wnoncanonical-monad-instances \
      -DBIGNUM_NATIVE \
      "-I${SRC_INCLUDE}" "-I${GEN_INCLUDE}" "-I${RTS_INCLUDE}" \
      -optP-include "-optP${CABAL_MACROS}" \
      -outputdir "${OBJ_DIR}" \
      "${TARGETS[@]}") >"${LOG}" 2>&1; then
  printf 'error: production boot docs generation failed; diagnostics:\n' >&2
  tail -n 20 "${LOG}" >&2 || true
  entry_fail "exe:ghc --jstg-out failed; no output published"
fi

# --- Validate headers (mirrors _unified_doc_header_error) before publish. ---
validate_doc() {
  local file="$1" module="$2"
  [[ -s "${file}" ]] \
    || entry_fail "emitted document '${file}' for ${module} is missing or empty; refusing"
  grep -Fq '"format":"jstg"' "${file}" \
    || entry_fail "emitted document '${file}' (${module}) has no jstg format header; refusing"
  grep -Eq '"version":"2\.[23]-draft"' "${file}" \
    || entry_fail "emitted document '${file}' (${module}) is not JSTG 2.2/2.3-draft; refusing"
  if ! grep -Fq "\"module\":{\"name\":\"${module}\"" "${file}" \
      && ! grep -Fq "\"name\":\"${module}\"" "${file}"; then
    entry_fail "emitted document '${file}' does not name module ${module}; refusing"
  fi
  grep -Fq '"bindings":[' "${file}" \
    || entry_fail "emitted document '${file}' (${module}) has no bindings list; refusing"
  grep -Eq '"interface":\{"hash":"[^"]+"' "${file}" \
    || entry_fail "emitted document '${file}' (${module}) has no interface.hash; refusing"
}
for module in "${MODULES[@]}"; do
  validate_doc "${STAGE}/${module}.jstg.json" "${module}"
  mv "${STAGE}/${module}.jstg.json" "${CANDIDATE}/docs/${module}.jstg.json"
done
validate_doc "${STAGE}/${PANIC_MODULE}.jstg.json" "${PANIC_MODULE}"
mv "${STAGE}/${PANIC_MODULE}.jstg.json" "${CANDIDATE}/${PANIC_MODULE}.jstg.json"
# Any extra documents in staging are implicitly emitted dependencies:
# they are never published and are removed with the disposable WORK.

[[ ! -e "${OUT}" && ! -L "${OUT}" ]] \
  || entry_fail "output '${OUT}' appeared during generation; refusing to overwrite"
mv "${CANDIDATE}" "${OUT}"
printf 'production-boot-docs: %s docs + Panic in %s\n' "${#MODULES[@]}" "${OUT}"
