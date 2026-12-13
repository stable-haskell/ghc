#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
#
# Build the production archive with exe:ghc. The caller owns the build
# lock and host sandbox. Validate the entire entry list before publishing.
set -euo pipefail
export LC_ALL=C

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/_entrypoint_common.sh
source "${SCRIPT_DIR}/_entrypoint_common.sh"

usage() {
  cat >&2 <<'EOF'
usage: production_boot_jar.sh --out <boot.jar>
  env: GHC_JVM_EXE_GHC (required), GHC_JVM_BOOT_DOCS_DIR,
       GHC_JVM_PANIC_DOC, GHC_JVM_SANDBOX_PROFILE,
       PRODUCTION_BOOT_TIMEOUT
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
case "${OUT}" in
  *[![:space:]]*) ;;
  *) entry_fail "empty --out" ;;
esac

EXE="${GHC_JVM_EXE_GHC:-}"
[[ -n "${EXE}" ]] || entry_fail "GHC_JVM_EXE_GHC is unset (export GHC_JVM_EXE_GHC=<exe:ghc binary>)"
[[ -f "${EXE}" && -x "${EXE}" ]] || entry_fail "GHC_JVM_EXE_GHC='${EXE}' is not executable"
command -v sha256sum >/dev/null 2>&1 || command -v shasum >/dev/null 2>&1 \
  || entry_fail "no sha256sum/shasum on PATH to stamp the output jar"

command -v timeout >/dev/null || entry_fail "timeout is required"
JAR="${JAVA_HOME:+${JAVA_HOME}/bin/}jar"
command -v "$JAR" >/dev/null || entry_fail "the JDK jar tool is required to verify the archive"
TOP="$(cd "${SCRIPT_DIR}/.." && pwd)"
DOCS_DIR="${GHC_JVM_BOOT_DOCS_DIR:-${TOP}/.build/demo-bootlib/docs}"
PANIC="${GHC_JVM_PANIC_DOC:-${TOP}/tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json}"
[[ -d "${DOCS_DIR}" ]] || entry_fail "boot docs dir '${DOCS_DIR}' is not a directory (set GHC_JVM_BOOT_DOCS_DIR)"
[[ -f "${PANIC}" ]] || entry_fail "Panic doc '${PANIC}' is missing (set GHC_JVM_PANIC_DOC or use the repo-canonical closure doc)"
[[ "${PANIC##*/}" == "GHC.Internal.Prim.Panic.jstg.json" ]] \
  || entry_fail "Panic doc name must be GHC.Internal.Prim.Panic.jstg.json, got '${PANIC##*/}'"
grep -Fq '"name":"GHC.Internal.Prim.Panic"' "${PANIC}" \
  || entry_fail "Panic doc '${PANIC}' does not name module GHC.Internal.Prim.Panic"
grep -q '"version":"2\.[23]-draft"' "${PANIC}" \
  || entry_fail "Panic doc '${PANIC}' is not JSTG 2.2/2.3-draft (exe:ghc accepted versions); refusing stale doc"

# --- Pinned inventory: exactly 207 sorted dotted names, no Panic. ---
MODULES_FILE="${SCRIPT_DIR}/production_boot_modules.txt"
[[ -f "${MODULES_FILE}" ]] \
  || entry_fail "pinned boot modules '${MODULES_FILE}' is missing (tracked scripts/production_boot_modules.txt required)"
if grep -q $'\r' "${MODULES_FILE}"; then
  entry_fail "pinned boot modules '${MODULES_FILE}' contains CR line endings (want LF)"
fi
MODULES=()
while IFS= read -r line || [[ -n "${line}" ]]; do
  [[ -n "${line}" ]] \
    || entry_fail "pinned boot modules '${MODULES_FILE}' has a blank line"
  [[ "${line}" =~ ^[A-Za-z][A-Za-z0-9_]*(\.[A-Za-z0-9_]+)*$ ]] \
    || entry_fail "pinned boot module '${line}' is not a dotted module name"
  [[ "${line}" != "GHC.Internal.Prim.Panic" ]] \
    || entry_fail "pinned boot modules must exclude GHC.Internal.Prim.Panic (it is the extra sibling doc)"
  MODULES+=("${line}")
done < "${MODULES_FILE}"
[[ "${#MODULES[@]}" -eq 207 ]] \
  || entry_fail "pinned boot modules '${MODULES_FILE}': want exactly 207 modules, found ${#MODULES[@]}; refusing"
printf '%s\n' "${MODULES[@]}" | LC_ALL=C sort -c - \
  || entry_fail "pinned boot modules '${MODULES_FILE}' is not sorted (LC_ALL=C); refusing"
dupes="$(printf '%s\n' "${MODULES[@]}" | LC_ALL=C sort | uniq -d)"
[[ -z "${dupes}" ]] \
  || entry_fail "pinned boot modules '${MODULES_FILE}' has duplicate entries: ${dupes}; refusing"

shopt -s nullglob
DOCS=("${DOCS_DIR}"/*.jstg.json)
shopt -u nullglob
[[ "${#DOCS[@]}" -eq 207 ]] \
  || entry_fail "boot corpus mismatch in '${DOCS_DIR}': want exactly 207 *.jstg.json docs, found ${#DOCS[@]}; refusing"
ACTUAL_MODULES=()
for doc in "${DOCS[@]}"; do
  [[ -f "${doc}" && -s "${doc}" ]] || entry_fail "boot doc '${doc}' is missing or empty; refusing"
  [[ "${doc##*/}" != "GHC.Internal.Prim.Panic.jstg.json" ]] \
    || entry_fail "boot corpus already contains GHC.Internal.Prim.Panic.jstg.json (duplicate provider with the extra doc); refusing"
  ACTUAL_MODULES+=("${doc##*/}")
done
for i in "${!ACTUAL_MODULES[@]}"; do
  ACTUAL_MODULES[i]="${ACTUAL_MODULES[i]%.jstg.json}"
done
# Exact pinned set: sorted corpus module names must equal the pinned
# 207 before the corpus is accepted or the compiler is spawned. grep
# without -q reads all input, so pipefail cannot trip on SIGPIPE.
actual_sorted="$(printf '%s\n' "${ACTUAL_MODULES[@]}" | LC_ALL=C sort)"
pinned_sorted="$(printf '%s\n' "${MODULES[@]}")"
if [[ "${actual_sorted}" != "${pinned_sorted}" ]]; then
  missing="$(comm -23 <(printf '%s\n' "${pinned_sorted}") <(printf '%s\n' "${actual_sorted}"))"
  unexpected="$(comm -13 <(printf '%s\n' "${pinned_sorted}") <(printf '%s\n' "${actual_sorted}"))"
  entry_fail "boot corpus module set mismatch in '${DOCS_DIR}': want exactly the pinned 207 modules from '${MODULES_FILE}'; missing: ${missing:-none}; unexpected: ${unexpected:-none}; refusing"
fi

[[ ! -e "${OUT}" && ! -L "${OUT}" ]] || entry_fail "output '${OUT}' already exists (stale output); refusing to overwrite"
OUT_DIR="$(dirname "${OUT}")"
[[ -d "${OUT_DIR}" ]] || entry_fail "output directory '${OUT_DIR}' does not exist"

# Filename order differs from module order when a module has children.
# Use the same order as the pinned source capture for compiler inputs.
DOCS=()
for mod in "${MODULES[@]}"; do
  DOCS+=("${DOCS_DIR}/${mod}.jstg.json")
done

SANDBOX=()
if [[ -n "${GHC_JVM_SANDBOX_PROFILE:-}" ]]; then
  entry_ensure_profile GHC_JVM_SANDBOX_PROFILE >/dev/null
  case "${GHC_JVM_SANDBOX_PROFILE}" in
    /*) ;;
    *) entry_fail "GHC_JVM_SANDBOX_PROFILE='${GHC_JVM_SANDBOX_PROFILE}' is not absolute" ;;
  esac
  command -v sandbox-exec >/dev/null 2>&1 \
    || entry_fail "GHC_JVM_SANDBOX_PROFILE is set but sandbox-exec is unavailable; refusing unsandboxed run"
  SANDBOX=(sandbox-exec -f "${GHC_JVM_SANDBOX_PROFILE}")
fi

CANDIDATE="$(mktemp -d "${OUT_DIR}/.production-boot.XXXXXX")"
CAND_OUT="${CANDIDATE}/boot.jar"
LOG="${CANDIDATE}/build.log"
TIMEOUT_SECS="${PRODUCTION_BOOT_TIMEOUT:-1320}"
[[ "$TIMEOUT_SECS" =~ ^[1-9][0-9]{0,3}$ && "$TIMEOUT_SECS" -le 1320 ]] \
  || entry_fail "PRODUCTION_BOOT_TIMEOUT must be in 1..1320 seconds"

printf 'production-boot: compiling %s docs + Panic via %s\n' "${#DOCS[@]}" "${EXE}" >&2
# ${arr[@]+"${arr[@]}"} expands to nothing for an empty array even under
# `set -u` on bash 3.2 (macOS), unlike a bare "${arr[@]}".
if ! timeout -k 10 "$TIMEOUT_SECS" ${SANDBOX[@]+"${SANDBOX[@]}"} "${EXE}" +RTS -M9600m -s -RTS \
      --target=jvm --rts-abi=production --boot-archive -j1 \
      -o "${CAND_OUT}" "${DOCS[@]}" "${PANIC}" >"${LOG}" 2>&1; then
  printf 'error: production boot build failed; diagnostics retained at %s\n' "${LOG}" >&2
  tail -n 20 "${LOG}" >&2 || true
  entry_fail "build failed (see ${LOG}); no output jar emitted"
fi
[[ -s "${CAND_OUT}" ]] || entry_fail "compiler exited 0 but produced no jar at ${CAND_OUT}; diagnostics at ${LOG}"
for doc in "${DOCS[@]}" "$PANIC"; do
  base=${doc##*/}
  module=${base%.jstg.json}
  printf 'hs/ghc-internal/%s.class\nhs/ghc-internal/%s.link.json\n' "${module//.//}" "${module//.//}"
done | sort > "$CANDIDATE/expected"
timeout 60 "$JAR" -J-XX:ActiveProcessorCount=2 -J-Xmx256m tf "$CAND_OUT" | sort > "$CANDIDATE/actual"
cmp -s "$CANDIDATE/expected" "$CANDIDATE/actual" || entry_fail "incomplete production boot archive in $CANDIDATE"
# Hard-link creation refuses an existing file even if a second builder
# published it between preflight and this point.
ln "$CAND_OUT" "$OUT"
rm -f "$CAND_OUT" "$CANDIDATE/expected" "$CANDIDATE/actual" "$LOG"
rmdir "$CANDIDATE"
if command -v sha256sum >/dev/null 2>&1; then
  SHA="$(sha256sum "${OUT}" | awk '{print $1}')"
else
  SHA="$(shasum -a 256 "${OUT}" | awk '{print $1}')"
fi
printf 'production-boot: %s %s\n' "${SHA}" "${OUT}"
