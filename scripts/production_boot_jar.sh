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
       GHC_JVM_PANIC_DOC, GHC_JVM_SANDBOX_PROFILE, PRODUCTION_BOOT_TIMEOUT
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

shopt -s nullglob
DOCS=("${DOCS_DIR}"/*.jstg.json)
shopt -u nullglob
[[ "${#DOCS[@]}" -eq 207 ]] \
  || entry_fail "boot corpus mismatch in '${DOCS_DIR}': want exactly 207 *.jstg.json docs, found ${#DOCS[@]}; refusing"
for doc in "${DOCS[@]}"; do
  [[ -f "${doc}" && -s "${doc}" ]] || entry_fail "boot doc '${doc}' is missing or empty; refusing"
  [[ "${doc##*/}" != "GHC.Internal.Prim.Panic.jstg.json" ]] \
    || entry_fail "boot corpus already contains GHC.Internal.Prim.Panic.jstg.json (duplicate provider with the extra doc); refusing"
done

[[ ! -e "${OUT}" && ! -L "${OUT}" ]] || entry_fail "output '${OUT}' already exists (stale output); refusing to overwrite"
OUT_DIR="$(dirname "${OUT}")"
[[ -d "${OUT_DIR}" ]] || entry_fail "output directory '${OUT_DIR}' does not exist"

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
