#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Thin nofib entrypoint (INV-QUAL-008): one wrapper, zero dropped flags.
#
# Usage: nofib.sh <variant>@<gitrev> [fast|norm|slow] [--dry-run] [--out FILE]
#          [--allow-dirty] [--allow-no-git] [--use-exe-ghc] [-- <extra ...>]
#
# JVM variants (temurin, temurin-jar, graal, graal-jar) run through
# scripts/run_nofib.py --speed <speed> --jvm {temurin|graal}.
# Multi-backend variants (llvm, llvm-pb, wasmgc, clr, clr-net10) run
# through scripts/run_multibackend_nofib.py --backend <llvm-pb|wasmgc|
# clr-net10> --speed <speed> --compiler
# .build/native-cli/bin/canonical-multibackend-compile.
set -euo pipefail

ENTRYPOINT_SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/_entrypoint_common.sh
source "${ENTRYPOINT_SCRIPT_DIR}/_entrypoint_common.sh"

nofib_usage() {
  cat >&2 <<'EOF'
usage: nofib.sh <variant>@<gitrev> [fast|norm|slow] [--dry-run] [--out FILE] [--allow-dirty] [--allow-no-git] [--use-exe-ghc] [-- <extra runner args...>]
  variant: temurin | temurin-jar | graal | graal-jar | llvm | llvm-pb | wasmgc | clr | clr-net10
  speed:   fast (default) | norm | slow
EOF
  exit 2
}

SPEC="" SPEED="fast" DRY_RUN=0 OUT_FILE="" ALLOW_DIRTY=0 ALLOW_NO_GIT=0 SEEN_DASHDASH=0 USE_EXE_GHC=0
EXTRA=()
for arg in "$@"; do
  if [[ "${SEEN_DASHDASH}" == "1" ]]; then
    EXTRA+=("${arg}")
    continue
  fi
  case "${arg}" in
    --dry-run) DRY_RUN=1 ;;
    --out) OUT_FILE="__want_value__" ;;
    --allow-dirty) ALLOW_DIRTY=1 ;;
    --allow-no-git) ALLOW_NO_GIT=1 ;;
    --use-exe-ghc) USE_EXE_GHC=1 ;;
    --) SEEN_DASHDASH=1 ;;
    --help | -h) nofib_usage ;;
    --*)
      printf 'error: unknown flag %s\n' "${arg}" >&2
      nofib_usage
      ;;
    *)
      if [[ "${OUT_FILE}" == "__want_value__" ]]; then
        OUT_FILE="${arg}"
      elif [[ -z "${SPEC}" ]]; then
        SPEC="${arg}"
      elif [[ "${SPEED}" == "fast" ]]; then
        case "${arg}" in
          fast | norm | slow) SPEED="${arg}" ;;
          *)
            printf 'error: unknown speed %s (want fast|norm|slow)\n' "${arg}" >&2
            nofib_usage
            ;;
        esac
      else
        printf 'error: unexpected argument %s\n' "${arg}" >&2
        nofib_usage
      fi
      ;;
  esac
done
[[ -n "${SPEC}" ]] || nofib_usage
[[ "${OUT_FILE}" != "__want_value__" ]] || entry_fail "--out needs a value"
case "${SPEED}" in
  fast | norm | slow) ;;
  *) entry_fail "unknown speed '${SPEED}' (want fast|norm|slow)" ;;
esac

VARIANT=""; REV=""
while IFS= read -r line; do
  if [[ -z "${VARIANT}" ]]; then VARIANT="${line}"; else REV="${line}"; fi
done < <(entry_split_at_rev "${SPEC}")

REPO="$(entry_repo_root)"
RUN_NOFIB="${REPO}/scripts/run_nofib.py"
RUN_MULTI="${REPO}/scripts/run_multibackend_nofib.py"
[[ -f "${RUN_NOFIB}" ]] || entry_fail "missing runner ${RUN_NOFIB}"
[[ -f "${RUN_MULTI}" ]] || entry_fail "missing runner ${RUN_MULTI}"

# ---- Early fail-closed preflight (BEFORE any long run) ----
entry_check_disk_min_gb 30 "." "/tmp"
entry_check_git_rev "${REV}" "${ALLOW_NO_GIT}" "${ALLOW_DIRTY}"

BACKEND="" JVM_FLAVOR=""
case "${VARIANT}" in
  temurin | temurin-jar) JVM_FLAVOR="temurin" ;;
  graal | graal-jar) JVM_FLAVOR="graal" ;;
  llvm | llvm-pb) BACKEND="llvm-pb" ;;
  wasmgc) BACKEND="wasmgc" ;;
  clr | clr-net10) BACKEND="clr-net10" ;;
  *) entry_fail "unknown variant '${VARIANT}' (want temurin|temurin-jar|graal|graal-jar|llvm|llvm-pb|wasmgc|clr|clr-net10)" ;;
esac

if [[ -z "${OUT_FILE}" ]]; then
  OUT_FILE="${REPO}/nofib-out/nofib-${VARIANT}-${SPEED}.json"
fi

# Unified exe:ghc leg (Goal 0037 M2): fail closed when stage1/ghc absent.
if [[ "${USE_EXE_GHC}" == "1" ]]; then
  export GHC_JVM_USE_EXE_GHC=1
  EXE_GHC_BIN=""
  for cand in "${GHC_JVM_EXE_GHC:-}" "${REPO}/.build/goal0037/stage1/ghc"; do
    if [[ -n "${cand}" && -x "${cand}" ]]; then EXE_GHC_BIN="${cand}"; break; fi
  done
  if [[ -z "${EXE_GHC_BIN}" ]]; then
    common="$(git -C "${REPO}" rev-parse --git-common-dir 2>/dev/null || true)"
    [[ -n "${common}" ]] || entry_fail "--use-exe-ghc: cannot locate git common dir for stage1/ghc"
    case "${common}" in /*) ;; *) common="${REPO}/${common}" ;; esac
    main_repo="$(cd "${common}/.." && pwd)"
    cand="${main_repo}/.build/goal0037/stage1/ghc"
    [[ -x "${cand}" ]] && EXE_GHC_BIN="${cand}"
  fi
  [[ -n "${EXE_GHC_BIN}" ]] || entry_fail "--use-exe-ghc: stage1/ghc not found (set GHC_JVM_EXE_GHC or build stage1)"
  export GHC_JVM_EXE_GHC="${EXE_GHC_BIN}"
fi

CMD=()
if [[ -n "${JVM_FLAVOR}" ]]; then
  JAVA_HOME_RESOLVED="$(entry_resolve_jdk "${JVM_FLAVOR}")"
  export JAVA_HOME="${JAVA_HOME_RESOLVED}"
  entry_check_jvm_build_fresh >/dev/null
  CMD=(python3 "${RUN_NOFIB}" --speed "${SPEED}" --jvm "${JVM_FLAVOR}"
    --java "${JAVA_HOME_RESOLVED}/bin/java" --out "${OUT_FILE}")
  [[ "${USE_EXE_GHC}" == "1" ]] && CMD+=(--use-exe-ghc)
else
  COMPILER_BIN="$(entry_check_native_cli_fresh)"
  CMD=(python3 "${RUN_MULTI}" --backend "${BACKEND}" --speed "${SPEED}"
    --compiler "${COMPILER_BIN}" --out "${OUT_FILE}")
  case "${BACKEND}" in
    llvm-pb)
      CMD+=(--clang "$(entry_require_tool clang "LLVM link leg")"
        --wasmtime "$(entry_require_tool wasmtime "kept on PATH for harness checks")")
      entry_require_tool opt "LLVM optimizer" >/dev/null
      entry_require_tool llc "LLVM code generator" >/dev/null
      ;;
    wasmgc)
      CMD+=(--wasmtime "$(entry_require_tool wasmtime "WASI-CLI executor")")
      ;;
    clr-net10)
      CMD+=(--dotnet "$(entry_require_tool dotnet ".NET 10 executor")")
      ;;
  esac
fi
if [[ "${#EXTRA[@]}" -gt 0 ]]; then
  CMD+=("${EXTRA[@]}")
fi

if [[ "${DRY_RUN}" == "1" ]]; then
  cat <<EOF
=== nofib.sh dry-run (nothing executed) ===
variant: ${VARIANT}
speed: ${SPEED}
PIN_SHA: $(git rev-parse HEAD 2>/dev/null || printf 'no-git')
JAVA_HOME=${JAVA_HOME:-}
GHC_JVM_USE_EXE_GHC=${GHC_JVM_USE_EXE_GHC:-} GHC_JVM_EXE_GHC=${GHC_JVM_EXE_GHC:-}
CMD: ${CMD[*]}
EOF
  exit 0
fi

mkdir -p "$(dirname "${OUT_FILE}")"
exec "${CMD[@]}"
