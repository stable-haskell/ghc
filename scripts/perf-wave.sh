#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Thin performance-wave entrypoint (INV-QUAL-008): one wrapper, zero
# dropped flags.
#
# Usage: perf-wave.sh <target>@<gitrev> [warm|cold|all] [--dry-run] [--out-dir DIR]
#          [--allow-dirty] [--allow-no-git] [--budget-seconds N] [--use-exe-ghc]
#
# Targets: temurin, graal, clr (alias clr_net10), wasmgc, llvm (alias
# llvm_phaseb), all.
# JVM legs run scripts/run_native_vs_jvm_bench.py with
#   --tier all --mode {warm|cold} --jvm {temurin|graal}
#   --budget-seconds <N> --out <out-dir>/bench-<target>-<mode>
#   --json <out-dir>/bench-<target>-<mode>.json
# (--out is the runner's raw-evidence directory, outside the repo;
# --json is the summary file. Warm and cold never share either path.)
# (`all` mode runs both the cold and the warm leg; multibackend legs
# are modeless and run once per wave).
# Non-JVM legs run the canonical multibackend campaign
# scripts/run_canonical_multibackend_suite35.py with
#   --compiler .build/native-cli/bin/canonical-multibackend-compile
#   --targets <clr|llvm-pb|wasmgc> --out <out-dir>/suite35-<target>.json.
set -euo pipefail

ENTRYPOINT_SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/_entrypoint_common.sh
source "${ENTRYPOINT_SCRIPT_DIR}/_entrypoint_common.sh"

perf_usage() {
  cat >&2 <<'EOF'
usage: perf-wave.sh <target>@<gitrev> [warm|cold|all] [--dry-run] [--out-dir DIR] [--allow-dirty] [--allow-no-git] [--budget-seconds N] [--use-exe-ghc]
  target: temurin | graal | clr | clr_net10 | wasmgc | llvm | llvm_phaseb | all
  mode:   warm | cold | all (default all)
EOF
  exit 2
}

SPEC="" MODE="" DRY_RUN=0 OUT_DIR="" ALLOW_DIRTY=0 ALLOW_NO_GIT=0 BUDGET_SECONDS="7200" USE_EXE_GHC=0
for arg in "$@"; do
  case "${arg}" in
    --dry-run) DRY_RUN=1 ;;
    --out-dir) OUT_DIR="__want_value__" ;;
    --out-dir=*) OUT_DIR="${arg#--out-dir=}" ;;
    --allow-dirty) ALLOW_DIRTY=1 ;;
    --allow-no-git) ALLOW_NO_GIT=1 ;;
    --use-exe-ghc) USE_EXE_GHC=1 ;;
    --budget-seconds) BUDGET_SECONDS="__want_value__" ;;
    --budget-seconds=*) BUDGET_SECONDS="${arg#--budget-seconds=}" ;;
    --help | -h) perf_usage ;;
    --*)
      printf 'error: unknown flag %s\n' "${arg}" >&2
      perf_usage
      ;;
    *)
      if [[ "${OUT_DIR}" == "__want_value__" ]]; then
        OUT_DIR="${arg}"
      elif [[ "${BUDGET_SECONDS}" == "__want_value__" ]]; then
        BUDGET_SECONDS="${arg}"
      elif [[ -z "${SPEC}" ]]; then
        SPEC="${arg}"
      elif [[ -z "${MODE}" ]]; then
        case "${arg}" in
          warm | cold | all) MODE="${arg}" ;;
          *)
            printf 'error: unknown mode %s (want warm|cold|all)\n' "${arg}" >&2
            perf_usage
            ;;
        esac
      else
        printf 'error: unexpected argument %s\n' "${arg}" >&2
        perf_usage
      fi
      ;;
  esac
done
[[ -n "${SPEC}" ]] || perf_usage
[[ "${OUT_DIR}" != "__want_value__" ]] || entry_fail "--out-dir needs a value"
[[ "${BUDGET_SECONDS}" != "__want_value__" ]] || entry_fail "--budget-seconds needs a value"
case "${BUDGET_SECONDS}" in
  '' | *[!0-9]*)
    entry_fail "--budget-seconds '${BUDGET_SECONDS}' is not a positive number of seconds"
    ;;
esac
if [[ "${BUDGET_SECONDS}" =~ ^0+$ ]]; then
  entry_fail "--budget-seconds '${BUDGET_SECONDS}' is not a positive number of seconds"
fi
if [[ -z "${MODE}" ]]; then
  MODE="all"
fi

TARGET=""; REV=""
while IFS= read -r line; do
  if [[ -z "${TARGET}" ]]; then TARGET="${line}"; else REV="${line}"; fi
done < <(entry_split_at_rev "${SPEC}")

case "${TARGET}" in
  temurin | graal | clr | clr_net10 | wasmgc | llvm | llvm_phaseb | all) ;;
  *) entry_fail "unknown target '${TARGET}' (want temurin|graal|clr|clr_net10|wasmgc|llvm|llvm_phaseb|all)" ;;
esac

REPO="$(entry_repo_root)"
RUN_BENCH="${REPO}/scripts/run_native_vs_jvm_bench.py"
RUN_SUITE35="${REPO}/scripts/run_canonical_multibackend_suite35.py"
[[ -f "${RUN_BENCH}" ]] || entry_fail "missing runner ${RUN_BENCH}"
[[ -f "${RUN_SUITE35}" ]] || entry_fail "missing runner ${RUN_SUITE35}"

# ---- Early fail-closed preflight (BEFORE any long campaign) ----
entry_check_disk_min_gb 30 "." "/tmp"
entry_check_git_rev "${REV}" "${ALLOW_NO_GIT}" "${ALLOW_DIRTY}"
# Stamp the exact HEAD captured at preflight (never re-derived later,
# so a HEAD move mid-wave cannot skew plan/receipt pins).
if [[ "${ALLOW_NO_GIT}" == "1" ]]; then
  PIN_SHA="no-git"
else
  PIN_SHA="$(entry_head_commit)"
fi
PERF_PYTHON="$(entry_resolve_python)"
export PYTHON="${PERF_PYTHON}"
PATH="$(dirname "${PERF_PYTHON}"):${PATH}"
export PATH

if [[ -z "${OUT_DIR}" ]]; then
  # Runner requires --out outside the repo (require_out_dir).
  OUT_DIR="${TMPDIR:-/tmp}/perf-wave-out/wave-${TARGET}-${MODE}"
fi

TARGETS=()
case "${TARGET}" in
  all) TARGETS=(temurin graal clr wasmgc llvm) ;;
  clr_net10) TARGETS=(clr) ;;
  llvm_phaseb) TARGETS=(llvm) ;;
  *) TARGETS=("${TARGET}") ;;
esac

MODES=()
case "${MODE}" in
  all) MODES=(cold warm) ;;
  *) MODES=("${MODE}") ;;
esac

# Toolchain gates per leg (fail closed before spending build minutes).
COMPILER_BIN=""
needs_jvm=0
for leg in "${TARGETS[@]}"; do
  case "${leg}" in
    temurin | graal) needs_jvm=1 ;;
    clr) entry_require_tool dotnet ".NET 10 executor" >/dev/null ;;
    wasmgc) entry_require_tool wasmtime "WASI-CLI executor" >/dev/null ;;
    llvm)
      entry_require_tool opt "LLVM optimizer" >/dev/null
      entry_require_tool llc "LLVM code generator" >/dev/null
      entry_require_tool clang "LLVM link leg" >/dev/null
      ;;
  esac
done
if [[ "${needs_jvm}" == "1" ]]; then
  entry_check_jvm_build_fresh >/dev/null
fi
# Unified exe:ghc leg (Goal 0037 M2): fail closed before any campaign
# minutes when stage1/ghc is absent; never fall back to jvm/compiler.
EXE_GHC_BIN=""
if [[ "${USE_EXE_GHC}" == "1" ]]; then
  export GHC_JVM_USE_EXE_GHC=1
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
if [[ " ${TARGETS[*]} " == *" clr "* || " ${TARGETS[*]} " == *" wasmgc "* || " ${TARGETS[*]} " == *" llvm "* ]]; then
  COMPILER_BIN="$(entry_check_native_cli_fresh)"
fi
TEMURIN_JAVA_HOME=""; GRAAL_JAVA_HOME=""
for leg in "${TARGETS[@]}"; do
  case "${leg}" in
    temurin) TEMURIN_JAVA_HOME="$(entry_resolve_jdk temurin)" ;;
    graal) GRAAL_JAVA_HOME="$(entry_resolve_jdk graal)" ;;
  esac
done

# Print the exact runner command lines without executing anything.
print_wave_plan() {
  local leg m jh suite_target
  printf '%s\n' "=== perf-wave.sh dry-run (nothing executed) ==="
  printf 'target: %s\n' "${TARGET}"
  printf 'mode: %s\n' "${MODE}"
  printf 'PIN_SHA: %s\n' "${PIN_SHA}"
  printf 'budget-seconds: %s\n' "${BUDGET_SECONDS}"
  printf 'PYTHON=%s\n' "${PERF_PYTHON}"
  printf 'GHC_JVM_USE_EXE_GHC=%s GHC_JVM_EXE_GHC=%s\n' "${GHC_JVM_USE_EXE_GHC:-}" "${EXE_GHC_BIN}"
  printf 'JAVA_HOME=%s\n' "${JAVA_HOME:-}"
  if [[ -n "${TEMURIN_JAVA_HOME}" ]]; then
    printf 'JAVA_HOME (temurin)=%s\n' "${TEMURIN_JAVA_HOME}"
  fi
  if [[ -n "${GRAAL_JAVA_HOME}" ]]; then
    printf 'JAVA_HOME (graal)=%s\n' "${GRAAL_JAVA_HOME}"
  fi
  for leg in "${TARGETS[@]}"; do
    case "${leg}" in
      temurin | graal)
        case "${leg}" in
          temurin) jh="${TEMURIN_JAVA_HOME}" ;;
          *) jh="${GRAAL_JAVA_HOME}" ;;
        esac
        for m in "${MODES[@]}"; do
          exe_flag=""; [[ "${USE_EXE_GHC}" == "1" ]] && exe_flag=" --use-exe-ghc"
          printf 'CMD: %s %s --tier all --mode %s --jvm %s --java %s/bin/java --budget-seconds %s%s --out %s/bench-%s-%s --json %s/bench-%s-%s.json\n' \
            "${PERF_PYTHON}" "${RUN_BENCH}" "${m}" "${leg}" "${jh}" "${BUDGET_SECONDS}" "${exe_flag}" "${OUT_DIR}" "${leg}" "${m}" "${OUT_DIR}" "${leg}" "${m}"
        done
        ;;
      clr | wasmgc | llvm)
        case "${leg}" in
          clr) suite_target="clr" ;;
          wasmgc) suite_target="wasmgc" ;;
          *) suite_target="llvm-pb" ;;
        esac
        printf 'CMD: %s %s --compiler %s --targets %s --out %s/suite35-%s.json\n' \
          "${PERF_PYTHON}" "${RUN_SUITE35}" "${COMPILER_BIN}" "${suite_target}" "${OUT_DIR}" "${leg}"
        ;;
    esac
  done
}

# Execute the wave leg by leg with real argv arrays (no eval).
run_wave_plan() {
  local leg m jh suite_target args
  entry_log "wave: PIN_SHA=${PIN_SHA} target=${TARGET} mode=${MODE}"
  mkdir -p "${OUT_DIR}"
  for leg in "${TARGETS[@]}"; do
    case "${leg}" in
      temurin | graal)
        case "${leg}" in
          temurin) jh="${TEMURIN_JAVA_HOME}" ;;
          *) jh="${GRAAL_JAVA_HOME}" ;;
        esac
        for m in "${MODES[@]}"; do
          args=("${PERF_PYTHON}" "${RUN_BENCH}" --tier all --mode "${m}" --jvm "${leg}"
            --java "${jh}/bin/java" --budget-seconds "${BUDGET_SECONDS}"
            --out "${OUT_DIR}/bench-${leg}-${m}"
            --json "${OUT_DIR}/bench-${leg}-${m}.json")
          [[ "${USE_EXE_GHC}" == "1" ]] && args+=(--use-exe-ghc)
          entry_log "wave: ${args[*]}"
          JAVA_HOME="${jh}" "${args[@]}"
        done
        ;;
      clr | wasmgc | llvm)
        case "${leg}" in
          clr) suite_target="clr" ;;
          wasmgc) suite_target="wasmgc" ;;
          *) suite_target="llvm-pb" ;;
        esac
        args=("${PERF_PYTHON}" "${RUN_SUITE35}" --compiler "${COMPILER_BIN}"
          --targets "${suite_target}" --out "${OUT_DIR}/suite35-${leg}.json")
        entry_log "wave: ${args[*]}"
        "${args[@]}"
        ;;
    esac
  done
}

if [[ "${DRY_RUN}" == "1" ]]; then
  print_wave_plan
  exit 0
fi

run_wave_plan
