#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Thin performance-wave entrypoint (INV-QUAL-008): one wrapper, zero
# dropped flags.
#
# Usage: perf-wave.sh <target>@<gitrev> [warm|cold|all] [--dry-run] [--out-dir DIR]
#          [--allow-dirty] [--allow-no-git] [--budget-seconds N]
#          [--use-exe-ghc | --no-use-exe-ghc]
#
# Targets: temurin, graal, clr (alias clr_net10), wasmgc, llvm (alias
# llvm_phaseb), all.
# JVM legs run scripts/run_native_vs_jvm_bench.py with
#   --tier all --mode {warm|cold} --jvm {temurin|graal}
#   --budget-seconds <N> --out <out-dir>/bench-<target>-<mode>
#   --json <out-dir>/bench-<target>-<mode>.json
# (--out is the runner's raw-evidence directory, outside the repo;
# --json is the summary file. Warm and cold never share either path.)
# JVM legs compile through the unified exe:ghc production door by
# default (Goal 0037, as in nofib.sh): stage1/ghc +
# GHC_JVM_PRODUCTION_BOOT_JAR + the four JvmProductionJarInputs vars,
# validated fail-closed on actual runs, with no legacy boot receipt
# and no jvm/compiler subprocess. The legacy Java batch route runs
# only when explicitly requested (--no-use-exe-ghc /
# --legacy-java-compiler / GHC_JVM_USE_EXE_GHC=0); only then is the
# legacy boot-archive receipt checked.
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
usage: perf-wave.sh <target>@<gitrev> [warm|cold|all] [--dry-run] [--out-dir DIR] [--allow-dirty] [--allow-no-git] [--budget-seconds N] [--use-exe-ghc] [--no-use-exe-ghc]
  target: temurin | graal | clr | clr_net10 | wasmgc | llvm | llvm_phaseb | all
  mode:   warm | cold | all (default all)
  JVM legs default to the exe-ghc production lane (stage1/ghc +
  GHC_JVM_PRODUCTION_BOOT_JAR + GHC_JVM_RTS_CLASSES/GHC_JVM_BCPROV_JAR/
  GHC_JVM_NATIVE_DIR/GHC_JVM_LICENSES_DIR, as in nofib.sh);
  --no-use-exe-ghc (or GHC_JVM_USE_EXE_GHC=0) selects the legacy lane
EOF
  exit 2
}

SPEC="" MODE="" DRY_RUN=0 OUT_DIR="" ALLOW_DIRTY=0 ALLOW_NO_GIT=0 BUDGET_SECONDS="7200" USE_EXE_GHC=0 NO_USE_EXE_GHC=0
for arg in "$@"; do
  case "${arg}" in
    --dry-run) DRY_RUN=1 ;;
    --out-dir) OUT_DIR="__want_value__" ;;
    --out-dir=*) OUT_DIR="${arg#--out-dir=}" ;;
    --allow-dirty) ALLOW_DIRTY=1 ;;
    --allow-no-git) ALLOW_NO_GIT=1 ;;
    --use-exe-ghc) USE_EXE_GHC=1 ;;
    --no-use-exe-ghc | --legacy-java-compiler) NO_USE_EXE_GHC=1 ;;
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
if [[ "${USE_EXE_GHC}" == "1" && "${NO_USE_EXE_GHC}" == "1" ]]; then
  entry_fail "--use-exe-ghc conflicts with --no-use-exe-ghc"
fi
if [[ -n "${GHC_JVM_USE_EXE_GHC:-}" && "${GHC_JVM_USE_EXE_GHC}" != "0" && "${GHC_JVM_USE_EXE_GHC}" != "1" ]]; then
  entry_fail "GHC_JVM_USE_EXE_GHC='${GHC_JVM_USE_EXE_GHC}' must be '1' or '0'"
fi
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
# Backend driver (Goal 0037 production default, mirroring nofib.sh):
# flag > $GHC_JVM_USE_EXE_GHC > default exe-ghc for JVM legs. The
# legacy java-compiler lane runs only when explicitly requested, and
# only that lane is gated on the legacy boot-archive receipt
# (entry_check_jvm_build_fresh); the production lane consumes the
# stage1 binary + production assets directly and must neither read
# nor require the stale legacy receipt (or jvm/compiler).
BACKEND_DRIVER=""
EXE_GHC_BIN="" BOOT_JAR_RESOLVED=""
PERF_RTS_RESOLVED="" PERF_BC_RESOLVED="" PERF_NATIVE_RESOLVED="" PERF_LICENSES_RESOLVED=""
if [[ "${USE_EXE_GHC}" == "1" ]]; then export GHC_JVM_USE_EXE_GHC=1; fi
if [[ "${needs_jvm}" == "1" ]]; then
  if [[ "${NO_USE_EXE_GHC}" == "1" || "${GHC_JVM_USE_EXE_GHC:-}" == "0" ]]; then
    BACKEND_DRIVER="java-compiler"
  else
    BACKEND_DRIVER="exe-ghc"
  fi
  if [[ "${BACKEND_DRIVER}" == "java-compiler" ]]; then
    export GHC_JVM_USE_EXE_GHC=0
    entry_check_jvm_build_fresh >/dev/null
  else
    export GHC_JVM_USE_EXE_GHC=1
    # Unified exe:ghc leg (Goal 0037 production default): discovery
    # is the shared entry_resolve_production_assets (stage1/ghc +
    # production boot jar + the four JvmProductionJarInputs vars, as
    # in nofib.sh); fail-closed validation stays wrapper-local below.
    entry_resolve_production_assets "${REPO}"
    EXE_GHC_BIN="${ENTRY_PROD_EXE_GHC}"
    BOOT_JAR_RESOLVED="${ENTRY_PROD_BOOT_JAR}"
    PERF_RTS_RESOLVED="${ENTRY_PROD_RTS_CLASSES}"
    PERF_BC_RESOLVED="${ENTRY_PROD_BCPROV_JAR}"
    PERF_NATIVE_RESOLVED="${ENTRY_PROD_NATIVE_DIR}"
    PERF_LICENSES_RESOLVED="${ENTRY_PROD_LICENSES_DIR}"
    # Production packager inputs (the four JvmProductionJarInputs
    # vars) were resolved and exported by
    # entry_resolve_production_assets above.
    # Dry-run prints the resolved set and never refuses on it
    # (preserved); actual runs refuse a missing/stale exe, boot jar,
    # or incomplete packager-input set before any runner work.
    if [[ "${DRY_RUN}" != "1" ]]; then
      [[ -n "${EXE_GHC_BIN}" && -x "${EXE_GHC_BIN}" ]] \
        || entry_fail "exe-ghc production lane but stage1 exe:ghc is not executable (EXE_GHC_BIN='${EXE_GHC_BIN}'; set GHC_JVM_EXE_GHC/GHC_JVM_EXE or build .build/goal0037/stage1/ghc); refusing JVM production lane"
      [[ -n "${BOOT_JAR_RESOLVED}" && -s "${BOOT_JAR_RESOLVED}" && -r "${BOOT_JAR_RESOLVED}" ]] \
        || entry_fail "GHC_JVM_PRODUCTION_BOOT_JAR='${BOOT_JAR_RESOLVED:-}' is not a readable non-empty file and no staged production boot jar exists under ${ENTRY_PROD_BUILD_ROOTS}; refusing exe-ghc production lane (export GHC_JVM_PRODUCTION_BOOT_JAR=<production boot jar>)"
      PERF_MISSING=""
      if ! [[ -s "${PERF_RTS_RESOLVED}/ghcjvm/rts/JarMain.class" ]]; then PERF_MISSING="${PERF_MISSING} GHC_JVM_RTS_CLASSES"; fi
      if ! [[ -s "${PERF_BC_RESOLVED}" && -r "${PERF_BC_RESOLVED}" ]]; then PERF_MISSING="${PERF_MISSING} GHC_JVM_BCPROV_JAR"; fi
      if ! [[ -f "${PERF_NATIVE_RESOLVED}/native.json" ]]; then PERF_MISSING="${PERF_MISSING} GHC_JVM_NATIVE_DIR"; fi
      if ! [[ -d "${PERF_LICENSES_RESOLVED}" && -n "$(find "${PERF_LICENSES_RESOLVED}" -type f -print 2>/dev/null | head -n 1)" ]]; then PERF_MISSING="${PERF_MISSING} GHC_JVM_LICENSES_DIR"; fi
      if [[ -n "${PERF_MISSING}" ]]; then
        entry_fail "incomplete exe-ghc production asset set (missing/invalid:${PERF_MISSING}); resolved RTS_CLASSES='${PERF_RTS_RESOLVED}' BCPROV_JAR='${PERF_BC_RESOLVED}' NATIVE_DIR='${PERF_NATIVE_RESOLVED}' LICENSES_DIR='${PERF_LICENSES_RESOLVED}'; run scripts/prepare_production_assets.sh or export the four GHC_JVM_* production vars; refusing exe-ghc production lane"
      fi
      entry_check_stage1_exe_fresh "${EXE_GHC_BIN}"
      entry_check_artifact_fresh "${BOOT_JAR_RESOLVED}" "production boot jar" "${REPO}/jvm/rts/src"
      entry_check_link_schema_fresh "${BOOT_JAR_RESOLVED}"
      entry_check_artifact_fresh "${PERF_RTS_RESOLVED}/ghcjvm/rts/JarMain.class" "RTS classes" "${REPO}/jvm/rts/src"
      # Installed harness boot-jar preflight (INV-COMP-008), as in
      # nofib.sh: after the freshness refusals above, refuse a stale
      # v2-era boot jar before any runner work, with every .link.json
      # pinned to ghc-jvm-link schema 3. Non-dry only (this block),
      # so dry-run semantics are unchanged.
      entry_validate_installed_boot_jar "${BOOT_JAR_RESOLVED}"
      entry_validate_production_boot_receipt "${BOOT_JAR_RESOLVED}" "${EXE_GHC_BIN}"
    fi
  fi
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
  printf 'BACKEND_DRIVER=%s\n' "${BACKEND_DRIVER}"
  printf 'GHC_JVM_USE_EXE_GHC=%s GHC_JVM_EXE_GHC=%s GHC_JVM_EXE=%s GHC_JVM_PRODUCTION_BOOT_JAR=%s\n' "${GHC_JVM_USE_EXE_GHC:-}" "${EXE_GHC_BIN}" "${GHC_JVM_EXE:-}" "${BOOT_JAR_RESOLVED}"
  printf 'GHC_JVM_RTS_CLASSES=%s GHC_JVM_BCPROV_JAR=%s GHC_JVM_NATIVE_DIR=%s GHC_JVM_LICENSES_DIR=%s\n' "${PERF_RTS_RESOLVED}" "${PERF_BC_RESOLVED}" "${PERF_NATIVE_RESOLVED}" "${PERF_LICENSES_RESOLVED}"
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
          exe_flag=""
          if [[ "${BACKEND_DRIVER}" == "exe-ghc" ]]; then exe_flag=" --use-exe-ghc";
          elif [[ "${BACKEND_DRIVER}" == "java-compiler" ]]; then exe_flag=" --no-use-exe-ghc"; fi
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
          if [[ "${BACKEND_DRIVER}" == "exe-ghc" ]]; then args+=(--use-exe-ghc);
          elif [[ "${BACKEND_DRIVER}" == "java-compiler" ]]; then args+=(--no-use-exe-ghc); fi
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
