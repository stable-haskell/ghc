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
perf_absolute_path() {
  case "$1" in
    /*) printf '%s\n' "$1" ;;
    *) printf '%s/%s\n' "${PWD}" "$1" ;;
  esac
}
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
    # Unified exe:ghc leg (Goal 0037 production default): resolve
    # stage1/ghc and the production boot jar exactly as nofib.sh
    # does. $GHC_JVM_EXE_GHC wins, then $GHC_JVM_EXE, then
    # .build/goal0037/stage1/ghc (incl. the main checkout behind a
    # sparse worktree). A pinned path is authoritative: a stale pin
    # refuses instead of silently substituting another binary.
    for cand in "${GHC_JVM_EXE_GHC:-}" "${GHC_JVM_EXE:-}"; do
      if [[ -n "${cand}" ]]; then EXE_GHC_BIN="$(perf_absolute_path "${cand}")"; break; fi
    done
    if [[ -z "${EXE_GHC_BIN}" && -x "${REPO}/.build/goal0037/stage1/ghc" ]]; then
      EXE_GHC_BIN="$(perf_absolute_path "${REPO}/.build/goal0037/stage1/ghc")"
    fi
    if [[ -z "${EXE_GHC_BIN}" ]]; then
      common="$(git -C "${REPO}" rev-parse --git-common-dir 2>/dev/null || true)"
      if [[ -n "${common}" ]]; then
        case "${common}" in /*) ;; *) common="${REPO}/${common}" ;; esac
        main_repo="$(cd "${common}/.." && pwd)"
        cand="${main_repo}/.build/goal0037/stage1/ghc"
        [[ -x "${cand}" ]] && EXE_GHC_BIN="$(perf_absolute_path "${cand}")"
      fi
    fi
    if [[ -n "${EXE_GHC_BIN}" ]]; then
      export GHC_JVM_EXE_GHC="${EXE_GHC_BIN}"
      export GHC_JVM_EXE="${EXE_GHC_BIN}"
    fi
    # Production boot jar: env wins (absolutized), else staged
    # candidates under the entry build root and ancestors' .build
    # roots -- the nofib.sh search order.
    PERF_BUILD_ROOTS=("$(entry_build_root)")
    perf_anc="${REPO}"
    while [[ "${perf_anc}" != "/" ]]; do
      PERF_BUILD_ROOTS+=("${perf_anc}/.build")
      perf_parent="$(dirname "${perf_anc}")"
      [[ "${perf_parent}" != "${perf_anc}" ]] || break
      perf_anc="${perf_parent}"
    done
    if [[ -n "${GHC_JVM_PRODUCTION_BOOT_JAR:-}" ]]; then
      BOOT_JAR_RESOLVED="$(perf_absolute_path "${GHC_JVM_PRODUCTION_BOOT_JAR}")"
    else
      for perf_root in "${PERF_BUILD_ROOTS[@]}"; do
        for rel in production-boot.jar production-boot/boot.jar production-boot/production-boot.jar goal0037/production-boot.jar; do
          if [[ -s "${perf_root}/${rel}" ]]; then BOOT_JAR_RESOLVED="${perf_root}/${rel}"; break 2; fi
        done
      done
    fi
    if [[ -n "${BOOT_JAR_RESOLVED}" ]]; then export GHC_JVM_PRODUCTION_BOOT_JAR="${BOOT_JAR_RESOLVED}"; fi
    # Production packager inputs (JvmProductionJarInputs), resolved
    # exactly as nofib.sh: explicit env wins (absolutized, validated
    # as-is, never substituted); unset vars are discovered from a
    # complete production-stage/ tree (rts-classes/,
    # deps/bcprov-jdk18on-1.83.jar, nativedir/, licenses/), then the
    # per-var staged fallbacks.
    perf_first_file() {
      local cand
      for cand in "$@"; do
        if [[ -f "${cand}" ]]; then printf '%s\n' "${cand}"; return 0; fi
      done
      return 1
    }
    perf_first_dir_with_file() {
      local marker="$1" cand; shift
      for cand in "$@"; do
        if [[ -f "${cand}/${marker}" ]]; then printf '%s\n' "${cand}"; return 0; fi
      done
      return 1
    }
    perf_first_existing_dir() {
      local cand
      for cand in "$@"; do
        if [[ -d "${cand}" ]]; then printf '%s\n' "${cand}"; return 0; fi
      done
      return 1
    }
    PERF_PROD_STAGE=""
    for perf_root in "${PERF_BUILD_ROOTS[@]}"; do
      perf_stage="${perf_root}/production-stage"
      if [[ -s "${perf_stage}/rts-classes/ghcjvm/rts/JarMain.class" \
         && -s "${perf_stage}/deps/bcprov-jdk18on-1.83.jar" \
         && -f "${perf_stage}/nativedir/native.json" \
         && -d "${perf_stage}/licenses" \
         && -n "$(find "${perf_stage}/licenses" -type f -print 2>/dev/null | head -n 1)" ]]; then
        PERF_PROD_STAGE="${perf_stage}"
        break
      fi
    done
    if [[ -n "${GHC_JVM_RTS_CLASSES:-}" ]]; then
      PERF_RTS_RESOLVED="$(perf_absolute_path "${GHC_JVM_RTS_CLASSES}")"
    elif [[ -n "${PERF_PROD_STAGE}" ]]; then
      PERF_RTS_RESOLVED="${PERF_PROD_STAGE}/rts-classes"
    else
      perf_cands=()
      for perf_root in "${PERF_BUILD_ROOTS[@]}"; do
        perf_cands+=("${perf_root}/production-stage/rts-classes" "${perf_root}/jvm/rts" "${perf_root}/jvm/rts-classes")
      done
      PERF_RTS_RESOLVED="$(perf_first_dir_with_file "ghcjvm/rts/JarMain.class" "${perf_cands[@]}" || true)"
    fi
    if [[ -n "${GHC_JVM_BCPROV_JAR:-}" ]]; then
      PERF_BC_RESOLVED="$(perf_absolute_path "${GHC_JVM_BCPROV_JAR}")"
    elif [[ -n "${PERF_PROD_STAGE}" ]]; then
      PERF_BC_RESOLVED="${PERF_PROD_STAGE}/deps/bcprov-jdk18on-1.83.jar"
    else
      perf_cands=("${REPO}/deps/bcprov-jdk18on-1.83.jar")
      for perf_root in "${PERF_BUILD_ROOTS[@]}"; do
        perf_cands+=("${perf_root}/production-stage/deps/bcprov-jdk18on-1.83.jar" "${perf_root}/deps/bcprov-jdk18on-1.83.jar")
      done
      PERF_BC_RESOLVED="$(perf_first_file "${perf_cands[@]}" || true)"
    fi
    if [[ -n "${GHC_JVM_NATIVE_DIR:-}" ]]; then
      PERF_NATIVE_RESOLVED="$(perf_absolute_path "${GHC_JVM_NATIVE_DIR}")"
    elif [[ -n "${PERF_PROD_STAGE}" ]]; then
      PERF_NATIVE_RESOLVED="${PERF_PROD_STAGE}/nativedir"
    else
      perf_cands=()
      for perf_root in "${PERF_BUILD_ROOTS[@]}"; do
        perf_cands+=("${perf_root}/production-stage/nativedir" "${perf_root}/demo-stage/nativedir" "${perf_root}/jar-hello-stage/nativedir")
      done
      PERF_NATIVE_RESOLVED="$(perf_first_dir_with_file "native.json" "${perf_cands[@]}" || true)"
    fi
    if [[ -n "${GHC_JVM_LICENSES_DIR:-}" ]]; then
      PERF_LICENSES_RESOLVED="$(perf_absolute_path "${GHC_JVM_LICENSES_DIR}")"
    elif [[ -n "${PERF_PROD_STAGE}" ]]; then
      PERF_LICENSES_RESOLVED="${PERF_PROD_STAGE}/licenses"
    else
      perf_cands=()
      for perf_root in "${PERF_BUILD_ROOTS[@]}"; do
        perf_cands+=("${perf_root}/production-stage/licenses" "${perf_root}/demo-stage/licenses" "${perf_root}/jar-hello-stage/licenses")
      done
      PERF_LICENSES_RESOLVED="$(perf_first_existing_dir "${perf_cands[@]}" || true)"
    fi
    if [[ -n "${PERF_RTS_RESOLVED}" ]]; then export GHC_JVM_RTS_CLASSES="${PERF_RTS_RESOLVED}"; fi
    if [[ -n "${PERF_BC_RESOLVED}" ]]; then export GHC_JVM_BCPROV_JAR="${PERF_BC_RESOLVED}"; fi
    if [[ -n "${PERF_NATIVE_RESOLVED}" ]]; then export GHC_JVM_NATIVE_DIR="${PERF_NATIVE_RESOLVED}"; fi
    if [[ -n "${PERF_LICENSES_RESOLVED}" ]]; then export GHC_JVM_LICENSES_DIR="${PERF_LICENSES_RESOLVED}"; fi
    # Dry-run prints the resolved set and never refuses on it
    # (preserved); actual runs refuse a missing/stale exe, boot jar,
    # or incomplete packager-input set before any runner work.
    if [[ "${DRY_RUN}" != "1" ]]; then
      [[ -n "${EXE_GHC_BIN}" && -x "${EXE_GHC_BIN}" ]] \
        || entry_fail "exe-ghc production lane but stage1 exe:ghc is not executable (EXE_GHC_BIN='${EXE_GHC_BIN}'; set GHC_JVM_EXE_GHC/GHC_JVM_EXE or build .build/goal0037/stage1/ghc); refusing JVM production lane"
      [[ -n "${BOOT_JAR_RESOLVED}" && -s "${BOOT_JAR_RESOLVED}" && -r "${BOOT_JAR_RESOLVED}" ]] \
        || entry_fail "GHC_JVM_PRODUCTION_BOOT_JAR='${BOOT_JAR_RESOLVED:-}' is not a readable non-empty file and no staged production boot jar exists under ${PERF_BUILD_ROOTS[*]}; refusing exe-ghc production lane (export GHC_JVM_PRODUCTION_BOOT_JAR=<production boot jar>)"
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
      entry_check_artifact_fresh "${PERF_RTS_RESOLVED}/ghcjvm/rts/JarMain.class" "RTS classes" "${REPO}/jvm/rts/src"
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
