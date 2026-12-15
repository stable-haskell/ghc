#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Thin nofib entrypoint (INV-QUAL-008): one wrapper, zero dropped flags.
#
# Usage: nofib.sh <variant>@<gitrev> [fast|norm|slow] [--dry-run] [--out FILE]
#          [--allow-dirty] [--allow-no-git] [--use-exe-ghc]
#          [--backend-driver exe-ghc|java-compiler] [--legacy-java-compiler]
#          [-- <extra ...>]
#
# JVM variants (temurin, temurin-jar, graal, graal-jar) run through
# scripts/run_nofib.py --speed <speed> --jvm {temurin|graal} and compile
# through the unified exe:ghc production door by default (Goal 0037);
# the legacy warm Java batch driver runs only when explicitly
# requested (--legacy-java-compiler / --backend-driver java-compiler /
# GHC_JVM_BACKEND_DRIVER=java-compiler / GHC_JVM_USE_EXE_GHC=0).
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
usage: nofib.sh <variant>@<gitrev> [fast|norm|slow] [--dry-run] [--out FILE] [--allow-dirty] [--allow-no-git] [--use-exe-ghc] [--backend-driver exe-ghc|java-compiler] [--legacy-java-compiler] [-- <extra runner args...>]
  variant: temurin | temurin-jar | graal | graal-jar | llvm | llvm-pb | wasmgc | clr | clr-net10
  speed:   fast (default) | norm | slow
  JVM compile route defaults to exe-ghc production (stage1/ghc +
  GHC_JVM_PRODUCTION_BOOT_JAR + the four JvmProductionJarInputs vars,
  resolved as in pixel.sh / production-stage, fail-closed on actual
  runs). Before the first benchmark the runner combines the checked
  boot JAR with the matching testsuite library closure. It uses retained
  boot documents from GHC_JVM_BOOT_DOCS_DIR or captures them from the
  pinned sources. The combined JAR is private to the campaign.
EOF
  exit 2
}

SPEC="" SPEED="fast" DRY_RUN=0 OUT_FILE="" ALLOW_DIRTY=0 ALLOW_NO_GIT=0 SEEN_DASHDASH=0 USE_EXE_GHC=0
BACKEND_DRIVER_FLAG="" LEGACY_JAVA_COMPILER=0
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
    --legacy-java-compiler | --no-use-exe-ghc) LEGACY_JAVA_COMPILER=1 ;;
    --backend-driver) BACKEND_DRIVER_FLAG="__want_value__" ;;
    --backend-driver=*) BACKEND_DRIVER_FLAG="${arg#--backend-driver=}" ;;
    --) SEEN_DASHDASH=1 ;;
    --help | -h) nofib_usage ;;
    --*)
      printf 'error: unknown flag %s\n' "${arg}" >&2
      nofib_usage
      ;;
    *)
      if [[ "${BACKEND_DRIVER_FLAG}" == "__want_value__" ]]; then
        BACKEND_DRIVER_FLAG="${arg}"
      elif [[ "${OUT_FILE}" == "__want_value__" ]]; then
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
[[ "${BACKEND_DRIVER_FLAG}" != "__want_value__" ]] || entry_fail "--backend-driver needs a value"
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

# Backend driver (Goal 0037 production default, mirroring pixel.sh):
# flag > $GHC_JVM_BACKEND_DRIVER > $GHC_JVM_USE_EXE_GHC > default
# exe-ghc for JVM variants. Legacy java-compiler runs only when
# explicitly requested; conflicting requests fail closed.
BACKEND_DRIVER="${BACKEND_DRIVER_FLAG}"
if [[ -z "${BACKEND_DRIVER}" ]]; then BACKEND_DRIVER="${GHC_JVM_BACKEND_DRIVER:-}"; fi
if [[ "${LEGACY_JAVA_COMPILER}" == "1" && "${USE_EXE_GHC}" == "1" ]]; then
  entry_fail "--legacy-java-compiler conflicts with --use-exe-ghc"
fi
if [[ -n "${BACKEND_DRIVER}" ]]; then
  case "${BACKEND_DRIVER}" in
    exe-ghc | java-compiler) ;;
    *) entry_fail "unknown backend-driver '${BACKEND_DRIVER}' (want exe-ghc|java-compiler)" ;;
  esac
  if [[ "${BACKEND_DRIVER}" == "exe-ghc" && "${LEGACY_JAVA_COMPILER}" == "1" ]]; then
    entry_fail "--backend-driver exe-ghc conflicts with --legacy-java-compiler"
  fi
  if [[ "${BACKEND_DRIVER}" == "java-compiler" && "${USE_EXE_GHC}" == "1" ]]; then
    entry_fail "--backend-driver java-compiler conflicts with --use-exe-ghc"
  fi
fi
if [[ -z "${BACKEND_DRIVER}" ]]; then
  if [[ "${LEGACY_JAVA_COMPILER}" == "1" ]]; then
    BACKEND_DRIVER="java-compiler"
  elif [[ "${USE_EXE_GHC}" == "1" || "${GHC_JVM_USE_EXE_GHC:-}" == "1" ]]; then
    BACKEND_DRIVER="exe-ghc"
  elif [[ -n "${GHC_JVM_USE_EXE_GHC:-}" && "${GHC_JVM_USE_EXE_GHC}" != "0" && "${GHC_JVM_USE_EXE_GHC}" != "1" ]]; then
    entry_fail "GHC_JVM_USE_EXE_GHC='${GHC_JVM_USE_EXE_GHC}' must be '1' or '0'"
  elif [[ "${GHC_JVM_USE_EXE_GHC:-}" == "0" ]]; then
    BACKEND_DRIVER="java-compiler"
  elif [[ -n "${JVM_FLAVOR}" ]]; then
    BACKEND_DRIVER="exe-ghc"
  fi
fi

# Unified exe:ghc leg (Goal 0037 production default): discovery is the
# shared entry_resolve_production_assets (stage1/ghc + production boot
# jar + the four JvmProductionJarInputs vars, as in perf-wave.sh);
# fail-closed validation stays wrapper-local below. No legacy fallback.
if [[ -n "${JVM_FLAVOR}" && "${BACKEND_DRIVER}" == "exe-ghc" ]]; then
  export GHC_JVM_USE_EXE_GHC=1
  export GHC_JVM_BACKEND_DRIVER="exe-ghc"
  entry_resolve_production_assets "${REPO}"
  EXE_GHC_BIN="${ENTRY_PROD_EXE_GHC}"
  BOOT_JAR_RESOLVED="${ENTRY_PROD_BOOT_JAR}"
  NOFIB_RTS_RESOLVED="${ENTRY_PROD_RTS_CLASSES}"
  NOFIB_BC_RESOLVED="${ENTRY_PROD_BCPROV_JAR}"
  NOFIB_NATIVE_RESOLVED="${ENTRY_PROD_NATIVE_DIR}"
  NOFIB_LICENSES_RESOLVED="${ENTRY_PROD_LICENSES_DIR}"
  [[ -n "${EXE_GHC_BIN}" && -x "${EXE_GHC_BIN}" ]] \
    || entry_fail "backend-driver=exe-ghc but stage1 exe:ghc is not executable (set GHC_JVM_EXE_GHC/GHC_JVM_EXE or build .build/goal0037/stage1/ghc); refusing JVM production lane"
  export GHC_JVM_PRODUCTION_BOOT_JAR="${BOOT_JAR_RESOLVED}"
  [[ -n "${BOOT_JAR_RESOLVED}" && -s "${BOOT_JAR_RESOLVED}" && -r "${BOOT_JAR_RESOLVED}" ]] \
    || entry_fail "GHC_JVM_PRODUCTION_BOOT_JAR='${BOOT_JAR_RESOLVED:-}' is not a readable non-empty file and no staged production boot jar exists under ${ENTRY_PROD_BUILD_ROOTS}; refusing exe-ghc production lane (export GHC_JVM_PRODUCTION_BOOT_JAR=<production boot jar>)"
  # Production packager inputs (the four JvmProductionJarInputs vars)
  # were resolved and exported by entry_resolve_production_assets
  # above. Dry-run prints the resolved set and never refuses on it
  # (preserved); actual runs refuse incomplete/invalid sets and
  # stale artifacts here, before JDK/runner work.
  if [[ "${DRY_RUN}" != "1" ]]; then
    NOFIB_MISSING=""
    if ! [[ -s "${NOFIB_RTS_RESOLVED}/ghcjvm/rts/JarMain.class" ]]; then NOFIB_MISSING="${NOFIB_MISSING} GHC_JVM_RTS_CLASSES"; fi
    if ! [[ -s "${NOFIB_BC_RESOLVED}" && -r "${NOFIB_BC_RESOLVED}" ]]; then NOFIB_MISSING="${NOFIB_MISSING} GHC_JVM_BCPROV_JAR"; fi
    if ! [[ -f "${NOFIB_NATIVE_RESOLVED}/native.json" ]]; then NOFIB_MISSING="${NOFIB_MISSING} GHC_JVM_NATIVE_DIR"; fi
    if ! [[ -d "${NOFIB_LICENSES_RESOLVED}" && -n "$(find "${NOFIB_LICENSES_RESOLVED}" -type f -print 2>/dev/null | head -n 1)" ]]; then NOFIB_MISSING="${NOFIB_MISSING} GHC_JVM_LICENSES_DIR"; fi
    if [[ -n "${NOFIB_MISSING}" ]]; then
      entry_fail "incomplete exe-ghc production asset set (missing/invalid:${NOFIB_MISSING}); resolved RTS_CLASSES='${NOFIB_RTS_RESOLVED}' BCPROV_JAR='${NOFIB_BC_RESOLVED}' NATIVE_DIR='${NOFIB_NATIVE_RESOLVED}' LICENSES_DIR='${NOFIB_LICENSES_RESOLVED}'; run scripts/prepare_production_assets.sh or export the four GHC_JVM_* production vars; refusing exe-ghc production lane"
    fi
    entry_check_stage1_exe_fresh "${EXE_GHC_BIN}"
    entry_check_artifact_fresh "${BOOT_JAR_RESOLVED}" "production boot jar" "${REPO}/jvm/rts/src"
    entry_check_link_schema_fresh "${BOOT_JAR_RESOLVED}"
    entry_check_artifact_fresh "${NOFIB_RTS_RESOLVED}/ghcjvm/rts/JarMain.class" "RTS classes" "${REPO}/jvm/rts/src"
    # Installed harness boot-jar preflight (INV-COMP-008): after the
    # freshness refusals above (unchanged messages/order), refuse a
    # stale v2-era boot jar before JDK/runner work, with every
    # .link.json pinned to ghc-jvm-link schema 3. Non-dry only, as
    # the block above (dry-run semantics unchanged).
    entry_validate_installed_boot_jar "${BOOT_JAR_RESOLVED}"
    entry_validate_production_boot_receipt "${BOOT_JAR_RESOLVED}" "${EXE_GHC_BIN}"
  fi
elif [[ -n "${JVM_FLAVOR}" ]]; then
  export GHC_JVM_USE_EXE_GHC=0
  export GHC_JVM_BACKEND_DRIVER="java-compiler"
fi

CMD=()
if [[ -n "${JVM_FLAVOR}" ]]; then
  JAVA_HOME_RESOLVED="$(entry_resolve_jdk "${JVM_FLAVOR}")"
  export JAVA_HOME="${JAVA_HOME_RESOLVED}"
  # The legacy boot-archive receipt binds only the legacy lane; the
  # production lane carries its own shipped assets (above) and must
  # not be gated on (or refreshed from) the legacy distribution.
  if [[ "${BACKEND_DRIVER}" != "exe-ghc" ]]; then
    entry_check_jvm_build_fresh >/dev/null
  fi
  CMD=(python3 "${RUN_NOFIB}" --speed "${SPEED}" --jvm "${JVM_FLAVOR}"
    --java "${JAVA_HOME_RESOLVED}/bin/java" --out "${OUT_FILE}")
  if [[ "${BACKEND_DRIVER}" == "exe-ghc" ]]; then
    CMD+=(--use-exe-ghc)
  else
    CMD+=(--legacy-java-compiler)
  fi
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
BACKEND_DRIVER=${BACKEND_DRIVER:-}
GHC_JVM_USE_EXE_GHC=${GHC_JVM_USE_EXE_GHC:-} GHC_JVM_EXE_GHC=${GHC_JVM_EXE_GHC:-} GHC_JVM_EXE=${GHC_JVM_EXE:-} GHC_JVM_PRODUCTION_BOOT_JAR=${GHC_JVM_PRODUCTION_BOOT_JAR:-}
GHC_JVM_RTS_CLASSES=${GHC_JVM_RTS_CLASSES:-} GHC_JVM_BCPROV_JAR=${GHC_JVM_BCPROV_JAR:-} GHC_JVM_NATIVE_DIR=${GHC_JVM_NATIVE_DIR:-} GHC_JVM_LICENSES_DIR=${GHC_JVM_LICENSES_DIR:-}
CMD: ${CMD[*]}
EOF
  exit 0
fi

mkdir -p "$(dirname "${OUT_FILE}")"
exec "${CMD[@]}"
