#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Thin testsuite entrypoint (INV-QUAL-008): one wrapper, zero dropped flags.
#
# Usage: pixel.sh <variant>@<gitrev> <way> [--dry-run] [--out-dir DIR]
#          [--allow-dirty] [--allow-no-git] [--ghc-pkg PATH]
#          [--backend-driver exe-ghc|java-compiler] [-- <extra runtests args...>]
#
# Variants: stock, stock-stable-ghc, temurin-jar, graal-jar,
# ghc-ng-ncg, ghc-ng-llvm. Each maps 1:1 onto
# run_upstream_runtests.py --target. `clr`/`wasmgc` are refused
# cleanly: the testsuite runner's validate_variant_target accepts only
# the 8 canonical variant keys plus the legacy matrix labels
# (stock-ghc-oracle, jvm, jvm-temurin, jvm-graal); CLR/WasmGC lanes run
# through the dedicated multibackend seams (see scripts/nofib.sh),
# never through runtests.py.
set -euo pipefail

ENTRYPOINT_SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=scripts/_entrypoint_common.sh
source "${ENTRYPOINT_SCRIPT_DIR}/_entrypoint_common.sh"

PIXEL_VARIANTS="stock stock-stable-ghc temurin-jar graal-jar ghc-ng-ncg ghc-ng-llvm"
PIXEL_WAYS="normal optasm optllvm O1 opt O2 prof profasm profthreaded threaded1 threaded2 threaded2_O2 ghci ghci-opt -O -O1"

pixel_usage() {
  cat >&2 <<'EOF'
usage: pixel.sh <variant>@<gitrev> <way> [--dry-run] [--out-dir DIR] [--allow-dirty] [--allow-no-git] [--ghc-pkg PATH] [--backend-driver exe-ghc|java-compiler] [-- <extra runtests args...>]
  variant: stock | stock-stable-ghc | temurin-jar | graal-jar | ghc-ng-ncg | ghc-ng-llvm
  way:     normal | optasm | optllvm | opt | O1 | O2 | prof | profasm | profthreaded | threaded1 | threaded2 | threaded2_O2 | ghci | ghci-opt
  backend-driver: exe-ghc (stage1 exe:ghc in-process, default when it resolves) | java-compiler (legacy jvm/compiler, only when requested); env GHC_JVM_BACKEND_DRIVER / GHC_JVM_USE_EXE_GHC=1, exe at $GHC_JVM_EXE
EOF
  exit 2
}

SPEC="" WAY="" DRY_RUN=0 OUT_DIR="" ALLOW_DIRTY=0 ALLOW_NO_GIT=0 ghc_pkg_flag="" ghc_pkg_explicit=0 SEEN_DASHDASH=0 backend_driver_flag=""
EXTRA=()
for arg in "$@"; do
  if [[ "${SEEN_DASHDASH}" == "1" ]]; then
    EXTRA+=("${arg}")
    continue
  fi
  case "${arg}" in
    --dry-run) DRY_RUN=1 ;;
    --out-dir) OUT_DIR="__want_value__" ;;
    --allow-dirty) ALLOW_DIRTY=1 ;;
    --allow-no-git) ALLOW_NO_GIT=1 ;;
    --ghc-pkg) ghc_pkg_flag="__want_value__"; ghc_pkg_explicit=1 ;;
    --backend-driver) backend_driver_flag="__want_value__" ;;
    --backend-driver=*) backend_driver_flag="${arg#--backend-driver=}" ;;
    --) SEEN_DASHDASH=1 ;;
    --help | -h) pixel_usage ;;
    --*)
      printf 'error: unknown flag %s\n' "${arg}" >&2
      pixel_usage
      ;;
    *)
      if [[ "${OUT_DIR}" == "__want_value__" ]]; then
        OUT_DIR="${arg}"
      elif [[ "${ghc_pkg_flag}" == "__want_value__" ]]; then
        ghc_pkg_flag="${arg}"
      elif [[ "${backend_driver_flag}" == "__want_value__" ]]; then
        backend_driver_flag="${arg}"
      elif [[ -z "${SPEC}" ]]; then
        SPEC="${arg}"
      elif [[ -z "${WAY}" ]]; then
        WAY="${arg}"
      else
        printf 'error: unexpected argument %s\n' "${arg}" >&2
        pixel_usage
      fi
      ;;
  esac
done
[[ -n "${SPEC}" && -n "${WAY}" ]] || pixel_usage
[[ "${OUT_DIR}" != "__want_value__" ]] || entry_fail "--out-dir needs a value"
[[ "${ghc_pkg_flag}" != "__want_value__" ]] || entry_fail "--ghc-pkg needs a value"
[[ "${backend_driver_flag}" != "__want_value__" ]] || entry_fail "--backend-driver needs a value"

VARIANT=""; REV=""
while IFS= read -r line; do
  if [[ -z "${VARIANT}" ]]; then VARIANT="${line}"; else REV="${line}"; fi
done < <(entry_split_at_rev "${SPEC}")

case " ${PIXEL_VARIANTS} " in
  *" ${VARIANT} "*) ;;
  *)
    case "${VARIANT}" in
      clr | wasmgc)
        entry_fail "variant '${VARIANT}' has no runtests.py seam: validate_variant_target accepts only the canonical keys (${PIXEL_VARIANTS}) plus legacy labels; run CLR/WasmGC lanes via scripts/nofib.sh (multibackend backend clr-net10|wasmgc)"
        ;;
      *) entry_fail "unknown variant '${VARIANT}' (want one of: ${PIXEL_VARIANTS})" ;;
    esac
    ;;
esac

NORM_WAY="${WAY}"
case "${WAY}" in
  -O | -O1 | O1) NORM_WAY="opt" ;;
esac
case " ${PIXEL_WAYS} " in
  *" ${WAY} "*) ;;
  *) entry_fail "unknown way '${WAY}' (want one of: normal optasm optllvm opt O1 O2 prof profasm profthreaded threaded1 threaded2 threaded2_O2 ghci ghci-opt)" ;;
esac

# Backend driver (w298 cutover): flag > $GHC_JVM_BACKEND_DRIVER >
# $GHC_JVM_USE_EXE_GHC=1 > default (exe-ghc when stage1 resolves, else
# legacy java-compiler). Validate the requested value fail-closed,
# before any disk/git/toolchain preflight spends minutes.
BACKEND_DRIVER="${backend_driver_flag}"
if [[ -z "${BACKEND_DRIVER}" ]]; then BACKEND_DRIVER="${GHC_JVM_BACKEND_DRIVER:-}"; fi
if [[ -z "${BACKEND_DRIVER}" && "${GHC_JVM_USE_EXE_GHC:-}" == "1" ]]; then BACKEND_DRIVER="exe-ghc"; fi
if [[ -n "${BACKEND_DRIVER}" ]]; then
  case "${BACKEND_DRIVER}" in
    exe-ghc | java-compiler) ;;
    *) entry_fail "unknown backend-driver '${BACKEND_DRIVER}' (want exe-ghc|java-compiler)" ;;
  esac
fi

REPO="$(entry_repo_root)"
RUNNER="${REPO}/scripts/run_upstream_runtests.py"
[[ -f "${RUNNER}" ]] || entry_fail "missing runner ${RUNNER}"

# ---- Early fail-closed preflight (BEFORE any build/runner work) ----
entry_check_disk_min_gb 30 "." "/tmp"
entry_check_git_rev "${REV}" "${ALLOW_NO_GIT}" "${ALLOW_DIRTY}"
ghc_src_dir="$(entry_check_ghc_src)"

TEST_HC="${TEST_HC:-}"
[[ -n "${TEST_HC}" ]] || entry_fail "TEST_HC is unset (export TEST_HC=<compiler under test>)"
[[ -x "${TEST_HC}" ]] || entry_fail "TEST_HC='${TEST_HC}' is missing or not executable"
ghc_pkg_bin="$(entry_check_ghc_pkg "${TEST_HC}" "${ghc_pkg_flag}")"
MAKE_BIN="$(entry_resolve_make)"

# Finalize the backend driver against the stage1 binary: an explicitly
# requested exe-ghc with no resolvable binary fails closed here (never
# a silent legacy fallback); the unrequested default picks exe-ghc only
# when the binary is present, else the legacy java-compiler lane.
GHC_JVM_EXE_RESOLVED="${GHC_JVM_EXE:-${REPO}/.build/goal0037/stage1/ghc}"
if [[ -z "${BACKEND_DRIVER}" ]]; then
  if [[ -x "${GHC_JVM_EXE_RESOLVED}" ]]; then BACKEND_DRIVER="exe-ghc"; else BACKEND_DRIVER="java-compiler"; fi
fi
if [[ "${BACKEND_DRIVER}" == "exe-ghc" ]]; then
  [[ -x "${GHC_JVM_EXE_RESOLVED}" ]] || entry_fail "backend-driver=exe-ghc but stage1 exe:ghc is not executable: ${GHC_JVM_EXE_RESOLVED} (set GHC_JVM_EXE or build .build/goal0037/stage1/ghc)"
  export GHC_JVM_EXE="${GHC_JVM_EXE_RESOLVED}"
  export GHC_JVM_USE_EXE_GHC=1
else
  export GHC_JVM_USE_EXE_GHC=0
fi
export GHC_JVM_BACKEND_DRIVER="${BACKEND_DRIVER}"

case "${VARIANT}" in
  temurin-jar) JDK_FLAVOR="temurin" ;;
  graal-jar) JDK_FLAVOR="graal" ;;
  *) JDK_FLAVOR="" ;;
esac
if [[ -n "${JDK_FLAVOR}" ]]; then
  JAVA_HOME_RESOLVED="$(entry_resolve_jdk "${JDK_FLAVOR}")"
  export JAVA_HOME="${JAVA_HOME_RESOLVED}"
  entry_check_jvm_build_fresh >/dev/null
fi

# Seatbelt profiles: required on jar lanes (the target wrapper refuses
# without them); validated when set on native lanes.
if [[ "${VARIANT}" == *-jar ]]; then
  COMPILER_PROFILE="$(entry_ensure_profile GHC_JVM_TEST_COMPILER_PROFILE)"
  RUNTIME_PROFILE="$(entry_ensure_profile GHC_JVM_TEST_RUNTIME_PROFILE)"
  export GHC_JVM_TEST_COMPILER_PROFILE="${COMPILER_PROFILE}"
  export GHC_JVM_TEST_RUNTIME_PROFILE="${RUNTIME_PROFILE}"
else
  if [[ -n "${GHC_JVM_TEST_COMPILER_PROFILE:-}" ]]; then
    entry_ensure_profile GHC_JVM_TEST_COMPILER_PROFILE >/dev/null
  fi
  if [[ -n "${GHC_JVM_TEST_RUNTIME_PROFILE:-}" ]]; then
    entry_ensure_profile GHC_JVM_TEST_RUNTIME_PROFILE >/dev/null
  fi
fi

export GHC_JVM_NATIVE_PLAN_LEASED=1
export GHC_SRC="${ghc_src_dir}"
# An explicit --ghc-pkg is the user's deliberate selection: export it so
# every downstream consumer (runner, make recipes) shares it. An
# auto-resolved path instead travels via --ghc-pkg only and is never
# exported: exporting it as $GHC_PKG would make the runner treat an
# auto-resolution as a deliberate selection and skip the oracle-split
# ghc_pkg_wrapper pin (ghc-pkg: cannot find package ghc-bignum).
if [[ "${ghc_pkg_explicit}" == "1" ]]; then
  export GHC_PKG="${ghc_pkg_bin}"
  ghc_pkg_provenance="explicit flag (exported)"
else
  unset GHC_PKG || true
  ghc_pkg_provenance="auto-resolved (via --ghc-pkg only, not exported)"
fi
export TEST_HC
export MAKE="${MAKE_BIN}"
if [[ -n "${GHC_JVM_DEMO_CMD:-}" ]]; then
  export GHC_JVM_DEMO_CMD
fi

if [[ "${VARIANT}" == "stock-stable-ghc" ]]; then
  unset out NIX_BUILD_TOP || true
fi

if [[ -z "${OUT_DIR}" ]]; then
  OUT_DIR="${REPO}/pixel-out/${VARIANT}"
fi

PIN_SHA="$(git rev-parse --short=9 HEAD 2>/dev/null || true)"
HAS_COMMIT_ARG=0
HAS_PERF_FLAG=0
if [[ "${#EXTRA[@]}" -gt 0 ]]; then
  for extra_arg in "${EXTRA[@]}"; do
    case "${extra_arg}" in
      --commit | --commit=*) HAS_COMMIT_ARG=1 ;;
      --skip-perf-tests | --metrics-file | --metrics-file=*) HAS_PERF_FLAG=1 ;;
    esac
  done
fi

BASE_ARGS=(--ghc-src "${ghc_src_dir}" --hc "${TEST_HC}" --ghc-pkg "${ghc_pkg_bin}"
  --target "${VARIANT}" --way "${NORM_WAY}"
  --junit "${OUT_DIR}/junit.xml" --summary-file "${OUT_DIR}/summary.txt")
if [[ -n "${PIN_SHA}" && "${HAS_COMMIT_ARG}" == "0" ]]; then
  BASE_ARGS+=(--commit "${PIN_SHA}")
fi
if [[ "${HAS_PERF_FLAG}" == "0" ]]; then
  BASE_ARGS+=(--skip-perf-tests)
fi

PREFLIGHT_ARGS=("${BASE_ARGS[@]}")
if [[ "${#EXTRA[@]}" -gt 0 ]]; then
  for extra_arg in "${EXTRA[@]}"; do
    if [[ "${extra_arg}" == "--allow-foreign-testsuite" ]]; then
      PREFLIGHT_ARGS+=("--allow-foreign-testsuite")
    fi
  done
fi

# Clean arith001 preflight through the real runner: validates the full
# TEST_HC/GHC_PKG/toolchain/setup chain without executing runtests.py.
entry_log "preflight: ${RUNNER} --target ${VARIANT} --way ${NORM_WAY} --only arith001 --dry-run (${PREFLIGHT_ARGS[*]})"
python3 "${RUNNER}" "${PREFLIGHT_ARGS[@]}" --only arith001 --dry-run

FINAL_ARGS=("${BASE_ARGS[@]}")
if [[ "${#EXTRA[@]}" -gt 0 ]]; then
  FINAL_ARGS+=("${EXTRA[@]}")
fi

if [[ "${DRY_RUN}" == "1" ]]; then
  cat <<EOF
=== pixel.sh dry-run (nothing executed beyond the arith001 preflight) ===
variant: ${VARIANT}
way: ${NORM_WAY} (requested: ${WAY})
PIN_SHA: $(git rev-parse HEAD 2>/dev/null || printf 'no-git')
GHC_SRC=${ghc_src_dir}
TEST_HC=${TEST_HC}
GHC_PKG=${ghc_pkg_bin} [${ghc_pkg_provenance}]
MAKE=${MAKE_BIN}
JAVA_HOME=${JAVA_HOME:-}
GHC_JVM_TEST_COMPILER_PROFILE=${GHC_JVM_TEST_COMPILER_PROFILE:-}
GHC_JVM_TEST_RUNTIME_PROFILE=${GHC_JVM_TEST_RUNTIME_PROFILE:-}
GHC_JVM_NATIVE_PLAN_LEASED=1
GHC_JVM_DEMO_CMD=${GHC_JVM_DEMO_CMD:-}
GHC_JVM_BACKEND_DRIVER=${BACKEND_DRIVER}
GHC_JVM_USE_EXE_GHC=${GHC_JVM_USE_EXE_GHC}
GHC_JVM_EXE=${GHC_JVM_EXE:-${GHC_JVM_EXE_RESOLVED}}
CMD: python3 ${RUNNER} ${FINAL_ARGS[*]}
EOF
  exit 0
fi

# Jar lanes link test programs against the pre-exported library
# closure (`.build/testsuite-closure`: containers/bytestring/text/...,
# plus the System.Mem unit): a clean checkout carries no
# documents, and no other pixel step builds them (run_nofib.py is the
# only other ensure_testsuite_closure caller; refresh_boot_archive.py
# only stamps a present dir). Materialize them here so clean
# darwin-4 checkouts stop refusing reachable bindings as "not in the
# program" (T21141 performGC, T15696_3 $fShowSet1). Zero-cost no-op
# when every document is already present; on hosts without the pinned
# toolchain the builder no-ops the same way. No new flags: jar lanes
# always need the closure, stock lanes never do.
if [[ "${VARIANT}" == *-jar ]]; then
  entry_log "closure: python3 scripts/build_testsuite_closure.py --backend-driver ${BACKEND_DRIVER}"
  python3 "${REPO}/scripts/build_testsuite_closure.py" --backend-driver "${BACKEND_DRIVER}"
  # Prebuilt library closure: compile `.build/testsuite-closure/*.jstg.json`
  # once per compiler+RTS digest into `closure-archive.jar`, then opt the
  # testsuite link lane into it. The helper no-ops (exit 0, no jar) when the
  # closure is empty or the installed toolchain is absent, so clean checkouts
  # keep the driver's legacy behaviour; a present-but-broken toolchain fails
  # here instead of refusing reachable bindings as "not in the program".
  # No new flags: jar lanes always take the closure, stock lanes never do.
  entry_log "closure: python3 scripts/build_testsuite_closure_jar.py --backend-driver ${BACKEND_DRIVER}"
  python3 "${REPO}/scripts/build_testsuite_closure_jar.py" --backend-driver "${BACKEND_DRIVER}"
  if [[ -f "${REPO}/.build/testsuite-closure/closure-archive.jar" ]]; then
    export GHC_JVM_EXTRA_CLOSURE_DOCS_DIR="${REPO}/.build/testsuite-closure"
    export GHC_JVM_EXTRA_CLOSURE_JAR="${REPO}/.build/testsuite-closure/closure-archive.jar"
  fi
fi

mkdir -p "${OUT_DIR}"
exec python3 "${RUNNER}" "${FINAL_ARGS[@]}"
