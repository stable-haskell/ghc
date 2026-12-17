#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Thin testsuite entrypoint (INV-QUAL-008): one wrapper, zero dropped flags.
#
# Usage: pixel.sh <variant>@<gitrev> <way> [--dry-run] [--out-dir DIR]
#          [--allow-dirty] [--allow-no-git] [--ghc-pkg PATH]
#          [--backend-driver exe-ghc|java-compiler] [-- <extra runtests args...>]
#          (jar lanes: only exe-ghc; explicit java-compiler is retired
#          and refused immediately -- see the backend-driver block)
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
  backend-driver: exe-ghc (stage1 exe:ghc in-process; temurin-jar/graal-jar default to it and refuse any explicit legacy java-compiler selection immediately) | java-compiler (legacy jvm/compiler, retired on jar lanes, preserved only outside jar lanes when explicitly requested); env GHC_JVM_BACKEND_DRIVER / GHC_JVM_USE_EXE_GHC=1, exe at $GHC_JVM_EXE (fallback $GHC_JVM_EXE_GHC)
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

pixel_absolute_path() {
  local p="$1"
  case "${p}" in
    /*) printf '%s\n' "${p}" ;;
    *) printf '%s/%s\n' "${PWD}" "${p}" ;;
  esac
}

pixel_first_file() {
  local cand
  for cand in "$@"; do
    if [[ -f "${cand}" ]]; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  return 1
}

pixel_first_existing_dir() {
  local cand
  for cand in "$@"; do
    if [[ -d "${cand}" ]]; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  return 1
}

pixel_first_dir_with_file() {
  local marker="$1"
  shift
  local cand
  for cand in "$@"; do
    if [[ -f "${cand}/${marker}" ]]; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  return 1
}

pixel_dir_nonempty() {
  [[ -d "$1" ]] && [[ -n "$(find "$1" -type f -print 2>/dev/null | head -n 1)" ]]
}

pixel_sha256_file() {
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$1" 2>/dev/null | cut -d' ' -f1
  elif command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" 2>/dev/null | cut -d' ' -f1
  else
    printf ''
  fi
}

pixel_receipt_value() {
  # pixel_receipt_value FILE KEY: value of KEY=... in a production receipt.
  grep -E "^$2=" "$1" 2>/dev/null | head -n 1 | cut -d= -f2- || true
}

# Pinned-Nix ghc-pkg candidates mirroring run_upstream_runtests.py
# (_pinned_nix_ghc_pkg over _NIX_TOOL_DIRS, plus the pinned store
# bindist): prints existing executables, one per line. Version
# validation stays with entry_check_ghc_pkg.
pixel_nix_ghc_pkg_candidates() {
  local cand
  cand="$(command -v ghc-pkg 2>/dev/null || true)"
  [[ -n "${cand}" ]] && printf '%s\n' "${cand}"
  for cand in "${HOME:-}/.nix-profile/bin/ghc-pkg" \
    "/nix/var/nix/profiles/default/bin/ghc-pkg" \
    "/run/current-system/sw/bin/ghc-pkg" \
    "${ENTRYPOINT_NIX_STORE:-/nix/store}"/*ghc-9.14*/bin/ghc-pkg; do
    [[ -x "${cand}" ]] && printf '%s\n' "${cand}"
  done
}

# Backend driver (w298 cutover; Goal 0037 closeboot88 retirement):
# flag > $GHC_JVM_BACKEND_DRIVER > $GHC_JVM_USE_EXE_GHC=1 > default
# exe-ghc. The closure builders (scripts/build_testsuite_closure*.py)
# support only exe-ghc now, so on jar lanes (temurin-jar/graal-jar) an
# explicit legacy java-compiler selection -- flag or
# $GHC_JVM_BACKEND_DRIVER naming "java" (including legacy-prefixed
# spellings, case-insensitively), or the $GHC_JVM_USE_EXE_GHC=0/false/
# no/off opt-out when no driver was selected -- fails closed HERE,
# before disk/git/toolchain preflight or any closure/runner work, with
# the exe-ghc remedy. Jar lanes never default-fallback to java.
# Outside jar lanes an explicit java-compiler selection keeps its
# existing semantics (validated below, honoured by the lane logic).
BACKEND_DRIVER="${backend_driver_flag}"
if [[ -z "${BACKEND_DRIVER}" ]]; then BACKEND_DRIVER="${GHC_JVM_BACKEND_DRIVER:-}"; fi
if [[ -z "${BACKEND_DRIVER}" && "${GHC_JVM_USE_EXE_GHC:-}" == "1" ]]; then BACKEND_DRIVER="exe-ghc"; fi

PIXEL_IS_JAR_LANE=0
case "${VARIANT}" in
  temurin-jar | graal-jar) PIXEL_IS_JAR_LANE=1 ;;
esac
if [[ "${PIXEL_IS_JAR_LANE}" == "1" ]]; then
  pixel_driver_norm="$(printf '%s' "${BACKEND_DRIVER}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
  pixel_legacy_norm="$(printf '%s' "${GHC_JVM_USE_EXE_GHC:-}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
  pixel_retired_source=""
  if [[ -n "${BACKEND_DRIVER}" ]]; then
    case "${pixel_driver_norm}" in
      *java* | legacy*) pixel_retired_source="backend-driver '${BACKEND_DRIVER}' (--backend-driver / GHC_JVM_BACKEND_DRIVER)" ;;
    esac
  else
    case "${pixel_legacy_norm}" in
      0 | false | no | off | *java*) pixel_retired_source="GHC_JVM_USE_EXE_GHC='${GHC_JVM_USE_EXE_GHC:-}' (legacy java-compiler opt-out)" ;;
    esac
  fi
  if [[ -n "${pixel_retired_source}" ]]; then
    entry_fail "backend-driver '${BACKEND_DRIVER:-java-compiler}' is retired on jar variant '${VARIANT}': ${pixel_retired_source} selects the legacy jvm/compiler Java compiler, deleted in Goal 0037 (closeboot88); use --backend-driver exe-ghc (stage1 exe:ghc in-process, or GHC_JVM_USE_EXE_GHC=1) instead -- refusing immediately, before preflight, with no Java fallback"
  fi
fi
if [[ -n "${BACKEND_DRIVER}" ]]; then
  case "${BACKEND_DRIVER}" in
    exe-ghc | java-compiler) ;;
    *) entry_fail "unknown backend-driver '${BACKEND_DRIVER}' (want exe-ghc|java-compiler)" ;;
  esac
fi

# Jar lanes always run on the stage1 exe:ghc driver (the only driver
# the closure builders support now); they never fall back to the
# retired legacy java-compiler lane.
if [[ "${PIXEL_IS_JAR_LANE}" == "1" && -z "${BACKEND_DRIVER}" ]]; then
  BACKEND_DRIVER="exe-ghc"
fi

REPO="$(entry_repo_root)"
RUNNER="${REPO}/scripts/run_upstream_runtests.py"
[[ -f "${RUNNER}" ]] || entry_fail "missing runner ${RUNNER}"

# ---- Early fail-closed preflight (BEFORE any build/runner work) ----
entry_check_disk_min_gb 30 "." "/tmp"
entry_check_git_rev "${REV}" "${ALLOW_NO_GIT}" "${ALLOW_DIRTY}"
ghc_src_dir="$(entry_check_ghc_src)"

# Exe-ghc jar lane: the runner's --hc is the adapter script, but every
# freshness/toolchain check stays on the actual compiler (the stage1
# exe:ghc named by $GHC_JVM_EXE), never on the adapter.
PIXEL_EXE_GHC_JAR=0
# $GHC_JVM_EXE wins; $GHC_JVM_EXE_GHC is the fallback name other
# production seams use for the same stage1 binary; then the staged
# default. Both names are exported as the resolved path below.
# Capture the explicitly selected exe before the exports below
# overwrite $GHC_JVM_EXE with the resolved path: only an explicit
# absolute PREFIX/bin/ghc may trigger installed-prefix discovery.
PIXEL_EXE_EXPLICIT="${GHC_JVM_EXE:-${GHC_JVM_EXE_GHC:-}}"
GHC_JVM_EXE_RESOLVED="$(pixel_absolute_path "${GHC_JVM_EXE:-${GHC_JVM_EXE_GHC:-${REPO}/.build/goal0037/stage1/ghc}}")"
if [[ ( "${VARIANT}" == "temurin-jar" || "${VARIANT}" == "graal-jar" ) && "${BACKEND_DRIVER}" == "exe-ghc" ]]; then
  PIXEL_EXE_GHC_JAR=1
  [[ -x "${GHC_JVM_EXE_RESOLVED}" ]] || entry_fail "backend-driver=exe-ghc but stage1 exe:ghc is not executable: ${GHC_JVM_EXE_RESOLVED} (set GHC_JVM_EXE or GHC_JVM_EXE_GHC or build .build/goal0037/stage1/ghc)"
fi

TEST_HC="${TEST_HC:-}"
ACTUAL_HC="${TEST_HC}"
if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
  ACTUAL_HC="${GHC_JVM_EXE_RESOLVED}"
fi
[[ -n "${ACTUAL_HC}" ]] || entry_fail "TEST_HC is unset (export TEST_HC=<compiler under test>)"
[[ -x "${ACTUAL_HC}" ]] || entry_fail "TEST_HC='${ACTUAL_HC}' is missing or not executable"
if [[ "${PIXEL_EXE_GHC_JAR}" == "1" && "${ghc_pkg_explicit}" != "1" ]]; then
  # The stage1 exe ships no ghc-pkg sibling (stage1/ carries
  # ghc/ghcd/unified-ghc only) and the runner's --hc on this lane is
  # the adapter script, so pixel must resolve the pinned companion
  # itself: the entry chain first ($GHC_PKG / sibling / oracle host /
  # PATH), then the runner's pinned-Nix fallback candidates, each
  # validated as a 9.14 reporter by entry_check_ghc_pkg. Without the
  # fallback a host with no 9.14 ghc-pkg on PATH fail-closes here
  # even though the runner's pinned-Nix resolution would succeed.
  pixel_pkg_err="$(mktemp "${TMPDIR:-/tmp}/pixel-pkg.XXXXXXXX")"
  if ghc_pkg_bin="$(entry_check_ghc_pkg "${ACTUAL_HC}" "" 2>"${pixel_pkg_err}")"; then
    rm -f "${pixel_pkg_err}"
  else
    ghc_pkg_bin=""
    while IFS= read -r pixel_cand; do
      [[ -n "${pixel_cand}" ]] || continue
      if ghc_pkg_bin="$(entry_check_ghc_pkg "${ACTUAL_HC}" "${pixel_cand}" 2>/dev/null)"; then
        break
      fi
      ghc_pkg_bin=""
    done < <(pixel_nix_ghc_pkg_candidates)
    if [[ -z "${ghc_pkg_bin}" ]]; then
      entry_fail "no pinned 9.14 ghc-pkg for the exe-ghc jar lane: entry chain failed ($(head -n 1 "${pixel_pkg_err}" 2>/dev/null || printf 'see above')) and no pinned-Nix candidate reports 9.14 (PATH ghc-pkg, ~/.nix-profile/bin, /nix/var/nix/profiles/default/bin, /run/current-system/sw/bin, pinned store */bin/ghc-pkg); pass --ghc-pkg"
    fi
    rm -f "${pixel_pkg_err}"
  fi
else
  ghc_pkg_bin="$(entry_check_ghc_pkg "${ACTUAL_HC}" "${ghc_pkg_flag}")"
fi
MAKE_BIN="$(entry_resolve_make)"

# Finalize the backend driver against the stage1 binary: an explicitly
# requested exe-ghc with no resolvable binary fails closed here (never
# a silent legacy fallback). Jar lanes default to exe-ghc
# unconditionally (above) and never fall back to java; only outside
# jar lanes does the unrequested default pick exe-ghc when the binary
# is present, else the legacy java-compiler lane (unchanged).
if [[ -z "${BACKEND_DRIVER}" ]]; then
  if [[ "${PIXEL_IS_JAR_LANE}" == "1" || -x "${GHC_JVM_EXE_RESOLVED}" ]]; then BACKEND_DRIVER="exe-ghc"; else BACKEND_DRIVER="java-compiler"; fi
fi
if [[ "${BACKEND_DRIVER}" == "exe-ghc" ]]; then
  [[ -x "${GHC_JVM_EXE_RESOLVED}" ]] || entry_fail "backend-driver=exe-ghc but stage1 exe:ghc is not executable: ${GHC_JVM_EXE_RESOLVED} (set GHC_JVM_EXE or GHC_JVM_EXE_GHC or build .build/goal0037/stage1/ghc)"
  export GHC_JVM_EXE="${GHC_JVM_EXE_RESOLVED}"
  export GHC_JVM_EXE_GHC="${GHC_JVM_EXE_RESOLVED}"
  export GHC_JVM_USE_EXE_GHC=1
  if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
    export GHC_JVM_TEST_COMPILER="${GHC_JVM_EXE_RESOLVED}"
  fi
else
  export GHC_JVM_USE_EXE_GHC=0
fi
export GHC_JVM_BACKEND_DRIVER="${BACKEND_DRIVER}"

# Exe-ghc jar lane: the runner drives the repo adapter script as --hc;
# the adapter in turn execs $GHC_JVM_TEST_COMPILER (absolute stage1
# exe:ghc, exported above). Native/stock/legacy lanes keep $TEST_HC.
if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
  PIXEL_COMPILER_ADAPTER="${REPO}/scripts/ghc_testsuite_compiler_adapter.py"
  [[ -f "${PIXEL_COMPILER_ADAPTER}" ]] || entry_fail "missing compiler adapter ${PIXEL_COMPILER_ADAPTER}"
  TEST_HC="${PIXEL_COMPILER_ADAPTER}"
fi

case "${VARIANT}" in
  temurin-jar) JDK_FLAVOR="temurin" ;;
  graal-jar) JDK_FLAVOR="graal" ;;
  *) JDK_FLAVOR="" ;;
esac
if [[ -n "${JDK_FLAVOR}" ]]; then
  JAVA_HOME_RESOLVED="$(entry_resolve_jdk "${JDK_FLAVOR}")"
  export JAVA_HOME="${JAVA_HOME_RESOLVED}"
  # The legacy boot-archive receipt binds only the legacy
  # java-compiler lane; the exe-ghc lane carries its own shipped
  # assets (stage1 exe, production boot jar, RTS classes), each
  # freshness-checked below. Never assume the legacy distribution.
  if [[ "${PIXEL_EXE_GHC_JAR}" != "1" ]]; then
    entry_check_jvm_build_fresh >/dev/null
  fi
fi

# Exe-ghc jar lane production inputs: require every setting the
# production packager consumes (see JvmProductionJarInputs), fail-closed
# before the closure build and the runner preflight. Already-exported
# settings win (validated); unset settings are discovered from the
# existing staged trees under this repo's and its ancestors' .build
# roots, and discovery failure refuses instead of inventing a path.
# GHC_JVM_TEST_COMPILER_PROFILE is required by the seatbelt block below.
if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
  entry_check_stage1_exe_fresh "${GHC_JVM_EXE_RESOLVED}"
  PIXEL_BUILD_ROOTS=("$(entry_build_root)")
  pixel_anc="${REPO}"
  while [[ "${pixel_anc}" != "/" ]]; do
    PIXEL_BUILD_ROOTS+=("${pixel_anc}/.build")
    pixel_parent="$(dirname "${pixel_anc}")"
    [[ "${pixel_parent}" != "${pixel_anc}" ]] || break
    pixel_anc="${pixel_parent}"
  done

  # Installed-prefix layout (scripts/install_unified.sh): only an
  # explicitly selected absolute PREFIX/bin/ghc can trigger it, and
  # only when PREFIX/libexec/ghc-jvm is actually present. An absent
  # root is a development/stage1 or bindist layout and keeps the
  # discovery below unchanged; a present root must be complete
  # (mirroring GHC.Driver.InstalledLayout) -- a missing component
  # fails closed here instead of mixing prefix and staged assets.
  # An explicitly exported asset env excuses only its own component,
  # exactly as in the production-stage check below. @lib@ may be a
  # symlink (the installer links the pinned libdir there); the root
  # itself must be a real directory. Freshness guards below still
  # judge every selected asset exactly as before.
  PIXEL_PREFIX_ROOT=""
  if [[ "${PIXEL_EXE_EXPLICIT}" == /* \
        && "$(basename "${PIXEL_EXE_EXPLICIT}")" == "ghc" \
        && "$(basename "$(dirname "${PIXEL_EXE_EXPLICIT}")")" == "bin" ]]; then
    pixel_prefix="$(dirname "$(dirname "${PIXEL_EXE_EXPLICIT}")")"
    pixel_installed_root="${pixel_prefix}/libexec/ghc-jvm"
    if [[ -e "${pixel_installed_root}" || -L "${pixel_installed_root}" ]]; then
      [[ -d "${pixel_installed_root}" && ! -L "${pixel_installed_root}" ]] \
        || entry_fail "installed prefix root '${pixel_installed_root}' is not a real directory; refusing exe-ghc jar lane (repair the install_unified.sh layout or select a stage1 exe)"
      [[ "${pixel_prefix}" != "/" ]] \
        || entry_fail "installed prefix root '${pixel_installed_root}' has no PREFIX; refusing exe-ghc jar lane"
      pixel_prefix_missing=""
      [[ -f "${pixel_prefix}/bin/ghc" && ! -L "${pixel_prefix}/bin/ghc" ]] \
        || pixel_prefix_missing="${pixel_prefix_missing} bin/ghc(regular file)"
      if [[ -z "${GHC_JVM_GHC_LIBDIR:-}" ]]; then
        [[ -d "${pixel_installed_root}/lib" && -s "${pixel_installed_root}/lib/settings" \
           && -d "${pixel_installed_root}/lib/package.conf.d" ]] \
          || pixel_prefix_missing="${pixel_prefix_missing} lib(settings+package.conf.d)"
      fi
      [[ -n "${GHC_JVM_PRODUCTION_BOOT_JAR:-}" || -s "${pixel_installed_root}/boot.jar" ]] \
        || pixel_prefix_missing="${pixel_prefix_missing} boot.jar"
      [[ -n "${GHC_JVM_RTS_CLASSES:-}" || -s "${pixel_installed_root}/rts-classes/ghcjvm/rts/JarMain.class" ]] \
        || pixel_prefix_missing="${pixel_prefix_missing} rts-classes(ghcjvm/rts/JarMain.class)"
      [[ -n "${GHC_JVM_BCPROV_JAR:-}" || -s "${pixel_installed_root}/deps/bcprov-jdk18on-1.83.jar" ]] \
        || pixel_prefix_missing="${pixel_prefix_missing} deps/bcprov-jdk18on-1.83.jar"
      [[ -n "${GHC_JVM_NATIVE_DIR:-}" || -s "${pixel_installed_root}/nativedir/native.json" ]] \
        || pixel_prefix_missing="${pixel_prefix_missing} nativedir(native.json)"
      [[ -n "${GHC_JVM_LICENSES_DIR:-}" ]] || pixel_dir_nonempty "${pixel_installed_root}/licenses" \
        || pixel_prefix_missing="${pixel_prefix_missing} licenses(non-empty dir)"
      [[ -z "${pixel_prefix_missing}" ]] \
        || entry_fail "incomplete installed prefix '${pixel_installed_root}' missing:${pixel_prefix_missing}; refusing exe-ghc jar lane instead of mixing prefix and staged assets (repair the install_unified.sh layout or select a stage1 exe)"
      PIXEL_PREFIX_ROOT="${pixel_installed_root}"
    elif [[ -e "${pixel_prefix}/libexec" || -L "${pixel_prefix}/libexec" ]]; then
      [[ -d "${pixel_prefix}/libexec" ]] \
        || entry_fail "installed prefix parent '${pixel_prefix}/libexec' exists and is not a directory; refusing exe-ghc jar lane"
    fi
  fi

  # Coherent production stage (scripts/prepare_production_assets.sh):
  # the first <root>/production-stage in the search roots is the
  # preferred default for every asset it carries, as one set. An
  # explicitly exported asset env still overrides its own asset; an
  # asset missing from the stage and not explicitly overridden fails
  # closed instead of silently mixing in a legacy/stale copy from
  # another root. Freshness below still judges the selected assets.
  PIXEL_PRODUCTION_STAGE=""
  pixel_stage_rts=""; pixel_stage_bcprov=""; pixel_stage_native=""; pixel_stage_licenses=""
  for pixel_root in "${PIXEL_BUILD_ROOTS[@]}"; do
    # A complete installed prefix is the coherent set on this lane;
    # never let a staged tree override or be mixed into it.
    [[ -z "${PIXEL_PREFIX_ROOT}" ]] || break
    pixel_stage_cand="${pixel_root}/production-stage"
    [[ -e "${pixel_stage_cand}" || -L "${pixel_stage_cand}" ]] || continue
    [[ -d "${pixel_stage_cand}" && ! -L "${pixel_stage_cand}" ]] \
      || entry_fail "partial production stage '${pixel_stage_cand}' is not a real directory; refusing exe-ghc jar lane (rebuild it with scripts/prepare_production_assets.sh or remove it)"
    pixel_stage_missing=""
    [[ -f "${pixel_stage_cand}/rts-classes/ghcjvm/rts/JarMain.class" || -n "${GHC_JVM_RTS_CLASSES:-}" ]] \
      || pixel_stage_missing="${pixel_stage_missing} rts-classes(ghcjvm/rts/JarMain.class)"
    [[ -f "${pixel_stage_cand}/deps/bcprov-jdk18on-1.83.jar" || -n "${GHC_JVM_BCPROV_JAR:-}" ]] \
      || pixel_stage_missing="${pixel_stage_missing} deps/bcprov-jdk18on-1.83.jar"
    [[ -f "${pixel_stage_cand}/nativedir/native.json" || -n "${GHC_JVM_NATIVE_DIR:-}" ]] \
      || pixel_stage_missing="${pixel_stage_missing} nativedir(native.json)"
    [[ -n "${GHC_JVM_LICENSES_DIR:-}" ]] || pixel_dir_nonempty "${pixel_stage_cand}/licenses" \
      || pixel_stage_missing="${pixel_stage_missing} licenses(non-empty dir)"
    [[ -z "${pixel_stage_missing}" ]] \
      || entry_fail "partial production stage '${pixel_stage_cand}' is missing:${pixel_stage_missing}; refusing exe-ghc jar lane instead of mixing assets from other roots (rebuild it with scripts/prepare_production_assets.sh, remove it, or set the missing GHC_JVM_* asset explicitly)"
    PIXEL_PRODUCTION_STAGE="${pixel_stage_cand}"
    if [[ -d "${pixel_stage_cand}/rts-classes" ]]; then pixel_stage_rts="${pixel_stage_cand}/rts-classes"; fi
    if [[ -f "${pixel_stage_cand}/deps/bcprov-jdk18on-1.83.jar" ]]; then pixel_stage_bcprov="${pixel_stage_cand}/deps/bcprov-jdk18on-1.83.jar"; fi
    if [[ -d "${pixel_stage_cand}/nativedir" ]]; then pixel_stage_native="${pixel_stage_cand}/nativedir"; fi
    if [[ -d "${pixel_stage_cand}/licenses" ]]; then pixel_stage_licenses="${pixel_stage_cand}/licenses"; fi
    break
  done
  # A staged receipt binds the set: when present, every non-overridden
  # asset must still hash to the receipt/next-to-it manifest, so a
  # tampered or half-replaced stage cannot be consumed silently.
  if [[ -n "${PIXEL_PRODUCTION_STAGE}" && -f "${PIXEL_PRODUCTION_STAGE}/production-assets.txt" ]]; then
    pixel_receipt="${PIXEL_PRODUCTION_STAGE}/production-assets.txt"
    if [[ -z "${GHC_JVM_RTS_CLASSES:-}" && -n "${pixel_stage_rts}" ]]; then
      pixel_want="$(pixel_receipt_value "${pixel_receipt}" rts_jarmain_sha256)"
      if [[ -n "${pixel_want}" && "$(pixel_sha256_file "${pixel_stage_rts}/ghcjvm/rts/JarMain.class")" != "${pixel_want}" ]]; then
        entry_fail "production stage '${PIXEL_PRODUCTION_STAGE}' receipt hash mismatch for rts-classes/ghcjvm/rts/JarMain.class; refusing exe-ghc jar lane instead of mixing a half-replaced stage"
      fi
    fi
    if [[ -z "${GHC_JVM_BCPROV_JAR:-}" && -n "${pixel_stage_bcprov}" ]]; then
      pixel_want="$(pixel_receipt_value "${pixel_receipt}" bcprov_sha256)"
      if [[ -n "${pixel_want}" && "$(pixel_sha256_file "${pixel_stage_bcprov}")" != "${pixel_want}" ]]; then
        entry_fail "production stage '${PIXEL_PRODUCTION_STAGE}' receipt hash mismatch for deps/bcprov-jdk18on-1.83.jar; refusing exe-ghc jar lane instead of mixing a half-replaced stage"
      fi
    fi
    if [[ -z "${GHC_JVM_NATIVE_DIR:-}" && -n "${pixel_stage_native}" ]]; then
      pixel_want="$(pixel_receipt_value "${pixel_receipt}" native_sha256)"
      if [[ -n "${pixel_want}" ]] && ! grep -qF "\"sha256\":\"${pixel_want}\"" "${pixel_stage_native}/native.json" 2>/dev/null; then
        entry_fail "production stage '${PIXEL_PRODUCTION_STAGE}' receipt hash mismatch for nativedir/native (native.json does not carry the receipt sha256); refusing exe-ghc jar lane instead of mixing a half-replaced stage"
      fi
    fi
  fi

  if [[ -n "${GHC_JVM_GHC_LIBDIR:-}" ]]; then
    GHC_JVM_GHC_LIBDIR="$(pixel_absolute_path "${GHC_JVM_GHC_LIBDIR}")"
  elif [[ -n "${PIXEL_PREFIX_ROOT}" ]]; then
    # Installed layout: libexec/ghc-jvm/lib is the pinned libdir
    # (the one permitted symlink; settings validation below follows
    # it, and the exe binds this same path itself).
    GHC_JVM_GHC_LIBDIR="${PIXEL_PREFIX_ROOT}/lib"
  else
    # Derive the pinned GHC libdir from on-disk layout only:
    # preflight never executes the stage1 compiler (no
    # --print-libdir). Search the ghc-pkg companion bindist first,
    # then the exe's own bindist layout, then the pinned Nix store
    # bindist; every candidate must carry a settings file.
    pixel_libdir_roots=()
    pixel_libdir_roots+=("$(dirname "${ghc_pkg_bin}")/../lib")
    pixel_libdir_roots+=("$(dirname "${GHC_JVM_EXE_RESOLVED}")/../lib")
    for pixel_d in "${ENTRYPOINT_NIX_STORE:-/nix/store}"/*ghc-9.14*/lib; do
      [[ -d "${pixel_d}" ]] && pixel_libdir_roots+=("${pixel_d}")
    done
    GHC_JVM_GHC_LIBDIR=""
    for pixel_lib in "${pixel_libdir_roots[@]}"; do
      for pixel_cand in "${pixel_lib}"/ghc-9.14* "${pixel_lib}"/ghc-9.14; do
        # Nix installs the versioned bindist under lib/ghc-9.14.x
        # with a second lib directory for settings and package.conf.d.
        if [[ -f "${pixel_cand}/lib/settings" ]]; then
          GHC_JVM_GHC_LIBDIR="${pixel_cand}/lib"
          break 2
        fi
        if [[ -d "${pixel_cand}" && -f "${pixel_cand}/settings" ]]; then
          GHC_JVM_GHC_LIBDIR="${pixel_cand}"
          break 2
        fi
      done
      if [[ -d "${pixel_lib}" && -f "${pixel_lib}/settings" ]]; then
        GHC_JVM_GHC_LIBDIR="${pixel_lib}"
        break
      fi
    done
    [[ -n "${GHC_JVM_GHC_LIBDIR}" ]] \
      || entry_fail "cannot derive the pinned GHC libdir without running the compiler (searched settings under: ${pixel_libdir_roots[*]}); set GHC_JVM_GHC_LIBDIR to the pinned 9.14 libdir; refusing exe-ghc jar lane"
    GHC_JVM_GHC_LIBDIR="$(cd "${GHC_JVM_GHC_LIBDIR}" && pwd)"
  fi
  [[ -d "${GHC_JVM_GHC_LIBDIR}" && -f "${GHC_JVM_GHC_LIBDIR}/settings" ]] \
    || entry_fail "GHC_JVM_GHC_LIBDIR='${GHC_JVM_GHC_LIBDIR}' is not a GHC libdir (no settings file); set GHC_JVM_GHC_LIBDIR to the pinned GHC libdir; refusing exe-ghc jar lane"
  export GHC_JVM_GHC_LIBDIR

  pixel_cands=()
  if [[ -n "${PIXEL_PREFIX_ROOT}" ]]; then pixel_cands+=("${PIXEL_PREFIX_ROOT}/rts-classes"); fi
  if [[ -n "${pixel_stage_rts}" ]]; then pixel_cands+=("${pixel_stage_rts}"); fi
  for pixel_root in "${PIXEL_BUILD_ROOTS[@]}"; do
    pixel_cands+=("${pixel_root}/jvm/rts" "${pixel_root}/jvm/rts-classes")
  done
  if [[ -n "${GHC_JVM_RTS_CLASSES:-}" ]]; then
    GHC_JVM_RTS_CLASSES="$(pixel_absolute_path "${GHC_JVM_RTS_CLASSES}")"
  else
    GHC_JVM_RTS_CLASSES="$(pixel_first_dir_with_file "ghcjvm/rts/JarMain.class" "${pixel_cands[@]}")" \
      || entry_fail "GHC_JVM_RTS_CLASSES is unset and no staged RTS classes dir (ghcjvm/rts/JarMain.class) exists under ${PIXEL_BUILD_ROOTS[*]}; refusing exe-ghc jar lane"
  fi
  [[ -f "${GHC_JVM_RTS_CLASSES}/ghcjvm/rts/JarMain.class" ]] \
    || entry_fail "GHC_JVM_RTS_CLASSES='${GHC_JVM_RTS_CLASSES}' lacks ghcjvm/rts/JarMain.class; refusing exe-ghc jar lane"
  entry_check_artifact_fresh "${GHC_JVM_RTS_CLASSES}/ghcjvm/rts/JarMain.class" "RTS classes" "${REPO}/jvm/rts/src"
  export GHC_JVM_RTS_CLASSES

  pixel_cands=()
  if [[ -n "${PIXEL_PREFIX_ROOT}" ]]; then pixel_cands+=("${PIXEL_PREFIX_ROOT}/deps/bcprov-jdk18on-1.83.jar"); fi
  if [[ -n "${pixel_stage_bcprov}" ]]; then pixel_cands+=("${pixel_stage_bcprov}"); fi
  pixel_cands+=("${REPO}/deps/bcprov-jdk18on-1.83.jar")
  for pixel_root in "${PIXEL_BUILD_ROOTS[@]}"; do
    pixel_cands+=("${pixel_root}/deps/bcprov-jdk18on-1.83.jar")
  done
  if [[ -n "${GHC_JVM_BCPROV_JAR:-}" ]]; then
    GHC_JVM_BCPROV_JAR="$(pixel_absolute_path "${GHC_JVM_BCPROV_JAR}")"
  else
    GHC_JVM_BCPROV_JAR="$(pixel_first_file "${pixel_cands[@]}")" \
      || entry_fail "GHC_JVM_BCPROV_JAR is unset and no staged bcprov-jdk18on-1.83.jar exists under ${PIXEL_BUILD_ROOTS[*]} or ${REPO}/deps; refusing exe-ghc jar lane"
  fi
  [[ -f "${GHC_JVM_BCPROV_JAR}" && -r "${GHC_JVM_BCPROV_JAR}" ]] \
    || entry_fail "GHC_JVM_BCPROV_JAR='${GHC_JVM_BCPROV_JAR}' is not a readable file; refusing exe-ghc jar lane"
  export GHC_JVM_BCPROV_JAR

  pixel_cands=()
  if [[ -n "${PIXEL_PREFIX_ROOT}" ]]; then pixel_cands+=("${PIXEL_PREFIX_ROOT}/nativedir"); fi
  if [[ -n "${pixel_stage_native}" ]]; then pixel_cands+=("${pixel_stage_native}"); fi
  for pixel_root in "${PIXEL_BUILD_ROOTS[@]}"; do
    pixel_cands+=("${pixel_root}/demo-stage/nativedir" "${pixel_root}/jar-hello-stage/nativedir")
  done
  if [[ -n "${GHC_JVM_NATIVE_DIR:-}" ]]; then
    GHC_JVM_NATIVE_DIR="$(pixel_absolute_path "${GHC_JVM_NATIVE_DIR}")"
  else
    GHC_JVM_NATIVE_DIR="$(pixel_first_dir_with_file "native.json" "${pixel_cands[@]}")" \
      || entry_fail "GHC_JVM_NATIVE_DIR is unset and no staged native dir (native.json) exists under ${PIXEL_BUILD_ROOTS[*]}; refusing exe-ghc jar lane"
  fi
  [[ -f "${GHC_JVM_NATIVE_DIR}/native.json" ]] \
    || entry_fail "GHC_JVM_NATIVE_DIR='${GHC_JVM_NATIVE_DIR}' lacks native.json; refusing exe-ghc jar lane"
  export GHC_JVM_NATIVE_DIR

  pixel_cands=()
  if [[ -n "${PIXEL_PREFIX_ROOT}" ]]; then pixel_cands+=("${PIXEL_PREFIX_ROOT}/licenses"); fi
  if [[ -n "${pixel_stage_licenses}" ]]; then pixel_cands+=("${pixel_stage_licenses}"); fi
  for pixel_root in "${PIXEL_BUILD_ROOTS[@]}"; do
    pixel_cands+=("${pixel_root}/demo-stage/licenses" "${pixel_root}/jar-hello-stage/licenses")
  done
  if [[ -n "${GHC_JVM_LICENSES_DIR:-}" ]]; then
    GHC_JVM_LICENSES_DIR="$(pixel_absolute_path "${GHC_JVM_LICENSES_DIR}")"
  else
    GHC_JVM_LICENSES_DIR="$(pixel_first_existing_dir "${pixel_cands[@]}")" \
      || entry_fail "GHC_JVM_LICENSES_DIR is unset and no staged licenses dir exists under ${PIXEL_BUILD_ROOTS[*]}; refusing exe-ghc jar lane"
  fi
  [[ -d "${GHC_JVM_LICENSES_DIR}" && -n "$(find "${GHC_JVM_LICENSES_DIR}" -type f -print 2>/dev/null | head -n 1)" ]] \
    || entry_fail "GHC_JVM_LICENSES_DIR='${GHC_JVM_LICENSES_DIR}' is not a non-empty directory; refusing exe-ghc jar lane"
  export GHC_JVM_LICENSES_DIR

  # Production boot jar must be readable before the closure build: the
  # closure builder rides it via --boot-jar and emits the separate
  # production closure only; the combined jar for the runner is built
  # after closure success (below) and re-exported then.
  pixel_cands=()
  if [[ -n "${PIXEL_PREFIX_ROOT}" ]]; then pixel_cands+=("${PIXEL_PREFIX_ROOT}/boot.jar"); fi
  for pixel_root in "${PIXEL_BUILD_ROOTS[@]}"; do
    pixel_cands+=("${pixel_root}/production-boot.jar" "${pixel_root}/production-boot/boot.jar" "${pixel_root}/production-boot/production-boot.jar" "${pixel_root}/goal0037/production-boot.jar")
  done
  if [[ -n "${GHC_JVM_PRODUCTION_BOOT_JAR:-}" ]]; then
    PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR="$(pixel_absolute_path "${GHC_JVM_PRODUCTION_BOOT_JAR}")"
  else
    PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR="$(pixel_first_file "${pixel_cands[@]}")" \
      || entry_fail "GHC_JVM_PRODUCTION_BOOT_JAR is unset and no staged production boot jar exists under ${PIXEL_BUILD_ROOTS[*]}; refusing exe-ghc jar lane before closure"
  fi
  [[ -s "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}" && -r "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}" ]] \
    || entry_fail "GHC_JVM_PRODUCTION_BOOT_JAR='${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}' is not a readable non-empty file; refusing exe-ghc jar lane before closure"
  entry_check_artifact_fresh "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}" "production boot jar" "${REPO}/jvm/rts/src"
  entry_check_link_schema_fresh "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"
  export GHC_JVM_PRODUCTION_BOOT_JAR="${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"
fi

# Seatbelt profiles: required on jar lanes (the target wrapper refuses
# without them); validated when set on native lanes. Both jar seams
# exec sandbox-exec and refuse non-Darwin hosts, so fail closed here
# in preflight instead of mid-sweep after the closure build.
if [[ "${VARIANT}" == *-jar ]]; then
  pixel_host_os="$(uname -s 2>/dev/null || true)"
  [[ "${pixel_host_os}" == "Darwin" ]] \
    || entry_fail "jar variant '${VARIANT}' requires a Darwin host (sandbox-exec Seatbelt profiles; host reports '${pixel_host_os:-unknown}'); refusing in preflight"
  [[ -x /usr/bin/sandbox-exec ]] \
    || entry_fail "jar variant '${VARIANT}' requires /usr/bin/sandbox-exec (Seatbelt); refusing in preflight"
fi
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
GHC_JVM_EXE_GHC=${GHC_JVM_EXE_GHC:-${GHC_JVM_EXE_RESOLVED}}
GHC_JVM_TEST_COMPILER=${GHC_JVM_TEST_COMPILER:-}
GHC_JVM_GHC_LIBDIR=${GHC_JVM_GHC_LIBDIR:-}
GHC_JVM_PRODUCTION_BOOT_JAR=${GHC_JVM_PRODUCTION_BOOT_JAR:-}
GHC_JVM_RTS_CLASSES=${GHC_JVM_RTS_CLASSES:-}
GHC_JVM_BCPROV_JAR=${GHC_JVM_BCPROV_JAR:-}
GHC_JVM_NATIVE_DIR=${GHC_JVM_NATIVE_DIR:-}
GHC_JVM_LICENSES_DIR=${GHC_JVM_LICENSES_DIR:-}
CMD: python3 ${RUNNER} ${FINAL_ARGS[*]}
EOF
  exit 0
fi

# Managed pixel daemon default (actual runs only; the block above
# returns first on --dry-run, and the arith001 preflight already ran
# without it): a checked installed prefix on the real unified
# exe-ghc temurin-jar lane in the normal way opts into
# GHC_JVM_PIXEL_DAEMON=1 when the caller left it unset. Any explicit
# value -- 0, empty, or invalid -- is left untouched and never
# re-enabled; explicit opt-ins on other lanes keep their existing
# meaning. The runner's managed context owns endpoint/epoch
# hygiene, binding, teardown and fallback; pixel.sh only defaults
# the opt-in env for this one lane.
if [[ "${VARIANT}" == "temurin-jar" && "${WAY}" == "normal" \
      && "${PIXEL_EXE_GHC_JAR}" == "1" && "${BACKEND_DRIVER}" == "exe-ghc" \
      && -n "${PIXEL_PREFIX_ROOT:-}" && -z "${GHC_JVM_PIXEL_DAEMON+x}" ]]; then
  export GHC_JVM_PIXEL_DAEMON=1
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
  # Installed harness boot-jar preflight (INV-COMP-008): a stale
  # v2-era boot jar must refuse HERE, before the expensive closure
  # generation below, with every .link.json pinned to ghc-jvm-link
  # schema 3. Placed after the --dry-run exit above so dry-run
  # semantics are unchanged (dry-run never generated a closure).
  if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
    entry_validate_installed_boot_jar "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"
    entry_validate_production_boot_receipt "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}" "${GHC_JVM_EXE_RESOLVED}"
  fi
  entry_log "closure: python3 scripts/build_testsuite_closure.py --backend-driver ${BACKEND_DRIVER}"
  python3 "${REPO}/scripts/build_testsuite_closure.py" --backend-driver "${BACKEND_DRIVER}"
  # Prebuilt library closure: compile `.build/testsuite-closure/*.jstg.json`
  # once per compiler+RTS digest into `closure-archive.jar`, then opt the
  # testsuite link lane into it. The helper no-ops (exit 0, no jar) when the
  # closure is empty or the installed toolchain is absent, so clean checkouts
  # keep the driver's legacy behaviour; a present-but-broken toolchain fails
  # here instead of refusing reachable bindings as "not in the program".
  # No new flags: jar lanes always take the closure, stock lanes never do.
  # Exe-ghc jar lane: $TEST_HC is now the adapter script, so point the
  # builder's prefix resolution at the actual compiler instead; every
  # other lane keeps the default TEST_HC resolution unchanged. The
  # original production boot jar (exported above) rides the builder's
  # --boot-jar companion route, emitting the production closure only.
  pixel_closure_jar_args=(--backend-driver "${BACKEND_DRIVER}")
  if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
    pixel_closure_jar_args+=(--compiler-env GHC_JVM_TEST_COMPILER)
  fi
  entry_log "closure: python3 scripts/build_testsuite_closure_jar.py ${pixel_closure_jar_args[*]}"
  python3 "${REPO}/scripts/build_testsuite_closure_jar.py" "${pixel_closure_jar_args[@]}"
  if [[ -f "${REPO}/.build/testsuite-closure/closure-archive.jar" ]]; then
    export GHC_JVM_EXTRA_CLOSURE_DOCS_DIR="${REPO}/.build/testsuite-closure"
    export GHC_JVM_EXTRA_CLOSURE_JAR="${REPO}/.build/testsuite-closure/closure-archive.jar"
  fi
  # Exe-ghc jar lane: the closure builder above rode the original
  # production boot jar via --boot-jar and emitted the separate
  # production closure only. After its success, combine original boot
  # + closure into the owned run dir and point the runner at the
  # combined jar (never at the closure-only archive).
  if [[ "${PIXEL_EXE_GHC_JAR}" == "1" ]]; then
    PIXEL_PRODUCTION_CLOSURE_HELPER="${REPO}/scripts/production_boot_closure.py"
    [[ -f "${PIXEL_PRODUCTION_CLOSURE_HELPER}" ]] || entry_fail "missing production boot closure helper ${PIXEL_PRODUCTION_CLOSURE_HELPER} (required to combine the original production boot jar with the closure archive); refusing exe-ghc jar lane"
    pixel_closure_jar="${REPO}/.build/testsuite-closure/closure-archive.jar"
    [[ -f "${pixel_closure_jar}" ]] || entry_fail "exe-ghc jar lane requires the production closure archive ${pixel_closure_jar} (build_testsuite_closure_jar.py produced none); refusing to run against the closure-less boot jar"
    mkdir -p "${OUT_DIR}"
    pixel_combined_boot_jar="$(pixel_absolute_path "${OUT_DIR}/production-boot-closure.jar")"
    rm -f "${pixel_combined_boot_jar}"
    entry_log "closure: python3 scripts/production_boot_closure.py ${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR} ${pixel_closure_jar} ${pixel_combined_boot_jar}"
    python3 "${PIXEL_PRODUCTION_CLOSURE_HELPER}" "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}" "${pixel_closure_jar}" "${pixel_combined_boot_jar}"
    [[ -s "${pixel_combined_boot_jar}" ]] || entry_fail "production boot closure helper produced no output at ${pixel_combined_boot_jar}; refusing exe-ghc jar lane"
    export GHC_JVM_PRODUCTION_BOOT_JAR="${pixel_combined_boot_jar}"
  fi
fi

mkdir -p "${OUT_DIR}"
exec python3 "${RUNNER}" "${FINAL_ARGS[@]}"
