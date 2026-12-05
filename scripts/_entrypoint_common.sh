#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Shared preflight helpers for the INV-QUAL-008 thin entrypoints
# (scripts/pixel.sh, scripts/nofib.sh, scripts/perf-wave.sh).
#
# This file is sourced, never executed directly: it defines functions
# only and performs no work on source. All logic stays single-sourced
# here so the three wrappers cannot drift apart.
#
# Test seam: ENTRYPOINT_BUILD_ROOT overrides <repo>/.build as the root
# for freshness markers (lets hermetic harnesses stub the build tree).

if [[ "${BASH_SOURCE[0]}" == "${0}" ]]; then
  printf 'error: _entrypoint_common.sh is sourced, never executed\n' >&2
  exit 1
fi

# Fail closed with a clear stderr diagnostic and no further execution.
entry_fail() {
  printf 'error: %s\n' "$*" >&2
  exit 1
}

entry_log() {
  printf '%s\n' "$*" >&2
}

# Repository root: git toplevel when inside a checkout, else the parent
# of the directory holding the sourcing wrapper script.
entry_repo_root() {
  local top=""
  top="$(git rev-parse --show-toplevel 2>/dev/null || true)"
  if [[ -n "${top}" ]]; then
    printf '%s\n' "${top}"
    return 0
  fi
  if [[ -n "${ENTRYPOINT_SCRIPT_DIR:-}" ]]; then
    (cd "${ENTRYPOINT_SCRIPT_DIR}/.." && pwd)
    return 0
  fi
  entry_fail "cannot determine repository root (no .git and ENTRYPOINT_SCRIPT_DIR unset)"
}

# Build-tree root for freshness markers (hermetic override for tests).
entry_build_root() {
  if [[ -n "${ENTRYPOINT_BUILD_ROOT:-}" ]]; then
    printf '%s\n' "${ENTRYPOINT_BUILD_ROOT}"
  else
    printf '%s/.build\n' "$(entry_repo_root)"
  fi
}

# Split "variant@gitrev" into two lines. Fails closed on missing "@".
entry_split_at_rev() {
  local spec="$1"
  local variant rev
  case "${spec}" in
    *@*)
      variant="${spec%%@*}"
      rev="${spec#*@}"
      ;;
    *)
      entry_fail "expected <variant>@<gitrev>, got '${spec}' (missing '@')"
      ;;
  esac
  [[ -n "${variant}" ]] || entry_fail "empty variant in '${spec}'"
  [[ -n "${rev}" ]] || entry_fail "empty <gitrev> in '${spec}'"
  printf '%s\n%s\n' "${variant}" "${rev}"
}

# Fail closed unless every listed directory has >= <gb> GiB available.
# Uses plain `df` from PATH so harnesses can stub disk pressure.
entry_check_disk_min_gb() {
  local gb="$1"
  shift
  local required_kb dir avail out
  required_kb=$((gb * 1024 * 1024))
  for dir in "$@"; do
    out="$(df -k -P "${dir}" 2>/dev/null | awk 'NR==2 {print $4}')" || out=""
    case "${out}" in
      '' | *[!0-9]*)
        entry_fail "disk preflight: cannot read available space for '${dir}' (df failed)"
        ;;
    esac
    avail="${out}"
    if [[ "${avail}" -lt "${required_kb}" ]]; then
      entry_fail "disk preflight: '${dir}' has ${avail} KiB available, need >= ${required_kb} KiB (${gb} GiB); free space and retry"
    fi
  done
}

# Fail closed unless <rev> resolves to the current HEAD commit.
# A short prefix is accepted only when `git rev-parse --verify`
# resolves it unambiguously to HEAD. Outside a git checkout the
# check passes only with allow_no_git=1 (--allow-no-git).
# A dirty tracked tree fails closed unless allow_dirty=1.
entry_check_git_rev() {
  local rev="$1" allow_no_git="$2" allow_dirty="$3"
  local head resolved dirty
  if ! git rev-parse --git-dir >/dev/null 2>&1; then
    if [[ "${allow_no_git}" == "1" ]]; then
      entry_log "preflight: no .git in '$(pwd)' (--allow-no-git); skipping @<gitrev> freshness guard"
      return 0
    fi
    entry_fail "no .git in '$(pwd)': cannot verify @<gitrev> '${rev}' against HEAD (rsynced host? pass --allow-no-git to proceed without the guard)"
  fi
  head="$(git rev-parse HEAD 2>/dev/null)" || entry_fail "cannot read git HEAD"
  [[ -n "${head}" ]] || entry_fail "cannot read git HEAD"
  resolved="$(git rev-parse --verify "${rev}^{commit}" 2>/dev/null)" \
    || entry_fail "unknown @<gitrev> '${rev}' (does not resolve to any commit; HEAD is ${head})"
  if [[ "${resolved}" != "${head}" ]]; then
    entry_fail "@<gitrev> mismatch: '${rev}' resolves to ${resolved} but HEAD is ${head}; refusing BEFORE execution (rebase or checkout the matching commit)"
  fi
  if [[ "${allow_dirty}" != "1" ]]; then
    dirty="$(git status --porcelain --untracked-files=no 2>/dev/null)" || dirty=""
    if [[ -n "${dirty}" ]]; then
      entry_fail "dirty worktree (tracked modifications present); refusing BEFORE execution (commit, stash, or pass --allow-dirty)"
    fi
  fi
  printf 'rev-ok: %s\n' "${head}" >&2
}

# Resolve and validate the GHC source tree. Prints the directory.
# Refuses trees that are not pinned-9.14 (never 9.9), trees without a
# testsuite driver (nofib-only/raw-src checkouts), and missing trees.
entry_check_ghc_src() {
  local src="${1:-${GHC_SRC:-}}" ac_init="" ver="" ver_file=""
  [[ -n "${src}" ]] || entry_fail "no GHC source tree: set GHC_SRC to the pinned 9.14 tree (never 9.9, never a nofib-only checkout)"
  [[ -d "${src}" ]] || entry_fail "GHC_SRC '${src}' is not a directory"
  [[ -f "${src}/configure.ac" || -f "${src}/VERSION" ]] \
    || entry_fail "GHC_SRC '${src}' has no configure.ac or VERSION (not a GHC source tree; never a nofib-only raw checkout)"
  ac_init="$(grep -E '^AC_INIT' "${src}/configure.ac" 2>/dev/null | head -n 1)" || ac_init=""
  case "${ac_init}" in
    "" | *ghc-builder*) ;;
    *)
      ver="$(printf '%s\n' "${ac_init}" | grep -o -E '[0-9]+\.[0-9]+(\.[0-9]+)?' | head -n 1)" || ver=""
      ;;
  esac
  if [[ -z "${ver}" && -f "${src}/VERSION" ]]; then
    ver_file="$(head -n 1 "${src}/VERSION" 2>/dev/null | tr -d '[:space:]')" || ver_file=""
    ver="$(printf '%s\n' "${ver_file}" | grep -o -E '^[0-9]+\.[0-9]+(\.[0-9]+)?$' | head -n 1)" || ver=""
  fi
  if [[ -z "${ver}" ]]; then
    case "${ac_init}" in
      *ghc-builder*)
        entry_fail "GHC_SRC '${src}' declares AC_INIT([ghc-builder], ...) without VERSION (pass matching tree with VERSION=9.14 or Glasgow AC_INIT)"
        ;;
      *)
        entry_fail "GHC_SRC '${src}': cannot read GHC release from configure.ac AC_INIT or VERSION"
        ;;
    esac
  fi
  case "${ver}" in
    9.14 | 9.14.*) ;;
    *) entry_fail "GHC_SRC '${src}' is GHC ${ver}, want pinned 9.14 (refusing version-skewed tree)" ;;
  esac
  [[ -f "${src}/testsuite/driver/runtests.py" ]] \
    || entry_fail "GHC_SRC '${src}' has no testsuite/driver/runtests.py (nofib-only or partial checkout refused)"
  printf '%s\n' "${src}"
}

# Resolve ghc-pkg for the compiler under test. Prints the binary path.
# $1 = compiler under test (for sibling lookup), $2 = explicit --ghc-pkg
# flag value ("" when the flag was not passed). An explicit flag value is
# trusted verbatim and refused when invalid; otherwise the auto-chain
# ($GHC_PKG, --hc sibling, oracle host bindir, PATH) takes the first
# 9.14 reporter and warns past skewed majors (never 9.8.4). The oracle
# host bindir covers the relocatable oracle-split layout whose test
# compiler (<root>/bin/ghc) ships its package tool beside it only as
# <root>/e4-host-ghc/bin/ghc-pkg (see run_upstream_runtests.py
# _oracle_host_bindir); without this step that layout resolves to a
# skewed PATH reporter or fails closed here while the runner itself
# would have succeeded.
entry_check_ghc_pkg() {
  local hc="$1" explicit="${2:-}" cand version oracle_root oracle_tool
  if [[ -n "${explicit}" ]]; then
    [[ -x "${explicit}" ]] || entry_fail "--ghc-pkg '${explicit}' is missing or not executable"
    version="$("${explicit}" --version 2>/dev/null)" || version=""
    case "${version}" in
      *9.14*) printf '%s\n' "${explicit}"; return 0 ;;
      *) entry_fail "--ghc-pkg '${explicit}' reports '${version}', want a GHC 9.14 companion (never 9.8.4)" ;;
    esac
  fi
  oracle_root="$(dirname "${hc}")"
  if [[ "$(basename "${oracle_root}")" == "bin" ]]; then
    oracle_root="$(dirname "${oracle_root}")"
  fi
  oracle_tool="${oracle_root}/e4-host-ghc/bin/ghc-pkg"
  for cand in "${GHC_PKG:-}" "$(dirname "${hc}")/ghc-pkg" "${oracle_tool}" "$(command -v ghc-pkg 2>/dev/null || true)"; do
    [[ -n "${cand}" ]] || continue
    [[ -x "${cand}" ]] || continue
    version="$("${cand}" --version 2>/dev/null)" || version=""
    case "${version}" in
      *9.14*) printf '%s\n' "${cand}"; return 0 ;;
      *) entry_log "preflight: skipping incompatible ghc-pkg '${cand}' (reports '${version:-unknown}'; want 9.14)" ;;
    esac
  done
  entry_fail "no ghc-pkg: no 9.14 reporter beside '${hc}', in \$GHC_PKG ('${GHC_PKG:-}'), in the oracle host bindir ('${oracle_tool}') or on PATH (pass --ghc-pkg; never 9.8.4)"
}

# True when the path is SIP-gated on macOS (/usr/bin, /bin, /sbin):
# Apple shims there must never back MAKE for testsuite recipes.
entry_is_sip_gated() {
  case "$1" in
    /usr/bin/* | /bin/* | /sbin/*) return 0 ;;
    *) return 1 ;;
  esac
}

# Resolve make for testsuite makefile recipes. Prints the binary.
# Explicit $MAKE wins unless SIP-gated; else first non-SIP
# gmake/make on PATH and the Nix profile dirs. Fail closed when none.
entry_resolve_make() {
  local make_env="${MAKE:-}" dir cand
  if [[ -n "${make_env}" ]]; then
    if [[ -x "${make_env}" ]] && ! entry_is_sip_gated "${make_env}"; then
      printf '%s\n' "${make_env}"
      return 0
    fi
    entry_fail "MAKE='${make_env}' is missing, not executable, or SIP-gated (point MAKE at a Nix gmake or unset it)"
  fi
  for cand in gmake make; do
    if command -v "${cand}" >/dev/null 2>&1; then
      cand="$(command -v "${cand}")"
      if [[ -x "${cand}" ]] && ! entry_is_sip_gated "${cand}"; then
        printf '%s\n' "${cand}"
        return 0
      fi
    fi
  done
  for dir in "${HOME}/.nix-profile/bin" "/nix/var/nix/profiles/default/bin" "/run/current-system/sw/bin"; do
    for cand in "${dir}/gmake" "${dir}/make"; do
      if [[ -x "${cand}" ]] && ! entry_is_sip_gated "${cand}"; then
        printf '%s\n' "${cand}"
        return 0
      fi
    done
  done
  entry_fail "no make: \$MAKE unset and no non-SIP gmake/make on PATH or the Nix dirs (export MAKE=<nix gmake>)"
}

# Resolve JAVA_HOME for a JVM flavor (temurin|graal). Prints the dir.
# Explicit $JAVA_HOME wins when it exists and matches the flavor;
# else a PATH java whose version banner matches; else the first
# /nix/store JDK of the flavor. Fail closed when none found.
entry_resolve_jdk() {
  local flavor="$1" jh banner pat cand
  case "${flavor}" in
    temurin) pat='*temurin*25*' ;;
    graal) pat='*graalvm*25*' ;;
    *) entry_fail "unknown JDK flavor '${flavor}' (want temurin|graal)" ;;
  esac
  if [[ -n "${JAVA_HOME:-}" ]]; then
    [[ -x "${JAVA_HOME}/bin/java" ]] \
      || entry_fail "JAVA_HOME='${JAVA_HOME}' has no bin/java (need a ${flavor} 25 JDK)"
    case "${flavor}" in
      temurin)
        case "${JAVA_HOME}" in
          *[Tt]emurin*) printf '%s\n' "${JAVA_HOME}"; return 0 ;;
          *) entry_fail "JAVA_HOME='${JAVA_HOME}' is not a Temurin JDK (need ${pat})" ;;
        esac
        ;;
      graal)
        case "${JAVA_HOME}" in
          *[Gg]raal*) printf '%s\n' "${JAVA_HOME}"; return 0 ;;
          *) entry_fail "JAVA_HOME='${JAVA_HOME}' is not a GraalVM JDK (need ${pat})" ;;
        esac
        ;;
    esac
  fi
  cand="$(command -v java 2>/dev/null || true)"
  if [[ -n "${cand}" && -x "${cand}" ]]; then
    banner="$("${cand}" -version 2>&1)" || banner=""
    case "${flavor}:${banner}" in
      temurin:*[Tt]emurin*) jh="$(dirname "$(dirname "${cand}")")"; printf '%s\n' "${jh}"; return 0 ;;
      graal:*[Gg]raalVM*) jh="$(dirname "$(dirname "${cand}")")"; printf '%s\n' "${jh}"; return 0 ;;
    esac
  fi
  for cand in /nix/store/${pat}; do
    if [[ -x "${cand}/bin/java" ]]; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  entry_fail "no ${flavor} 25 JDK: set JAVA_HOME to ${pat} (need bin/java)"
}

# Validate a caller-owned chmod-600 Seatbelt profile named by $1.
# Prints the path. Unset/missing/relative/unowned/wrong-mode all fail.
entry_ensure_profile() {
  local name="$1" val mode
  val="${!name:-}"
  [[ -n "${val}" ]] || entry_fail "${name} is unset (export ${name}=<absolute caller-owned chmod-600 .sb profile>)"
  case "${val}" in
    /*) ;;
    *) entry_fail "${name}='${val}' is not absolute (need an absolute caller-owned profile path)" ;;
  esac
  [[ -f "${val}" ]] || entry_fail "${name}='${val}' is not a file"
  [[ -O "${val}" ]] || entry_fail "${name}='${val}' is not caller-owned (need a caller-owned profile)"
  if stat -f '%Lp' "${val}" >/dev/null 2>&1; then
    mode="$(stat -f '%Lp' "${val}")"
  else
    mode="$(stat -c '%a' "${val}" 2>/dev/null)" || mode=""
  fi
  [[ "${mode}" == "600" ]] || entry_fail "${name}='${val}' has mode ${mode:-unknown}, want 600 (chmod 600 '${val}')"
  printf '%s\n' "${val}"
}

# Freshness for JVM lanes: the boot-archive validation receipt must
# exist, and nothing under jvm/ may be newer than it (stale artifacts
# fail closed before any build minute is spent).
entry_check_jvm_build_fresh() {
  local build_root receipt="" cand newer
  build_root="$(entry_build_root)"
  for cand in \
    "${build_root}/boot-archive/boot-native-receipt.json" \
    "${build_root}/boot-archive/boot-archive-producer-receipt.sha256" \
    "${build_root}/boot-archive/validation-receipt.json"; do
    if [[ -f "${cand}" ]]; then
      receipt="${cand}"
      break
    fi
  done
  [[ -n "${receipt}" ]] \
    || entry_fail "stale build: missing boot-archive receipt under ${build_root}/boot-archive (rebuild the boot archive first)"
  if [[ -d "$(entry_repo_root)/jvm" ]]; then
    newer="$(find "$(entry_repo_root)/jvm" -newer "${receipt}" -print -quit 2>/dev/null)" || newer=""
    if [[ -n "${newer}" ]]; then
      entry_fail "stale build: '${newer}' is newer than ${receipt} (rebuild the boot archive first)"
    fi
  fi
  printf 'build-fresh: %s\n' "${receipt}" >&2
}

# Freshness for multibackend lanes: the canonical-multibackend-compile
# binary must exist and be executable; when a sibling
# validation-receipt.json carries a commit, it must match HEAD.
entry_check_native_cli_fresh() {
  local build_root bin receipt commit head
  build_root="$(entry_build_root)"
  bin="${build_root}/native-cli/bin/canonical-multibackend-compile"
  [[ -x "${bin}" ]] || entry_fail "missing compiler: '${bin}' is not executable (build the canonical multibackend compile binary first)"
  receipt="${build_root}/native-cli/validation-receipt.json"
  if [[ -f "${receipt}" ]]; then
    commit="$(grep -o -E '"commit"[[:space:]]*:[[:space:]]*"[0-9a-f]+"' "${receipt}" 2>/dev/null | grep -o -E '[0-9a-f]{7,}' | head -n 1)" || commit=""
    if [[ -n "${commit}" ]]; then
      head="$(git rev-parse HEAD 2>/dev/null || true)"
      if [[ -n "${head}" ]]; then
        case "${head}" in
          "${commit}"*) printf 'build-fresh: %s @ %s\n' "${bin}" "${commit}" >&2 ;;
          *) entry_fail "stale build: ${receipt} pins ${commit} but HEAD is ${head} (rebuild the native CLI first)" ;;
        esac
      fi
    fi
  fi
  printf '%s\n' "${bin}"
}

# Require a tool on PATH. Prints the path. Used for per-lane
# toolchain gates (wasmtime, opt/llc/clang, dotnet, ...).
entry_require_tool() {
  local name="$1" hint="$2" path
  path="$(command -v "${name}" 2>/dev/null || true)"
  if [[ -z "${path}" ]]; then
    entry_fail "missing tool '${name}'${hint:+ (${hint})}: not on PATH"
  fi
  printf '%s\n' "${path}"
}
