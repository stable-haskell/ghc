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

# Fail closed when <artifact> predates the last change to <srcdir>
# (a directory or a single linked source file): the committer time
# of the newest commit touching it, plus any dirty tracked file
# under it newer than the artifact. Paths outside <srcdir> (e.g.
# unrelated oracle files) never invalidate the artifact. Outside
# git (or when no commit touches it) fall back to raw mtimes. Binds
# shipped exe-ghc assets to their sources without trusting
# checkout/clone mtimes.
entry_check_artifact_fresh() {
  local artifact="$1" label="$2" srcdir="$3"
  local commit_time="" art_time="" dirty_line="" dirty_path="" newer=""
  [[ -f "${artifact}" ]] || entry_fail "freshness: ${label} '${artifact}' is missing; refusing exe-ghc jar lane"
  [[ -e "${srcdir}" ]] || entry_fail "freshness: cannot verify ${label} '${artifact}': source '${srcdir}' is missing; refusing exe-ghc jar lane"
  if git -C "${REPO}" rev-parse --git-dir >/dev/null 2>&1; then
    commit_time="$(git -C "${REPO}" log -1 --format=%ct -- "${srcdir}" 2>/dev/null || true)"
    if [[ -n "${commit_time}" ]]; then
      # GNU stat -f can print filesystem data to stdout before it
      # rejects the BSD format. Discard the entire failed invocation.
      if ! art_time="$(stat -c '%Y' "${artifact}" 2>/dev/null)"; then
        art_time="$(stat -f '%m' "${artifact}" 2>/dev/null)" || art_time=""
      fi
      [[ "${art_time}" =~ ^[0-9]+$ && "${commit_time}" =~ ^[0-9]+$ ]] \
        || entry_fail "freshness: invalid timestamp for ${label} '${artifact}'"
      if [[ "${art_time}" -lt "${commit_time}" ]]; then
        entry_fail "freshness: stale ${label} '${artifact}' predates the last commit touching '${srcdir}' (artifact ${art_time} < commit ${commit_time}); rebuild it before the exe-ghc jar lane"
      fi
      while IFS= read -r dirty_line; do
        [[ -n "${dirty_line}" ]] || continue
        case "${dirty_line}" in
          *" -> "*) dirty_path="${dirty_line##* -> }" ;;
          *) dirty_path="${dirty_line:3}" ;;
        esac
        if [[ -f "${REPO}/${dirty_path}" && "${REPO}/${dirty_path}" -nt "${artifact}" ]]; then
          entry_fail "freshness: stale ${label} '${artifact}': dirty source '${dirty_path}' is newer than the artifact; rebuild it before the exe-ghc jar lane"
        fi
      done < <(git -C "${REPO}" status --porcelain --untracked-files=no -- "${srcdir}" 2>/dev/null || true)
      return 0
    fi
  fi
  newer="$(find "${srcdir}" -type f -newer "${artifact}" -print -quit 2>/dev/null || true)"
  [[ -z "${newer}" ]] \
    || entry_fail "freshness: stale ${label} '${artifact}': source '${newer}' is newer than the artifact; rebuild it before the exe-ghc jar lane"
}

# The unified driver also links four modules outside native-hs.
# Check them individually so unrelated oracle edits do not invalidate it.
entry_check_stage1_exe_fresh() {
  local artifact="$1" base f
  entry_check_artifact_fresh "${artifact}" "stage1 exe:ghc" "${REPO}/native-hs"
  for base in Driver Json Export GhcCompatAdapter; do
    if [[ "$base" == Driver ]]; then
      f="${REPO}/frontend/app/GhcJvm/Frontend/Driver.hs"
    else
      f="${REPO}/frontend/src/GhcJvm/Frontend/${base}.hs"
    fi
    [[ -f "${f}" ]] \
      || entry_fail "freshness: linked stage1 source '${f}' is missing; refusing exe-ghc jar lane (rebuild stage1 from a complete tree)"
    entry_check_artifact_fresh "${artifact}" "stage1 exe:ghc frontend/${base}.hs" "${f}"
  done
}

entry_log() {
  printf '%s\n' "$*" >&2
}

# Link-schema freshness for a production boot jar: the jar's
# .link.json manifests are decoded by LinkMetadata (schema 3), so a
# boot jar older than that source is stale even when the RTS tree
# is unchanged. Guarded on the source existing so path-limited
# hermetic copies without native-hs/driver keep prior behaviour.
entry_check_link_schema_fresh() {
  local artifact="$1" src="${REPO}/native-hs/driver/LinkMetadata.hs"
  [[ -f "${src}" ]] || return 0
  entry_check_artifact_fresh "${artifact}" "production boot jar link schema" "${src}"
}

# Installed harness boot-jar preflight (INV-COMP-008): refuse a
# stale v2-era (or placeholder/non-zip) boot jar HERE, before any
# expensive closure generation, by validating every .link.json with
# production_boot_closure.py --validate (pinned ghc-jvm-link
# schema 3). A missing validator fails closed -- never an empty
# placeholder pass for a real preflight.
entry_validate_installed_boot_jar() {
  local jar="$1" helper out
  helper="${REPO}/scripts/production_boot_closure.py"
  [[ -f "${helper}" ]] \
    || entry_fail "installed harness boot jar preflight: missing validator '${helper}'; refusing exe-ghc jar lane (want pinned ghc-jvm-link schema 3 validation; no empty placeholder)"
  [[ -s "${jar}" ]] \
    || entry_fail "installed harness boot jar preflight: '${jar}' is missing or empty; want a pinned ghc-jvm-link schema 3 boot jar (rebuild/reinstall it first)"
  if ! out="$(python3 "${helper}" --validate "${jar}" 2>&1)"; then
    entry_fail "stale installed harness boot jar '${jar}': not pinned ghc-jvm-link schema 3 -- ${out}; rebuild/reinstall the boot jar before closure generation (refusing before expensive builds)"
  fi
  entry_log "preflight: ${out}"
}

# SHA-256 hex of a file via shasum/sha256sum ("" when neither exists).
entry_sha256_file() {
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$1" 2>/dev/null | cut -d' ' -f1
  elif command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" 2>/dev/null | cut -d' ' -f1
  else
    printf ''
  fi
}

# Print the single 64-hex KEY[:=] value in evidence file $1, else fail.
entry_evidence_single_value() {
  local hits n
  hits="$(grep -E "^$2[:=][[:space:]]*[0-9a-f]{64}$" "$1" 2>/dev/null || true)"
  n="$(printf '%s\n' "${hits}" | grep -c . || true)"
  [[ "${n}" == "1" ]] || return 1
  printf '%s' "${hits}" | grep -o -E '[0-9a-f]{64}$'
}

# Shared production boot-jar receipt binding (INV-COMP-008) for every
# exe-ghc entrypoint: ONE validator, no per-wrapper copies. JAR must
# bind to the selected EXE and to the live compiler+RTS digests.
# Selection is preferential and fail-closed (first selection binds,
# any drift refuses, never a fallback search):
#   1. <jar>.producer-sha256 beside the chosen jar wins when present
#      (the direct production_boot_jar.sh --out / install-demo path,
#      which has no producer-evidence.txt): a regular non-symlink
#      ASCII file of exactly three LF lines -- ghc-jvm-link=3,
#      exe_sha256=<64 lowercase hex>, jar_sha256=<64 lowercase hex> --
#      rehashed against the actual selected exe/jar bytes. Pure
#      shell; no Python in the installation path.
#   2. Otherwise the .build/boot-archive producer receipt binds: the
#      first existing producer receipt (production, then legacy) must
#      pass boot_archive_stamp.py verify-receipt (token hashes the
#      sibling evidence, both live digests, exact sibling jar), and
#      the evidence exe_ghc_sha256/archive_sha256 must equal the
#      selected exe/jar bytes. Present sibling epoch/archive stamps
#      must agree with the evidence.
# RTS freshness is anchored by the existing timestamp guards plus
# verify-receipt's closure fingerprinting of live digests.
entry_validate_production_boot_receipt() {
  local jar="$1" exe="$2" sidecar="" bootdir="" receipt="" ev="" tok="" side=""
  local exe_want="" jar_want="" line="" n=0 l1="" l2="" l3=""
  [[ -f "${jar}" && -f "${exe}" ]] \
    || entry_fail "stale production boot jar: selected jar '${jar}' or exe '${exe}' is missing; refusing before closure/runner work"
  if [[ -d "${REPO}/jvm/rts/src" ]]; then
    entry_check_artifact_fresh "${jar}" "production boot jar" "${REPO}/jvm/rts/src"
  fi
  entry_check_link_schema_fresh "${jar}"
  sidecar="${jar}.producer-sha256"
  if [[ -e "${sidecar}" || -L "${sidecar}" ]]; then
    [[ -f "${sidecar}" && ! -L "${sidecar}" ]] \
      || entry_fail "stale production boot jar '${jar}': producer sidecar '${sidecar}' must be a regular file (no symlinks); refusing before closure/runner work"
    while IFS= read -r line || [[ -n "${line}" ]]; do
      n=$((n + 1))
      case "${n}" in
        1) l1="${line}" ;; 2) l2="${line}" ;; 3) l3="${line}" ;;
      esac
    done < "${sidecar}"
    [[ "${n}" == "3" && -z "$(tail -c 1 "${sidecar}" 2>/dev/null)" \
       && "${l1}" == "ghc-jvm-link=3" \
       && "${l2}" =~ ^exe_sha256=[0-9a-f]{64}$ \
       && "${l3}" =~ ^jar_sha256=[0-9a-f]{64}$ ]] \
      || entry_fail "stale production boot jar '${jar}': producer sidecar '${sidecar}' must be exactly three LF lines (ghc-jvm-link=3, exe_sha256=<64 lowercase hex>, jar_sha256=<64 lowercase hex>); refusing before closure/runner work"
    [[ "${l2#exe_sha256=}" == "$(entry_sha256_file "${exe}")" ]] \
      || entry_fail "stale production boot jar '${jar}': producer sidecar exe_sha256 does not match selected exe '${exe}'; refusing before closure/runner work"
    [[ "${l3#jar_sha256=}" == "$(entry_sha256_file "${jar}")" ]] \
      || entry_fail "stale production boot jar '${jar}': producer sidecar jar_sha256 does not match selected jar bytes; refusing before closure/runner work"
    entry_log "preflight: producer sidecar '${sidecar}' binds '${jar}' to the selected exe"
    return 0
  fi
  bootdir="$(entry_build_root)/boot-archive"
  if [[ -e "${bootdir}/production-boot-producer-receipt.sha256" ]]; then
    receipt="${bootdir}/production-boot-producer-receipt.sha256"
  elif [[ -e "${bootdir}/boot-archive-producer-receipt.sha256" ]]; then
    receipt="${bootdir}/boot-archive-producer-receipt.sha256"
  elif [[ -e "${bootdir}/producer-evidence.txt" ]]; then
    receipt="${bootdir}/production-boot-producer-receipt.sha256"
  else
    entry_fail "stale production boot jar '${jar}': no producer sidecar '${sidecar}' beside the chosen jar and no .build/boot-archive producer receipt under '${bootdir}'; refusing before closure/runner work (run make prepare-boot-archive-data or produce the jar via scripts/production_boot_jar.sh --out with its sidecar)"
  fi
  ev="${bootdir}/producer-evidence.txt"
  [[ -f "${ev}" && ! -L "${ev}" && -f "${receipt}" && ! -L "${receipt}" ]] \
    || entry_fail "stale production boot jar '${jar}': incomplete production receipt in '${bootdir}' (regular producer-evidence.txt and producer receipt required); refusing before closure/runner work"
  entry_boot_receipt_legit "${receipt}" \
    || entry_fail "stale production boot jar '${jar}': selected production receipt '${receipt}' fails verify-receipt against live compiler+RTS digests and its evidence pair; refusing before closure/runner work (rebuild with make prepare-boot-archive-data)"
  exe_want="$(entry_evidence_single_value "${ev}" exe_ghc_sha256)" \
    || entry_fail "stale production boot jar '${jar}': producer evidence '${ev}' lacks a single exe_ghc_sha256 stamp; refusing before closure/runner work"
  jar_want="$(entry_evidence_single_value "${ev}" archive_sha256)" \
    || entry_fail "stale production boot jar '${jar}': producer evidence '${ev}' lacks a single archive_sha256 stamp; refusing before closure/runner work"
  [[ "$(entry_sha256_file "${exe}")" == "${exe_want}" ]] \
    || entry_fail "stale production boot jar '${jar}': selected exe '${exe}' does not hash to the receipt exe_ghc_sha256; refusing before closure/runner work (rebuild the production boot archive with make prepare-boot-archive-data)"
  [[ "$(entry_sha256_file "${jar}")" == "${jar_want}" ]] \
    || entry_fail "stale production boot jar '${jar}': selected jar does not hash to the receipt archive_sha256 in '${ev}'; refusing before closure/runner work (rebuild the production boot archive with make prepare-boot-archive-data)"
  if [[ -e "${bootdir}/.boot-epoch.sha256" ]]; then
    side="${bootdir}/.boot-epoch.sha256"
    tok="$(entry_stamp_token "${side}")" \
      || entry_fail "stale production boot jar '${jar}': boot epoch '${side}' is not a single 64-hex token; refusing before closure/runner work"
    [[ "${tok}" == "$(entry_evidence_single_value "${ev}" compiler_rts_source_sha256)" ]] \
      || entry_fail "stale production boot jar '${jar}': boot epoch '${side}' disagrees with receipt compiler_rts_source_sha256; refusing before closure/runner work"
  fi
  if [[ -e "${bootdir}/boot-archive.jar.sha256" ]]; then
    side="${bootdir}/boot-archive.jar.sha256"
    tok="$(entry_stamp_token "${side}")" \
      || entry_fail "stale production boot jar '${jar}': archive stamp '${side}' is not a single 64-hex token; refusing before closure/runner work"
    [[ "${tok}" == "${jar_want}" ]] \
      || entry_fail "stale production boot jar '${jar}': archive stamp '${side}' != receipt archive_sha256; refusing before closure/runner work"
  fi
  entry_log "preflight: production boot receipt '${receipt}' binds '${jar}' to the selected exe and live compiler+RTS source+bytecode digests"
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

# Print the exact HEAD commit SHA (40-hex) or fail closed. Callers
# stamp this captured value so a HEAD move between preflight and
# receipt/plan printing can never skew the recorded pin.
entry_head_commit() {
  local head
  head="$(git rev-parse HEAD 2>/dev/null)" \
    || entry_fail "cannot read git HEAD (no .git or unborn HEAD; cannot stamp exact commit SHA)"
  case "${head}" in
    *[!0-9a-f]* | "")
      entry_fail "cannot read git HEAD: '${head}' is not a hex commit SHA"
      ;;
  esac
  if [[ "${#head}" -lt 40 ]]; then
    entry_fail "cannot read git HEAD: '${head}' is not a full commit SHA"
  fi
  printf '%s\n' "${head}"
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

# True when $1 (a java binary) banners the wanted flavor at major
# 25. The banner, not the path, decides: a Temurin-21 JAVA_HOME must
# not pass for a 25 lane, and a store path hash must not fake "25".
# Hermetic seams: ENTRYPOINT_NIX_STORE (default /nix/store) and
# ENTRYPOINT_JVM_DIR (default /Library/JavaVirtualMachines).
entry_jdk_matches() {
  local java_bin="$1" flavor="$2" banner home
  [[ -x "${java_bin}" ]] || return 1
  home="$(dirname "$(dirname "${java_bin}")")"
  banner="$("${java_bin}" -version 2>&1)" || banner=""
  case "${banner}" in
    *'"25'* | *'Temurin-25'* | *'GraalVM 25'* | *'Temurin 25'* | *' 25+'*) ;;
    *) return 1 ;;
  esac
  case "${flavor}" in
    temurin)
      case "${banner} ${home}" in *[Tt]emurin*) return 0 ;; *) return 1 ;; esac
      ;;
    graal)
      case "${banner} ${home}" in *[Gg]raal*) return 0 ;; *) return 1 ;; esac
      ;;
    *) return 1 ;;
  esac
}

# Resolve JAVA_HOME for a JVM flavor (temurin|graal). Prints the dir.
# A matching $JAVA_HOME wins; a JAVA_HOME naming a nonexistent JDK
# fails fast (broken explicit setting), while a valid JDK of the
# wrong flavor/major only warns and falls through (remote builders
# export a Temurin JAVA_HOME into graal lanes, and perf-wave "all"
# needs both flavors in one run). Then PATH, macOS JVM dirs, then
# the Nix store. Fails closed when no candidate banners flavor+25.
entry_resolve_jdk() {
  local flavor="$1" cand home pat reason=""
  case "${flavor}" in
    temurin) pat='*temurin*25*' ;;
    graal) pat='*graalvm*25*' ;;
    *) entry_fail "unknown JDK flavor '${flavor}' (want temurin|graal)" ;;
  esac
  if [[ -n "${JAVA_HOME:-}" ]]; then
    if [[ ! -x "${JAVA_HOME}/bin/java" ]]; then
      entry_fail "no ${flavor} 25 JDK: JAVA_HOME='${JAVA_HOME}' has no bin/java (set JAVA_HOME to a valid ${flavor} 25 JDK or unset it)"
    elif entry_jdk_matches "${JAVA_HOME}/bin/java" "${flavor}"; then
      printf '%s\n' "${JAVA_HOME}"
      return 0
    else
      reason="JAVA_HOME='${JAVA_HOME}' is not a ${flavor} 25 JDK"
    fi
    entry_log "preflight: ignoring ${reason}; searching for a ${flavor} 25 JDK"
  fi
  cand="$(command -v java 2>/dev/null || true)"
  if [[ -n "${cand}" ]] && entry_jdk_matches "${cand}" "${flavor}"; then
    home="$(dirname "$(dirname "${cand}")")"
    printf '%s\n' "${home}"
    return 0
  fi
  for cand in "${ENTRYPOINT_JVM_DIR:-/Library/JavaVirtualMachines}/"${pat}.jdk/Contents/Home; do
    if entry_jdk_matches "${cand}/bin/java" "${flavor}"; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  for cand in "${ENTRYPOINT_NIX_STORE:-/nix/store}/"${pat}; do
    if entry_jdk_matches "${cand}/bin/java" "${flavor}"; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  entry_fail "no ${flavor} 25 JDK: ${reason:-no candidate matched} (set JAVA_HOME to a ${flavor} 25 JDK with bin/java)"
}

# True when $1 is an executable python importing jsonschema. The
# bench chain reaches the validator through the target compiler, so
# this probe (not a path sniff) is the preflight gate: it catches a
# mismatched PYTHONPATH/site-packages pairing on remote builders.
entry_python_ok() {
  [[ -x "$1" ]] || return 1
  "$1" -c 'import jsonschema' >/dev/null 2>&1
}

# Resolve the python for perf/runner legs. Prints the binary.
# Explicit $PYTHON must pass the jsonschema probe or fail fast;
# else PATH, the Nix profiles, then Nix-store python3.12/3.13.
# ENTRYPOINT_NIX_STORE overrides the store root (hermetic seam).
entry_resolve_python() {
  local cand
  if [[ -n "${PYTHON:-}" ]]; then
    [[ -x "${PYTHON}" ]] \
      || entry_fail "PYTHON='${PYTHON}' is missing or not executable (need a Nix python3 that imports jsonschema)"
    entry_python_ok "${PYTHON}" \
      || entry_fail "PYTHON='${PYTHON}' cannot import jsonschema (need the pinned Nix python; sanitize PYTHONPATH or unset PYTHON)"
    printf '%s\n' "${PYTHON}"
    return 0
  fi
  for cand in "$(command -v python3 2>/dev/null || true)" \
    "${HOME}/.nix-profile/bin/python3" \
    "/nix/var/nix/profiles/default/bin/python3" \
    "${ENTRYPOINT_NIX_STORE:-/nix/store}"/*python3.13*/bin/python3 \
    "${ENTRYPOINT_NIX_STORE:-/nix/store}"/*python3.12*/bin/python3 \
    "${ENTRYPOINT_NIX_STORE:-/nix/store}"/*python3.11*/bin/python3; do
    if entry_python_ok "${cand}"; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  entry_fail "no python3 with jsonschema on PATH, in the Nix profiles or store (enter nix develop or export PYTHON=<nix python3 with jsonschema>)"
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

entry_boot_receipt_candidates() {
  local root="$1" cand
  for cand in \
    "${root}/boot-archive/boot-native-receipt.json" \
    "${root}/boot-archive/boot-archive-producer-receipt.sha256" \
    "${root}/boot-archive/production-boot-producer-receipt.sha256" \
    "${root}/boot-archive/validation-receipt.json" \
    "${root}/boot-archive/.boot-epoch.sha256" \
    "${root}/validation-receipt.json" \
    "${root}/.boot-epoch.sha256"; do
    if [[ -f "${cand}" ]]; then
      printf '%s\n' "${cand}"
    fi
  done
  return 0
}

entry_find_boot_receipt() {
  local root="$1" cand
  while IFS= read -r cand; do
    printf '%s\n' "${cand}"
    return 0
  done < <(entry_boot_receipt_candidates "${root}")
  return 1
}

# Live ghc-jvm-link schema 3 boot epoch: the compiler_rts_source_sha256
# digest boot_archive_stamp.py computes over the current unified
# toolchain sources (INV-COMP-008). Cached per shell; empty on failure.
entry_live_boot_epoch() {
  local boot_repo helper out live
  if [[ "${ENTRY_LIVE_BOOT_EPOCH_TRIED:-}" == "1" ]]; then
    printf '%s\n' "${ENTRY_LIVE_BOOT_EPOCH:-}"
    return 0
  fi
  ENTRY_LIVE_BOOT_EPOCH_TRIED=1
  ENTRY_LIVE_BOOT_EPOCH=""
  boot_repo="$(entry_repo_root)" || return 0
  helper="${boot_repo}/scripts/boot_archive_stamp.py"
  [[ -f "${helper}" ]] || return 0
  out="$(python3 "${helper}" compute --root "${boot_repo}" 2>/dev/null)" || return 0
  live="$(printf '%s\n' "${out}" \
    | grep -o -E '"compiler_rts_source_sha256"[[:space:]]*:[[:space:]]*"[0-9a-f]{64}"' \
    | grep -o -E '[0-9a-f]{64}' | head -n 1)" || live=""
  ENTRY_LIVE_BOOT_EPOCH="${live}"
  printf '%s\n' "${live}"
}

# Print the file's single 64-hex token (whitespace ignored) or fail.
entry_stamp_token() {
  local token
  token="$(tr -d '[:space:]' < "$1" 2>/dev/null)" || return 1
  [[ -n "${token}" ]] || return 1
  case "${token}" in *[!0-9a-f]*) return 1 ;; esac
  [[ "${#token}" == "64" ]] || return 1
  printf '%s\n' "${token}"
}

# Acceptability of one discovered boot receipt (INV-COMP-008):
# delegated to boot_archive_stamp.py verify-receipt, which rechecks
# the receipt's full binding chain against the live toolchain --
# producer receipts must hash the sibling producer-evidence.txt,
# which must stamp BOTH the live source and bytecode digests and
# bind the exact sibling boot-archive.jar (and the emitted legacy
# manifest when present/required); .boot-epoch.sha256 must equal
# the live source digest backed by that evidence pair; native and
# validation receipts must carry their exact producer shapes with
# referenced hashes rechecked. Unknown, unparseable, or merely
# 64-hex receipts never establish freshness. Returns 0 iff the
# selected receipt verifies; a missing helper fails closed.
entry_boot_receipt_legit() {
  local receipt="$1" boot_repo helper
  boot_repo="$(entry_repo_root)" || return 1
  helper="${boot_repo}/scripts/boot_archive_stamp.py"
  [[ -f "${helper}" ]] || return 1
  python3 "${helper}" verify-receipt --receipt "${receipt}" --root "${boot_repo}" >/dev/null 2>&1
}

# Freshness for JVM lanes. Receipts are discovered in the build
# root, its fleet golden-build snapshot, and the remote
# boot-snapshots (ENTRYPOINT_BOOT_SNAPSHOTS, colon-separated,
# defaults to the d3/d4/d5 snapshot dirs), in priority order. The
# first root carrying any candidate is the selected root and its
# first candidate is the selected receipt: it must verify
# cryptographically (see entry_boot_receipt_legit and
# boot_archive_stamp.py verify-receipt) or the lane refuses at
# once -- no other receipt substitutes after a binding fails, and
# a stale sibling .boot-epoch.sha256 in the selected root cannot
# hide behind a valid producer receipt (or vice versa). Nothing
# under jvm/ may be newer than the selected receipt.
# Stale/missing/unverifiable fail closed before any build minute
# is spent.
entry_check_jvm_build_fresh() {
  local build_root receipt="" root rest snaps newer cand epoch token live
  build_root="$(entry_build_root)"
  snaps="${ENTRYPOINT_BOOT_SNAPSHOTS:-/private/tmp/d3-boot-snap:/private/tmp/d4-boot-snap:/private/tmp/d5-boot-snap:/tmp/d3-boot-snap:/tmp/d4-boot-snap:/tmp/d5-boot-snap}"
  rest="${build_root}:${build_root}/fleet/golden-build:${snaps}"
  while [[ -n "${rest}" && -z "${receipt}" ]]; do
    case "${rest}" in
      *:*)
        root="${rest%%:*}"
        rest="${rest#*:}"
        ;;
      *)
        root="${rest}"
        rest=""
        ;;
    esac
    [[ -n "${root}" ]] || continue
    while IFS= read -r cand; do
      [[ -n "${cand}" ]] || continue
      receipt="${cand}"
      break
    done < <(entry_boot_receipt_candidates "${root}")
  done
  if [[ -z "${receipt}" ]]; then
    entry_fail "stale build: no boot-archive receipt under ${build_root}/boot-archive, ${build_root}/fleet/golden-build or the boot-snapshots (run make prepare-boot-archive first)"
  fi
  if ! entry_boot_receipt_legit "${receipt}"; then
    entry_fail "stale build: selected snapshot receipt '${receipt}' is stale/unverifiable (want a producer receipt hashing producer-evidence.txt stamped with both live ghc-jvm-link schema 3 compiler_rts_source_sha256 and compiler_rts_bytecode_sha256 over the exact boot-archive.jar, a boot epoch backed by that evidence pair, or a known-shape native/validation receipt rechecking its referenced hashes -- no other receipt substitutes after this binding fails; run make prepare-boot-archive first)"
  fi
  for epoch in "${root}/.boot-epoch.sha256" "${root}/boot-archive/.boot-epoch.sha256"; do
    [[ -f "${epoch}" && "${epoch}" != "${receipt}" ]] || continue
    token="$(entry_stamp_token "${epoch}")" || token=""
    live="$(entry_live_boot_epoch)" || live=""
    if [[ -z "${live}" || "${token}" != "${live}" ]]; then
      entry_fail "stale build: sibling epoch '${epoch}' in the selected snapshot root does not match the live ghc-jvm-link schema 3 compiler_rts_source_sha256; refusing stale/unverifiable snapshot receipt '${receipt}' (rebuild the boot archive first)"
    fi
  done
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

# Absolute form of $1 (relative paths stay relative to $PWD, never
# canonicalised: a pinned path must be reported back exactly).
entry_absolute_path() {
  case "$1" in
    /*) printf '%s\n' "$1" ;;
    *) printf '%s/%s\n' "${PWD}" "$1" ;;
  esac
}

entry_first_file() {
  local cand
  for cand in "$@"; do
    if [[ -f "${cand}" ]]; then printf '%s\n' "${cand}"; return 0; fi
  done
  return 1
}

entry_first_dir_with_file() {
  local marker="$1" cand; shift
  for cand in "$@"; do
    if [[ -f "${cand}/${marker}" ]]; then printf '%s\n' "${cand}"; return 0; fi
  done
  return 1
}

entry_first_existing_dir() {
  local cand
  for cand in "$@"; do
    if [[ -d "${cand}" ]]; then printf '%s\n' "${cand}"; return 0; fi
  done
  return 1
}

# Resolve the unified exe:ghc production stage for $1 (the repo root):
# the stage1 binary, the production boot jar, and the four
# JvmProductionJarInputs vars. Discovery only -- no validation and no
# dry-run gating here; callers keep their own fail-closed diagnostics
# (which differ) on top of the resolved values.
#
# Return channel is globals (exports would be lost to a caller using
# command substitution): ENTRY_PROD_EXE_GHC, ENTRY_PROD_BOOT_JAR,
# ENTRY_PROD_STAGE, ENTRY_PROD_RTS_CLASSES, ENTRY_PROD_BCPROV_JAR,
# ENTRY_PROD_NATIVE_DIR, ENTRY_PROD_LICENSES_DIR ("" when unresolved)
# and ENTRY_PROD_BUILD_ROOTS (space-joined search roots, for caller
# diagnostics). Found values are also exported as GHC_JVM_EXE_GHC /
# GHC_JVM_EXE, GHC_JVM_PRODUCTION_BOOT_JAR and the four GHC_JVM_*
# production vars, exactly as the wrappers exported them before.
#
# Search order (unchanged): env pins win verbatim (absolutised via
# entry_absolute_path; a pinned exe path is authoritative and never
# silently substituted), then .build/goal0037/stage1/ghc here and in
# the main checkout behind a sparse worktree; the boot jar and the
# packager inputs come from the entry build root and ancestors'
# .build roots, preferring a complete production-stage/ tree
# (rts-classes/, deps/bcprov-jdk18on-1.83.jar, nativedir/, licenses/)
# and then the per-var staged fallbacks.
entry_resolve_production_assets() {
  local project_dir="$1" cand common main_repo anc parent root stage rel
  # roots/cands are only ever expanded after at least one element has
  # been appended (the entry build root, resp. one entry per root),
  # so "${arr[@]}" is safe under bash 3.2 `set -u` (no empty arrays).
  local roots=() cands=()
  ENTRY_PROD_EXE_GHC="" ENTRY_PROD_BOOT_JAR="" ENTRY_PROD_STAGE=""
  ENTRY_PROD_RTS_CLASSES="" ENTRY_PROD_BCPROV_JAR=""
  ENTRY_PROD_NATIVE_DIR="" ENTRY_PROD_LICENSES_DIR=""
  ENTRY_PROD_BUILD_ROOTS=""
  for cand in "${GHC_JVM_EXE_GHC:-}" "${GHC_JVM_EXE:-}"; do
    if [[ -n "${cand}" ]]; then ENTRY_PROD_EXE_GHC="$(entry_absolute_path "${cand}")"; break; fi
  done
  if [[ -z "${ENTRY_PROD_EXE_GHC}" && -x "${project_dir}/.build/goal0037/stage1/ghc" ]]; then
    ENTRY_PROD_EXE_GHC="$(entry_absolute_path "${project_dir}/.build/goal0037/stage1/ghc")"
  fi
  if [[ -z "${ENTRY_PROD_EXE_GHC}" ]]; then
    common="$(git -C "${project_dir}" rev-parse --git-common-dir 2>/dev/null || true)"
    if [[ -n "${common}" ]]; then
      case "${common}" in /*) ;; *) common="${project_dir}/${common}" ;; esac
      main_repo="$(cd "${common}/.." && pwd)"
      cand="${main_repo}/.build/goal0037/stage1/ghc"
      [[ -x "${cand}" ]] && ENTRY_PROD_EXE_GHC="$(entry_absolute_path "${cand}")"
    fi
  fi
  if [[ -n "${ENTRY_PROD_EXE_GHC}" ]]; then
    export GHC_JVM_EXE_GHC="${ENTRY_PROD_EXE_GHC}"
    export GHC_JVM_EXE="${ENTRY_PROD_EXE_GHC}"
  fi
  roots=("$(entry_build_root)")
  anc="${project_dir}"
  while [[ "${anc}" != "/" ]]; do
    roots+=("${anc}/.build")
    parent="$(dirname "${anc}")"
    [[ "${parent}" != "${anc}" ]] || break
    anc="${parent}"
  done
  ENTRY_PROD_BUILD_ROOTS="${roots[*]}"
  if [[ -n "${GHC_JVM_PRODUCTION_BOOT_JAR:-}" ]]; then
    ENTRY_PROD_BOOT_JAR="$(entry_absolute_path "${GHC_JVM_PRODUCTION_BOOT_JAR}")"
  else
    for root in "${roots[@]}"; do
      for rel in production-boot.jar production-boot/boot.jar production-boot/production-boot.jar goal0037/production-boot.jar; do
        if [[ -s "${root}/${rel}" ]]; then ENTRY_PROD_BOOT_JAR="${root}/${rel}"; break 2; fi
      done
    done
  fi
  if [[ -n "${ENTRY_PROD_BOOT_JAR}" ]]; then
    export GHC_JVM_PRODUCTION_BOOT_JAR="${ENTRY_PROD_BOOT_JAR}"
  fi
  for root in "${roots[@]}"; do
    stage="${root}/production-stage"
    if [[ -s "${stage}/rts-classes/ghcjvm/rts/JarMain.class" \
       && -s "${stage}/deps/bcprov-jdk18on-1.83.jar" \
       && -f "${stage}/nativedir/native.json" \
       && -d "${stage}/licenses" \
       && -n "$(find "${stage}/licenses" -type f -print 2>/dev/null | head -n 1)" ]]; then
      ENTRY_PROD_STAGE="${stage}"
      break
    fi
  done
  if [[ -n "${GHC_JVM_RTS_CLASSES:-}" ]]; then
    ENTRY_PROD_RTS_CLASSES="$(entry_absolute_path "${GHC_JVM_RTS_CLASSES}")"
  elif [[ -n "${ENTRY_PROD_STAGE}" ]]; then
    ENTRY_PROD_RTS_CLASSES="${ENTRY_PROD_STAGE}/rts-classes"
  else
    cands=()
    for root in "${roots[@]}"; do
      cands+=("${root}/production-stage/rts-classes" "${root}/jvm/rts" "${root}/jvm/rts-classes")
    done
    ENTRY_PROD_RTS_CLASSES="$(entry_first_dir_with_file "ghcjvm/rts/JarMain.class" "${cands[@]}" || true)"
  fi
  if [[ -n "${GHC_JVM_BCPROV_JAR:-}" ]]; then
    ENTRY_PROD_BCPROV_JAR="$(entry_absolute_path "${GHC_JVM_BCPROV_JAR}")"
  elif [[ -n "${ENTRY_PROD_STAGE}" ]]; then
    ENTRY_PROD_BCPROV_JAR="${ENTRY_PROD_STAGE}/deps/bcprov-jdk18on-1.83.jar"
  else
    cands=("${project_dir}/deps/bcprov-jdk18on-1.83.jar")
    for root in "${roots[@]}"; do
      cands+=("${root}/production-stage/deps/bcprov-jdk18on-1.83.jar" "${root}/deps/bcprov-jdk18on-1.83.jar")
    done
    ENTRY_PROD_BCPROV_JAR="$(entry_first_file "${cands[@]}" || true)"
  fi
  if [[ -n "${GHC_JVM_NATIVE_DIR:-}" ]]; then
    ENTRY_PROD_NATIVE_DIR="$(entry_absolute_path "${GHC_JVM_NATIVE_DIR}")"
  elif [[ -n "${ENTRY_PROD_STAGE}" ]]; then
    ENTRY_PROD_NATIVE_DIR="${ENTRY_PROD_STAGE}/nativedir"
  else
    cands=()
    for root in "${roots[@]}"; do
      cands+=("${root}/production-stage/nativedir" "${root}/demo-stage/nativedir" "${root}/jar-hello-stage/nativedir")
    done
    ENTRY_PROD_NATIVE_DIR="$(entry_first_dir_with_file "native.json" "${cands[@]}" || true)"
  fi
  if [[ -n "${GHC_JVM_LICENSES_DIR:-}" ]]; then
    ENTRY_PROD_LICENSES_DIR="$(entry_absolute_path "${GHC_JVM_LICENSES_DIR}")"
  elif [[ -n "${ENTRY_PROD_STAGE}" ]]; then
    ENTRY_PROD_LICENSES_DIR="${ENTRY_PROD_STAGE}/licenses"
  else
    cands=()
    for root in "${roots[@]}"; do
      cands+=("${root}/production-stage/licenses" "${root}/demo-stage/licenses" "${root}/jar-hello-stage/licenses")
    done
    ENTRY_PROD_LICENSES_DIR="$(entry_first_existing_dir "${cands[@]}" || true)"
  fi
  if [[ -n "${ENTRY_PROD_RTS_CLASSES}" ]]; then export GHC_JVM_RTS_CLASSES="${ENTRY_PROD_RTS_CLASSES}"; fi
  if [[ -n "${ENTRY_PROD_BCPROV_JAR}" ]]; then export GHC_JVM_BCPROV_JAR="${ENTRY_PROD_BCPROV_JAR}"; fi
  if [[ -n "${ENTRY_PROD_NATIVE_DIR}" ]]; then export GHC_JVM_NATIVE_DIR="${ENTRY_PROD_NATIVE_DIR}"; fi
  if [[ -n "${ENTRY_PROD_LICENSES_DIR}" ]]; then export GHC_JVM_LICENSES_DIR="${ENTRY_PROD_LICENSES_DIR}"; fi
  # ENTRY_PROD_* globals are the return channel read by callers.
  : "${ENTRY_PROD_BUILD_ROOTS}" "${ENTRY_PROD_STAGE}"
  return 0
}
