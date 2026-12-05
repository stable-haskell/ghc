#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# install_release.sh - production-grade POSIX `curl | sh` installer for
# ghc-jvm release archives (`ghc-jvm-<version>-<target>.tar.gz`).
#
# This script is disjoint from `scripts/install_dropin_toolchain.sh` (which
# installs a locally built ghcd-backed tree into a prefix). This script
# performs a user-side install of a *published release bundle*: it detects
# OS/arch/libc, downloads the archive plus its SHA-256 checksum (and any
# detached GPG/Cosign signatures), verifies everything BEFORE touching the
# prefix, stages atomically, then updates the user's PATH rc block
# idempotently.
#
# Pure POSIX sh (`set -eu`, no bashisms; clean under `dash -n` and
# `shellcheck -s sh`). Zero Python on this path (INV-COMP-006): POSIX sh
# plus `curl`/`wget`/`cp`, `tar`, `mkdir`, `grep`, `awk`, `sort`, `find`,
# and `sha256sum`/`shasum` only.
#
# All argument and checksum validation happens BEFORE anything is created,
# so a bad invocation or a checksum/signature mismatch fails closed with a
# nonzero exit and leaves zero partial state behind. Re-running over an
# existing prefix is idempotent: files are overwritten in place and the
# install manifest is byte-identical.
#
# GPG note: when `<archive>.asc` (or `.sig`) is published next to the
# archive and `gpg` is installed, the detached signature is verified and a
# failure fails the install closed. Import the release key first
# (`gpg --import release-key.asc`). When no signature is published, or no
# verifier is installed, the installer says so and the mandatory SHA-256
# check still gates the install.
#
# Cosign note: when `<archive>.sigbundle` is published and `cosign` is
# installed, `cosign verify-blob --bundle` must pass or the install fails
# closed; otherwise the installer notes the skip and the SHA-256 gate still
# applies.
#
# Examples:
#   curl -fsSL https://github.com/zw3rk/jvm-ghc/releases/download/v0.1.0/install_release.sh | sh -s -- --prefix "$HOME/.local"
#   sh install_release.sh --prefix /opt/ghc-jvm --version 0.1.0 --yes
#   sh install_release.sh --prefix /opt/ghc-jvm --verify-only
#   sh install_release.sh --prefix /opt/ghc-jvm --uninstall
set -eu

PROG="install_release.sh"
DEFAULT_VERSION="0.1.0"
DOWNLOAD_ROOT="https://github.com/zw3rk/jvm-ghc/releases/download"
MANIFEST_NAME="release-install-manifest.txt"
RC_BEGIN="# >>> ghc-jvm installer >>>"
RC_END="# <<< ghc-jvm installer <<<"

PREFIX=""
VERSION="$DEFAULT_VERSION"
BASE_URL=""
DRY_RUN=0
ASSUME_YES=0
DO_UNINSTALL=0
VERIFY_ONLY=0
NO_MODIFY_PATH=0

STAGE_DIR=""
HASH_PROG=""

die() {
  printf '%s\n' "$PROG: error: $1" >&2
  exit "${2:-1}"
}

warn() {
  printf '%s\n' "$PROG: warning: $1" >&2
}

info() {
  printf '%s\n' "$PROG: $1"
}

usage() {
  if [ "${1-}" != "" ]; then
    printf '%s\n' "$PROG: error: $1" >&2
  fi
  cat >&2 <<'EOF'
usage: install_release.sh [options]
  --prefix <dir>    destination prefix (default: $HOME/.local); $PREFIX/bin/ holds the tools
  --version <ver>   release version (default: 0.1.0)
  --base-url <url>  directory holding the release files (default: download root + /v<ver>);
                    supports https://, http:// and file:// (local fixtures, tests)
  --dry-run         print the install plan (target, URLs, prefix, rc files) and change nothing
  --yes, -y         assume yes to prompts (non-interactive curl | sh use)
  --uninstall       remove a previous install at --prefix (manifest-driven) and exit
  --verify-only     re-verify an existing install at --prefix (no network) and exit
  --no-modify-path skip PATH rc block updates (~/.profile, ~/.zprofile, ~/.bashrc)
  --help, -h        print this help and exit
EOF
  if [ "${1-}" != "" ]; then exit 2; else exit 0; fi
}

while [ "$#" -gt 0 ]; do
  case "$1" in
    --prefix)
      if [ "${2-}" = "" ]; then usage "missing directory for --prefix"; fi
      PREFIX="$2"; shift 2 ;;
    --prefix=*) PREFIX="${1#--prefix=}"; shift ;;
    --version)
      if [ "${2-}" = "" ]; then usage "missing value for --version"; fi
      VERSION="$2"; shift 2 ;;
    --version=*) VERSION="${1#--version=}"; shift ;;
    --base-url)
      if [ "${2-}" = "" ]; then usage "missing URL for --base-url"; fi
      BASE_URL="$2"; shift 2 ;;
    --base-url=*) BASE_URL="${1#--base-url=}"; shift ;;
    --dry-run) DRY_RUN=1; shift ;;
    --yes|-y) ASSUME_YES=1; shift ;;
    --uninstall) DO_UNINSTALL=1; shift ;;
    --verify-only) VERIFY_ONLY=1; shift ;;
    --no-modify-path) NO_MODIFY_PATH=1; shift ;;
    -h|--help) usage ;;
    --) shift; break ;;
    --*) usage "refusing unknown flag $1" ;;
    -*) usage "refusing unknown flag $1" ;;
    *) usage "refusing unexpected argument $1" ;;
  esac
done

if [ "$#" -gt 0 ]; then
  usage "refusing unexpected argument $1"
fi

if [ "$DO_UNINSTALL" -eq 1 ] && [ "$VERIFY_ONLY" -eq 1 ]; then
  usage "--uninstall and --verify-only are mutually exclusive"
fi

# Fail closed on unsafe versions before any filesystem or network use.
case "$VERSION" in
  ''|*/*|*'..'*|*[!0-9A-Za-z._-]*) die "refusing unsafe version: $VERSION" ;;
  [0-9]*) ;;
  *) die "refusing unsafe version: $VERSION" ;;
esac

if [ "$BASE_URL" = "" ]; then
  BASE_URL="$DOWNLOAD_ROOT/v$VERSION"
fi

if [ "$PREFIX" = "" ]; then
  if [ "${HOME:-}" = "" ]; then
    usage "--prefix <dir> is required (HOME is unset, so no default applies)"
  fi
  PREFIX="$HOME/.local"
fi
case "$PREFIX" in
  "/"|"") die "refusing to install into $PREFIX" ;;
esac
case "$PREFIX" in
  /*) ;;
  *) PREFIX="$(pwd)/$PREFIX" ;;
esac

# --- platform detection -------------------------------------------------
# Prints the canonical artifact tuple (`darwin-arm64`, `darwin-x86_64`,
# `linux-x86_64`, `linux-arm64`, `linux-x86_64-musl`, `linux-arm64-musl`)
# or exits nonzero on an unsupported platform. GNU/Linux artifacts use the
# unsuffixed repository names; musl builds carry the `-musl` suffix.

detect_os() {
  _os_uname=$(uname -s)
  case "$_os_uname" in
    Darwin) printf '%s' "darwin" ;;
    Linux) printf '%s' "linux" ;;
    *) printf '%s\n' "$PROG: error: unsupported OS: $_os_uname" >&2
       return 1 ;;
  esac
}

detect_arch() {
  _arch_uname=$(uname -m)
  case "$_arch_uname" in
    arm64|aarch64) printf '%s' "arm64" ;;
    x86_64|amd64) printf '%s' "x86_64" ;;
    *) printf '%s\n' "$PROG: error: unsupported architecture: $_arch_uname" >&2
       return 1 ;;
  esac
}

detect_libc() {
  if [ -f /etc/alpine-release ]; then
    printf '%s' "musl"
    return 0
  fi
  if command -v ldd >/dev/null 2>&1; then
    if ldd --version 2>&1 | grep -qi musl; then
      printf '%s' "musl"
      return 0
    fi
  fi
  printf '%s' "gnu"
}

detect_target() {
  _det_os=$(detect_os) || return 1
  _det_arch=$(detect_arch) || return 1
  if [ "$_det_os" = "darwin" ]; then
    printf '%s' "darwin-$_det_arch"
  else
    _det_libc=$(detect_libc)
    if [ "$_det_libc" = "musl" ]; then
      printf '%s' "linux-$_det_arch-musl"
    else
      printf '%s' "linux-$_det_arch"
    fi
  fi
}

# --- download helpers ----------------------------------------------------

select_hash_prog() {
  if command -v sha256sum >/dev/null 2>&1; then
    HASH_PROG="sha256sum"
  elif command -v shasum >/dev/null 2>&1; then
    HASH_PROG="shasum -a 256"
  else
    die "no SHA-256 tool found (need sha256sum or shasum)"
  fi
}

fetch_file() {
  # $1 = URL, $2 = destination file. Returns nonzero on failure.
  _fetch_url=$1
  _fetch_dest=$2
  case "$_fetch_url" in
    file://*)
      _fetch_path=${_fetch_url#file://}
      case "$_fetch_path" in
        localhost/*) _fetch_path=${_fetch_path#localhost} ;;
      esac
      if [ ! -f "$_fetch_path" ]; then
        return 1
      fi
      cp "$_fetch_path" "$_fetch_dest"
      ;;
    http://*|https://*)
      if command -v curl >/dev/null 2>&1; then
        curl -fsSL -o "$_fetch_dest" "$_fetch_url"
      elif command -v wget >/dev/null 2>&1; then
        wget -q -O "$_fetch_dest" "$_fetch_url"
      else
        die "no downloader found (need curl or wget)"
      fi
      ;;
    *)
      printf '%s\n' "$PROG: error: unsupported URL scheme: $_fetch_url" >&2
      return 1
      ;;
  esac
}

fetch_optional() {
  # Best-effort fetch (used for signatures): silent failure.
  fetch_file "$1" "$2" 2>/dev/null || return 1
}

hash_of_file() {
  # $1 = file. Prints lowercase hex SHA-256.
  case "$HASH_PROG" in
    sha256sum) sha256sum "$1" | awk '{print $1}' ;;
    # shellcheck disable=SC2086
    *) $HASH_PROG "$1" | awk '{print $1}' ;;
  esac | tr 'A-F' 'a-f'
}

expected_from_sums() {
  # $1 = checksum file, $2 = archive name. Prints the expected hex digest
  # (the row naming the archive wins; otherwise the first hex token).
  _sums_hit=$(grep -F "$2" "$1" 2>/dev/null | grep -Eo '[0-9A-Fa-f]{64}' | head -n 1) || _sums_hit=""
  if [ -z "$_sums_hit" ]; then
    _sums_hit=$(grep -Eo '[0-9A-Fa-f]{64}' "$1" 2>/dev/null | head -n 1) || _sums_hit=""
  fi
  printf '%s' "$_sums_hit"
}

verify_checksum() {
  # $1 = archive file, $2 = checksum file, $3 = archive name. Fail closed.
  _actual_sum=$(hash_of_file "$1")
  _expected_sum=$(expected_from_sums "$2" "$3")
  if [ -z "$_expected_sum" ]; then
    die "checksum file carries no SHA-256 digest for $3"
  fi
  _expected_sum=$(printf '%s' "$_expected_sum" | tr 'A-F' 'a-f')
  if [ "$_actual_sum" != "$_expected_sum" ]; then
    die "SHA-256 mismatch for $3 (download corrupt or tampered); refusing to install"
  fi
  info "SHA-256 checksum verified: $3"
}

verify_signatures() {
  # $1 = base URL, $2 = archive name, $3 = staged archive file.
  # Optional: verifies only what is published AND verifiable here.
  _sig_base=$1
  _sig_name=$2
  _sig_file=$3
  if fetch_optional "$_sig_base/$_sig_name.asc" "$STAGE_DIR/archive.asc"; then
    if command -v gpg >/dev/null 2>&1; then
      gpg --batch --no-tty --verify "$STAGE_DIR/archive.asc" "$_sig_file" \
        || die "GPG signature verification FAILED for $_sig_name; refusing to install"
      info "GPG signature verified: $_sig_name.asc"
    else
      warn "archive signature found ($3.asc) but gpg is not installed; skipping signature check"
    fi
  elif fetch_optional "$_sig_base/$_sig_name.sig" "$STAGE_DIR/archive.sig"; then
    if command -v gpg >/dev/null 2>&1; then
      gpg --batch --no-tty --verify "$STAGE_DIR/archive.sig" "$_sig_file" \
        || die "GPG signature verification FAILED for $_sig_name; refusing to install"
      info "GPG signature verified: $_sig_name.sig"
    else
      warn "archive signature found ($_sig_name.sig) but gpg is not installed; skipping signature check"
    fi
  elif fetch_optional "$_sig_base/$_sig_name.sigbundle" "$STAGE_DIR/archive.sigbundle"; then
    if command -v cosign >/dev/null 2>&1; then
      cosign verify-blob --bundle "$STAGE_DIR/archive.sigbundle" "$_sig_file" \
        || die "Cosign bundle verification FAILED for $_sig_name; refusing to install"
      info "Cosign bundle verified: $_sig_name.sigbundle"
    else
      warn "cosign bundle found ($_sig_name.sigbundle) but cosign is not installed; skipping signature check"
    fi
  else
    info "no detached signature published; SHA-256 gate still applies"
  fi
}

verify_inner_manifest() {
  # $1 = unpacked top directory. When the archive ships MANIFEST.sha256,
  # every row must verify (fail closed); traversal rows are refused first.
  _top_dir=$1
  _inner_manifest="$_top_dir/MANIFEST.sha256"
  if [ ! -f "$_inner_manifest" ]; then
    info "archive ships no inner MANIFEST.sha256; skipping inner check"
    return 0
  fi
  if grep -Eq '(^|[[:space:]])\.\.(/[[:space:]]|$|[[:space:]])|[[:space:]]/' "$_inner_manifest"; then
    die "inner MANIFEST.sha256 names absolute or parent paths; refusing to install"
  fi
  # shellcheck disable=SC2086
  (cd "$_top_dir" && $HASH_PROG -c MANIFEST.sha256) \
    || die "inner MANIFEST.sha256 mismatch (archive corrupt or tampered); refusing to install"
  info "inner MANIFEST.sha256 verified"
}

# --- staging, install, uninstall, verify ---------------------------------

cleanup_stage() {
  if [ -n "${STAGE_DIR:-}" ] && [ -d "$STAGE_DIR" ]; then
    rm -rf "$STAGE_DIR"
  fi
}

strip_leading_blanks() {
  # $1 = string. Prints it with leading spaces removed.
  _strip_s=$1
  while :; do
    case "$_strip_s" in
      ' '*) _strip_s=${_strip_s#?} ;;
      *) break ;;
    esac
  done
  printf '%s' "$_strip_s"
}

manifest_each_row() {
  # $1 = manifest file. Prints `hash|relpath` rows for safe iteration.
  # Caller reads with `IFS='|' read -r`. Refuses traversal rows.
  _rows_file=$1
  while :; do
    _row_line=""
    IFS= read -r _row_line || { [ -n "$_row_line" ] || break; }
    case "$_row_line" in
      ''|'#'*) continue ;;
    esac
    _row_hash=${_row_line%% *}
    _row_rel=$(strip_leading_blanks "${_row_line#* }")
    case "$_row_rel" in
      ''|/*|*..*) die "install manifest names unsafe path: $_row_rel" ;;
    esac
    case "$_row_hash" in
      *[!0-9a-fA-F]*|'') die "install manifest carries malformed digest" ;;
    esac
    if [ "${#_row_hash}" -ne 64 ]; then
      die "install manifest carries malformed digest"
    fi
    printf '%s|%s\n' "$_row_hash" "$_row_rel"
  done <"$_rows_file"
}

install_tree() {
  # $1 = unpacked top dir. Moves payload files into $PREFIX (per-file
  # renames, which are atomic), then records the install manifest LAST so
  # a crash can never present a manifest for files that are not there.
  _inst_top=$1
  _file_list="$STAGE_DIR/file-list.txt"
  (cd "$_inst_top" && find . -type f | LC_ALL=C sort) >"$_file_list"
  if [ ! -s "$_file_list" ]; then
    die "archive payload is empty; refusing to install"
  fi
  while :; do
    _rel_dot=""
    IFS= read -r _rel_dot || { [ -n "$_rel_dot" ] || break; }
    _rel=${_rel_dot#./}
    case "$_rel" in
      ''|.*|*..*) die "archive member has unsafe path: $_rel" ;;
    esac
    _dest="$PREFIX/$_rel"
    mkdir -p "$(dirname "$_dest")"
    mv "$_inst_top/$_rel" "$_dest"
  done <"$_file_list"
  # Replicate empty payload directories (find -type f skips them).
  (cd "$_inst_top" && find . -type d) | while :; do
    _dir_dot=""
    IFS= read -r _dir_dot || { [ -n "$_dir_dot" ] || break; }
    _dir=${_dir_dot#./}
    case "$_dir" in
      ''|.|.*|*..*) continue ;;
    esac
    mkdir -p "$PREFIX/$_dir"
  done
  (cd "$PREFIX" && find . -type f | LC_ALL=C sort | while :; do
    _pf=""
    IFS= read -r _pf || { [ -n "$_pf" ] || break; }
    _pr=${_pf#./}
    case "$_pr" in
      "$MANIFEST_NAME") continue ;;
    esac
    printf '%s  %s\n' "$(hash_of_file "$PREFIX/$_pr")" "$_pr"
  done) >"$STAGE_DIR/$MANIFEST_NAME"
  mv "$STAGE_DIR/$MANIFEST_NAME" "$PREFIX/$MANIFEST_NAME"
}

add_rc_block() {
  # $1 = rc file. Appends the marker block once (idempotent).
  _rc_file=$1
  if [ -f "$_rc_file" ] && grep -Fq "$RC_BEGIN" "$_rc_file"; then
    return 0
  fi
  {
    if [ -s "$_rc_file" ]; then
      cat "$_rc_file"
      # Ensure the previous last line ends with a newline.
      if [ -n "$(tail -c 1 "$_rc_file")" ]; then
        printf '\n'
      fi
    fi
    printf '%s\n' "$RC_BEGIN"
    printf '%s\n' "# Added by install_release.sh for $PREFIX; safe to remove this block."
    printf '%s\n' "export PATH=\"$PREFIX/bin:\$PATH\""
    printf '%s\n' "$RC_END"
  } >"$_rc_file.new"
  mv "$_rc_file.new" "$_rc_file"
  info "updated PATH block in $_rc_file"
}

remove_rc_block() {
  # $1 = rc file. Drops the marker block when present (idempotent).
  _rm_file=$1
  if [ ! -f "$_rm_file" ]; then
    return 0
  fi
  if ! grep -Fq "$RC_BEGIN" "$_rm_file"; then
    return 0
  fi
  awk -v begin="$RC_BEGIN" -v end="$RC_END" '
    index($0, begin) { skip = 1; next }
    index($0, end) { skip = 0; next }
    !skip { print }
  ' "$_rm_file" >"$_rm_file.new"
  mv "$_rm_file.new" "$_rm_file"
  info "removed PATH block from $_rm_file"
}

rc_candidates() {
  if [ -n "${HOME:-}" ]; then
    printf '%s\n' "$HOME/.profile"
    printf '%s\n' "$HOME/.zprofile"
    printf '%s\n' "$HOME/.bashrc"
  fi
}

update_path_rc() {
  if [ -z "${HOME:-}" ]; then
    warn "HOME is unset; skipping PATH rc update (add $PREFIX/bin to PATH manually)"
    return 0
  fi
  _any_rc=0
  for _rc in "$HOME/.profile" "$HOME/.zprofile" "$HOME/.bashrc"; do
    if [ -f "$_rc" ]; then
      _any_rc=1
      break
    fi
  done
  if [ "$_any_rc" -eq 0 ]; then
    : >"$HOME/.profile"
  fi
  for _rc in "$HOME/.profile" "$HOME/.zprofile" "$HOME/.bashrc"; do
    if [ -f "$_rc" ]; then
      add_rc_block "$_rc"
    fi
  done
}

remove_path_rc() {
  if [ -z "${HOME:-}" ]; then
    return 0
  fi
  for _rc in "$HOME/.profile" "$HOME/.zprofile" "$HOME/.bashrc"; do
    remove_rc_block "$_rc"
  done
}

maybe_prompt_path() {
  if [ "$NO_MODIFY_PATH" -eq 1 ] || [ "$ASSUME_YES" -eq 1 ]; then
    return 0
  fi
  if [ -t 0 ]; then
    printf '%s' "$PROG: add $PREFIX/bin to PATH in shell rc files? [Y/n] "
    _answer=""
    IFS= read -r _answer || true
    case "$_answer" in
      [nN]|[nN][oO]) NO_MODIFY_PATH=1 ;;
    esac
  else
    info "non-interactive shell: updating PATH rc files (pass --no-modify-path to skip)"
  fi
}

do_uninstall() {
  if [ "$DRY_RUN" -eq 1 ]; then
    info "dry-run: would remove install manifest files and PATH blocks under $PREFIX"
    return 0
  fi
  if [ -f "$PREFIX/$MANIFEST_NAME" ]; then
    _rows_tmp=$(mktemp "${TMPDIR:-/tmp}/ghc-jvm-rows.XXXXXX") \
      || die "cannot create temporary file"
    if ! manifest_each_row "$PREFIX/$MANIFEST_NAME" >"$_rows_tmp"; then
      rm -f "$_rows_tmp"
      die "install manifest is damaged; refusing to uninstall blindly"
    fi
    while :; do
      _u_hash=""; _u_rel=""
      IFS='|' read -r _u_hash _u_rel || { [ -n "$_u_hash$_u_rel" ] || break; }
      : "${_u_hash:?}" # hash verified at install time; removal is path-driven
      if [ -f "$PREFIX/$_u_rel" ]; then
        rm -f "$PREFIX/$_u_rel"
      fi
    done <"$_rows_tmp"
    rm -f "$_rows_tmp"
    rm -f "$PREFIX/$MANIFEST_NAME"
    # Drop directories left empty by the removal (deepest first).
    if [ -d "$PREFIX" ]; then
      find "$PREFIX" -type d | LC_ALL=C sort -r | while :; do
        _ed=""
        IFS= read -r _ed || { [ -n "$_ed" ] || break; }
        case "$_ed" in
          "$PREFIX"*) rmdir "$_ed" 2>/dev/null || true ;;
        esac
      done
    fi
    info "removed installed files from $PREFIX"
  else
    info "no $MANIFEST_NAME in $PREFIX; nothing to remove"
  fi
  remove_path_rc
  info "uninstalled $PREFIX"
}

do_verify_only() {
  _v_manifest="$PREFIX/$MANIFEST_NAME"
  if [ ! -f "$_v_manifest" ]; then
    die "--verify-only: no install manifest at $_v_manifest"
  fi
  _v_rows_tmp=$(mktemp "${TMPDIR:-/tmp}/ghc-jvm-rows.XXXXXX") \
    || die "cannot create temporary file"
  if ! manifest_each_row "$_v_manifest" >"$_v_rows_tmp"; then
    rm -f "$_v_rows_tmp"
    die "--verify-only: install manifest is damaged"
  fi
  _v_bad=0
  while :; do
    _v_hash=""; _v_rel=""
    IFS='|' read -r _v_hash _v_rel || { [ -n "$_v_hash$_v_rel" ] || break; }
    if [ ! -f "$PREFIX/$_v_rel" ]; then
      printf '%s\n' "$PROG: error: --verify-only: missing file: $_v_rel" >&2
      _v_bad=1
      break
    fi
    _v_actual=$(hash_of_file "$PREFIX/$_v_rel")
    if [ "$_v_actual" != "$(printf '%s' "$_v_hash" | tr 'A-F' 'a-f')" ]; then
      printf '%s\n' "$PROG: error: --verify-only: digest mismatch: $_v_rel" >&2
      _v_bad=1
      break
    fi
  done <"$_v_rows_tmp"
  rm -f "$_v_rows_tmp"
  if [ "$_v_bad" -ne 0 ]; then
    die "--verify-only: install at $PREFIX is DAMAGED" 1
  fi
  info "--verify-only: install at $PREFIX is clean"
}

do_install() {
  TARGET=$(detect_target) || die "unsupported platform (no release artifact)" 1
  ARCHIVE="ghc-jvm-$VERSION-$TARGET.tar.gz"
  URL="$BASE_URL/$ARCHIVE"

  if [ "$DRY_RUN" -eq 1 ]; then
    info "dry-run install plan:"
    info "  version: $VERSION"
    info "  target:  $TARGET"
    info "  archive: $URL"
    info "  prefix:  $PREFIX"
    if [ "$NO_MODIFY_PATH" -eq 1 ]; then
      info "  PATH rc update: skipped (--no-modify-path)"
    else
      info "  PATH rc update: $(rc_candidates | tr '\n' ' ')"
    fi
    info "dry-run: no changes made"
    return 0
  fi

  maybe_prompt_path
  select_hash_prog

  if ! command -v tar >/dev/null 2>&1; then
    die "tar is required but not on PATH"
  fi

  STAGE_DIR=$(mktemp -d "${TMPDIR:-/tmp}/ghc-jvm-install.XXXXXX")
  trap cleanup_stage EXIT INT TERM HUP

  info "downloading $URL"
  fetch_file "$URL" "$STAGE_DIR/$ARCHIVE" \
    || die "download failed: $URL"
  info "downloading $URL.sha256"
  fetch_file "$URL.sha256" "$STAGE_DIR/archive.sha256" \
    || die "refusing install without checksum: could not fetch $URL.sha256"
  verify_checksum "$STAGE_DIR/$ARCHIVE" "$STAGE_DIR/archive.sha256" "$ARCHIVE"
  verify_signatures "$BASE_URL" "$ARCHIVE" "$STAGE_DIR/$ARCHIVE"

  mkdir -p "$STAGE_DIR/unpack"
  # `-p`: restore archived permission bits (executable launchers) even
  # under a restrictive ambient umask; supported by GNU and BSD tar.
  tar -xzpf "$STAGE_DIR/$ARCHIVE" -C "$STAGE_DIR/unpack" \
    || die "archive extraction failed (corrupt archive); refusing to install"
  _top_count=$(find "$STAGE_DIR/unpack" -mindepth 1 -maxdepth 1 | wc -l | tr -d ' ')
  if [ "$_top_count" -ne 1 ]; then
    die "archive must contain exactly one top directory (found $_top_count); refusing to install"
  fi
  _top_entry=$(find "$STAGE_DIR/unpack" -mindepth 1 -maxdepth 1)
  if [ ! -d "$_top_entry" ]; then
    die "archive top entry is not a directory; refusing to install"
  fi
  verify_inner_manifest "$_top_entry"

  # Every check above passed: only now may the prefix be touched.
  mkdir -p "$PREFIX"
  install_tree "$_top_entry"
  if [ "$NO_MODIFY_PATH" -eq 0 ]; then
    update_path_rc
  else
    info "skipping PATH rc update (--no-modify-path)"
  fi
  info "installed ghc-jvm $VERSION ($TARGET) to $PREFIX"
}

if [ "$DO_UNINSTALL" -eq 1 ]; then
  do_uninstall
elif [ "$VERIFY_ONLY" -eq 1 ]; then
  select_hash_prog
  do_verify_only
else
  do_install
fi
