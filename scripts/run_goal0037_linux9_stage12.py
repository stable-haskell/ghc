#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase C/D (w255-12, w257-11): remote Hadrian-free stage1/stage2 offload driver.

Syncs the local checkout to the pinned ``x86_64-linux-9`` builder
(``/build/jvm-ghc-linux9-clean``) via ``scripts/remote_ssh.sh``, runs
``make -f mk/goal0037-stage12.mk stage1 stage2`` (the REAL
four-package closure: ``ghc-jvm-umbrella``, ``pkg-cas`` and
``cas-ghc-lib`` libraries from ``native-hs/mstg`` plus the real
``exe:ghcd`` from ``native-hs/ghcd`` linked against the ``ghc``
library; w264-04 deleted the nine toy packages this driver used to
name) plus ``ghcd --version`` / ``--health`` / ``--self-check``
smoke checks there, and writes one atomic JSON receipt. The driver is a
Hadrian-free refusal guard: it never invokes the legacy builder itself
and fails closed (nonzero exit, diagnostic on stderr, ``fail`` receipt)
when any forbidden build-system mention, any unwired unified package,
or any unpinned host leaks into the offload path. The remote shell
auto-resolves the Linux-9 toolchain (``GHC_PKG_914`` and the OpenSSL
``-L`` dir for ``-lcrypto``) before invoking make, so callers need no
ad-hoc environment wrapper (w294-g02; the makefile mirrors the rules).
``--clean`` (linuxfresh75, linuxclean79) keeps the default incremental
behaviour untouched and instead exposes clean evidence through this
same runner: a fresh run targets a new scoped remote checkout +
receipt (never the incremental ones, never deleting old contents or
shared caches), exclusively reserves that checkout with a bounded
remote ``mkdir`` (no ``-p``: an already-existing path fails closed
before any rsync), and fails closed unless every fresh source path --
both flake files and the actual frontend ``Driver.hs`` included -- is
present locally as a real file/dir.
The pinned local toolchain (``/build/linux9-914/bin/ghc`` + plain
``ghc-pkg``) wins first, sibling tools derive from it so the package
db matches the compiler, and cabal/make/cc-wrapper/gmp/libffi are
found dynamically from the GHC closure via ``nix-store -qR`` (no
hardcoded store hashes). The smoke leg refuses a ghcd-only pass: it
requires the generated stage2 ``ghc --self-check`` plus the stage1
compiler path recorded in stage2 provenance.

Standard library only. Local unit checks stay deterministic by
injecting a fake ``run_cmd``; only real runs touch the network.
"""

from __future__ import annotations

import argparse
import datetime
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
REMOTE_SSH = REPO / "scripts" / "remote_ssh.sh"

CANONICAL_HOST = "x86_64-linux-9"
SHORT_ALIAS = "linux-9"
REMOTE_DIR_DEFAULT = "/build/jvm-ghc-linux9-clean"
PINNED_LINUX9_BIN = "/build/linux9-914/bin"
PINNED_LINUX9_GHC = "/build/linux9-914/bin/ghc"
STAGE_MAKEFILE = "mk/goal0037-stage12.mk"
LOCAL_STAGE_FILES = ("cabal.project.stage1", "cabal.project.stage2")

# Note [Real four-package closure]: every REAL package that must ride
# the stage1/stage2 build. Both project files must name all of them
# (checked locally by preflight and remotely by the build shell). The
# makefile additionally names exe:ghcd and the three libraries
# explicitly on its cabal build lines. (w264-04: the nine toy packages
# this tuple used to name were deleted; nothing real imported them.)
# Entries are the per-package staging farms the makefile prepares
# (one .cabal per directory; sources symlinked from the real trees).
REAL_STAGE_PACKAGES = (
    ".build/goal0037/stage-src/umbrella/ghc-jvm-umbrella.cabal",
    ".build/goal0037/stage-src/pkg-cas/pkg-cas.cabal",
    ".build/goal0037/stage-src/cas-ghc-lib/cas-ghc-lib.cabal",
    ".build/goal0037/stage-src/ghcd/ghcd.cabal",
)
# Back-compat alias for older importers of the old constant name.
UNIFIED_STAGE_PACKAGES = REAL_STAGE_PACKAGES
RECEIPT_SCHEMA = "ghcjvm-goal0037-linux9-stage12-receipt-v1"
RECEIPT_DEFAULT = ".build/goal0037/linux9-stage12-receipt.json"
# Note [Clean fresh75 scoping]: --clean evidence lives in NEW scoped
# paths only. The incremental remote checkout/receipt are never reused
# (and never deleted) by a fresh run, so clean evidence cannot hide or
# overwrite incremental evidence and vice versa.
REMOTE_DIR_CLEAN_DEFAULT = "/build/jvm-ghc-linux9-clean-fresh75"
RECEIPT_CLEAN_DEFAULT = ".build/goal0037/linux9-stage12-clean-receipt.json"
# Sources a fresh (--clean) sync must carry. Additive rsync into an
# empty dir is only a clean source if the local tree actually has the
# full stage closure (both frontend trees included); a sparse local
# checkout must fail closed here instead of leaving stale remote
# sources (or missing ones) to be masked by prepare-src on the far side.
FRESH_REQUIRED_FILES = (
    "cabal.project.stage1", "cabal.project.stage2", STAGE_MAKEFILE,
    "scripts/remote_ssh.sh", "flake.nix", "flake.lock",
    "frontend/app/GhcJvm/Frontend/Driver.hs",
)
FRESH_REQUIRED_PATHS = (
    *FRESH_REQUIRED_FILES,
    "frontend/src", "frontend/app",
    *(f"native-hs/{d}" for d in (
        "codegen", "plan", "declscc", "mstg", "jstg", "clr", "llvm",
        "wasmgc", "ghcd", "driver")),
)
# Note [Clean79 bounded checkout]: a --clean remote dir must stay under
# /build/ with plain alnum-led components only, so no traversal segment,
# whitespace, or shell metacharacter can reach the reservation mkdir.
_CLEAN_REMOTE_RE = re.compile(r"^/build(/[A-Za-z0-9][A-Za-z0-9._-]*)+$")

MAX_REMOTE_TIMEOUT_SECS = 1800
DEFAULT_REMOTE_TIMEOUT_SECS = 1500
DEFAULT_SYNC_TIMEOUT_SECS = 600

# Note [Heavy untracked dirs]: agent scratch/oracle/worktrees/caches and
# build outputs must never ride the rsync (live runs timed out at 600s
# shipping >1.2 GiB of untracked state; .cache also raised chmod errors).
RSYNC_EXCLUDES = (
    ".git/", ".build/", "dist-newstyle/", "agent-scratch/", "oracle/",
    ".worktrees/", ".muse/", ".cas/", "spikes/", "pixel-out/", "reports/",
    ".cache/", ".gcroots/",
)

# Note [Hadrian-free refusal guard]: the forbidden-token pattern below
# is a never-invoke refusal guard, not a build coupling. The only
# acceptable mention of the legacy builder anywhere near this driver is
# the exempt phrase naming the Hadrian-free contract itself.
EXEMPT_PHRASE = "hadrian-free"
FORBIDDEN_BUILD_RE = re.compile(r"hadrian", re.IGNORECASE)

_RAW_IPV4_RE = re.compile(
    r"(?:^|@|HostName=)(\d{1,3}(?:\.\d{1,3}){3})(?:$|:|\s)",
    re.IGNORECASE,
)


class OffloadError(Exception):
    """Fail-closed offload refusal (bad host, dirty text, failed step)."""


def utc_now() -> str:
    """Current UTC time as an ISO-8601 string (receipt timestamps)."""
    return (
        datetime.datetime.now(datetime.timezone.utc)
        .replace(microsecond=0)
        .isoformat()
    )


def refuse_raw_ip(value: str, what: str) -> None:
    """Reject hardcoded IPv4 literals (loopback excepted), fail closed."""
    match = _RAW_IPV4_RE.search(value or "")
    if match and match.group(1) != "127.0.0.1":
        raise OffloadError(
            f"{what} pins hardcoded IPv4 {match.group(1)!r}; "
            f"use the canonical alias {CANONICAL_HOST!r}"
        )


def normalize_host(host: str) -> str:
    """Pin *host* to the canonical Linux-9 builder alias (else refuse)."""
    candidate = (host or "").strip()
    if candidate == SHORT_ALIAS:
        candidate = CANONICAL_HOST
    refuse_raw_ip(candidate, "host")
    if candidate != CANONICAL_HOST:
        raise OffloadError(
            f"unpinned host {host!r}: this driver offloads only to "
            f"{CANONICAL_HOST!r} (alias {SHORT_ALIAS!r})"
        )
    return candidate


def check_remote_dir(remote_dir: str) -> str:
    """Validate the remote checkout dir (absolute, no newlines), fail closed."""
    candidate = (remote_dir or "").strip()
    if not candidate.startswith("/") or "\n" in candidate or "\r" in candidate:
        raise OffloadError(
            f"unpinned remote dir {remote_dir!r}: want an absolute path "
            f"(default {REMOTE_DIR_DEFAULT!r})"
        )
    refuse_raw_ip(candidate, "remote dir")
    return candidate


def check_clean_remote_dir(remote_dir: str) -> str:
    """Validate a --clean remote dir: bounded under /build/, fail closed.

    The incremental checkout (``REMOTE_DIR_DEFAULT``) is refused so a
    fresh run can never reuse/overwrite its sources or build dirs.
    Bounded means: under ``/build/`` only, plain alnum-led components
    (no ``.``/``..`` segment, empty component, whitespace, or shell
    metacharacter), so the reservation ``mkdir`` can never be steered
    to an arbitrary path or interpolated command.
    """
    candidate = check_remote_dir(remote_dir)
    if candidate == REMOTE_DIR_DEFAULT:
        raise OffloadError(
            f"clean remote dir {remote_dir!r} reuses the incremental "
            f"checkout {REMOTE_DIR_DEFAULT!r}; fresh runs need a new "
            f"scoped path (default {REMOTE_DIR_CLEAN_DEFAULT!r})"
        )
    if not _CLEAN_REMOTE_RE.match(candidate) or ".." in candidate.split("/"):
        raise OffloadError(
            f"clean remote dir {remote_dir!r} is outside the bounded "
            f"/build/ checkout shape (default "
            f"{REMOTE_DIR_CLEAN_DEFAULT!r}); traversals, empty/dot "
            "segments, whitespace and shell metacharacters are refused"
        )
    return candidate


def resolve_remote_dir(remote_dir: str | None, clean: bool) -> str:
    """Effective remote dir: explicit wins, else clean/incremental default."""
    if (remote_dir or "").strip():
        return remote_dir
    return REMOTE_DIR_CLEAN_DEFAULT if clean else REMOTE_DIR_DEFAULT


def resolve_receipt_path(out: str | None, clean: bool,
                         repo_root: Path = REPO) -> Path:
    """Effective receipt path: explicit wins, else clean/incremental default."""
    chosen = out or (RECEIPT_CLEAN_DEFAULT if clean else RECEIPT_DEFAULT)
    path = Path(chosen)
    return path if path.is_absolute() else repo_root / path


def find_missing_fresh_paths(repo_root: Path) -> list[str]:
    """Required fresh-run sources absent under *repo_root* (empty = ready).

    File entries (both flake files, the actual frontend ``Driver.hs``,
    the stage project files, the makefile, ``remote_ssh.sh``) must be
    real files and tree entries real directories; a same-named
    directory/file of the wrong kind does not satisfy the closure.
    """
    missing: list[str] = []
    for rel in FRESH_REQUIRED_PATHS:
        path = repo_root / rel
        ok = path.is_file() if rel in FRESH_REQUIRED_FILES else path.is_dir()
        if not ok:
            missing.append(rel)
    return missing


def find_forbidden_spans(text: str) -> list[str]:
    """Contexts of non-exempt legacy-builder mentions (empty when clean).

    A forbidden-token match is exempt only when its +-8-char window
    names the exempt Hadrian-free contract phrase (same window rule as
    the Phase A gate); every other mention is a fail-closed violation.
    """
    spans: list[str] = []
    lowered = text.lower()
    for match in FORBIDDEN_BUILD_RE.finditer(text):
        window = lowered[max(0, match.start() - 8):match.end() + 8]
        if EXEMPT_PHRASE not in window:
            start = max(0, match.start() - 24)
            spans.append(text[start:match.end() + 24].replace("\n", "\\n"))
    return spans


def assert_text_clean(text: str, what: str) -> None:
    """Refuse *text* carrying a non-exempt legacy-builder mention."""
    spans = find_forbidden_spans(text)
    if spans:
        raise OffloadError(
            f"{what} is not Hadrian-free: {spans[0]!r} "
            f"({len(spans)} violation(s))"
        )


def find_missing_packages(text: str) -> list[str]:
    """Real stage packages absent from a project file (empty = wired).

    Token-exact: only ``packages:`` / leading-comma entries count, so
    a comment merely naming a package does not pass the gate.
    """
    present: set[str] = set()
    for line in text.splitlines():
        token = line.strip()
        if token.startswith(","):
            token = token[1:].strip()
        elif token.startswith("packages:"):
            token = token[len("packages:"):].strip()
        else:
            continue
        if token:
            present.add(token.split()[0])
    return [pkg for pkg in REAL_STAGE_PACKAGES if pkg not in present]


# Note [Linux-9 toolchain auto-resolution w294-g02]: bare SSH on
# x86_64-linux-9 pins at most GHC_PKG_914 and has no OpenSSL -L dir for
# ghcd.cabal's -lcrypto. The shell below resolves both before make
# (explicit values win; the makefile re-resolves identically, so the
# nix-develop inner shell re-runs it rather than trusting inheritance).
# Only a libcrypto.so-bearing dir qualifies: -lcrypto needs that exact
# linker name, not a libcrypto.so.3-only runtime dir. Double quotes
# only, so the snippet embeds verbatim inside single quotes.
#
# Note [Pinned local linux9-914]: /build/linux9-914/bin/ghc + plain
# ghc-pkg (no version suffix) is the verified local toolchain; it must
# win over PATH/ghcup/store guesses so the package db tool matches the
# compiler (the makefile then takes STAGE1_GHC_PKG from the exported
# GHC_PKG_914, never from a libdir-relative guess). Sibling ghc/ghc-pkg
# derive from whichever side was resolved. cabal, make, the cc/ld
# wrappers and the gmp/libffi -L dirs are found dynamically from the
# pinned GHC closure via nix-store -qR (store-root derived at runtime;
# no hardcoded hashes), with versioned store globs only as fallback.
LINUX9_RESOLVE_SHELL = r"""
if [ -z "${PINNED_GHC:-}" ] && [ -z "${GHC_PKG_914:-}" ] && [ -x "/build/linux9-914/bin/ghc" ]; then
  PINNED_GHC="/build/linux9-914/bin/ghc"
fi
if [ -n "${PINNED_GHC:-}" ] && [ ! -x "$PINNED_GHC" ]; then
  echo "goal0037-stage12: PINNED_GHC=$PINNED_GHC is not executable (explicit override fails closed)" >&2; exit 1
fi
if [ -z "${GHC_PKG_914:-}" ] && [ -n "${PINNED_GHC:-}" ]; then
  _ghcdir=${PINNED_GHC%/*}; _ghcbase=${PINNED_GHC##*/}; _gsuffix=${_ghcbase#ghc}
  for _c in "$_ghcdir/ghc-pkg$_gsuffix" "$_ghcdir/ghc-pkg" "$_ghcdir/ghc-pkg-9.14"; do
    if [ -x "$_c" ]; then GHC_PKG_914="$_c"; break; fi
  done
fi
if [ -z "${GHC_PKG_914:-}" ]; then
  for _c in "/build/linux9-914/bin/ghc-pkg" "/build/linux9-914/bin/ghc-pkg-9.14" "$(command -v ghc-pkg-9.14 2>/dev/null)" "$HOME/.ghcup/bin/ghc-pkg-9.14" /nix/store/*/bin/ghc-pkg-9.14; do
    if [ -n "$_c" ] && [ -x "$_c" ]; then GHC_PKG_914="$_c"; break; fi
  done
fi
if [ -n "${GHC_PKG_914:-}" ] && [ ! -x "$GHC_PKG_914" ]; then
  echo "goal0037-stage12: GHC_PKG_914=$GHC_PKG_914 is not executable (explicit override fails closed)" >&2; exit 1
fi
if [ -z "${PINNED_GHC:-}" ] && [ -n "${GHC_PKG_914:-}" ]; then
  _pkgdir=${GHC_PKG_914%/*}; _pkgbase=${GHC_PKG_914##*/}; _suffix=${_pkgbase#ghc-pkg}
  for _c in "$_pkgdir/ghc$_suffix" "$_pkgdir/ghc"; do
    if [ -x "$_c" ]; then PINNED_GHC="$_c"; break; fi
  done
fi
for _d in "${PINNED_GHC:-}" "${GHC_PKG_914:-}"; do
  if [ -n "$_d" ]; then
    _d=${_d%/*}
    case ":${PATH}:" in *":$_d:"*) ;; *) PATH="$_d:${PATH}";; esac
  fi
done
_ldflags=""
if command -v nix-store >/dev/null 2>&1 && [ -n "${PINNED_GHC:-}" ]; then
  _real=$(readlink -f "$PINNED_GHC" 2>/dev/null || true)
  _root=${_real%/bin/*}
  # nix-store -qR lists package roots, never their bin/lib subdirectories.
  # Use the selected compiler closure only. The flake shell below covers
  # machines without the installed offline tools.
  for _p in $(timeout 30 nix-store -qR "$_root" 2>/dev/null || true); do
    case "$_p" in
      *-cabal-install-*|*-gnumake-*|*-gcc-wrapper-*|*-binutils-wrapper-*)
        if [ -d "$_p/bin" ]; then PATH="$_p/bin:$PATH"; fi;;
      *-gmp-*) if [ -e "$_p/lib/libgmp.so" ]; then _ldflags="-L$_p/lib $_ldflags"; fi;;
      *-libffi-*) if [ -e "$_p/lib/libffi.so" ]; then _ldflags="-L$_p/lib $_ldflags"; fi;;
      *-openssl-*) if [ -z "${OPENSSL_LIB_DIR:-}" ] && [ -e "$_p/lib/libcrypto.so" ]; then OPENSSL_LIB_DIR="$_p/lib"; fi;;
    esac
  done
fi
export GHC_PKG_914
if [ -z "${OPENSSL_LIB_DIR:-}" ]; then
  for _d in /nix/store/*openssl*-dev/lib /nix/store/*openssl*/lib /run/current-system/sw/lib; do
    if [ -e "$_d/libcrypto.so" ]; then OPENSSL_LIB_DIR="$_d"; break; fi
  done
fi
export OPENSSL_LIB_DIR
if [ -n "$_ldflags" ]; then NIX_LDFLAGS="${NIX_LDFLAGS:-} $_ldflags"; export NIX_LDFLAGS; fi
if [ -n "${OPENSSL_LIB_DIR:-}" ]; then
  case "${NIX_LDFLAGS:-}" in *"$OPENSSL_LIB_DIR"*) ;; *) NIX_LDFLAGS="${NIX_LDFLAGS:-} -L$OPENSSL_LIB_DIR"; export NIX_LDFLAGS;; esac
fi
if [ -z "${GHC_JVM_GHC_LIBDIR:-}" ] && [ -n "${PINNED_GHC:-}" ] && [ -x "$PINNED_GHC" ]; then
  GHC_JVM_GHC_LIBDIR="$(timeout 20 "$PINNED_GHC" --print-libdir 2>/dev/null || true)"
  export GHC_JVM_GHC_LIBDIR
fi
export PINNED_GHC PATH
echo "goal0037-stage12 toolchain: PINNED_GHC=${PINNED_GHC:-<path-default>} GHC_PKG_914=${GHC_PKG_914:-<path-default>} OPENSSL_LIB_DIR=${OPENSSL_LIB_DIR:-<system-default>} GHC_JVM_GHC_LIBDIR=${GHC_JVM_GHC_LIBDIR:-<unset>}"
"""


def _has_libcrypto(directory: Path) -> bool:
    """True when *directory* can satisfy ``-lcrypto`` (libcrypto.so)."""
    return (directory / "libcrypto.so").is_file()


def find_openssl_lib_dir(env: dict | None = None,
                         store_root: str = "/nix/store") -> str:
    """Resolve the OpenSSL ``-L`` dir ("" = system default may suffice).

    Explicit ``OPENSSL_LIB_DIR`` must be absolute and contain
    libcrypto.so, else fail closed. Otherwise $OPENSSL_ROOT_DIR/lib,
    then the first ``*openssl*-dev/lib`` / ``*openssl*/lib`` store dir
    containing libcrypto.so (dev first: it carries the linker name),
    then /run/current-system/sw/lib on the real store only.
    """
    env = os.environ if env is None else env
    override = (env.get("OPENSSL_LIB_DIR") or "").strip()
    if override:
        candidate = Path(override)
        if not candidate.is_absolute() or not _has_libcrypto(candidate):
            raise OffloadError(
                f"OPENSSL_LIB_DIR={override!r} has no libcrypto.so for "
                "-lcrypto; fix it or unset it to auto-resolve "
                "/nix/store/*openssl*/lib"
            )
        return str(candidate)
    root_dir = (env.get("OPENSSL_ROOT_DIR") or "").strip()
    if root_dir and _has_libcrypto(Path(root_dir) / "lib"):
        return str(Path(root_dir) / "lib")
    seen: list[Path] = []
    for pattern in ("*openssl*-dev/lib", "*openssl*/lib"):
        for candidate in sorted(Path(store_root).glob(pattern)):
            if candidate not in seen:
                seen.append(candidate)
    for candidate in seen:
        if _has_libcrypto(candidate):
            return str(candidate)
    system = Path("/run/current-system/sw/lib")
    if str(store_root) == "/nix/store" and _has_libcrypto(system):
        return str(system)
    return ""


def find_pinned_ghc(env: dict | None = None,
                    pinned_bin: str = PINNED_LINUX9_BIN) -> str:
    """Resolve the pinned local ghc ("" when absent; make fails closed).

    Explicit ``PINNED_GHC`` must be an absolute existing file, else
    fail closed. Otherwise the pinned local ``ghc`` under *pinned_bin*.
    """
    env = os.environ if env is None else env
    override = (env.get("PINNED_GHC") or "").strip()
    if override:
        candidate = Path(override)
        if not candidate.is_absolute() or not candidate.is_file():
            raise OffloadError(
                f"PINNED_GHC={override!r} is not an existing file; "
                f"fix it or unset it to auto-resolve {PINNED_LINUX9_GHC}"
            )
        return str(candidate)
    candidate = Path(pinned_bin) / "ghc"
    return str(candidate) if candidate.is_file() else ""


def find_ghc_pkg_914(env: dict | None = None, store_root: str = "/nix/store",
                     home: str | Path | None = None, which=None,
                     pinned_bin: str = PINNED_LINUX9_BIN) -> str:
    """Resolve ghc-pkg-9.14 ("" when none is found; make fails closed).

    Explicit ``GHC_PKG_914`` must be an absolute existing file, else
    fail closed. Otherwise the sibling of an explicit ``PINNED_GHC``
    (so the package db tool matches the compiler), then the pinned
    local plain/versioned ghc-pkg, then PATH, ghcup, and the Nix store.
    """
    env = os.environ if env is None else env
    override = (env.get("GHC_PKG_914") or "").strip()
    if override:
        candidate = Path(override)
        if not candidate.is_absolute() or not candidate.is_file():
            raise OffloadError(
                f"GHC_PKG_914={override!r} is not an existing file; "
                "fix it or unset it to auto-resolve ghc-pkg-9.14"
            )
        return str(candidate)
    pinned_ghc = find_pinned_ghc(env, pinned_bin=pinned_bin) \
        if (env.get("PINNED_GHC") or "").strip() else ""
    if pinned_ghc:
        sibling = derive_ghc_pkg_from_ghc(pinned_ghc)
        if Path(sibling).is_file():
            return sibling
    for name in ("ghc-pkg", "ghc-pkg-9.14"):
        candidate = Path(pinned_bin) / name
        if candidate.is_file():
            return str(candidate)
    found = (shutil.which if which is None else which)("ghc-pkg-9.14")
    if found:
        return str(found)
    home_path = Path(home) if home else Path.home()
    ghcup = home_path / ".ghcup" / "bin" / "ghc-pkg-9.14"
    if ghcup.is_file():
        return str(ghcup)
    for candidate in sorted(Path(store_root).glob("*/bin/ghc-pkg-9.14")):
        if candidate.is_file():
            return str(candidate)
    return ""


def derive_ghc_pkg_from_ghc(ghc_path: str) -> str:
    """Sibling ghc-pkg for a ghc path (ghc -> ghc-pkg, ghc-9.14 -> -9.14)."""
    ghc = Path(ghc_path)
    suffix = ghc.name[len("ghc"):] if ghc.name.startswith("ghc") \
        and not ghc.name.startswith("ghc-pkg") else ""
    mapped = ghc.with_name(f"ghc-pkg{suffix}")
    if mapped.is_file():
        return str(mapped)
    plain = ghc.with_name("ghc-pkg")
    return str(plain) if plain.is_file() else str(mapped)


def derive_ghc_from_pkg(ghc_pkg_914: str) -> str:
    """Sibling compiler for a ghc-pkg path (ghc-pkg-9.14 -> ghc-9.14)."""
    pkg = Path(ghc_pkg_914)
    suffix = pkg.name[len("ghc-pkg"):] if pkg.name.startswith("ghc-pkg") else ""
    mapped = pkg.with_name(f"ghc{suffix}")
    if mapped.is_file():
        return str(mapped)
    plain = pkg.with_name("ghc")
    return str(plain) if plain.is_file() else str(mapped)


def build_remote_shell(remote_dir: str, clean: bool = False) -> str:
    """Remote build + smoke shell (single ssh payload, Hadrian-free).

    Clean runs additionally fail closed when the scoped checkout already
    carries stage build output (reused fresh dir): stale dist/stage
    state is refused outright, never deleted, so a second clean run
    cannot silently become an incremental one.
    """
    quoted = shlex.quote(remote_dir)
    fresh_guard = (
        'for d in .build/goal0037/dist-stage1 .build/goal0037/dist-stage2 '
        '.build/goal0037/stage1 .build/goal0037/stage2; do '
        'test ! -e "$d" || { echo "goal0037-stage12: clean dir $d exists '
        '(fresh dir already used; pick a new --remote-dir)" >&2; exit 1; }; '
        'done\n' if clean else ""
    )
    wiring_probes = "".join(
        f"grep -q '{pkg}$' cabal.project.stage1 || "
        f'{{ echo "goal0037-stage12: cabal.project.stage1 misses {pkg}"'
        " >&2; exit 1; }\n"
        f"grep -q '{pkg}$' cabal.project.stage2 || "
        f'{{ echo "goal0037-stage12: cabal.project.stage2 misses {pkg}"'
        " >&2; exit 1; }\n"
        for pkg in REAL_STAGE_PACKAGES
    )
    return (
        "set -euo pipefail\n"
        f"cd {quoted}\n"
        + fresh_guard
        + wiring_probes +
        LINUX9_RESOLVE_SHELL +
        # Note [NixOS bare-PATH make]: bare SSH on x86_64-linux-9 lacks
        # make/cabal; fall back to the flake devshell (offline) so the
        # exact same make line runs with a complete PATH. The inner
        # shell re-runs the same auto-resolution (w294-g02) instead of
        # trusting that exported variables survive nix develop.
        "if command -v make >/dev/null 2>&1 && command -v cabal >/dev/null 2>&1; then\n"
        f"make -f {STAGE_MAKEFILE} stage1 stage2\n"
        "else\n"
        "nix develop --offline . --command bash -lc '\n"
        + LINUX9_RESOLVE_SHELL
        + f"make -f {STAGE_MAKEFILE} stage1 stage2'\n"
        "fi\n"
        'echo "goal0037-stage12 smoke: ghcd --version --health '
        '--self-check (--daemon/--make modes covered by ghcd triads)"\n'
        'STAGE1_BIN=".build/goal0037/stage1/ghcd"\n'
        'STAGE1_GHC_BIN=".build/goal0037/stage1/ghc"\n'
        'STAGE2_BIN=".build/goal0037/stage2/ghcd"\n'
        'STAGE2_GHC_BIN=".build/goal0037/stage2/ghc"\n'
        'PROV=".build/goal0037/stage2/provenance.txt"\n'
        'test -x "$STAGE1_BIN"\n'
        'test -x "$STAGE1_GHC_BIN"\n'
        'test -x "$STAGE2_BIN"\n'
        'test -x "$STAGE2_GHC_BIN"\n'
        'test -f "$PROV"\n'
        'grep -q "^stage1-ghc-only: " "$PROV" || '
        '{ echo "goal0037-stage12: provenance lacks stage1-ghc-only" >&2; exit 1; }\n'
        'grep -q "sha256=" "$PROV" || '
        '{ echo "goal0037-stage12: provenance lacks sha256=" >&2; exit 1; }\n'
        'S1_GHC="$(grep "^stage1-ghc-only: " "$PROV" | head -n 1 | cut -d" " -f2)"\n'
        'case "$S1_GHC" in */.build/goal0037/stage1/ghc) ;; *) '
        'echo "goal0037-stage12: provenance stage1-ghc-only=$S1_GHC '
        'is not .build/goal0037/stage1/ghc" >&2; exit 1;; esac\n'
        'test -x "$S1_GHC"\n'
        'test "$S1_GHC" -ef "$STAGE1_GHC_BIN"\n'
        'S1_HASH=$(sha256sum "$S1_GHC" | cut -d" " -f1)\n'
        'grep -Fxq "stage1-ghc-only: $S1_GHC sha256=$S1_HASH version=$("$S1_GHC" --numeric-version)" "$PROV"\n'
        'S1_LIBDIR="$(grep "^stage1-libdir: " "$PROV" | head -n 1 | cut -d" " -f2)"\n'
        'test -n "$S1_LIBDIR"\n'
        'test "$("$STAGE2_GHC_BIN" --print-libdir)" = "$S1_LIBDIR" || '
        '{ echo "goal0037-stage12: stage2 ghc libdir != provenance stage1-libdir" >&2; exit 1; }\n'
        '"$STAGE2_BIN" --version\n'
        '"$STAGE2_BIN" --health\n'
        '"$STAGE2_BIN" --self-check\n'
        '"$S1_GHC" --self-check\n'
        '"$STAGE2_GHC_BIN" --self-check\n'
        '"$STAGE2_GHC_BIN" --version\n'
    )


def preflight_local(repo_root: Path) -> dict:
    """Gate local stage files (present ones must be clean), never raises."""
    notes: dict = {"checked": [], "skipped": [], "violations": []}
    try:
        notes["toolchain"] = {
            "pinned_ghc": find_pinned_ghc() or f"<auto: {PINNED_LINUX9_GHC}>",
            "ghc_pkg_914": find_ghc_pkg_914() or "<auto: pinned/PATH/ghcup/store>",
            "openssl_lib_dir": find_openssl_lib_dir() or "<system-default>",
        }
    except OffloadError as exc:  # bad explicit env fails preflight closed
        notes["violations"].append(f"toolchain env: {exc}")
    for name in (*LOCAL_STAGE_FILES, STAGE_MAKEFILE):
        path = repo_root / name
        if not path.is_file():
            notes["skipped"].append(
                f"{name} absent locally (sparse worktree; remote checkout provides it)"
            )
            continue
        try:
            text = path.read_text(encoding="utf-8", errors="replace")
        except OSError as exc:
            notes["violations"].append(f"{name} unreadable: {exc}")
            continue
        spans = find_forbidden_spans(text)
        if spans:
            notes["violations"].append(f"{name}: {spans[0]!r}")
            continue
        if name in LOCAL_STAGE_FILES:
            missing = find_missing_packages(text)
            if missing:
                notes["violations"].append(
                    f"{name} misses real stage packages: {', '.join(missing)}"
                )
                continue
        notes["checked"].append(name)
    return notes


def run_cmd(argv: list[str], timeout_s: float) -> subprocess.CompletedProcess:
    """Execute *argv* locally with a hard timeout (mock point for tests)."""
    return subprocess.run(
        argv, capture_output=True, text=True, timeout=timeout_s
    )


def sync_tree(host: str, repo_root: Path, remote_dir: str,
              timeout_s: float) -> subprocess.CompletedProcess:
    """Rsync the checkout to the builder (additive: never --delete)."""
    args: list[str] = ["--rsync", "-az", "--no-perms"]
    for pattern in RSYNC_EXCLUDES:
        args += ["--exclude", pattern]
    args += [f"{str(repo_root)}/", f"{host}:{remote_dir}/"]
    return run_cmd(
        [str(REMOTE_SSH), "--timeout", str(int(timeout_s)), *args],
        timeout_s + 30,
    )


def run_remote(host: str, remote_shell: str,
               timeout_s: float) -> subprocess.CompletedProcess:
    """Run the build + smoke shell on the builder via remote_ssh.sh."""
    return run_cmd(
        [str(REMOTE_SSH), "--timeout", str(int(timeout_s)), host, remote_shell],
        timeout_s + 30,
    )


def reserve_clean_remote_dir(host: str, remote_dir: str,
                             timeout_s: float) -> subprocess.CompletedProcess:
    """Exclusively reserve a fresh checkout via bounded remote ``mkdir``.

    No ``-p``: ``mkdir`` fails when the path (or a symlink/file there)
    already exists or the ``/build`` parent is absent, so success
    proves this run created the empty checkout. The path is validated
    by ``check_clean_remote_dir`` before this call and still
    ``shlex.quote``d here; the command runs through ``run_remote``
    under the caller's bounded timeout and fails closed on any
    nonzero exit (the caller refuses before rsync).
    """
    return run_remote(host, f"mkdir -- {shlex.quote(remote_dir)}\n", timeout_s)


def git_rev(repo_root: Path) -> str:
    """Best-effort HEAD sha (``unknown`` when git is unavailable)."""
    try:
        proc = subprocess.run(
            ["git", "-C", str(repo_root), "rev-parse", "HEAD"],
            capture_output=True, text=True, timeout=30,
        )
        rev = (proc.stdout or "").strip()
        return rev if proc.returncode == 0 and rev else "unknown"
    except (OSError, subprocess.SubprocessError):
        return "unknown"


def write_receipt_atomic(path: Path, payload: dict) -> None:
    """Write *payload* as sorted JSON atomically (tmp + os.replace)."""
    path.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(payload, indent=2, sort_keys=True) + "\n"
    fd, tmp_name = tempfile.mkstemp(
        dir=str(path.parent), prefix=path.name + ".", suffix=".tmp"
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp_name, path)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def tail_text(blob: str | None, limit: int = 4000) -> str:
    """Last *limit* chars of *blob* (receipts stay bounded)."""
    return (blob or "")[-limit:]


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    """Driver CLI (thin: stratification is host x commit, fail fast)."""
    parser = argparse.ArgumentParser(
        description=(
            "Offload the Hadrian-free stage1/stage2 build and smoke "
            f"checks to {CANONICAL_HOST} and write an atomic JSON receipt."
        ),
        epilog=(
            "Remote command: real-package wiring probes for all four "
            "stage packages, then make -f mk/goal0037-stage12.mk stage1 "
            "stage2 plus stage2 ghcd/ghc --self-check gated on the "
            "provenance stage1-ghc-only compiler path; "
            "sync is additive rsync (never --delete)."
        ),
    )
    parser.add_argument("--host", default=CANONICAL_HOST,
                        help=f"builder alias (pinned to {CANONICAL_HOST!r})")
    parser.add_argument("--remote-dir", default=None,
                        help="remote checkout dir (default "
                             f"{REMOTE_DIR_DEFAULT!r}, or "
                             f"{REMOTE_DIR_CLEAN_DEFAULT!r} with --clean)")
    parser.add_argument("--out", default=None,
                        help="receipt path, repo-relative or absolute "
                             f"(default {RECEIPT_DEFAULT!r}, or "
                             f"{RECEIPT_CLEAN_DEFAULT!r} with --clean)")
    parser.add_argument("--clean", action="store_true",
                        help="fresh scoped run: exclusively reserve a new "
                             "remote checkout under /build via bounded "
                             "mkdir (no -p, existing path fails closed "
                             "before rsync) + new receipt, full local "
                             "source closure required, --skip-sync "
                             "refused; nothing is deleted")
    parser.add_argument("--timeout", type=float,
                        default=DEFAULT_REMOTE_TIMEOUT_SECS,
                        help="remote command bound in seconds "
                             f"(default {DEFAULT_REMOTE_TIMEOUT_SECS:g}, "
                             f"max {MAX_REMOTE_TIMEOUT_SECS})")
    parser.add_argument("--sync-timeout", type=float,
                        default=DEFAULT_SYNC_TIMEOUT_SECS,
                        help="rsync bound in seconds "
                             f"(default {DEFAULT_SYNC_TIMEOUT_SECS:g})")
    parser.add_argument("--skip-sync", action="store_true",
                        help="reuse the remote checkout without re-syncing")
    parser.add_argument("--check-only", action="store_true",
                        help="run local gates only (no network, no receipt)")
    return parser.parse_args(argv)


def execute(args: argparse.Namespace) -> int:
    """Run the offload; always returns an exit code (never raises)."""
    started = utc_now()
    clean = bool(getattr(args, "clean", False))
    raw_remote = resolve_remote_dir(getattr(args, "remote_dir", None), clean)
    receipt: dict = {
        "schema": RECEIPT_SCHEMA,
        "driver": "scripts/run_goal0037_linux9_stage12.py",
        "host": args.host,
        "remote_dir": raw_remote,
        "mode": "clean-fresh" if clean else "incremental",
        "git_rev": git_rev(REPO),
        "started_at": started,
        "status": "fail",
    }
    try:
        host = normalize_host(args.host)
        remote_dir = (check_clean_remote_dir(raw_remote) if clean
                      else check_remote_dir(raw_remote))
        if clean and args.skip_sync:
            raise OffloadError(
                "--clean refuses --skip-sync: a fresh checkout has no "
                "verified source to reuse (sync the full local closure "
                "into the new scoped dir instead)"
            )
        if clean:
            missing = find_missing_fresh_paths(REPO)
            if missing:
                raise OffloadError(
                    "--clean requires the full local stage closure; "
                    f"missing: {', '.join(missing)} (sparse checkout "
                    "would sync stale/partial sources into the fresh dir)"
                )
        if not 0 < args.timeout <= MAX_REMOTE_TIMEOUT_SECS:
            raise OffloadError(
                f"--timeout must be in (0, {MAX_REMOTE_TIMEOUT_SECS}] "
                f"(got {args.timeout})"
            )
        if not 0 < args.sync_timeout <= MAX_REMOTE_TIMEOUT_SECS:
            raise OffloadError(
                f"--sync-timeout must be in (0, {MAX_REMOTE_TIMEOUT_SECS}] "
                f"(got {args.sync_timeout})"
            )
        receipt["host"] = host
        receipt["remote_dir"] = remote_dir

        notes = preflight_local(REPO)
        receipt["local_preflight"] = notes
        if notes["violations"]:
            raise OffloadError(
                "local preflight violations: " + "; ".join(notes["violations"])
            )

        remote_shell = build_remote_shell(remote_dir, clean=clean)
        assert_text_clean(remote_shell, "remote build shell")

        if args.check_only:
            print(
                f"check-only: ok host={host} remote_dir={remote_dir} "
                f"checked={len(notes['checked'])} "
                f"skipped={len(notes['skipped'])}",
                flush=True,
            )
            return 0

        if clean:
            # Reserve BEFORE rsync: mkdir without -p atomically proves
            # the checkout is new/empty; an existing path (reused dir,
            # stale sync) fails closed here instead of masquerading
            # as clean evidence. A reserved-but-unbuilt dir is left
            # in place (never deleted); pick a new --remote-dir.
            reserve_proc = reserve_clean_remote_dir(
                host, remote_dir, args.sync_timeout)
            receipt["clean_reserve"] = {
                "returncode": reserve_proc.returncode,
                "stdout_tail": tail_text(reserve_proc.stdout),
                "stderr_tail": tail_text(reserve_proc.stderr),
            }
            if reserve_proc.returncode != 0:
                raise OffloadError(
                    "clean checkout reservation failed "
                    f"({host}:{remote_dir} exists or /build parent "
                    f"absent; exit {reserve_proc.returncode}): "
                    + tail_text(reserve_proc.stderr, 500)
                )

        if not args.skip_sync:
            sync_proc = sync_tree(host, REPO, remote_dir, args.sync_timeout)
            receipt["sync"] = {
                "returncode": sync_proc.returncode,
                "stdout_tail": tail_text(sync_proc.stdout),
                "stderr_tail": tail_text(sync_proc.stderr),
            }
            if sync_proc.returncode != 0:
                raise OffloadError(
                    "rsync to "
                    f"{host}:{remote_dir} failed "
                    f"(exit {sync_proc.returncode}): "
                    + tail_text(sync_proc.stderr, 500)
                )
        else:
            receipt["sync"] = {"skipped": True}

        remote_proc = run_remote(host, remote_shell, args.timeout)
        receipt["remote_build"] = {
            "returncode": remote_proc.returncode,
            "stdout_tail": tail_text(remote_proc.stdout),
            "stderr_tail": tail_text(remote_proc.stderr),
        }
        if remote_proc.returncode != 0:
            raise OffloadError(
                f"remote stage1/stage2 build+smoke failed "
                f"(exit {remote_proc.returncode}): "
                + tail_text(remote_proc.stderr, 500)
            )

        receipt["status"] = "pass"
        receipt["ended_at"] = utc_now()
        out_path = resolve_receipt_path(getattr(args, "out", None), clean, REPO)
        write_receipt_atomic(out_path, receipt)
        print(f"offload: pass receipt={out_path}", flush=True)
        return 0
    except Exception as exc:  # fail closed: unexpected errors also refuse
        receipt["ended_at"] = utc_now()
        receipt["error"] = f"{type(exc).__name__}: {exc}"
        try:
            out_path = resolve_receipt_path(getattr(args, "out", None), clean, REPO)
            if not args.check_only:
                write_receipt_atomic(out_path, receipt)
        except OSError as write_exc:
            print(f"offload: fail ({exc}); receipt unwritable: {write_exc}",
                  file=sys.stderr, flush=True)
            return 1
        print(f"offload: fail ({exc})", file=sys.stderr, flush=True)
        return 1


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (returns the process exit code)."""
    try:
        return execute(parse_args(argv))
    except SystemExit as exc:
        code = exc.code
        return code if isinstance(code, int) else 2


if __name__ == "__main__":
    sys.exit(main())
