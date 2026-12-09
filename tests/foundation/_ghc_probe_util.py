# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Shared GHC probe utilities for foundation triads (Wave 254, Item 4).

Unifies three pieces of logic previously copy-pasted across the Wave 238
totality triads (and a dozen sibling harnesses):

* OSError-safe filesystem probes (``safe_isfile`` / ``safe_isdir`` /
  ``safe_exists`` / ``safe_glob``) that fail closed on unreadable
  parents (``EACCES`` under ``~/.ghcup`` or ``/nix/store``) instead of
  raising;
* dual-GHC resolution (9.8.4 + 9.14.1) with the same precedence
  everywhere: ``PINNED_GHC_<ver>`` / ``PINNED_GHC`` env pins, ghcup
  layouts, nix-store globs, ``PATH`` names, and a bare-``ghc``
  fallback accepted only when ``ghc --version`` names the requested
  version;
* automatic Linux ``-optl-lcrypto`` flag detection: a probe link that
  transitively closes over ``PkgCasHash`` / ``SHA256`` OS-crypto
  symbols (``MstgCasHasher`` FFI) must pass ``-optl-lcrypto`` on
  Linux, and nothing anywhere else.

Stdlib only, no side effects on import. Test harnesses keep their own
names (``_safe_is_file`` etc.) as thin aliases so owned-file diffs stay
minimal.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

DUAL_GHC_VERSIONS = ("9.8.4", "9.14.1")

_CRYPTO_TOKENS = ("MstgCasHasher", "PkgCasHash", "SHA256")
_CRYPTO_RE = re.compile(
    r"(?<![A-Za-z0-9_'])(?:MstgCasHasher|PkgCasHash|SHA256)(?![A-Za-z0-9_])"
)
_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?([A-Za-z0-9_.']+)", re.M)


def safe_isfile(path: Path | str) -> bool:
    """``is_file`` that fails closed on unreadable parents (``EACCES``)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


def safe_isdir(path: Path | str) -> bool:
    """``is_dir`` that fails closed on unreadable parents (``EACCES``)."""
    try:
        return Path(path).is_dir()
    except OSError:
        return False


def safe_exists(path: Path | str) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return Path(path).exists()
    except OSError:
        return False


def safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def ghc_version_string(binary: str) -> str:
    """``ghc --version`` output, or ``""`` when the binary cannot run."""
    try:
        proc = subprocess.run(
            [binary, "--version"],
            capture_output=True, text=True, timeout=60,
        )
    except OSError:
        return ""
    return proc.stdout if proc.returncode == 0 else ""


def ghc_version(binary: str) -> str:
    """Dotted ``X.Y.Z`` version of a GHC binary, or ``"unknown"``."""
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", ghc_version_string(binary))
    return match.group(0) if match else "unknown"


def resolve_ghc(version: str) -> str | None:
    """Resolve one GHC version, failing closed on permission errors.

    Precedence: ``PINNED_GHC_<ver>`` / ``PINNED_GHC`` env pins, ghcup
    layouts, nix-store globs, ``PATH`` names. A bare ``ghc`` on
    ``PATH`` counts only when it *is* the requested version.
    """
    digits = version.replace(".", "")
    for env in ("PINNED_GHC_" + digits, "PINNED_GHC"):
        pinned = os.environ.get(env)
        if pinned and safe_isfile(pinned):
            return pinned
    for cand in (
        Path.home() / ".ghcup" / "bin" / ("ghc-" + version),
        Path.home() / ".ghcup" / "ghc" / version / "bin" / ("ghc-" + version),
    ):
        if safe_isfile(cand):
            return str(cand)
    store = Path("/nix/store")
    if safe_isdir(store):
        for cand in safe_glob("/nix/store/*ghc-%s*/bin/ghc-*" % version):
            if safe_isfile(cand):
                return cand
    for name in ("ghc-" + version, "ghc-" + ".".join(version.split(".")[:2])):
        found = shutil.which(name)
        if found:
            return found
    fallback = shutil.which("ghc")
    if fallback and version in ghc_version_string(fallback):
        return fallback
    return None


def resolve_dual_ghcs(
    versions: tuple[str, ...] = DUAL_GHC_VERSIONS,
) -> dict[str, str]:
    """Resolve each requested GHC version; absent versions stay absent."""
    found: dict[str, str] = {}
    for version in versions:
        binary = resolve_ghc(version)
        if binary is not None:
            found[version] = binary
    return found


_CANARY_SRC = (
    "{-# LANGUAGE CPP #-}\n"
    "module Canary (canary) where\n"
    "canary :: Int\n"
    "canary = 1\n"
)

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment (ghcup bindists inside ``nix
# develop``). Warning set untouched: these flags only select which
# preprocessor/compiler/assembler/linker programs run.
PGM_REPAIR = [
    "-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
    "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc",
]

_repair_cache: dict[str, list[str]] = {}


def repair_flags_for(ghc: str, root: Path | str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="ghc-probe-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(root), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(root), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(PGM_REPAIR)
        return list(PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def usable_families(
    binaries: list[str], root: Path | str
) -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in binaries:
        version = ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = repair_flags_for(binary, root)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def all_ghc_binaries(
    env_pins: tuple[str, ...] = ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"),
    path_names: tuple[str, ...] = ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"),
    ghcup_versions: tuple[str, ...] = ("9.14.1", "9.14.0", "9.8.4"),
) -> list[str]:
    """Every usable GHC on the box: env pins, PATH, ghcup/nix fallbacks."""
    cands: list[str] = []
    for env in env_pins:
        pinned = os.environ.get(env)
        try:
            if pinned and safe_exists(Path(pinned)):
                cands.append(pinned)
        except OSError:
            continue
    for name in path_names:
        found = shutil.which(name)
        if found:
            cands.append(found)
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ghcup_versions:
        probe = home / ver / "bin" / ("ghc-" + ver)
        try:
            if safe_isfile(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in (
        "/nix/store/*-ghc-9.8.4*/bin/ghc-*",
        "/nix/store/*-ghc-9.8.4*/bin/ghc",
        "/nix/store/*ghc-9.14*/bin/ghc-*",
        "/nix/store/*ghc-9.14*/bin/ghc",
    ):
        try:
            hits = safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if safe_isfile(Path(hit)):
                    cands.append(hit)
            except OSError:
                continue
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def is_linux_platform(platform: str | None = None) -> bool:
    """True exactly for Linux link platforms (``darwin`` never links)."""
    text = sys.platform if platform is None else platform
    lowered = text.strip().lower()
    if "darwin" in lowered or lowered.startswith("macos"):
        return False
    return "linux" in lowered


def module_closure_sources(
    roots: list[str], search_dirs: list[Path],
) -> dict[str, str]:
    """Map transitively imported module names to their source text.

    Starts from ``roots`` (module names, ``.hs`` stems, or file
    paths), follows ``import`` lines through ``search_dirs``, and
    stops at missing modules. Never raises on unreadable files.
    """
    found: dict[str, str] = {}
    queue = list(roots)
    while queue:
        name = queue.pop()
        stem = Path(name).stem.replace("-", "_")
        if stem in found or name in found:
            continue
        text: str | None = None
        for directory in search_dirs:
            for cand in (directory / (stem + ".hs"), directory / name):
                try:
                    if cand.is_file():
                        text = cand.read_text(encoding="utf-8")
                        break
                except OSError:
                    continue
            if text is not None:
                break
        if text is None:
            found[stem] = ""
            continue
        found[stem] = text
        for imported in _IMPORT_RE.findall(text):
            if imported not in found:
                queue.append(imported)
    return found


def needs_crypto_link(
    modules: set[str] | list[str] | frozenset[str],
    search_dirs: list[Path] | None = None,
) -> bool:
    """True when the link closure names ``PkgCasHash``/``SHA256`` symbols.

    Direct token hits on the module names themselves fire immediately;
    otherwise, when ``search_dirs`` are given, the transitive import
    closure is scanned for the crypto tokens. With no search dirs,
    only direct hits count (fail-closed: no source evidence, no flag
    beyond what the names already prove).
    """
    names = set(modules)
    blob = "\n".join(sorted(names))
    if _CRYPTO_RE.search(blob):
        return True
    if search_dirs:
        try:
            closure = module_closure_sources(sorted(names), search_dirs)
        except OSError:
            return False
        for text in closure.values():
            if _CRYPTO_RE.search(text):
                return True
    return False


def crypto_link_flags(
    modules: set[str] | list[str] | frozenset[str],
    platform: str | None = None,
    search_dirs: list[Path] | None = None,
) -> list[str]:
    """``["-optl-lcrypto"]`` iff a crypto link closes over Linux.

    Off-Linux (notably ``darwin``, where CommonCrypto needs no flag)
    always yields ``[]``; on Linux the flag fires exactly when
    :func:`needs_crypto_link` proves a ``PkgCasHash``/``SHA256`` edge.
    """
    if not is_linux_platform(platform):
        return []
    if needs_crypto_link(modules, search_dirs):
        return ["-optl-lcrypto"]
    return []
