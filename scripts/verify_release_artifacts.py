#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Verify packaged release-distribution artifacts fail-closed.

Audits macOS ``.pkg``/``.dmg``, Linux ``.deb``, and relocatable
``.tar.gz`` archives for:

- ``SHA256SUMS`` manifest structure and digest agreement (tampered bytes
  fail closed);
- real-archive magic (truncated/renamed non-archives fail closed);
- zero runtime ``python``/``python3``/``.py`` references in member names,
  link targets, and file contents, plus refusal of unverified
  ``ghc-jvm-placeholder`` binaries (``INV-COMP-006``);
- native Mach-O/ELF header classification with ``--require-signed``
  enforcement (``INV-QUAL-002``);
- presence of all required RTS/driver payload binaries;
- ``.deb`` ``ar`` member structure (``debian-binary``,
  ``control.tar.*``, ``data.tar.*``);
- ``codesign --verify`` and ``llvm-readobj`` legs in ``--check`` mode
  (unsigned artifacts fail closed under ``--require-signed``).

Two modes: ``--dry-run`` is mock-safe (pure-Python structure, manifest,
and content scans; external tools are never executed, only reported as
would-run legs), while ``--check`` additionally recomputes every digest
from disk and executes ``codesign``/``llvm-readobj`` where available.

Usage::

    python3 scripts/verify_release_artifacts.py --dry-run \\
        --artifact-dir dist/release-0.1.0 [--manifest dist/.../SHA256SUMS]
    python3 scripts/verify_release_artifacts.py --check \\
        --artifact-dir dist/release-0.1.0 [--require-signed]
    python3 scripts/verify_release_artifacts.py --check \\
        --artifact a.pkg --artifact b.deb --manifest SHA256SUMS
    python3 scripts/verify_release_artifacts.py --check \\
        --artifact-dir dist/release-0.1.0 --unified-ghc-bin PATH/unified-ghc

``--unified-ghc-bin PATH`` (Goal 0037 single-binary compiler) adds the
native ``unified-ghc`` executable as a first-class artifact: it must be
listed in the manifest with a matching digest, carry a Mach-O/ELF header
(verified via ``codesign``/``llvm-readobj`` in ``--check`` mode), and be
free of zero-Python/placeholder markers (``INV-COMP-006``). A missing or
malformed unified binary fails closed with a diagnostic, never a crash.
"""

from __future__ import annotations

import argparse
import hashlib
import io
import json
import re
import shutil
import subprocess
import sys
import tarfile
import time
from pathlib import Path

# Note [Fail-closed release artifact verification]
# Every leg appends human-readable diagnostics to ``errors`` and the
# process exits nonzero when ``errors`` is non-empty. ``--dry-run``
# never launches a subprocess (mock-safe on Linux CI without Xcode or
# LLVM tooling); ``--check`` runs ``codesign --verify`` and
# ``llvm-readobj`` when those tools resolve, and fails closed when a
# signable artifact cannot be verified under ``--require-signed``.
# See Note [Fail-closed release artifact verification].

ROOT = Path(__file__).resolve().parents[1]

MANIFEST_FORMAT = "release-artifacts-sha256-v1"
RECEIPT_FORMAT = "release-artifacts-receipt-v1"
VERIFY_TIMEOUT = 120

# Required payload: the driver launcher plus at least one RTS jar plus
# the per-archive digest file. Tar members may sit under a
# ``ghc-jvm-<version>-<target>/`` top directory, so matching is by
# suffix. See Note [Fail-closed release artifact verification].
REQUIRED_TAR_SUFFIXES = (
    "bin/jvm-unknown-java25-ghc",
    "MANIFEST.sha256",
)
REQUIRED_RTS_SUFFIXES = (
    "lib/ghc-jvm-rts.jar",
    "libexec/ghc-jvm/jvm/ghc-jvm-rts.jar",
)
REQUIRED_DEB_BINARIES = (
    "usr/bin/jvm-unknown-java25-ghc",
    "usr/bin/ghcd",
)

# ``INV-COMP-006``: zero runtime Python references in shipped bytes.
# Matched case-insensitively against member names, link targets, and
# raw file contents. A ``.py`` member name is itself an interpreter
# dependency and is refused even when its bytes are clean. The
# deterministic ``ghc-jvm-placeholder`` marker emitted by
# ``build_relocatable_archive.py`` when no real JVM jars are available
# marks an unverified placeholder binary and is refused in release
# payloads. See Note [Fail-closed release artifact verification].
_PYTHON_RE = re.compile(rb"python", re.IGNORECASE)
_PLACEHOLDER_MARKER = b"ghc-jvm-placeholder"
_HEX64_RE = re.compile(r"^[0-9a-fA-F]{64}$")


def content_depends_on_python(data: bytes) -> bool:
    """Whether ``data`` depends on a Python interpreter (INV-COMP-006).

    Mirrors the relocatable-archive audit: the shebang (first) line and
    non-comment code lines must not name an interpreter, while prose
    comments mentioning Python are not a dependency. Undecodable binary
    payloads fall back to a raw byte match.
    See Note [Fail-closed release artifact verification].
    """
    try:
        text = data.decode("utf-8")
    except UnicodeDecodeError:
        return _PYTHON_RE.search(data) is not None
    lines = text.splitlines()
    if lines and "python" in lines[0].lower():
        return True
    code = "\n".join(
        line for line in lines
        if line.strip() and not line.strip().startswith("#")
        and not line.strip().lower().startswith("rem "))
    return "python" in code.lower()

# Real-archive magic: refuse truncated/renamed non-archives before the
# tar layer runs. ``tar``/``tarfile`` alone would misreport them.
_TAR_MAGICS = (
    (".tar.gz", (b"\x1f\x8b",)),
    (".tgz", (b"\x1f\x8b",)),
    (".tar.bz2", (b"BZh",)),
    (".tar.xz", (b"\xfd7zXZ\x00",)),
)

_AR_MAGIC = b"!<arch>\n"
_ELF_MAGIC = b"\x7fELF"
_MACHO_MAGICS = (
    b"\xcf\xfa\xed\xfe",
    b"\xce\xfa\xed\xfe",
    b"\xfe\xed\xfa\xcf",
    b"\xfe\xed\xfa\xce",
    b"\xca\xfe\xba\xbe",
    b"\xca\xfe\xba\xbf",
)

SIGNABLE_SUFFIXES = (".pkg", ".dmg")

# Note [Unified-ghc single binary artifact]
# Goal 0037: the single-binary ``unified-ghc`` compiler is an extensionless
# native Mach-O/ELF executable. ``--unified-ghc-bin`` registers it as an
# artifact in its own right: manifest listing + digest agreement, native
# magic, zero-Python/placeholder scan (INV-COMP-006), and header legs --
# ELF via ``llvm-readobj``, Mach-O via ``codesign`` (INV-QUAL-002) --
# instead of the ``unsupported artifact kind`` refusal a bare binary
# previously hit. Missing/malformed inputs fail closed cleanly.
# See Note [Unified-ghc single binary artifact].
UNIFIED_GHC_NAME = "unified-ghc"


def native_kind(data: bytes) -> str | None:
    """Classify raw ``data`` by header magic: Mach-O, ELF, or None.

    See Note [Unified-ghc single binary artifact].
    """
    if data[:4] in _MACHO_MAGICS:
        return "Mach-O"
    if data.startswith(_ELF_MAGIC):
        return "ELF"
    return None


def sha256_of(path: Path) -> str:
    """SHA-256 hex digest of a file."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def parse_manifest(text: str, errors: list) -> dict:
    """Parse ``SHA256SUMS``-style manifest text into ``{relpath: digest}``."""
    entries: dict = {}
    for lineno, raw in enumerate(text.splitlines(), start=1):
        line = raw.strip()
        if not line or line.startswith("#"):
            continue
        parts = line.split()
        if len(parts) != 2 or not _HEX64_RE.match(parts[0]):
            errors.append(
                "manifest: malformed line %d (want '<sha256>  <relpath>')"
                % lineno
            )
            continue
        digest, rel = parts
        if rel.startswith("/") or rel.startswith("\\") or ".." in Path(rel).parts:
            errors.append("manifest: unsafe path on line %d: %r" % (lineno, rel))
            continue
        if rel in entries:
            errors.append("manifest: duplicate entry on line %d: %r" % (lineno, rel))
            continue
        entries[rel] = digest.lower()
    return entries


def load_tar_members(path: Path, errors: list) -> list | None:
    """Read ``(name, data, linktarget)`` triples from a ``.tar.*`` archive."""
    try:
        members = []
        with tarfile.open(str(path), "r:*") as tar:
            for member in tar:
                if member.issym() or member.islnk():
                    members.append((member.name, b"", member.linkname or ""))
                    continue
                if not member.isfile():
                    continue
                try:
                    handle = tar.extractfile(member)
                except Exception as exc:
                    errors.append("%s: unreadable member %r: %s"
                                  % (path.name, member.name, exc))
                    return None
                if handle is None:
                    members.append((member.name, b"", ""))
                else:
                    try:
                        with handle:
                            members.append((member.name, handle.read(), ""))
                    except Exception as exc:
                        errors.append("%s: unreadable member %r: %s"
                                      % (path.name, member.name, exc))
                        return None
        return members
    except Exception as exc:
        # Tar/gzip/zlib decode failures all fail closed, never propagate.
        errors.append("%s: not a readable tar archive: %s" % (path.name, exc))
        return None


def scan_python_refs(label: str, members: list, errors: list) -> None:
    """Fail closed on any ``python`` reference in names/targets/contents."""
    # See Note [Fail-closed release artifact verification].
    for name, data, linktarget in members:
        if name.lower().endswith(".py"):
            errors.append("%s: .py interpreter dependency refused: %r"
                          % (label, name))
        if _PYTHON_RE.search(name.encode("utf-8", "replace")):
            errors.append("%s: python reference in member name: %r" % (label, name))
        if linktarget and _PYTHON_RE.search(linktarget.encode("utf-8", "replace")):
            errors.append("%s: python reference in link target of %r: %r"
                          % (label, name, linktarget))
        if data and content_depends_on_python(data):
            errors.append("%s: python reference in contents of %r" % (label, name))


def scan_placeholders(label: str, members: list, errors: list) -> None:
    """Fail closed on unverified placeholder binaries in shipped members."""
    # See Note [Fail-closed release artifact verification].
    for name, data, _ in members:
        if data and _PLACEHOLDER_MARKER in data:
            errors.append("%s: unverified placeholder binary refused: %r"
                          % (label, name))


def check_archive_magic(path: Path, errors: list) -> bool:
    """Refuse non-archives wearing an archive suffix (real-archive check)."""
    # See Note [Fail-closed release artifact verification].
    name = path.name
    for suffix, magics in _TAR_MAGICS:
        if name.endswith(suffix):
            try:
                head = path.open("rb").read(6)
            except OSError as exc:
                errors.append("%s: unreadable archive: %s" % (name, exc))
                return False
            if not head.startswith(magics):
                errors.append("%s: bad archive magic (not a real %s archive)"
                              % (name, suffix))
                return False
            return True
    return True


def check_required_members(label: str, names: list, errors: list) -> None:
    """Fail closed when required RTS/driver payload binaries are absent."""
    # See Note [Fail-closed release artifact verification].
    for suffix in REQUIRED_TAR_SUFFIXES:
        if not any(n == suffix or n.endswith("/" + suffix) for n in names):
            errors.append("%s: missing required payload: %s" % (label, suffix))
    if not any(n == s or n.endswith("/" + s)
               for n in names for s in REQUIRED_RTS_SUFFIXES):
        errors.append("%s: missing required RTS payload (%s)"
                      % (label, " or ".join(REQUIRED_RTS_SUFFIXES)))


def _read_ar_members(data: bytes, label: str, errors: list) -> dict | None:
    """Parse ``ar`` members of a ``.deb`` into ``{name: data}``."""
    if not data.startswith(_AR_MAGIC):
        errors.append("%s: bad ar magic (not a .deb archive)" % label)
        return None
    members: dict = {}
    offset = len(_AR_MAGIC)
    while offset + 60 <= len(data):
        header = data[offset:offset + 60]
        try:
            name = header[0:16].decode("ascii").rstrip()
            size = int(header[48:58].decode("ascii").strip())
        except (UnicodeDecodeError, ValueError):
            errors.append("%s: corrupt ar header at offset %d" % (label, offset))
            return None
        if name.endswith("/"):
            name = name[:-1]
        offset += 60
        members[name] = data[offset:offset + size]
        offset += size + (size % 2)
    return members


def check_deb(path: Path, data: bytes, errors: list) -> list:
    """Verify ``.deb`` structure; return data.tar member triples."""
    # See Note [Fail-closed release artifact verification].
    label = path.name
    members = _read_ar_members(data, label, errors)
    if members is None:
        return []
    if "debian-binary" not in members:
        errors.append("%s: .deb missing debian-binary" % label)
    control = sorted(n for n in members if n.startswith("control.tar"))
    payload = sorted(n for n in members if n.startswith("data.tar"))
    if not control:
        errors.append("%s: .deb missing control.tar.*" % label)
    if not payload:
        errors.append("%s: .deb missing data.tar.*" % label)
        return []
    try:
        triples = []
        with tarfile.open(fileobj=io.BytesIO(members[payload[0]]), mode="r:*") as tar:
            for member in tar:
                if member.issym() or member.islnk():
                    triples.append((member.name, b"", member.linkname or ""))
                    continue
                if not member.isfile():
                    continue
                handle = tar.extractfile(member)
                triples.append((member.name,
                                handle.read() if handle is not None else b"", ""))
        return triples
    except Exception as exc:
        errors.append("%s: unreadable data.tar.*: %s" % (label, exc))
        return []


def verify_unified_binary(path: Path, errors: list, notes: list) -> None:
    """Run the bare-native-binary leg for a unified-ghc artifact.

    Fails closed when the bytes carry no Mach-O/ELF magic (malformed)
    or any zero-Python/placeholder marker (INV-COMP-006).
    See Note [Unified-ghc single binary artifact].
    """
    label = path.name
    try:
        raw = path.read_bytes()
    except OSError as exc:
        errors.append("%s: unified-ghc unreadable: %s" % (label, exc))
        return
    kind = native_kind(raw)
    if kind is None:
        errors.append(
            "%s: unified-ghc is not a native Mach-O/ELF binary "
            "(malformed unified-ghc)" % label)
        return
    members = [(label, raw, "")]
    scan_python_refs(label, members, errors)
    scan_placeholders(label, members, errors)
    notes.append("%s: unified-ghc leg complete (%s, %d bytes)"
                 % (label, kind, len(raw)))


def verify_artifact(path: Path, errors: list, notes: list) -> None:
    """Run content legs (python scan, required payload, deb structure)."""
    # See Note [Fail-closed release artifact verification].
    label = path.name
    suffix = path.suffix.lower()
    if suffix == ".deb":
        triples = check_deb(path, path.read_bytes(), errors)
        scan_python_refs(label, triples, errors)
        scan_placeholders(label, triples, errors)
        names = [name for name, _, _ in triples]
        if triples and not any(n == r or n.endswith("/" + r.lstrip("/"))
                               or n.lstrip("./") == r
                               for n in names for r in REQUIRED_DEB_BINARIES):
            errors.append("%s: missing required .deb payload (%s)"
                          % (label, " or ".join(REQUIRED_DEB_BINARIES)))
        notes.append("%s: deb-structure leg complete (%d data members)"
                     % (label, len(triples)))
    elif path.name.endswith((".tar.gz", ".tgz", ".tar.bz2", ".tar.xz", ".tar")):
        if not check_archive_magic(path, errors):
            return
        members = load_tar_members(path, errors)
        if members is None:
            return
        scan_python_refs(label, members, errors)
        scan_placeholders(label, members, errors)
        check_required_members(label, [n for n, _, _ in members], errors)
        notes.append("%s: tar leg complete (%d members)" % (label, len(members)))
    elif suffix in SIGNABLE_SUFFIXES:
        raw = path.read_bytes()
        if content_depends_on_python(raw):
            errors.append("%s: python reference in %s payload bytes" % (label, suffix))
        if _PLACEHOLDER_MARKER in raw:
            errors.append("%s: unverified placeholder binary refused in %s payload"
                          % (label, suffix))
        notes.append("%s: flat-package leg complete (%d bytes)" % (label, len(raw)))
    elif suffix == "":
        # See Note [Unified-ghc single binary artifact]: extensionless
        # explicit artifacts are bare native binaries (unified-ghc).
        verify_unified_binary(path, errors, notes)
    else:
        errors.append("%s: unsupported artifact kind (want .tar.gz/.pkg/.dmg/.deb)"
                      % label)


def _tool(name: str, override: str | None) -> str | None:
    if override:
        return override
    return shutil.which(name)


def run_codesign(paths: list, codesign: str | None, require_signed: bool,
                 dry_run: bool, errors: list, notes: list,
                 unified_paths: list | None = None) -> None:
    """``codesign --verify`` leg (reported-only under ``--dry-run``).

    See Note [Unified-ghc single binary artifact]: Mach-O unified-ghc
    binaries join the signable set alongside ``.pkg``/``.dmg``.
    """
    # See Note [Fail-closed release artifact verification].
    signable = [p for p in paths if p.suffix.lower() in SIGNABLE_SUFFIXES]
    for path in unified_paths or []:
        try:
            head = path.read_bytes()[:4]
        except OSError:
            continue
        if head in _MACHO_MAGICS and path not in signable:
            signable.append(path)
    if dry_run:
        notes.append("codesign leg: would verify %d artifact(s); tool %s"
                     % (len(signable),
                        "present" if codesign else "absent (skip)"))
        return
    if not signable:
        notes.append("codesign leg: no signable artifacts")
        return
    if codesign is None:
        msg = "codesign leg: codesign tool not on PATH"
        if require_signed:
            errors.append(msg + " (--require-signed fails closed)")
        else:
            notes.append(msg + " (skip)")
        return
    for path in signable:
        try:
            proc = subprocess.run(
                [codesign, "--verify", "--deep", "--strict", str(path)],
                capture_output=True, text=True, timeout=VERIFY_TIMEOUT,
            )
        except (OSError, subprocess.SubprocessError) as exc:
            errors.append("%s: codesign launch failed: %s" % (path.name, exc))
            continue
        if proc.returncode != 0:
            detail = (proc.stderr or proc.stdout or "").strip()[-500:]
            errors.append("%s: codesign --verify failed: %s" % (path.name, detail))
        else:
            notes.append("%s: codesign --verify ok" % path.name)


def _unified_entries(unified_paths: list | None) -> list:
    """``(name, data)`` pairs for readable unified-ghc binaries.

    See Note [Unified-ghc single binary artifact].
    """
    entries = []
    for path in unified_paths or []:
        try:
            entries.append((path.name, path.read_bytes()))
        except OSError:
            continue
    return entries


def run_readobj(tar_members: dict, readobj: str | None, dry_run: bool,
                errors: list, notes: list,
                unified_paths: list | None = None) -> None:
    """``llvm-readobj`` leg over extracted ELF members (never in dry-run).

    See Note [Unified-ghc single binary artifact]: ELF unified-ghc
    binaries are inspected here too; Mach-O ones stay with codesign.
    """
    # See Note [Fail-closed release artifact verification].
    elfs = [(label, name) for label, members in tar_members.items()
            for name, data, _ in members
            if data.startswith(_ELF_MAGIC)]
    machos = [(label, name) for label, members in tar_members.items()
              for name, data, _ in members
              if data[:4] in _MACHO_MAGICS]
    unified = _unified_entries(unified_paths)
    unified_elfs = [(name, name) for name, data in unified
                    if data.startswith(_ELF_MAGIC)]
    unified_machos = [(name, name) for name, data in unified
                      if data[:4] in _MACHO_MAGICS]
    if dry_run:
        notes.append("llvm-readobj leg: would inspect %d ELF member(s); tool %s"
                     % (len(elfs) + len(unified_elfs),
                        "present" if readobj else "absent (skip)"))
        if machos or unified_machos:
            notes.append("llvm-readobj leg: %d Mach-O member(s) covered by codesign"
                         % (len(machos) + len(unified_machos)))
        return
    if readobj is None:
        notes.append("llvm-readobj leg: tool not on PATH (skip)")
        return
    unified_data = dict(unified)
    subjects = [(label, name, next(d for n, d, _ in tar_members[label]
                                   if n == name))
                for label, name in elfs]
    subjects += [(label, name, unified_data[name])
                 for label, name in unified_elfs]
    for label, name, data in subjects:
        tmp = Path("/tmp") / ("w256-readobj-%d.o" % abs(hash((label, name))))
        try:
            tmp.write_bytes(data)
            proc = subprocess.run(
                [readobj, "--file-headers", str(tmp)],
                capture_output=True, text=True, timeout=VERIFY_TIMEOUT,
            )
        except (OSError, subprocess.SubprocessError) as exc:
            errors.append("%s:%s: llvm-readobj launch failed: %s" % (label, name, exc))
            continue
        finally:
            try:
                tmp.unlink()
            except OSError:
                pass
        if proc.returncode != 0:
            errors.append("%s:%s: llvm-readobj rejected headers" % (label, name))
        else:
            notes.append("%s:%s: llvm-readobj ok" % (label, name))


def run_native_headers(tar_members: dict, readobj: str | None,
                       codesign: str | None, require_signed: bool,
                       dry_run: bool, errors: list, notes: list,
                       unified_paths: list | None = None) -> None:
    """Classify Mach-O/ELF members by magic; enforce signed verification.

    Pure-Python header classification always runs (INV-QUAL-002). Under
    ``--require-signed`` every native member must be verifiable by its
    platform tool (ELF via ``llvm-readobj``, Mach-O via ``codesign``);
    a missing tool then fails closed instead of silently skipping.
    """
    # See Note [Fail-closed release artifact verification].
    elfs = [(label, name) for label, members in tar_members.items()
            for name, data, _ in members
            if data.startswith(_ELF_MAGIC)]
    machos = [(label, name) for label, members in tar_members.items()
              for name, data, _ in members
              if data[:4] in _MACHO_MAGICS]
    # See Note [Unified-ghc single binary artifact]: the bare unified
    # binary counts alongside archive members in every header leg.
    for name, data in _unified_entries(unified_paths):
        if data.startswith(_ELF_MAGIC):
            elfs.append((name, name))
        elif data[:4] in _MACHO_MAGICS:
            machos.append((name, name))
    if dry_run:
        notes.append("native-headers leg: %d ELF + %d Mach-O member(s) by magic"
                     % (len(elfs), len(machos)))
        return
    notes.append("native-headers leg: %d ELF + %d Mach-O member(s) by magic"
                 % (len(elfs), len(machos)))
    if require_signed:
        if elfs and readobj is None:
            errors.append("native-headers leg: %d ELF member(s) unverifiable "
                          "(llvm-readobj not on PATH, --require-signed fails closed)"
                          % len(elfs))
        if machos and codesign is None:
            errors.append("native-headers leg: %d Mach-O member(s) unverifiable "
                          "(codesign not on PATH, --require-signed fails closed)"
                          % len(machos))


def collect_artifacts(artifact_dir: Path | None, artifacts: list,
                      unified_ghc_bin: Path | None = None) -> list:
    """Resolve the artifact list from ``--artifact`` repeats + dir scan.

    See Note [Unified-ghc single binary artifact]: ``unified_ghc_bin``
    is appended verbatim (even when missing, so ``verify`` can fail
    closed with a clean diagnostic) and de-duplicated by resolved path.
    """
    paths = [Path(a) for a in artifacts]
    if unified_ghc_bin is not None:
        paths.append(Path(unified_ghc_bin))
    if artifact_dir is not None:
        for child in sorted(artifact_dir.iterdir()):
            if child.is_file() and child.name.endswith(
                    (".tar.gz", ".tgz", ".pkg", ".dmg", ".deb")):
                paths.append(child)
    seen: dict = {}
    for path in paths:
        seen.setdefault(path.resolve(), path)
    return sorted(seen.values(), key=lambda p: p.name)


def verify(artifact_dir: Path | None, artifacts: list, manifest: Path | None,
           dry_run: bool, require_signed: bool, codesign: str | None,
           readobj: str | None,
           unified_ghc_bin: Path | None = None) -> tuple:
    """Run every leg; return ``(ok, errors, notes)``.

    See Note [Unified-ghc single binary artifact]: a missing unified
    binary (or any missing artifact) fails closed cleanly before any
    digest leg touches the filesystem.
    """
    # See Note [Fail-closed release artifact verification].
    errors: list = []
    notes: list = []
    paths = collect_artifacts(artifact_dir, artifacts, unified_ghc_bin)
    if not paths:
        return False, ["no artifacts found (want --artifact or --artifact-dir)"], notes
    unified_paths = ([Path(unified_ghc_bin)]
                     if unified_ghc_bin is not None else [])
    missing_paths = [p for p in paths if not p.is_file()]
    if missing_paths:
        for path in missing_paths:
            if unified_paths and path.resolve() == unified_paths[0].resolve():
                errors.append(
                    "unified-ghc: --unified-ghc-bin missing file: %s" % path)
            else:
                errors.append("%s: artifact missing: %s" % (path.name, path))
        return False, errors, notes
    manifest_path = manifest
    if manifest_path is None and artifact_dir is not None:
        candidate = artifact_dir / "SHA256SUMS"
        if candidate.is_file():
            manifest_path = candidate
    if manifest_path is None:
        errors.append("no manifest (want --manifest or <dir>/SHA256SUMS)")
        return False, errors, notes
    if not manifest_path.is_file():
        errors.append("manifest not found: %s" % manifest_path)
        return False, errors, notes
    try:
        entries = parse_manifest(manifest_path.read_text(encoding="utf-8"), errors)
    except OSError as exc:
        return False, ["manifest unreadable: %s" % exc], notes
    if errors:
        return False, errors, notes
    notes.append("manifest: %d entries, format %s" % (len(entries), MANIFEST_FORMAT))
    listed = set(entries)
    on_disk = set(p.name for p in paths)
    for missing in sorted(listed - on_disk):
        errors.append("manifest lists missing file: %s" % missing)
    for extra in sorted(on_disk - listed):
        errors.append("unlisted artifact refused as unsigned: %s" % extra)
    for path in paths:
        want = entries.get(path.name)
        if want is None:
            continue
        actual = sha256_of(path)
        if actual != want:
            errors.append("%s: sha256 mismatch (tampered): want %s.., got %s.."
                          % (path.name, want[:16], actual[:16]))
        else:
            notes.append("%s: sha256 ok" % path.name)
    tar_members: dict = {}
    for path in paths:
        if path.name.endswith((".tar.gz", ".tgz", ".tar.bz2", ".tar.xz", ".tar")):
            members = load_tar_members(path, errors)
            if members is not None:
                tar_members[path.name] = members
        verify_artifact(path, errors, notes)
    resolved_codesign = _tool("codesign", codesign)
    resolved_readobj = _tool("llvm-readobj", readobj)
    run_codesign(paths, resolved_codesign, require_signed,
                 dry_run, errors, notes, unified_paths=unified_paths)
    run_readobj(tar_members, resolved_readobj, dry_run, errors, notes,
                unified_paths=unified_paths)
    run_native_headers(tar_members, resolved_readobj, resolved_codesign,
                       require_signed, dry_run, errors, notes,
                       unified_paths=unified_paths)
    return (len(errors) == 0), errors, notes


def write_receipt(receipt_path: Path, mode: str, paths: list,
                  ok: bool, errors: list, notes: list) -> None:
    """Emit a live receipt with digests recomputed from disk (INV-TEST-005)."""
    # See Note [Fail-closed release artifact verification].
    artifacts = []
    for path in sorted(paths, key=lambda p: p.name):
        artifacts.append({
            "name": path.name,
            "size": path.stat().st_size if path.is_file() else -1,
            "sha256": sha256_of(path) if path.is_file() else "missing",
        })
    receipt = {
        "format": RECEIPT_FORMAT,
        "mode": mode,
        "emitted_unix": int(time.time()),
        "ok": ok,
        "errors": list(errors),
        "notes": list(notes),
        "artifacts": artifacts,
        "tools": {
            "codesign": shutil.which("codesign"),
            "llvm-readobj": shutil.which("llvm-readobj"),
        },
    }
    receipt_path.parent.mkdir(parents=True, exist_ok=True)
    receipt_path.write_text(
        json.dumps(receipt, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")


def main(argv: list | None = None) -> int:
    """CLI entry point: ``--check`` verifies, ``--dry-run`` audits mock-safe."""
    parser = argparse.ArgumentParser(
        description="Fail-closed verifier for release-distribution artifacts.")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--check", action="store_true",
                      help="real verification (digests + codesign/llvm-readobj)")
    mode.add_argument("--dry-run", action="store_true",
                      help="mock-safe structural audit (no subprocesses)")
    parser.add_argument("--artifact", action="append", default=[],
                        help="artifact file (repeatable)")
    parser.add_argument("--artifact-dir", default=None,
                        help="directory scanned for .tar.gz/.pkg/.dmg/.deb files")
    parser.add_argument("--manifest", default=None,
                        help="SHA256SUMS manifest (default: <artifact-dir>/SHA256SUMS)")
    parser.add_argument("--require-signed", action="store_true",
                        help="fail closed when codesign cannot verify")
    parser.add_argument("--codesign", default=None, help="codesign tool override")
    parser.add_argument("--llvm-readobj", default=None, help="llvm-readobj override")
    parser.add_argument("--unified-ghc-bin", default=None,
                        help="Goal 0037 single-binary unified-ghc native "
                             "executable to verify as an artifact")
    parser.add_argument("--receipt", default=None,
                        help="write a live JSON receipt here (INV-TEST-005)")
    args = parser.parse_args(argv)
    ok, errors, notes = verify(
        Path(args.artifact_dir) if args.artifact_dir else None,
        args.artifact,
        Path(args.manifest) if args.manifest else None,
        args.dry_run, args.require_signed, args.codesign, args.llvm_readobj,
        Path(args.unified_ghc_bin) if args.unified_ghc_bin else None,
    )
    if args.receipt:
        paths = collect_artifacts(
            Path(args.artifact_dir) if args.artifact_dir else None,
            args.artifact,
            Path(args.unified_ghc_bin) if args.unified_ghc_bin else None)
        write_receipt(Path(args.receipt),
                      "check" if args.check else "dry-run",
                      paths, ok, errors, notes)
        print("ok: receipt: %s" % args.receipt)
    for note in notes:
        print("ok: %s" % note)
    if ok:
        print("release-artifacts: PASS (%d notes)" % len(notes))
        return 0
    for error in errors:
        print("FAIL: %s" % error, file=sys.stderr)
    print("release-artifacts: FAIL (%d error(s))" % len(errors), file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main())
