#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Live local release-bundle packaging with manifest + codesign/smoke checks.

``--collect`` stages a flat local bundle directory from real release
artifacts (``ghc-jvm-<version>-<target>.tar.gz`` archives built by
``scripts/build_relocatable_archive.py``) plus optional extra local files
(``--extra NAME=PATH``), then binds every staged byte with a canonical
``bundle-manifest.json`` (relative path, kind, target, triple, size,
SHA-256) and a sorted ``SHA256SUMS``.

``--verify`` audits a bundle directory without modifying it and fails
closed (nonzero exit, diagnostics on stderr) on a missing or extra file,
a size/SHA-256 mismatch against either the manifest or ``SHA256SUMS``,
a ``python``/``.py``/placeholder hygiene hit inside any staged payload
(``INV-COMP-006``), a failing per-archive
``build_relocatable_archive.py --verify``, a rejected
``llvm-readobj --file-headers`` run on a native member, a failing
``codesign --verify`` on any staged Mach-O binary, or a failing
``--version`` smoke run on any staged native executable. The codesign leg
runs only when a ``codesign`` tool is on ``PATH`` and Mach-O binaries are
staged; otherwise it reports a skip reason on stdout. The smoke leg runs
only staged native (Mach-O/ELF) executables; shell wrappers and JARs are
never executed. ``--receipt PATH`` (both modes) emits a live JSON receipt
(``INV-TEST-005``) with digests recomputed from disk at emission time.

Usage::

    python3 scripts/package_release_bundle.py --collect \\
        --dist-dir dist --bundle-dir out/bundle --version 0.1.0 \\
        [--targets darwin-arm64 ...] [--extra NAME=PATH ...] \\
        [--ghcd-bin PATH]
    python3 scripts/package_release_bundle.py --verify \\
        --bundle-dir out/bundle --version 0.1.0 [--ghcd-bin PATH]

``--ghcd-bin PATH`` (alias ``--unified-ghc-bin`` kept for back-compat;
Goal 0037 REAL single binary: the ``ghcd`` executable built from
``native-hs/ghcd/ghcd.cabal`` by ``mk/goal0037-stage12.mk``) stages the
native binary into the bundle at ``--collect`` time
(manifest kind ``unified-ghc`` plus a top-level ``unified_ghc`` binding)
and, at ``--verify`` time, additionally requires the staged bytes to match
the given source binary. Missing, non-native (non Mach-O/ELF), or
zero-Python-violating (``INV-COMP-006``) inputs fail closed in both modes.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import time
from pathlib import Path

# Note [Bundle manifest self-exclusion]
# ``bundle-manifest.json`` binds every shipped byte except itself: it
# lists the SHA256SUMS row (written before the manifest) so a tampered
# checksum file fails closed, but it never lists its own digest, which
# would make the digest fixed point unrepresentable. The verifier
# recomputes every listed size/digest from disk. See Note [Bundle
# manifest self-exclusion] in ``verify_bundle``.
# See Note [Bundle manifest self-exclusion].

ROOT = Path(__file__).resolve().parents[1]
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")

# Note [B3 Python Tooling Perf]: O(1) membership mirror of ``TARGETS`` for
# the ``collect_bundle`` target probe below; the tuple stays canonical for
# ``--targets`` choices, so errors are byte-identical.
_TARGETS_SET = frozenset(TARGETS)
MANIFEST_NAME = "bundle-manifest.json"
SUMS_NAME = "SHA256SUMS"
MANIFEST_FORMAT = "release-bundle-manifest-v1"
RECEIPT_FORMAT = "release-bundle-receipt-v1"
VERIFY_TIMEOUT = 120
SMOKE_TIMEOUT = 60

# Note [Zero-Python shipped payload]
# INV-COMP-006: no shipped byte may depend on a Python interpreter, and no
# staged binary may be an unverified placeholder stand-in. Every staged
# archive member and extra file is scanned for ``.py`` member names,
# case-insensitive ``python`` references in names and contents, and the
# deterministic ``ghc-jvm-placeholder`` marker emitted by
# ``build_relocatable_archive.py`` when no real JVM jars are available.
# Content matching mirrors the builder's own relocation audit: the
# shebang (first) line and non-comment code lines must not name an
# interpreter, while prose comments (``# ...``) mentioning Python are not
# a dependency. Any hit fails closed at ``--collect`` time (refused
# before binding) and again at ``--verify`` time (refused even if packed
# by hand).
# See Note [Zero-Python shipped payload].
_PYTHON_RE = re.compile(rb"python", re.IGNORECASE)
_PLACEHOLDER_MARKER = b"ghc-jvm-placeholder"


def content_depends_on_python(data: bytes) -> bool:
    """Whether ``data`` depends on a Python interpreter (INV-COMP-006).

    See Note [Zero-Python shipped payload].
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

_MACHO_MAGICS = (
    b"\xcf\xfa\xed\xfe",
    b"\xce\xfa\xed\xfe",
    b"\xfe\xed\xfa\xcf",
    b"\xfe\xed\xfa\xce",
    b"\xca\xfe\xba\xbe",
    b"\xca\xfe\xba\xbf",
)
_ELF_MAGIC = b"\x7fELF"

# Note [Unified-ghc single binary]
# Goal 0037: the single-binary compiler ships as one native Mach-O/ELF
# executable staged flat in the bundle under the fixed name
# ``unified-ghc`` (kind ``unified-ghc``; the w264-04 real source binary
# is ``ghcd`` from ``native-hs/ghcd/ghcd.cabal`` -- the staged name and
# manifest keys are kept for back-compat). ``--collect`` refuses a
# missing, non-native, or zero-Python-violating (INV-COMP-006) source
# before binding; ``--verify`` re-checks the staged native magic, runs
# ``llvm-readobj --file-headers`` on it (Mach-O additionally via the
# ``codesign`` leg, INV-QUAL-002), smoke-runs ``--version``, and -- when
# ``--unified-ghc-bin`` is given at verify time -- requires digest
# agreement with that source. Bundles collected before this leg carry no
# ``unified_ghc`` manifest key and verify as "none declared" unless the
# flag demands one, in which case verification fails closed.
# See Note [Unified-ghc single binary].
UNIFIED_GHC_NAME = "unified-ghc"
UNIFIED_GHC_KIND = "unified-ghc"


def archive_name(version: str, target: str) -> str:
    """Release archive file name for ``version``/``target``."""
    return "ghc-jvm-%s-%s.tar.gz" % (version, target)


def sha256_of(path: Path) -> str:
    """SHA-256 hex digest of a file."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def magic_of(path: Path) -> bytes:
    """First four bytes of a file (empty for unreadable files)."""
    try:
        with open(path, "rb") as handle:
            return handle.read(4)
    except OSError:
        return b""


def is_macho(path: Path) -> bool:
    """Whether ``path`` starts with a Mach-O (thin or fat) magic."""
    return magic_of(path) in _MACHO_MAGICS


def is_native_executable(path: Path) -> bool:
    """Whether ``path`` is a native binary smoke candidate (Mach-O/ELF)."""
    head = magic_of(path)
    return head in _MACHO_MAGICS or head == _ELF_MAGIC


def native_kind(path: Path) -> str | None:
    """Classify ``path`` by header magic: ``Mach-O``, ``ELF``, or None.

    See Note [Unified-ghc single binary].
    """
    head = magic_of(path)
    if head in _MACHO_MAGICS:
        return "Mach-O"
    if head == _ELF_MAGIC:
        return "ELF"
    return None


def scan_payload_bytes(name: str, data: bytes, errors: list, where: str) -> None:
    """Fail closed on Python or placeholder bytes (INV-COMP-006).

    See Note [Zero-Python shipped payload].
    """
    if name.lower().endswith(".py"):
        errors.append("%s: .py interpreter dependency refused: %s" % (where, name))
    if _PYTHON_RE.search(name.encode("utf-8", "replace")):
        errors.append("%s: python reference in member name: %r" % (where, name))
    if data and content_depends_on_python(data):
        errors.append("%s: python reference in contents of %r" % (where, name))
    if data and _PLACEHOLDER_MARKER in data:
        errors.append("%s: unverified placeholder binary refused: %s" % (where, name))


def scan_archive_members(archive: Path, errors: list, where: str) -> None:
    """Scan every member of a staged ``.tar.*`` archive for hygiene.

    See Note [Zero-Python shipped payload].
    """
    try:
        with tarfile.open(str(archive), "r:*") as tar:
            for member in tar:
                if member.issym() or member.islnk():
                    scan_payload_bytes(
                        member.name,
                        (member.linkname or "").encode("utf-8", "replace"),
                        errors, where)
                    continue
                if not member.isfile():
                    continue
                handle = tar.extractfile(member)
                data = handle.read() if handle is not None else b""
                scan_payload_bytes(member.name, data, errors, where)
    except Exception as exc:
        # Tar/gzip/zlib decode failures all fail closed, never propagate.
        errors.append("%s: unreadable archive: %s" % (where, exc))


def target_of_archive(name: str, version: str) -> str:
    """Target triple embedded in a ``ghc-jvm-<version>-<target>.tar.gz``."""
    prefix = "ghc-jvm-%s-" % version
    suffix = ".tar.gz"
    if name.startswith(prefix) and name.endswith(suffix):
        return name[len(prefix):-len(suffix)]
    return "unknown"


def _run(cmd: list, errors: list, where: str, timeout: int) -> bool:
    """Run ``cmd`` (argv, no shell); record failures in ``errors``."""
    try:
        proc = subprocess.run(
            cmd, cwd=str(ROOT), capture_output=True, text=True,
            timeout=timeout,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        errors.append("%s: failed to launch: %s" % (where, exc))
        return False
    if proc.returncode != 0:
        tail = (proc.stderr or proc.stdout or "")[-2000:]
        errors.append("%s: exit %d: %s" % (where, proc.returncode, tail))
        return False
    return True


def parse_extra(spec: str) -> tuple:
    """Split an ``--extra NAME=PATH`` spec into ``(NAME, PATH)``."""
    name, sep, value = spec.partition("=")
    if not sep or not name or "/" in name or name in (MANIFEST_NAME, SUMS_NAME):
        raise ValueError("bad --extra spec (want NAME=PATH): %r" % spec)
    return name, Path(value)


def collect_bundle(dist_dir: Path, bundle_dir: Path, version: str,
                   targets: list, extras: list,
                   unified_ghc_bin: Path | None = None) -> Path:
    """Stage archives + extras into ``bundle_dir`` and bind them.

    Refuses a non-empty ``bundle_dir`` so a bundle never mixes runs.
    ``unified_ghc_bin`` optionally stages the Goal 0037 single-binary
    ``unified-ghc`` (see Note [Unified-ghc single binary]); a missing,
    non-native, or zero-Python-violating source fails closed before
    binding. Returns the manifest path.
    """
    if bundle_dir.exists() and any(bundle_dir.iterdir()):
        raise ValueError("error: --bundle-dir exists and is not empty: %s"
                         % bundle_dir)
    bundle_dir.mkdir(parents=True, exist_ok=True)
    staged: list = []
    hygiene: list = []
    for target in targets:
        if target not in _TARGETS_SET:
            raise ValueError("error: unknown target: %s" % target)
        src = dist_dir / archive_name(version, target)
        if not src.is_file():
            raise ValueError("error: missing dist archive: %s" % src)
        # See Note [Zero-Python shipped payload]: refuse bad bytes before
        # they are bound into the manifest.
        scan_archive_members(src, hygiene, "collect %s" % src.name)
        if hygiene:
            raise ValueError("error: %s" % "; ".join(hygiene))
        dst = bundle_dir / src.name
        shutil.copyfile(src, dst)
        shutil.copymode(src, dst)
        staged.append((dst.name, "archive", target, target))
    seen = {name for name, _, _, _ in staged}
    # See Note [Unified-ghc single binary]: stage the single-binary
    # compiler before extras so an ``--extra unified-ghc=...`` collides
    # as a duplicate instead of shadowing the bound binary.
    if unified_ghc_bin is not None:
        src = Path(unified_ghc_bin)
        if not src.is_file():
            raise ValueError(
                "error: --unified-ghc-bin missing file: %s" % src)
        scan_payload_bytes(UNIFIED_GHC_NAME, src.read_bytes(), hygiene,
                           "collect unified-ghc %s" % src.name)
        if hygiene:
            raise ValueError("error: %s" % "; ".join(hygiene))
        if native_kind(src) is None:
            raise ValueError(
                "error: --unified-ghc-bin is not a native Mach-O/ELF "
                "binary: %s" % src)
        dst = bundle_dir / UNIFIED_GHC_NAME
        shutil.copyfile(src, dst)
        shutil.copymode(src, dst)
        staged.append((dst.name, UNIFIED_GHC_KIND, "local", "local"))
        seen.add(dst.name)
    for spec in extras:
        name, src = parse_extra(spec)
        if not src.is_file():
            raise ValueError("error: missing --extra file: %s" % src)
        if name in seen:
            raise ValueError("error: duplicate staged name: %s" % name)
        seen.add(name)
        scan_payload_bytes(name, src.read_bytes(), hygiene,
                           "collect extra %s" % name)
        if src.suffix in (".gz", ".tgz", ".bz2", ".xz") or ".tar." in src.name:
            scan_archive_members(src, hygiene, "collect extra %s" % name)
        if hygiene:
            raise ValueError("error: %s" % "; ".join(hygiene))
        dst = bundle_dir / name
        shutil.copyfile(src, dst)
        shutil.copymode(src, dst)
        if dst.suffix == ".gz":
            kind = "archive"
        elif os.access(dst, os.X_OK):
            kind = "executable"
        else:
            kind = "file"
        staged.append((dst.name, kind, "local", "local"))
    # Note [B3 Python Tooling Perf]: one ``sorted`` over the staged rows
    # feeds both the SHA256SUMS pass and the manifest pass (the old code
    # sorted the same list twice); iteration order of both passes — and
    # hence file bytes — is identical.
    ordered = sorted(staged)
    sums_lines = []
    for name, _, _, _ in ordered:
        sums_lines.append("%s  %s\n" % (sha256_of(bundle_dir / name), name))
    (bundle_dir / SUMS_NAME).write_text("".join(sums_lines), encoding="utf-8")
    rows = []
    for name, kind, target, triple in ordered:
        path = bundle_dir / name
        rows.append({
            "relpath": name,
            "kind": kind,
            "target": target,
            "triple": triple,
            "size": path.stat().st_size,
            "sha256": sha256_of(path),
        })
    sums_path = bundle_dir / SUMS_NAME
    rows.append({
        "relpath": SUMS_NAME,
        "kind": "checksums",
        "target": "all",
        "triple": "all",
        "size": sums_path.stat().st_size,
        "sha256": sha256_of(sums_path),
    })
    rows.sort(key=lambda row: row["relpath"])
    # See Note [Unified-ghc single binary]: top-level binding mirroring
    # the ``unified-ghc`` artifact row (null when none was staged).
    unified_rows = [r for r in rows if r["relpath"] == UNIFIED_GHC_NAME]
    unified_binding = None
    if unified_rows:
        row = unified_rows[0]
        unified_binding = {
            "relpath": row["relpath"],
            "kind": row["kind"],
            "size": row["size"],
            "sha256": row["sha256"],
        }
    manifest = {
        "format": MANIFEST_FORMAT,
        "version": version,
        # See Note [Bundle manifest self-exclusion]: the manifest binds
        # SHA256SUMS but never itself.
        "targets": sorted(targets),
        "unified_ghc": unified_binding,
        "artifacts": rows,
    }
    manifest_path = bundle_dir / MANIFEST_NAME
    manifest_path.write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")
    return manifest_path


def verify_manifest(bundle_dir: Path, version: str, errors: list,
                    notes: list) -> dict | None:
    """Recompute every manifest row from disk; fail closed on drift.

    See Note [Bundle manifest self-exclusion]: the manifest never lists
    itself, so ``bundle-manifest.json`` is checked for presence and
    version only, never for a self-digest.
    """
    manifest_path = bundle_dir / MANIFEST_NAME
    if not manifest_path.is_file():
        errors.append("missing bundle manifest: %s" % MANIFEST_NAME)
        return None
    try:
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    except ValueError as exc:
        errors.append("bundle manifest unreadable: %s" % exc)
        return None
    if manifest.get("format") != MANIFEST_FORMAT:
        errors.append("bundle manifest format drift: %r"
                      % (manifest.get("format"),))
    if manifest.get("version") != version:
        errors.append("bundle manifest version drift: %r"
                      % (manifest.get("version"),))
    rows = manifest.get("artifacts", [])
    seen = set()
    for row in rows:
        relpath = row.get("relpath", "")
        if not relpath or relpath in seen:
            errors.append("bundle manifest duplicate/empty relpath: %r"
                          % (relpath,))
            continue
        seen.add(relpath)
        target = bundle_dir / relpath
        if not target.is_file():
            errors.append("manifest artifact missing: %s" % relpath)
            continue
        if target.stat().st_size != row.get("size"):
            errors.append("manifest size mismatch: %s" % relpath)
        if sha256_of(target) != row.get("sha256"):
            errors.append("manifest digest mismatch: %s" % relpath)
    allowed = set(seen) | {MANIFEST_NAME}
    for path in sorted(bundle_dir.iterdir()):
        if path.name not in allowed:
            errors.append("unstaged bundle file: %s" % path.name)
    notes.append("manifest: %d artifact row(s) recomputed" % len(seen))
    return manifest


def verify_sums(bundle_dir: Path, manifest: dict, errors: list,
                notes: list) -> None:
    """Cross-check SHA256SUMS against the staged payload bytes."""
    sums_path = bundle_dir / SUMS_NAME
    if manifest is None:
        return
    if not sums_path.is_file():
        errors.append("SHA256SUMS missing")
        return
    sums: dict = {}
    for lineno, line in enumerate(
            sums_path.read_text(encoding="utf-8").splitlines(), 1):
        if not line.strip():
            continue
        parts = line.split()
        if len(parts) != 2:
            errors.append("SHA256SUMS line %d malformed" % lineno)
            continue
        sums[parts[1]] = parts[0]
    for row in manifest.get("artifacts", []):
        relpath = row.get("relpath", "")
        if relpath == SUMS_NAME:
            continue
        target = bundle_dir / relpath
        if not target.is_file():
            continue
        if relpath not in sums:
            errors.append("SHA256SUMS entry missing: %s" % relpath)
        elif sums[relpath] != sha256_of(target):
            errors.append("SHA256SUMS mismatch: %s" % relpath)
    notes.append("checksums: %d SHA256SUMS entrie(s) cross-checked"
                 % len(sums))


def verify_hygiene(bundle_dir: Path, manifest: dict, errors: list,
                   notes: list) -> None:
    """Re-scan every staged payload for Python/placeholder bytes.

    Refuses hand-packed bundles that bypassed ``--collect`` hygiene.
    See Note [Zero-Python shipped payload].
    """
    if manifest is None:
        return
    scanned = 0
    for row in manifest.get("artifacts", []):
        relpath = row.get("relpath", "")
        if relpath in (SUMS_NAME, MANIFEST_NAME):
            continue
        path = bundle_dir / relpath
        if not path.is_file():
            continue
        where = "hygiene %s" % relpath
        if row.get("kind") == "archive" or path.suffix in (
                ".gz", ".tgz", ".bz2", ".xz") or ".tar." in path.name:
            before = len(errors)
            scan_archive_members(path, errors, where)
            if len(errors) == before:
                scanned += 1
        else:
            before = len(errors)
            scan_payload_bytes(relpath, path.read_bytes(), errors, where)
            if len(errors) == before:
                scanned += 1
    notes.append("hygiene: %d staged payload(s) free of python/placeholder bytes"
                 % scanned)


def verify_native_headers(bundle_dir: Path, manifest: dict, errors: list,
                          notes: list) -> None:
    """Verify Mach-O/ELF headers of native members inside staged archives.

    Every native (Mach-O/ELF magic) member found inside a staged archive
    is classified by header magic; when ``llvm-readobj`` is on PATH each
    member is additionally run through ``llvm-readobj --file-headers`` on
    an extracted temp copy (never executed). Mach-O members remain covered
    by the ``codesign`` leg below; this leg never passes silently -- with
    no native members it reports the empty set, with no ``llvm-readobj``
    it reports header magics only.
    """
    if manifest is None:
        return
    readobj = shutil.which("llvm-readobj")
    elfs: list = []
    machos: list = []
    for row in manifest.get("artifacts", []):
        if row.get("kind") != "archive":
            continue
        archive = bundle_dir / row.get("relpath", "")
        if not archive.is_file():
            continue
        try:
            with tarfile.open(str(archive), "r:*") as tar:
                for member in tar:
                    if not member.isfile():
                        continue
                    handle = tar.extractfile(member)
                    head = handle.read(4) if handle is not None else b""
                    if head in _MACHO_MAGICS:
                        machos.append("%s:%s" % (archive.name, member.name))
                    elif head == _ELF_MAGIC:
                        elfs.append("%s:%s" % (archive.name, member.name))
        except Exception as exc:
            errors.append("headers %s: unreadable archive: %s"
                          % (archive.name, exc))
    if not elfs and not machos:
        notes.append("headers: no native (Mach-O/ELF) members staged")
        return
    notes.append("headers: %d ELF + %d Mach-O member(s) classified by magic"
                 % (len(elfs), len(machos)))
    if readobj is None:
        notes.append("headers: llvm-readobj not on PATH (magic-only)")
        return
    checked = 0
    for label in elfs + machos:
        archive_name, _, member_name = label.partition(":")
        try:
            with tarfile.open(str(bundle_dir / archive_name), "r:*") as tar:
                member = tar.getmember(member_name)
                handle = tar.extractfile(member)
                data = handle.read() if handle is not None else b""
            with tempfile.NamedTemporaryFile(
                    prefix="w258-headers-", delete=False) as tmp:
                tmp.write(data)
                tmp_path = tmp.name
            try:
                proc = subprocess.run(
                    [readobj, "--file-headers", tmp_path],
                    capture_output=True, text=True, timeout=VERIFY_TIMEOUT)
            finally:
                try:
                    os.unlink(tmp_path)
                except OSError:
                    pass
        except Exception as exc:
            errors.append("headers %s: extraction failed: %s" % (label, exc))
            continue
        if proc.returncode != 0:
            errors.append("headers %s: llvm-readobj rejected headers" % label)
        else:
            checked += 1
    notes.append("headers: llvm-readobj accepted %d/%d native member(s)"
                 % (checked, len(elfs) + len(machos)))


def verify_archives(bundle_dir: Path, manifest: dict, errors: list,
                    notes: list) -> None:
    """Run each staged archive through its real builder ``--verify``."""
    if manifest is None:
        return
    checked = 0
    for row in manifest.get("artifacts", []):
        if row.get("kind") != "archive":
            continue
        archive = bundle_dir / row.get("relpath", "")
        target = row.get("target", "")
        if not archive.is_file():
            continue
        where = "archive --verify %s" % archive.name
        if not BUILDER.is_file():
            errors.append("%s: builder missing: %s" % (where, BUILDER))
            continue
        if _run([sys.executable, str(BUILDER), "--verify",
                 "--archive", str(archive), "--target", target],
                errors, where, VERIFY_TIMEOUT):
            checked += 1
    notes.append("archives: %d archive(s) passed builder --verify" % checked)


def verify_codesign(bundle_dir: Path, manifest: dict, errors: list,
                    notes: list) -> None:
    """``codesign --verify`` every staged Mach-O binary (INV-QUAL-002).

    Skips with a reported reason when no ``codesign`` tool is on PATH or
    no Mach-O binaries are staged; never passes silently.
    """
    if manifest is None:
        return
    # Note [B3 Python Tooling Perf]: single pass binding each row's relpath
    # and staged path once (the old generator rebuilt both three times per
    # row); the subject set, order, and downstream messages are identical.
    staged_paths = []
    for row in manifest.get("artifacts", []):
        relpath = row.get("relpath", "")
        staged = bundle_dir / relpath
        if staged.is_file() and is_macho(staged):
            staged_paths.append(relpath)
    subjects = sorted(staged_paths)
    if not subjects:
        notes.append("codesign: skipped (no Mach-O binaries staged)")
        return
    tool = shutil.which("codesign")
    if tool is None:
        notes.append("codesign: skipped (no codesign tool on PATH; "
                     "%d Mach-O subject(s) unverified: %s)"
                     % (len(subjects), ", ".join(subjects)))
        return
    verified = 0
    for relpath in subjects:
        where = "codesign --verify %s" % relpath
        if _run([tool, "--verify", "--strict", str(bundle_dir / relpath)],
                errors, where, VERIFY_TIMEOUT):
            verified += 1
    notes.append("codesign: verified %d/%d Mach-O binary(ies): %s"
                 % (verified, len(subjects), ", ".join(subjects)))


def verify_smoke(bundle_dir: Path, manifest: dict, errors: list,
                 notes: list) -> None:
    """Run ``--version`` on every staged native executable.

    Only files with native (Mach-O/ELF) magic are executed; shell
    wrappers, JARs, and other non-native executables are reported as
    skipped, never launched.
    """
    if manifest is None:
        return
    ran = 0
    for row in manifest.get("artifacts", []):
        # See Note [Unified-ghc single binary]: the staged unified-ghc
        # is smoke-run exactly like any other staged native executable.
        if row.get("kind") not in ("executable", UNIFIED_GHC_KIND):
            continue
        relpath = row.get("relpath", "")
        path = bundle_dir / relpath
        if not path.is_file():
            continue
        if not is_native_executable(path):
            notes.append("smoke: skipped non-native executable %s" % relpath)
            continue
        try:
            proc = subprocess.run(
                [str(path), "--version"], cwd=str(bundle_dir),
                capture_output=True, text=True, timeout=SMOKE_TIMEOUT,
            )
        except (OSError, subprocess.SubprocessError) as exc:
            errors.append("smoke %s: failed to launch: %s" % (relpath, exc))
            continue
        first = (proc.stdout or "").splitlines()
        first = first[0] if first else ""
        if proc.returncode != 0:
            errors.append("smoke %s: exit %d" % (relpath, proc.returncode))
            continue
        ran += 1
        notes.append("smoke: %s --version -> %r" % (relpath, first))
    if ran == 0:
        notes.append("smoke: no native executables staged (nothing to run)")


def _declared_unified(manifest: dict) -> dict | None:
    """Resolve the declared unified-ghc binding from a manifest.

    Prefers the top-level ``unified_ghc`` key; falls back to an artifact
    row of kind ``unified-ghc`` so hand-assembled manifests still bind.
    See Note [Unified-ghc single binary].
    """
    declared = manifest.get("unified_ghc")
    if isinstance(declared, dict) and declared.get("relpath"):
        return declared
    for row in manifest.get("artifacts", []):
        if row.get("kind") == UNIFIED_GHC_KIND:
            return {
                "relpath": row.get("relpath", UNIFIED_GHC_NAME),
                "kind": UNIFIED_GHC_KIND,
                "size": row.get("size"),
                "sha256": row.get("sha256"),
            }
    return None


def verify_unified_ghc(bundle_dir: Path, manifest: dict,
                       unified_ghc_bin: Path | None, errors: list,
                       notes: list) -> None:
    """Verify the staged Goal 0037 ``unified-ghc`` binary (INV-QUAL-002).

    Re-checks native Mach-O/ELF magic on the staged bytes, runs
    ``llvm-readobj --file-headers`` when available (Mach-O binaries are
    additionally covered by the ``codesign`` leg), and -- when
    ``unified_ghc_bin`` is given -- requires that source to exist, be
    native and zero-Python clean, and digest-match the staged binary.
    See Note [Unified-ghc single binary].
    """
    if manifest is None:
        return
    declared = _declared_unified(manifest)
    if declared is None:
        if unified_ghc_bin is not None:
            errors.append(
                "unified-ghc: --unified-ghc-bin given but bundle "
                "manifest declares no unified-ghc")
        else:
            notes.append("unified-ghc: none declared in bundle manifest")
        return
    relpath = declared.get("relpath", UNIFIED_GHC_NAME)
    staged = bundle_dir / relpath
    if not staged.is_file():
        errors.append("unified-ghc: staged binary missing: %s" % relpath)
        return
    kind = native_kind(staged)
    if kind is None:
        errors.append(
            "unified-ghc: staged binary is not a native Mach-O/ELF "
            "binary: %s" % relpath)
        return
    notes.append("unified-ghc: staged %s binary %s (%d bytes)"
                 % (kind, relpath, staged.stat().st_size))
    if declared.get("size") is not None \
            and declared["size"] != staged.stat().st_size:
        errors.append("unified-ghc: size mismatch: %s" % relpath)
    if declared.get("sha256") is not None \
            and declared["sha256"] != sha256_of(staged):
        errors.append("unified-ghc: digest mismatch: %s" % relpath)
    readobj = shutil.which("llvm-readobj")
    if readobj is None:
        notes.append("unified-ghc: llvm-readobj not on PATH "
                     "(magic-only header check)")
    elif _run([readobj, "--file-headers", str(staged)], errors,
              "unified-ghc llvm-readobj %s" % relpath, VERIFY_TIMEOUT):
        notes.append("unified-ghc: llvm-readobj accepted %s headers"
                     % relpath)
    if unified_ghc_bin is not None:
        source = Path(unified_ghc_bin)
        if not source.is_file():
            errors.append(
                "unified-ghc: --unified-ghc-bin missing file: %s" % source)
            return
        source_errors: list = []
        scan_payload_bytes(UNIFIED_GHC_NAME, source.read_bytes(),
                           source_errors, "unified-ghc --unified-ghc-bin")
        errors.extend(source_errors)
        if native_kind(source) is None:
            errors.append(
                "unified-ghc: --unified-ghc-bin is not a native "
                "Mach-O/ELF binary: %s" % source)
            return
        if sha256_of(source) != sha256_of(staged):
            errors.append(
                "unified-ghc: --unified-ghc-bin digest mismatch with "
                "staged unified-ghc: %s" % relpath)
        else:
            notes.append(
                "unified-ghc: --unified-ghc-bin matches staged binary")


def verify_bundle(bundle_dir: Path, version: str,
                  unified_ghc_bin: Path | None = None) -> tuple:
    """Audit a bundle directory; return ``(errors, notes)``."""
    errors: list = []
    notes: list = []
    if not bundle_dir.is_dir():
        return ["bundle dir missing: %s" % bundle_dir], notes
    manifest = verify_manifest(bundle_dir, version, errors, notes)
    verify_sums(bundle_dir, manifest, errors, notes)
    verify_hygiene(bundle_dir, manifest, errors, notes)
    verify_archives(bundle_dir, manifest, errors, notes)
    verify_native_headers(bundle_dir, manifest, errors, notes)
    verify_unified_ghc(bundle_dir, manifest, unified_ghc_bin,
                       errors, notes)
    verify_codesign(bundle_dir, manifest, errors, notes)
    verify_smoke(bundle_dir, manifest, errors, notes)
    return errors, notes


def live_digests(bundle_dir: Path, manifest: dict | None) -> list:
    """Recompute every staged digest from disk for the live receipt."""
    rows = []
    if manifest is None:
        return rows
    for row in manifest.get("artifacts", []):
        relpath = row.get("relpath", "")
        path = bundle_dir / relpath
        rows.append({
            "relpath": relpath,
            "size": path.stat().st_size if path.is_file() else -1,
            "sha256": sha256_of(path) if path.is_file() else "missing",
        })
    rows.sort(key=lambda row: row["relpath"])
    return rows


def write_receipt(receipt_path: Path, version: str, bundle_dir: Path,
                  manifest: dict | None, errors: list, notes: list) -> None:
    """Emit a live verification receipt (INV-TEST-005 evidence).

    Every digest is recomputed from disk at emission time; the receipt
    records the live outcome plus tool availability, never a cached pass.
    """
    receipt = {
        "format": RECEIPT_FORMAT,
        "version": version,
        "bundle_dir": str(bundle_dir),
        "emitted_unix": int(time.time()),
        "ok": len(errors) == 0,
        "errors": list(errors),
        "notes": list(notes),
        "artifacts": live_digests(bundle_dir, manifest),
        "tools": {
            "codesign": shutil.which("codesign"),
            "llvm-readobj": shutil.which("llvm-readobj"),
        },
    }
    receipt_path.parent.mkdir(parents=True, exist_ok=True)
    receipt_path.write_text(
        json.dumps(receipt, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")


def parse_args(argv=None):
    """Parse bundle CLI flags."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--collect", action="store_true")
    parser.add_argument("--verify", action="store_true")
    parser.add_argument("--dist-dir", default=None)
    parser.add_argument("--bundle-dir", default=None)
    parser.add_argument("--version", default="0.1.0")
    parser.add_argument("--targets", nargs="*", default=list(TARGETS),
                        choices=list(TARGETS))
    parser.add_argument("--extra", action="append", default=[])
    parser.add_argument("--ghcd-bin", "--unified-ghc-bin",
                        dest="unified_ghc_bin", default=None,
                        help="Goal 0037 REAL ghcd binary "
                             "(native-hs/ghcd/ghcd.cabal): stage it at "
                             "--collect under the back-compat staged "
                             "name; require digest agreement with the "
                             "staged binary at --verify")
    parser.add_argument("--receipt", default=None,
                        help="write a live JSON verification receipt here")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    """Package a local bundle (``--collect``) or audit one (``--verify``)."""
    args = parse_args(argv)
    if bool(args.collect) == bool(args.verify):
        print("error: exactly one of --collect or --verify is required",
              file=sys.stderr)
        return 2
    if not args.bundle_dir:
        print("error: --bundle-dir is required", file=sys.stderr)
        return 2
    bundle_dir = Path(args.bundle_dir)
    if args.collect:
        if not args.dist_dir:
            print("error: --collect requires --dist-dir", file=sys.stderr)
            return 2
        if not args.targets:
            print("error: --targets must name at least one target",
                  file=sys.stderr)
            return 2
        try:
            extras = list(args.extra or [])
            manifest_path = collect_bundle(
                Path(args.dist_dir), bundle_dir, args.version,
                list(args.targets), extras,
                Path(args.unified_ghc_bin) if args.unified_ghc_bin else None)
        except ValueError as exc:
            print(str(exc), file=sys.stderr)
            return 2
        print("bundle: %s" % manifest_path)
        if args.receipt:
            manifest = verify_manifest(bundle_dir, args.version, [], [])
            write_receipt(Path(args.receipt), args.version, bundle_dir,
                          manifest, [], ["collect: %s" % manifest_path])
            print("receipt: %s" % args.receipt)
        return 0
    errors, notes = verify_bundle(
        bundle_dir, args.version,
        Path(args.unified_ghc_bin) if args.unified_ghc_bin else None)
    manifest = None
    if args.receipt:
        manifest = verify_manifest(bundle_dir, args.version, [], [])
        write_receipt(Path(args.receipt), args.version, bundle_dir,
                      manifest, errors, notes)
        print("receipt: %s" % args.receipt)
    for note in notes:
        print("verify: %s" % note)
    for error in errors:
        print("verify: %s" % error, file=sys.stderr)
    if errors:
        return 1
    print("verify: %s OK (%s)" % (bundle_dir, args.version))
    return 0


if __name__ == "__main__":
    sys.exit(main())
