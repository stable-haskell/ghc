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
a failing per-archive ``build_relocatable_archive.py --verify``, a
failing ``codesign --verify`` on any staged Mach-O binary, or a failing
``--version`` smoke run on any staged native executable. The codesign leg
runs only when a ``codesign`` tool is on ``PATH`` and Mach-O binaries are
staged; otherwise it reports a skip reason on stdout. The smoke leg runs
only staged native (Mach-O/ELF) executables; shell wrappers and JARs are
never executed.

Usage::

    python3 scripts/package_release_bundle.py --collect \\
        --dist-dir dist --bundle-dir out/bundle --version 0.1.0 \\
        [--targets darwin-arm64 ...] [--extra NAME=PATH ...]
    python3 scripts/package_release_bundle.py --verify \\
        --bundle-dir out/bundle --version 0.1.0
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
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
VERIFY_TIMEOUT = 120
SMOKE_TIMEOUT = 60

_MACHO_MAGICS = (
    b"\xcf\xfa\xed\xfe",
    b"\xce\xfa\xed\xfe",
    b"\xfe\xed\xfa\xcf",
    b"\xfe\xed\xfa\xce",
    b"\xca\xfe\xba\xbe",
    b"\xca\xfe\xba\xbf",
)
_ELF_MAGIC = b"\x7fELF"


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
                   targets: list, extras: list) -> Path:
    """Stage archives + extras into ``bundle_dir`` and bind them.

    Refuses a non-empty ``bundle_dir`` so a bundle never mixes runs.
    Returns the manifest path.
    """
    if bundle_dir.exists() and any(bundle_dir.iterdir()):
        raise ValueError("error: --bundle-dir exists and is not empty: %s"
                         % bundle_dir)
    bundle_dir.mkdir(parents=True, exist_ok=True)
    staged: list = []
    for target in targets:
        if target not in _TARGETS_SET:
            raise ValueError("error: unknown target: %s" % target)
        src = dist_dir / archive_name(version, target)
        if not src.is_file():
            raise ValueError("error: missing dist archive: %s" % src)
        dst = bundle_dir / src.name
        shutil.copyfile(src, dst)
        shutil.copymode(src, dst)
        staged.append((dst.name, "archive", target, target))
    seen = {name for name, _, _, _ in staged}
    for spec in extras:
        name, src = parse_extra(spec)
        if not src.is_file():
            raise ValueError("error: missing --extra file: %s" % src)
        if name in seen:
            raise ValueError("error: duplicate staged name: %s" % name)
        seen.add(name)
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
    manifest = {
        "format": MANIFEST_FORMAT,
        "version": version,
        # See Note [Bundle manifest self-exclusion]: the manifest binds
        # SHA256SUMS but never itself.
        "targets": sorted(targets),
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
        if row.get("kind") != "executable":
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


def verify_bundle(bundle_dir: Path, version: str) -> tuple:
    """Audit a bundle directory; return ``(errors, notes)``."""
    errors: list = []
    notes: list = []
    if not bundle_dir.is_dir():
        return ["bundle dir missing: %s" % bundle_dir], notes
    manifest = verify_manifest(bundle_dir, version, errors, notes)
    verify_sums(bundle_dir, manifest, errors, notes)
    verify_archives(bundle_dir, manifest, errors, notes)
    verify_codesign(bundle_dir, manifest, errors, notes)
    verify_smoke(bundle_dir, manifest, errors, notes)
    return errors, notes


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
                list(args.targets), extras)
        except ValueError as exc:
            print(str(exc), file=sys.stderr)
            return 2
        print("bundle: %s" % manifest_path)
        return 0
    errors, notes = verify_bundle(bundle_dir, args.version)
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
