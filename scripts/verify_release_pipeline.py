# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""End-to-end reproducible release pipeline coordinator for ``ghc-jvm``.

Drives the real release-distribution builders end to end and binds their
outputs into one deterministic release manifest:

1. ``scripts/build_relocatable_archive.py`` once per relocatable target
   (``darwin-arm64``, ``linux-x86_64``, ``linux-arm64``,
   ``windows-x86_64``); the per-archive single-entry ``SHA256SUMS``
   fragments are aggregated into one canonical multi-target ``SHA256SUMS``
   plus a consolidated ``relocation-report-<version>.json``.
2. ``scripts/generate_ghcup_channel.py`` over the staged ``dist`` dir,
   followed by its strict ``--verify``.
3. ``scripts/build_linux_pkg_repos.py`` (``x86_64`` and ``aarch64``
   ``.deb``/APT plus ``.rpm``/repomd trees), followed by its ``--verify``.
4. A deterministic ``release-manifest-<version>.json`` binding every
   artifact's relative path, kind, target, triple, size, and SHA-256.

Re-running into a second staging dir must produce byte-identical
``SHA256SUMS``, GHCup YAML, Linux repo indexes, and release manifests.
``--verify-only`` audits an existing output tree without rebuilding and
fails closed on a tampered archive byte, version drift between the
channel YAML and ``SHA256SUMS``, a missing target, or any
``/nix/store`` / ``/Users/`` / Python-runtime wrapper leak in the
shipped archives (``INV-COMP-006``).

Usage::

    python3 scripts/verify_release_pipeline.py \\
        --version 0.1.0 --out-dir dist/release-0.1.0
    python3 scripts/verify_release_pipeline.py \\
        --version 0.1.0 --out-dir dist/release-0.1.0 --verify-only
"""

from __future__ import annotations

import argparse
import hashlib
import json
import subprocess
import sys
import tarfile
from pathlib import Path

# Note [Release pipeline coordinator]
# The coordinator shells out to the three real distribution builders
# (relocatable archives, GHCup channel, Linux package repos) instead of
# reimplementing them, so the shipped bytes are exactly what those
# builders emit. Aggregation (SHA256SUMS, relocation report, release
# manifest) is canonicalized here: sorted rows, fixed key order, LF
# newlines, no timestamps. See Note [Deterministic release manifest].

# Note [Deterministic release manifest]
# ``release-manifest-<version>.json`` lists every shipped artifact sorted
# by relative path with ``json.dumps(..., sort_keys=True, indent=2)`` plus
# one trailing newline. The manifest never lists itself (self-inclusion
# would make the digest fixed point unrepresentable); the verifier
# recomputes every listed size/digest from disk. See Note [Release
# pipeline coordinator].

ROOT = Path(__file__).resolve().parents[1]
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"
CHANNEL = ROOT / "scripts" / "generate_ghcup_channel.py"
LINUX_REPOS = ROOT / "scripts" / "build_linux_pkg_repos.py"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
LINUX_ARCHES = ("x86_64", "aarch64")
DEB_ARCH_OF = {"x86_64": "amd64", "aarch64": "arm64"}

DEFAULT_VERSION = "0.1.0"

# Absolute-path markers that must never appear in shipped archive text
# payloads. See Note [Release pipeline coordinator].
FORBIDDEN_PREFIXES = ("/nix/store", "/Users/")

MANIFEST_FORMAT = "release-manifest-v1"


def archive_name(version: str, target: str) -> str:
    """Release archive file name for ``version``/``target``."""
    return "ghc-jvm-%s-%s.tar.gz" % (version, target)


def channel_name(version: str) -> str:
    """GHCup channel fragment file name for ``version``."""
    return "ghcup-jvm-ghc-%s.yaml" % version


def report_name(version: str) -> str:
    """Consolidated relocation report file name for ``version``."""
    return "relocation-report-%s.json" % version


def manifest_name(version: str) -> str:
    """Release manifest file name for ``version``."""
    return "release-manifest-%s.json" % version


def sha256_of(path: Path) -> str:
    """SHA-256 hex digest of a file."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _run(cmd: list, errors: list, where: str) -> bool:
    """Run ``cmd`` (argv, no shell); record failures in ``errors``."""
    try:
        proc = subprocess.run(
            cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600
        )
    except (OSError, subprocess.SubprocessError) as exc:
        errors.append("%s: failed to launch: %s" % (where, exc))
        return False
    if proc.returncode != 0:
        tail = (proc.stderr or proc.stdout or "")[-2000:]
        errors.append("%s: exit %d: %s" % (where, proc.returncode, tail))
        return False
    return True


def _linux_triple(rpm_arch: str) -> str:
    if rpm_arch == "x86_64":
        return "linux-x86_64"
    return "linux-arm64"


def build_archives(out_dir: Path, version: str, targets: list,
                   errors: list) -> bool:
    """Build every relocatable target archive; fail closed on any error."""
    # See Note [Release pipeline coordinator].
    ok = True
    for target in targets:
        archive = out_dir / archive_name(version, target)
        stage = out_dir / "stages" / ("stage-" + target)
        cmd = [
            sys.executable, str(BUILDER),
            "--target", target,
            "--version", version,
            "--archive", str(archive),
            "--stage-dir", str(stage),
        ]
        if not _run(cmd, errors, "archive %s" % target):
            ok = False
    return ok


def aggregate_sums(out_dir: Path, version: str, targets: list,
                   errors: list) -> bool:
    """Aggregate one canonical sorted multi-target ``SHA256SUMS``."""
    # See Note [Release pipeline coordinator].
    lines = []
    for target in sorted(targets):
        archive = out_dir / archive_name(version, target)
        if not archive.is_file():
            errors.append("SHA256SUMS: missing archive for target %s" % target)
            return False
        lines.append("%s  %s\n" % (sha256_of(archive),
                                   archive_name(version, target)))
    (out_dir / "SHA256SUMS").write_text("".join(sorted(lines)),
                                        encoding="utf-8")
    return True


def build_relocation_report(out_dir: Path, version: str, targets: list,
                            errors: list) -> bool:
    """Consolidate per-archive relocation manifests into one report."""
    # See Note [Release pipeline coordinator].
    entries = []
    for target in sorted(targets):
        manifest_file = out_dir / (archive_name(version, target)
                                   + ".relocation.json")
        if not manifest_file.is_file():
            errors.append("relocation report: missing manifest for %s"
                          % target)
            return False
        try:
            manifest = json.loads(manifest_file.read_text(encoding="utf-8"))
        except ValueError as exc:
            errors.append("relocation report: unreadable manifest for %s: %s"
                          % (target, exc))
            return False
        if manifest.get("version") != version:
            errors.append("relocation report: version drift for %s" % target)
            return False
        archive = out_dir / archive_name(version, target)
        entries.append({
            "target": target,
            "triple": target,
            "archive": archive_name(version, target),
            "top": manifest.get("top"),
            "size": archive.stat().st_size,
            "sha256": manifest.get("sha256"),
        })
    report = {
        "format": "relocation-report-v1",
        "version": version,
        "targets": sorted(targets),
        "archives": entries,
    }
    (out_dir / report_name(version)).write_text(
        json.dumps(report, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    return True


def default_base_uri(version: str) -> str:
    """Default HTTPS download base URI for ``version``."""
    return "https://downloads.example.invalid/ghc-jvm/%s" % version


def default_changelog(version: str) -> str:
    """Default HTTPS changelog URL for ``version``."""
    return "https://example.invalid/ghc-jvm/notes/%s" % version


def build_channel(out_dir: Path, version: str, base_uri: str,
                  changelog: str, errors: list) -> bool:
    """Generate the GHCup channel fragment and run its strict ``--verify``."""
    # See Note [Release pipeline coordinator].
    channel = out_dir / channel_name(version)
    gen = [
        sys.executable, str(CHANNEL),
        "--dist-dir", str(out_dir),
        "--version", version,
        "--base-uri", base_uri,
        "--changelog", changelog,
        "--output", str(channel),
    ]
    if not _run(gen, errors, "ghcup channel"):
        return False
    verify = [
        sys.executable, str(CHANNEL),
        "--verify",
        "--channel", str(channel),
        "--dist-dir", str(out_dir),
    ]
    return _run(verify, errors, "ghcup channel --verify")


def build_linux_repos(out_dir: Path, version: str, errors: list) -> bool:
    """Build the Linux ``.deb``/APT + ``.rpm``/repomd trees and ``--verify``."""
    # See Note [Release pipeline coordinator].
    linux_dir = out_dir / "linux"
    build = [
        sys.executable, str(LINUX_REPOS),
        "--out", str(linux_dir),
        "--version", version,
    ]
    if not _run(build, errors, "linux repos"):
        return False
    verify = [
        sys.executable, str(LINUX_REPOS),
        "--out", str(linux_dir),
        "--version", version,
        "--verify",
    ]
    return _run(verify, errors, "linux repos --verify")


def collect_artifacts(out_dir: Path, version: str, targets: list) -> list:
    """Every shipped artifact row for the release manifest (sorted)."""
    # See Note [Deterministic release manifest].
    rows = []
    for target in targets:
        name = archive_name(version, target)
        path = out_dir / name
        rows.append({
            "relpath": name,
            "kind": "archive",
            "target": target,
            "triple": target,
            "size": path.stat().st_size,
            "sha256": sha256_of(path),
        })
        sidecar = name + ".relocation.json"
        sidecar_path = out_dir / sidecar
        rows.append({
            "relpath": sidecar,
            "kind": "relocation-manifest",
            "target": target,
            "triple": target,
            "size": sidecar_path.stat().st_size,
            "sha256": sha256_of(sidecar_path),
        })
    for name, kind in ((report_name(version), "relocation-report"),
                       ("SHA256SUMS", "checksums"),
                       (channel_name(version), "ghcup-channel")):
        path = out_dir / name
        rows.append({
            "relpath": name,
            "kind": kind,
            "target": "all",
            "triple": "all",
            "size": path.stat().st_size,
            "sha256": sha256_of(path),
        })
    linux_dir = out_dir / "linux"
    for path in sorted(p for p in linux_dir.rglob("*") if p.is_file()):
        relpath = "linux/" + path.relative_to(linux_dir).as_posix()
        triple = "all"
        target = "all"
        name = path.name
        if name.endswith(".deb"):
            deb_arch = name.rsplit("_", 1)[-1].rsplit(".", 1)[0]
            rpm_arch = "x86_64" if deb_arch == "amd64" else "aarch64"
            triple = _linux_triple(rpm_arch)
            target = triple
        elif name.endswith(".rpm"):
            rpm_arch = name.rsplit(".", 2)[-2]
            triple = _linux_triple(rpm_arch)
            target = triple
        rows.append({
            "relpath": relpath,
            "kind": "linux-repo",
            "target": target,
            "triple": triple,
            "size": path.stat().st_size,
            "sha256": sha256_of(path),
        })
    rows.sort(key=lambda row: row["relpath"])
    return rows


def write_release_manifest(out_dir: Path, version: str, base_uri: str,
                           changelog: str, targets: list) -> Path:
    """Emit the deterministic ``release-manifest-<version>.json``."""
    # See Note [Deterministic release manifest].
    manifest = {
        "format": MANIFEST_FORMAT,
        "version": version,
        "targets": sorted(targets),
        "linux_arches": list(LINUX_ARCHES),
        "base_uri": base_uri,
        "changelog": changelog,
        "artifacts": collect_artifacts(out_dir, version, targets),
    }
    path = out_dir / manifest_name(version)
    path.write_text(json.dumps(manifest, indent=2, sort_keys=True) + "\n",
                    encoding="utf-8")
    return path


def scan_archive_forbidden(archive: Path, errors: list) -> None:
    """Fail closed on host-path or Python-wrapper leaks in ``archive``."""
    # See Note [Release pipeline coordinator]: INV-COMP-006 forbids
    # ``/nix/store`` / ``/Users/`` embeds and Python-runtime wrapper
    # dependencies in shipped archives.
    try:
        members = tarfile.open(archive, "r:gz").getmembers()
    except (tarfile.TarError, OSError, EOFError) as exc:
        errors.append("%s: unreadable archive: %s" % (archive.name, exc))
        return
    for member in members:
        if member.name.endswith(".py"):
            errors.append("%s: ships Python source: %s"
                          % (archive.name, member.name))
        if not member.isfile():
            continue
        handle = tarfile.open(archive, "r:gz").extractfile(member)
        if handle is None:
            continue
        try:
            text = handle.read().decode("utf-8")
        except UnicodeDecodeError:
            continue
        for prefix in FORBIDDEN_PREFIXES:
            if prefix in text:
                errors.append("%s: non-relocatable path %r in %s"
                              % (archive.name, prefix, member.name))


def verify_pipeline(out_dir: Path, version: str, targets: list) -> list:
    """Audit an existing pipeline output tree; error strings (empty is OK)."""
    # See Note [Release pipeline coordinator].
    errors: list = []
    if not out_dir.is_dir():
        return ["output dir missing: %s" % out_dir]
    sums_file = out_dir / "SHA256SUMS"
    sums: dict = {}
    if not sums_file.is_file():
        errors.append("SHA256SUMS missing")
    else:
        for lineno, line in enumerate(
                sums_file.read_text(encoding="utf-8").splitlines(), 1):
            if not line.strip():
                continue
            parts = line.split()
            if len(parts) != 2:
                errors.append("SHA256SUMS line %d malformed" % lineno)
                continue
            sums[parts[1]] = parts[0]
    for target in targets:
        name = archive_name(version, target)
        archive = out_dir / name
        if not archive.is_file():
            errors.append("missing target archive: %s" % name)
            continue
        digest = sha256_of(archive)
        if name in sums and sums[name] != digest:
            errors.append("SHA256SUMS mismatch for %s" % name)
        manifest_file = out_dir / (name + ".relocation.json")
        if not manifest_file.is_file():
            errors.append("missing relocation manifest for %s" % name)
        else:
            try:
                manifest = json.loads(
                    manifest_file.read_text(encoding="utf-8"))
            except ValueError:
                errors.append("relocation manifest unreadable for %s" % name)
                manifest = {}
            if manifest.get("sha256") != digest:
                errors.append("relocation manifest mismatch for %s" % name)
            if manifest.get("version") != version:
                errors.append("relocation manifest version drift for %s"
                              % name)
        scan_archive_forbidden(archive, errors)
        cmd = [sys.executable, str(BUILDER), "--verify",
               "--archive", str(archive), "--target", target]
        _run(cmd, errors, "archive --verify %s" % target)
    channel = out_dir / channel_name(version)
    if not channel.is_file():
        errors.append("missing GHCup channel: %s" % channel.name)
    else:
        cmd = [sys.executable, str(CHANNEL), "--verify",
               "--channel", str(channel), "--dist-dir", str(out_dir)]
        _run(cmd, errors, "ghcup channel --verify")
    linux_dir = out_dir / "linux"
    if not linux_dir.is_dir():
        errors.append("missing linux repo tree")
    else:
        cmd = [sys.executable, str(LINUX_REPOS), "--out", str(linux_dir),
               "--version", version, "--verify"]
        _run(cmd, errors, "linux repos --verify")
    manifest_path = out_dir / manifest_name(version)
    if not manifest_path.is_file():
        errors.append("missing release manifest: %s" % manifest_path.name)
    else:
        try:
            manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        except ValueError:
            errors.append("release manifest unreadable")
            manifest = {}
        if manifest.get("version") != version:
            errors.append("release manifest version drift: %r"
                          % (manifest.get("version"),))
        for row in manifest.get("artifacts", []):
            relpath = row.get("relpath", "")
            if relpath == manifest_path.name:
                continue
            target = out_dir / relpath
            if not target.is_file():
                errors.append("manifest artifact missing: %s" % relpath)
                continue
            if target.stat().st_size != row.get("size"):
                errors.append("manifest size mismatch: %s" % relpath)
            if sha256_of(target) != row.get("sha256"):
                errors.append("manifest digest mismatch: %s" % relpath)
    return errors


def parse_args(argv=None):
    """Parse pipeline CLI flags."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--version", default=DEFAULT_VERSION)
    parser.add_argument("--out-dir", default=None)
    parser.add_argument("--targets", nargs="*", default=list(TARGETS),
                        choices=list(TARGETS))
    parser.add_argument("--base-uri", default=None)
    parser.add_argument("--changelog", default=None)
    parser.add_argument("--verify-only", action="store_true")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    """Run the release pipeline (or audit it with ``--verify-only``)."""
    args = parse_args(argv)
    if not args.out_dir:
        print("error: --out-dir is required", file=sys.stderr)
        return 2
    if not args.targets:
        print("error: --targets must name at least one target",
              file=sys.stderr)
        return 2
    out_dir = Path(args.out_dir)
    base_uri = args.base_uri or default_base_uri(args.version)
    changelog = args.changelog or default_changelog(args.version)
    if not base_uri.startswith("https://"):
        print("error: --base-uri must be HTTPS", file=sys.stderr)
        return 2
    if not changelog.startswith("https://"):
        print("error: --changelog must be HTTPS", file=sys.stderr)
        return 2
    if args.verify_only:
        errors = verify_pipeline(out_dir, args.version, list(args.targets))
        for error in errors:
            print("verify: %s" % error, file=sys.stderr)
        if errors:
            return 1
        print("verify: %s OK (%s)" % (out_dir, args.version))
        return 0
    errors = []
    out_dir.mkdir(parents=True, exist_ok=True)
    if not build_archives(out_dir, args.version, list(args.targets), errors):
        for error in errors:
            print("error: %s" % error, file=sys.stderr)
        return 1
    if not aggregate_sums(out_dir, args.version, list(args.targets), errors):
        for error in errors:
            print("error: %s" % error, file=sys.stderr)
        return 1
    if not build_relocation_report(out_dir, args.version,
                                   list(args.targets), errors):
        for error in errors:
            print("error: %s" % error, file=sys.stderr)
        return 1
    if not build_channel(out_dir, args.version, base_uri, changelog, errors):
        for error in errors:
            print("error: %s" % error, file=sys.stderr)
        return 1
    if not build_linux_repos(out_dir, args.version, errors):
        for error in errors:
            print("error: %s" % error, file=sys.stderr)
        return 1
    manifest_path = write_release_manifest(out_dir, args.version, base_uri,
                                           changelog, list(args.targets))
    post = verify_pipeline(out_dir, args.version, list(args.targets))
    if post:
        for error in post:
            print("verify: %s" % error, file=sys.stderr)
        return 1
    print("release: %s" % manifest_path)
    return 0


if __name__ == "__main__":
    sys.exit(main())
