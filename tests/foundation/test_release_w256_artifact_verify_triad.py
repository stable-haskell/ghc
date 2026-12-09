# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the release-distribution artifact verifier.

Covers ``scripts/verify_release_artifacts.py``: ``SHA256SUMS``
manifest structure + digest agreement, zero runtime
``python``/``python3`` references in ``.tar.gz``/``.deb``/``.pkg``/``.dmg``
payloads (``INV-COMP-006``), required RTS/driver payload presence,
``.deb`` ``ar`` structure, and the mock-safe ``--dry-run`` vs real
``--check`` (``codesign --verify`` / ``llvm-readobj``) split.

Regression: a single tampered byte in a shipped archive and a forged
manifest digest each fail ``--check`` closed (the digest leg is not
vacuous).

Positive (+): clean ``.tar.gz`` (macOS/Linux layout), ``.deb``,
``.pkg``, and ``.dmg`` fixtures pass ``--check`` and ``--dry-run``;
``--dry-run`` never launches a subprocess (passes with ``PATH``
stripped of ``codesign``/``llvm-readobj``); a fake passing
``codesign`` (``/bin/true``) keeps ``--check`` green.

Negative (-): a ``python3`` shebang member, a member named
``python3``, a missing RTS jar, a missing driver launcher, an
unlisted extra file, a malformed manifest line, a ``.deb`` missing
``control.tar.*``, and ``--require-signed`` with a failing
``codesign`` (``/bin/false``) each fail closed with a nonzero exit.
"""

from __future__ import annotations

import hashlib
import io
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "verify_release_artifacts.py"

TOP = "ghc-jvm-0.1.0-linux-x86_64"
DRIVER = "#!/bin/sh\nset -eu\nexec java -cp lib/ghc-jvm-rts.jar Main \"$@\"\n"
RTS_JAR = b"PK\x03\x04fake-rts-jar-bytes"
COMPILER_JAR = b"PK\x03\x04fake-compiler-jar-bytes"


def _good_files(top: str = TOP) -> dict:
    return {
        "%s/bin/jvm-unknown-java25-ghc" % top: DRIVER.encode(),
        "%s/MANIFEST.sha256" % top: b"deadbeef  bin/jvm-unknown-java25-ghc\n",
        "%s/lib/ghc-jvm-rts.jar" % top: RTS_JAR,
        "%s/libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar" % top: COMPILER_JAR,
    }


def _write_tar(path: Path, files: dict) -> None:
    with tarfile.open(str(path), "w:gz") as tar:
        for name, data in files.items():
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mtime = 0
            info.mode = 0o755 if name.endswith("jvm-unknown-java25-ghc") else 0o644
            tar.addfile(info, io.BytesIO(data))


def _ar_entry(name: str, data: bytes) -> bytes:
    header = "%-16s%-12d%-6d%-6d%-8o%-10d`\n" % (name, 0, 0, 0, 0o644, len(data))
    blob = header.encode("ascii") + data
    if len(data) % 2:
        blob += b"\n"
    return blob


def _write_deb(path: Path, data_files: dict, with_control: bool = True) -> None:
    data_bio = io.BytesIO()
    with tarfile.open(fileobj=data_bio, mode="w:gz") as tar:
        for name, data in data_files.items():
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mtime = 0
            tar.addfile(info, io.BytesIO(data))
    blob = b"!<arch>\n"
    blob += _ar_entry("debian-binary", b"2.0\n")
    if with_control:
        control_bio = io.BytesIO()
        with tarfile.open(fileobj=control_bio, mode="w:gz") as tar:
            control = b"Package: jvm-ghc\nVersion: 0.1.0\n"
            info = tarfile.TarInfo("control")
            info.size = len(control)
            info.mtime = 0
            tar.addfile(info, io.BytesIO(control))
        blob += _ar_entry("control.tar.gz", control_bio.getvalue())
    blob += _ar_entry("data.tar.gz", data_bio.getvalue())
    path.write_bytes(blob)


def _write_manifest(directory: Path, names: list) -> Path:
    lines = []
    for name in sorted(names):
        digest = hashlib.sha256((directory / name).read_bytes()).hexdigest()
        lines.append("%s  %s\n" % (digest, name))
    manifest = directory / "SHA256SUMS"
    manifest.write_text("".join(lines), encoding="utf-8")
    return manifest


def _run(*args: str, path_override: str | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if path_override is not None:
        env["PATH"] = path_override
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300, env=env,
    )


def _stage(tmp: Path, artifacts: dict, manifest_names: list | None = None) -> Path:
    directory = tmp / "dist"
    directory.mkdir(parents=True, exist_ok=True)
    for name, data in artifacts.items():
        (directory / name).write_bytes(data)
    _write_manifest(directory, manifest_names if manifest_names is not None
                    else list(artifacts))
    return directory


class ReleaseArtifactRegression(unittest.TestCase):
    def test_tampered_archive_byte_fails_check(self) -> None:
        """Regression: one flipped byte in a shipped archive fails closed."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-reg-") as raw:
            tmp = Path(raw)
            tar_path = tmp / "ghc-jvm-0.1.0-linux-x86_64.tar.gz"
            _write_tar(tar_path, _good_files())
            directory = _stage(tmp / "stage", {tar_path.name: tar_path.read_bytes()})
            staged = directory / tar_path.name
            data = bytearray(staged.read_bytes())
            data[len(data) // 2] ^= 0x01
            staged.write_bytes(bytes(data))
            proc = _run("--check", "--artifact-dir", str(directory))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("sha256 mismatch", proc.stderr)

    def test_forged_manifest_digest_fails_check(self) -> None:
        """Regression: a forged manifest digest fails closed."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-reg-") as raw:
            tmp = Path(raw)
            tar_path = tmp / "ghc-jvm-0.1.0-linux-x86_64.tar.gz"
            _write_tar(tar_path, _good_files())
            directory = _stage(tmp / "stage", {tar_path.name: tar_path.read_bytes()})
            manifest = directory / "SHA256SUMS"
            line = manifest.read_text(encoding="utf-8")
            forged = "0" * 64 + line[64:]
            manifest.write_text(forged, encoding="utf-8")
            proc = _run("--check", "--artifact-dir", str(directory))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("sha256 mismatch", proc.stderr)


class ReleaseArtifactPositive(unittest.TestCase):
    def _clean_dir(self, tmp: Path) -> Path:
        tar_path = tmp / "ghc-jvm-0.1.0-linux-x86_64.tar.gz"
        mac_tar = tmp / "ghc-jvm-0.1.0-darwin-arm64.tar.gz"
        _write_tar(tar_path, _good_files())
        _write_tar(mac_tar, _good_files("ghc-jvm-0.1.0-darwin-arm64"))
        deb_path = tmp / "jvm-ghc_0.1.0_amd64.deb"
        _write_deb(deb_path, {"usr/bin/jvm-unknown-java25-ghc": b"#!/bin/sh\nexec ghc\n"})
        pkg_path = tmp / "ghc-jvm-0.1.0-darwin-arm64.pkg"
        pkg_path.write_bytes(b"flat-package-payload-bytes")
        dmg_path = tmp / "ghc-jvm-0.1.0-darwin-arm64.dmg"
        dmg_path.write_bytes(b"disk-image-payload-bytes")
        blobs = {p.name: p.read_bytes()
                 for p in (tar_path, mac_tar, deb_path, pkg_path, dmg_path)}
        return _stage(tmp / "stage", blobs)

    def test_clean_tree_passes_check(self) -> None:
        """Positive (+): clean .tar.gz/.deb/.pkg/.dmg tree passes --check."""
        if shutil.which("true") is None:
            self.skipTest("no /bin/true stand-in for codesign")
        with tempfile.TemporaryDirectory(prefix="w256-artifact-pos-") as raw:
            directory = self._clean_dir(Path(raw))
            proc = _run("--check", "--artifact-dir", str(directory),
                        "--codesign", shutil.which("true"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("PASS", proc.stdout)

    def test_clean_tree_passes_dry_run_without_tools(self) -> None:
        """Positive (+): --dry-run is mock-safe with no codesign/readobj."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-pos-") as raw:
            tmp = Path(raw)
            (tmp / "empty-path").mkdir()
            directory = self._clean_dir(tmp)
            proc = _run("--dry-run", "--artifact-dir", str(directory),
                        path_override=str(tmp / "empty-path"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("would verify", proc.stdout)

    def test_passing_codesign_keeps_check_green(self) -> None:
        """Positive (+): a successful codesign leg keeps --check green."""
        if shutil.which("true") is None:
            self.skipTest("no /bin/true stand-in for codesign")
        with tempfile.TemporaryDirectory(prefix="w256-artifact-pos-") as raw:
            directory = self._clean_dir(Path(raw))
            proc = _run("--check", "--artifact-dir", str(directory),
                        "--codesign", shutil.which("true"))
            self.assertEqual(proc.returncode, 0, proc.stderr)


class ReleaseArtifactNegative(unittest.TestCase):
    def _check_fails(self, tmp: Path, blobs: dict,
                     extra_args: list | None = None) -> subprocess.CompletedProcess:
        directory = _stage(tmp / "stage", blobs)
        return _run("--check", "--artifact-dir", str(directory),
                    *(extra_args or []))

    def test_python_shebang_member_fails(self) -> None:
        """Negative (-): a python3 launcher member fails INV-COMP-006."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            files = _good_files()
            files["%s/bin/helper" % TOP] = b"#!/usr/bin/env python3\nprint(1)\n"
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, files)
            proc = self._check_fails(tmp, {tar_path.name: tar_path.read_bytes()})
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("python reference", proc.stderr)

    def test_python_named_member_fails(self) -> None:
        """Negative (-): a member named python3 fails even with clean bytes."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            files = _good_files()
            files["%s/bin/python3" % TOP] = b"#!/bin/sh\nexec java Main\n"
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, files)
            proc = self._check_fails(tmp, {tar_path.name: tar_path.read_bytes()})
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("python reference", proc.stderr)

    def test_missing_rts_jar_fails(self) -> None:
        """Negative (-): an archive without the RTS jar is refused."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            files = {k: v for k, v in _good_files().items() if "rts" not in k}
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, files)
            proc = self._check_fails(tmp, {tar_path.name: tar_path.read_bytes()})
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("missing required RTS", proc.stderr)

    def test_missing_driver_fails(self) -> None:
        """Negative (-): an archive without the driver launcher is refused."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            files = {k: v for k, v in _good_files().items()
                     if "jvm-unknown-java25-ghc" not in k}
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, files)
            proc = self._check_fails(tmp, {tar_path.name: tar_path.read_bytes()})
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("missing required payload", proc.stderr)

    def test_unlisted_extra_file_refused_as_unsigned(self) -> None:
        """Negative (-): an extra file absent from the manifest is refused."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, _good_files())
            blobs = {tar_path.name: tar_path.read_bytes()}
            directory = _stage(tmp / "stage", blobs)
            (directory / "rogue.tar.gz").write_bytes(b"unsigned-bytes")
            proc = _run("--check", "--artifact-dir", str(directory))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unsigned", proc.stderr)

    def test_malformed_manifest_fails(self) -> None:
        """Negative (-): a malformed manifest line fails closed."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, _good_files())
            directory = _stage(tmp / "stage", {tar_path.name: tar_path.read_bytes()})
            (directory / "SHA256SUMS").write_text("not-a-digest  a.tar.gz\n",
                                                 encoding="utf-8")
            proc = _run("--check", "--artifact-dir", str(directory))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("malformed", proc.stderr)

    def test_deb_without_control_fails(self) -> None:
        """Negative (-): a .deb missing control.tar.* is refused."""
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            deb_path = tmp / "jvm-ghc_0.1.0_amd64.deb"
            _write_deb(deb_path,
                       {"usr/bin/jvm-unknown-java25-ghc": b"#!/bin/sh\nexec ghc\n"},
                       with_control=False)
            proc = self._check_fails(tmp, {deb_path.name: deb_path.read_bytes()})
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("control.tar", proc.stderr)

    def test_real_codesign_rejects_unsigned_pkg(self) -> None:
        """Negative (-): the real codesign tool rejects an unsigned .pkg."""
        if sys.platform != "darwin" or shutil.which("codesign") is None:
            self.skipTest("needs macOS codesign")
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            blobs = {"unsigned.pkg": b"flat-package-payload-bytes"}
            directory = _stage(tmp / "stage", blobs)
            proc = _run("--check", "--artifact-dir", str(directory))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("codesign", proc.stderr)

    def test_require_signed_with_failing_codesign_fails(self) -> None:
        """Negative (-): --require-signed fails a bad codesign result."""
        if shutil.which("false") is None:
            self.skipTest("no /bin/false stand-in for codesign")
        with tempfile.TemporaryDirectory(prefix="w256-artifact-neg-") as raw:
            tmp = Path(raw)
            tar_path = tmp / "a.tar.gz"
            _write_tar(tar_path, _good_files())
            blobs = {tar_path.name: tar_path.read_bytes(),
                     "sig-check.pkg": b"flat-package-payload-bytes"}
            proc = self._check_fails(tmp, blobs,
                                     ["--require-signed", "--codesign",
                                      shutil.which("false")])
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("codesign", proc.stderr)


if __name__ == "__main__":
    unittest.main()
