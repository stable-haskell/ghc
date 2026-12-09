# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w258 release-bundle hardening.

Covers ``scripts/package_release_bundle.py`` and
``scripts/verify_release_artifacts.py``: zero-Python shipped payload
(``INV-COMP-006``: ``.py`` names, ``python`` references, unverified
``ghc-jvm-placeholder`` binaries refused at ``--collect`` and
``--verify``/``--check``), real-archive magic checks, Mach-O/ELF header
classification with ``llvm-readobj``/``codesign`` legs
(``INV-QUAL-002``), and live JSON receipt emission (``INV-TEST-005``).

Bundles under test are built with the real
``scripts/build_relocatable_archive.py`` pipeline (``stage_tree`` +
``write_archive``) with placeholder JAR bytes swapped for fake-real
``PK`` bytes, so every archive also passes the real builder
``--verify`` leg.

Regression: a bundle archive carrying the real builder's placeholder
JARs is refused at ``--collect`` time, and one flipped staged byte
fails ``--verify`` closed (the digest leg is not vacuous).

Positive (+): a clean two-target bundle passes ``--collect`` +
``--verify`` with a live receipt whose digests match a recomputation
from disk; a clean artifact dir (tar.gz with ELF/Mach-O members plus a
flat .pkg) passes ``--check`` with a live receipt; ``--dry-run`` stays
mock-safe with tools stripped from ``PATH``.

Negative (-): a ``.py`` member, a ``python`` shebang member, a renamed
non-archive wearing ``.tar.gz``, and ``--require-signed`` with failing
verifier tools each fail closed with a nonzero exit.
"""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUNDLE_SCRIPT = ROOT / "scripts" / "package_release_bundle.py"
ARTIFACT_SCRIPT = ROOT / "scripts" / "verify_release_artifacts.py"
BUILDER_PATH = ROOT / "scripts" / "build_relocatable_archive.py"

VERSION = "0.1.0"
TARGETS = ("darwin-arm64", "linux-x86_64")
FAKE_JAR = b"PK\x03\x04fake-real-jar-bytes-for-w258"
FAKE_ELF = (
    b"\x7fELF\x02\x01\x01\x00" + b"\x00" * 8 +
    b"\x02\x00\x3e\x00\x01\x00\x00\x00" + b"\x00" * 28 +
    b"\x40\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00"
)
FAKE_MACHO = b"\xcf\xfa\xed\xfe" + b"\x00" * 60


def _load_builder():
    spec = importlib.util.spec_from_file_location(
        "w258_build_relocatable_archive", str(BUILDER_PATH))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


_BUILDER = _load_builder()


def _real_archive(dist_dir: Path, target: str, swaps: dict | None = None) -> Path:
    """Build a real builder archive; swap placeholder jars unless told not to."""
    stage_parent = dist_dir / ("stage-%s" % target)
    top = _BUILDER.stage_tree(stage_parent, VERSION, target)
    if swaps is None:
        # Map every staged jar (both lib/ and libexec/ layouts) explicitly.
        swaps = {}
        for name in _BUILDER.JAR_NAMES:
            swaps["libexec/ghc-jvm/jvm/%s" % name] = FAKE_JAR + name.encode()
        for rel in _BUILDER.LIB_JARS:
            swaps[rel] = FAKE_JAR + Path(rel).name.encode()
    for rel, blob in swaps.items():
        (top / rel).write_bytes(blob)
    _BUILDER.write_manifest_sha256(top)
    archive = dist_dir / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
    _BUILDER.write_archive(top, archive, _BUILDER.DEFAULT_MTIME)
    return archive


def _run_bundle(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(BUNDLE_SCRIPT), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


def _run_artifacts(*args: str,
                   path_override: str | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if path_override is not None:
        env["PATH"] = path_override
    return subprocess.run(
        [sys.executable, str(ARTIFACT_SCRIPT), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300, env=env)


def _write_artifact_manifest(directory: Path, names: list) -> Path:
    lines = []
    for name in sorted(names):
        digest = hashlib.sha256((directory / name).read_bytes()).hexdigest()
        lines.append("%s  %s\n" % (digest, name))
    manifest = directory / "SHA256SUMS"
    manifest.write_text("".join(lines), encoding="utf-8")
    return manifest


def _clean_tar_bytes(top: str = "ghc-jvm-0.1.0-linux-x86_64") -> bytes:
    import io as _io
    files = {
        "%s/bin/jvm-unknown-java25-ghc" % top:
            b"#!/bin/sh\nset -eu\nexec java -cp lib/rts.jar Main \"$@\"\n",
        "%s/MANIFEST.sha256" % top: b"deadbeef  bin/jvm-unknown-java25-ghc\n",
        "%s/lib/ghc-jvm-rts.jar" % top: b"PK\x03\x04fake-rts-jar-bytes",
        "%s/bin/native-helper" % top: FAKE_ELF,
        "%s/bin/macho-helper" % top: FAKE_MACHO,
    }
    bio = _io.BytesIO()
    with tarfile.open(fileobj=bio, mode="w:gz") as tar:
        for name, data in files.items():
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mtime = 0
            info.mode = 0o755 if name.endswith("-helper") else 0o644
            tar.addfile(info, _io.BytesIO(data))
    return bio.getvalue()


class BundleRegression(unittest.TestCase):
    def test_placeholder_archive_refused_at_collect(self) -> None:
        """Regression: builder placeholder JARs are refused before binding."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-reg-") as raw:
            tmp = Path(raw)
            dist = tmp / "dist"
            dist.mkdir()
            # No jar swaps: the genuine builder output carries placeholder jars.
            top_parent = dist / "stage-linux-x86_64"
            top = _BUILDER.stage_tree(top_parent, VERSION, "linux-x86_64")
            _BUILDER.write_manifest_sha256(top)
            archive = dist / ("ghc-jvm-%s-linux-x86_64.tar.gz" % VERSION)
            _BUILDER.write_archive(top, archive, _BUILDER.DEFAULT_MTIME)
            proc = _run_bundle("--collect", "--dist-dir", str(dist),
                               "--bundle-dir", str(tmp / "bundle"),
                               "--version", VERSION,
                               "--targets", "linux-x86_64")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("placeholder", proc.stderr)

    def test_tampered_staged_byte_fails_verify(self) -> None:
        """Regression: one flipped staged byte fails --verify closed."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-reg-") as raw:
            tmp = Path(raw)
            dist = tmp / "dist"
            dist.mkdir()
            _real_archive(dist, "linux-x86_64")
            bundle = tmp / "bundle"
            proc = _run_bundle("--collect", "--dist-dir", str(dist),
                               "--bundle-dir", str(bundle),
                               "--version", VERSION,
                               "--targets", "linux-x86_64")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            staged = bundle / ("ghc-jvm-%s-linux-x86_64.tar.gz" % VERSION)
            data = bytearray(staged.read_bytes())
            data[len(data) // 2] ^= 0x01
            staged.write_bytes(bytes(data))
            verify = _run_bundle("--verify", "--bundle-dir", str(bundle),
                                 "--version", VERSION)
            self.assertNotEqual(verify.returncode, 0)
            self.assertIn("mismatch", verify.stderr)


class BundlePositive(unittest.TestCase):
    def _collect_clean(self, tmp: Path) -> tuple:
        dist = tmp / "dist"
        dist.mkdir()
        for target in TARGETS:
            _real_archive(dist, target)
        bundle = tmp / "bundle"
        receipt = tmp / "receipt.json"
        proc = _run_bundle("--collect", "--dist-dir", str(dist),
                           "--bundle-dir", str(bundle),
                           "--version", VERSION,
                           "--targets", *TARGETS,
                           "--receipt", str(receipt))
        return proc, bundle, receipt

    def test_clean_bundle_collect_verify_with_live_receipt(self) -> None:
        """Positive (+): clean bundle passes with live, exact receipts."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-pos-") as raw:
            tmp = Path(raw)
            proc, bundle, _ = self._collect_clean(tmp)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            verify_receipt = tmp / "verify-receipt.json"
            verify = _run_bundle("--verify", "--bundle-dir", str(bundle),
                                 "--version", VERSION,
                                 "--receipt", str(verify_receipt))
            self.assertEqual(verify.returncode, 0, verify.stderr)
            self.assertIn("OK", verify.stdout)
            self.assertIn("hygiene", verify.stdout)
            self.assertIn("headers", verify.stdout)
            receipt = json.loads(verify_receipt.read_text(encoding="utf-8"))
            self.assertEqual(receipt["format"], "release-bundle-receipt-v1")
            self.assertTrue(receipt["ok"])
            self.assertEqual(receipt["errors"], [])
            for row in receipt["artifacts"]:
                if row["relpath"] in ("SHA256SUMS", "bundle-manifest.json"):
                    continue
                live = hashlib.sha256(
                    (bundle / row["relpath"]).read_bytes()).hexdigest()
                self.assertEqual(row["sha256"], live)

    def test_clean_artifacts_check_with_live_receipt(self) -> None:
        """Positive (+): clean artifact dir passes --check with a receipt."""
        if shutil.which("true") is None:
            self.skipTest("no /bin/true stand-in for codesign")
        with tempfile.TemporaryDirectory(prefix="w258-artifact-pos-") as raw:
            tmp = Path(raw)
            directory = tmp / "release"
            directory.mkdir()
            (directory / "ghc-jvm-0.1.0-linux-x86_64.tar.gz").write_bytes(
                _clean_tar_bytes())
            (directory / "ghc-jvm-0.1.0-darwin-arm64.pkg").write_bytes(
                b"flat-package-payload-bytes")
            _write_artifact_manifest(
                directory, ["ghc-jvm-0.1.0-linux-x86_64.tar.gz",
                            "ghc-jvm-0.1.0-darwin-arm64.pkg"])
            receipt = tmp / "artifacts-receipt.json"
            proc = _run_artifacts("--check", "--artifact-dir", str(directory),
                                  "--receipt", str(receipt),
                                  "--codesign", shutil.which("true"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("PASS", proc.stdout)
            self.assertIn("native-headers leg", proc.stdout)
            receipt_doc = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(receipt_doc["format"],
                             "release-artifacts-receipt-v1")
            self.assertTrue(receipt_doc["ok"])
            for row in receipt_doc["artifacts"]:
                live = hashlib.sha256(
                    (directory / row["name"]).read_bytes()).hexdigest()
                self.assertEqual(row["sha256"], live)

    def test_dry_run_mock_safe_without_tools(self) -> None:
        """Positive (+): --dry-run never launches a subprocess."""
        with tempfile.TemporaryDirectory(prefix="w258-artifact-pos-") as raw:
            tmp = Path(raw)
            (tmp / "empty-path").mkdir()
            directory = tmp / "release"
            directory.mkdir()
            (directory / "ghc-jvm-0.1.0-linux-x86_64.tar.gz").write_bytes(
                _clean_tar_bytes())
            _write_artifact_manifest(
                directory, ["ghc-jvm-0.1.0-linux-x86_64.tar.gz"])
            proc = _run_artifacts("--dry-run", "--artifact-dir", str(directory),
                                  path_override=str(tmp / "empty-path"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("would verify", proc.stdout)


class BundleNegative(unittest.TestCase):
    def test_py_member_refused_at_collect_and_check(self) -> None:
        """Negative (-): a .py member is refused by both scripts."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-neg-") as raw:
            tmp = Path(raw)
            dist = tmp / "dist"
            dist.mkdir()
            top_parent = dist / "stage-linux-x86_64"
            top = _BUILDER.stage_tree(top_parent, VERSION, "linux-x86_64")
            (top / "libexec" / "ghc-jvm" / "helper.py").write_text(
                "# clean helper, name alone is the violation\n",
                encoding="utf-8")
            _BUILDER.write_manifest_sha256(top)
            archive = dist / ("ghc-jvm-%s-linux-x86_64.tar.gz" % VERSION)
            _BUILDER.write_archive(top, archive, _BUILDER.DEFAULT_MTIME)
            proc = _run_bundle("--collect", "--dist-dir", str(dist),
                               "--bundle-dir", str(tmp / "bundle"),
                               "--version", VERSION,
                               "--targets", "linux-x86_64")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(".py", proc.stderr)
            # The artifact verifier refuses the same archive independently.
            adir = tmp / "art"
            adir.mkdir()
            (adir / archive.name).write_bytes(archive.read_bytes())
            _write_artifact_manifest(adir, [archive.name])
            check = _run_artifacts("--check", "--artifact-dir", str(adir))
            self.assertNotEqual(check.returncode, 0)
            self.assertIn(".py", check.stderr)

    def test_python_shebang_member_refused_at_collect(self) -> None:
        """Negative (-): a python launcher member fails INV-COMP-006."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-neg-") as raw:
            tmp = Path(raw)
            dist = tmp / "dist"
            dist.mkdir()
            top_parent = dist / "stage-linux-x86_64"
            top = _BUILDER.stage_tree(top_parent, VERSION, "linux-x86_64")
            (top / "bin" / "helper").write_text(
                "#!/usr/bin/env python3\nprint(1)\n", encoding="utf-8")
            _BUILDER.write_manifest_sha256(top)
            archive = dist / ("ghc-jvm-%s-linux-x86_64.tar.gz" % VERSION)
            _BUILDER.write_archive(top, archive, _BUILDER.DEFAULT_MTIME)
            proc = _run_bundle("--collect", "--dist-dir", str(dist),
                               "--bundle-dir", str(tmp / "bundle"),
                               "--version", VERSION,
                               "--targets", "linux-x86_64")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("python reference", proc.stderr)

    def test_renamed_non_archive_refused(self) -> None:
        """Negative (-): a non-archive wearing .tar.gz fails the magic leg."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-neg-") as raw:
            tmp = Path(raw)
            adir = tmp / "art"
            adir.mkdir()
            (adir / "fake.tar.gz").write_bytes(b"plain text, not an archive\n")
            _write_artifact_manifest(adir, ["fake.tar.gz"])
            proc = _run_artifacts("--check", "--artifact-dir", str(adir))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad archive magic", proc.stderr)

    def test_require_signed_with_failing_tools_fails(self) -> None:
        """Negative (-): --require-signed fails unverifiable native bytes."""
        if shutil.which("false") is None:
            self.skipTest("no /bin/false stand-in for verifier tools")
        with tempfile.TemporaryDirectory(prefix="w258-bundle-neg-") as raw:
            tmp = Path(raw)
            adir = tmp / "art"
            adir.mkdir()
            (adir / "native.tar.gz").write_bytes(_clean_tar_bytes())
            (adir / "sig-check.pkg").write_bytes(b"flat-package-payload-bytes")
            _write_artifact_manifest(adir, ["native.tar.gz", "sig-check.pkg"])
            proc = _run_artifacts(
                "--check", "--artifact-dir", str(adir), "--require-signed",
                "--codesign", shutil.which("false"),
                "--llvm-readobj", shutil.which("false"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertTrue("codesign" in proc.stderr
                            or "rejected" in proc.stderr)

    def test_receipt_records_failure_live(self) -> None:
        """Negative (-): even a failed --check emits an ok:false receipt."""
        with tempfile.TemporaryDirectory(prefix="w258-bundle-neg-") as raw:
            tmp = Path(raw)
            adir = tmp / "art"
            adir.mkdir()
            (adir / "fake.tar.gz").write_bytes(b"plain text, not an archive\n")
            _write_artifact_manifest(adir, ["fake.tar.gz"])
            receipt = tmp / "fail-receipt.json"
            proc = _run_artifacts("--check", "--artifact-dir", str(adir),
                                  "--receipt", str(receipt))
            self.assertNotEqual(proc.returncode, 0)
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertFalse(doc["ok"])
            self.assertTrue(doc["errors"])


if __name__ == "__main__":
    unittest.main()
