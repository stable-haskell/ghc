# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w261 Goal-0037 single-binary ``unified-ghc`` release support.

Covers ``scripts/package_release_bundle.py`` ``--unified-ghc-bin``
(collect + verify) and ``scripts/verify_release_artifacts.py``
``--unified-ghc-bin`` (``--check`` / ``--dry-run``):

- bundling the single native ``unified-ghc`` binary into the manifest +
  ``SHA256SUMS`` and verifying it back out (missing/mismatch fails closed);
- zero-Python markers (``INV-COMP-006``: ``python`` contents and the
  ``ghc-jvm-placeholder`` marker refused at collect and at verify);
- Mach-O/ELF header verification via ``codesign`` / ``llvm-readobj``
  (``INV-QUAL-002``), with the native-magic leg pure-Python fail-closed;
- clean failure (nonzero, diagnostic, no traceback) for malformed or
  missing unified binaries in both scripts.

Regression: a pre-unified bundle (manifest declares no ``unified-ghc``)
fails ``--verify --unified-ghc-bin`` instead of silently passing; a
tampered staged unified binary and a missing ``--unified-ghc-bin``
artifact each fail closed (the legs are not vacuous).

Positive (+): collect+verify round-trips a real compiled unified binary
with a live receipt; the artifact verifier passes ``--check`` and stays
mock-safe under ``--dry-run`` with a real unified binary present.

Negative (-): missing/non-native/python/placeholder unified inputs,
duplicate staging, a missing staged binary, a mismatched source binary,
an unlisted unified artifact, and a truncated ELF rejected by
``llvm-readobj`` each fail closed with a nonzero exit.
"""

from __future__ import annotations

import hashlib
import importlib.util
import io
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
TARGET = "linux-x86_64"
FAKE_JAR = b"PK\x03\x04fake-real-jar-bytes-for-w261"
FAKE_ELF = (
    b"\x7fELF\x02\x01\x01\x00" + b"\x00" * 8 +
    b"\x02\x00\x3e\x00\x01\x00\x00\x00" + b"\x00" * 28 +
    b"\x40\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00"
)

UNIFIED_C = """\
#include <stdio.h>
#include <string.h>
int main(int argc, char **argv) {
    if (argc == 2 && strcmp(argv[1], "--version") == 0) {
        printf("unified-ghc-fixture 0.1.0\\n");
        return 0;
    }
    printf("usage: unified-ghc --version\\n");
    return 2;
}
"""

UNIFIED_OTHER_C = UNIFIED_C.replace("unified-ghc-fixture", "unified-other-9.9.9")

_SHARED_TMP = None
_DIST_DIR = None
_UNIFIED_BIN = None
_HAS_CODESIGN = shutil.which("codesign") is not None


def _load_builder():
    spec = importlib.util.spec_from_file_location(
        "w261_build_relocatable_archive", str(BUILDER_PATH))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


_BUILDER = _load_builder()


def _cc() -> str:
    found = shutil.which("cc") or shutil.which("gcc")
    if found is None:
        raise unittest.SkipTest("no C compiler on PATH")
    return found


def _compile(source: str, output: Path) -> None:
    proc = subprocess.run([_cc(), "-O2", "-o", str(output), "-x", "c", "-"],
                          input=source.encode(), capture_output=True,
                          timeout=300)
    if proc.returncode != 0:
        raise AssertionError("fixture compile failed: %s"
                             % proc.stderr.decode()[-2000:])
    if sys.platform == "darwin" and _HAS_CODESIGN:
        proc = subprocess.run(
            ["codesign", "-s", "-", "--timestamp=none", "-f", str(output)],
            capture_output=True, text=True, timeout=120)
        if proc.returncode != 0:
            raise AssertionError("ad-hoc sign failed: %s" % proc.stderr)


def _real_archive(dist_dir: Path) -> Path:
    """Build one real builder archive with placeholder JARs swapped out."""
    stage_parent = dist_dir / ("stage-%s" % TARGET)
    top = _BUILDER.stage_tree(stage_parent, VERSION, TARGET)
    swaps = {}
    for name in _BUILDER.JAR_NAMES:
        swaps["libexec/ghc-jvm/jvm/%s" % name] = FAKE_JAR + name.encode()
    for rel in _BUILDER.LIB_JARS:
        swaps[rel] = FAKE_JAR + Path(rel).name.encode()
    for rel, blob in swaps.items():
        (top / rel).write_bytes(blob)
    _BUILDER.write_manifest_sha256(top)
    archive = dist_dir / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, TARGET))
    _BUILDER.write_archive(top, archive, _BUILDER.DEFAULT_MTIME)
    return archive


def setUpModule() -> None:
    global _SHARED_TMP, _DIST_DIR, _UNIFIED_BIN
    _SHARED_TMP = Path(tempfile.mkdtemp(prefix="w261-unified-shared-"))
    _DIST_DIR = _SHARED_TMP / "dist"
    _DIST_DIR.mkdir()
    _real_archive(_DIST_DIR)
    _UNIFIED_BIN = _SHARED_TMP / "unified-ghc"
    _compile(UNIFIED_C, _UNIFIED_BIN)


def tearDownModule() -> None:
    shutil.rmtree(_SHARED_TMP, ignore_errors=True)


def _run_bundle(*args: str, path_override: str | None = None):
    env = dict(os.environ)
    if path_override is not None:
        env["PATH"] = path_override
    return subprocess.run(
        [sys.executable, str(BUNDLE_SCRIPT), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600, env=env)


def _run_artifacts(*args: str, path_override: str | None = None):
    env = dict(os.environ)
    if path_override is not None:
        env["PATH"] = path_override
    return subprocess.run(
        [sys.executable, str(ARTIFACT_SCRIPT), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300, env=env)


def _collect(bundle: Path, *extra_args: str):
    return _run_bundle("--collect", "--dist-dir", str(_DIST_DIR),
                       "--bundle-dir", str(bundle), "--version", VERSION,
                       "--targets", TARGET, *extra_args)


def _write_manifest(directory: Path, names: list) -> Path:
    lines = []
    for name in sorted(names):
        digest = hashlib.sha256((directory / name).read_bytes()).hexdigest()
        lines.append("%s  %s\n" % (digest, name))
    manifest = directory / "SHA256SUMS"
    manifest.write_text("".join(lines), encoding="utf-8")
    return manifest


def _clean_tar_bytes(top: str = "ghc-jvm-0.1.0-linux-x86_64") -> bytes:
    files = {
        "%s/bin/jvm-unknown-java25-ghc" % top:
            b"#!/bin/sh\nset -eu\nexec java -cp lib/rts.jar Main \"$@\"\n",
        "%s/MANIFEST.sha256" % top: b"deadbeef  bin/jvm-unknown-java25-ghc\n",
        "%s/lib/ghc-jvm-rts.jar" % top: b"PK\x03\x04fake-rts-jar-bytes",
    }
    bio = io.BytesIO()
    with tarfile.open(fileobj=bio, mode="w:gz") as tar:
        for name, data in files.items():
            info = tarfile.TarInfo(name)
            info.size = len(data)
            info.mtime = 0
            tar.addfile(info, io.BytesIO(data))
    return bio.getvalue()


def _artifact_dir(tmp: Path, unified_bytes: bytes | None) -> Path:
    directory = tmp / "release"
    directory.mkdir()
    (directory / "ghc-jvm-0.1.0-linux-x86_64.tar.gz").write_bytes(
        _clean_tar_bytes())
    names = ["ghc-jvm-0.1.0-linux-x86_64.tar.gz"]
    if unified_bytes is not None:
        (directory / "unified-ghc").write_bytes(unified_bytes)
        names.append("unified-ghc")
    _write_manifest(directory, names)
    return directory


class UnifiedRegression(unittest.TestCase):
    def test_pre_unified_bundle_fails_when_bin_required(self) -> None:
        """Regression: old bundle + --unified-ghc-bin fails closed."""
        with tempfile.TemporaryDirectory(prefix="w261-reg-") as raw:
            tmp = Path(raw)
            bundle = tmp / "bundle"
            proc = _collect(bundle)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            verify = _run_bundle(
                "--verify", "--bundle-dir", str(bundle), "--version", VERSION,
                "--unified-ghc-bin", str(_UNIFIED_BIN))
            self.assertNotEqual(verify.returncode, 0)
            self.assertIn("declares no unified-ghc", verify.stderr)
            self.assertNotIn("Traceback", verify.stderr)

    def test_tampered_staged_unified_fails_verify(self) -> None:
        """Regression: one flipped staged unified byte fails --verify."""
        with tempfile.TemporaryDirectory(prefix="w261-reg-") as raw:
            tmp = Path(raw)
            bundle = tmp / "bundle"
            proc = _collect(bundle, "--unified-ghc-bin", str(_UNIFIED_BIN))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            staged = bundle / "unified-ghc"
            data = bytearray(staged.read_bytes())
            data[len(data) // 2] ^= 0x01
            staged.write_bytes(bytes(data))
            verify = _run_bundle("--verify", "--bundle-dir", str(bundle),
                                 "--version", VERSION)
            self.assertNotEqual(verify.returncode, 0)
            self.assertIn("mismatch", verify.stderr)

    def test_missing_unified_artifact_fails_cleanly(self) -> None:
        """Regression: missing --unified-ghc-bin fails clean, no traceback."""
        with tempfile.TemporaryDirectory(prefix="w261-reg-") as raw:
            tmp = Path(raw)
            directory = _artifact_dir(tmp, _UNIFIED_BIN.read_bytes())
            missing = tmp / "no-such-dir" / "unified-ghc"
            proc = _run_artifacts(
                "--check", "--artifact-dir", str(directory),
                "--unified-ghc-bin", str(missing))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unified-ghc", proc.stderr)
            self.assertIn("missing", proc.stderr)
            self.assertNotIn("Traceback", proc.stderr)


class UnifiedPositive(unittest.TestCase):
    def test_bundle_collect_verify_round_trip_with_receipt(self) -> None:
        """Positive (+): unified binary binds into manifest/SUMS/receipt."""
        with tempfile.TemporaryDirectory(prefix="w261-pos-") as raw:
            tmp = Path(raw)
            bundle = tmp / "bundle"
            proc = _collect(bundle, "--unified-ghc-bin", str(_UNIFIED_BIN))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            manifest = json.loads(
                (bundle / "bundle-manifest.json").read_text(encoding="utf-8"))
            self.assertIsNotNone(manifest.get("unified_ghc"))
            rows = {r["relpath"]: r for r in manifest["artifacts"]}
            self.assertEqual(rows["unified-ghc"]["kind"], "unified-ghc")
            live = hashlib.sha256(_UNIFIED_BIN.read_bytes()).hexdigest()
            self.assertEqual(rows["unified-ghc"]["sha256"], live)
            self.assertEqual(manifest["unified_ghc"]["sha256"], live)
            self.assertIn("unified-ghc", (bundle / "SHA256SUMS").read_text(
                encoding="utf-8"))
            receipt = tmp / "receipt.json"
            verify = _run_bundle(
                "--verify", "--bundle-dir", str(bundle), "--version", VERSION,
                "--unified-ghc-bin", str(_UNIFIED_BIN),
                "--receipt", str(receipt))
            self.assertEqual(verify.returncode, 0, verify.stderr)
            self.assertIn("unified-ghc:", verify.stdout)
            self.assertIn("smoke: unified-ghc --version", verify.stdout)
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertTrue(doc["ok"])
            self.assertTrue(any(r["relpath"] == "unified-ghc"
                                for r in doc["artifacts"]))

    def test_artifacts_check_with_unified_and_receipt(self) -> None:
        """Positive (+): --check verifies a real unified binary artifact."""
        with tempfile.TemporaryDirectory(prefix="w261-pos-") as raw:
            tmp = Path(raw)
            directory = _artifact_dir(tmp, _UNIFIED_BIN.read_bytes())
            receipt = tmp / "receipt.json"
            proc = _run_artifacts(
                "--check", "--artifact-dir", str(directory),
                "--unified-ghc-bin", str(directory / "unified-ghc"),
                "--receipt", str(receipt))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("PASS", proc.stdout)
            self.assertIn("unified-ghc", proc.stdout)
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertTrue(doc["ok"])
            self.assertTrue(any(a["name"] == "unified-ghc"
                                for a in doc["artifacts"]))

    def test_artifacts_dry_run_mock_safe_with_unified(self) -> None:
        """Positive (+): --dry-run accepts unified without tool subprocesses."""
        with tempfile.TemporaryDirectory(prefix="w261-pos-") as raw:
            tmp = Path(raw)
            (tmp / "empty-path").mkdir()
            directory = _artifact_dir(tmp, _UNIFIED_BIN.read_bytes())
            proc = _run_artifacts(
                "--dry-run", "--artifact-dir", str(directory),
                "--unified-ghc-bin", str(directory / "unified-ghc"),
                path_override=str(tmp / "empty-path"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("PASS", proc.stdout)
            self.assertIn("unified-ghc", proc.stdout)


class UnifiedNegative(unittest.TestCase):
    def test_collect_missing_unified_bin_clean(self) -> None:
        """Negative (-): missing --unified-ghc-bin fails clean at collect."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            proc = _collect(tmp / "bundle", "--unified-ghc-bin",
                            str(tmp / "absent" / "unified-ghc"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unified-ghc", proc.stderr)
            self.assertIn("missing", proc.stderr)
            self.assertNotIn("Traceback", proc.stderr)

    def test_collect_non_native_unified_bin_clean(self) -> None:
        """Negative (-): a text file is not a native unified binary."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            fake = tmp / "unified-ghc"
            fake.write_text("just text, not native magic\n", encoding="utf-8")
            proc = _collect(tmp / "bundle", "--unified-ghc-bin", str(fake))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("not a native", proc.stderr)
            self.assertNotIn("Traceback", proc.stderr)

    def test_collect_python_and_placeholder_unified_refused(self) -> None:
        """Negative (-): INV-COMP-006 markers refuse the unified binary."""
        payloads = {
            "python": FAKE_ELF + b"\npython3 evil-launcher\n",
            "placeholder": FAKE_ELF + b"\nghc-jvm-placeholder\n",
        }
        for label, blob in payloads.items():
            with self.subTest(marker=label):
                with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
                    tmp = Path(raw)
                    fake = tmp / "unified-ghc"
                    fake.write_bytes(blob)
                    proc = _collect(tmp / "bundle", "--unified-ghc-bin",
                                    str(fake))
                    self.assertNotEqual(proc.returncode, 0)
                    self.assertIn(label, proc.stderr)
                    self.assertNotIn("Traceback", proc.stderr)

    def test_collect_extra_unified_name_duplicate(self) -> None:
        """Negative (-): --extra unified-ghc collides with the staged bin."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            proc = _collect(
                tmp / "bundle", "--unified-ghc-bin", str(_UNIFIED_BIN),
                "--extra", "unified-ghc=%s" % _UNIFIED_BIN)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("duplicate", proc.stderr)

    def test_verify_missing_staged_unified_fails(self) -> None:
        """Negative (-): deleting staged unified-ghc fails --verify."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            bundle = tmp / "bundle"
            self.assertEqual(
                _collect(bundle, "--unified-ghc-bin",
                         str(_UNIFIED_BIN)).returncode, 0)
            (bundle / "unified-ghc").unlink()
            verify = _run_bundle("--verify", "--bundle-dir", str(bundle),
                                 "--version", VERSION)
            self.assertNotEqual(verify.returncode, 0)
            self.assertIn("unified-ghc", verify.stderr)
            self.assertIn("missing", verify.stderr)

    def test_verify_source_unified_mismatch_fails(self) -> None:
        """Negative (-): --verify against a different source bin fails."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            bundle = tmp / "bundle"
            self.assertEqual(
                _collect(bundle, "--unified-ghc-bin",
                         str(_UNIFIED_BIN)).returncode, 0)
            other = tmp / "unified-other"
            _compile(UNIFIED_OTHER_C, other)
            verify = _run_bundle(
                "--verify", "--bundle-dir", str(bundle), "--version", VERSION,
                "--unified-ghc-bin", str(other))
            self.assertNotEqual(verify.returncode, 0)
            self.assertIn("unified-ghc", verify.stderr)
            self.assertIn("mismatch", verify.stderr)

    def test_artifacts_non_native_unified_fails(self) -> None:
        """Negative (-): text bytes named unified-ghc fail the magic leg."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            directory = _artifact_dir(tmp, b"plain text, not native\n")
            proc = _run_artifacts(
                "--check", "--artifact-dir", str(directory),
                "--unified-ghc-bin", str(directory / "unified-ghc"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("not a native", proc.stderr)
            self.assertNotIn("Traceback", proc.stderr)

    def test_artifacts_truncated_elf_unified_fails_readobj(self) -> None:
        """Negative (-): truncated ELF rejected via llvm-readobj leg."""
        if shutil.which("false") is None:
            self.skipTest("no /bin/false stand-in for llvm-readobj")
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            directory = tmp / "release"
            directory.mkdir()
            (directory / "unified-ghc").write_bytes(FAKE_ELF)
            _write_manifest(directory, ["unified-ghc"])
            proc = _run_artifacts(
                "--check", "--artifact", str(directory / "unified-ghc"),
                "--manifest", str(directory / "SHA256SUMS"),
                "--unified-ghc-bin", str(directory / "unified-ghc"),
                "--llvm-readobj", shutil.which("false"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("llvm-readobj", proc.stderr)

    def test_artifacts_unified_not_in_manifest_fails(self) -> None:
        """Negative (-): unlisted unified artifact is refused unsigned."""
        with tempfile.TemporaryDirectory(prefix="w261-neg-") as raw:
            tmp = Path(raw)
            directory = _artifact_dir(tmp, None)
            (directory / "unified-ghc").write_bytes(
                _UNIFIED_BIN.read_bytes())
            proc = _run_artifacts(
                "--check", "--artifact-dir", str(directory),
                "--unified-ghc-bin", str(directory / "unified-ghc"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unlisted artifact refused", proc.stderr)
            self.assertIn("unified-ghc", proc.stderr)


if __name__ == "__main__":
    unittest.main()
