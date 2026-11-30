# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the release smoke-install verification harness.

Covers ``scripts/verify_release_smoke_install.py``: the end-to-end
user-side install check for real ``ghc-jvm-<version>-<target>.tar.gz``
archives (builder ``--verify``, extraction into a space-containing
prefix, archive/MANIFEST checksum binding, real launcher execution via
java-free probes plus a fake-``java`` relocation proof, an independent
``INV-COMP-006`` zero-Python scan, and a codesign leg), bound by a
deterministic ``smoke-install-receipt-<version>.json`` receipt.

Regression: two consecutive harness runs over identical dist bytes emit
byte-identical receipts, and every receipt row's size/digest recomputes
from the shipped archive bytes.

Positive (+): the full four-target matrix passes every leg with a
``pass`` receipt that ``--verify-only`` re-accepts; an unbound dist dir
(without ``SHA256SUMS``) still passes while honestly recording the
unbound digest; the codesign leg is always explicit (clean or skip
reason, never silent); the receipt contains no work-dir/tmp paths.

Negative (-): a tampered archive byte, a forged receipt digest, a
missing target archive, and a Python-injected wrapper each fail closed
with a nonzero exit and zero newly published receipt bytes.
"""

from __future__ import annotations

import gzip
import hashlib
import io
import json
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "verify_release_smoke_install.py"
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"

VERSION = "0.1.0"
TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
PROBE_TARGET = "linux-x86_64"

EXPECTED_LEGS = (
    "archive-present",
    "archive-checksum",
    "builder-verify",
    "extract",
    "manifest-checksum",
    "zero-python-scan",
    "exec-pkgtool-version",
    "exec-pkgtool-list",
    "exec-printdirs",
    "exec-relocation",
    "codesign",
)

_SHARED_TMP: Path | None = None
_SHARED_DIST: Path | None = None


def _load_module(path: Path, name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def _build_dist(dist: Path) -> None:
    dist.mkdir(parents=True, exist_ok=True)
    for target in TARGETS:
        archive = dist / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
        proc = subprocess.run(
            [sys.executable, str(BUILDER), "--target", target,
             "--version", VERSION, "--archive", str(archive)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        assert proc.returncode == 0, \
            "builder failed for %s: %s" % (target, proc.stderr[-2000:])
    sums = dist / "SHA256SUMS"
    assert sums.is_file(), "builder did not aggregate SHA256SUMS"


def _run(dist: Path, work: Path, *extra: str) -> subprocess.CompletedProcess:
    work.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [sys.executable, str(SCRIPT), "--dist-dir", str(dist),
         "--version", VERSION, "--work-dir", str(work), *extra],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)


def _run_matrix(dist: Path, work: Path) -> subprocess.CompletedProcess:
    return _run(dist, work)


def _receipt_of(work: Path) -> Path:
    return work / ("smoke-install-receipt-%s.json" % VERSION)


def setUpModule() -> None:
    global _SHARED_TMP, _SHARED_DIST
    _SHARED_TMP = Path(tempfile.mkdtemp(prefix="smoke-install-shared-"))
    _SHARED_DIST = _SHARED_TMP / "dist"
    _build_dist(_SHARED_DIST)


def tearDownModule() -> None:
    if _SHARED_TMP is not None:
        shutil.rmtree(_SHARED_TMP, ignore_errors=True)


def _fresh_copy() -> tuple[Path, Path, Path]:
    assert _SHARED_DIST is not None
    tmp = Path(tempfile.mkdtemp(prefix="smoke-install-triad-"))
    work = tmp / "work"
    dist = tmp / "dist"
    shutil.copytree(_SHARED_DIST, dist)
    return tmp, dist, work


class SmokeInstallRegression(unittest.TestCase):
    def test_two_runs_are_byte_identical(self) -> None:
        """Regression: two runs emit byte-identical receipts."""
        assert _SHARED_DIST is not None
        tmp_a = Path(tempfile.mkdtemp(prefix="smoke-install-reg-a-"))
        tmp_b = Path(tempfile.mkdtemp(prefix="smoke-install-reg-b-"))
        try:
            proc_a = _run(_SHARED_DIST, tmp_a / "work")
            self.assertEqual(proc_a.returncode, 0,
                             "run A failed: " + proc_a.stderr[-2000:])
            proc_b = _run(_SHARED_DIST, tmp_b / "work")
            self.assertEqual(proc_b.returncode, 0,
                             "run B failed: " + proc_b.stderr[-2000:])
            receipt_a = _receipt_of(tmp_a / "work").read_bytes()
            receipt_b = _receipt_of(tmp_b / "work").read_bytes()
            self.assertEqual(receipt_a, receipt_b,
                             "non-reproducible smoke-install receipt")
        finally:
            shutil.rmtree(tmp_a, ignore_errors=True)
            shutil.rmtree(tmp_b, ignore_errors=True)

    def test_receipt_rows_recompute_from_shipped_bytes(self) -> None:
        """Regression: receipt sizes/digests match the dist archives."""
        assert _SHARED_DIST is not None
        tmp = Path(tempfile.mkdtemp(prefix="smoke-install-recompute-"))
        try:
            proc = _run(_SHARED_DIST, tmp / "work")
            self.assertEqual(proc.returncode, 0,
                             "run failed: " + proc.stderr[-2000:])
            payload = json.loads(_receipt_of(tmp / "work").read_text(
                encoding="utf-8"))
            self.assertEqual(payload["format"],
                             "release-smoke-install-receipt-v1")
            self.assertEqual(payload["version"], VERSION)
            self.assertEqual(payload["result"], "pass")
            self.assertEqual(sorted(payload["targets"]), sorted(TARGETS))
            for target in TARGETS:
                row = payload["targets"][target]
                archive = _SHARED_DIST / row["archive"]
                self.assertTrue(archive.is_file())
                self.assertEqual(archive.stat().st_size, row["size"])
                digest = hashlib.sha256(archive.read_bytes()).hexdigest()
                self.assertEqual(digest, row["sha256"])
                self.assertTrue(row["ok"])
                self.assertEqual(
                    [entry["leg"] for entry in row["legs"]],
                    list(EXPECTED_LEGS))
                self.assertTrue(all(entry["ok"] for entry in row["legs"]))
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_marker_sets_mirror_builder(self) -> None:
        """Regression: harness scan markers stay in sync with the builder."""
        harness = _load_module(SCRIPT, "smoke_install_harness_markers")
        builder = _load_module(BUILDER, "smoke_install_builder_markers")
        self.assertEqual(tuple(harness.FORBIDDEN_PYTHON_PATHS),
                         tuple(builder.FORBIDDEN_PYTHON_PATHS))
        self.assertEqual(tuple(harness.FORBIDDEN_PREFIXES),
                         tuple(builder.FORBIDDEN_PREFIXES))


class SmokeInstallPositive(unittest.TestCase):
    def test_full_matrix_passes_and_verify_only_accepts(self) -> None:
        """Positive (+): full matrix passes and --verify-only re-accepts."""
        assert _SHARED_DIST is not None
        tmp = Path(tempfile.mkdtemp(prefix="smoke-install-positive-"))
        try:
            work = tmp / "work"
            proc = _run_matrix(_SHARED_DIST, work)
            self.assertEqual(proc.returncode, 0,
                             "run failed: " + proc.stderr[-2000:])
            receipt = _receipt_of(work)
            self.assertTrue(receipt.is_file(), "no receipt emitted")
            payload = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["result"], "pass")
            for target in TARGETS:
                self.assertTrue(payload["targets"][target]["ok"], target)
            verify = subprocess.run(
                [sys.executable, str(SCRIPT), "--verify-only",
                 "--receipt", str(receipt), "--dist-dir", str(_SHARED_DIST),
                 "--version", VERSION, "--work-dir", str(tmp / "recheck")],
                cwd=str(ROOT), capture_output=True, text=True, timeout=600)
            self.assertEqual(verify.returncode, 0,
                             "verify-only failed: " + verify.stderr[-2000:])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_receipt_binds_no_host_paths(self) -> None:
        """Positive (+): the receipt names bytes, never work-dir paths."""
        assert _SHARED_DIST is not None
        tmp = Path(tempfile.mkdtemp(prefix="smoke-install-leak check-"))
        try:
            work = tmp / "work dir with space"
            proc = _run_matrix(_SHARED_DIST, work)
            self.assertEqual(proc.returncode, 0,
                             "run failed: " + proc.stderr[-2000:])
            text = _receipt_of(work).read_text(encoding="utf-8")
            self.assertNotIn(str(work), text,
                             "receipt leaks the work-dir prefix")
            self.assertNotIn("/tmp/", text,
                             "receipt leaks a tmp path")
            payload = json.loads(text)
            codesign = [entry for entry in
                        payload["targets"][PROBE_TARGET]["legs"]
                        if entry["leg"] == "codesign"]
            self.assertEqual(len(codesign), 1)
            self.assertTrue(codesign[0]["ok"])
            self.assertTrue(codesign[0]["detail"],
                            "codesign leg must report, not stay silent")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_unbound_dist_still_passes_honestly(self) -> None:
        """Positive (+): missing SHA256SUMS passes with an unbound record."""
        tmp, dist, work = _fresh_copy()
        try:
            (dist / "SHA256SUMS").unlink()
            proc = _run(dist, work, "--targets", PROBE_TARGET)
            self.assertEqual(proc.returncode, 0,
                             "unbound run failed: " + proc.stderr[-2000:])
            payload = json.loads(_receipt_of(work).read_text(
                encoding="utf-8"))
            legs = {entry["leg"]: entry
                    for entry in payload["targets"][PROBE_TARGET]["legs"]}
            self.assertTrue(legs["archive-checksum"]["ok"])
            self.assertIn("unbound",
                          legs["archive-checksum"]["detail"])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


def _poisoned_dist(clean_dist: Path, dest: Path) -> Path:
    """Copy one archive with a Python-injected wrapper, rebind checksums."""
    name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, PROBE_TARGET)
    raw = (clean_dist / name).read_bytes()
    members = []
    with tarfile.open(fileobj=io.BytesIO(raw), mode="r:gz") as tar:
        for member in tar.getmembers():
            handle = tar.extractfile(member)
            members.append(
                (member, handle.read() if handle is not None else None))
    top_prefix = "ghc-jvm-%s-%s/" % (VERSION, PROBE_TARGET)
    patched: list[tuple] = []
    manifest_lines: list[str] = []
    for member, data in members:
        if member.isfile() and member.name == top_prefix + "bin/ghc-pkg":
            assert data is not None
            data = data + b": python-probe-marker\n"
            member.size = len(data)
        patched.append((member, data))
        if member.isfile() and member.name != top_prefix + "MANIFEST.sha256":
            rel = member.name[len(top_prefix):]
            manifest_lines.append("%s  %s\n"
                                  % (hashlib.sha256(data).hexdigest(), rel))
    manifest_blob = "".join(sorted(manifest_lines)).encode("utf-8")
    out_members = []
    for member, data in patched:
        if member.isfile() and member.name == top_prefix + "MANIFEST.sha256":
            member.size = len(manifest_blob)
            data = manifest_blob
        out_members.append((member, data))
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w", format=tarfile.PAX_FORMAT) as tar:
        for member, data in out_members:
            tar.addfile(member, io.BytesIO(data) if data is not None else None)
    dest.mkdir(parents=True, exist_ok=True)
    poisoned = dest / name
    with open(poisoned, "wb") as handle:
        with gzip.GzipFile(fileobj=handle, mode="wb", mtime=0) as gz:
            gz.write(buf.getvalue())
    (dest / "SHA256SUMS").write_text(
        "%s  %s\n" % (hashlib.sha256(poisoned.read_bytes()).hexdigest(),
                       name),
        encoding="utf-8")
    return dest


class SmokeInstallNegative(unittest.TestCase):
    def test_tampered_archive_byte_fails_closed(self) -> None:
        """Negative (-): one flipped archive byte refuses a receipt."""
        tmp, dist, work = _fresh_copy()
        try:
            archive = dist / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, PROBE_TARGET))
            blob = bytearray(archive.read_bytes())
            blob[len(blob) // 2] ^= 0x01
            archive.write_bytes(bytes(blob))
            proc = _run(dist, work, "--targets", PROBE_TARGET)
            self.assertNotEqual(proc.returncode, 0,
                                "tampered archive passed smoke-install")
            self.assertFalse(_receipt_of(work).exists(),
                             "receipt published for tampered bytes")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_forged_receipt_digest_fails_verify_only(self) -> None:
        """Negative (-): a forged receipt digest fails ``--verify-only``."""
        assert _SHARED_DIST is not None
        tmp = Path(tempfile.mkdtemp(prefix="smoke-install-forged-"))
        try:
            work = tmp / "work"
            proc = _run(_SHARED_DIST, work, "--targets", PROBE_TARGET)
            self.assertEqual(proc.returncode, 0,
                             "baseline run failed: " + proc.stderr[-2000:])
            receipt = _receipt_of(work)
            payload = json.loads(receipt.read_text(encoding="utf-8"))
            row = payload["targets"][PROBE_TARGET]
            digest = row["sha256"]
            row["sha256"] = ("0" if digest[0] != "0" else "1") + digest[1:]
            forged = tmp / "forged.json"
            forged.write_text(json.dumps(payload, sort_keys=True, indent=2)
                              + "\n", encoding="utf-8")
            verify = subprocess.run(
                [sys.executable, str(SCRIPT), "--verify-only",
                 "--receipt", str(forged), "--dist-dir", str(_SHARED_DIST),
                 "--version", VERSION, "--targets", PROBE_TARGET,
                 "--work-dir", str(tmp / "recheck")],
                cwd=str(ROOT), capture_output=True, text=True, timeout=600)
            self.assertNotEqual(verify.returncode, 0,
                                "forged receipt passed verify-only")
            self.assertIn("drift", verify.stderr,
                          "refusal must name the digest drift")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_missing_target_archive_fails_closed(self) -> None:
        """Negative (-): a missing target archive refuses verification."""
        tmp, dist, work = _fresh_copy()
        try:
            missing = dist / ("ghc-jvm-%s-windows-x86_64.tar.gz" % VERSION)
            missing.unlink()
            proc = _run(dist, work, "--targets", "windows-x86_64")
            self.assertNotEqual(proc.returncode, 0,
                                "missing archive passed smoke-install")
            self.assertFalse(_receipt_of(work).exists(),
                             "receipt published for a missing archive")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_python_injected_wrapper_fails_closed(self) -> None:
        """Negative (-): a Python-dependent wrapper fails the scan leg."""
        assert _SHARED_DIST is not None
        tmp = Path(tempfile.mkdtemp(prefix="smoke-install-poison-"))
        try:
            dist = _poisoned_dist(_SHARED_DIST, tmp / "dist")
            work = tmp / "work"
            proc = _run(dist, work, "--targets", PROBE_TARGET)
            self.assertNotEqual(proc.returncode, 0,
                                "Python-injected wrapper passed smoke-install")
            self.assertIn("zero-python-scan", proc.stderr,
                          "refusal must name the zero-python-scan leg")
            self.assertFalse(_receipt_of(work).exists(),
                             "receipt published for a Python leak")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
