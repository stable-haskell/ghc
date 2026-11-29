#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for live local release-bundle packaging.

Covers ``scripts/package_release_bundle.py``: ``--collect`` staging of
real release archives plus a locally built executable into a flat bundle
bound by ``bundle-manifest.json`` (relpath/kind/target/triple/size/
SHA-256) and ``SHA256SUMS``, and ``--verify`` auditing the bundle
without modifying it (manifest digest recompute, SHA256SUMS
cross-check, per-archive builder ``--verify``, ``codesign --verify``
on staged Mach-O binaries, ``--version`` smoke on staged native
executables).

Regression: a single tampered byte in a staged binary fails ``--verify``
closed (the digest check is not vacuous); a forged manifest digest and
an extra unstaged file are refused the same way.

Positive (+): ``--collect`` is deterministic (two collects from the
same inputs are byte-identical) and classifies kinds; a green
``--verify`` exits 0 while reporting every leg, verifying the ad-hoc
signed fixture binary through ``codesign`` on macOS (skip-with-message
where no ``codesign`` tool exists) and running its ``--version`` smoke.

Negative (-): a missing file, a forged digest, an extra file, a
smoke-failing binary, and (macOS only) a signature-stripped binary
whose digests were re-bound each fail closed with a nonzero exit;
version drift between ``--verify --version`` and the manifest fails
the same way.
"""

from __future__ import annotations

import hashlib
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "package_release_bundle.py"
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"

VERSION = "0.1.0"
HOST_TARGET = "darwin-arm64" if sys.platform == "darwin" else "linux-x86_64"

SMOKE_C = """\
#include <stdio.h>
#include <string.h>
int main(int argc, char **argv) {
    if (argc == 2 && strcmp(argv[1], "--version") == 0) {
        printf("bundle-smoke-fixture 0.1.0\\n");
        return 0;
    }
    printf("usage: prog --version\\n");
    return 2;
}
"""

SMOKE_FAIL_C = """\
#include <stdio.h>
#include <string.h>
int main(int argc, char **argv) {
    if (argc == 2 && strcmp(argv[1], "--version") == 0) {
        printf("bundle-smoke-fixture BROKEN\\n");
        return 3;
    }
    return 3;
}
"""

_SHARED_TMP = None
_DIST_DIR = None
_SMOKE_BIN = None
_GOOD_BUNDLE = None
_HAS_CODESIGN = shutil.which("codesign") is not None


def _cc() -> str:
    found = shutil.which("cc") or shutil.which("gcc")
    if found is None:
        raise unittest.SkipTest("no C compiler on PATH")
    return found


def _compile(source: str, output: Path, sign: bool) -> None:
    proc = subprocess.run([_cc(), "-O2", "-o", str(output),
                           "-x", "c", "-"],
                          input=source.encode(), capture_output=True,
                          timeout=300)
    if proc.returncode != 0:
        raise AssertionError("fixture compile failed: %s"
                             % proc.stderr.decode()[-2000:])
    if sign and sys.platform == "darwin" and _HAS_CODESIGN:
        proc = subprocess.run(
            ["codesign", "-s", "-", "--timestamp=none", "-f", str(output)],
            capture_output=True, text=True, timeout=120)
        if proc.returncode != 0:
            raise AssertionError("ad-hoc sign failed: %s" % proc.stderr)


def _run_bundle(args: list, cwd: Path | None = None):
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=str(cwd or ROOT), capture_output=True, text=True, timeout=600)


def setUpModule() -> None:
    global _SHARED_TMP, _DIST_DIR, _SMOKE_BIN, _GOOD_BUNDLE
    _SHARED_TMP = Path(tempfile.mkdtemp(prefix="release-bundle-shared-"))
    _DIST_DIR = _SHARED_TMP / "dist"
    _DIST_DIR.mkdir()
    archive = _DIST_DIR / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, HOST_TARGET))
    proc = subprocess.run(
        [sys.executable, str(BUILDER), "--version", VERSION,
         "--target", HOST_TARGET, "--archive", str(archive)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert proc.returncode == 0, \
        "archive build failed: %s" % proc.stderr[-2000:]
    _SMOKE_BIN = _SHARED_TMP / "smoke-prog"
    _compile(SMOKE_C, _SMOKE_BIN, sign=True)
    _GOOD_BUNDLE = _SHARED_TMP / "good"
    proc = _run_bundle(["--collect", "--dist-dir", str(_DIST_DIR),
                        "--bundle-dir", str(_GOOD_BUNDLE),
                        "--version", VERSION, "--targets", HOST_TARGET,
                        "--extra", "smoke-prog=%s" % _SMOKE_BIN])
    assert proc.returncode == 0, \
        "collect failed: %s" % proc.stderr[-2000:]


def tearDownModule() -> None:
    shutil.rmtree(_SHARED_TMP, ignore_errors=True)


def _fresh_copy() -> tuple:
    tmp = Path(tempfile.mkdtemp(prefix="release-bundle-triad-"))
    work = tmp / "bundle"
    shutil.copytree(_GOOD_BUNDLE, work)
    return tmp, work


def _manifest(bundle: Path) -> dict:
    return json.loads((bundle / "bundle-manifest.json").read_text(
        encoding="utf-8"))


class BundleRegression(unittest.TestCase):
    def test_tampered_byte_rejected(self) -> None:
        """A flipped byte in a staged binary fails verify (not vacuous)."""
        tmp, work = _fresh_copy()
        self.addCleanup(shutil.rmtree, tmp, True)
        prog = work / "smoke-prog"
        data = bytearray(prog.read_bytes())
        data[len(data) // 2] ^= 0x01
        prog.write_bytes(bytes(data))
        proc = _run_bundle(["--verify", "--bundle-dir", str(work),
                            "--version", VERSION])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("mismatch", proc.stderr)

    def test_forged_manifest_digest_rejected(self) -> None:
        """A forged manifest digest fails verify even with bytes intact."""
        tmp, work = _fresh_copy()
        self.addCleanup(shutil.rmtree, tmp, True)
        manifest_path = work / "bundle-manifest.json"
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        for row in manifest["artifacts"]:
            if row["relpath"] == "smoke-prog":
                digest = row["sha256"]
                row["sha256"] = ("0" if digest[0] != "0" else "1") \
                    + digest[1:]
        manifest_path.write_text(json.dumps(manifest, indent=2,
                                            sort_keys=True) + "\n",
                                 encoding="utf-8")
        proc = _run_bundle(["--verify", "--bundle-dir", str(work),
                            "--version", VERSION])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("mismatch", proc.stderr)


class BundlePositive(unittest.TestCase):
    def test_collect_deterministic_and_bound(self) -> None:
        """Two collects bind identical bytes with full artifact rows."""
        tmp = Path(tempfile.mkdtemp(prefix="release-bundle-determinism-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        again = tmp / "again"
        proc = _run_bundle(["--collect", "--dist-dir", str(_DIST_DIR),
                            "--bundle-dir", str(again),
                            "--version", VERSION, "--targets", HOST_TARGET,
                            "--extra", "smoke-prog=%s" % _SMOKE_BIN])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leaf in ("bundle-manifest.json", "SHA256SUMS"):
            self.assertEqual((again / leaf).read_bytes(),
                             (_GOOD_BUNDLE / leaf).read_bytes(),
                             "non-deterministic collect: " + leaf)
        manifest = _manifest(again)
        self.assertEqual(manifest["format"], "release-bundle-manifest-v1")
        self.assertEqual(manifest["version"], VERSION)
        rows = {row["relpath"]: row for row in manifest["artifacts"]}
        archive_name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, HOST_TARGET)
        self.assertEqual(rows[archive_name]["kind"], "archive")
        self.assertEqual(rows[archive_name]["target"], HOST_TARGET)
        self.assertEqual(rows["smoke-prog"]["kind"], "executable")
        for row in manifest["artifacts"]:
            for key in ("relpath", "kind", "target", "triple", "size",
                        "sha256"):
                self.assertIn(key, row)
            self.assertEqual(row["size"],
                             (again / row["relpath"]).stat().st_size)

    def test_verify_green_reports_every_leg(self) -> None:
        """Green verify exits 0 and names each leg incl. codesign/smoke."""
        proc = _run_bundle(["--verify", "--bundle-dir", str(_GOOD_BUNDLE),
                            "--version", VERSION])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leg in ("manifest:", "checksums:", "archives:"):
            self.assertIn(leg, proc.stdout)
        self.assertIn("smoke: smoke-prog --version -> "
                      "'bundle-smoke-fixture 0.1.0'", proc.stdout)
        if sys.platform == "darwin" and _HAS_CODESIGN:
            self.assertIn("codesign: verified 1/1 Mach-O binary(ies): "
                          "smoke-prog", proc.stdout)
        else:
            self.assertIn("codesign: skipped", proc.stdout)


class BundleNegativeFailClosed(unittest.TestCase):
    def test_missing_file_rejected(self) -> None:
        tmp, work = _fresh_copy()
        self.addCleanup(shutil.rmtree, tmp, True)
        (work / "smoke-prog").unlink()
        proc = _run_bundle(["--verify", "--bundle-dir", str(work),
                            "--version", VERSION])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing", proc.stderr)

    def test_extra_file_rejected(self) -> None:
        tmp, work = _fresh_copy()
        self.addCleanup(shutil.rmtree, tmp, True)
        (work / "stray.txt").write_text("stowaway\n", encoding="utf-8")
        proc = _run_bundle(["--verify", "--bundle-dir", str(work),
                            "--version", VERSION])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unstaged", proc.stderr)

    def test_version_drift_rejected(self) -> None:
        proc = _run_bundle(["--verify", "--bundle-dir", str(_GOOD_BUNDLE),
                            "--version", "9.9.9"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("drift", proc.stderr)

    def test_smoke_failure_rejected(self) -> None:
        """A --version-exits-3 binary fails verify with manifest intact."""
        tmp = Path(tempfile.mkdtemp(prefix="release-bundle-smokefail-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        bad = tmp / "smoke-prog"
        _compile(SMOKE_FAIL_C, bad, sign=False)
        bundle = tmp / "bundle"
        proc = _run_bundle(["--collect", "--dist-dir", str(_DIST_DIR),
                            "--bundle-dir", str(bundle),
                            "--version", VERSION, "--targets", HOST_TARGET,
                            "--extra", "smoke-prog=%s" % bad])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = _run_bundle(["--verify", "--bundle-dir", str(bundle),
                            "--version", VERSION])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("smoke", proc.stderr)

    def test_signature_stripped_rejected(self) -> None:
        """Digests re-bound after --remove-signature: codesign still fails.

        macOS only: proves the codesign leg is independently effective
        rather than shadowing the digest legs.
        """
        if sys.platform != "darwin" or not _HAS_CODESIGN:
            self.skipTest("needs macOS codesign")
        tmp, work = _fresh_copy()
        self.addCleanup(shutil.rmtree, tmp, True)
        prog = work / "smoke-prog"
        proc = subprocess.run(
            ["codesign", "--remove-signature", str(prog)],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        digest = hashlib.sha256(prog.read_bytes()).hexdigest()
        size = prog.stat().st_size
        manifest_path = work / "bundle-manifest.json"
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        for row in manifest["artifacts"]:
            if row["relpath"] == "smoke-prog":
                row["sha256"] = digest
                row["size"] = size
        manifest_path.write_text(json.dumps(manifest, indent=2,
                                            sort_keys=True) + "\n",
                                 encoding="utf-8")
        sums_path = work / "SHA256SUMS"
        lines = []
        for line in sums_path.read_text(encoding="utf-8").splitlines():
            name = line.split()[1]
            if name == "smoke-prog":
                lines.append("%s  %s\n" % (digest, name))
            else:
                lines.append(line + "\n")
        sums_path.write_text("".join(sorted(lines)), encoding="utf-8")
        proc = _run_bundle(["--verify", "--bundle-dir", str(work),
                            "--version", VERSION])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("codesign", proc.stderr)


if __name__ == "__main__":
    unittest.main()
