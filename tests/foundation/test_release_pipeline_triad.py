# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the release-distribution end-to-end pipeline.

Covers ``scripts/verify_release_pipeline.py``: the coordinator driving
real multi-target relocatable archive builds, the GHCup channel
generation + ``--verify``, the Linux ``.deb``/APT + ``.rpm``/repomd
builds + ``--verify``, and the deterministic
``release-manifest-<version>.json`` (``INV-COMP-006``).

Regression: running the full pipeline twice into separate staging dirs
yields byte-identical ``SHA256SUMS``, GHCup YAML, Linux repo indexes,
relocation reports, and release manifests, and every manifest digest
recomputes from the shipped bytes.

Positive (+): the full four-target matrix (``darwin-arm64``,
``linux-x86_64``, ``linux-arm64``, ``windows-x86_64``) builds cleanly,
``--verify-only`` exits zero, the manifest binds every artifact's size,
target, triple, and SHA-256, and no shipped archive contains
``/nix/store``, ``/Users/``, or Python sources.

Negative (-): a tampered archive byte, version drift between the
channel YAML and ``SHA256SUMS`` (forged ``dlHash``), and a missing
target archive each fail closed with a nonzero ``--verify-only`` exit.
"""

from __future__ import annotations

import hashlib
import json
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PIPELINE = ROOT / "scripts" / "verify_release_pipeline.py"

VERSION = "0.1.0"
TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")

_SHARED_TMP = None
_RUN_A = None
_RUN_B = None


def _run_pipeline(out_dir: Path) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(PIPELINE),
         "--version", VERSION, "--out-dir", str(out_dir)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600,
    )


def _run_verify(out_dir: Path) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(PIPELINE),
         "--version", VERSION, "--out-dir", str(out_dir), "--verify-only"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600,
    )


def setUpModule() -> None:
    global _SHARED_TMP, _RUN_A, _RUN_B
    _SHARED_TMP = Path(tempfile.mkdtemp(prefix="release-pipeline-shared-"))
    _RUN_A = _SHARED_TMP / "run-a"
    _RUN_B = _SHARED_TMP / "run-b"
    for out_dir in (_RUN_A, _RUN_B):
        proc = _run_pipeline(out_dir)
        assert proc.returncode == 0, \
            "pipeline failed for %s: %s" % (out_dir, proc.stderr[-2000:])


def tearDownModule() -> None:
    shutil.rmtree(_SHARED_TMP, ignore_errors=True)


def _fresh_copy() -> tuple:
    tmp = Path(tempfile.mkdtemp(prefix="release-pipeline-triad-"))
    work = tmp / "out"
    shutil.copytree(_RUN_A, work)
    return tmp, work


def _key_files(out_dir: Path) -> dict:
    files = {
        "SHA256SUMS": out_dir / "SHA256SUMS",
        "channel": out_dir / ("ghcup-jvm-ghc-%s.yaml" % VERSION),
        "manifest": out_dir / ("release-manifest-%s.json" % VERSION),
        "report": out_dir / ("relocation-report-%s.json" % VERSION),
    }
    for name in ("Packages", "Release"):
        for deb_arch in ("amd64", "arm64"):
            if name == "Packages":
                rel = "apt/dists/stable/main/binary-%s/Packages" % deb_arch
            else:
                rel = "apt/dists/stable/Release"
            files["linux-%s" % rel.replace("/", "_")] = out_dir / "linux" / rel
    for arch in ("x86_64", "aarch64"):
        for leaf in ("primary.xml", "repomd.xml"):
            rel = "rpm/repo/%s/repodata/%s" % (arch, leaf)
            files["linux-%s" % rel.replace("/", "_")] = out_dir / "linux" / rel
    return files


class PipelineRegression(unittest.TestCase):
    def test_two_runs_are_byte_identical(self) -> None:
        """Regression: two pipeline runs emit byte-identical outputs."""
        assert _RUN_A is not None and _RUN_B is not None
        for key, first in _key_files(_RUN_A).items():
            second = _key_files(_RUN_B)[key]
            self.assertTrue(first.is_file(), "missing in run A: " + key)
            self.assertTrue(second.is_file(), "missing in run B: " + key)
            self.assertEqual(first.read_bytes(), second.read_bytes(),
                             "non-reproducible pipeline output: " + key)
        for target in TARGETS:
            name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)
            self.assertEqual((_RUN_A / name).read_bytes(),
                             (_RUN_B / name).read_bytes(),
                             "non-reproducible archive bytes: " + name)

    def test_manifest_digests_recompute_from_shipped_bytes(self) -> None:
        """Regression: manifest size/digest rows match the staged files."""
        assert _RUN_A is not None
        manifest = json.loads(
            (_RUN_A / ("release-manifest-%s.json" % VERSION)).read_text(
                encoding="utf-8"))
        self.assertEqual(manifest["version"], VERSION)
        self.assertGreater(len(manifest["artifacts"]), 0)
        for row in manifest["artifacts"]:
            target = _RUN_A / row["relpath"]
            self.assertTrue(target.is_file(),
                            "manifest artifact missing: " + row["relpath"])
            self.assertEqual(target.stat().st_size, row["size"],
                             "manifest size drift: " + row["relpath"])
            digest = hashlib.sha256(target.read_bytes()).hexdigest()
            self.assertEqual(digest, row["sha256"],
                             "manifest digest drift: " + row["relpath"])


class PipelinePositive(unittest.TestCase):
    def test_full_matrix_verify_only_passes(self) -> None:
        """Positive (+): the full matrix passes strict ``--verify-only``."""
        assert _RUN_A is not None
        proc = _run_verify(_RUN_A)
        self.assertEqual(proc.returncode, 0,
                         "verify-only failed: " + proc.stderr[-2000:])

    def test_manifest_binds_valid_matrix_corpus(self) -> None:
        """Positive (+): manifest covers every target with valid rows."""
        assert _RUN_A is not None
        manifest = json.loads(
            (_RUN_A / ("release-manifest-%s.json" % VERSION)).read_text(
                encoding="utf-8"))
        by_path = {row["relpath"]: row for row in manifest["artifacts"]}
        for target in TARGETS:
            name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)
            self.assertIn(name, by_path, "manifest lacks archive " + name)
            row = by_path[name]
            self.assertEqual(row["target"], target)
            self.assertEqual(row["triple"], target)
            self.assertGreater(row["size"], 0)
            self.assertRegex(row["sha256"], r"^[0-9a-f]{64}$")
        channel = "ghcup-jvm-ghc-%s.yaml" % VERSION
        self.assertIn(channel, by_path, "manifest lacks channel YAML")
        self.assertTrue(any(path.startswith("linux/")
                            for path in by_path),
                        "manifest lacks linux repo corpus")

    def test_shipped_archives_have_no_host_path_or_python_leak(self) -> None:
        """Positive (+): archives are free of host paths and Python."""
        assert _RUN_A is not None
        for target in TARGETS:
            archive = _RUN_A / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
            with tarfile.open(archive, "r:gz") as tar:
                for member in tar.getmembers():
                    self.assertFalse(member.name.endswith(".py"),
                                     "shipped Python source: " + member.name)
                    if not member.isfile():
                        continue
                    handle = tar.extractfile(member)
                    assert handle is not None
                    try:
                        text = handle.read().decode("utf-8")
                    except UnicodeDecodeError:
                        continue
                    self.assertNotIn("/nix/store", text,
                                     "host path leak in " + member.name)
                    self.assertNotIn("/Users/", text,
                                     "host path leak in " + member.name)


class PipelineNegative(unittest.TestCase):
    def test_tampered_archive_byte_fails_closed(self) -> None:
        """Negative (-): flipping one archive byte refuses verification."""
        tmp, work = _fresh_copy()
        try:
            archive = work / ("ghc-jvm-%s-linux-x86_64.tar.gz" % VERSION)
            blob = bytearray(archive.read_bytes())
            blob[len(blob) // 2] ^= 0x01
            archive.write_bytes(bytes(blob))
            proc = _run_verify(work)
            self.assertNotEqual(proc.returncode, 0,
                                "tampered archive passed verification")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_channel_digest_drift_fails_closed(self) -> None:
        """Negative (-): channel ``dlHash`` drift vs ``SHA256SUMS``."""
        tmp, work = _fresh_copy()
        try:
            channel = work / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            text = channel.read_text(encoding="utf-8")
            start = text.index("dlHash: ")
            quote = start + len("dlHash: ") + 1
            digit = text[quote]
            forged = "0" if digit != "0" else "1"
            channel.write_text(text[:quote] + forged + text[quote + 1:],
                               encoding="utf-8")
            proc = _run_verify(work)
            self.assertNotEqual(proc.returncode, 0,
                                "drifted dlHash passed verification")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_missing_target_fails_closed(self) -> None:
        """Negative (-): deleting one target archive refuses verification."""
        tmp, work = _fresh_copy()
        try:
            missing = work / ("ghc-jvm-%s-windows-x86_64.tar.gz" % VERSION)
            missing.unlink()
            proc = _run_verify(work)
            self.assertNotEqual(proc.returncode, 0,
                                "missing target passed verification")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
