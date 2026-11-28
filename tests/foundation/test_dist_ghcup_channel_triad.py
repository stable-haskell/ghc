# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the verified ghcup channel slice.

Covers ``scripts/build_ghcup_channel.py`` (``dist-ghcup-channel``): the
generator consumes the relocatable archives built by
``scripts/build_relocatable_archive.py`` and emits a ``ghcup`` v0.0.8+
channel YAML (``ghc`` / ``toolRequirements`` / ``viTags`` /
per-platform ``dlUri`` / ``dlSubdir`` / ``dlHash`` / ``viChangeLog`` /
``viSource``) for all four platform triples, and the verifier refuses
fail-closed any missing/mismatched SHA-256, non-HTTPS URL, missing
platform, or duplicate version entry.

Regression: a channel entry with an unverified (missing) ``dlHash`` or
a wrong ``dlSubdir`` is refused, and sequential multi-target archive
builds keep one ``SHA256SUMS`` entry per archive (the builder used to
overwrite the file, leaving only the last triple verifiable).

Positive (+): all four platform triples build real relocatable tarballs
via ``build_relocatable_archive.py``, generate a channel, and verify
clean with every ``dlHash`` matching the recomputed archive digest and
every schema field structurally sound.

Negative (-): a tampered tarball byte, a bad URL scheme, a dropped
platform entry, and malformed YAML each fail ``--verify`` closed with a
nonzero exit and a diagnostic naming the defect.
"""

from __future__ import annotations

import hashlib
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ARCHIVE_SCRIPT = ROOT / "scripts" / "build_relocatable_archive.py"
CHANNEL_SCRIPT = ROOT / "scripts" / "build_ghcup_channel.py"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
VERSION = "0.1.0"
BASE_URL = "https://downloads.example.com/ghc-jvm"

EXPECTED_LEAVES = (
    ("A_ARM64", "Darwin", "darwin-arm64"),
    ("A_64", "Linux", "linux-x86_64"),
    ("A_ARM64", "Linux", "linux-arm64"),
    ("A_64", "Windows", "windows-x86_64"),
)


def _load_channel():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_ghcup_channel", CHANNEL_SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["build_ghcup_channel"] = mod
    spec.loader.exec_module(mod)
    return mod


def _run_archive(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(ARCHIVE_SCRIPT), *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )


def _run_channel(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(CHANNEL_SCRIPT), *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _build_all(dist: Path) -> dict:
    """Build all four archives sequentially into one directory."""
    dist.mkdir(parents=True, exist_ok=True)
    archives = {}
    for target in TARGETS:
        archive = dist / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
        proc = _run_archive("--version", VERSION, "--target", target,
                            "--archive", str(archive))
        assert proc.returncode == 0, "build failed: " + proc.stderr[-2000:]
        assert archive.is_file(), "archive missing: " + str(archive)
        archives[target] = archive
    return archives


def _emit(dist: Path, channel: Path) -> subprocess.CompletedProcess:
    return _run_channel("--version", VERSION, "--dist-dir", str(dist),
                        "--base-url", BASE_URL, "--output", str(channel))


def _verify(dist: Path, channel: Path) -> subprocess.CompletedProcess:
    return _run_channel("--verify", "--input", str(channel),
                        "--dist-dir", str(dist))


class GhcupChannelRegression(unittest.TestCase):
    def test_unverified_hash_or_wrong_subdir_is_refused(self) -> None:
        """Regression: missing dlHash / wrong dlSubdir never verify."""
        with tempfile.TemporaryDirectory(prefix="ghcup-regress-") as tmp:
            work = Path(tmp)
            dist = work / "dist"
            _build_all(dist)
            channel = work / "ghcup.yaml"
            proc = _emit(dist, channel)
            self.assertEqual(proc.returncode, 0,
                             "emit failed: " + proc.stderr[-2000:])
            text = channel.read_text(encoding="utf-8")

            no_hash = work / "no-hash.yaml"
            digest = _sha256(dist / ("ghc-jvm-%s-linux-x86_64.tar.gz" % VERSION))
            mutated = text.replace("          dlHash: %s\n" % digest, "", 1)
            self.assertNotEqual(mutated, text, "dlHash line not found")
            no_hash.write_text(mutated, encoding="utf-8")
            refused = _verify(dist, no_hash)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted a missing dlHash")
            self.assertIn("dlHash", refused.stderr,
                          "refusal names no hash defect: " + refused.stderr[-1000:])

            bad_subdir = work / "bad-subdir.yaml"
            mutated = text.replace(
                "          dlSubdir: ghc-jvm-%s-linux-x86_64\n" % VERSION,
                "          dlSubdir: ghc-jvm-%s-linux-x86_64-evil\n" % VERSION, 1)
            self.assertNotEqual(mutated, text, "dlSubdir line not found")
            bad_subdir.write_text(mutated, encoding="utf-8")
            refused = _verify(dist, bad_subdir)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted a wrong dlSubdir")
            self.assertIn("dlSubdir", refused.stderr,
                          "refusal names no subdir defect: "
                          + refused.stderr[-1000:])

    def test_duplicate_version_entry_is_refused(self) -> None:
        """Regression: a duplicated version block never verifies."""
        with tempfile.TemporaryDirectory(prefix="ghcup-dup-") as tmp:
            work = Path(tmp)
            dist = work / "dist"
            _build_all(dist)
            channel = work / "ghcup.yaml"
            proc = _emit(dist, channel)
            self.assertEqual(proc.returncode, 0,
                             "emit failed: " + proc.stderr[-2000:])
            text = channel.read_text(encoding="utf-8")
            block = text.split("  %s:\n" % VERSION, 1)[1]
            dup = work / "dup.yaml"
            dup.write_text(text + "  %s:\n" % VERSION + block,
                           encoding="utf-8")
            refused = _verify(dist, dup)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted a duplicate version")
            self.assertIn("duplicate", refused.stderr.lower(),
                          "refusal names no duplicate: "
                          + refused.stderr[-1000:])

    def test_sequential_builds_keep_shared_sums(self) -> None:
        """Regression: SHA256SUMS keeps one entry per archive built in dir."""
        with tempfile.TemporaryDirectory(prefix="ghcup-sums-") as tmp:
            dist = Path(tmp) / "dist"
            archives = _build_all(dist)
            sums = dist / "SHA256SUMS"
            self.assertTrue(sums.is_file(), "SHA256SUMS missing")
            names = sorted(
                line.split()[-1]
                for line in sums.read_text(encoding="utf-8").splitlines()
                if line.strip()
            )
            self.assertEqual(names, sorted(a.name for a in archives.values()),
                             "SHA256SUMS does not cover every archive")
            for target, archive in archives.items():
                with self.subTest(target=target):
                    proc = _run_archive("--verify", "--archive", str(archive),
                                        "--target", target)
                    self.assertEqual(
                        proc.returncode, 0,
                        "--verify failed for %s: %s" % (target, proc.stderr[-2000:]))


class GhcupChannelPositive(unittest.TestCase):
    def test_real_archives_generate_verified_channel(self) -> None:
        """Positive (+): real tarballs yield a fully verified channel."""
        with tempfile.TemporaryDirectory(prefix="ghcup-pos-") as tmp:
            work = Path(tmp)
            dist = work / "dist"
            archives = _build_all(dist)
            channel = work / "ghcup.yaml"
            proc = _emit(dist, channel)
            self.assertEqual(proc.returncode, 0,
                             "emit failed: " + proc.stderr[-2000:])
            proc = _verify(dist, channel)
            self.assertEqual(proc.returncode, 0,
                             "verify failed: " + proc.stderr[-2000:])

            mod = _load_channel()
            text = channel.read_text(encoding="utf-8")
            doc, parse_errors = mod.parse_channel_yaml(text)
            self.assertEqual(parse_errors, [],
                             "emitted YAML does not parse: %r" % parse_errors)
            self.assertEqual(mod.verify_channel_doc(doc, dist), [],
                             "emitted channel does not verify in-process")
            entry = doc["ghc"][VERSION]
            self.assertTrue(entry["viTags"], "viTags empty")
            for field in ("viChangeLog", "viSource"):
                self.assertTrue(entry[field].startswith("https://"),
                                field + " is not https: %r" % entry[field])
            self.assertEqual(set(entry["toolRequirements"]), {"Darwin", "Linux", "Windows"})
            for arch, plat, target in EXPECTED_LEAVES:
                with self.subTest(platform="%s/%s" % (arch, plat)):
                    leaf = entry["viArch"][arch][plat]
                    archive = archives[target]
                    self.assertEqual(leaf["dlSubdir"], archive.name[:-len(".tar.gz")],
                                     "dlSubdir is not the top dir")
                    self.assertEqual(leaf["dlHash"], _sha256(archive),
                                     "dlHash is not the archive digest")
                    self.assertTrue(leaf["dlUri"].startswith("https://"),
                                    "dlUri is not https")
                    self.assertTrue(leaf["dlUri"].endswith("/" + archive.name),
                                    "dlUri does not name the archive")


class GhcupChannelNegative(unittest.TestCase):
    def _good_channel(self, work: Path) -> tuple:
        dist = work / "dist"
        _build_all(dist)
        channel = work / "ghcup.yaml"
        proc = _emit(dist, channel)
        self.assertEqual(proc.returncode, 0,
                         "emit failed: " + proc.stderr[-2000:])
        return dist, channel

    def test_tampered_tarball_byte_is_refused(self) -> None:
        """Negative (-): one flipped archive byte fails verification."""
        with tempfile.TemporaryDirectory(prefix="ghcup-neg-tamper-") as tmp:
            work = Path(tmp)
            dist, channel = self._good_channel(work)
            victim = dist / ("ghc-jvm-%s-linux-arm64.tar.gz" % VERSION)
            data = bytearray(victim.read_bytes())
            data[len(data) // 2] ^= 0x01
            victim.write_bytes(bytes(data))
            refused = _verify(dist, channel)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted a tampered tarball")
            self.assertIn("dlHash", refused.stderr,
                          "refusal names no digest defect: "
                          + refused.stderr[-1000:])

    def test_bad_url_scheme_is_refused(self) -> None:
        """Negative (-): a non-HTTPS dlUri fails verification."""
        with tempfile.TemporaryDirectory(prefix="ghcup-neg-url-") as tmp:
            work = Path(tmp)
            dist, channel = self._good_channel(work)
            text = channel.read_text(encoding="utf-8")
            mutated = text.replace("https://downloads.example.com/",
                                   "http://downloads.example.com/", 1)
            self.assertNotEqual(mutated, text, "dlUri not found")
            bad = work / "bad-url.yaml"
            bad.write_text(mutated, encoding="utf-8")
            refused = _verify(dist, bad)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted an http:// dlUri")
            self.assertIn("scheme", refused.stderr,
                          "refusal names no scheme defect: "
                          + refused.stderr[-1000:])

    def test_missing_arch_entry_is_refused(self) -> None:
        """Negative (-): a dropped platform leaf fails verification."""
        with tempfile.TemporaryDirectory(prefix="ghcup-neg-arch-") as tmp:
            work = Path(tmp)
            dist, channel = self._good_channel(work)
            lines = channel.read_text(encoding="utf-8").splitlines(keepends=True)
            start = next(i for i, line in enumerate(lines)
                         if line == "        Windows:\n")
            del lines[start:start + 4]
            missing = work / "missing-arch.yaml"
            missing.write_text("".join(lines), encoding="utf-8")
            refused = _verify(dist, missing)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted a missing platform")
            self.assertIn("Windows", refused.stderr,
                          "refusal names no platform defect: "
                          + refused.stderr[-1000:])

    def test_malformed_yaml_is_refused(self) -> None:
        """Negative (-): truncated garbage YAML fails verification."""
        with tempfile.TemporaryDirectory(prefix="ghcup-neg-yaml-") as tmp:
            work = Path(tmp)
            dist, channel = self._good_channel(work)
            broken = work / "broken.yaml"
            broken.write_text("ghc:\n  %s:\n    viTags: [Latest\n\tbad-tab: {oops"
                              % VERSION,
                              encoding="utf-8")
            refused = _verify(dist, broken)
            self.assertNotEqual(refused.returncode, 0,
                                "verifier accepted malformed YAML")


if __name__ == "__main__":
    unittest.main()
