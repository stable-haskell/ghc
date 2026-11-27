# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the GHCup release-distribution channel slice.

Covers ``scripts/generate_ghcup_channel.py``: the deterministic GHCup
YAML v2 channel fragment (``ghcup-jvm-ghc-<version>.yaml``) generated
from the release archive manifests / ``SHA256SUMS`` produced by
``scripts/build_relocatable_archive.py``.

Regression: two consecutive generations from the same staged
``dist/`` are byte-identical, and a channel generated from real
``build_relocatable_archive.py`` outputs round-trips through strict
``--verify`` with every ``dlHash`` matching its staged tarball.

Positive (+): the full multi-arch matrix (``A_ARM64`` Darwin/Linux,
``A_64`` Linux/Windows) carries correct ``dlUri`` / ``dlSubdir`` /
``dlHash`` cells plus ``viTags`` (``latest``, ``JVM-25``),
``viChangeLog``, and ``viPostInstall``; ``SHA256SUMS`` and relocation
manifests agree with the staged bytes.

Negative (-): an HTTP ``dlUri``, a truncated digest, a digest mismatch,
a duplicate (non-monotonic) version, and a missing platform archive
each fail closed deterministically with a nonzero exit and no channel
bytes left behind.
"""

from __future__ import annotations

import hashlib
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"
CHANNEL = ROOT / "scripts" / "generate_ghcup_channel.py"

VERSION = "0.1.0"
BASE_URI = "https://downloads.example.invalid/ghc-jvm/0.1.0"
CHANGELOG = "https://example.invalid/ghc-jvm/notes/0.1.0"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
# Relocatable target triple -> (GHCup arch, GHCup platform).
CELLS = {
    "darwin-arm64": ("A_ARM64", "Darwin"),
    "linux-arm64": ("A_ARM64", "Linux"),
    "linux-x86_64": ("A_64", "Linux"),
    "windows-x86_64": ("A_64", "Windows"),
}

_SHARED_TMP = None
_SHARED_DIST = None
_SHARED_CHANNEL = None


def _load_channel():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "generate_ghcup_channel", CHANNEL)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["generate_ghcup_channel"] = mod
    spec.loader.exec_module(mod)
    return mod


def _run_builder(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(BUILDER), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


def _run_channel(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(CHANNEL), *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _build_dist(dist: Path) -> None:
    dist.mkdir(parents=True, exist_ok=True)
    for target in TARGETS:
        stage = dist / ("stage-" + target)
        archive = dist / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
        proc = _run_builder("--target", target, "--archive", str(archive),
                            "--stage-dir", str(stage))
        assert proc.returncode == 0, \
            "builder failed for %s: %s" % (target, proc.stderr[-2000:])
    # Each builder invocation writes a single-entry SHA256SUMS; a real
    # release staging aggregates one entry per shipped archive.
    lines = []
    for target in TARGETS:
        name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)
        lines.append("%s  %s\n" % (_sha256(dist / name), name))
    (dist / "SHA256SUMS").write_text("".join(sorted(lines)),
                                     encoding="utf-8")


def _generate(dist: Path, out: Path) -> subprocess.CompletedProcess:
    return _run_channel("--dist-dir", str(dist), "--version", VERSION,
                        "--base-uri", BASE_URI, "--changelog", CHANGELOG,
                        "--output", str(out))


def setUpModule() -> None:
    global _SHARED_TMP, _SHARED_DIST, _SHARED_CHANNEL
    _SHARED_TMP = Path(tempfile.mkdtemp(prefix="ghcup-shared-"))
    _SHARED_DIST = _SHARED_TMP / "dist"
    _build_dist(_SHARED_DIST)
    _SHARED_CHANNEL = _SHARED_TMP / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
    proc = _generate(_SHARED_DIST, _SHARED_CHANNEL)
    assert proc.returncode == 0, \
        "shared channel generation failed: " + proc.stderr[-2000:]


def tearDownModule() -> None:
    shutil.rmtree(_SHARED_TMP, ignore_errors=True)


def _fresh_work() -> tuple:
    tmp = Path(tempfile.mkdtemp(prefix="ghcup-triad-"))
    dist = tmp / "dist"
    shutil.copytree(_SHARED_DIST, dist)
    return tmp, dist


class ChannelRegression(unittest.TestCase):
    def test_two_generations_are_byte_identical(self) -> None:
        """Regression: consecutive generations yield identical bytes."""
        tmp, dist = _fresh_work()
        try:
            first = tmp / "a" / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            second = tmp / "b" / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            for out in (first, second):
                proc = _generate(dist, out)
                self.assertEqual(proc.returncode, 0,
                                 "generation failed: " + proc.stderr[-2000:])
            self.assertEqual(first.read_bytes(), second.read_bytes(),
                             "non-reproducible channel bytes")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_round_trip_against_relocatable_archives(self) -> None:
        """Regression: channel from real builder outputs verifies cleanly."""
        tmp, dist = _fresh_work()
        try:
            out = tmp / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            proc = _generate(dist, out)
            self.assertEqual(proc.returncode, 0,
                             "generation failed: " + proc.stderr[-2000:])
            check = _run_channel("--verify", "--channel", str(out),
                                 "--dist-dir", str(dist))
            self.assertEqual(check.returncode, 0,
                             "--verify refused a fresh channel: "
                             + check.stderr[-2000:])
            # Every dlHash matches its staged tarball byte for byte.
            mod = _load_channel()
            doc = mod.parse_subset_yaml(out.read_text(encoding="utf-8"))
            ghc = doc["GHCupDownloads"]["GHC"][VERSION]
            for target, (arch, platform) in CELLS.items():
                leaf = ghc[arch][platform]
                name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)
                self.assertEqual(leaf["dlHash"], _sha256(dist / name),
                                 "dlHash drift for " + name)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class ChannelPositive(unittest.TestCase):
    def test_multi_arch_matrix_cells(self) -> None:
        """Positive (+): all four arch/platform cells are valid and live."""
        mod = _load_channel()
        text = _SHARED_CHANNEL.read_text(encoding="utf-8")
        doc = mod.parse_subset_yaml(text)
        self.assertTrue(text.endswith("\n") and not text.endswith("\n\n"),
                        "channel must end with exactly one newline")
        ghc = doc["GHCupDownloads"]["GHC"][VERSION]
        self.assertEqual(sorted(ghc["viTags"]), ["JVM-25", "latest"],
                         "viTags must hold latest and JVM-25")
        self.assertTrue(ghc["viChangeLog"].startswith("https://"),
                        "viChangeLog must be HTTPS")
        self.assertTrue(ghc["viPostInstall"].strip(),
                        "viPostInstall must be non-empty")
        for target, (arch, platform) in CELLS.items():
            with self.subTest(target=target):
                name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)
                leaf = ghc[arch][platform]
                self.assertEqual(leaf["dlUri"], BASE_URI + "/" + name)
                self.assertEqual(leaf["dlSubdir"],
                                 "ghc-jvm-%s-%s" % (VERSION, target))
                self.assertRegex(leaf["dlHash"], r"^[0-9a-f]{64}$")
                self.assertEqual(leaf["dlHash"], _sha256(_SHARED_DIST / name))

    def test_sums_and_manifests_agree_with_channel(self) -> None:
        """Positive (+): SHA256SUMS/manifest corpus agrees with the channel."""
        import json

        mod = _load_channel()
        sums = mod.read_sums(_SHARED_DIST)
        doc = mod.parse_subset_yaml(
            _SHARED_CHANNEL.read_text(encoding="utf-8"))
        ghc = doc["GHCupDownloads"]["GHC"][VERSION]
        for target, (arch, platform) in CELLS.items():
            with self.subTest(target=target):
                name = "ghc-jvm-%s-%s.tar.gz" % (VERSION, target)
                digest = ghc[arch][platform]["dlHash"]
                self.assertEqual(sums.get(name), digest,
                                 "SHA256SUMS disagrees for " + name)
                manifest = json.loads(
                    (_SHARED_DIST / (name + ".relocation.json")).read_text(
                        encoding="utf-8"))
                self.assertEqual(manifest["sha256"], digest,
                                 "relocation manifest disagrees for " + name)


class ChannelNegative(unittest.TestCase):
    def _tampered_copy(self, dist: Path, old: str, new: str,
                       count: int = 1) -> Path:
        text = _SHARED_CHANNEL.read_text(encoding="utf-8")
        self.assertIn(old, text, "tamper anchor missing: " + old)
        out = dist / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
        out.write_text(text.replace(old, new, count), encoding="utf-8")
        return out

    def _assert_verify_refuses(self, channel: Path, dist: Path,
                               hint: str, *extra: str) -> None:
        proc = _run_channel("--verify", "--channel", str(channel),
                            "--dist-dir", str(dist), *extra)
        self.assertNotEqual(proc.returncode, 0,
                            "verifier accepted " + hint)
        self.assertIn("verify:", proc.stderr,
                      "refusal must name the cause for " + hint)

    def test_http_dluri_fails_closed(self) -> None:
        """Negative (-): an HTTP dlUri is refused with no channel emitted."""
        tmp, dist = _fresh_work()
        try:
            target = "linux-x86_64"
            good_uri = (BASE_URI + "/ghc-jvm-%s-%s.tar.gz"
                        % (VERSION, target))
            channel = self._tampered_copy(
                dist, good_uri,
                "http://insecure.example.invalid/ghc-jvm-%s-%s.tar.gz"
                % (VERSION, target))
            self._assert_verify_refuses(channel, dist, "an HTTP dlUri")
            # Generation itself refuses a non-HTTPS base URI fail-closed.
            out = tmp / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            if out.is_file():
                out.unlink()
            proc = _run_channel("--dist-dir", str(dist), "--version", VERSION,
                                "--base-uri",
                                "http://insecure.example.invalid/r",
                                "--changelog", CHANGELOG,
                                "--output", str(out))
            self.assertNotEqual(proc.returncode, 0,
                                "generator accepted an HTTP base URI")
            self.assertFalse(out.is_file(),
                             "generator left channel bytes for HTTP base")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_truncated_hash_fails_closed(self) -> None:
        """Negative (-): a truncated (63-hex) digest is refused."""
        tmp, dist = _fresh_work()
        try:
            target = "linux-arm64"
            good = _sha256(dist / ("ghc-jvm-%s-%s.tar.gz"
                                   % (VERSION, target)))
            channel = self._tampered_copy(dist, good, good[:63])
            self._assert_verify_refuses(channel, dist, "a truncated digest")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_digest_mismatch_fails_closed(self) -> None:
        """Negative (-): a digest mismatch against staged bytes is refused."""
        tmp, dist = _fresh_work()
        try:
            target = "darwin-arm64"
            path = dist / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
            raw = bytearray(path.read_bytes())
            raw[len(raw) // 2] ^= 0xFF
            path.write_bytes(bytes(raw))
            channel = tmp / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            shutil.copy(_SHARED_CHANNEL, channel)
            self._assert_verify_refuses(channel, dist, "a digest mismatch")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_duplicate_version_fails_closed(self) -> None:
        """Negative (-): a duplicate (non-monotonic) version is refused."""
        tmp, dist = _fresh_work()
        try:
            channel = tmp / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            shutil.copy(_SHARED_CHANNEL, channel)
            prev = tmp / "prev.yaml"
            shutil.copy(_SHARED_CHANNEL, prev)
            self._assert_verify_refuses(channel, dist,
                                        "a duplicate version",
                                        "--previous", str(prev))
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_missing_platform_archive_fails_closed(self) -> None:
        """Negative (-): a missing platform archive refuses end to end."""
        tmp, dist = _fresh_work()
        try:
            missing = dist / ("ghc-jvm-%s-windows-x86_64.tar.gz" % VERSION)
            missing.unlink()
            # Generation fails closed and leaves no channel behind.
            out = tmp / ("ghcup-jvm-ghc-%s.yaml" % VERSION)
            proc = _generate(dist, out)
            self.assertNotEqual(proc.returncode, 0,
                                "generator accepted a missing archive")
            self.assertFalse(out.is_file(),
                             "generator left channel bytes for missing input")
            # Verification against the incomplete dist also refuses.
            channel = tmp / "stale.yaml"
            shutil.copy(_SHARED_CHANNEL, channel)
            self._assert_verify_refuses(channel, dist,
                                        "a missing platform archive")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
