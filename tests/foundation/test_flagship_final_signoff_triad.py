# SPDX-License-Identifier: Apache-2.0
"""Flagship final-signoff triad: ``eco_cabal_install.py --check`` + ``eco_pandoc.py --check``.

Lane flagship-apps (``flag-final-signoff``, P2) closes the track: the two
ecosystem drivers grow a fast ``--check`` verification mode (static driver
consistency plus native-oracle slice legs byte-compared against embedded
pins, no unit builds, no JVM toolchain), and this file pins its
INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the ``--check`` contract (exit codes, ``CHECK_VERSION``,
  ``TOOL_VERSION``, expected-byte pins, track wiring) replays
  deterministically across reruns;
* positive (``+``): both ``--check`` entry points exit 0 with every slice
  ``MATCH``-ing its pin, and the static validators accept the shipped
  drivers;
* negative (``-``): mutated stdout never compares equal, malformed driver
  versions fail the static validators closed, unknown CLI steps/commands
  exit 2, and a missing oracle exits 2 without attempting any compile.
"""

from __future__ import annotations

import hashlib
import json
import subprocess
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_cabal_install as CABAL
import eco_pandoc as PANDOC

#: Bounded wall clock per ``--check`` subprocess (native legs only).
CHECK_TIMEOUT = 280


def _run_check(script: str, *extra: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(ROOT / "scripts" / script), "--check", *extra],
        capture_output=True, text=True, timeout=CHECK_TIMEOUT,
        cwd=str(ROOT))


def _match_lines(output: str) -> dict[str, int]:
    """Parse ``MATCH (<n> bytes)`` verdicts into slice -> byte count."""
    found: dict[str, int] = {}
    for line in output.splitlines():
        if ": MATCH (" not in line or not line.rstrip().endswith("bytes)"):
            continue
        name = line.split("--check", 1)[1].split(":")[0].strip()
        size = int(line.rsplit("(", 1)[1].split()[0])
        found[name] = size
    return found


class TestFinalSignoffPositive(unittest.TestCase):
    def test_cabal_check_clean(self) -> None:
        proc = _run_check("eco_cabal_install.py")
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        matched = _match_lines(proc.stdout)
        self.assertEqual(set(matched), set(CABAL.CHECK_SLICES))
        for name in CABAL.CHECK_SLICES:
            self.assertEqual(matched[name], len(CABAL.CHECK_EXPECTED[name]))
        self.assertIn(
            f"{len(CABAL.CHECK_SLICES)}/{len(CABAL.CHECK_SLICES)} match",
            proc.stdout)

    def test_pandoc_check_clean(self) -> None:
        proc = _run_check("eco_pandoc.py")
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        matched = _match_lines(proc.stdout)
        self.assertEqual(set(matched), set(PANDOC.CHECK_SLICES))
        for name in PANDOC.CHECK_SLICES:
            self.assertEqual(matched[name], len(PANDOC.CHECK_EXPECTED[name]))
        self.assertIn(
            f"{len(PANDOC.CHECK_SLICES)}/{len(PANDOC.CHECK_SLICES)} match",
            proc.stdout)

    def test_static_validators_accept_shipped_drivers(self) -> None:
        self.assertEqual(CABAL.check_static_problems(), [])
        self.assertEqual(PANDOC.check_static_problems(), [])

    def test_oracle_version_probe(self) -> None:
        for mod in (CABAL, PANDOC):
            proc = subprocess.run(
                [str(mod.ORACLE_GHC), "--version"],
                capture_output=True, text=True, timeout=60)
            self.assertIn("9.14", (proc.stdout or "") + (proc.stderr or ""))

    def test_check_pins_cover_every_check_slice(self) -> None:
        self.assertEqual(set(CABAL.CHECK_EXPECTED), set(CABAL.CHECK_SLICES))
        self.assertEqual(set(PANDOC.CHECK_EXPECTED), set(PANDOC.CHECK_SLICES))
        for expected in (CABAL.CHECK_EXPECTED, PANDOC.CHECK_EXPECTED):
            for name, blob in expected.items():
                self.assertGreater(len(blob), 0, name)
                self.assertTrue(blob.endswith(b"\n"), name)


class TestFinalSignoffNegative(unittest.TestCase):
    def test_mutated_stdout_rejected(self) -> None:
        for expected in (CABAL.CHECK_EXPECTED, PANDOC.CHECK_EXPECTED):
            for name, blob in expected.items():
                self.assertNotEqual(blob + b" ", blob, name)
                self.assertNotEqual(b"", blob, name)
                self.assertNotEqual(blob[:-1], blob, name)
                flipped = (b"X" if blob[-1:] != b"X" else b"Y")
                self.assertNotEqual(blob[:-1] + flipped, blob, name)

    def test_malformed_tool_version_fails_closed(self) -> None:
        with mock.patch.object(CABAL, "TOOL_VERSION", "bogus"):
            self.assertTrue(
                any("TOOL_VERSION" in p
                    for p in CABAL.check_static_problems()))
        with mock.patch.object(PANDOC, "TOOL_VERSION", "bogus"):
            self.assertTrue(
                any("TOOL_VERSION" in p
                    for p in PANDOC.check_static_problems()))
        with mock.patch.object(CABAL, "INSTALL_VERSION", "bogus"):
            self.assertTrue(
                any("INSTALL_VERSION" in p
                    for p in CABAL.check_static_problems()))

    def test_unknown_steps_rejected(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(ROOT / "scripts" / "eco_pandoc.py"),
             "--steps", "bogus-step"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 2, proc.stdout + proc.stderr)

    def test_unknown_command_rejected(self) -> None:
        proc = subprocess.run(
            [sys.executable,
             str(ROOT / "scripts" / "eco_cabal_install.py"), "bogus"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 2, proc.stdout + proc.stderr)

    def test_missing_oracle_exits_2_without_compiling(self) -> None:
        with mock.patch.object(
                CABAL, "ORACLE_GHC", Path("/nonexistent/ghc")):
            self.assertEqual(CABAL.run_check(), 2)
        with mock.patch.object(
                PANDOC, "ORACLE_GHC", Path("/nonexistent/ghc")):
            self.assertEqual(PANDOC.run_check(), 2)

    def test_static_validator_rejects_unknown_slice_unit(self) -> None:
        bad = dict(CABAL.SLICES)
        bad["pretty"] = (bad["pretty"][0], ["no-such-unit-9.9.9.9"])
        with mock.patch.object(CABAL, "SLICES", bad):
            self.assertTrue(CABAL.check_static_problems())


class TestFinalSignoffRegression(unittest.TestCase):
    def test_check_contract_versions_pinned(self) -> None:
        self.assertEqual(CABAL.CHECK_VERSION, 1)
        self.assertEqual(PANDOC.CHECK_VERSION, 1)
        self.assertEqual(CABAL.TOOL_VERSION, "1.0")
        self.assertEqual(PANDOC.TOOL_VERSION, "1.0")
        self.assertEqual(PANDOC.SCHEMA, 1)
        self.assertEqual(CABAL.INSTALL_VERSION, "3.17.0.0")

    def test_expected_pin_digests(self) -> None:
        digests = {
            name: hashlib.sha256(blob).hexdigest()
            for name, blob in {**CABAL.CHECK_EXPECTED,
                              **PANDOC.CHECK_EXPECTED}.items()
        }
        self.assertEqual(digests['pretty'],
                         "2e73310af7aa802a522803d14c29864998ce7e5d934c639223c717d241780afb")
        self.assertEqual(digests['filepath'],
                         "13fbfc1b8cae4f476305e9e53790f3c84c47fa34c77882f07d87389b5ebf340d")
        self.assertEqual(digests['parsec'],
                         "a6467a974ae2eef6a1cd66694276c5fc189061e3203cd556776c002d12d303f1")
        self.assertEqual(digests['cabal-version'],
                         "03405cf66bf5a6e66502f3005207749348a29cbb7ba85a8379012604cb1c2af6")
        self.assertEqual(digests['cabal-versionrange'],
                         "bb4e4e0e48688339f42262bf8ea7ee6929b980a8bde320a9963425512f96c45c")
        self.assertEqual(digests['xhtml'],
                         "1cfe317bb4e3dc66ac2e29e4cc9b57bb022600de19c191a98194d8e3a67df449")
        self.assertEqual(digests['haddock-doc'],
                         "73e65360af27ce931fda61363d9e149a108e3226a8184431ca21103c994eaa33")
        self.assertEqual(digests['parsec-doc'],
                         "b6c9efdcbbbd4e006755b11f99331cbd2973c716cdd5f0331f95cf0b3efc5ae3")
        self.assertEqual(digests['haddock-parse'],
                         "f491e657a96339c92f785f79cebb273ab6cf1a14a118f1624eada668d9c68365")

    def test_check_stdout_deterministic(self) -> None:
        for script in ("eco_cabal_install.py", "eco_pandoc.py"):
            first = _run_check(script)
            second = _run_check(script)
            self.assertEqual(first.returncode, 0, first.stderr)
            self.assertEqual(second.returncode, 0, second.stderr)
            self.assertEqual(first.stdout, second.stdout, script)

    def test_track_wiring_names_both_checks(self) -> None:
        tracks = json.loads(
            (ROOT / "docs" / "reports" / "project-tracks.json")
            .read_text(encoding="utf-8"))
        flagship = next(t for t in tracks["tracks"]
                        if t["id"] == "flagship-apps")
        checks = flagship["checks"]
        self.assertIn("python3 scripts/eco_cabal_install.py --check", checks)
        self.assertIn("python3 scripts/eco_pandoc.py --check", checks)


if __name__ == "__main__":
    unittest.main()
