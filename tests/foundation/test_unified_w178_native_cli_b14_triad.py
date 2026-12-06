# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B14 (unified:w178-native-cli-b14).

Phase B14 admits the five boot units the testsuite adapter forwards
(``template-haskell``, ``bytestring``, ``ghc-prim``, ``ghc``, ``ghc-bignum``)
as ``-package <u>`` and ``-package=<u>`` (see
``Note [Unified native-CLI boot-package allowlist]``).

Regression: Pixel job-1460 -- ``-package ghc`` etc. refused with
"unsupported -package value". Positive (+): every boot unit in both spellings
plans through to install discovery. Negative (-): ``base``, ``containers``,
``stm``, ``text``, ``invalid``, empty and ``-package=`` payloads, and ``-fhpc``
stay refused with exit 2.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JAR_MAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"
UNDISCOVERABLE = "install undiscoverable"
NOTE = "Note [Unified native-CLI boot-package allowlist]"
BOOT = ("template-haskell", "bytestring", "ghc-prim", "ghc", "ghc-bignum")
REFUSED_UNITS = ("base", "containers", "stm", "text", "invalid", "GHC", "ghc ", "")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW178NativeCliB14TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w178-native-cli-"))
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        (cls.tmp / "T1.hs").write_text("main :: IO ()\nmain = pure ()\n")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp), env=self.env)

    # -- regression ------------------------------------------------------
    def test_regression_job_1460_units_no_longer_refused(self) -> None:
        for unit in ("ghc", "ghc-prim", "bytestring", "ghc-bignum"):
            with self.subTest(unit=unit):
                proc = self.run_cli("-c", "-package", unit, "T1.hs")
                self.assertNotIn("unsupported -package", proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)

    def test_regression_source_names_note(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())

    # -- positive --------------------------------------------------------
    def test_positive_boot_units_both_spellings(self) -> None:
        for unit in BOOT:
            for flags in (["-package", unit], [f"-package={unit}"]):
                with self.subTest(flags=flags):
                    proc = self.run_cli("-c", *flags, "T1.hs")
                    self.assertEqual(proc.returncode, 2, proc.stderr)
                    self.assertIn(UNDISCOVERABLE, proc.stderr)

    def test_positive_units_combine(self) -> None:
        proc = self.run_cli("-c", "-package", "ghc", "-package=ghc-prim",
                            "-package", "template-haskell", "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_other_units_refused(self) -> None:
        for unit in REFUSED_UNITS:
            for flags in (["-package", unit], [f"-package={unit}"]):
                with self.subTest(flags=flags):
                    proc = self.run_cli("-c", *flags, "T1.hs")
                    self.assertEqual(proc.returncode, 2)
                    self.assertIn("unsupported -package", proc.stderr)
                    self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_missing_value_and_hpc_refused(self) -> None:
        proc = self.run_cli("-c", "T1.hs", "-package")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("missing value for -package", proc.stderr)
        proc = self.run_cli("-c", "-package", "ghc", "-fhpc", "T1.hs")
        self.assertEqual(proc.returncode, 2)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)


if __name__ == "__main__":
    unittest.main()
