# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B15 (unified:w179-native-cli-b15).

Phase B15 admits the remaining harmless ``job-1460`` testsuite spellings: exact
``-f`` toggles, numeric ``-f<name>=N`` toggles and further real GHC warnings
(see ``Note [Unified native-CLI harmless -f toggles]``).

Regression: Pixel job-1460 -- ``-funbox-strict-fields``, ``-freduction-depth=30``,
``-Wdeprecations`` ... refused with "unknown or incomplete flag". Positive (+):
each admitted spelling plans through to install discovery. Negative (-): the
sentinels ``-fhpc``, ``-keep-tmp-files``, ``-i-x``, ``-Wx-custom``,
``-XNoSuchExt``, ``-package stm``/``containers``, typos and malformed numeric
payloads stay refused with exit 2 before install discovery.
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
NOTE = "Note [Unified native-CLI harmless -f toggles]"
EXACT = (
    "-funbox-strict-fields", "-fno-unbox-strict-fields", "-finfo-table-map",
    "-fno-info-table-map", "-fpackage-trust", "-fregs-graph", "-floopification",
    "-ffull-laziness", "-fno-ignore-asserts", "-fno-break-points",
    "-fwrite-if-simplified-core", "-forig-thunk-info", "-fno-omit-yields",
    "-fno-safe-haskell", "-fdicts-strict", "-fcatch-nonexhaustive-cases",
    "-ffloat-in", "-fliberate-case", "-fstatic-argument-transformation",
    "-fkeep-auto-rules", "-fforce-recomp", "-fpedantic-bottoms",
    "-fno-local-float-out-top-level", "-fsolve-constant-dicts",
)
NUMERIC = (
    "-freduction-depth=0", "-freduction-depth=30",
    "-frefinement-level-hole-fits=2", "-fmax-pmcheck-models=0",
    "-fppr-cols=1000", "-fppr-cols=123456789",
)
WARNINGS = (
    "-Wextended-warnings", "-Wno-extended-warnings", "-Wdeprecations",
    "-Wno-deprecations", "-Wtyped-holes", "-Wunsafe", "-Winferred-safe-imports",
    "-Winaccessible-code", "-Wdeferred-out-of-scope-variables",
    "-Wdeferred-type-errors", "-Wuseless-specialisations",
    "-Wwarnings-deprecations", "-Wunsupported-calling-conventions",
    "-Wx-partial", "-Werror=deprecations", "-Wno-error=x-partial",
)
REFUSED = (
    "-fhpc", "-keep-tmp-files", "-i-x", "-Wx-custom", "-XNoSuchExt",
    "-fflul-laziness", "-Wfoo", "-Wfoobar", "-Wx-dangerous",
    "-freduction-depth=", "-freduction-depth=-1", "-freduction-depth=x",
    "-freduction-depth=1234567890", "-fppr-cols= 1", "-fppr-cols=1.5",
    "-fmax-pmcheck-models=0x1", "-frefinement-level-hole-fits",
    "-fno-reduction-depth=3",
)


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW179NativeCliB15TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-native-cli-"))
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        (cls.tmp / "T1.hs").write_text("main :: IO ()\nmain = pure ()\n")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp), env=self.env)

    def assert_admitted(self, *flags: str) -> None:
        proc = self.run_cli("-c", *flags, "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn("unknown or incomplete flag", proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)

    def assert_refused(self, *flags: str) -> None:
        proc = self.run_cli("-c", *flags, "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    # -- regression ------------------------------------------------------
    def test_regression_job_1460_flags_no_longer_unknown(self) -> None:
        for flag in ("-funbox-strict-fields", "-freduction-depth=30", "-Wdeprecations"):
            with self.subTest(flag=flag):
                self.assert_admitted(flag)

    def test_regression_source_names_note(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())

    # -- positive --------------------------------------------------------
    def test_positive_exact_toggles(self) -> None:
        for flag in EXACT:
            with self.subTest(flag=flag):
                self.assert_admitted(flag)

    def test_positive_numeric_toggles(self) -> None:
        for flag in NUMERIC:
            with self.subTest(flag=flag):
                self.assert_admitted(flag)

    def test_positive_warnings(self) -> None:
        for flag in WARNINGS:
            with self.subTest(flag=flag):
                self.assert_admitted(flag)

    def test_positive_combined(self) -> None:
        self.assert_admitted("-funbox-strict-fields", "-freduction-depth=10",
                             "-Wno-deprecations", "-XTemplateHaskell", "-package", "ghc")

    # -- negative --------------------------------------------------------
    def test_negative_sentinels_and_malformed_refused(self) -> None:
        for flag in REFUSED:
            with self.subTest(flag=flag):
                self.assert_refused(flag)

    def test_negative_unsupported_packages_refused(self) -> None:
        for unit in ("stm", "containers"):
            with self.subTest(unit=unit):
                proc = self.run_cli("-c", "-package", unit, "-funbox-strict-fields", "T1.hs")
                self.assertEqual(proc.returncode, 2)
                self.assertIn("unsupported -package", proc.stderr)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_sentinel_beside_admitted_flag_still_refused(self) -> None:
        self.assert_refused("-funbox-strict-fields", "-fhpc")
        self.assert_refused("-freduction-depth=30", "-Wx-custom")


if __name__ == "__main__":
    unittest.main()
