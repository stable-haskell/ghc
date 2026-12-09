# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w267 Check*/ExportWarnings flag failures.

Regression: ``-trust base`` and ``-Wx-custom`` died in JarMain with
``unknown or incomplete flag`` plus the ~40-line ``usage:`` dump on
stderr, breaking pixel ``should_compile``/``should_fail`` comparisons.
Positive (+): Safe Haskell trust spellings and valid ``x-`` custom
warning categories forward to the real frontend (parse admits, then
install discovery refuses in this env); ``--help`` intact. Negative
(-): genuinely unknown ``-W``/``-f`` flags fail closed exit 2 with a
compact single-line diagnostic (no usage banner); missing/flag-led
``-trust`` values refuse.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"
UNDISCOVERABLE = "install undiscoverable"


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(
        f"built native CLI missing at {candidate}; run `make native-jar-build`")


class W267CheckFlagsBannerTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w267-check-flags-"))
        cls.env = {k: v for k, v in os.environ.items()
                   if k != "GHC_JVM_HOME"}
        (cls.tmp / "Check01.hs").write_text(
            "{-# LANGUAGE Safe #-}\nmodule Check01 where\nx :: Int\nx = 1\n")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp),
                              env=self.env)

    def assert_admitted(self, *flags: str) -> subprocess.CompletedProcess[str]:
        proc = self.run_cli(*flags)
        self.assertNotIn("unknown or incomplete flag", proc.stderr)
        self.assertNotIn("usage:", proc.stderr)
        self.assertTrue(
            proc.returncode == 0 or (proc.returncode == 2 and UNDISCOVERABLE in proc.stderr),
            proc.stderr,
        )
        return proc

    # -- regression ------------------------------------------------------
    def test_regression_trust_and_wx_custom_no_usage_dump(self) -> None:
        for argv in (["-c", "-trust", "base", "Check01.hs"],
                     ["-c", "-Wx-custom", "Check01.hs"]):
            with self.subTest(argv=argv):
                proc = self.run_cli(*argv)
                self.assertNotIn("usage: jvm-unknown-java25-ghc", proc.stderr)
                self.assertLessEqual(len(proc.stderr.splitlines()), 5,
                                     proc.stderr)
                self.assert_admitted(*argv)

    # -- positive (+) ----------------------------------------------------
    def test_positive_trust_spellings_admit(self) -> None:
        for flags in (["-trust", "base"], ["-distrust", "base"],
                      ["-trust=base"], ["-distrust=base"],
                      ["-distrust-all-packages"],
                      ["-fpackage-trust", "-trust", "base"]):
            with self.subTest(flags=flags):
                self.assert_admitted("-c", *flags, "Check01.hs")
        for forwarded_to_ghc in (["-fpackage-trust"],
                                 ["-trust-all-packages"], ["-package-trust"]):
            with self.subTest(flags=forwarded_to_ghc):
                proc = self.run_cli("-c", *forwarded_to_ghc, "Check01.hs")
                self.assertNotIn("unknown or incomplete flag", proc.stderr)
                self.assertNotIn("usage:", proc.stderr)

    def test_positive_custom_warning_categories_admit(self) -> None:
        for flag in ("-Wx-custom", "-Wno-x-custom", "-Wx-partial-2"):
            with self.subTest(flag=flag):
                self.assert_admitted("-c", flag, "Check01.hs")

    def test_positive_help_intact(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("usage:", proc.stdout)
        self.assertEqual(proc.stderr, "")

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_w_and_f_flags_compact_single_line(self) -> None:
        for flag in ("-Wdefinitelyunknown", "-fdefinitely-unknown-toggle"):
            with self.subTest(flag=flag):
                proc = self.run_cli("-c", flag, "Check01.hs")
                self.assertNotEqual(proc.returncode, 0)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertEqual(
                    proc.stderr,
                    f"unknown or incomplete flag: {flag}\n")
                self.assertNotIn("usage:", proc.stderr)

    def test_negative_trust_missing_or_flag_led_value_refuses(self) -> None:
        for argv in (["-c", "Check01.hs", "-trust"],
                     ["-c", "-trust", "-c", "Check01.hs"],
                     ["-c", "-trust=", "Check01.hs"]):
            with self.subTest(argv=argv):
                proc = self.run_cli(*argv)
                self.assertNotEqual(proc.returncode, 0)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)


if __name__ == "__main__":
    unittest.main()
