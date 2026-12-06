# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B16 (unified:w179-native-cli-b16).

Phase B16 normalizes and validates the placement flags ``-outputdir``,
``-hidir``, ``-odir``, ``-hiedir``, ``-stubdir``, ``-dumpdir``, the suffix
pairs ``-hisuf``/``-osuf`` and ``-dynamic-too`` (see
``Note [Unified native-CLI placement normalization]``).

Regression: ``-odir -c`` swallowed ``-c`` as the directory and ``-odir=D`` /
``-osuf=x`` surfaced only as "unknown or incomplete flag". Positive (+):
canonical, normalized-equivalent and repeated spellings plan through to
install discovery. Negative (-): flag-led or empty values, attached ``=``
spellings, malformed suffixes and missing values refuse with exit 2 before
install discovery.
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
NOTE = "Note [Unified native-CLI placement normalization]"
DIR_FLAGS = ("-outputdir", "-hidir", "-odir", "-hiedir", "-stubdir", "-dumpdir")
DIR_VALUES = ("out", "out/", "out//sub", "./out", "out/.", "/abs/out/", "/", ".", "a/../b")
BAD_DIR_VALUES = ("-c", "-O1", "-")
ATTACHED = ("-odir=out", "-hidir=out", "-outputdir=out", "-hiedir=out",
            "-stubdir=out", "-dumpdir=out", "-hisuf=hi", "-osuf=o")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW179NativeCliB16TriadTests(unittest.TestCase):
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
        self.assertNotIn("needs a directory", proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)

    def assert_refused(self, *flags: str) -> subprocess.CompletedProcess[str]:
        proc = self.run_cli("-c", *flags, "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)
        return proc

    # -- regression ------------------------------------------------------
    def test_regression_flag_led_dir_not_swallowed(self) -> None:
        proc = self.assert_refused("-odir", "-c")
        self.assertIn("needs a directory, not a flag", proc.stderr)

    def test_regression_attached_spelling_named_split_only(self) -> None:
        proc = self.assert_refused("-odir=out")
        self.assertIn("split spelling", proc.stderr)

    def test_regression_source_names_note(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())

    # -- positive --------------------------------------------------------
    def test_positive_dir_spellings_normalize_and_plan(self) -> None:
        for flag in DIR_FLAGS:
            for value in DIR_VALUES:
                with self.subTest(flag=flag, value=value):
                    self.assert_admitted(flag, value)

    def test_positive_suffix_pairs_and_dynamic_too(self) -> None:
        self.assert_admitted("-osuf", "dyn_o", "-hisuf", "dyn_hi")
        self.assert_admitted("-dynamic-too")
        self.assert_admitted("-dynamic-too", "-dynamic-too", "-osuf", "o", "-hisuf", "hi")

    def test_positive_repeated_and_combined_placement(self) -> None:
        self.assert_admitted("-outputdir", "out", "-odir", "o2", "-odir", "o3/",
                             "-hidir", "h/", "-dynamic-too")

    # -- negative --------------------------------------------------------
    def test_negative_flag_led_dir_values_refused(self) -> None:
        for flag in DIR_FLAGS:
            for value in BAD_DIR_VALUES:
                with self.subTest(flag=flag, value=value):
                    self.assert_refused(flag, value)

    def test_negative_empty_and_missing_dir_refused(self) -> None:
        for flag in DIR_FLAGS:
            with self.subTest(flag=flag):
                self.assert_refused(flag, "")
                proc = self.run_cli("-c", "T1.hs", flag)
                self.assertEqual(proc.returncode, 2)
                self.assertIn(f"missing value for {flag}", proc.stderr)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_attached_spellings_refused(self) -> None:
        for flag in ATTACHED:
            with self.subTest(flag=flag):
                self.assertIn("split spelling", self.assert_refused(flag).stderr)

    def test_negative_malformed_suffixes_refused(self) -> None:
        for flag in ("-osuf", "-hisuf"):
            for value in ("", ".o", "a.b", "-o", "a/b", "a b"):
                with self.subTest(flag=flag, value=value):
                    self.assert_refused(flag, value)

    def test_negative_unrelated_dynamic_variants_refused(self) -> None:
        for flag in ("-dynamic-too=1", "-no-dynamic-too"):
            with self.subTest(flag=flag):
                self.assert_refused(flag)


if __name__ == "__main__":
    unittest.main()
