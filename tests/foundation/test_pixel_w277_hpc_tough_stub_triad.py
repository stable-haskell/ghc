#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s4b): hpc/function/tough + foreign stub/header.

Regression (pre-fix): joined Prefix spellings stock GHC 9.14 accepts
(``-stubdir<dir>`` generating ``<M>_stub.h``, ``-pgmF<hsc2hs>``,
``-#include<file>``) hit the driver's unrecognised-flag / ``-p`` banner
(exit 1); empty-eq ``-hpcdir=``/``-F=`` consumed the next token as a
value where stock banners unrecognised. Fix: split joined
``-stubdir``/``-pgmF`` into flag/value pairs (the split feeds the
blocked-stubdir precheck), ride joined ``-#include`` whole, and banner
empty-eq ``-hpcdir``/``-F``. Oracle checks untouched (INV-TEST-001/003).
Positive (+): ``-fhpc``/``-fno-hpc``/``-fignore-hpc-changes`` pair,
``-ffi`` pair, separate/``=`` ``-stubdir``/``-hpcdir``/``-F``/``-pgmF``/
``-optF`` shapes ride (exit-before-frontend no-input lane).
Negative (-): joined ``-hpcdir<dir>``/``-F<prog>`` and empty-eq forms
stay unrecognised exit 1; trailing bare ``-stubdir``/``-hpcdir`` stay
missing-argument exit 1.
"""
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
BUILT = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"]
TRAILER = "Usage: For basic information, try the `--help' option."


class HpcToughStubTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac(
            [SRC / "SourceDriver.java", SRC / "UnitPaths.java",
             SRC / "NativeAssets.java"], classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])

    def _run(self, argv, hs=(), files=()):
        with tempfile.TemporaryDirectory() as tmp:
            for name in hs:
                Path(tmp, name).write_text("module Foo where\nx = 1\n")
            for name in files:
                Path(tmp, name).write_text("blocked\n")
            return subprocess.run(
                ["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def _assert_no_input(self, argv):
        proc = self._run(argv)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith("ghc: no input files\n"),
                        proc.stderr)

    def _assert_unrecognised(self, argv, flag):
        proc = self._run(argv)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn(f"unrecognised flag: {flag}\n", proc.stderr)
        self.assertIn(TRAILER, proc.stderr)

    def _assert_missing_arg(self, argv, flag):
        proc = self._run(argv)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn(f"missing argument for flag: {flag}\n", proc.stderr)
        self.assertIn(TRAILER, proc.stderr)

    def test_regression_joined_stub_pgmf_and_include_ride(self):
        # Pre-fix: unrecognised-flag banner (exit 1, wrong stderr).
        self._assert_no_input(["-stubdirstubdir"])
        self._assert_no_input(["-pgmFhsc2hs"])
        self._assert_no_input(["-#includefoo.h"])
        self._assert_no_input(["-fhpc", "-stubdirhpcstubs", "-pgmFhsc2hs"])

    def test_regression_empty_eq_hpcdir_and_f_do_not_consume(self):
        # Pre-fix: MARKER eaten as the flag value -> "no input files".
        self._assert_unrecognised(["-hpcdir=", "MARKER"], "-hpcdir=")
        self._assert_unrecognised(["-F=", "MARKER"], "-F=")

    def test_positive_hpc_and_ffi_bool_pairs_ride(self):
        self._assert_no_input(
            ["-fhpc", "-fno-hpc", "-fignore-hpc-changes",
             "-fno-ignore-hpc-changes", "-ffi", "-fffi", "-fno-ffi"])

    def test_positive_separate_and_eq_stub_hsc_shapes_ride(self):
        shapes = (["-stubdir", "d"], ["-stubdir=d"], ["-hpcdir", "d"],
                  ["-F", "hsc2hs"], ["-pgmF", "hsc2hs"],
                  ["-optF", "--keep-hs-files"], ["-optF--keep-hs-files"],
                  ["-#include"], ["-stubdir", "d", "-hpcdir", "h"])
        for argv in shapes:
            with self.subTest(argv=argv):
                self._assert_no_input(argv)

    def test_positive_joined_stubdir_feeds_blocked_precheck(self):
        proc = self._run(["-c", "-stubdirblocker", "Foo.hs"],
                         hs=("Foo.hs",), files=("blocker",))
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn(
            "blocker: createDirectory: already exists (File exists)",
            proc.stderr)

    def test_positive_joined_stubdir_leaves_source_intact(self):
        proc = self._run(["-c", "-stubdirstubdir", "-fhpc", "Foo.hs", "Bar.hs"],
                         hs=("Foo.hs", "Bar.hs"))
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("only one source file is supported, got: Bar.hs",
                      proc.stderr)

    def test_negative_joined_hpcdir_and_f_stay_unrecognised(self):
        self._assert_unrecognised(["-hpcdirsomedir"], "-hpcdirsomedir")
        self._assert_unrecognised(["-hpcdir="], "-hpcdir=")
        self._assert_unrecognised(["-Fhsc2hs"], "-Fhsc2hs")
        self._assert_unrecognised(["-F="], "-F=")

    def test_negative_trailing_bare_dirs_stay_missing_argument(self):
        self._assert_missing_arg(["-stubdir"], "-stubdir")
        self._assert_missing_arg(["-hpcdir"], "-hpcdir")
        self._assert_missing_arg(["-F"], "-F")


if __name__ == "__main__":
    unittest.main()
