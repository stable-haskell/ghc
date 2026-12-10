#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w274-s4d): SourceDriver CLI exit/banner parity.

Stock GHC 9.14.1 (probed): no operands -> exit 1 ``ghc: no input
files`` + Usage trailer (no blank line); trailing ``-o`` -> exit 1
``on the commandline: missing argument for flag: -o``; ``-v`` is an
OptIntSuffix flag, so ``-vfoo``/``-v=``/``-version`` are exit 1
``malformed integer argument in X`` while ``-v=<n>``/``-v-<n>`` parse
(``=`` dropped, negative clamps quiet); ``-V`` aliases ``--version``.
The driver answered exit 2 + its own lowercase usage banner (or an
unrecognised-flag banner for bad ``-v``), so those goldens could
never match. Regression: the pre-fix answers on the same argv.
Positive (+): the four repaired shapes above. Negative (-):
driver-owned flags and operand refusals keep exit 2 + driver banner
(``--timeout`` missing/bad, ``-c --prune-metadata``, missing operand),
and unknown flags keep the exit 1 unrecognised banner.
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
DRIVER_BANNER = "usage: jvm-unknown-java25-ghc-java"


def _driver_cp():
    classes = cached_javac([SRC / "SourceDriver.java"], classpath=BUILT)
    return ":".join([str(classes), *[str(b) for b in BUILT]])


class CliParityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        cls.cp = _driver_cp()

    def _run(self, argv, files=()):
        with tempfile.TemporaryDirectory() as tmp:
            for name in files:
                Path(tmp, name).write_text("module Foo where\nx = 1\n")
            return subprocess.run(
                ["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def _assert_ghc_banner(self, proc, first_line):
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertEqual(proc.stdout, "")
        self.assertTrue(proc.stderr.startswith(first_line), proc.stderr)
        self.assertIn(TRAILER, proc.stderr)
        self.assertNotIn(DRIVER_BANNER, proc.stderr)
        self.assertNotIn("jvm-unknown-java25-ghc-java:", proc.stderr)

    def test_regression_prefix_answers(self):
        # Pre-fix: [] exit 2 "need one existing .hs file" + banner,
        # [-o] exit 2 "missing value for -o" + banner, [-vfoo] exit 1
        # "unrecognised flag: -vfoo". All three now take GHC's shape.
        self._assert_ghc_banner(self._run([]), "ghc: no input files\n")
        self._assert_ghc_banner(
            self._run(["-o"]), "ghc: on the commandline: missing argument for flag: -o\n")
        self._assert_ghc_banner(
            self._run(["-vfoo", "Foo.hs"]),
            "ghc: on the commandline: malformed integer argument in -vfoo\n")

    def test_positive_no_input_and_version_shapes(self):
        for argv in ([], ["--make"], ["-c"], ["-o", "out"]):
            with self.subTest(argv=argv):
                self._assert_ghc_banner(self._run(argv), "ghc: no input files\n")
        for argv in (["--version"], ["-V"], ["-V", "Foo.hs"]):
            with self.subTest(argv=argv):
                proc = self._run(argv)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("jvm-unknown-java25-ghc-java 0.1.0", proc.stdout)
                self.assertEqual(proc.stderr, "")

    def test_positive_verbosity_suffix_shapes_parse(self):
        # =/<negative>/zero suffixes parse (then no-input, exit 1);
        # non-integer suffixes are malformed-integer, never unrecognised.
        for argv in (["-v2"], ["-v=2"], ["-v=0"], ["-v-1"], ["-v=-1"], ["-v0"]):
            with self.subTest(argv=argv):
                self._assert_ghc_banner(self._run(argv), "ghc: no input files\n")
        for bad in ("-v=", "-v=foo", "-v=+2", "-v-foo", "-v2x", "-version"):
            with self.subTest(bad=bad):
                self._assert_ghc_banner(
                    self._run([bad, "Foo.hs"]),
                    f"ghc: on the commandline: malformed integer argument in {bad}\n")

    def test_negative_owned_flags_keep_usage_exit2(self):
        cases = [
            (["--timeout"], "missing value for --timeout"),
            (["--timeout", "abc", "Foo.hs"], "bad --timeout value: abc"),
            (["--pkg-cas-dir="], "missing value for --pkg-cas-dir"),
            (["Nope.hs"], "need one existing .hs file, got: Nope.hs"),
        ]
        for argv, hint in cases:
            with self.subTest(argv=argv):
                proc = self._run(argv)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn(DRIVER_BANNER, proc.stderr)
        proc = self._run(["-c", "--prune-metadata", "Foo.hs"], files=("Foo.hs",))
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("-c cannot be combined with --prune-metadata", proc.stderr)

    def test_negative_unknown_flag_banner_unchanged(self):
        self._assert_ghc_banner(
            self._run(["--frobnicate"]),
            "ghc: unrecognised flag: --frobnicate\n\n")


if __name__ == "__main__":
    unittest.main()
