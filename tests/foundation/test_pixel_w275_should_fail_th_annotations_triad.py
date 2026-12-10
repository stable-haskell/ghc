#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w275-s4d): joined th/annotations flag tokens.

Regression (pre-fix): a whitespace-joined token whose parts are not
all dash-led never expanded, so the defining th pair
``-XTemplateHaskell -package template-haskell`` (every upstream
``th/`` row via ``extra_hc_opts``), a joined ``+RTS -po <path> -RTS``
bracket, and a trailing bare value flag inside a joined token rode
to the frontend as one bogus token (or died as a bogus source
operand) instead of reaching stock GHC's own diagnostics. The
annotations/th ``should_fail`` goldens therefore never matched:
fail-closed frontend verdicts were dropped at the driver seam.
Positive (+): value-aware expansion splits the pair, the bracket
(with its value), and all-dash-led diagnostic pairs; a source
spelling containing spaces is never split.
Negative (-): a stray non-dash-led part keeps the whole token
whole (never invents source operands); a bare trailing value flag
keeps stock's missing-argument banner. Every lane asserted here
exits before the frontend pipeline (no-input / missing-argument /
bad-odir refusals), so no compile is implied.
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


class ShouldFailThAnnotationsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac([SRC / "SourceDriver.java"], classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])

    def _run(self, argv, hs=("Foo.hs",), blocker=False):
        with tempfile.TemporaryDirectory() as tmp:
            for name in hs:
                Path(tmp, name).write_text("module Foo where\nx = 1\n")
            if blocker:
                Path(tmp, "blocker").write_text("blocker\n")
            return subprocess.run(
                ["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def test_regression_joined_th_pair_and_bracket(self):
        # Pre-fix: whole token rode -X lane -> "ghc: no input files";
        # "+RTS ..." token died rc2 as a bogus source operand.
        proc = self._run(["-XTemplateHaskell -package"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("missing argument for flag: -package\n", proc.stderr)
        proc = self._run(["+RTS -po out.bin -RTS"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith("ghc: no input files\n"),
                        proc.stderr)

    def test_positive_value_aware_expansion_reaches_stock_lanes(self):
        # A joined -odir pair expands, so the bad-odir stock lane
        # sees it (pre-fix the whole token rode the -X lane).
        proc = self._run(
            ["-c", "-XTemplateHaskell -odir blocker", "Foo.hs"],
            blocker=True)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("Not a directory", proc.stderr)
        self.assertNotIn("unrecognised flag", proc.stderr)
        # The th -package pair expands too: no whole-token banner
        # (pipeline discovery or a real compile, never a refusal of
        # the joined spelling itself).
        proc = self._run(
            ["-c", "-XTemplateHaskell -package template-haskell"
             " -odir blocker", "Foo.hs"], blocker=True)
        self.assertIn(proc.returncode, (0, 1), proc.stderr)
        self.assertNotIn("unrecognised flag", proc.stderr)
        self.assertNotIn("usage: jvm-unknown-java25-ghc-java",
                         proc.stderr)
        # Bracket value consumed whole; following -odir still seen.
        proc = self._run(
            ["-c", "+RTS -po out.bin -RTS -odir blocker", "Foo.hs"],
            blocker=True)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("Not a directory", proc.stderr)
        # All-dash-led diagnostic pair keeps the w274 expansion.
        proc = self._run(["-Werror=compat -dno-debug-output"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith("ghc: no input files\n"),
                        proc.stderr)
        # A source spelling containing spaces is never split.
        proc = self._run(["-odir", "blocker", "My Module.hs"],
                         hs=("My Module.hs",), blocker=True)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("Not a directory", proc.stderr)

    def test_negative_stray_parts_stay_whole(self):
        # Non-dash-led stray parts: token rides whole, never becomes
        # invented source operands (no-input refusal, not exit 2).
        proc = self._run(["-XTemplateHaskell hello world"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith("ghc: no input files\n"),
                        proc.stderr)
        # Bare trailing value flag keeps stock missing-argument shape.
        proc = self._run(["-package"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("missing argument for flag: -package\n", proc.stderr)
        # Unknown dash-led part inside a joined token still banners
        # by its own spelling, never the whole joined token.
        proc = self._run(["-zfrobnicate -package"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("unrecognised flag: -zfrobnicate\n", proc.stderr)
        self.assertNotIn("-zfrobnicate -package", proc.stderr)


if __name__ == "__main__":
    unittest.main()
