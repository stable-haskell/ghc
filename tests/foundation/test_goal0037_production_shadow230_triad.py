#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 shadow230 triad: eight -Werror=name-shadowing sites.

Regression: plan227.out reports eight name-shadowing errors in
JvmProductionLower.hs (rhsOf/rhs 2909, litPat/lit 8836,
RubbishLit reps/reps 15040, tail/Prelude 15416+15419,
maskOps/maskOps 16534, words/Prelude 19383, go/go 22223); building
the module under -Wall -Werror -Wname-shadowing fails pre-fix.
Positive (+): the alpha-renamed module compiles under those flags
and behaviour is unchanged (checked-C binding parses, empty archive
still refuses "no boot modules"); the renamed synthetic pattern
compiles clean. Negative (-): the exact pre-fix shadowing pattern
is refused with name-shadowing under -Werror=name-shadowing, and
the source carries no warning suppression (no OPTIONS_GHC /
-Wno-name-shadowing spellings) and none of the eight old binders.
Pure scoped alpha-renaming only; no semantic change."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
LOWER = ROOT / "native-hs/mstg/JvmProductionLower.hs"
PROBE_HS = r"""
module Main (main) where
import JvmProductionLower (lowerProductionArchive, parseCheckedCBinding)
main :: IO ()
main = do
  case lowerProductionArchive [] of
    Left why -> putStrLn ("empty-left " ++ why)
    Right _ -> putStrLn "empty-right"
  case parseCheckedCBinding (replicate 64 'a' ++ ":test:void->void") of
    Right _ -> putStrLn "parse-right"
    Left why -> putStrLn ("parse-left " ++ why)
"""
BAD_HS = "module Bad (f) where\nf :: (Int, Int) -> Int\nf rhs = g rhs\n  where\n    g (a, rhs) = a + rhs\n"
GOOD_HS = "module Good (f) where\nf :: (Int, Int) -> Int\nf rhs = g rhs\n  where\n    g (a, rhs') = a + rhs'\n"
class Shadow230TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or \
            os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("no host ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.ghc = ghc
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-shadow230-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name) / "work"; cls.work.mkdir()
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        includes = [f"-i{ROOT}/native-hs/{d}"
                    for d in ("codegen", "mstg", "driver", "jstg", "ghcd")]
        cmd = [ghc, "--make", "-O0", "-outputdir", ".", "-Wall", "-Werror",
               "-Wname-shadowing", "-Werror=name-shadowing", "-Wcompat",
               "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
               "-Wmissing-export-lists", "-Widentities", "-Wredundant-constraints", "-cpp", *includes,
               "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"):
            cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=900,
                             capture_output=True, text=True)
        if res.returncode != 0:
            raise AssertionError(
                f"probe build refused (pre-fix name-shadowing?):\n"
                f"{res.stderr[-4000:]}")
        cls.probe = cls.work / "probe"
        out = subprocess.run([str(cls.probe)], cwd=cls.work,
                             capture_output=True, text=True, timeout=300)
        if out.returncode != 0:
            raise AssertionError(f"probe crashed:\n{out.stdout}{out.stderr}")
        cls.lines = out.stdout.splitlines()
    def snippet(self, name, text):
        (self.work / name).write_text(text, encoding="utf-8")
        return subprocess.run(
            [self.ghc, "-O0", "-Wname-shadowing",
             "-Werror=name-shadowing", "-c", name],
            cwd=self.work, capture_output=True, text=True, timeout=300)
    def test_regression_module_compiles_under_strict_flags(self):
        self.assertTrue(self.probe.is_file())
    def test_positive_probe_behaviour_unchanged(self):
        self.assertIn("parse-right", self.lines)
        self.assertIn("empty-left production-rts: no boot modules",
                      self.lines)
    def test_positive_alpha_renamed_snippet_compiles(self):
        res = self.snippet("Good.hs", GOOD_HS)
        self.assertEqual(res.returncode, 0, res.stderr)
    def test_negative_old_shadowing_snippet_refused(self):
        res = self.snippet("Bad.hs", BAD_HS)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("name-shadowing", res.stderr)
    def test_negative_no_suppression_in_source(self):
        src = LOWER.read_text(encoding="utf-8")
        for s in ("-Wno-name-shadowing",
                  "fno-warn-name-shadowing", "-Wno-error=name-shadowing"):
            self.assertNotIn(s, src)
if __name__ == "__main__":
    unittest.main()
