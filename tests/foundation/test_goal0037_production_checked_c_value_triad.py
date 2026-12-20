#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Standalone triad for the CheckedCompanion value-result grammar.

Regression: signatures with 1..10 params from int8/16/32 and
uint8/16/32 returning one of those six lanes (the checked-C
value-returning shape) were refused by GHC.Driver.CheckedCompanion
validSignature, which only admitted void->void and 1..8 signed
params ->void.  Positive (+): the old void-result grammar is
unchanged and the new value grammar accepts 1..10 params including
the ten-parameter shapes.  Negative (-): 11 params, 9..10 params
->void, unsigned lanes in the void grammar, uint64 in
the value grammar, void params with a value result, spaces, empty
params, doubled arrows, and unknown tokens all refuse.  The probe
calls the real exported validSignature; an index may carry many
libraries but verifyLibrary still admits exactly one symbol for
the matched library (one validated binding per supplied .c).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE_HS = """module Main (main) where
import GHC.Driver.CheckedCompanion (validSignature)
import System.Environment (getArgs)
main :: IO ()
main = mapM_ (\\s -> putStrLn ((if validSignature s then "ACCEPT " else "REFUSE ") ++ s)) =<< getArgs
"""
def ten(lane): return ",".join([lane] * 10) + "->" + lane
class CheckedCValueTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-ccvalue-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name) / "work"; cls.work.mkdir()
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing",
               "-cpp", f"-i{ROOT}/native-hs/ghcd", f"-i{ROOT}/native-hs/driver", f"-i{ROOT}/native-hs/mstg",
               "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=600, capture_output=True)
        if res.returncode != 0: raise AssertionError(f"standalone probe build refused:\n{res.stderr.decode('utf-8', 'replace')}")
        cls.probe = cls.work / "probe"
    def verdicts(self, sigs):
        res = subprocess.run([str(self.probe), *sigs], cwd=self.work, timeout=60, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stderr.decode("utf-8", "replace"))
        out = res.stdout.decode("utf-8", "replace").splitlines()
        self.assertEqual(len(out), len(sigs), out)
        return {s: line.split(" ", 1)[0] for s, line in zip(sigs, out)}
    def assert_all(self, sigs, want):
        got = self.verdicts(sigs)
        for sig in sigs: self.assertEqual(got[sig], want, sig)
    def test_regression_ten_parameter_value_signatures_accepted(self):
        self.assert_all([ten(l) for l in ("int8", "int16", "int32", "int64", "uint8", "uint16", "uint32")], "ACCEPT")
    def test_positive_old_void_grammar_unchanged(self):
        self.assert_all(["void->void", "int8->void", "int64,int32->void",
                         ",".join(["int16"] * 8) + "->void"], "ACCEPT")
    def test_positive_value_grammar_boundaries_and_mixed_draws(self):
        self.assert_all(["int8->int8", "uint32->uint32", "int8,uint16->int32",
                         ",".join(["uint16"] * 9) + "->uint16"], "ACCEPT")
        # w78 mixed-width shapes: an int64 lane anywhere (incl. the
        # result) is a general value-grammar draw, not a special case.
        self.assert_all(["int64->int64", "int64->uint32", "uint8->int64",
                         "int64,uint32,int64,int64->int64"], "ACCEPT")
    def test_negative_arity_and_cross_grammar_shapes_refused(self):
        self.assert_all([",".join(["int8"] * 11) + "->int8",
                         ",".join(["int8"] * 9) + "->void",
                         ",".join(["uint8"] * 10) + "->void",
                         "uint8->void",
                         "uint64->uint64", "int8->uint64", "void->int8"], "REFUSE")
    def test_negative_noncanonical_syntax_refused(self):
        self.assert_all(["", "int8", "int8->", "->int8", "int8, int16->int8",
                         "int8 ->int8", "int8-> int8", "int8,->int8", ",int8->int8",
                         "int8,,int16->int8", "int8->int8->int8", "INT8->INT8",
                         "int8->void->int8", "void,int8->void"], "REFUSE")
    def test_positive_many_libraries_one_binding_contract(self):
        src = (ROOT / "native-hs/ghcd/GHC/Driver/CheckedCompanion.hs").read_text(encoding="utf-8")
        for needle in ("mapM decodeLibrary entries", "uniqueCSources libraries",
                       "Right [one] -> pure (Right one)",
                       "length (nub (map fst symbols)) /= length symbols",
                       "(symbol, signature) <- libSymbols lib", "all (validSignature . snd) symbols"):
            self.assertIn(needle, src)
if __name__ == "__main__": unittest.main()
