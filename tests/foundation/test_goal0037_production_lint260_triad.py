#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 lint260 triad: ghcjvm-local-ccall shape in MstgLint.

Regression: pre-fix ffi016 replay lost the $fstable binder to pruning
(no explicit stable edge); the old check fixture also blessed a
one-argument stable wrapper, and a forged-unit void# could pass.
Positive (+): exact standard shape (two physical lifted formals plus
erased state, exact ghc-internal/GHC.Internal.Prim void#), C alias
label, unknown result reps, identical repeat use.
Negative (-): conflicting mappings, constructor/thunk/one-arg/addr/
three-physical/non-unit-result stable, forged void (module, legacy
unit spelling, forged unit, lexical fallback), other-module/undefined/
misnamed stable, unsafe, non-function, reps/tycon, literal/lifted addr,
non-void state, shadowed, rep-collision.
No Python mirror: the real compiled MstgLintCheck.hs binary is the
oracle; every case label it prints must appear in its output.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "native-hs/mstg/MstgLintCheck.hs"
LINT = (ROOT / "native-hs/mstg/MstgLint.hs").read_text(encoding="utf-8")

REGRESSION = ("regression-pruned-stable", "regression-old-payload",
              "regression-one-arg-stable")
POSITIVE = ("valid-local-ccall", "valid-void-external", "valid-c-alias-label",
            "valid-stable-void-formal", "valid-stable-result-unknown",
            "legal-repeat-use", "plain-ccall-unchanged")
NEGATIVE = ("plain-ccall-empty-label", "forged-other-module",
            "forged-name-shape", "forged-unsafe", "forged-nonfunction",
            "forged-physical-reps", "forged-result-tycon",
            "forged-literal-addr", "forged-lifted-addr",
            "forged-nonvoid-state", "conflicting-label", "conflicting-stable",
            "forged-stable-constructor", "forged-stable-thunk",
            "forged-stable-addr-arg", "forged-stable-three-physical",
            "forged-stable-result", "forged-stable-bare-prefix",
            "forged-void-module", "forged-void-legacy", "forged-void-unit",
            "forged-void-lexical", "rep-collision-scope", "shadowed-stable")


class Lint260TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc:
            raise AssertionError("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-lint260-")
        cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name)
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror",
               "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists",
               "-Wno-name-shadowing",
               f"-i{ROOT}/native-hs/mstg", f"-i{ROOT}/native-hs/jstg",
               "-package", "base", "-package", "bytestring",
               "-package", "containers", "-package", "text",
               str(CHECK), "-o", "lintcheck"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True)
        if res.returncode != 0:
            raise AssertionError(
                "MstgLintCheck build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "lintcheck")], cwd=work, timeout=120,
                             capture_output=True, text=True)
        if out.returncode != 0:
            raise AssertionError(f"MstgLintCheck crashed:\n{out.stdout}\n{out.stderr}")
        cls.ok = {line[3:] for line in out.stdout.splitlines() if line.startswith("ok ")}
        cls.out = out.stdout

    def assertCases(self, labels):
        for label in labels:
            with self.subTest(label=label):
                self.assertIn(label, self.ok)

    def test_regression_cases(self):
        self.assertCases(REGRESSION)

    def test_positive_cases(self):
        self.assertCases(POSITIVE)

    def test_negative_cases(self):
        self.assertCases(NEGATIVE)
        self.assertTrue(self.out.rstrip().endswith("ok MstgLintCheck local-ccall triad"))

    def test_no_case_discarded(self):
        # Every Haskell case label is exercised: count must match.
        self.assertEqual(len(self.ok),
                         len(REGRESSION) + len(POSITIVE) + len(NEGATIVE) + 1)

    def test_source_pins_exact_identities(self):
        self.assertIn('MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing', LINT)
        self.assertIn('localCcallConvention = "ghcjvm-local-ccall"', LINT)
        self.assertIn("exactly two lifted parameters", LINT)
        self.assertIn("result reps must be empty or unit-shaped", LINT)
        self.assertNotIn("Just \"GHC.Prim\"", LINT)


if __name__ == "__main__":
    unittest.main()
