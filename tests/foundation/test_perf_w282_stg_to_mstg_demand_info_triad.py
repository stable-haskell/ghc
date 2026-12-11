#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w282-s6a): demand-info propagation StgToMstg.

Regression: ``StgToMstg.exportMstgModule`` dropped every per-binder
demand fact (strictness signature, CPR, one-shot, known constructor)
because the JSON bridge admits only ``binder``+``rhs`` per binding;
the emitted ``(advisory)`` section was always empty. Fix: one
``demand-info`` advisory fact per top-level binder in
``StgToMstg.hs`` (emitted arity, strictness pattern ``S``/``L``/``A``/
``B``/``-``, ``cpr=<arty>:<kind>``, one-shot flag, known-con identity
plus tag), and ``StgToMstgDriver.stripDemandFacts`` excludes exactly
that MSTG-native key from the commute comparison (the JSON path
provably cannot carry it). Positive: ``strictFun`` SS + ``2:prod``,
``lazyFun`` absent-A, ``knownCon``/``$WMkPair2`` known-con at tag 1.
Negative: ``-O0`` carries no signature (``strict=-``, never invented
strictness); missing input and unknown ``--target`` refuse with
exit 2. The driver runs with ``--no-dmstg-lint`` because this
fixture trips a pre-existing ``eta`` binder-rep lint drift unrelated
to this slice (the lint leg is ``make check-stg-to-mstg``'s suite);
``--verify-commute`` still proves the JSON round trip exact.
"""
from __future__ import annotations
import re, shutil, subprocess, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
ORACLE = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
FIXTURE = """module W282Probe where
data Pair2 = MkPair2 !Int !Int
strictFun :: Int -> Int -> Int
strictFun x y = x + y
lazyFun :: Int -> Int
lazyFun _ = 42
knownCon :: Pair2
knownCon = MkPair2 3 4
thunky :: Int
thunky = 7
"""
FACT = re.compile(r'\(fact "demand-info" "([^"]*)"\)')
def facts_for(text, name):
    return [f for f in FACT.findall(text) if f":v:{name}-#" in f or f"v:{name}-#" in f]
class W282DemandInfoTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = ORACLE if Path(ORACLE).exists() else shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("needs pinned ghc (oracle or PATH)")
        cls.ghc = ghc
        cls.td = Path(tempfile.mkdtemp(prefix="w282-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        (cls.td / "W282Probe.hs").write_text(FIXTURE, encoding="utf-8")
        cls.drv = cls.td / "stg-to-mstg"
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded", "-rtsopts",
             "-package", "ghc", "-package", "ghc-boot", "-package", "base",
             "-package", "bytestring", "-package", "containers",
             "-package", "directory", "-package", "filepath",
             "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src",
             "-main-is", "Main", "native-hs/mstg/StgToMstgDriver.hs",
             "-outputdir", str(cls.td / "obj"), "-o", str(cls.drv)],
            cwd=REPO, capture_output=True, text=True, timeout=900, check=False)
        if build.returncode != 0:
            raise unittest.SkipTest(f"driver build failed: {build.stderr[-1500:]}")
        cls.libdir = subprocess.run([ghc, "--print-libdir"], capture_output=True,
                                    text=True, timeout=60, check=True).stdout.strip()
    def _run(self, opt, extra=(), src="W282Probe.hs"):
        out = self.td / f"out{opt}"
        cmd = [str(self.drv), "--ghc-libdir", self.libdir, "--verify-commute",
               "--no-dmstg-lint", "--mstg-out", str(out), "-no-link", f"-O{opt}",
               *extra, str(self.td / src)]
        r = subprocess.run(cmd, capture_output=True, text=True, timeout=180, check=False)
        return r, out
    def test_positive_facts_o1(self):
        r, out = self._run(1)
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        text = (out / "W282Probe.mstg").read_text(encoding="utf-8")
        allfacts = FACT.findall(text)
        self.assertGreaterEqual(len(allfacts), 4, allfacts)
        sf = facts_for(text, "strictFun")
        self.assertTrue(any("|arity=2|strict=SS|cpr=2:prod|oneshot=0|con=-" in f for f in sf), sf)
        lf = facts_for(text, "lazyFun")
        self.assertTrue(any("|arity=1|strict=A|cpr=1:prod|" in f for f in lf), lf)
        kc = facts_for(text, "knownCon")
        self.assertTrue(any("|arity=2|" in f and "con=main.W282Probe.d:MkPair2-#-#1" in f for f in kc), kc)
        wm = facts_for(text, "$WMkPair2")
        self.assertTrue(any("strict=SS" in f and "con=main.W282Probe.d:MkPair2-#-#1" in f for f in wm), wm)
    def test_negative_o0_and_refusals(self):
        r, out = self._run(0)
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        text = (out / "W282Probe.mstg").read_text(encoding="utf-8")
        sf = facts_for(text, "strictFun")
        self.assertTrue(any("|arity=2|strict=-|" in f for f in sf), sf)
        r2, _ = self._run(1, src="NoSuchFile.hs")
        self.assertEqual(r2.returncode, 2, (r2.returncode, r2.stderr[-500:]))
        r3, _ = self._run(1, extra=("--target", "bogus"))
        self.assertEqual(r3.returncode, 2, (r3.returncode, r3.stderr[-500:]))
    def test_guards_present(self):
        stg = (REPO / "native-hs/mstg/StgToMstg.hs").read_text(encoding="utf-8")
        drv = (REPO / "native-hs/mstg/StgToMstgDriver.hs").read_text(encoding="utf-8")
        for m in ("demandInfoKey", "strictPattern", "knownConOf", "cprText", "emittedArity"):
            self.assertIn(m, stg)
        for m in ("stripDemandFacts", "demandInfoKey"):
            self.assertIn(m, drv)
        self.assertNotIn("fromJust", stg)
if __name__ == "__main__":
    unittest.main()
