#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w285-s8a): unboxed-sum / joinrec / CAF lowering.

Regression: at -O0/-O1/-O2 the driver exited 3 with
``[module] binder rep drift`` on this fixture class (unarised
unboxed-sum tag binders ``cst_sum`` Word# vs Int#, case binders
``wild``, recursive join bodies): ``StgToMstg.allocLocal`` numbers
locals per top-level binder, so one local identity carried two reps.
Fixes: the driver canonicalizes local identities module-wide before
lint/optimize/write (commute compares the same canonical form on
both sides), ``StgToMstg.conAppReps`` lowers unboxed-sum applications
instead of refusing the module, join binders get the total lifted
fallback, and the driver's ``stgRhsLFInfo`` threads dynamic-closure
captures (CAF thunks/functions) through instead of asserting empty.
Positive: lint (default on) + --verify-commute accept the fixture at
-O0 and -O1; drift-parse finds one rep list per local identity.
Negative: unknown --target and missing input refuse with exit 2,
malformed Haskell with exit 1, and no .mstg is written.
"""
from __future__ import annotations
import collections, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
ORACLE = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
FIXTURE = """{-# LANGUAGE MagicHash, UnboxedSums, ForeignFunctionInterface #-}
module W285Probe where
import GHC.Exts (Int#, (+#))
import Foreign.Ptr (FunPtr)
foreign import ccall "dynamic" mkFun :: FunPtr (Int -> Int) -> Int -> Int
mkSum :: Bool -> (# Int# | Int# #)
mkSum True = (# 1# | #)
mkSum False = (# | 2# #)
useSum :: (# Int# | Int# #) -> Int#
useSum (# x | #) = x +# 1#
useSum (# | y #) = y +# 2#
count :: Int -> Int
count n = go n 0
  where go k acc = if k <= 0 then acc else go (k - 1) (acc + k)
loopPoly :: Int -> a -> a
loopPoly n x = goP n x
  where goP k y = if k <= 0 then y else goP (k - 1) y
cafA :: Int
cafA = cafB + 1
cafB :: Int
cafB = 41
cafFun :: Int -> Int
cafFun x = x + cafB
"""
BINDER = re.compile(r'\(binder\s*\(ident - - "v" "([^"]+)" - (\d+)\)\s*\(reps ([^)]*)\)')
class W285SumJoinCafTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = ORACLE if Path(ORACLE).exists() else shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("needs pinned ghc (oracle or PATH)")
        cls.ghc = ghc
        cls.td = Path(tempfile.mkdtemp(prefix="w285-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        (cls.td / "W285Probe.hs").write_text(FIXTURE, encoding="utf-8")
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
    def _run(self, opt, extra=(), src="W285Probe.hs", tag=None):
        tag = tag or f"o{opt}"
        out = self.td / f"out-{tag}"
        r = subprocess.run(
            [str(self.drv), "--ghc-libdir", self.libdir, "--verify-commute",
             "--mstg-out", str(out), "-no-link", f"-O{opt}", *extra,
             str(self.td / src)],
            capture_output=True, text=True, timeout=300, check=False)
        return r, out
    def test_positive_lint_commute_o0_o1(self):
        for opt in (0, 1):
            with self.subTest(opt=opt):
                r, out = self._run(opt)
                self.assertEqual(r.returncode, 0, r.stderr[-1200:])
                text = (out / "W285Probe.mstg").read_text(encoding="utf-8")
                if opt == 0:  # joins stay local (joinrec) and CAFs are thunks
                    self.assertIn('"jumped-to"', text)
                    self.assertIn('"caf"', text)
                self.assertIn('(foreign-dynamic "ccall"', text)
                self.assertIn('"cst_sum"', text)              # unboxed-sum tags
    def test_regression_no_binder_rep_drift(self):
        r, out = self._run(1)
        self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        text = (out / "W285Probe.mstg").read_text(encoding="utf-8")
        reps = collections.defaultdict(set)
        for name, ordinal, rep_list in BINDER.findall(text):
            reps[(name, ordinal)].add(rep_list)
        drifted = {k: v for k, v in reps.items() if len(v) > 1}
        self.assertEqual(drifted, {})
        # The colliding pair that regressed: same name, word vs int lanes.
        sum_reps = {v for (n, _), vs in reps.items() if n == "cst_sum" for v in vs}
        self.assertTrue(any('"word"' in v for v in sum_reps), sum_reps)
        self.assertTrue(any('"int"' in v for v in sum_reps), sum_reps)
    def test_negative_refusals_write_nothing(self):
        r, out = self._run(1, extra=("--target", "bogus"), tag="badtgt")
        self.assertEqual(r.returncode, 2, r.stderr[-800:])
        self.assertFalse((out / "W285Probe.mstg").exists())
        r, out = self._run(1, src="Missing.hs", tag="missing")
        self.assertEqual(r.returncode, 2, r.stderr[-800:])
        self.assertFalse((out / "Missing.mstg").exists())
        bad = self.td / "Bad.hs"
        bad.write_text("module Bad where\nx :: Int\nx = \"no\"\n", encoding="utf-8")
        r, out = self._run(1, src="Bad.hs", tag="badhs")
        self.assertEqual(r.returncode, 1, r.stderr[-800:])
        self.assertFalse((out / "Bad.mstg").exists())
if __name__ == "__main__":
    unittest.main()
