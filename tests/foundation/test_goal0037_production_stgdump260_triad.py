#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stgdump260: -ddump-stg-final is the pinned frontend's dump.

Regression: both compile doors intercepted -ddump-stg-final and
synthesised it as MSTG (fake STG FINAL header + freezeText), so the
upstream T24124 golden (Final STG from doCodeGen) could never match.
Positive (+): T24124 with -O -ddump-stg-final -dno-typeable-binds
-dsuppress-uniques yields the exact pinned golden block once on
stderr; repeated spellings dump once per module; -ddump-to-file
lands in a .dump-stg-final file; the standalone door forwards its
sibling frontend flags and stays dump-only. Negative (-): =-forms,
near-miss spellings, serialized standalone inputs, --to-target on
the standalone door, and missing imports refuse fail-closed.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
import test_goal0037_w280_unified_cli_hi_dump_triad as _w280
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; MK = ROOT / "mk/goal0037-stage12.mk"
T24124_SRC = """module T24124 where

import Control.Exception

data StrictPair a b = MkStrictPair !a !b

testFun :: a -> b -> IO (StrictPair a b)
testFun x y = do
  x' <- evaluate x
  evaluate (MkStrictPair x' y)
  -- This MkStrictPair application should not result in a thunk at run-time
"""
GOLDEN = r"""
==================== Final STG: ====================
T24124.MkStrictPair [InlPrag=CONLIKE]
  :: forall a b. a %1 -> b %1 -> T24124.StrictPair a b
[GblId[DataCon],
 Arity=2,
 Caf=NoCafRefs,
 Str=<SL><SL>,
 Unf=OtherCon []] =
    {} \r [eta eta]
        case eta of eta {
        __DEFAULT ->
        case eta of eta { __DEFAULT -> T24124.MkStrictPair [eta eta]; };
        };

T24124.testFun1
  :: forall a b.
     a
     -> b
     -> GHC.Internal.Prim.State# GHC.Internal.Prim.RealWorld
     -> (# GHC.Internal.Prim.State# GHC.Internal.Prim.RealWorld,
           T24124.StrictPair a b #)
[GblId, Arity=3, Str=<L><L><L>, Cpr=1, Unf=OtherCon []] =
    {} \r [x y void]
        case x of testFun1_sat {
        __DEFAULT ->
        case
            case y of y [OS=OneShot] {
            __DEFAULT -> T24124.MkStrictPair [testFun1_sat y];
            }
        of
        testFun1_sat
        {
        __DEFAULT -> GHC.Internal.Types.MkSolo# [testFun1_sat];
        };
        };

T24124.testFun
  :: forall a b.
     a -> b -> GHC.Internal.Types.IO (T24124.StrictPair a b)
[GblId, Arity=3, Str=<L><L><L>, Cpr=1, Unf=OtherCon []] =
    {} \r [eta eta void]
        T24124.testFun1 eta eta GHC.Internal.Prim.void#;
"""

class ProductionStgDump260Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _w280.build(); cls.bin = _w280.BIN
        cls.tmp = Path(tempfile.mkdtemp(prefix="stgdump260-"))
        (cls.tmp / "poison").mkdir()
        (cls.tmp / "T24124.hs").write_text(T24124_SRC, encoding="utf-8")
        (cls.tmp / "LibA.hs").write_text("module LibA where\nbaseVal = 40\n", encoding="utf-8")
        (cls.tmp / "LibB.hs").write_text("module LibB where\nimport LibA\nmidVal = LibA.baseVal + 2\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text("module Main where\nimport LibB\nentry = LibB.midVal\n", encoding="utf-8")

    def go(self, args):
        e = dict(os.environ); e["PATH"] = str(self.tmp / "poison")
        return subprocess.run([str(self.bin), *args], capture_output=True, timeout=300, cwd=str(self.tmp), env=e)

    def ok(self, args):
        p = self.go(args); self.assertEqual(p.returncode, 0, (args, p.stderr[-2000:])); return p

    def refused(self, args, out=None) -> None:
        if out and (self.tmp / out).exists(): (self.tmp / out).unlink()
        p = self.go(args)
        self.assertNotEqual(p.returncode, 0, args); self.assertEqual(p.stdout, b"", args)
        if out: self.assertFalse((self.tmp / out).exists(), args)

    def test_regression_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("withStgFinalFrontendFlag", "extractStgFinalFlags", "emitDumpMstg"):
            self.assertIn(needle, text, needle)
        self.assertIn('"-ddump-stg-final"', text); self.assertNotIn("ccDumpStgFinal", text)
        self.assertNotIn("STG FINAL", text); self.assertNotIn("emitDumpStgMstg", text)
        self.assertIn("Final STG:", MK.read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 150)

    def test_regression_t24124_exact_golden(self) -> None:
        p = self.ok(["--make", "-c", "-O", "-ddump-stg-final", "-dno-typeable-binds",
                     "-dsuppress-uniques", "--target=jvm", "-odir", "od24", "T24124.hs"])
        self.assertEqual(p.stdout, b""); self.assertEqual(p.stderr.count(b"Final STG:"), 1); self.assertNotIn(b"STG FINAL", p.stderr)
        self.assertIn(GOLDEN.strip().encode(), p.stderr)
        self.assertTrue((self.tmp / "od24/T24124.jar").exists())

    def test_plus_doors_dump_to_file_and_standalone(self) -> None:
        # --target door: double-dash spelling + repeat still dump once/module.
        p = self.ok(["--target=jvm", "--ddump-stg-final", "-ddump-stg-final", "-o", "d.jar",
                     "Main.hs", "LibB.hs", "LibA.hs"])
        self.assertEqual(p.stdout, b""); self.assertEqual(p.stderr.count(b"Final STG:"), 3); self.assertTrue((self.tmp / "d.jar").read_bytes().startswith(b"PK"))
        # -ddump-to-file: dump leaves stderr for the .dump-stg-final file.
        p = self.ok(["--make", "-c", "-ddump-stg-final", "-ddump-to-file", "--target=jvm",
                     "-odir", "odf", "LibB.hs"])
        self.assertNotIn(b"Final STG:", p.stderr)
        files = [f for f in self.tmp.rglob("*.dump-stg-final") if f.read_bytes()]; self.assertTrue(files, list(self.tmp.rglob("*")))
        self.assertTrue(any(b"Final STG:" in f.read_bytes() and b"midVal" in f.read_bytes() for f in files))
        # Standalone door forwards sibling frontend flags, dump-only.
        p = self.ok(["-ddump-stg-final", "-O", "-dno-typeable-binds", "-dsuppress-uniques", "T24124.hs"])
        self.assertEqual(p.stdout, b""); self.assertEqual(p.stderr.count(b"Final STG:"), 1)
        self.assertIn(GOLDEN.strip().encode(), p.stderr)

    def test_negative_fail_closed(self) -> None:
        self.refused(["--make", "-ddump-stg-final=x", "--target=jvm", "-o", "neg.jar", "LibB.hs"], out="neg.jar")
        self.refused(["--make", "-ddump-stg-finalx", "--target=jvm", "-o", "neg.jar", "LibB.hs"], out="neg.jar")
        self.refused(["-ddump-stg-final", "-ddump-stg-final=x", "LibA.hs"])
        self.refused(["-ddump-stg-final", "--to-target=jvm", "LibA.hs"])
        bmstg = self.ok(["--dump-bmstg", "-", "LibA.hs"]).stdout; self.assertTrue(bmstg); (self.tmp / "LibA.bmstg").write_bytes(bmstg)
        self.refused(["-ddump-stg-final", "LibA.bmstg"])
        (self.tmp / "NoImp.hs").write_text("module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n", encoding="utf-8")
        self.refused(["--make", "-ddump-stg-final", "--target=jvm", "-o", "neg.jar", "NoImp.hs"], out="neg.jar")

if __name__ == "__main__":
    unittest.main()
