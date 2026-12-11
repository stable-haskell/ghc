# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 W282 triad: LLVM opaque-pointer bitcast/GEP cleanliness.

Owned: ``LlvmCastEliminator.hs``, ``LlvmTypedClosureBuilder.hs``,
``BitcodeOpt.hs``. Regression (fail pre-fix): @bitcast @gvar to ptr@
survived elimination, canonical clean had no identity-bitcast fold,
typed-integer null GEP indices were not zero. Positive legs pin prior
folds plus new field-type checks; negative legs pin refusals.
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities", "-Wmissing-export-lists"]

PROBE = r"""
module Main (main) where
import LlvmBitcodeAst
import LlvmCastEliminator (eliminateCastSoup)
import BitcodeOpt (bcCanonicalClean)
import LlvmTypedClosureBuilder
import System.Exit (exitFailure, exitSuccess)
i64, ptr :: LlvmType
i64 = TyInt 64
ptr = TyPtr
sty :: LlvmType
sty = TyStruct False [i64, ptr]
c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)
baseF :: LlvmFunc
baseF = LlvmFunc "f" LExternal VDefault CCC ptr [(ptr, [])] [] []
  Nothing Nothing UANone Nothing Nothing
gglob :: LlvmGlobal
gglob = LlvmGlobal "gvar" LExternal VDefault False i64
  (Just (ConstInt i64 0)) Nothing Nothing UANone []
mod1 :: LlvmFunc -> LlvmModule
mod1 f = LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] [f] False
blk :: [LlvmInst] -> LlvmFunc
blk is = baseF { funBody = Just [LlvmBlock "entry" is] }
ret :: LlvmValue -> LlvmInst
ret v = IRet (Just (ptr, v))
bcG, bcAS, bcInt, bcArg, tzGep, fldGep, pnGep, nullGlob :: LlvmModule
bcG = (mod1 (blk [ICast CBitCast (ValGlobal "gvar") ptr, ret (ValTmp 0)]))
  { modGlobals = [gglob] }
bcAS = (mod1 (blk [ICast CBitCast (ValGlobal "gvar") (TyPtrAddr 1)
  , ret (ValTmp 0)])) { modGlobals = [gglob] }
bcInt = mod1 (blk [ICast CBitCast (c64 5) ptr, ret (ValTmp 0)])
bcArg = mod1 (blk [ICast CBitCast (ValArg 0) ptr, ret (ValTmp 0)])
tzGep = mod1 (blk [IGetElementPtr True sty (ValArg 0)
  [ValConstTy (TyInt 32) ConstNull, ValConstTy (TyInt 32) ConstZeroInit]
  , ret (ValTmp 0)])
fldGep = mod1 (blk [IGetElementPtr True sty (ValArg 0) [c64 0, ValConst (ConstInt (TyInt 32) 1)]
  , ret (ValTmp 0)])
pnGep = mod1 (blk [IGetElementPtr True sty (ValArg 0)
  [ValConstTy ptr ConstNull], ret (ValTmp 0)])
nullGlob = (mod1 baseF)
  { modGlobals = [gglob { globInit = Just (ConstBitCast ptr ConstNull) }] }
nCast, nGep :: LlvmModule -> Int
nCast m = length [() | f <- modFuncs m, Just bs <- [funBody f], b <- bs
  , ICast CBitCast _ _ <- blockInsts b]
nGep m = length [() | f <- modFuncs m, Just bs <- [funBody f], b <- bs
  , IGetElementPtr _ _ _ _ <- blockInsts b]
bad :: Either String a -> Bool
bad = either (const True) (const False)
legs :: [(String, Bool)]
legs =
  [ ("R1 global bitcast eliminated", nCast (eliminateCastSoup bcG) == 0)
  , ("R2 canonical folds global bitcast"
    , nCast (fst (bcCanonicalClean bcG)) == 0)
  , ("R3 typed-zero GEP folds", nGep (fst (bcCanonicalClean tzGep)) == 0)
  , ("P1 arg bitcast folds", nCast (eliminateCastSoup bcArg) == 0)
  , ("P2 null const bitcast folds write",
    all (\g -> globInit g == Just ConstNull)
      (modGlobals (eliminateCastSoup nullGlob)))
  , ("P3 gepField canonical shape"
    , snd (runCb (gepField (ValArg 0) sty 1))
        == [IGetElementPtr True sty (ValArg 0) [c64 0, ValConst (ConstInt (TyInt 32) 1)]])
  , ("P4 checked access accepts correct types"
    , not (bad (loadFieldChecked (ValArg 0) sty 1 ptr))
      && not (bad (storeFieldTypedChecked (ValArg 0) sty 0 i64 (c64 7))))
  , ("P5 folds idempotent"
    , let c1 = fst (bcCanonicalClean tzGep)
      in fst (bcCanonicalClean c1) == c1
        && eliminateCastSoup (eliminateCastSoup bcArg)
          == eliminateCastSoup bcArg)
  , ("N1 address-space bitcast survives", nCast (eliminateCastSoup bcAS) == 1)
  , ("N2 integer bitcast survives", nCast (eliminateCastSoup bcInt) == 1
      && nCast (fst (bcCanonicalClean bcInt)) == 1)
  , ("N3 field-1 GEP survives", nGep (fst (bcCanonicalClean fldGep)) == 1)
  , ("N4 pointer-null index survives", nGep (fst (bcCanonicalClean pnGep)) == 1)
  , ("N5 checked access refuses bad shapes"
    , bad (loadFieldChecked (ValArg 0) sty 0 ptr)
      && bad (storeFieldTypedChecked (ValArg 0) sty 1 i64 (ValArg 0))
      && bad (gepFieldChecked (ValArg 0) i64 0)
      && fieldType sty 2 == Nothing && fieldType sty 1 == Just ptr)
  ]
main :: IO ()
main = do
  rs <- mapM (\(n, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)
    >> pure ok) legs
  if and rs then exitSuccess else exitFailure
"""


class W282OpaquePtrTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc") or (
            sorted(_glob.glob("/nix/store/*ghc-9.14*/bin/ghc")) or [None])[0]
        if not ghc:
            raise unittest.SkipTest("no ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w282-")
        cls.addClassCleanup(cls._tmp.cleanup)
        work = Path(cls._tmp.name)
        (work / "Main.hs").write_text(PROBE, encoding="utf-8")
        env = dict(os.environ, CABAL_JOBS="2")
        proc = subprocess.run(
            [ghc] + FLAGS + ["-outputdir", str(work / "o"), "-inative-hs/llvm",
                             "--make", str(work / "Main.hs"),
                             "-o", str(work / "probe")],
            cwd=ROOT, env=env, capture_output=True, timeout=900)
        if proc.returncode != 0:
            raise AssertionError(proc.stdout.decode()[-4000:])
        cls.out = subprocess.run(
            [str(work / "probe")], capture_output=True, timeout=120
        ).stdout.decode()

    def test_legs(self) -> None:
        for leg in ("R1", "R2", "R3", "P1", "P2", "P3", "P4", "P5",
                    "N1", "N2", "N3", "N4", "N5"):
            self.assertIn("PASS " + leg, self.out)
        self.assertNotIn("FAIL ", self.out)


if __name__ == "__main__":
    unittest.main()
