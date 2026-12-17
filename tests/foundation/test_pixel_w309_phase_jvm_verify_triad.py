#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 309 slot 03 triad: seam-linter + JVM emit-verify/ABI parity.

Regression: ustgLint admitted TupleRep []/[_] binders and tuple
tycons past the enumerated spellings ((#,,,#), (,,)) that unarise
refuses to produce; productionMemberDefects exempted invokeDirect*
on every canonical owner, not only Info (its defining owner).
Positive (+): plain binders/cons, the canonical sample module,
Info.invokeDirect* and the aligned owner contract stay admitted.
Negative (-): tuple reps of every arity, higher-arity tuple
datacons, Fiber.invokeDirectEvil, bogus canonical members and a
bad-magic class all refuse fail-closed.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import Data.Bits ((.&.), shiftR)
import qualified Data.ByteString as BS
import PhaseIrs
import PhaseLinter (formatLint, ustgLint)
import JvmEmitVerify (verifyEmittedClasses)
import JvmRtsAbi (contractAlignmentDefects, productionMemberDefects)
bs :: [Int] -> BS.ByteString
bs = BS.pack . map fromIntegral
u2 :: Int -> [Int]
u2 n = [n `shiftR` 8, n .&. 255]
utf8 :: String -> [Int]
utf8 s = 1 : u2 (length s) ++ map fromEnum s
memberClass :: String -> String -> String -> BS.ByteString
memberClass owner name desc =
  bs ([0xCA,0xFE,0xBA,0xBE, 0,0, 0,69, 0,7] ++ utf8 owner ++ [7,0,1]
      ++ utf8 name ++ utf8 desc ++ [12,0,3,0,4] ++ [10,0,2,0,5])
intTy :: CoreType
intTy = TyConApp intTyCon []
mkU :: PrimRep -> UstgModule
mkU r = UstgModule "U" []
  [UstgNonRec (UstgId "t" (Unique "v" 1) intTy r stdIdInfo)
    (UstgThunk (UstgClosure Updatable []) (ULit (MachInt 0 IntRep)))]
conMod :: String -> UstgModule
conMod tc = UstgModule "U" []
  [UstgNonRec (UstgId "t" (Unique "v" 1) intTy LiftedRep stdIdInfo)
    (UstgThunk (UstgClosure Updatable [])
      (UCon (DataCon "MkT" (Unique "dc" 1) 1 [] [IntRep] tc) []))]
row :: String -> UstgModule -> IO ()
row k m = putStrLn (k ++ "=" ++ case ustgLint m of
  [] -> "CLEAN"
  (e : _) -> "REFUSED " ++ formatLint e)
defects :: String -> String -> String -> String -> IO ()
defects k owner name desc = putStrLn (k ++ "=" ++ case productionMemberDefects
  [("probe/C", memberClass owner name desc)] of
  [] -> "CLEAN"
  (d : _) -> "DEFECT " ++ d)
main :: IO ()
main = do
  row "tuple-single" (mkU (TupleRep [IntRep]))
  row "tuple-empty" (mkU (TupleRep []))
  row "tuple-multi" (mkU (TupleRep [IntRep, IntRep]))
  row "tuple4-tycon" (conMod "(#,,,#)")
  row "tuple3-boxed" (conMod "(,,)")
  row "tuple2-unboxed" (conMod "(#,#)")
  row "plain-binder" (mkU IntRep)
  row "plain-con" (conMod "Bool")
  row "sample-ustg" sampleUstgModule
  defects "fiber-invokeDirect" "ghcjvm/rts/Fiber" "invokeDirectEvil" "(I)I"
  defects "info-invokeDirect" "ghcjvm/rts/Info" "invokeDirectW1" "(Lghcjvm/rts/Fiber;J)I"
  defects "fiber-bogus" "ghcjvm/rts/Fiber" "bogus" "()V"
  defects "fiber-good" "ghcjvm/rts/Fiber" "reserve" "(II)Z"
  putStrLn ("contract-align=" ++ case contractAlignmentDefects of
    [] -> "CLEAN"; (d : _) -> "DEFECT " ++ d)
  putStrLn ("bad-magic=" ++ case verifyEmittedClasses "x/C"
      [("x/C", bs [1,2,3,4,5,6,7,8,9,10])] of
    Left e -> "REFUSED " ++ e; Right _ -> "CLEAN")
'''

def find_ghc() -> str:
    cand = os.environ.get("PINNED_GHC") or "/Users/angerman/.ghcup/bin/ghc-9.14.1"
    return cand if Path(cand).is_file() else (shutil.which("ghc") or "")

def clean_env() -> dict:
    env = dict(os.environ); env.pop("GHCRTS", None); return env

class W309PhaseJvmVerifyTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w309-s03-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        ghc = find_ghc()
        assert ghc and Path(ghc).is_file(), "pinned GHC 9.14 not found"
        src = cls.work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.bin = cls.work / "harness"
        cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-hide-all-packages",
               "-package", "base", "-package", "containers", "-package", "bytestring",
               f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/jstg'}",
               "-main-is", "Main", str(src), "-outputdir", str(cls.work / "obj"),
               "-o", str(cls.bin)]
        proc = subprocess.run(cmd, capture_output=True, cwd=str(ROOT),
                              timeout=900, env=clean_env())
        assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]
        out = subprocess.run([str(cls.bin)], capture_output=True, cwd=str(cls.work),
                             timeout=120, env=clean_env())
        assert out.returncode == 0, (out.stdout + out.stderr).decode(errors="replace")
        cls.out = {}
        for line in out.stdout.decode().splitlines():
            if "=" in line:
                k, v = line.split("=", 1); cls.out[k] = v

    def test_1_regression_tuple_reps_and_tycons_refused(self):
        for k in ("tuple-single", "tuple-empty", "tuple-multi"):
            self.assertIn("REFUSED", self.out.get(k, ""), (k, str(self.out)))
            self.assertIn("tuple rep on unarised binder", self.out.get(k, ""))
        self.assertIn("tuple datacon survives unarise", self.out.get("tuple4-tycon", ""))

    def test_2_positive_valid_ir_and_info_workers_admitted(self):
        for k in ("plain-binder", "plain-con", "sample-ustg", "info-invokeDirect",
                  "fiber-good", "contract-align"):
            self.assertEqual(self.out.get(k), "CLEAN", (k, str(self.out)))

    def test_3_negative_corrupt_ir_members_and_classes_refused(self):
        self.assertIn("tuple datacon survives unarise", self.out.get("tuple3-boxed", ""))
        self.assertIn("tuple datacon survives unarise", self.out.get("tuple2-unboxed", ""))
        self.assertIn("ghcjvm/rts/Fiber.invokeDirectEvil", self.out.get("fiber-invokeDirect", ""))
        self.assertIn("ghcjvm/rts/Fiber.bogus", self.out.get("fiber-bogus", ""))
        self.assertIn("bad magic", self.out.get("bad-magic", ""))

if __name__ == "__main__":
    unittest.main()
