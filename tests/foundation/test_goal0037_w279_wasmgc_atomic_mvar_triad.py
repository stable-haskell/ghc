#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s9a triad (INV-QUAL-007): WasmGC atomic/MVar primops.
Regression: casMutVar#/atomicModifyMutVar#/tryTakeMVar# refused before.
(+): CAS identity (same local swaps, distinct equal box does not) +
sameMutVar# + atomicSwapMutVar# -> 11477661; atomic modify (both
spellings) -> 56510; tryPut/tryTake -> 7101; unboxed vector
CAS/fetch-add/atomic read-write -> 104661, verifier+sim checked.
(-): arity/unboxed/non-function/int-cell/combo refuse. Bytes pass wasmtime."""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-threaded", "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package",
         "containers", "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg", "-main-is", "Main"]
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import System.Environment (getArgs)
import qualified Data.ByteString as BS
import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst (WasmModule (..))
import WasmGcBinaryWriter (writeWasmDeterministic)
import WasmGcSimOracle (SimOutcome (..), runWasmModule)
import WasmGcVerifier (verifyWasmGcBytes)
intR = MstgRep "int"; liftR = MstgRep "lifted"; unlR = MstgRep "unlifted"; boxR = MstgRep "ref:Box"
gV n = MstgIdent (Just "wo37") (Just "W279") "v" n Nothing Nothing; gC n = MstgIdent (Just "wo37") (Just "W279") "c" n Nothing Nothing; gT n = MstgIdent (Just "wo37") (Just "W279") "t" n Nothing Nothing
lI n o = MstgBinder (localIdent n o) [intR] Nothing; lL n o = MstgBinder (localIdent n o) [liftR] Nothing; lU n o = MstgBinder (localIdent n o) [unlR] Nothing; lB n o = MstgBinder (localIdent n o) [boxR] Nothing
num :: Integer -> MstgArg; num n = MLitArg (NumberLit "int" (show n)); var = MVarArg; v1 n o = var (localIdent n o)
iop o as = MOp (MPrimOp o) as [intR] Nothing; xop o as rs = MOp (MPrimOp o) as rs Nothing; add a b = iop "+#" [a, b]; mul a b = iop "*#" [a, b]
gFn n as b = MstgBind (MstgBinder (gV n) [intR] Nothing) (MClosure "updatable" "dont-care" [] as b Nothing Nothing)
let1 bd rhs b = MLet False [MstgBind bd rhs] b; thk = MThunk; conOf as = MConRhs "current" (gC "BoxC") as Nothing; sel0 a = MSelector 0 (gC "BoxC") a
boxMod binds = MstgModule { mstgUnit = "wo37", mstgName = "W279", mstgTarget = "wasmgc", mstgJstgVersion = mstgVersion, mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (gC "BoxC") (gT "Box") 1 1 (FieldReps [intR]), MstgDataCon (gC "Pair2") (gT "PairTy") 1 2 (UnboxedLayout "tuple")]
  , mstgTyCons = [MstgTyCon (gT "Box") [(gC "BoxC", 1)], MstgTyCon (gT "PairTy") [(gC "Pair2", 1)]], mstgExternals = [], mstgItems = map (MBindGroup False . (: [])) binds }
multi e bs b = MCase e (lI "mw" 90) (MMultiAlt 2) [MstgAlt MDefaultAlt bs b]
casMain = gFn "main" [] $
  let1 (lB "b41" 1) (conOf [num 41]) $ let1 (lB "b42" 2) (conOf [num 42]) $ let1 (lB "b43" 3) (conOf [num 43]) $
  let1 (lB "b41f" 4) (conOf [num 41]) $ let1 (lB "b99" 5) (conOf [num 99]) $ let1 (lB "b100" 6) (conOf [num 100]) $
  let1 (lU "cell" 7) (thk (xop "newMutVar#" [v1 "b41" 1] [unlR])) $ let1 (lU "cell2" 8) (thk (xop "newMutVar#" [v1 "b41f" 4] [unlR])) $
  let1 (lL "o1" 9) (thk (xop "casMutVar#" [v1 "cell" 7, v1 "b41" 1, v1 "b42" 2] [liftR])) $ let1 (lI "s1" 10) (sel0 (v1 "o1" 9)) $
  let1 (lL "o2" 11) (thk (xop "casMutVar#" [v1 "cell" 7, v1 "b41f" 4, v1 "b99" 5] [liftR])) $ let1 (lI "s2" 12) (sel0 (v1 "o2" 11)) $
  let1 (lL "o3" 13) (thk (xop "casMutVar#" [v1 "cell" 7, v1 "b42" 2, v1 "b43" 3] [liftR])) $ let1 (lI "s3" 14) (sel0 (v1 "o3" 13)) $
  let1 (lL "cur" 15) (thk (xop "readMutVar#" [v1 "cell" 7] [liftR])) $ let1 (lI "sc" 16) (sel0 (v1 "cur" 15)) $
  let1 (lL "sw" 17) (thk (xop "atomicSwapMutVar#" [v1 "cell" 7, v1 "b100" 6] [liftR])) $ let1 (lI "ss" 18) (sel0 (v1 "sw" 17)) $
  let1 (lL "fin" 19) (thk (xop "readMutVar#" [v1 "cell" 7] [liftR])) $ let1 (lI "sf" 20) (sel0 (v1 "fin" 19)) $
  let1 (lI "e1" 21) (thk (iop "sameMutVar#" [v1 "cell" 7, v1 "cell" 7])) $ let1 (lI "e2" 22) (thk (iop "sameMutVar#" [v1 "cell" 7, v1 "cell2" 8])) $
  let1 (lI "m2" 30) (thk (mul (v1 "s2" 12) (num 10))) $ let1 (lI "a1" 23) (thk (add (v1 "s1" 10) (v1 "m2" 30))) $
  let1 (lI "m3" 31) (thk (mul (v1 "s3" 14) (num 100))) $ let1 (lI "a2" 24) (thk (add (v1 "a1" 23) (v1 "m3" 31))) $
  let1 (lI "m4" 32) (thk (mul (v1 "sc" 16) (num 1000))) $ let1 (lI "a3" 25) (thk (add (v1 "a2" 24) (v1 "m4" 32))) $
  let1 (lI "m5" 33) (thk (mul (v1 "ss" 18) (num 10000))) $ let1 (lI "a4" 26) (thk (add (v1 "a3" 25) (v1 "m5" 33))) $
  let1 (lI "m6" 34) (thk (mul (v1 "sf" 20) (num 100000))) $ let1 (lI "a5" 27) (thk (add (v1 "a4" 26) (v1 "m6" 34))) $
  let1 (lI "m7" 35) (thk (mul (v1 "e1" 21) (num 1000000))) $ let1 (lI "a6" 28) (thk (add (v1 "a5" 27) (v1 "m7" 35))) $
  let1 (lI "a7" 29) (thk (mul (v1 "e2" 22) (num 10000000))) $ add (v1 "a6" 28) (v1 "a7" 29)
incFn = gFn "incFn" [lL "x" 1] $ let1 (lI "v" 2) (sel0 (v1 "x" 1)) $ let1 (lI "w" 3) (thk (add (v1 "v" 2) (num 1))) $ MCon (gC "BoxC") [v1 "w" 3]
pairFn = gFn "pairFn" [lL "x" 1] $
  let1 (lI "v" 2) (sel0 (v1 "x" 1)) $ let1 (lI "w" 3) (thk (add (v1 "v" 2) (num 1))) $ let1 (lB "nb" 4) (conOf [v1 "w" 3]) $
  let1 (lI "bb" 5) (thk (add (v1 "v" 2) (num 100))) $ MUnboxedReturn (gC "Pair2") [v1 "nb" 4, v1 "bb" 5]
modMain = gFn "main" [] $
  let1 (lB "b40" 1) (conOf [num 40]) $ let1 (lU "cell" 2) (thk (xop "newMutVar#" [v1 "b40" 1] [unlR])) $
  let1 (lI "d1" 3) (thk (xop "atomicModifyMutVar_#" [v1 "cell" 2, var (gV "incFn")] [intR])) $
  let1 (lL "c1" 4) (thk (xop "readMutVar#" [v1 "cell" 2] [liftR])) $ let1 (lI "s1" 5) (sel0 (v1 "c1" 4)) $
  let1 (lI "bb" 6) (thk (xop "atomicModifyMutVar#" [v1 "cell" 2, var (gV "pairFn")] [intR])) $
  let1 (lL "c2" 7) (thk (xop "readMutVar#" [v1 "cell" 2] [liftR])) $ let1 (lI "s2" 8) (sel0 (v1 "c2" 7)) $
  let1 (lI "m1" 20) (thk (mul (v1 "s1" 5) (num 10))) $ let1 (lI "a1" 9) (thk (add (v1 "d1" 3) (v1 "m1" 20))) $
  let1 (lI "m2" 21) (thk (mul (v1 "bb" 6) (num 100))) $ let1 (lI "a2" 10) (thk (add (v1 "a1" 9) (v1 "m2" 21))) $
  let1 (lI "a3" 11) (thk (mul (v1 "s2" 8) (num 1000))) $ add (v1 "a2" 10) (v1 "a3" 11)
tryMain = gFn "main" [] $
  let1 (lU "e" 1) (thk (xop "newEmptyMVar#" [] [unlR])) $ let1 (lB "b7" 2) (conOf [num 7]) $ let1 (lB "b8" 3) (conOf [num 8]) $
  let1 (lI "t1" 4) (thk (iop "tryPutMVar#" [v1 "e" 1, v1 "b7" 2])) $ let1 (lI "t2" 5) (thk (iop "tryPutMVar#" [v1 "e" 1, v1 "b8" 3])) $
  multi (xop "tryTakeMVar#" [v1 "e" 1] [intR, liftR]) [lI "f1" 6, lL "v1" 7] $ let1 (lI "s1" 8) (sel0 (v1 "v1" 7)) $
  multi (xop "tryTakeMVar#" [v1 "e" 1] [intR, liftR]) [lI "f2" 9, lL "v2" 10] $
  let1 (lI "m1" 20) (thk (mul (v1 "t2" 5) (num 10))) $ let1 (lI "a1" 11) (thk (add (v1 "t1" 4) (v1 "m1" 20))) $
  let1 (lI "m2" 21) (thk (mul (v1 "f1" 6) (num 100))) $ let1 (lI "a2" 12) (thk (add (v1 "a1" 11) (v1 "m2" 21))) $
  let1 (lI "m3" 22) (thk (mul (v1 "s1" 8) (num 1000))) $ let1 (lI "a3" 13) (thk (add (v1 "a2" 12) (v1 "m3" 22))) $
  let1 (lI "a4" 14) (thk (mul (v1 "f2" 9) (num 10000))) $ add (v1 "a3" 13) (v1 "a4" 14)
intMain = gFn "main" [] $
  let1 (lU "arr" 1) (thk (xop "newByteArray#" [num 8] [unlR])) $ let1 (lI "w0" 2) (thk (iop "writeIntArray#" [v1 "arr" 1, num 0, num 41])) $
  let1 (lI "o1" 3) (thk (iop "casIntArray#" [v1 "arr" 1, num 0, num 41, num 42])) $ let1 (lI "o2" 4) (thk (iop "casIntArray#" [v1 "arr" 1, num 0, num 41, num 43])) $
  let1 (lI "o3" 5) (thk (iop "fetchAddIntArray#" [v1 "arr" 1, num 0, num 8])) $ let1 (lI "c1" 6) (thk (iop "atomicReadIntArray#" [v1 "arr" 1, num 0])) $
  let1 (lI "w1" 7) (thk (iop "atomicWriteIntArray#" [v1 "arr" 1, num 0, num 5])) $ let1 (lI "c2" 8) (thk (iop "readIntArray#" [v1 "arr" 1, num 0])) $
  let1 (lI "m1" 20) (thk (mul (v1 "o2" 4) (num 10))) $ let1 (lI "a1" 9) (thk (add (v1 "o1" 3) (v1 "m1" 20))) $
  let1 (lI "m2" 21) (thk (mul (v1 "o3" 5) (num 100))) $ let1 (lI "a2" 10) (thk (add (v1 "a1" 9) (v1 "m2" 21))) $
  let1 (lI "m3" 22) (thk (mul (v1 "c1" 6) (num 1000))) $ let1 (lI "a3" 11) (thk (add (v1 "a2" 10) (v1 "m3" 22))) $
  let1 (lI "a4" 12) (thk (mul (v1 "c2" 8) (num 10000))) $ add (v1 "a3" 11) (v1 "a4" 12)
negs = [("negative/cas-arity", xop "casMutVar#" [num 1, num 2] [liftR]), ("negative/cas-unboxed", xop "casMutVar#" [num 1, num 2, num 3] [intR]),
        ("negative/modify-nonfunction", xop "atomicModifyMutVar#" [num 1, num 5] [intR]), ("negative/casint-arity", iop "casIntArray#" [num 1, num 0, num 41]),
        ("negative/trytake-intcell", xop "tryTakeMVar#" [num 5] [intR, liftR]), ("negative/same-arity", iop "sameMutVar#" [num 5]),
        ("negative/cas-mask-combo", let1 (lU "cc" 1) (thk (xop "newMutVar#" [num 1] [unlR])) $ let1 (lL "oo" 2) (thk (xop "casMutVar#" [v1 "cc" 1, v1 "cc" 1, v1 "cc" 1] [liftR])) $ xop "maskAsyncExceptions#" [v1 "oo" 2] [liftR])]
runMod :: [MstgBind] -> Either String (WasmModule, [Integer]); runMod ms = compileModule wasmGcProfile (boxMod ms) (gV "main") >>= \wm ->
  case writeWasmDeterministic wm of { Left e -> Left e; Right bs ->
    case (verifyWasmGcBytes bs, runWasmModule wm []) of
      (Right _, Right out) -> Right (wm, outValues out); (v, r) -> Left (show (fmap (const ()) v) ++ show (fmap outValues r)) }
check :: String -> [MstgBind] -> [Integer] -> IO (); check name ms expect = case runMod ms of
  Right (_, got) | got == expect -> putStrLn ("PASS " ++ name)
  other -> putStrLn ("FAIL " ++ name ++ ": " ++ either id (show . snd) other)
main :: IO (); main = do
  (outPath : _) <- getArgs
  case compileModule wasmGcProfile (boxMod [casMain]) (gV "main") >>= writeWasmDeterministic of
    Right bs -> BS.writeFile outPath bs; Left e -> putStrLn ("FAIL write: " ++ e)
  check "regression/cas-samecell" [casMain] [11477661]; check "positive/atomic-modify" [incFn, pairFn, modMain] [56510]
  check "positive/try-take-put" [tryMain] [7101]; check "positive/int-array-atomics" [intMain] [104661]
  mapM_ (\(n, e) -> case compileModule wasmGcProfile (boxMod [gFn "main" [] e]) (gV "main") of
    Left _ -> putStrLn ("PASS " ++ n); Right _ -> putStrLn ("FAIL " ++ n ++ " compiled")) negs
'''


class W279AtomicMvarTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [cls.ghc, "--make", *FLAGS, "-outputdir", str(td / "obj"), "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0: raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.wasm = td / "cas.wasm"
        cls.out = subprocess.run([str(td / "probe"), str(cls.wasm)], capture_output=True, text=True, timeout=300)
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def test_probe_legs(self) -> None:
        legs = ("regression/cas-samecell", "positive/atomic-modify", "positive/try-take-put", "positive/int-array-atomics",
                "negative/cas-arity", "negative/cas-unboxed", "negative/modify-nonfunction", "negative/casint-arity",
                "negative/trytake-intcell", "negative/same-arity", "negative/cas-mask-combo")
        for leg in legs:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.out.stdout, self.out.stdout + self.out.stderr)
        self.assertNotIn("FAIL ", self.out.stdout)

    def test_wasmtime_compile(self) -> None:
        tool = shutil.which("wasmtime")
        if tool is None: self.skipTest("wasmtime not on PATH")
        self.assertTrue(self.wasm.is_file() and self.wasm.stat().st_size > 0)
        proc = subprocess.run([tool, "compile", str(self.wasm), "-o", str(self.wasm) + ".cwasm"], capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr)


if __name__ == "__main__": unittest.main()
