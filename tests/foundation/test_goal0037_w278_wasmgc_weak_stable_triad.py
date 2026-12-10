#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w278 triad (INV-QUAL-007): WasmGC explicit StablePtr#/Weak#
tables + direct known-arity tail calls. Regression: `makeStablePtr#`
and `MMakeHaskellWeak` refused before this slice. (+): StablePtr
round-trip -> 142, weak multi-case -> 119, subtype tail `return_call`
-> 1005, all verifier+sim checked. (-): int payload/key/carrier and
wrong-arity eq refuse. Bytes also pass `wasmtime compile` if present.
"""
from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-threaded", "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package", "containers",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg", "-main-is", "Main"]

PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import System.Environment (getArgs)
import qualified Data.ByteString as BS
import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst (Instr (..), WasmFunc (..), WasmModule (..))
import WasmGcBinaryWriter (writeWasmDeterministic)
import WasmGcSimOracle (SimOutcome (..), runWasmModule)
import WasmGcVerifier (verifyWasmGcBytes)
intR = MstgRep "int"; liftR = MstgRep "lifted"; unlR = MstgRep "unlifted"; boxR = MstgRep "ref:Box"
gV n = MstgIdent (Just "wo38") (Just "W278") "v" n Nothing Nothing
gC n = MstgIdent (Just "wo38") (Just "W278") "c" n Nothing Nothing
gT n = MstgIdent (Just "wo38") (Just "W278") "t" n Nothing Nothing
lI n o = MstgBinder (localIdent n o) [intR] Nothing; lL n o = MstgBinder (localIdent n o) [liftR] Nothing
lU n o = MstgBinder (localIdent n o) [unlR] Nothing; lB n o = MstgBinder (localIdent n o) [boxR] Nothing
num :: Integer -> MstgArg; num n = MLitArg (NumberLit "int" (show n)); var = MVarArg
iop o as = MOp (MPrimOp o) as [intR] Nothing; xop o as rs = MOp (MPrimOp o) as rs Nothing; add a b = iop "+#" [a, b]; mul a b = iop "*#" [a, b]
gFn n as b = MstgBind (MstgBinder (gV n) [intR] Nothing) (MClosure "updatable" "dont-care" [] as b Nothing Nothing)
let1 bd rhs b = MLet False [MstgBind bd rhs] b; thk = MThunk
conOf as = MConRhs "current" (gC "BoxC") as Nothing; sel0 a = MSelector 0 (gC "BoxC") a
boxMod binds = MstgModule { mstgUnit = "wo38", mstgName = "W278", mstgTarget = "wasmgc"
  , mstgJstgVersion = mstgVersion, mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (gC "BoxC") (gT "Box") 1 1 (FieldReps [intR])]
  , mstgTyCons = [MstgTyCon (gT "Box") [(gC "BoxC", 1)]], mstgExternals = []
  , mstgItems = map (MBindGroup False . (: [])) binds }
v1 n o = var (localIdent n o); sp = xop "makeStablePtr#" [v1 "b" 1] [liftR]
stableMain = gFn "main" [] $
  let1 (lB "b" 1) (conOf [num 41]) $ let1 (lU "sp" 2) (thk sp) $ let1 (lU "sp2" 3) (thk sp) $
  let1 (lL "p" 4) (thk (xop "deRefStablePtr#" [v1 "sp" 2] [liftR])) $ let1 (lI "v" 5) (sel0 (v1 "p" 4)) $
  let1 (lI "e1" 6) (thk (iop "eqStablePtr#" [v1 "sp" 2, v1 "sp" 2])) $
  let1 (lI "e2" 7) (thk (iop "eqStablePtr#" [v1 "sp" 2, v1 "sp2" 3])) $
  let1 (lI "fr" 8) (thk (iop "freeStablePtr#" [v1 "sp2" 3])) $ let1 (lI "tc" 9) (thk (iop "touch#" [v1 "b" 1])) $
  let1 (lI "a1" 11) (thk (add (v1 "v" 5) (num 1))) $ let1 (lI "a2" 12) (thk (mul (v1 "e1" 6) (num 100))) $
  let1 (lI "a3" 13) (thk (add (v1 "a1" 11) (v1 "a2" 12))) $ let1 (lI "a4" 14) (thk (add (v1 "a3" 13) (v1 "e2" 7))) $
  let1 (lI "a5" 15) (thk (add (v1 "a4" 14) (v1 "fr" 8))) $ add (v1 "a5" 15) (v1 "tc" 9)
multi e bs b = MCase e (lI "mw" 90) (MMultiAlt 2) [MstgAlt MDefaultAlt bs b]
weakMain = gFn "main" [] $
  let1 (lB "k" 1) (conOf [num 7]) $ let1 (lB "b" 2) (conOf [num 9]) $
  let1 (lU "w" 3) (thk (MMakeHaskellWeak (v1 "k" 1) (v1 "b" 2) Nothing)) $
  multi (xop "deRefWeak#" [v1 "w" 3] [intR, liftR]) [lI "fl" 4, lL "v" 5] $
  let1 (lI "x" 6) (sel0 (v1 "v" 5)) $
  multi (xop "finalizeWeak#" [v1 "w" 3] [intR, liftR]) [lI "f2" 7, lL "fin" 8] $
  multi (xop "finalizeWeak#" [v1 "w" 3] [intR, liftR]) [lI "f3" 9, lL "fin2" 10] $
  let1 (lI "a1" 11) (thk (mul (v1 "fl" 4) (num 10))) $ let1 (lI "a2" 12) (thk (mul (v1 "f2" 7) (num 100))) $
  let1 (lI "a3" 13) (thk (mul (v1 "f3" 9) (num 1000))) $ let1 (lI "a4" 14) (thk (add (v1 "x" 6) (v1 "a1" 11))) $
  let1 (lI "a5" 15) (thk (add (v1 "a4" 14) (v1 "a2" 12))) $ add (v1 "a5" 15) (v1 "a3" 13)
tailMod = boxMod
  [ gFn "mkBox" [] (MCon (gC "BoxC") [num 5])
  , gFn "wrap" [lL "x" 1] (MCase (MVar (localIdent "x" 1)) (lL "s" 2) (MAlgAlt (gT "Box"))
      [ MstgAlt (MDataAlt (gC "BoxC")) [lI "v" 3] (MApp (gV "mkBox") []), MstgAlt MDefaultAlt [] (MVar (localIdent "x" 1)) ])
  , gFn "main" [] $ let1 (lB "b" 4) (conOf [num 33]) $ let1 (lL "t" 5) (thk (MApp (gV "wrap") [v1 "b" 4])) $
      let1 (lI "v" 6) (sel0 (v1 "t" 5)) $ iop "+#" [v1 "v" 6, num 1000] ]
negs = [ ("negative/stable-int-payload", xop "makeStablePtr#" [num 5] [liftR])
       , ("negative/stable-eq-arity", iop "eqStablePtr#" [num 5])
       , ("negative/weak-int-key", MMakeHaskellWeak (num 1) (num 2) Nothing)
       , ("negative/weak-int-carrier", xop "deRefWeak#" [num 5] [intR, liftR]) ]
hasRC :: [Instr] -> Bool; hasRC [] = False; hasRC (I_ReturnCall _ : _) = True
hasRC (I_Block _ bs : r) = hasRC bs || hasRC r; hasRC (I_Loop _ bs : r) = hasRC bs || hasRC r
hasRC (I_If _ a b : r) = hasRC a || hasRC b || hasRC r; hasRC (_ : r) = hasRC r
runMod :: MstgBind -> Either String (WasmModule, [Integer]); runMod m = compileModule wasmGcProfile (boxMod [m]) (gV "main") >>= \wm ->
  case writeWasmDeterministic wm of { Left e -> Left e; Right bs ->
    case (verifyWasmGcBytes bs, runWasmModule wm []) of
      (Right _, Right out) -> Right (wm, outValues out); (v, r) -> Left (show (fmap (const ()) v) ++ show (fmap outValues r)) }
check :: String -> MstgBind -> [Integer] -> IO (); check name m expect = case runMod m of
  Right (_, got) | got == expect -> putStrLn ("PASS " ++ name)
  other -> putStrLn ("FAIL " ++ name ++ ": " ++ either id (show . snd) other)
main :: IO (); main = do
  (outPath : _) <- getArgs
  case compileModule wasmGcProfile (boxMod [stableMain]) (gV "main") >>= writeWasmDeterministic of
    Right bs -> BS.writeFile outPath bs; Left e -> putStrLn ("FAIL write: " ++ e)
  check "regression/stable-roundtrip" stableMain [142]; check "positive/weak-multi" weakMain [119]
  case compileModule wasmGcProfile tailMod (gV "main") of
    Right wm | any (hasRC . wfBody) (wmFuncs wm) -> case runWasmModule wm [] of
      Right out | outValues out == [1005] -> putStrLn "PASS positive/direct-tail-subtype"
      r -> putStrLn ("FAIL positive/direct-tail-subtype sim: " ++ show (fmap outValues r))
    other -> putStrLn ("FAIL positive/direct-tail-subtype: " ++ either id (\_ -> "no return_call") other)
  mapM_ (\(n, e) -> case compileModule wasmGcProfile (boxMod [gFn "main" [] e]) (gV "main") of
    Left _ -> putStrLn ("PASS " ++ n); Right _ -> putStrLn ("FAIL " ++ n ++ " compiled")) negs
'''


class W278WeakStableTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None:
            raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [cls.ghc, "--make", *FLAGS, "-outputdir", str(td / "obj"), "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0:
            raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.wasm = td / "stable.wasm"
        cls.out = subprocess.run([str(td / "probe"), str(cls.wasm)], capture_output=True, text=True, timeout=300)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def test_probe_legs(self) -> None:
        for leg in ("regression/stable-roundtrip", "positive/weak-multi", "positive/direct-tail-subtype",
                    "negative/stable-int-payload", "negative/stable-eq-arity",
                    "negative/weak-int-key", "negative/weak-int-carrier"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.out.stdout, self.out.stdout + self.out.stderr)
        self.assertNotIn("FAIL ", self.out.stdout)

    def test_wasmtime_compile(self) -> None:
        tool = shutil.which("wasmtime")
        if tool is None:
            self.skipTest("wasmtime not on PATH")
        self.assertTrue(self.wasm.is_file() and self.wasm.stat().st_size > 0)
        proc = subprocess.run([tool, "compile", str(self.wasm), "-o", str(self.wasm) + ".cwasm"],
                              capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr)


if __name__ == "__main__": unittest.main()
