#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s9a triad (INV-QUAL-007): WasmGC static C host FFI imports.
Regression: MForeignStatic "ccall" refused before this slice.
(+): safe ccall int->int imports as env.host_add_one (i64)->i64; unsafe
ccall double+addr->double dedupes one env.host_mix import; unsafe void
ccall strips trailing realWorld# state token; verifier+bytes checked.
(-): dynamic ccall, varargs/bad/empty label, non-function, bad safety,
unknown conv (capi), lifted lane, multi-value result, conflicting sigs
for one label all refuse. Bytes pass wasmtime compile."""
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
import WasmGcAst (FuncType (..), HeapType (..), RefType (..), ValType (..), WasmImport (..), WasmModule (..))
import WasmGcBinaryWriter (writeWasmDeterministic)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
intR = MstgRep "int"; dblR = MstgRep "double"; addrR = MstgRep "addr"; liftR = MstgRep "lifted"
gV n = MstgIdent (Just "wo37") (Just "W280") "v" n Nothing Nothing
lR n o r = MstgBinder (localIdent n o) [r] Nothing
num :: Integer -> MstgArg; num n = MLitArg (NumberLit "int" (show n)); var = MVarArg
stateV = MstgIdent (Just "ghc-prim") (Just "GHC.Prim") "v" "realWorld#" Nothing Nothing
extT = VT_Ref (RefType True HT_Extern)
ccall sf lbl fun args res = MOp (MForeignStatic "ccall" sf lbl fun) args res Nothing
gFnRes n res args body = MstgBind (MstgBinder (gV n) [intR] Nothing) (MClosure "updatable" "dont-care" [] args body (Just res) Nothing)
modOf binds = MstgModule { mstgUnit = "wo37", mstgName = "W280", mstgTarget = "wasmgc", mstgJstgVersion = mstgVersion, mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = [], mstgItems = map (MBindGroup False . (: [])) binds }
regMain = gFnRes "main" [intR] [] (ccall "safe" "host_add_one" True [num 41] [intR])
mixMain = gFnRes "main" [dblR] [lR "a1" 1 dblR, lR "a2" 2 addrR]
  (ccall "unsafe" "host_mix" True [var (localIdent "a1" 1), var (localIdent "a2" 2)] [dblR])
mixDead = gFnRes "dead" [dblR] [lR "a1" 1 dblR, lR "a2" 2 addrR]
  (ccall "unsafe" "host_mix" True [var (localIdent "a1" 1), var (localIdent "a2" 2)] [dblR])
voidMain = gFnRes "main" [] [] (ccall "unsafe" "host_poke" True [num 7, var stateV] [])
negDyn = MOp (MForeignDynamic "ccall" "safe") [num 1] [intR] Nothing
negs = [("negative/dynamic-ccall", negDyn)
  , ("negative/varargs-label", ccall "unsafe" "host_log..." True [num 1] [intR])
  , ("negative/bad-label", ccall "safe" "9bad" True [num 1] [intR])
  , ("negative/empty-label", ccall "safe" "" True [num 1] [intR])
  , ("negative/non-function", ccall "safe" "host_data" False [num 1] [intR])
  , ("negative/bad-safety", ccall "turbo" "host_f" True [num 1] [intR])
  , ("negative/conv-capi", MOp (MForeignStatic "capi" "safe" "host_f" True) [num 1] [intR] Nothing)
  , ("negative/multi-value", ccall "safe" "host_f" True [num 1] [intR, intR])
  , ("negative/lifted-result", ccall "safe" "host_f" True [num 1] [liftR])]
conflictMod = [gFnRes "main" [intR] [] (ccall "safe" "host_f" True [num 1] [intR])
  , gFnRes "dead" [intR] [lR "a1" 1 dblR] (ccall "safe" "host_f" True [var (localIdent "a1" 1)] [intR])]
liftArgMod = gFnRes "main" [intR] [lR "a1" 1 liftR] (ccall "safe" "host_f" True [var (localIdent "a1" 1)] [intR])
importsOf binds = case compileModule wasmGcProfile (modOf binds) (gV "main") of
  Left e -> Left e; Right wm -> case (verifyWasmModule wm, writeWasmDeterministic wm) of
    (Right _, Right bs) -> case verifyWasmGcBytes bs of { Right _ -> Right (wmImports wm); Left e -> Left e }
    (Left e, _) -> Left e; (_, Left e) -> Left e
check name binds expect = case importsOf binds of
  Right got | got == expect -> putStrLn ("PASS " ++ name)
  other -> putStrLn ("FAIL " ++ name ++ ": " ++ either id show other)
refuse name binds = case importsOf binds of
  Left _ -> putStrLn ("PASS " ++ name); Right got -> putStrLn ("FAIL " ++ name ++ ": compiled " ++ show got)
main = do
  (outPath : _) <- getArgs
  case compileModule wasmGcProfile (modOf [regMain]) (gV "main") >>= writeWasmDeterministic of
    Right bs -> BS.writeFile outPath bs; Left e -> putStrLn ("FAIL write: " ++ e)
  check "regression/ccall-safe-int" [regMain] [WasmImport "env" "host_add_one" (FuncType [VT_I64] [VT_I64])]
  check "positive/ccall-unsafe-mix-dedup" [mixMain, mixDead] [WasmImport "env" "host_mix" (FuncType [VT_F64, extT] [VT_F64])]
  check "positive/ccall-void-state-token" [voidMain] [WasmImport "env" "host_poke" (FuncType [VT_I64] [])]
  mapM_ (\(n, e) -> refuse n [gFnRes "main" [intR] [] e]) negs
  refuse "negative/lifted-arg" [liftArgMod]; refuse "negative/conflicting-sigs" conflictMod
'''
class W280CffiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [cls.ghc, "--make", *FLAGS, "-outputdir", str(td / "obj"), "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0: raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.wasm = td / "ccall.wasm"
        cls.out = subprocess.run([str(td / "probe"), str(cls.wasm)], capture_output=True, text=True, timeout=300)
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()
    def test_probe_legs(self) -> None:
        legs = ("regression/ccall-safe-int", "positive/ccall-unsafe-mix-dedup", "positive/ccall-void-state-token",
                "negative/dynamic-ccall", "negative/varargs-label", "negative/bad-label", "negative/empty-label",
                "negative/non-function", "negative/bad-safety", "negative/conv-capi", "negative/multi-value",
                "negative/lifted-result", "negative/lifted-arg", "negative/conflicting-sigs")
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
