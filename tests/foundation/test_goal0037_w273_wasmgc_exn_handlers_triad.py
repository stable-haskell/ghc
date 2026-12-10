# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w273-s6d triad: nested catch#/throw# unwinding via wasmtime.

Regression: WasmGcBinaryWriter/WasmGcVerifier swapped catch_ref/
catch_all kind bytes (0x02/0x01) vs engines (catch_ref=0x01,
catch_all=0x02, per wasm-tools parse) and counted catch labels with
the try_table itself as innermost (engines exclude it), so nested
handlers emitted through writeWasmEither mis-parsed/mis-unwound in
wasmtime. Positive (+): inner-tag catch, outer-tag unwind, catch_all
and catch_ref nested handlers execute in wasmtime exactly.
Negative (-): verifier/checkTryTable refusals; truncated wasm refused.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w273-s6d"
HARNESS_HS = r'''
module Main (main) where
import Data.Either (isRight)
import Data.Word (Word32)
import qualified Data.ByteString as BS
import WasmGcAst
import WasmGcBinaryWriter (writeWasmEither)
import qualified WasmGcExnDispatch as D
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
import System.Environment (getArgs)
import System.Exit (exitFailure)
btI32 :: BlockType; btI32 = BT_Val VT_I32
nested :: Integer -> Word32 -> [Instr]
nested n t = [I_Block btI32 [I_TryTable btI32 [CatchTag 1 0] [I_Block btI32 [I_TryTable btI32 [CatchTag 0 0] [I_I32Const n, I_Throw t]]]]]
fAll :: [Instr]
fAll = [I_Block btI32 [I_Block BT_Empty [I_TryTable BT_Empty [CatchAll 0] [I_TryTable BT_Empty [CatchTag 0 2] [I_I32Const 42, I_Throw 1]]], I_I32Const 55]]
fRef :: [Instr]
fRef = [I_Block (BT_Type 2) [I_TryTable (BT_Type 2) [CatchTagRef 0 0] [I_I32Const 77, I_Throw 0, I_I32Const 88, I_RefNull HT_Exn]], I_Drop]
mkFunc :: String -> [Instr] -> WasmFunc; mkFunc n b = WasmFunc 0 [] b n
goodModule :: WasmModule
goodModule = WasmModule
  [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))], RecGroup [SubType True [] (CT_Func (FuncType [VT_I32] []))], RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32, VT_Ref (RefType True HT_Exn)]))]]
  [] [mkFunc "inner" (nested 7 0), mkFunc "outer" (nested 42 1), mkFunc "all" fAll, mkFunc "catchref" fRef]
  [] [ExpFunc "inner" 0, ExpFunc "outer" 1, ExpFunc "all" 2, ExpFunc "catchref" 3] Nothing [] [] [WasmTag 1, WasmTag 1]
badModule :: WasmModule
badModule = goodModule {wmFuncs = [mkFunc "bad" [I_Block btI32 [I_TryTable btI32 [CatchTag 0 9] [I_I32Const 1, I_Throw 0]]]], wmExports = [ExpFunc "bad" 0]}
probe :: IO ()
probe = do
  putStrLn ("GOODVERIFY: " ++ show (isRight (verifyWasmModule goodModule)))
  putStrLn ("BADLAB: " ++ show (verifyWasmModule badModule))
  putStrLn ("BADWRITE: " ++ either (const "Left") (const "Right") (writeWasmEither badModule))
  case writeWasmEither goodModule of
    Left e -> putStrLn ("GOODWRITE: Left " ++ e)
    Right bs -> putStrLn ("GOODWRITE: Right " ++ show (isRight (verifyWasmGcBytes bs)))
  putStrLn ("EMPTY: " ++ show (D.checkTryTable 3 2 4 (D.TryTable D.TryNoResult [])))
  putStrLn ("BADTAG: " ++ show (D.checkTryTable 3 2 4 (D.TryTable D.TryNoResult [D.CatchTag 9 0])))
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["emit", o] -> either (\e -> putStrLn e >> exitFailure) (BS.writeFile o) (writeWasmEither goodModule)
    ["probe"] -> probe
    _ -> exitFailure
'''
def _run(a, t=300, env=None):
    return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT), env=env)
def _ghc():
    c = shutil.which("ghc")
    if c and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    hits = sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc"))
    if hits: return hits[0]
    raise unittest.SkipTest("no pinned GHC 9.14")
def _wasmtime():
    c = shutil.which("wasmtime")
    if c: return c
    hits = sorted(glob.glob("/nix/store/*-wasmtime-*/bin/wasmtime"))
    if hits: return hits[0]
    raise unittest.SkipTest("no wasmtime")
_BUILT = None
def _harness():
    global _BUILT
    if _BUILT is None:
        CACHE.mkdir(parents=True, exist_ok=True); (CACHE / "obj").mkdir(exist_ok=True); (CACHE / "bin").mkdir(exist_ok=True)
        src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS); out = CACHE / "bin" / "harness"
        env = dict(os.environ); env["CABAL_JOBS"] = "2"; env["GHC_NUM_THREADS"] = "2"
        p = _run([_ghc(), "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-inative-hs/wasmgc", "-main-is", "Main", "-outputdir", str(CACHE / "obj"), "-o", str(out), str(src)], 600, env)
        assert p.returncode == 0, p.stdout.decode()[-3000:]; _BUILT = str(out)
    return _BUILT
class W273WasmgcExnHandlersTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.bin = _harness(); cls.wm = _wasmtime(); cls.work = Path(tempfile.mkdtemp(prefix="w273-s6d-")); cls.wasm = cls.work / "nested.wasm"
        p = _run([cls.bin, "emit", str(cls.wasm)], 120); assert p.returncode == 0, p.stdout.decode()
    def _invoke(self, fn):
        p = _run([self.wm, "run", "--invoke", fn, str(self.wasm)], 120); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); return p.stdout.decode().strip().splitlines()[-1]
    def test_regression_nested_catchall_unwinds_in_wasmtime(self):
        self.assertEqual(self._invoke("all"), "55")
        self.assertIn(bytes([0x1F, 0x40, 0x01, 0x02, 0x00]), self.wasm.read_bytes())
    def test_positive_inner_outer_and_allref(self):
        self.assertEqual(self._invoke("inner"), "7"); self.assertEqual(self._invoke("outer"), "42"); self.assertEqual(self._invoke("catchref"), "77")
        out = _run([self.bin, "probe"], 120).stdout.decode()
        for n in ("GOODVERIFY: True", "GOODWRITE: Right True"):
            self.assertIn(n, out)
    def test_negative_refusals(self):
        out = _run([self.bin, "probe"], 120).stdout.decode()
        for n in ("BADLAB: Left \"verify-wasmgc: in bad: unknown label 9\"", "BADWRITE: Left", "EMPTY: Left \"exn-dispatch: unbalanced try_table: no catch clauses\"", "BADTAG: Left \"exn-dispatch: catch tag index out of range\""):
            self.assertIn(n, out)
        bad = self.work / "trunc.wasm"; bad.write_bytes(self.wasm.read_bytes()[:40])
        self.assertNotEqual(_run([self.wm, "run", "--invoke", "inner", str(bad)], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
