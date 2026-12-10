#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s6c triad: WasmGC exceptions + signed ByteArray# indexing.
Regression: the AST/writer/verifier had no throw/try_table/tag support at
all (opcodes refused, no tag section), and the signed Int8 byte-array
lanes (indexInt8Array#/readInt8Array#/writeInt8Array# plus the int8ToInt#/
intToInt8# conversions real .hs code needs) hit unsupported primop.
Positive (+): an AST try_table module (tag (i32)->(), throw 41+1) verifies,
wasmtime-compiles (-W exceptions=y) and returns 42; a real .hs program
writing -1 via writeInt8Array# and reading it back signed via both
readInt8Array# and frozen indexInt8Array# prints -2 under wasmtime,
matching native GHC. Negative (-): dangling throw tag, catch label type
mismatch, truncated/garbage binaries all fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w271-s6c"; WASMGC = ROOT / "native-hs/wasmgc"
SAMPLE_HS = '''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts (Int(..), State#, RealWorld, runRW#)
import GHC.Prim (Int#, (+#), intToInt8#, int8ToInt#, newByteArray#, writeInt8Array#, readInt8Array#, indexInt8Array#, unsafeFreezeByteArray#)
go :: State# RealWorld -> Int#
go s = case newByteArray# 4# s of
  (# s1, arr# #) -> case writeInt8Array# arr# 1# (intToInt8# (-1#)) s1 of
    s2 -> case readInt8Array# arr# 1# s2 of
      (# s3, v8# #) -> case unsafeFreezeByteArray# arr# s3 of
        (# _, ba# #) -> int8ToInt# (indexInt8Array# ba# 1#) +# int8ToInt# v8#
main :: IO ()
main = print (I# (runRW# go))
'''
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import WasmGcAst
import WasmGcBinaryWriter (writeWasmBuilderB3, writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
tyRes :: RecGroup; tyRes = RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))]
tyTag :: RecGroup; tyTag = RecGroup [SubType True [] (CT_Func (FuncType [VT_I32] []))]
throwBody :: [Instr]; throwBody = [I_I32Const 41, I_I32Const 1, I_I32Add, I_Throw 0]
exnMod :: WasmModule; exnMod = WasmModule { wmTypes = [tyRes, tyTag], wmImports = [], wmFuncs = [WasmFunc 0 [] [I_Block (BT_Val VT_I32) [I_TryTable (BT_Val VT_I32) [CatchTag 0 1] throwBody]] "main"], wmGlobals = [], wmExports = [ExpFunc "main" 0], wmStart = Nothing, wmElems = [], wmMems = [], wmTags = [WasmTag 1] }
badTagMod :: WasmModule; badTagMod = exnMod { wmTags = [], wmFuncs = [WasmFunc 0 [] [I_Throw 3] "main"] }
badCatchMod :: WasmModule; badCatchMod = exnMod { wmFuncs = [WasmFunc 0 [] [I_Block BT_Empty [I_TryTable (BT_Val VT_I32) [CatchTag 0 1] throwBody], I_I32Const 0] "main"] }
showRes :: Either String BS.ByteString -> IO (); showRes r = case r of { Left e -> putStrLn ("REFUSED: " ++ e); Right bs -> putStrLn ("ACCEPTED len=" ++ show (BS.length bs)) }
main :: IO (); main = do
  (mode : rest) <- getArgs
  case (mode, rest) of
    ("exn", [out]) -> case writeWasmEither exnMod of
      Left e -> failWith ("EXN-REFUSED: " ++ e)
      Right bs -> do BS.writeFile out bs; putStrLn ("EXN-WROTE eq=" ++ show (writeWasmBuilderB3 exnMod == Right bs) ++ " len=" ++ show (BS.length bs))
    ("badtag", []) -> showRes (writeWasmEither badTagMod)
    ("badcatch", []) -> showRes (writeWasmEither badCatchMod)
    ("verify", [p]) -> do bs <- BS.readFile p; case verifyWasmGcBytes bs of { Right _ -> putStrLn "VERIFY-OK"; Left e -> putStrLn e >> exitFailure }
    _ -> failWith "usage: exn|badtag|badcatch|verify"
'''
def run(a, t=900): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def pinned_ghc():
    cands = [os.environ["PINNED_GHC"]] if "PINNED_GHC" in os.environ else []
    cands += sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14*/bin/ghc")) + [shutil.which("ghc") or ""]
    for c in cands:
        if c and Path(c).is_file() and "9.14" in run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    for c in sorted(glob.glob("/nix/store/*wasmtime*/bin/wasmtime")): return c
    raise unittest.SkipTest("no wasmtime")
def build(ghc, name, srcs, incs, pkgs):
    out = CACHE / "bin" / name; obj = CACHE / "obj" / name; out.parent.mkdir(parents=True, exist_ok=True); obj.mkdir(parents=True, exist_ok=True)
    if out.is_file() and out.stat().st_mtime >= max((ROOT / s).stat().st_mtime if not Path(s).is_absolute() else Path(s).stat().st_mtime for s in srcs): return out
    p = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"] + [x for q in pkgs for x in ("-package", q)] + [f"-i{ROOT / d}" for d in incs] + ["-main-is", "Main"] + srcs + ["-outputdir", str(obj), "-o", str(out)], 1800)
    assert p.returncode == 0, f"build {name}:\n{p.stdout.decode()[-3000:]}"; return out
class W271WasmgcExnBytearrayTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); CACHE.mkdir(parents=True, exist_ok=True)
        hsrc = CACHE / "Harness.hs"; hsrc.write_text(HARNESS_HS)
        cls.harness = build(cls.ghc, "exn-harness", [str(hsrc)], ["native-hs/wasmgc"], ["base", "bytestring", "containers"])
        cls.driver = build(cls.ghc, "ghc-stg-multitarget", [str(ROOT / "native-hs/mstg/StgMultiTargetDriver.hs")], ["native-hs/mstg", "native-hs/clr", "native-hs/codegen", "native-hs/jstg", "native-hs/llvm", "native-hs/wasmgc", "native-hs/declscc", "frontend/src"], ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"])
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s6c-")); cls.exn = cls.tmp / "exn.wasm"
        p = run([str(cls.harness), "exn", str(cls.exn)], 120); assert p.returncode == 0, p.stdout.decode(); cls.exn_out = p.stdout.decode()
        d = cls.tmp / "ba"; d.mkdir(); (d / "T.hs").write_text(SAMPLE_HS); cls.ba_dir = d
        lib = run([cls.ghc, "--print-libdir"], 60).stdout.decode().strip()
        p = run([str(cls.driver), "--ghc-libdir", lib, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(d / "prog.wasm"), "-no-link", str(d / "T.hs")], 600)
        assert p.returncode == 0, p.stdout.decode()[-2000:]; cls.ba_wasm = d / "prog.wasm"
        nb = run([cls.ghc, "-O0", "-main-is", "T", str(d / "T.hs"), "-o", str(d / "native"), "-outputdir", str(d / "obj")], 600)
        assert nb.returncode == 0, nb.stdout.decode()[-2000:]
    def test_regression_exn_bytearray_compile(self):
        self.assertIn("EXN-WROTE eq=True", self.exn_out); self.assertTrue(self.exn.read_bytes().startswith(b"\x00asm"))
        for f, needles in (("WasmGcAst.hs", ("I_Throw", "I_TryTable", "CatchTag", "secTag", "wmTags", "HT_Exn")), ("WasmGcBinaryWriter.hs", ("encCatch", "encTag", "I_Throw")), ("WasmGcVerifier.hs", ("tagAt", "catch label type mismatch", "pTag")), ("MstgToWasmGc.hs", ("indexInt8Array#", "readInt8Array#", "writeInt8Array#", "int8ToInt#", "I_ArrayGetS"))):
            src = (WASMGC / f).read_text()
            for n in needles: self.assertIn(n, src, f"{f} missing {n}")
        v = run([str(self.harness), "verify", str(self.exn)], 120); self.assertEqual((v.returncode, v.stdout.decode().strip()), (0, "VERIFY-OK"))
        c = run([self.wm, "compile", "-W", "exceptions=y,gc=y,function-references=y,tail-call=y", "-o", str(self.tmp / "exn.cwasm"), str(self.exn)], 300)
        self.assertEqual(c.returncode, 0, c.stdout.decode()[-1500:])
        c2 = run([self.wm, "compile", "-W", "gc=y,function-references=y,tail-call=y", "-o", str(self.ba_dir / "prog.cwasm"), str(self.ba_wasm)], 300)
        self.assertEqual(c2.returncode, 0, c2.stdout.decode()[-1500:])
    def test_positive_wasmtime_execution_parity(self):
        def run2(a, t=120): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=t, cwd=str(ROOT))
        r = run2([self.wm, "run", "-W", "exceptions=y,gc=y,function-references=y,tail-call=y", "--invoke", "main", str(self.exn)])
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), (r.stdout + r.stderr).decode()[-1000:])
        nat = run([str(self.ba_dir / "native")], 60); self.assertEqual((nat.returncode, nat.stdout), (0, b"-2\n"), nat.stdout.decode())
        r2 = run2([self.wm, "run", "-W", "gc=y,function-references=y,tail-call=y", "--invoke", "main", str(self.ba_wasm)])
        self.assertEqual((r2.returncode, r2.stdout), (0, b"-2\n0\n"), (r2.stdout + r2.stderr).decode()[-1000:])
    def test_negative_fail_closed(self):
        p = run([str(self.harness), "badtag"], 120).stdout.decode(); self.assertIn("REFUSED:", p); self.assertIn("tag index out of range", p)
        p = run([str(self.harness), "badcatch"], 120).stdout.decode(); self.assertIn("REFUSED:", p); self.assertIn("catch label type mismatch", p)
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(self.exn.read_bytes()[: len(self.exn.read_bytes()) // 2])
        self.assertNotEqual(run([str(self.harness), "verify", str(trunc)], 120).returncode, 0)
        for name, data in (("trunc", trunc.read_bytes()), ("garbage", b"not a wasm module")):
            bad = self.tmp / f"bad-{name}.wasm"; bad.write_bytes(data)
            self.assertNotEqual(run([self.wm, "compile", "-W", "exceptions=y,gc=y", "-o", str(self.tmp / "bad.cwasm"), str(bad)], 120).returncode, 0)
        sim = run([str(self.harness), "verify", str(self.ba_wasm)], 120); self.assertEqual(sim.returncode, 0, sim.stdout.decode()[-1000:])
if __name__ == "__main__": unittest.main()
