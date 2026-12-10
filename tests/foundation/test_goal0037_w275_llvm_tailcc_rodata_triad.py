#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s10b triad: deterministic tailcc/musttail + static rodata.

Regression: encodeModule emitted constant globals in caller list order, so a
permuted rodata list produced different .bc bytes; lowerCStringGlobal used
internal/unnamed-none/no-section/no-align globals and accepted invalid
UTF-8 bytes; no fastcc musttail sequence emitter existed.
Positive (+): tailcc+fastcc musttail module and private unnamed_addr
__TEXT,__cstring-sectioned globals verify under opt, clang-link, run
(100k deep tail recursion returns 42), and reversed-rodata input encodes
byte-identical .bc.
Negative (-): probe refusals for bad/overlong/surrogate UTF-8, interior
NUL, conflicting rodata names, and mismatched/vararg musttail sites;
truncated/garbage .bc fails opt. No Java compiled: cached_javac n/a.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w275-s10b"
HARNESS_HS = r'''
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm (TailSite (..), lowerCStringGlobal, lowerFastccSeq, lowerRodataGlobals, lowerTailccSeq, lowerUtf8Global, sortRodataGlobals)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
i32 :: LlvmType; i32 = TyInt 32
showE :: Show a => Either String a -> String
showE (Left e) = "REFUSED: " ++ e; showE (Right v) = "OK: " ++ show v
mkF :: String -> CallConv -> LlvmType -> [LlvmType] -> [LlvmBlock] -> LlvmFunc
mkF n cc r ps b = LlvmFunc n LExternal VDefault cc r [(t, []) | t <- ps] [] [] Nothing Nothing UANone Nothing (Just b)
ft1 :: LlvmType; ft1 = TyFun i32 [i32] False
tailFn :: LlvmFunc; fastLeaf :: LlvmFunc; fastFn :: LlvmFunc; entryFn :: LlvmFunc
tailFn = case lowerTailccSeq (TailSite True False CCTail CCTail True False i32) ft1 (ValGlobal "tailfn") [ValTmp 1] 2 of
  Right tailSeq -> mkF "tailfn" CCTail i32 [i32] [LlvmBlock "entry" [ICmp ICmpEq i32 (ValArg 0) (ValConst (ConstInt i32 0)), ICondBr (ValTmp 0) "base" "rec"], LlvmBlock "base" [IRet (Just (i32, ValConst (ConstInt i32 42)))], LlvmBlock "rec" ([IBinop BSub [] i32 (ValArg 0) (ValConst (ConstInt i32 1))] ++ tailSeq)]
  Left e -> error e
fastLeaf = mkF "fastleaf" CCFast i32 [i32] [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]]
fastFn = case lowerFastccSeq (TailSite True False CCFast CCFast True False i32) ft1 (ValGlobal "fastleaf") [ValArg 0] 0 of
  Right fastSeq -> mkF "fastfn" CCFast i32 [i32] [LlvmBlock "entry" fastSeq]
  Left e -> error e
entryFn = mkF "hs_entry" CCC i32 [] [LlvmBlock "entry" [ICall TailNone CCTail ft1 (ValGlobal "tailfn") [ValConst (ConstInt i32 100000)] [], IRet (Just (i32, ValTmp 0))]]
rodata :: [LlvmGlobal]
rodata = case lowerRodataGlobals [("str.z", [122]), ("str.hello", [104, 101, 108, 108, 111]), ("str.lam", [206, 187])] of
  Right gs -> gs; Left e -> error e
secG :: String -> [Int] -> LlvmGlobal
secG n bs = case lowerCStringGlobal n bs of { Right gl -> gl { globSection = Just "__TEXT,__cstring" }; Left e -> error e }
allGlobals :: [LlvmGlobal]
allGlobals = rodata ++ [secG "str.sec1" [65], secG "str.sec2" [66]]
mkMod :: Bool -> LlvmModule
mkMod rev = LlvmModule "arm64-apple-macosx14.0.0" "" "t" (if rev then reverse allGlobals else allGlobals) [] [tailFn, fastLeaf, fastFn, entryFn] False
probe :: IO ()
probe = do
  putStrLn ("UTF8BAD: " ++ showE (lowerUtf8Global "x" [195, 40]))
  putStrLn ("UTF8OVERLONG: " ++ showE (lowerUtf8Global "x" [192, 175]))
  putStrLn ("UTF8SURROGATE: " ++ showE (lowerUtf8Global "x" [237, 160, 128]))
  putStrLn ("UTF8NUL: " ++ showE (lowerUtf8Global "x" [65, 0]))
  putStrLn ("UTF8OK: " ++ showE (lowerUtf8Global "lam" [206, 187]))
  putStrLn ("RODATA-CONFLICT: " ++ showE (lowerRodataGlobals [("a", [65]), ("a", [66])]))
  case lowerRodataGlobals [("b", [66]), ("a", [65]), ("b", [66])] of
    Right gs -> putStrLn ("RODATA-DEDUP: " ++ show (map globName (sortRodataGlobals gs)))
    Left e -> putStrLn ("RODATA-DEDUP-REFUSED: " ++ e)
  putStrLn ("FASTBAD: " ++ showE (lowerFastccSeq (TailSite True False CCTail CCFast True False i32) ft1 (ValGlobal "fastleaf") [ValArg 0] 0))
  putStrLn ("FASTVAR: " ++ showE (lowerFastccSeq (TailSite True False CCFast CCFast True False i32) (TyFun i32 [i32] True) (ValGlobal "fastleaf") [ValArg 0] 0))
main :: IO ()
main = getArgs >>= \args -> case args of
  ["emit", out, "rev"] -> BS.writeFile out (encodeModule (mkMod True))
  ["emit", out, "fwd"] -> BS.writeFile out (encodeModule (mkMod False))
  ["probe"] -> probe
  _ -> putStrLn "usage: emit <out> fwd|rev | probe" >> exitFailure
'''
def run(a, t=600):
    return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def ghc():
    for pat in ("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc", "/nix/store/*-ghc-9.14*/bin/ghc"):
        for c in sorted(glob.glob(pat)):
            if "9.14" in run([c, "--version"], 60).stdout.decode(): return c
    c = shutil.which("ghc")
    if c and "9.14" in run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def tool(n):
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
class W275LlvmTailccRodataTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        CACHE.mkdir(parents=True, exist_ok=True); src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS)
        cls.bin = CACHE / "bin" / "harness"; obj = CACHE / "obj"; obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        if not cls.bin.is_file() or cls.bin.stat().st_mtime < max(src.stat().st_mtime, (ROOT/"native-hs/llvm/MstgToLlvm.hs").stat().st_mtime, (ROOT/"native-hs/llvm/LlvmBitcodeWriter.hs").stat().st_mtime):
            w = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
            p = run([ghc(), "--make", "-O0", *w, "-threaded", "-rtsopts", "-package", "base", "-package", "bytestring",
                     "-package", "containers", "-inative-hs/llvm", "-main-is", "Main", str(src), "-outputdir", str(obj), "-o", str(cls.bin)], 900)
            assert p.returncode == 0, p.stdout.decode(errors="ignore")[-3000:]
        cls.work = Path(tempfile.mkdtemp(prefix="w275-s10b-"))
        cls.bc = cls.work / "mod.bc"; cls.bc2 = cls.work / "mod-rev.bc"
        for out, mode in ((cls.bc, "fwd"), (cls.bc2, "rev")):
            p = run([str(cls.bin), "emit", str(out), mode], 120); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_permuted_rodata_byte_identical_and_shape(self):
        self.assertEqual(self.bc.read_bytes(), self.bc2.read_bytes(), "permuted rodata must encode identical .bc")
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        ir = run([tool("llvm-dis"), str(self.bc), "-o", "-"], 120).stdout.decode()
        for needle in ("musttail call tailcc", "musttail call fastcc", "private unnamed_addr constant",
                       "__TEXT,__cstring", 'c"hello\\00"', "define tailcc", "define fastcc"):
            self.assertIn(needle, ir)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_link_run(self):
        for argv in ([tool("opt"), "-passes=verify", "-disable-output"], [tool("llvm-bcanalyzer")]):
            p = run([*argv, str(self.bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        clang = shutil.which("clang") or self.skipTest("no clang")
        (self.work / "shim.c").write_text("extern int hs_entry(void);\nint main(void){return hs_entry();}\n")
        exe = self.work / "run"
        p = run([clang, "-O0", "-w", str(self.bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        self.assertEqual(run([str(exe)], 60).returncode, 42, "100k tailcc recursion must return 42 framelessly")
    def test_negative_refusals(self):
        p = run([str(self.bin), "probe"], 120).stdout.decode()
        for needle in ("UTF8BAD: REFUSED", "UTF8OVERLONG: REFUSED", "UTF8SURROGATE: REFUSED", "UTF8NUL: REFUSED",
                       "UTF8OK: OK", "RODATA-CONFLICT: REFUSED", 'RODATA-DEDUP: ["a","b"]',
                       "FASTBAD: REFUSED", "fastcc caller", "FASTVAR: REFUSED", "variadic"):
            self.assertIn(needle, p)
        bad = self.work / "bad.bc"; bad.write_bytes(self.bc.read_bytes()[:64])
        self.assertNotEqual(run([tool("opt"), "-passes=verify", "-disable-output", str(bad)], 60).returncode, 0)
        bad.write_bytes(b"not bitcode"); self.assertNotEqual(run([tool("opt"), "-passes=verify", "-disable-output", str(bad)], 60).returncode, 0)
if __name__ == "__main__":
    unittest.main()
