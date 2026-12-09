# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w268-07 triad: Float#/Double#, Int64#/Word64#, musttail parity.
Regression: fadd on i32 and a musttail call missing its carrying ret encoded
cleanly pre-fix; MstgToLlvm.auditFloatWideTail refuses both at encode time.
Positive (+): real .hs -> StgToMstg -> MstgToLlvmBitcode -> .bc passes
llvm-bcanalyzer + opt -passes=verify, clang-links, stdout matches native GHC.
Negative (-): writer refusals; truncated/garbage .bc fails tools; bad .mstg fails.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w268-07"
SAMPLE_HS = '''{-# LANGUAGE MagicHash #-}
module Sample (main, dv, fv, iv, wv, loopN) where
import GHC.Exts (Int(..))
import GHC.Prim (Double#, Float#, Int64#, Word64#, plusInt64#, timesInt64#, int64ToInt#, plusWord64#, timesWord64#, word64ToInt64#, int64ToWord64#, intToInt64#, double2Int#, float2Int#, int2Double#, int2Float#, (+##), (-##), (*##), (/##), plusFloat#, timesFloat#, negateFloat#)
loopN :: Int -> Int -> Int
loopN 0 acc = acc
loopN n acc = loopN (n - 1) (acc + n)
df :: Int -> Int; df (I# k) = I# (double2Int# (((int2Double# k +## 2.25##) *## 4.0## -## 1.0##) /## 2.0##))
ff :: Int -> Int; ff (I# k) = I# (float2Int# (plusFloat# (timesFloat# (int2Float# k) 2.5#) (negateFloat# (int2Float# k))))
ig :: Int -> Int; ig (I# k) = I# (int64ToInt# (plusInt64# (timesInt64# (intToInt64# 1000000#) (intToInt64# 3000#)) (intToInt64# k)))
wg :: Int -> Int; wg (I# k) = I# (int64ToInt# (word64ToInt64# (plusWord64# (timesWord64# (int64ToWord64# (intToInt64# 123456789#)) (int64ToWord64# (intToInt64# 9#))) (int64ToWord64# (intToInt64# k)))))
dv :: Int; dv = df (loopN 10 0 - 55)
fv :: Int; fv = ff (loopN 4 0 - 8)
iv :: Int; iv = ig (loopN 5 0 - 14)
wv :: Int; wv = wg (loopN 3 0 - 5)
main :: IO (); main = do print dv; print fv; print iv; print wv; print (loopN 100 0)'''
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (TailSite(..), classifyTail, floatPrimopByName, lowerFloatBinop, lowerMustTailSeq, lowerWideBinop, widePrimopByName)
import MstgToLlvmBitcode (lowerDocWith, stripDeadMetadataBinds)
import System.Environment (getArgs)
import System.Exit (exitFailure)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
renameEntry :: LlvmModule -> LlvmModule
renameEntry m@LlvmModule{modFuncs = fs} = m{modFuncs = map ren fs}
  where ren f = if funName f == "main" then f{funName = "hs_entry"} else f
low :: Bool -> FilePath -> FilePath -> IO ()
low ren inp outp = do
  mm <- (either failWith pure . thawText) =<< BS.readFile inp
  doc <- either failWith pure (toJstgDoc mm)
  case stripDeadMetadataBinds [doc] of
    [doc'] -> either failWith (\m -> BS.writeFile outp (encodeModule (if ren then renameEntry m else m)) >> putStrLn "BC-WROTE") (lowerDocWith Nothing doc')
    _ -> failWith "STRIP-LEFT"
i32 :: LlvmType; i32 = TyInt 32
mkF :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n ps r b = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: String -> [LlvmFunc] -> LlvmModule; mkM nm fs = LlvmModule "arm64-apple-macosx14.0.0" "" nm [] [] fs False
badFloatMod, badTailMod, goodTailMod :: LlvmModule
badFloatMod = mkM "t" [mkF "f" [(i32, [])] i32 [LlvmBlock "entry" [IBinop BFAdd [] i32 (ValArg 0) (ValConst (ConstInt i32 1)), IRet (Just (i32, ValTmp 0))]]]
badTailMod = mkM "t" [mkF "f" [(i32, [])] i32 [LlvmBlock "entry" [ICall TailMustTail CCC (TyFun i32 [i32] False) (ValGlobal "g") [ValArg 0] [], IBinop BAdd [] i32 (ValTmp 0) (ValConst (ConstInt i32 1)), IRet (Just (i32, ValTmp 1))]], mkF "g" [(i32, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]]]
goodTailMod = mkM "t" [mkF "f" [(i32, [])] i32 [LlvmBlock "entry" [ICall TailMustTail CCC (TyFun i32 [i32] False) (ValGlobal "g") [ValArg 0] [], IRet (Just (i32, ValTmp 0))]], mkF "g" [(i32, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]]]
probeBad :: String -> LlvmModule -> IO ()
probeBad name m = do { r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int); case r of { Left e -> putStrLn (name ++ "-REFUSED: " ++ show e); Right n -> putStrLn (name ++ "-ACCEPTED len=" ++ show n) } }
goodSite :: TailSite; goodSite = TailSite True False CCC CCC True False i32
probeEmit :: IO ()
probeEmit = do
  putStrLn ("FP: " ++ show (floatPrimopByName "+##") ++ " / " ++ show (floatPrimopByName "plusFloat#"))
  putStrLn ("WP: " ++ show (widePrimopByName "plusWord64#") ++ " / " ++ show (widePrimopByName "bogus#"))
  case lowerFloatBinop BFAdd i32 (ValArg 0) (ValArg 1) of { Left e -> putStrLn ("FLOATBAD-REFUSED: " ++ e); Right i -> putStrLn ("FLOATBAD-ACCEPTED: " ++ show i) }
  case lowerWideBinop BFAdd (ValArg 0) (ValArg 1) of { Left e -> putStrLn ("WADEBAD-REFUSED: " ++ e); Right i -> putStrLn ("WADEBAD-ACCEPTED: " ++ show i) }
  putStrLn ("TAILCLASS: " ++ show (classifyTail goodSite))
  case lowerMustTailSeq goodSite (TyFun i32 [i32] False) (ValGlobal "g") [ValArg 0] 0 of { Left e -> putStrLn ("MUSTTAIL-REFUSED: " ++ e); Right insts -> putStrLn ("MUSTTAIL-OK " ++ show (length insts) ++ " " ++ show insts) }
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["badfloat"] -> probeBad "FLOAT" badFloatMod
    ["badtail"] -> probeBad "TAIL" badTailMod
    ["goodtail"] -> do probeBad "GOODTAIL" goodTailMod; probeEmit
    _ -> failWith "usage: low|lowexec|badfloat|badtail|goodtail"'''
SHIM_C = 'extern int hs_entry(int, char **);\nint main(int argc, char **argv) { return hs_entry(argc, argv); }\n'
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build(k: str, argv: list[str]) -> Path:
    if k not in _BUILT:
        obj = CACHE / "obj" if k == "low" else CACHE / "obj" / "prod"; obj.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(obj), "-o", str(out)])
        assert p.returncode == 0, f"build {k} failed:\n{p.stdout.decode()[-3000:]}"
        _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True); src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS)
    prod = _build("stg-to-mstg", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")])
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W268LlvmFloatTailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w268-07-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_lane_and_tail_refusals(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("fadd double", "fmul float", "fneg float", "i64", "$wloopN"): self.assertIn(needle, ir)
        self.assertTrue("musttail call" in ir or "tail call" in ir, "no tail call in IR")
        p = _run([str(self.low), "badfloat"], 120).stdout.decode()
        self.assertIn("FLOAT-REFUSED", p); self.assertIn("float binop BFAdd on non-float type: TyInt 32", p)
        p = _run([str(self.low), "badtail"], 120).stdout.decode()
        self.assertIn("TAIL-REFUSED", p); self.assertIn("musttail call not followed by carrying ret", p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        p = _run([str(self.low), "goodtail"], 120).stdout.decode()
        for needle in ("GOODTAIL-ACCEPTED", "MUSTTAIL-OK 2", "Just (TyDouble,FpBinop BFAdd)", "Just (WBinop BAdd)", "FLOATBAD-REFUSED", "TAILCLASS: TailMustTail"): self.assertIn(needle, p)
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"4\n3\n3000000001\n1111111102\n5050\n")
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0)
        p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        clang = shutil.which("clang") or self.skipTest("no clang")
        p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
