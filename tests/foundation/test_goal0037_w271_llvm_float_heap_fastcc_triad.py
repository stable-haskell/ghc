# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w271-s10b triad: Double#/Float#, heap closures, fastcc/tailcc.
Regression: float conversions had no lane-checked emitter (sitofp to i32
encoded cleanly), heap-closure alloc had no validated spec emitter, and a
musttail tailcc call from a fastcc caller was not refused by the W271 audit.
Positive (+): real .hs -> StgToMstg -> MstgToLlvmBitcode -> .bc passes
opt -passes=verify, clang-links and runs; stdout matches native GHC.
Negative (-): lane/spec/convention refusals; truncated/garbage .bc fails tools.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w271-s10b"
SAMPLE_HS = '''{-# LANGUAGE MagicHash #-}
module Sample (main, loopD, loopF, shiftD, shiftF, applyD, applyF) where
import GHC.Exts (Int(..))
import GHC.Prim (Double#, Float#, Int#, int2Double#, int2Float#, double2Int#, float2Int#, (+##), (*##), plusFloat#, timesFloat#)
unboxI :: Int -> Int#; unboxI (I# k#) = k#
loopD :: Int -> Double# -> Double#
loopD 0 acc# = acc#
loopD n acc# = loopD (n - 1) (acc# +## (int2Double# (unboxI n) *## 0.5##))
loopF :: Int -> Float# -> Float#
loopF 0 acc# = acc#
loopF n acc# = loopF (n - 1) (plusFloat# acc# (timesFloat# (int2Float# (unboxI n)) 1.5#))
shiftD :: Double# -> Double# -> Double#; shiftD b# x# = x# +## b#
shiftF :: Float# -> Float# -> Float#; shiftF b# x# = plusFloat# x# b#
applyD :: (Double# -> Double#) -> Double# -> Double#; applyD f x# = f x#
applyF :: (Float# -> Float#) -> Float# -> Float#; applyF f x# = f x#
dv :: Int; dv = I# (double2Int# (loopD 200000 0.0##))
fv :: Int; fv = I# (float2Int# (loopF 1000 0.0#))
cd :: Int; cd = I# (double2Int# (applyD (shiftD 2.25##) 10.5##))
cf :: Int; cf = I# (float2Int# (applyF (shiftF 1.5#) 10.0#))
dd :: Int; dd = I# (double2Int# (shiftD 2.25## 10.5##))
main :: IO (); main = do print dv; print fv; print cd; print cf; print dd'''
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (FloatConv(..), HeapClosureSpec(..), TailSite(..), auditFloatHeapClosureCc, classifyTail, closureAllocSize, floatConvByName, lowerFloatConv, lowerHeapClosureAlloc, lowerHeapClosureSeq, lowerTailccSeq, validateHeapClosure)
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
  case stripDeadMetadataBinds [doc] of { [doc'] -> either failWith (\m -> BS.writeFile outp (encodeModule (if ren then renameEntry m else m)) >> putStrLn "BC-WROTE") (lowerDocWith Nothing doc'); _ -> failWith "STRIP-LEFT" }
i32, i64 :: LlvmType; i32 = TyInt 32; i64 = TyInt 64
mkF :: String -> CallConv -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n cc ps r b = LlvmFunc n LExternal VDefault cc r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: String -> [LlvmFunc] -> LlvmModule; mkM nm fs = LlvmModule "arm64-apple-macosx14.0.0" "" nm [] [] fs False
gFn, f2Fn :: LlvmFunc
gFn = mkF "g" CCTail [(i32, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]]
f2Fn = mkF "f2" CCFast [(i32, [])] i32 [LlvmBlock "entry" [IBinop BAdd [] i32 (ValArg 0) (ValConst (ConstInt i32 1)), IRet (Just (i32, ValTmp 0))]]
badCastMod, badTailccMod, goodTailccMod :: LlvmModule
badCastMod = mkM "t" [mkF "f" CCC [(i64, [])] i32 [LlvmBlock "entry" [ICast CSIToFP (ValArg 0) i32, IRet (Just (i32, ValTmp 0))]]]
badTailccMod = mkM "t" [gFn, mkF "f" CCFast [(i32, [])] i32 [LlvmBlock "entry" [ICall TailMustTail CCTail (TyFun i32 [i32] False) (ValGlobal "g") [ValArg 0] [], IRet (Just (i32, ValTmp 0))]]]
goodTailccMod = mkM "t" [gFn, f2Fn, mkF "h" CCFast [(i32, [])] i32 [LlvmBlock "entry" [ICall TailMustTail CCFast (TyFun i32 [i32] False) (ValGlobal "f2") [ValArg 0] [], IRet (Just (i32, ValTmp 0))]], mkF "hs_entry" CCC [] i32 [LlvmBlock "entry" [ICall TailNone CCFast (TyFun i32 [i32] False) (ValGlobal "h") [ValConst (ConstInt i32 41)] [], ICall TailNone CCTail (TyFun i32 [i32] False) (ValGlobal "g") [ValTmp 0] [], IRet (Just (i32, ValTmp 1))]]]
probeBad :: String -> LlvmModule -> IO ()
probeBad name m = do { r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int); case r of { Left e -> putStrLn (name ++ "-REFUSED: " ++ show e); Right n -> putStrLn (name ++ "-ACCEPTED len=" ++ show n) } }
probeEmit :: IO ()
probeEmit = do
  putStrLn ("CONV: " ++ show (floatConvByName "int2Double#") ++ " / " ++ show (floatConvByName "castFloatToWord32#") ++ " / " ++ show (floatConvByName "bogus#"))
  case lowerFloatConv (FloatConv CSIToFP i64 i32) (ValArg 0) of { Left e -> putStrLn ("CONVBAD-REFUSED: " ++ e); Right i -> putStrLn ("CONVBAD-ACCEPTED: " ++ show i) }
  case lowerFloatConv (FloatConv CBitCast TyDouble i32) (ValArg 0) of { Left e -> putStrLn ("BITBAD-REFUSED: " ++ e); Right i -> putStrLn ("BITBAD-ACCEPTED: " ++ show i) }
  case lowerFloatConv (FloatConv CSIToFP i64 TyDouble) (ValArg 0) of { Left e -> putStrLn ("CONVOK-REFUSED: " ++ e); Right i -> putStrLn ("CONVOK-OK: " ++ show i) }
  putStrLn ("HEAP: size=" ++ show (closureAllocSize 3) ++ " / " ++ show (validateHeapClosure (HeapClosureSpec "" [TyDouble])))
  putStrLn ("HEAPCAP: " ++ show (validateHeapClosure (HeapClosureSpec "code" [TyFun i32 [] False])))
  case lowerHeapClosureAlloc (HeapClosureSpec "code" [TyDouble, TyFloat, TyPtr]) of { Left e -> putStrLn ("HEAPALLOC-REFUSED: " ++ e); Right i -> putStrLn ("HEAPALLOC-OK: " ++ show i) }
  case lowerHeapClosureSeq (HeapClosureSpec "code" [TyDouble, TyFloat, TyPtr]) (ValArg 3) [(ValArg 0, TyDouble), (ValArg 1, TyFloat), (ValArg 2, TyPtr)] 0 of { Left e -> putStrLn ("HEAPSEQ-REFUSED: " ++ e); Right is -> putStrLn ("HEAPSEQ-OK " ++ show (length is) ++ " " ++ show is) }
  case lowerHeapClosureSeq (HeapClosureSpec "code" [TyDouble]) (ValArg 3) [] 0 of { Left e -> putStrLn ("HEAPSEQBAD-REFUSED: " ++ e); Right is -> putStrLn ("HEAPSEQBAD-ACCEPTED: " ++ show is) }
  putStrLn ("TAILCLASS: " ++ show (classifyTail (TailSite True False CCTail CCTail True False i32)))
  case lowerTailccSeq (TailSite True False CCTail CCTail True False i32) (TyFun i32 [i32] False) (ValGlobal "g") [ValArg 0] 0 of { Left e -> putStrLn ("TAILCC-REFUSED: " ++ e); Right is -> putStrLn ("TAILCC-OK " ++ show (length is)) }
  case lowerTailccSeq (TailSite True False CCFast CCTail True False i32) (TyFun i32 [i32] False) (ValGlobal "g") [ValArg 0] 0 of { Left e -> putStrLn ("TAILCCBAD-REFUSED: " ++ e); Right is -> putStrLn ("TAILCCBAD-ACCEPTED: " ++ show is) }
  putStrLn ("AUDITCAST: " ++ show (auditFloatHeapClosureCc badCastMod))
  putStrLn ("AUDITCC: " ++ show (auditFloatHeapClosureCc badTailccMod))
  putStrLn ("AUDITGOOD: " ++ show (auditFloatHeapClosureCc goodTailccMod))
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["badtailcc"] -> probeBad "TAILCC" badTailccMod
    ["goodtailcc"] -> probeBad "GOODTAILCC" goodTailccMod
    ["writetailcc", o] -> BS.writeFile o (encodeModule goodTailccMod) >> putStrLn "TAILCC-WROTE"
    ["probe"] -> probeEmit
    _ -> failWith "usage: low|lowexec|badcast|badtailcc|goodtailcc|writetailcc|probe"'''
SHIM_C = 'extern int hs_entry(void);\nint main(void) { return hs_entry(); }\n'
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
        obj = CACHE / "obj" if k == "low" else CACHE / "obj" / "prod"; obj.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True); out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(obj), "-o", str(out)])
        assert p.returncode == 0, f"build {k} failed:\n{p.stdout.decode()[-3000:]}"; _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True); src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS); prod = _build("stg-to-mstg", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")])
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W271FloatHeapFastccTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w271-s10b-")); (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib"); p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]; cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"; p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_lane_refusals(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde")); dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("fastcc", "fadd double", "fmul double", "fadd float", "sitofp", "fptosi double", "mstg.alloc"): self.assertIn(needle, ir)
        self.assertTrue("musttail call" in ir or "tail call" in ir, "no tail call in IR"); p = _run([str(self.low), "probe"], 120).stdout.decode(); self.assertIn("sitofp destination", p)
        p = _run([str(self.low), "badtailcc"], 120).stdout.decode(); self.assertIn("TAILCC-REFUSED", p); self.assertIn("musttail call convention disagrees with caller", p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0); self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("CONV: Just (FloatConv {fcOp = CSIToFP", "fcOp = CBitCast, fcSrc = TyFloat, fcDest = TyInt 32", "CONVBAD-REFUSED", "BITBAD-REFUSED", "CONVOK-OK", "HEAP: size=72", "empty code label", "HEAPCAP:", "non-value capture", "HEAPALLOC-OK", "HEAPSEQ-OK 21", "HEAPSEQBAD-REFUSED", "TAILCC-OK 2", "TAILCCBAD-REFUSED", "tailcc caller", "AUDITCC:", "musttail tailcc", "AUDITGOOD: Nothing"): self.assertIn(needle, p)
        p = _run([str(self.low), "goodtailcc"], 120).stdout.decode(); self.assertIn("GOODTAILCC-ACCEPTED", p); tbc = self.work / "tailcc.bc"; self.assertEqual(_run([str(self.low), "writetailcc", str(tbc)], 120).returncode, 0)
        p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(tbc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); (self.work / "shim.c").write_text(SHIM_C); texe = self.work / "tailcc-run"
        clang = shutil.which("clang") or self.skipTest("no clang"); p = _run([clang, "-O0", "-w", str(tbc), str(self.work / "shim.c"), "-o", str(texe)], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); self.assertEqual(_run([str(texe)], 60).returncode, 42)
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"10000050000\n750750\n12\n11\n12\n")
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0); p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim.c"), "-o", str(self.work / "target")], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); got = _run([str(self.work / "target")], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0); tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
