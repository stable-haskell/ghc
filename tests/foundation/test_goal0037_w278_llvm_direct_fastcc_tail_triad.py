# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w278-s10b triad: LLVM unboxed direct fastcc workers + musttail.
Regression: recursive arithmetic workers had no auditable direct-static
lane -- a musttail fastcc jump to a closure/indirect callee, a boxed
prototype lane, or a body still allocating closures (mstg.alloc) was
never refused, and scalar workers were not pinned fastcc/musttail.
Positive (+): real .hs evenI/oddI/loopN -> .bc defines $w workers with
musttail tail jumps and no mstg.alloc in the worker body, and a probe
fastcc mutual module tail-jumps `musttail call fastcc` through
'lowerDirectWorkerSeq' (the same emitter @mstg.wordPowLoop@ uses);
passes opt -passes=verify +
llvm-bcanalyzer, clang-links, deep recursion runs O(1)-stack; stdout
matches native GHC.
Negative (-): DirectWorkerSpec/seq/audit refusals (empty label, boxed
lane, indirect callee, label drift, mixed convention, alloc beside
musttail); truncated/garbage .bc fails tools.
"""
from __future__ import annotations
import glob, os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w278-s10b"
SAMPLE_HS = '''module Sample (main, evenI, oddI, loopN) where
{-# NOINLINE evenI #-}; evenI :: Int -> Int; evenI 0 = 1; evenI n = oddI (n - 1)
{-# NOINLINE oddI #-}; oddI :: Int -> Int; oddI 0 = 0; oddI n = evenI (n - 1)
loopN :: Int -> Int -> Int; loopN 0 acc = acc; loopN n acc = loopN (n - 1) (acc + n)
main :: IO (); main = do print (evenI 1000000); print (oddI 1000000); print (oddI 999999); print (loopN 100000 0)'''
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (DirectWorkerSpec(..), TailSite(..), auditDirectWorkers, directWorkerTyOk, lowerDirectWorkerSeq, validateDirectWorker)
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
i64 :: LlvmType; i64 = TyInt 64
mkF :: String -> CallConv -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n cc r b = LlvmFunc n LExternal VDefault cc r [(i64, [])] [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: String -> [LlvmFunc] -> LlvmModule; mkM nm fs = LlvmModule "arm64-apple-macosx14.0.0" "" nm [] [] fs False
ft64 :: LlvmType; ft64 = TyFun i64 [i64] False
siteF :: TailSite; siteF = TailSite True False CCFast CCFast True False i64
mutualFn :: String -> String -> Integer -> LlvmFunc
mutualFn nm other base = case lowerDirectWorkerSeq siteF (DirectWorkerSpec other i64 [i64]) (ValGlobal other) [ValTmp 1] 2 of
  Right tailSeq -> mkF nm CCFast i64 [LlvmBlock "entry" [ICmp ICmpEq i64 (ValArg 0) (ValConst (ConstInt i64 0)), ICondBr (ValTmp 0) "base" "rec"], LlvmBlock "base" [IRet (Just (i64, ValConst (ConstInt i64 base)))], LlvmBlock "rec" ([IBinop BSub [] i64 (ValArg 0) (ValConst (ConstInt i64 1))] ++ tailSeq)]
  Left e -> error e
goodMod :: LlvmModule
goodMod = mkM "t" [mutualFn "even" "odd" 1, mutualFn "odd" "even" 0, mkF "hs_entry" CCC i64 [LlvmBlock "entry" [ICall TailNone CCFast ft64 (ValGlobal "even") [ValConst (ConstInt i64 1000000)] [], IRet (Just (i64, ValTmp 0))]]]
mustTailRet :: [LlvmInst]; mustTailRet = [ICall TailMustTail CCFast ft64 (ValGlobal "odd") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]
badIndirectMod, badBoxedMod, badAllocMod, badFrameMod :: LlvmModule
badIndirectMod = mkM "t" [mkF "even" CCFast i64 [LlvmBlock "entry" [ICall TailMustTail CCFast ft64 (ValTmp 9) [ValArg 0] [], IRet (Just (i64, ValTmp 0))]], mkF "odd" CCFast i64 [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]]
badBoxedMod = mkM "t" [LlvmFunc "even" LExternal VDefault CCFast i64 [(TyPtr, [])] [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" [ICall TailMustTail CCFast (TyFun i64 [TyPtr] False) (ValGlobal "odd") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]]), mkF "odd" CCFast i64 [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]]
badAllocMod = mkM "t" [mkF "even" CCFast i64 [LlvmBlock "entry" ([ICall TailNone CCFast (TyFun TyPtr [i64] False) (ValGlobal "mstg.alloc") [ValConst (ConstInt i64 72)] [ANoAlias]] ++ mustTailRet)], mkF "odd" CCFast i64 [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]]
badFrameMod = mkM "t" [mkF "even" CCTail i64 [LlvmBlock "entry" mustTailRet], mkF "odd" CCFast i64 [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]]
seqProbe :: String -> TailSite -> DirectWorkerSpec -> LlvmValue -> IO ()
seqProbe nm site spec callee = case lowerDirectWorkerSeq site spec callee [ValArg 0] 0 of { Left e -> putStrLn (nm ++ "-REFUSED: " ++ e); Right is -> putStrLn (nm ++ "-ACCEPTED " ++ show is) }
probeEmit :: IO ()
probeEmit = do
  putStrLn ("TYOK: " ++ show (directWorkerTyOk i64) ++ " " ++ show (directWorkerTyOk TyPtr) ++ " " ++ show (directWorkerTyOk TyDouble) ++ " " ++ show (directWorkerTyOk (TyInt 65)))
  putStrLn ("VALIDGOOD: " ++ show (validateDirectWorker (DirectWorkerSpec "odd" i64 [i64, TyFloat])))
  seqProbe "SEQGOOD" siteF (DirectWorkerSpec "odd" i64 [i64]) (ValGlobal "odd")
  seqProbe "SEQEMPTY" siteF (DirectWorkerSpec "" i64 [i64]) (ValGlobal "odd")
  seqProbe "SEQBOXED" siteF (DirectWorkerSpec "odd" i64 [TyPtr]) (ValGlobal "odd")
  seqProbe "SEQINDIRECT" siteF (DirectWorkerSpec "odd" i64 [i64]) (ValTmp 3)
  seqProbe "SEQDRIFT" siteF (DirectWorkerSpec "even" i64 [i64]) (ValGlobal "odd")
  seqProbe "SEQCC" (TailSite True False CCTail CCFast True False i64) (DirectWorkerSpec "odd" i64 [i64]) (ValGlobal "odd")
  putStrLn ("AUDITGOOD: " ++ show (auditDirectWorkers goodMod))
  putStrLn ("AUDITINDIRECT: " ++ show (auditDirectWorkers badIndirectMod))
  putStrLn ("AUDITBOXED: " ++ show (auditDirectWorkers badBoxedMod))
  putStrLn ("AUDITALLOC: " ++ show (auditDirectWorkers badAllocMod))
  putStrLn ("AUDITFRAME: " ++ show (auditDirectWorkers badFrameMod))
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["writegood", o] -> BS.writeFile o (encodeModule goodMod) >> putStrLn "GOOD-WROTE"
    ["probe"] -> probeEmit
    _ -> failWith "usage: low|lowexec|writegood|probe"'''
SHIM_C = 'extern long hs_entry(void);\nint main(void) { return (int)hs_entry(); }\n'
SHIM_ARGC = 'extern int hs_entry(int, char **);\nint main(int argc, char **argv) { return hs_entry(argc, argv); }\n'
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
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W278DirectFastccTailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w278-s10b-")); (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib"); p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]; cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"; p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_direct_fastcc_emission_and_refusals(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde")); dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("musttail call tailcc", "$wevenI", "$woddI", "$wloopN"): self.assertIn(needle, ir)
        chunks = [c for c in re.split(r"(?m)^define ", ir) if "$wevenI" in c.splitlines()[0]]; self.assertTrue(chunks, "no $wevenI definition")
        seg = chunks[0]; self.assertIn("musttail call", seg); self.assertNotIn("mstg.alloc", seg)
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("TYOK: True False True False", "VALIDGOOD: Right ()", "SEQGOOD-ACCEPTED", "SEQEMPTY-REFUSED", "empty static code label", "SEQBOXED-REFUSED", "SEQINDIRECT-REFUSED", "static global", "SEQDRIFT-REFUSED", "label drift", "SEQCC-REFUSED", "fastcc caller", "AUDITGOOD: Nothing", "AUDITINDIRECT:", "non-static", "AUDITBOXED:", "boxed/non-scalar parameter", "AUDITALLOC:", "allocates a closure", "AUDITFRAME:", "outside a fastcc frame"): self.assertIn(needle, p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        clang = shutil.which("clang") or self.skipTest("no clang")
        gbc = self.work / "good.bc"; self.assertEqual(_run([str(self.low), "writegood", str(gbc)], 120).returncode, 0)
        p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(gbc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); gir = _run([_tool("llvm-dis"), str(gbc), "-o", "-"], 120).stdout.decode(); self.assertIn("musttail call fastcc", gir)
        (self.work / "shim.c").write_text(SHIM_C); mexe = self.work / "mutual-run"
        p = _run([clang, "-O0", "-w", str(gbc), str(self.work / "shim.c"), "-o", str(mexe)], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        self.assertEqual(_run([str(mexe)], 60).returncode, 1, "deep mutual fastcc musttail (1e6 laps) must return even(1000000)=1 framelessly")
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"1\n0\n1\n5000050000\n")
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0); p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        (self.work / "shim2.c").write_text(SHIM_ARGC); p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim2.c"), "-o", str(self.work / "target")], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); got = _run([str(self.work / "target")], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0); tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
