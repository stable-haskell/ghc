# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s10a triad: explicit LLVM stack-limit checks + bounded tail-bounce markers (INV-STACK-001/002).
Regression: no stackDepth/stackLimit globals, no icmp-sge check, no depth bounce on recursive-closure tail calls; probe fails pre-fix.
Positive (+): real .hs (direct recursion + closure-param tail call + forcing/alloc) -> .bc verifies (opt+bcanalyzer), deterministic, clang-links, native stdout parity; IR has bound globals, sge branch to overflow/continuation blocks, depth store.
Negative (-): bad limits, corrupted bound globals, unpaired depth stores, limit stores refuse; truncated/garbage .bc/.mstg fail."""
from __future__ import annotations
import glob, os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w280-s10a"
SAMPLE_HS = '''module Sample (main) where
sumTo :: Int -> Int -> Int
sumTo 0 acc = acc
sumTo n acc = sumTo (n - 1) (acc + n)
sumList :: [Int] -> Int
sumList [] = 0
sumList (x : t) = x + sumList t
down :: (Int -> Int) -> Int -> Int
down f 0 = 0
down f n = f (n - 1)
main :: IO ()
main = do
  print (sumTo 1000 0)
  print (sumList [1 .. 100])
  print (down (\k -> sumTo k 0) 500)'''
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (CallClass (..), StackBound (..), auditStackBounds, defaultStackLimit, isSafePoint, lowerStackBoundSeq, maxStackLimit, stackBoundAction, stackDepthGlobalName, stackLimitGlobalName, validateStackBound)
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
mkGlob :: String -> Integer -> LlvmGlobal
mkGlob n v = LlvmGlobal { globName = n, globLinkage = LInternal, globVisibility = VDefault, globIsConst = False, globType = TyInt 64, globInit = Just (ConstInt (TyInt 64) v), globSection = Nothing, globAlign = Just 8, globUnnamedAddr = UANone, globAttrs = [] }
mkMod :: [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkMod gs fs = LlvmModule { modTriple = "", modDataLayout = "", modSourceFile = "probe", modGlobals = gs, modAliases = [], modFuncs = fs, modThinLtoSummary = False }
goodFunc, bareFunc, limFunc :: LlvmFunc
goodFunc = LlvmFunc { funName = "f", funLinkage = LInternal, funVisibility = VDefault, funCallConv = CCFast, funRetType = TyVoid, funParams = [], funRetAttrs = [], funAttrs = [], funSection = Nothing, funAlign = Nothing, funUnnamedAddr = UANone, funPrefixData = Nothing, funBody = Just [LlvmBlock "entry" [IStore (ValTmp 0) (ValGlobal stackDepthGlobalName) (Just 8) False, ICmp ICmpSge (TyInt 64) (ValTmp 0) (ValTmp 1), ICondBr (ValTmp 2) "ovf" "cont"], LlvmBlock "ovf" [IUnreachable], LlvmBlock "cont" [IRet Nothing]] }
bareFunc = goodFunc { funName = "g", funBody = Just [LlvmBlock "entry" [IStore (ValTmp 0) (ValGlobal stackDepthGlobalName) (Just 8) False, IRet Nothing]] }
limFunc = goodFunc { funName = "h", funBody = Just [LlvmBlock "entry" [IStore (ValTmp 0) (ValGlobal stackLimitGlobalName) (Just 8) False, ICmp ICmpSge (TyInt 64) (ValTmp 0) (ValTmp 1), IRet Nothing]] }
depthG, limitG :: LlvmGlobal
depthG = mkGlob stackDepthGlobalName 0
limitG = mkGlob stackLimitGlobalName defaultStackLimit
goodMod, badLimitMod, bareMod, limMod :: LlvmModule
goodMod = mkMod [depthG, limitG] [goodFunc]
badLimitMod = mkMod [depthG, mkGlob stackLimitGlobalName 0] [goodFunc]
bareMod = mkMod [depthG, limitG] [bareFunc]; limMod = mkMod [depthG, limitG] [limFunc]
emitOr :: String -> Either String [LlvmInst] -> IO ()
emitOr tag res = case res of { Left e -> putStrLn (tag ++ "-REFUSED: " ++ e); Right is -> putStrLn (tag ++ "-OK: " ++ show is) }
auditOr :: String -> Maybe String -> IO ()
auditOr tag res = case res of { Nothing -> putStrLn (tag ++ "-OK"); Just e -> putStrLn (tag ++ "-REFUSED: " ++ e) }
probeEmit :: IO ()
probeEmit = do
  putStrLn ("BOUNDGLOB: " ++ stackDepthGlobalName ++ " / " ++ stackLimitGlobalName ++ " / " ++ show defaultStackLimit ++ " / " ++ show maxStackLimit)
  putStrLn ("ACTION: " ++ show (stackBoundAction (StackBound CcDirect True defaultStackLimit)) ++ " / " ++ show (stackBoundAction (StackBound CcForce False defaultStackLimit)) ++ " / " ++ show (stackBoundAction (StackBound CcRuntimeTrap True defaultStackLimit)) ++ " / safe=" ++ show (isSafePoint CcAlloc) ++ "/" ++ show (isSafePoint CcRuntimeTrap))
  case validateStackBound (StackBound CcDirect True defaultStackLimit) of { Left e -> putStrLn ("VALOK-REFUSED: " ++ e); Right () -> putStrLn "VALOK-OK" }; case validateStackBound (StackBound CcDirect True 0) of { Left e -> putStrLn ("VALZERO-REFUSED: " ++ e); Right () -> putStrLn "VALZERO-ACCEPTED" }; case validateStackBound (StackBound CcDirect True (-1)) of { Left e -> putStrLn ("VALNEG-REFUSED: " ++ e); Right () -> putStrLn "VALNEG-ACCEPTED" }; case validateStackBound (StackBound CcDirect True (maxStackLimit + 1)) of { Left e -> putStrLn ("VALBIG-REFUSED: " ++ e); Right () -> putStrLn "VALBIG-ACCEPTED" }
  emitOr "BOUNCE" (lowerStackBoundSeq (StackBound CcDirect True defaultStackLimit) "cont" "ovf" 0); emitOr "CHECK" (lowerStackBoundSeq (StackBound CcForce False defaultStackLimit) "cont" "ovf" 10)
  emitOr "NONE" (lowerStackBoundSeq (StackBound CcRuntimeTrap True defaultStackLimit) "cont" "ovf" 0); emitOr "BADLIM" (lowerStackBoundSeq (StackBound CcDirect True 0) "cont" "ovf" 0)
  auditOr "AUDGOOD" (auditStackBounds goodMod); auditOr "AUDBADLIMIT" (auditStackBounds badLimitMod); auditOr "AUDBARE" (auditStackBounds bareMod); auditOr "AUDLIMSTORE" (auditStackBounds limMod)
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["probe"] -> probeEmit
    _ -> failWith "usage: low|lowexec|probe"'''
SHIM_C = 'extern int hs_entry(int, char **);\nint main(int argc, char **argv) { return hs_entry(argc, argv); }\n'
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")  # pinned facade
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
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-package", "ghc", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W280LlvmStackBoundTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w280-s10a-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_stack_bound_policy_and_ir(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("@mstg.stackDepth = ", "@mstg.stackLimit = ", "@mstg.abort()"): self.assertIn(needle, ir)
        self.assertRegex(ir, r"icmp sge i64 %\d+, %\d+\s*\n\s*br i1 %\d+, label %\d+, label %\d+")
        self.assertRegex(ir, r"store i64 [^,]+, ptr @mstg\.stackDepth")
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("BOUNDGLOB: mstg.stackDepth / mstg.stackLimit / 1000000", "ACTION: BoundBounce / BoundCheck / BoundNone / safe=True/False", "VALOK-OK", "VALZERO-REFUSED", "VALNEG-REFUSED", "VALBIG-REFUSED", "BOUNCE-OK:", "BoundBounce", "CHECK-OK:", "NONE-OK: []", "BADLIM-REFUSED", "AUDGOOD-OK", "AUDBADLIMIT-REFUSED", "AUDBARE-REFUSED", "AUDLIMSTORE-REFUSED"): self.assertIn(needle, p)
        self.assertIn("ICmpSge", p); self.assertIn("non-positive stack limit", p); self.assertIn("excessive stack limit", p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"500500\n5050\n124750\n")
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
