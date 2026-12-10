# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s10b triad: maskAsyncExceptions#/unmaskAsyncExceptions# frame
markers + MVar# wait/wake RTS hooks (MstgToLlvm policy, CmmLlvmToBitcode mirror).
Regression: neither module classified the mask primops as explicit frame markers
nor the MVar primops as wait/wake hooks; probes fail to build pre-fix.
Positive (+): real .hs (mask/unmask primops + MVar) -> .bc passes llvm-bcanalyzer + opt -passes=verify, clang-links, stdout matches native.
Negative (-): unknown/wrong-arity mask+MVar primops and hookless/wide lowerings
refuse; truncated/garbage .bc and bad .mstg fail."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w276-s10b"
SAMPLE_HS = '''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Sample (main) where
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, readMVar, tryTakeMVar)
import GHC.Prim (maskAsyncExceptions#, unmaskAsyncExceptions#)
import GHC.Types (IO (..))
masked (IO m) = IO $ \\s -> case maskAsyncExceptions# m s of (# t, a #) -> (# t, a #)
unmasked (IO m) = IO $ \\s -> case unmaskAsyncExceptions# m s of (# t, a #) -> (# t, a #)
main = do
  v <- newEmptyMVar :: IO (MVar Int)
  masked (putMVar v 41)
  a <- takeMVar v
  e <- tryTakeMVar v
  unmasked (putMVar v 42)
  c <- readMVar v
  t <- tryTakeMVar v
  print a; print (maybe 0 id e); print c; print (maybe 0 id t)'''
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import CmmLlvmToBitcode (CmmSyncHook (..), classifyCmmSyncHook, cmmSyncHookBlocks, cmmSyncHookLabel, requireCmmSyncHook, scanSyncHooks, syncHookOfLabel)
import GHC.Builtin.PrimOps (PrimOp (..))
import GHC.Cmm.CLabel (mkRtsPrimOpLabel)
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (MaskPrimop (..), MaskState (..), auditMaskBalance, lowerMaskFrameMarker, lowerMVarHook, mVarHook, mVarHookLabel, mVarIsBlocking, mVarPrimopArity, mVarPrimopByName, maskDepthGlobalName, maskPrimopArity, maskPrimopByName, maskPrimopState, maskStep, validateMVarPayload, validateMVarPrimop, validateMaskPrimop)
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
probeEmit :: IO ()
probeEmit = do
  putStrLn ("MASK: " ++ show (maskPrimopByName "maskAsyncExceptions#") ++ " / " ++ show (maskPrimopByName "unmaskAsyncExceptions#") ++ " / " ++ show (maskPrimopByName "bogus#"))
  putStrLn ("MASKARITY: " ++ show (maskPrimopArity MaskAsync) ++ " / " ++ show (maskPrimopState UnmaskAsync) ++ " / " ++ show (maskStep Unmasked "maskAsyncExceptions#") ++ " / " ++ show (auditMaskBalance ["maskAsyncExceptions#", "unmaskAsyncExceptions#"]))
  putStrLn ("MASKAUDIT: " ++ show (auditMaskBalance ["unmaskAsyncExceptions#"]) ++ " / " ++ show (auditMaskBalance ["maskAsyncExceptions#"]))
  putStrLn ("MASKGLOBAL: " ++ maskDepthGlobalName)
  case validateMaskPrimop "maskAsyncExceptions#" 2 of { Left e -> putStrLn ("MASKVALOK-REFUSED: " ++ e); Right () -> putStrLn "MASKVALOK-OK" }; case validateMaskPrimop "unmaskAsyncExceptions#" 1 of { Left e -> putStrLn ("MASKVALBAD-REFUSED: " ++ e); Right () -> putStrLn "MASKVALBAD-ACCEPTED" }; case validateMaskPrimop "bogus#" 2 of { Left e -> putStrLn ("MASKVALBOGUS-REFUSED: " ++ e); Right () -> putStrLn "MASKVALBOGUS-ACCEPTED" }
  case lowerMaskFrameMarker "maskAsyncExceptions#" (ValArg 0) of { Left e -> putStrLn ("MASKUP-REFUSED: " ++ e); Right i -> putStrLn ("MASKUP-OK: " ++ show i) }
  case lowerMaskFrameMarker "unmaskAsyncExceptions#" (ValArg 0) of { Left e -> putStrLn ("MASKDN-REFUSED: " ++ e); Right i -> putStrLn ("MASKDN-OK: " ++ show i) }
  case lowerMaskFrameMarker "bogus#" (ValArg 0) of { Left e -> putStrLn ("MASKBOGUS-REFUSED: " ++ e); Right i -> putStrLn ("MASKBOGUS-ACCEPTED: " ++ show i) }
  putStrLn ("MVAR: " ++ show (mVarPrimopByName "takeMVar#") ++ " / " ++ show (mVarPrimopByName "putMVar#") ++ " / " ++ show (mVarPrimopByName "sameMVar#") ++ " / " ++ show (mVarPrimopByName "bogus#"))
  putStrLn ("MVARARITY: " ++ show (fmap mVarPrimopArity (mVarPrimopByName "putMVar#")) ++ " / " ++ show (fmap mVarPrimopArity (mVarPrimopByName "sameMVar#")))
  putStrLn ("MVARHOOK: " ++ show (fmap mVarHook (mVarPrimopByName "takeMVar#")) ++ " / " ++ show (fmap mVarHook (mVarPrimopByName "putMVar#")) ++ " / " ++ show (fmap mVarHook (mVarPrimopByName "tryTakeMVar#")) ++ " / " ++ show (fmap mVarHookLabel (mVarPrimopByName "readMVar#")) ++ " / " ++ show (fmap mVarIsBlocking (mVarPrimopByName "putMVar#")) ++ " / " ++ show (fmap mVarIsBlocking (mVarPrimopByName "tryPutMVar#")))
  case validateMVarPrimop "takeMVar#" 2 of { Left e -> putStrLn ("MVVALOK-REFUSED: " ++ e); Right () -> putStrLn "MVVALOK-OK" }; case validateMVarPrimop "putMVar#" 2 of { Left e -> putStrLn ("MVVALBAD-REFUSED: " ++ e); Right () -> putStrLn "MVVALBAD-ACCEPTED" }; case validateMVarPrimop "bogus#" 2 of { Left e -> putStrLn ("MVVALBOGUS-REFUSED: " ++ e); Right () -> putStrLn "MVVALBOGUS-ACCEPTED" }; case validateMVarPayload TyPtr of { Left e -> putStrLn ("MVPAYOK-REFUSED: " ++ e); Right () -> putStrLn "MVPAYOK-OK" }; case validateMVarPayload (TyInt 128) of { Left e -> putStrLn ("MVPAY128-REFUSED: " ++ e); Right () -> putStrLn "MVPAY128-ACCEPTED" }; case validateMVarPayload (TyStruct False [TyPtr]) of { Left e -> putStrLn ("MVPAYSTRUCT-REFUSED: " ++ e); Right () -> putStrLn "MVPAYSTRUCT-ACCEPTED" }
  case lowerMVarHook "takeMVar#" (ValArg 0) of { Left e -> putStrLn ("MVWAIT-REFUSED: " ++ e); Right i -> putStrLn ("MVWAIT-OK: " ++ show i) }
  case lowerMVarHook "putMVar#" (ValArg 0) of { Left e -> putStrLn ("MVWAKE-REFUSED: " ++ e); Right i -> putStrLn ("MVWAKE-OK: " ++ show i) }
  case lowerMVarHook "newMVar#" (ValArg 0) of { Left e -> putStrLn ("MVNOHOOK-REFUSED: " ++ e); Right i -> putStrLn ("MVNOHOOK-ACCEPTED: " ++ show i) }
  case lowerMVarHook "bogus#" (ValArg 0) of { Left e -> putStrLn ("MVHOOKBOGUS-REFUSED: " ++ e); Right i -> putStrLn ("MVHOOKBOGUS-ACCEPTED: " ++ show i) }
  putStrLn ("CMM: " ++ show (classifyCmmSyncHook MaskAsyncExceptionsOp) ++ " / " ++ show (classifyCmmSyncHook TakeMVarOp) ++ " / " ++ show (classifyCmmSyncHook PutMVarOp) ++ " / " ++ show (classifyCmmSyncHook CharGtOp))
  putStrLn ("CMMLABEL: " ++ cmmSyncHookLabel CmmSyncMVarWait ++ " / " ++ cmmSyncHookLabel CmmSyncMask ++ " / blocks=" ++ show (cmmSyncHookBlocks CmmSyncMVarWake) ++ "/" ++ show (cmmSyncHookBlocks CmmSyncMVarTry) ++ " / scan=" ++ show (scanSyncHooks []))
  putStrLn ("CMMLBL: " ++ show (syncHookOfLabel (mkRtsPrimOpLabel TakeMVarOp)) ++ " / " ++ show (syncHookOfLabel (mkRtsPrimOpLabel CharGtOp)))
  case requireCmmSyncHook "probe" ReadMVarOp of { Left e -> putStrLn ("CMMREQOK-REFUSED: " ++ e); Right h -> putStrLn ("CMMREQOK-OK: " ++ show h) }
  case requireCmmSyncHook "probe" CharGtOp of { Left e -> putStrLn ("CMMREQBAD-REFUSED: " ++ e); Right h -> putStrLn ("CMMREQBAD-ACCEPTED: " ++ show h) }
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
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-package", "ghc", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W276LlvmMaskMVarTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w276-s10b-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_mask_mvar_policy_and_ir(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("cmpxchg ptr", "call i32 @sched_yield", "@mstg.alloc(i64 24)"): self.assertIn(needle, ir)
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("Just MaskAsync", "Just UnmaskAsync", "MASKARITY: 2 / Unmasked / Masked", "MASKVALOK-OK", "MASKVALBAD-REFUSED", "MASKVALBOGUS-REFUSED", "MASKUP-OK:", "ConstInt (TyInt 64) 1", "MASKDN-OK:", "ConstInt (TyInt 64) 0", "MASKBOGUS-REFUSED", "mstg.maskDepth", "Just MvrTake", "Just MvrPut", "Just MvrSame", "Just 3", "Just MVarWaitHook", "Just MVarWakeHook", "Just MVarNoHook", "mstg.mvar.wait", "MVVALOK-OK", "MVVALBAD-REFUSED", "MVVALBOGUS-REFUSED", "MVPAYOK-OK", "MVPAY128-REFUSED", "MVPAYSTRUCT-REFUSED", "MVWAIT-OK:", "MVWAKE-OK:", "mstg.mvar.wake", "MVNOHOOK-REFUSED", "MVHOOKBOGUS-REFUSED", "Just CmmSyncMask", "Just CmmSyncMVarWait", "Just CmmSyncMVarWake", "Nothing", "mstg.mask.frame", "blocks=True/False", "scan=[]", "CMMLBL: Just CmmSyncMVarWait / Nothing", "CMMREQOK-OK: CmmSyncMVarWait", "CMMREQBAD-REFUSED"): self.assertIn(needle, p)
        self.assertIn("without an open mask region", p); self.assertIn("left open", p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"41\n0\n42\n42\n")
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
