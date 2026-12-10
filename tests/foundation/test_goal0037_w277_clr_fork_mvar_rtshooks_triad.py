#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W277-s7b triad (INV-QUAL-007): CLR fork#/takeMVar#/putMVar#/yield# RTS hooks.

Regression: 'yield#' lowered to a bare BCL Thread.Yield call in user code
(no RTS capability in between, INV-RTS-001).
Positive: fork#->HsThread.Spawn, take/putMVar#->GhcMVar.Take/Put,
yield#->HsThread.Yield([ICall Thread.Yield,pop,ret] inside RTS body);
hooks render, verifyDll, run in CilSimOracle (yield=42, MVar roundtrip=7,
fork=VRef); ClrFromMstg validate+resume fib20=6765.
Negative: assembly without HsThread.Yield refused by checkClrRtsHooks and
by writeDll; tampered Yield body refused; corrupt .bmstg resume refused."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-Wno-pattern-namespace-specifier"]
def find_ghc() -> str | None:
    try: cached_javac()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import qualified Data.ByteString as BS
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, sysThread, version0000)
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import ClrBenchCorpus (kernelEntry, lookupKernel)
import ClrFromMstg (ClrIrFormat (..), resumableEvalFromBytes, validateModuleRtsHooks)
import qualified GhcClrRtsGen as Rts
import JstgToCil (checkClrRtsHooks, clrRtsHookSites, hsThreadYieldMethod, ilThreadYield, renderIl, rtsForkSite, rtsPutMVarSite, rtsTakeMVarSite, rtsTypeDefsWithHooks, rtsYieldSite, threadYieldSite)
import PeCliVerifier (verifyDll)
import MstgCodec (freezeBinary)
rep ref nm ok det = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W277 " ++ nm ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 det)
eq ref nm want res = rep ref nm (res == Right want) (show res)
leftIn ref nm sub res = case res of { Left e -> rep ref nm (sub `isInfixOf` e) e; Right v -> rep ref nm False (show v) }
hsRef = CilTypeRef Nothing Rts.rtsAssemblyName "HsThread"
mvRef = CilTypeRef Nothing Rts.rtsAssemblyName "GhcMVar"
mkM n ret body locs = CilMethod n ret [] True True False True locs Nothing body Nothing False
yieldM = mkM "Y42" TInt64 (ilThreadYield ++ [ILdcI8 42, IRet]) []
forkM = mkM "ForkIt" TObject [ILdNull, ICall rtsForkSite, IRet] []
mvarM = mkM "Mv7" TInt64 [ICall (CallSite mvRef "NewEmpty" False [] (TClass mvRef) []), IStLoc 0, ILdLoc 0, ILdcI8 7, IBox TInt64, ICall rtsPutMVarSite, ILdLoc 0, ICall rtsTakeMVarSite, IUnboxAny TInt64, IRet] [CilLocal (TClass mvRef) False]
asmWith nm defs ms = CilAssembly nm version0000 (defs ++ [CilTypeDef Rts.rtsAssemblyName "W277Code" True True False sysObject [] ms]) Nothing
goodAsm = asmWith "w277ok" rtsTypeDefsWithHooks [yieldM, mvarM, forkM]
bareAsm = asmWith "w277bare" Rts.rtsTypeDefs [yieldM]
tamperedDefs = map (\td -> if tdName td == "HsThread" then td { tdMethods = map (\m -> if metName m == "Yield" then m { metBody = [IRet] } else m) (tdMethods td) } else td) rtsTypeDefsWithHooks
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  rep ref "p-sites" (rtsForkSite == CallSite hsRef "Spawn" False [] (TClass hsRef) [TObject] && rtsTakeMVarSite == CallSite mvRef "Take" False [] TObject [TClass mvRef] && rtsPutMVarSite == CallSite mvRef "Put" False [] TVoid [TClass mvRef, TObject] && rtsYieldSite == CallSite hsRef "Yield" False [] TVoid []) "sites"
  rep ref "r-yield-frag" (ilThreadYield == [ICall (CallSite hsRef "Yield" False [] TVoid [])] && threadYieldSite == CallSite sysThread "Yield" False [] TBool []) (show ilThreadYield)
  rep ref "p-yield-body" (metBody hsThreadYieldMethod == [ICall threadYieldSite, IPop, IRet] && metName hsThreadYieldMethod == "Yield") "body"
  rep ref "p-hook-census" (length clrRtsHookSites == 4 && all (\cs -> csType cs == hsRef || csType cs == mvRef) clrRtsHookSites) (show clrRtsHookSites)
  rep ref "p-check-good" (checkClrRtsHooks goodAsm == Right ()) (show (checkClrRtsHooks goodAsm))
  leftIn ref "n-check-bare" "missing RTS method HsThread.Yield" (checkClrRtsHooks bareAsm)
  leftIn ref "n-check-tampered" "not the BCL Thread.Yield wrapper" (checkClrRtsHooks (asmWith "w277t" tamperedDefs [yieldM]))
  case writeDll goodAsm of
    Right bs -> do
      rep ref "p-verify" (case verifyDll bs of { Right _ -> True; Left _ -> False }) "verify"
      case renderIl goodAsm of { Right txt -> rep ref "p-render" ("HsThread::Yield" `isInfixOf` txt && "HsThread::Spawn" `isInfixOf` txt && "GhcMVar::Take" `isInfixOf` txt && "GhcMVar::Put" `isInfixOf` txt) "render"; Left e -> rep ref "p-render" False e }
      eq ref "r-sim-yield" (VInt 42) (evalMethod bs "Y42" [])
      eq ref "p-sim-mvar" (VInt 7) (evalMethod bs "Mv7" [])
      rep ref "p-sim-fork" (case evalMethod bs "ForkIt" [] of { Right (VRef _) -> True; _ -> False }) (show (evalMethod bs "ForkIt" []))
    Left e -> rep ref "p-verify" False e
  case writeDll bareAsm of
    Right bs -> leftIn ref "n-sim-bare-yield" "" (evalMethod bs "Y42" [])
    Left e -> rep ref "n-sim-bare-yield" ("Yield" `isInfixOf` e) e
  let fib = case lookupKernel "fib20" of { Just ks -> kernelEntry ks; Nothing -> error "fib20 missing" }
  rep ref "p-validate-fib" (validateModuleRtsHooks fib == Right ()) (show (validateModuleRtsHooks fib))
  r1 <- resumableEvalFromBytes FmtBmstg (freezeBinary fib) "runFib20" []
  eq ref "p-resume-fib20" (VInt 6765) r1
  rBad <- resumableEvalFromBytes FmtBmstg (BS.take 16 (freezeBinary fib)) "runFib20" []
  leftIn ref "n-corrupt-resume" "" rBad
  fails <- readIORef ref; putStrLn ("W277 SUMMARY failures=" ++ show fails)
  if fails /= 0 then hPutStrLn stderr "w277-probe: FAILURES" >> exitFailure else return ()
"""
EXPECTED = ["p-sites", "r-yield-frag", "p-yield-body", "p-hook-census", "p-check-good", "n-check-bare", "n-check-tampered", "p-verify", "p-render", "r-sim-yield", "p-sim-mvar", "p-sim-fork", "n-sim-bare-yield", "p-validate-fib", "p-resume-fib20", "n-corrupt-resume"]
def _run(cmd, env, timeout):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_hooks_wiring_and_refusals(self):
        src = (CLR / "JstgToCil.hs").read_text(encoding="utf-8")
        frm = (CLR / "ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("rtsYieldSite = CallSite hsThreadRef \"Yield\"", "rtsForkSite = threadSpawn", '("fork#", [action])', "[ICall rtsPutMVarSite]", "[ICall rtsTakeMVarSite]", "Note [CLR RTS Concurrency Hooks]", "checkClrRtsHooks", "rtsTypeDefsWithHooks"):
            with self.subTest(needle=n): self.assertIn(n, src)
        for n in ("validateModuleRtsHooks", "checkClrRtsHooks asm", "validateModuleRtsHooks mm >> mstgToDll mm"):
            with self.subTest(needle=n): self.assertIn(n, frm)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "JstgToCil.hs", CLR / "ClrFromMstg.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277s7b-")); (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W277Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.probe_bin = cls.tmp / "bin" / "w277-probe"
        incs = [f"-i{ROOT/'native-hs'/d}" for d in ("clr", "mstg", "jstg", "codegen", "driver", "llvm", "wasmgc", "declscc", "plan", "native-cli", "ghcd", "frontend-tools")] + [f"-i{ROOT/'frontend/src'}", f"-i{cls.tmp}"]
        pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
        cls.build = _run([str(ghc), "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *incs, str(probe), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.probe_bin)], cls.env, 1200) if cls.ghc_ok else None
        cls.out = _run([str(cls.probe_bin)], cls.env, 300).stdout if cls.build and cls.build.returncode == 0 else ""
        shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:])
        self.assertIn("W277 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W277 {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
if __name__ == "__main__":
    unittest.main()
