#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W274-s7b triad (INV-QUAL-007): CLR MVar#/async primop emission.

Regression: 'yield#' emitted [] and 'delay#' dropped its duration; 'GhcMVar.Put'
overwrote a full cell instead of blocking (Monitor.Wait loop like 'Take').
Positive: 'yield#' -> Thread.Yield()+pop, 'delay#' -> clamp(us/1000,>=0) ->
Thread.Sleep(ms); both sites render, pass checkIlAtomicInstrs, writeDll+verifyDll,
and execute in CilSimOracle (Yield leaf pushes 1, Sleep leaf pops). Put/Peek bodies
wait under Monitor while full/empty; a sim Put->Peek roundtrip returns the value.
Negative: volatile. on Yield refused; wrong-signature Sleep call refused by the
simulator leaf guard. Oracle: PeCliVerifier.verifyDll always; build is -Wall -Werror."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def find_ghc() -> str | None:
    try: cached_javac()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""module Main (main) where
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), ConvKind (..), sysObject, sysThread, version0000)
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import qualified GhcClrRtsGen as Rts
import JstgToCil (checkIlAtomicInstrs, ilThreadDelay, ilThreadYield, renderIl, threadSleepSite, threadYieldSite)
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W274 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of
  Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err)
  Right _ -> report ref name False "unexpected success"
mvarRef :: CilTypeRef
mvarRef = CilTypeRef Nothing Rts.rtsAssemblyName "GhcMVar"
newEmptySite, putSite, peekSite :: CallSite
newEmptySite = CallSite mvarRef "NewEmpty" False [] (TClass mvarRef) []
putSite = CallSite mvarRef "Put" False [] TVoid [TClass mvarRef, TObject]
peekSite = CallSite mvarRef "Peek" False [] TObject [TClass mvarRef]
mkM :: String -> CilType -> [CilInstr] -> [CilLocal] -> CilMethod
mkM n ret body locs = CilMethod n ret [] True True False True locs Nothing body Nothing False
delayFrag :: Either String [CilInstr]
delayFrag = ilThreadDelay (TInt64, [ILdcI8 2500])
yieldSleepM, mvarM :: CilMethod
yieldSleepM = mkM "w274YieldSleep" TInt64 (ilThreadYield ++ delayFrag' ++ [ILdcI8 42, IRet]) []
  where delayFrag' = case delayFrag of Right c -> c; Left _ -> []
mvarM = mkM "w274MVar" TInt64
  [ICall newEmptySite, IStLoc 0, ILdLoc 0, ILdcI8 7, IBox TInt64
  , ICall putSite, ILdLoc 0, ICall peekSite, IUnboxAny TInt64, IRet]
  [CilLocal (TClass mvarRef) False]
badSleepSite :: CallSite
badSleepSite = CallSite sysThread "Sleep" False [] TBool [TInt32, TInt32]
badM :: CilMethod
badM = mkM "w274BadSleep" TInt64 [ILdcI4 1, ILdcI4 2, ICall badSleepSite, IPop, ILdcI8 9, IRet] []
asmWith :: String -> [CilMethod] -> CilAssembly
asmWith n ms = CilAssembly n version0000 (Rts.rtsTypeDefs ++ [CilTypeDef Rts.rtsAssemblyName "W274Code" True True False sysObject [] ms]) Nothing
mvarDef :: CilTypeDef
mvarDef = case [d | d <- Rts.rtsTypeDefs, tdName d == "GhcMVar"] of (d : _) -> d; [] -> CilTypeDef "" "" False False False sysObject [] []
bodyNamed :: String -> [CilInstr]
bodyNamed n = case [metBody m | m <- tdMethods mvarDef, metName m == n] of (b : _) -> b; [] -> []
hasWait :: [CilInstr] -> Bool
hasWait = any (\i -> case i of ICall cs -> csMethod cs == "Wait"; _ -> False)
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  _ <- getArgs
  let wantDelay = [ILdcI8 2500, ILdcI8 1000, IDiv, IDup, ILdcI8 0, ICgt, IConv ConvI8, IMul, IConv ConvI4, ICall threadSleepSite]
  mapM_ (\(n, o, d) -> report ref n o d)
    [ ("p-yield-site", threadYieldSite == CallSite sysThread "Yield" False [] TBool [], show threadYieldSite)
    , ("p-sleep-site", threadSleepSite == CallSite sysThread "Sleep" False [] TVoid [TInt32], show threadSleepSite)
    , ("r-yield-frag", ilThreadYield == [ICall threadYieldSite, IPop] && checkIlAtomicInstrs ilThreadYield == Right (), show ilThreadYield)
    , ("p-delay-frag", delayFrag == Right wantDelay, show delayFrag)
    , ("p-delay-gate", case delayFrag of Right c -> checkIlAtomicInstrs c == Right (); Left _ -> False, "gate")
    , ("r-put-waits", hasWait (bodyNamed "Put"), "Put has Monitor.Wait")
    , ("p-peek-waits", hasWait (bodyNamed "Peek"), "Peek has Monitor.Wait") ]
  expectLeft ref "n-volatile-yield" "volatile. prefix on non-memory-access instruction" (checkIlAtomicInstrs [IVolatile (ICall threadYieldSite)])
  case (writeDll (asmWith "w274ok" [yieldSleepM, mvarM]), renderIl (asmWith "w274ok" [yieldSleepM, mvarM])) of
    (Right bs, Right txt) -> do
      report ref "p-render" ("Thread::Yield" `isInfixOf` txt && "Thread::Sleep" `isInfixOf` txt && "Monitor::Wait" `isInfixOf` txt) "render"
      report ref "p-verify" (case verifyDll bs of Right _ -> True; Left _ -> False) "verifyDll"
      report ref "p-sim-yield-sleep" (evalMethod bs "w274YieldSleep" [] == Right (VInt 42)) (show (evalMethod bs "w274YieldSleep" []))
      report ref "p-sim-mvar" (evalMethod bs "w274MVar" [] == Right (VInt 7)) (show (evalMethod bs "w274MVar" []))
    (Left e, _) -> report ref "p-render" False e
    (_, Left e) -> report ref "p-render" False e
  case writeDll (asmWith "w274bad" [badM]) of
    Right bs -> expectLeft ref "n-bad-sleep-sim" "external call" (evalMethod bs "w274BadSleep" [])
    Left e -> report ref "n-bad-sleep-sim" False e
  fails <- readIORef ref; putStrLn ("W274 SUMMARY failures=" ++ show fails)
  if fails /= 0 then hPutStrLn stderr "w274-probe: FAILURES" >> exitFailure else return ()
"""
EXPECTED = ["p-yield-site", "p-sleep-site", "p-delay-frag", "p-delay-gate", "p-render", "p-verify", "p-sim-yield-sleep", "p-sim-mvar", "r-yield-frag", "r-put-waits", "p-peek-waits", "n-volatile-yield", "n-bad-sleep-sim"]
def _run(cmd, env, timeout):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_sites_arms_and_refusals(self):
        src = (CLR / "JstgToCil.hs").read_text(encoding="utf-8")
        rts = (CLR / "GhcClrRtsGen.hs").read_text(encoding="utf-8")
        for n in ("threadYieldSite = CallSite sysThread \"Yield\"", "threadSleepSite = CallSite sysThread \"Sleep\"", "ilThreadDelay ::", "(\"yield#\", []) -> Right (PairIt, TVoid, ilThreadYield)", "(\"delay#\", [arg]) ->", "Note [Blocking MVar Puts]"):
            with self.subTest(needle=n): self.assertIn(n, src + rts)
        for old in ('("yield#", []) -> Right (PairIt, TVoid, [])', '("delay#", [_]) -> Right (PairIt, TVoid, [])'):
            with self.subTest(absent=old): self.assertNotIn(old, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "JstgToCil.hs", CLR / "GhcClrRtsGen.hs", CLR / "CilSimOracle.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274s7b-")); (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W274Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.probe_bin = cls.tmp / "bin" / "w274-probe"
        cls.build = _run([str(ghc), "--make", "-O0", *FLAGS, "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package", "containers", "-inative-hs/clr", "-inative-hs/jstg", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.probe_bin)], cls.env, 900) if cls.ghc_ok else None
        cls.out = _run([str(cls.probe_bin)], cls.env, 300).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(cls_ghc_ok(self), "GHC unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:])
        self.assertIn("W274 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W274 {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
def cls_ghc_ok(self) -> bool: return bool(self.ghc_ok)
if __name__ == "__main__":
    unittest.main()
