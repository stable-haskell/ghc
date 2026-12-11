#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W279 triad (INV-QUAL-007): CLR explicit-stack exception unwind oracle (INV-STACK-001/005).
Regression: CilSimOracle refused every fat body carrying an EH section ("exception sections
unsupported"), decoded no leave (0xDD/0xDE), and failed every throw -- so no writeDllWithEh
dll could be sim-evaluated; CilDllWriter also encoded only the two boundary IBr exits of a
try/handler range as leave, leaving other exits as plain br (invalid out of a protected
region). Positive: nested Mask/CatchFrame push + MaskEnqueue + raise/catch (77+10+1+1=89),
deepUnwind 20000 (throw at base unwinds 20000 explicit frames, handler +1 = 778, zero host
overflow), tailBounce 50000 = 50000, verifyDll clean. Negative: uncaught throw, unbalanced
mask, truncated dll, unknown method, inverted EH region all fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def find_tool(env, which, default):
    if not _JAVA_FIRST:
        d = ROOT / ".build/w279-s9d/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
    e = os.environ.get(env, ""); hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")  # javac probe first
    w = shutil.which("ghc")
    if w: return w
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"; return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), Label (..), sysObject, version0000)
import CilDllWriter (EhRegion (..), PeFlavor (..), writeDllWithEh)
import CilSimOracle (OracleValue (..), evalMethod)
import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
rep :: IORef Int -> String -> Bool -> String -> IO ()
rep ref nm ok dt = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W279 " ++ nm ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 dt)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref nm want res = case res of { Left e -> rep ref nm (want `isInfixOf` e) ("got=" ++ take 120 e); Right _ -> rep ref nm False "unexpected success" }
met :: String -> CilType -> [(String, CilType)] -> [CilLocal] -> [CilInstr] -> CilMethod
met nm ret ps locs body = CilMethod nm ret ps True True False True locs Nothing body Nothing False
site :: String -> String -> CilType -> [CilType] -> CallSite
site ty m ret ps = CallSite (CilTypeRef Nothing "W" ty) m False [] ret ps
excRef :: CilTypeRef; excRef = CilTypeRef (Just "mscorlib") "System" "Exception"
l32 :: [CilLocal]; l32 = [CilLocal TInt32 False, CilLocal TInt32 False]
voidStub :: String -> CilMethod
voidStub nm = met nm TVoid [] [] [IRet]
maskPush, catchPush, catchPop :: CallSite
maskPush = site "MaskFrame" "MaskPush" TVoid []; catchPush = site "CatchFrame" "CatchPush" TVoid []; catchPop = site "CatchFrame" "CatchPop" TVoid []
maskPop :: CallSite; maskPop = site "MaskFrame" "MaskPop" TInt32 []
maskEnq :: CallSite; maskEnq = site "MaskFrame" "MaskEnqueue" TVoid [TInt32]
deepSite, tailSite :: CallSite
deepSite = site "T" "deepUnwind" TInt32 [TInt32]; tailSite = site "T" "tailBounce" TInt32 [TInt32]
nestedBody :: [CilInstr]
nestedBody =
  [ ICall maskPush, ICall catchPush, ILdcI4 77, ICall maskEnq
  , ILabel (Label "t1"), ILdcI4 10, IThrow, IBr (Label "e1")
  , ILabel (Label "h1"), IStLoc 1, ICall catchPop, ICall maskPop, ILdLoc 1, IAdd, IStLoc 0, IBr (Label "e1")
  , ILabel (Label "e1"), ILabel (Label "t2"), ILdLoc 0, ILdcI4 1, IAdd, IThrow, IBr (Label "e2")
  , ILabel (Label "h2"), ILdcI4 1, IAdd, IStLoc 0, IBr (Label "e2")
  , ILabel (Label "e2"), ILdLoc 0, IRet ]
deepBody :: [CilInstr]
deepBody =
  [ ILabel (Label "td"), ILdArg 0, ILdcI4 0, ICeq, IBrTrue (Label "zero")
  , ILdArg 0, ILdcI4 1, ISub, ICall deepSite, IStLoc 0, IBr (Label "ed")
  , ILabel (Label "zero"), ILdcI4 777, IThrow, IBr (Label "ed")
  , ILabel (Label "hd"), ILdcI4 1, IAdd, IStLoc 0, IBr (Label "ed")
  , ILabel (Label "ed"), ILdLoc 0, IRet ]
tailBody :: [CilInstr]
tailBody = [ILdArg 0, ILdcI4 0, ICeq, IBrFalse (Label "rec"), ILdcI4 0, IRet, ILabel (Label "rec"), ILdArg 0, ILdcI4 1, ISub, ICall tailSite, ILdcI4 1, IAdd, IRet]
asm :: CilAssembly
asm = CilAssembly "w279unwind" version0000
  [ CilTypeDef "W" "T" True True False sysObject []
      [ met "nestedMaskCatch" TInt32 [] l32 nestedBody
      , met "deepUnwind" TInt32 [("n", TInt32)] [CilLocal TInt32 False] deepBody
      , met "tailBounce" TInt32 [("n", TInt32)] [] tailBody
      , met "uncaught" TInt32 [] [] [ILdcI4 9, IThrow, ILdcI4 0, IRet]
      , met "unbalanced" TInt32 [] [] [ICall maskPush, ILdcI4 3, IRet] ]
  , CilTypeDef "W" "MaskFrame" True True False sysObject []
      [ voidStub "MaskPush", met "MaskPop" TInt32 [] [] [ILdcI4 0, IRet], met "MaskEnqueue" TVoid [("v", TInt32)] [] [IRet] ]
  , CilTypeDef "W" "CatchFrame" True True False sysObject []
      [ voidStub "CatchPush", voidStub "CatchPop"] ] Nothing
r1, r2, rd :: EhRegion
r1 = EhRegion (Label "t1") (Label "h1") (Label "e1") excRef 0
r2 = EhRegion (Label "t2") (Label "h2") (Label "e2") excRef 0
rd = EhRegion (Label "td") (Label "hd") (Label "ed") excRef 0
ehMap :: [((String, String, String), [EhRegion])]
ehMap = [(("W", "T", "nestedMaskCatch"), [r1, r2]), (("W", "T", "deepUnwind"), [rd])]
badAsm :: Either String BS.ByteString
badAsm = writeDllWithEh Pe64 [(("W", "T", "nestedMaskCatch"), [r1 { ehHandlerStart = ehTryStart r1 }])] asm
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  _args <- getArgs
  case writeDllWithEh Pe64 ehMap asm of
    Left e -> rep ref "r-writer" False e
    Right dll -> do
      rep ref "r-writer" (BS.length dll > 1000) ("bytes=" ++ show (BS.length dll))
      case verifyDll dll of
        Left e -> rep ref "p-verify" False e
        Right ds -> do
          rep ref "p-verify" True ""
          let deepRvas = [rva | (_, rva, _, nm) <- dsMethodDefs ds, nm == "deepUnwind"]
              deepLeaves = length [i | b <- dsMethodBodies ds, mbiRva b `elem` deepRvas, i <- mbiInstrs b, diName i `elem` ["leave", "leave.s"]]
              clauses = sum [length (mbiHandlers b) | b <- dsMethodBodies ds]
          rep ref "p-eh-clauses-leaves" (clauses >= 3 && deepLeaves >= 3) ("clauses=" ++ show clauses ++ " deepLeaves=" ++ show deepLeaves)
      rep ref "p-sim-nested" (evalMethod dll "nestedMaskCatch" [] == Right (VInt 89)) (show (evalMethod dll "nestedMaskCatch" []))
      rep ref "p-sim-deep" (evalMethod dll "deepUnwind" [20000] == Right (VInt 778)) (show (evalMethod dll "deepUnwind" [20000]))
      rep ref "p-sim-tail" (evalMethod dll "tailBounce" [50000] == Right (VInt 50000)) (show (evalMethod dll "tailBounce" [50000]))
      expectLeft ref "n-uncaught" "uncaught" (evalMethod dll "uncaught" [])
      expectLeft ref "n-unbalanced" "unbalanced" (evalMethod dll "unbalanced" [])
      expectLeft ref "n-missing" "no method named" (evalMethod dll "noSuchMethod" [])
      case verifyDll (BS.take 100 dll) of { Left e -> rep ref "n-truncated" ("unexpected end of file" `isInfixOf` e) (take 80 e); Right _ -> rep ref "n-truncated" False "ok" }
  expectLeft ref "n-writer-inverted" "EH" badAsm
  fails <- readIORef ref
  putStrLn ("W279 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w279-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-writer", "p-verify", "p-eh-clauses-leaves", "p-sim-nested", "p-sim-deep", "p-sim-tail", "n-uncaught", "n-unbalanced", "n-missing", "n-truncated", "n-writer-inverted"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        o = (ROOT / "native-hs/clr/CilSimOracle.hs").read_text(encoding="utf-8"); w = (ROOT / "native-hs/clr/CilDllWriter.hs").read_text(encoding="utf-8")
        for src, needles in ((o, ("mcEh", "OLeave", "uncaught throw", "parseEhSections")), (w, ("ehLeavesOf", "resolveEhRegion"))):
            for n in needles: self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__), ROOT / "native-hs/clr/CilSimOracle.hs", ROOT / "native-hs/clr/CilDllWriter.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w279-s9d-")); cls.obj = ROOT / ".build/w279-s9d/obj"; cls.bin = ROOT / ".build/w279-s9d/bin/w279-probe"; cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W279Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers"]
        cls.build = _run([cls.ghc, "--make", "-O1", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W279 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W279 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
