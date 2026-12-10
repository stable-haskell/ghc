#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W273 triad (INV-QUAL-007): CLR MutVar# (IORef) + nested catch#/throwIO handling.
Regression: real .hs (new/write/atomicSwapMutVar# + nested catch#: inner act raiseIO#s,
inner handler rethrows via raiseIO#, outer handler answers 42) via StgToMstg -> mstgToDll;
inner handler result was projected (ldfld Item2) without HsExn discrimination, so a
reclicked carrier crashed/mispaired instead of reaching the outer catch#.
Positive: dll verifies, GhcMutVar/HsExn/CatchFrame call tokens present (>=3 HsExnIsExn: outer+inner act and handler discrimination);
hand MutVar New/Read/Write/Swap/CompareExchange eval exact.
Negative: oracle refuses null-MutVar Read and HsExnPayloadOf on a non-carrier."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w273s7c/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
def find_tool(env, which, default):
    try: _java_probe()
    except Exception: pass
    e = os.environ.get(env, ""); hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
HS_PROGRAM = """
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module W273C where
import GHC.Exts; import GHC.Prim; import GHC.Types (Any)
act1 :: State# RealWorld -> (# State# RealWorld, Int# #); act1 s = raiseIO# (I# 7#) s
hdl1 :: Any -> State# RealWorld -> (# State# RealWorld, Int# #); hdl1 _ s = raiseIO# (I# 99#) s
hdl2 :: Any -> State# RealWorld -> (# State# RealWorld, Int# #); hdl2 _ s = (# s, 42# #)
innerAct :: State# RealWorld -> (# State# RealWorld, Int# #); innerAct s = catch# act1 hdl1 s
entry :: Int; entry = case catch# innerAct hdl2 realWorld# of (# _s1, nv #) -> case newMutVar# (I# 40#) _s1 of (# s2, mv #) -> case writeMutVar# mv (I# 41#) s2 of s3 -> case atomicSwapMutVar# mv (I# 42#) s3 of (# s4, swapped #) -> case readMutVar# mv s4 of (# _s5, cur #) -> I# nv + cur + swapped
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import Data.Word (Word32)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import GhcClrRtsGen (rtsAssemblyName, rtsTypeDefs)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W273C " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "ok" }
expectAnyLeft :: IORef Int -> String -> Either String a -> IO ()
expectAnyLeft ref name res = case res of { Left err -> report ref name True (take 120 err); Right _ -> report ref name False "ok" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res)
mvRef :: CilTypeRef; mvRef = CilTypeRef Nothing rtsAssemblyName "GhcMutVar"; exnRef :: CilTypeRef; exnRef = CilTypeRef Nothing rtsAssemblyName "HsExn"
csNew, csRead, csWrite, csSwap, csCmpX, csPay :: CallSite
csNew = CallSite mvRef "New" False [] (TClass mvRef) [TObject]; csRead = CallSite mvRef "Read" False [] TObject [TClass mvRef]
csWrite = CallSite mvRef "Write" False [] TVoid [TClass mvRef, TObject]; csSwap = CallSite mvRef "Swap" False [] TObject [TClass mvRef, TObject]
csCmpX = CallSite mvRef "CompareExchange" False [] TObject [TClass mvRef, TObject, TObject]; csPay = CallSite exnRef "HsExnPayloadOf" False [] TObject [TObject]
mkM :: String -> [CilInstr] -> CilMethod; mkM n b = CilMethod n TInt64 [] True True False True [CilLocal (TClass mvRef) False, CilLocal TObject False] Nothing b Nothing False
boxI :: Int -> [CilInstr]; boxI v = [ILdcI8 (fromIntegral v), IBox TInt64]; unI :: [CilInstr]; unI = [IUnboxAny TInt64]
mvDef :: CilTypeDef; mvDef = CilTypeDef "W273C" "Mv" True True False sysObject []
  [ mkM "MvRead" (boxI 40 ++ [ICall csNew, IStLoc 0, ILdLoc 0, ICall csRead] ++ unI ++ [IRet])
  , mkM "MvWrite" (boxI 40 ++ [ICall csNew, IStLoc 0, ILdLoc 0] ++ boxI 41 ++ [ICall csWrite, ILdLoc 0, ICall csRead] ++ unI ++ [IRet])
  , mkM "MvSwap" (boxI 40 ++ [ICall csNew, IStLoc 0, ILdLoc 0] ++ boxI 41 ++ [ICall csSwap] ++ unI ++ [IRet])
  , mkM "MvCmpX" (boxI 10 ++ [ICall csNew, IStLoc 0, ILdLoc 0, ICall csRead, IStLoc 1, ILdLoc 0, ILdLoc 1] ++ boxI 99 ++ [ICall csCmpX] ++ unI ++ [ILdLoc 0, ICall csRead] ++ unI ++ [IAdd, IRet])
  , mkM "MvNullRead" ([ILdNull, ICall csRead] ++ unI ++ [IRet])
  , CilMethod "ExnBadPayload" TObject [] True True False True [] Nothing [ILdcI8 1, ICall csPay, IRet] Nothing False ]
mvAsm :: CilAssembly; mvAsm = CilAssembly "W273CMv" version0000 (rtsTypeDefs ++ [mvDef]) Nothing
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [hsFile, dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "entry", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1"] }
  compiled <- compileHsToMstg cfg [hsFile]
  case compiled of
    Left err -> report ref "r-real-hs-stgtomstg" False err
    Right [cm] -> do
      report ref "r-real-hs-stgtomstg" True (cmName cm)
      case mstgToDll (cmDirect cm) of
        Left err -> report ref "r-real-hs-dll" False err
        Right dll -> do
          report ref "r-real-hs-dll" True "mstgToDll"; BS.writeFile dllOut dll
          case verifyDll dll of
            Left err -> report ref "p-real-hs-verify" False err
            Right ds -> do
              let tokOf nm = [0x06000000 + fromIntegral rid | (rid, _, _, n) <- dsMethodDefs ds, n == nm] :: [Word32]
                  callsTo nm = length [() | b <- dsMethodBodies ds, i <- mbiInstrs b, Just t <- [diToken i], t `elem` tokOf nm]
              report ref "p-real-hs-verify" (BS.length dll > 1000) ("calls=" ++ show (callsTo "HsExnIsExn"))
              report ref "p-mutvar-memberrefs" (all (\nm -> callsTo nm >= 1) ["Read", "Write", "Swap"]) ("read=" ++ show (callsTo "Read") ++ " write=" ++ show (callsTo "Write") ++ " swap=" ++ show (callsTo "Swap"))
              report ref "p-catch-memberrefs" (callsTo "HsExnNew" >= 1 && callsTo "CatchPush" >= 1) ("exnnew=" ++ show (callsTo "HsExnNew") ++ " push=" ++ show (callsTo "CatchPush"))
              report ref "p-catch-isexn-nested" (callsTo "HsExnIsExn" >= 3) ("isexn=" ++ show (callsTo "HsExnIsExn"))
              report ref "p-entry-present" ("entry" `elem` [n | (_, _, _, n) <- dsMethodDefs ds]) "entry"
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu mvAsm of
    Left err -> report ref "p-mv-dll" False err
    Right dll -> do
      report ref "p-mv-dll" (BS.length dll > 1000) "bytes"
      case verifyDll dll of { Left err -> report ref "p-mv-verify" False err; Right _ -> report ref "p-mv-verify" True "ok" }
      expectVal ref "p-mv-read" (VInt 40) (evalMethod dll "MvRead" [])
      expectVal ref "p-mv-write" (VInt 41) (evalMethod dll "MvWrite" [])
      expectVal ref "p-mv-swap" (VInt 40) (evalMethod dll "MvSwap" [])
      expectVal ref "p-mv-cmpx" (VInt 109) (evalMethod dll "MvCmpX" [])
      expectAnyLeft ref "n-mv-null-read" (evalMethod dll "MvNullRead" [])
      expectLeft ref "n-exn-payload-noncarrier" "exception carrier" (evalMethod dll "ExnBadPayload" [])
  fails <- readIORef ref
  putStrLn ("W273C SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w273c-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "p-mutvar-memberrefs", "p-catch-memberrefs", "p-catch-isexn-nested", "p-entry-present", "p-mv-dll", "p-mv-verify", "p-mv-read", "p-mv-write", "p-mv-swap", "p-mv-cmpx", "n-mv-null-read", "n-exn-payload-noncarrier"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8")
        for n in ('"throw#"', "catch$handler$exn", "lowerCatch", '"newMutVar#"', '"atomicSwapMutVar#"', "raiseExn"): self.assertIn(n, j)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273s7c-")); cls.obj = ROOT / ".build/w273s7c/obj"; cls.bin = ROOT / ".build/w273s7c/bin/w273c-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W273CProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W273C.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w273c.dll"; cls.work = cls.tmp / "ghcwork"; pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W273C SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W273C {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
