#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W274 triad (INV-QUAL-007): CLR Weak#/mkWeak#/deRefWeak#/finalizeWeak# + GCHandle roots.
Regression: MSTG bridge emits makeHaskellWeak# (no JstgToCil arm, so a real Weak
program refused); finalizeWeak# only killed (Die), never invoked a Pap finalizer;
no HsGcHandle root carrier existed for FFI pinning. Positive: real .hs via
StgToMstg -> mstgToDll verifies with DeRefPair/Die/PapApply0 tokens; hand-CIL
oracle alive=1/dead=0, GCHandle round-trip, Free releases to null. Negative:
oracle refuses DeRefPair/TargetOf on a null weak/handle."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w274s7a/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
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
module W274A where
import GHC.Exts; import GHC.Prim
fin :: State# RealWorld -> (# State# RealWorld, Int #); fin s = (# s, I# 33# #)
entry :: Int; entry = case mkWeak# (I# 11#) (I# 22#) fin realWorld# of (# s1, wk #) -> case deRefWeak# wk s1 of (# s2, alive, _tv #) -> case finalizeWeak# wk s2 of (# s3, _ran, _fin2 #) -> case deRefWeak# wk s3 of (# _s4, alive2, _tv2 #) -> I# alive + I# alive2
entry2 :: Int; entry2 = case mkWeakNoFinalizer# (I# 5#) (I# 6#) realWorld# of (# s1, wk #) -> case deRefWeak# wk s1 of (# _s2, alive, _tv #) -> I# alive
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString as BS; import Data.Word (Word32)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), FieldRefSite (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import GhcClrRtsGen (rtsAssemblyName, rtsTypeDefs)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W274A " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectAnyLeft :: IORef Int -> String -> Either String a -> IO ()
expectAnyLeft ref name res = case res of { Left err -> report ref name True (take 120 err); Right _ -> report ref name False "ok" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res)
wkRef :: CilTypeRef; wkRef = CilTypeRef Nothing rtsAssemblyName "HsWeak"
ghRef :: CilTypeRef; ghRef = CilTypeRef Nothing rtsAssemblyName "HsGcHandle"
vt2Ref :: CilTypeRef; vt2Ref = CilTypeRef Nothing rtsAssemblyName "ValueTuple2"
csCtor, csPair, csDie, csAlloc, csTgt, csFree :: CallSite
csCtor = CallSite wkRef ".ctor" True [] TVoid [TObject, TObject, TObject]
csPair = CallSite wkRef "DeRefPair" False [] (TClass vt2Ref) [TClass wkRef]
csDie = CallSite wkRef "Die" False [] TVoid [TClass wkRef]
csAlloc = CallSite ghRef "Alloc" False [] (TClass ghRef) [TObject, TInt32]
csTgt = CallSite ghRef "TargetOf" False [] TObject [TClass ghRef]
csFree = CallSite ghRef "Free" False [] TVoid [TClass ghRef]
item1, item2 :: FieldRefSite; item1 = FieldRefSite vt2Ref "item1" TObject; item2 = FieldRefSite vt2Ref "item2" TObject
mkW :: String -> [CilInstr] -> CilMethod; mkW n b = CilMethod n TInt64 [] True True False True [CilLocal (TClass wkRef) False] Nothing b Nothing False
mkO :: String -> [CilInstr] -> CilMethod; mkO n b = CilMethod n TObject [] True True False True [CilLocal (TClass ghRef) False] Nothing b Nothing False
boxI :: Int -> [CilInstr]; boxI v = [ILdcI8 (fromIntegral v), IBox TInt64]
newWk :: [CilInstr]; newWk = boxI 11 ++ boxI 22 ++ boxI 33 ++ [INewObj csCtor, IStLoc 0]
aliveOf :: [CilInstr]; aliveOf = [ILdLoc 0, ICall csPair, ILdFld item2, IUnboxAny TInt64, IRet]
wkDef :: CilTypeDef; wkDef = CilTypeDef "W274A" "Wk" True True False sysObject []
  [ mkW "WkAlive" (newWk ++ aliveOf)
  , mkW "WkDead" (newWk ++ [ILdLoc 0, ICall csDie] ++ aliveOf)
  , mkO "WkTarget" (newWk ++ [ILdLoc 0, ICall csPair, ILdFld item1, IRet])
  , mkW "WkNullDeref" ([ILdNull, ICall csPair, ILdFld item2, IUnboxAny TInt64, IRet])
  , mkW "GhAlloc" (boxI 77 ++ [ILdcI4 1, ICall csAlloc, IStLoc 0, ILdLoc 0, ICall csTgt, IUnboxAny TInt64, IRet])
  , mkO "GhFreed" (boxI 88 ++ [ILdcI4 0, ICall csAlloc, IStLoc 0, ILdLoc 0, ICall csFree, ILdLoc 0, ICall csTgt, IRet])
  , mkO "GhNullTarget" ([ILdNull, ICall csTgt, IRet]) ]
wkAsm :: CilAssembly; wkAsm = CilAssembly "W274AWk" version0000 (rtsTypeDefs ++ [wkDef]) Nothing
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
              report ref "p-real-hs-verify" (BS.length dll > 1000) ("pair=" ++ show (callsTo "DeRefPair"))
              report ref "p-weak-memberrefs" (callsTo "DeRefPair" >= 2 && callsTo "Die" >= 1) ("pair=" ++ show (callsTo "DeRefPair") ++ " die=" ++ show (callsTo "Die"))
              report ref "p-finalize-pap" (callsTo "PapApply0" >= 1) ("pap0=" ++ show (callsTo "PapApply0"))
              report ref "p-entry-present" (all (`elem` [n | (_, _, _, n) <- dsMethodDefs ds]) ["entry", "entry2"]) "entry/entry2"
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu wkAsm of
    Left err -> report ref "p-wk-dll" False err
    Right dll -> do
      report ref "p-wk-dll" (BS.length dll > 1000) "bytes"
      case verifyDll dll of { Left err -> report ref "p-wk-verify" False err; Right _ -> report ref "p-wk-verify" True "ok" }
      expectVal ref "p-wk-alive" (VInt 1) (evalMethod dll "WkAlive" [])
      expectVal ref "p-wk-dead" (VInt 0) (evalMethod dll "WkDead" [])
      expectVal ref "p-wk-target" (VInt 22) (evalMethod dll "WkTarget" [])
      expectVal ref "p-gh-alloc" (VInt 77) (evalMethod dll "GhAlloc" [])
      expectVal ref "p-gh-freed" VNull (evalMethod dll "GhFreed" [])
      expectAnyLeft ref "n-wk-null-deref" (evalMethod dll "WkNullDeref" [])
      expectAnyLeft ref "n-gh-null-target" (evalMethod dll "GhNullTarget" [])
  readIORef ref >>= \fails -> putStrLn ("W274A SUMMARY failures=" ++ show fails) >> unless (fails == 0) (hPutStrLn stderr "w274a-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "p-weak-memberrefs", "p-finalize-pap", "p-entry-present", "p-wk-dll", "p-wk-verify", "p-wk-alive", "p-wk-dead", "p-wk-target", "p-gh-alloc", "p-gh-freed", "n-wk-null-deref", "n-gh-null-target"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), []); j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8"); g = (ROOT / "native-hs/clr/GhcClrRtsGen.hs").read_text(encoding="utf-8")
        for n in ('"makeHaskellWeak#"', '"gcHandleAlloc#"', "lowerFinalizeWeak"): self.assertIn(n, j)
        for n in ("hsGcHandleDef", '"TargetOf"', '"HsGcHandle"'): self.assertIn(n, g)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274s7a-")); cls.obj = ROOT / ".build/w274s7a/obj"; cls.bin = ROOT / ".build/w274s7a/bin/w274a-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W274AProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W274A.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w274a.dll"; cls.work = cls.tmp / "ghcwork"; pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W274A SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W274A {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
