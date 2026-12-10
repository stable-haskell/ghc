#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W273 triad (INV-QUAL-007): CLR recursive ADT closures, switch dispatch, ByteArray# copy/compare.
Regression: real .hs (recursive Tree, dense Small ADT/Int cases, ByteArray# copy/compare primops)
via StgToMstg -> mstgToDll; dense prim case used a beq chain, GhcByteArray.Copy overlapped low-to-high.
Positive: real dll verifies with >=2 switches; prim-switch/copy (aligned + memmove overlap) eval exact.
Negative: copy OOB oracle-refuses ("out of range"); dangling switch label writer-refuses."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def find_tool(env, which, default):
    _JAVA_FIRST.append("java")
    try: resolve_javac()
    except Exception: pass
    e = os.environ.get(env, ""); hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
HS_PROGRAM = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module W273Hs where
import GHC.Exts; import GHC.Prim
data Tree = Leaf | Node Tree Int Tree
data Small = S0|S1|S2|S3|S4|S5|S6|S7
sumTree :: Tree -> Int; sumTree Leaf = 0; sumTree (Node l v r) = sumTree l + v + sumTree r
smallVal :: Small -> Int; smallVal S0=10; smallVal S1=11; smallVal S2=12; smallVal S3=13; smallVal S4=14; smallVal S5=15; smallVal S6=16; smallVal S7=17
primSwitch :: Int -> Int; primSwitch x = case x of {0->10;1->11;2->12;3->13;4->14;5->15;6->16;7->17; _->99}
buildRec :: Int -> Tree; buildRec n = go n where go k = case k of {0 -> Leaf; _ -> Node (go (k-1)) k Leaf}
new16 :: State# s -> (# State# s, MutableByteArray# s #); new16 s = newByteArray# 16# s
freezeBA :: MutableByteArray# s -> State# s -> (# State# s, ByteArray# #); freezeBA a s = unsafeFreezeByteArray# a s
baEntry :: Int; baEntry = case new16 realWorld# of { (# s1, marr #) -> case writeWord8Array# marr 0# (wordToWord8# (int2Word# 65#)) s1 of s2 -> case writeWord8Array# marr 1# (wordToWord8# (int2Word# 66#)) s2 of s3 -> case new16 s3 of { (# s4, marr2 #) -> case copyMutableByteArray# marr 0# marr2 4# 2# s4 of s5 -> case freezeBA marr2 s5 of { (# s6, barr2 #) -> case freezeBA marr s6 of { (# s7, barr #) -> case copyByteArray# barr 0# marr2 8# 2# s7 of s8 -> case indexWord8Array# barr2 4# of w -> case compareByteArrays# barr2 4# barr 0# 2# of c -> I# (word2Int# (word8ToWord# w)) + I# c + primSwitch 3 + smallVal S5 + sumTree (buildRec 4) } } } }
entry :: Int; entry = baEntry
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), Label (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import GhcClrRtsGen (rtsAssemblyName, rtsTypeDefs)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W273 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res); baRef :: CilTypeRef; baRef = CilTypeRef Nothing rtsAssemblyName "GhcByteArray"
baTy :: CilType; baTy = TClass baRef
csNew, csGetB, csSetB, csCopy :: CallSite; csNew = CallSite baRef "New" False [] baTy [TInt32]
csGetB = CallSite baRef "GetByte" False [] TInt64 [baTy, TInt64]; csSetB = CallSite baRef "SetByte" False [] TVoid [baTy, TInt64, TInt64]; csCopy = CallSite baRef "Copy" False [] TVoid [baTy, TInt64, baTy, TInt64, TInt64]; mkM :: String -> [CilInstr] -> CilMethod; mkM n b = CilMethod n TInt64 [] True True False True [CilLocal baTy False, CilLocal baTy False] Nothing b Nothing False
setB :: Int -> Int -> Int -> [CilInstr]; setB s i v = [ILdLoc (fromIntegral s), ILdcI8 (fromIntegral i), ILdcI8 (fromIntegral v), ICall csSetB]
getB :: Int -> Int -> [CilInstr]; getB s i = [ILdLoc (fromIntegral s), ILdcI8 (fromIntegral i), ICall csGetB]; newA :: Int -> [CilInstr]; newA s = [ILdcI4 16, ICall csNew, IStLoc (fromIntegral s)]; copyBA :: Int -> Int -> Int -> Int -> Int -> [CilInstr]; copyBA s so d doff n = [ILdLoc (fromIntegral s), ILdcI8 (fromIntegral so), ILdLoc (fromIntegral d), ILdcI8 (fromIntegral doff), ILdcI8 (fromIntegral n), ICall csCopy]
baTestDef :: CilTypeDef; baTestDef = CilTypeDef "W273" "Ba" True True False sysObject []
  [ mkM "BACopyAligned" (newA 0 ++ concatMap (\i -> setB 0 i (10 + i)) [0 .. 7] ++ newA 1 ++ copyBA 0 0 1 8 8 ++ getB 1 8 ++ [IRet])
  , mkM "BAOverlap" (newA 0 ++ concatMap (\i -> setB 0 i (10 + i)) [0 .. 7] ++ copyBA 0 0 0 2 6 ++ getB 0 2 ++ getB 0 7 ++ [ILdcI8 10, IMul, IAdd, IRet])
  , mkM "BACopyOOB" (newA 0 ++ newA 1 ++ copyBA 0 0 1 8 16 ++ [ILdcI8 0, IRet]) ]
baAsm :: CilAssembly; baAsm = CilAssembly "W273Ba" version0000 (rtsTypeDefs ++ [baTestDef]) Nothing
swLabels :: [Label]; swLabels = [Label ("sw" ++ show i) | i <- [(0 :: Int) .. 7]]; swBody :: [CilInstr]; swBody = [ILdArg 0, ISwitch swLabels, IBr (Label "swdef")]
  ++ concatMap (\i -> [ILabel (swLabels !! i), ILdcI8 (fromIntegral (10 + i)), IRet]) [(0 :: Int) .. 7]
  ++ [ILabel (Label "swdef"), ILdcI8 99, IRet]
swAsm :: CilAssembly; swAsm = CilAssembly "W273Sw" version0000 [CilTypeDef "W273" "Sw" True True False sysObject [] [CilMethod "PrimSwitch" TInt64 [("x", TInt64)] True True False True [] Nothing swBody Nothing False]] Nothing
badSwAsm :: CilAssembly; badSwAsm = CilAssembly "W273Bad" version0000 [CilTypeDef "W273" "Bad" True True False sysObject [] [CilMethod "BadSw" TInt64 [("x", TInt64)] True True False True [] Nothing [ILdArg 0, ISwitch [Label "nope"], IRet] Nothing False]] Nothing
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
          report ref "r-real-hs-dll" True "mstgToDll"
          BS.writeFile dllOut dll
          case verifyDll dll of
            Left err -> report ref "p-real-hs-verify" False err
            Right ds -> do
              let names = [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]
              report ref "p-real-hs-verify" (BS.length dll > 1000) (show (length names))
              report ref "r-switch-dispatch" (length (filter (== "switch") names) >= 2) ("switches=" ++ show (length (filter (== "switch") names)))
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu swAsm of
    Left err -> report ref "p-prim-switch-dll" False err
    Right dll -> do
      report ref "p-prim-switch-dll" (BS.length dll > 500) "bytes"
      case verifyDll dll of
        Left err -> report ref "p-prim-switch-verify" False err
        Right ds -> report ref "p-prim-switch-verify" ("switch" `elem` [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]) "switch"
      expectVal ref "p-prim-sw-3" (VInt 13) (evalMethod dll "PrimSwitch" [3])
      expectVal ref "p-prim-sw-7" (VInt 17) (evalMethod dll "PrimSwitch" [7])
      expectVal ref "p-prim-sw-def" (VInt 99) (evalMethod dll "PrimSwitch" [8])
      expectVal ref "p-prim-sw-neg" (VInt 99) (evalMethod dll "PrimSwitch" [-1])
  case writeDllAnyCpu baAsm of
    Left err -> report ref "p-ba-dll" False err
    Right dll -> do
      report ref "p-ba-dll" (BS.length dll > 1000) "bytes"
      case verifyDll dll of
        Left err -> report ref "p-ba-verify" False err
        Right _ -> report ref "p-ba-verify" True "verified"
      expectVal ref "p-ba-copy-aligned" (VInt 10) (evalMethod dll "BACopyAligned" [])
      expectVal ref "p-ba-copy-overlap" (VInt 160) (evalMethod dll "BAOverlap" [])
      expectLeft ref "n-ba-copy-oob" "out of range" (evalMethod dll "BACopyOOB" [])
  expectLeft ref "n-switch-dangling" "unresolved branch label" (writeDllAnyCpu badSwAsm)
  fails <- readIORef ref
  putStrLn ("W273 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w273-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "r-switch-dispatch", "p-prim-switch-dll", "p-prim-switch-verify", "p-prim-sw-3", "p-prim-sw-7", "p-prim-sw-def", "p-prim-sw-neg", "p-ba-dll", "p-ba-verify", "p-ba-copy-aligned", "p-ba-copy-overlap", "n-ba-copy-oob", "n-switch-dangling"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, needles in (("native-hs/clr/JstgToCil.hs", ("usePrimSwitch", "ISwitch [lbl | (lbl, _, _, _)", "isMetaGlobal")), ("native-hs/clr/GhcClrRtsGen.hs", ("copy$backLoop", "copy$fwd")), ("native-hs/clr/CilDllWriter.hs", ("unresolved branch label",))):
            src = (ROOT / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273s7a-")); cls.obj = ROOT / ".build/w273s7a/obj"; cls.bin = ROOT / ".build/w273s7a/bin/w273-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True); probe = cls.tmp / "W273Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W273Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        probe = cls.tmp / "W273Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W273Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc"); _sdk="/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk; cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w273.dll"; cls.work = cls.tmp / "ghcwork"; pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W273 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W273 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
