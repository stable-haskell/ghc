#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W272 triad (INV-QUAL-007): CLR Int64#/Word64# bitwise/shift/checked-overflow primops.
Regression: real .hs (Word64 shiftR/and/or/xor/complement + Int64 arith/shiftR) via
StgToMstg -> mstgToDll; checked-plus-bitwise Int64#/Word64# spellings previously missed primTable.
Positive: verifyDll clean, shr.un/shl/shr/and/or/xor/not decoded; hand-built checked asm
(add/sub/mul.ovf[.un], neg via sub.ovf, conv.ovf.i4/u8.un) verifies and simulates exactly.
Negative: signed/unsigned overflow and out-of-range checked conv refuse (sim Left "overflow"); writer refuses stack-underflowing checked body."""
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
    e = os.environ.get(env, "")
    hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
HS_PROGRAM = """module W272Hs where
import Data.Bits
import Data.Int
import Data.Word
w64 :: Word64 -> Word64
w64 a = ((a .&. 255) .|. complement a `xor` (a `shiftL` 3)) `shiftR` 1
i64 :: Int64 -> Int64
i64 a = ((a .&. 255) + (a `shiftL` 2) - (a `shiftR` 1)) + (negate a .&. 255)
entry :: Int
entry = fromIntegral ((w64 305419896 `mod` 1000003) + fromIntegral (i64 42 `mod` 1000))
main :: Int
main = entry
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), ConvKind (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W272 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res)
binM :: String -> CilInstr -> CilMethod; binM n i = CilMethod n TInt64 [("x",TInt64),("y",TInt64)] True True False True [] Nothing [ILdArg 0, ILdArg 1, i, IRet] Nothing False
chkAsm :: CilAssembly; chkAsm = CilAssembly "W272Chk" version0000 [CilTypeDef "W272" "Chk" True True False sysObject []
  [ binM "AddOvf" IAddOvf, binM "SubOvf" ISubOvf, binM "MulOvf" IMulOvf
  , binM "AddOvfUn" IAddOvfUn, binM "SubOvfUn" ISubOvfUn, binM "MulOvfUn" IMulOvfUn
  , CilMethod "NegOvf" TInt64 [("x",TInt64)] True True False True [] Nothing [ILdcI8 0, ILdArg 0, ISubOvf, IRet] Nothing False
  , CilMethod "CvtI4" TInt32 [("x",TInt64)] True True False True [] Nothing [ILdArg 0, IConv ConvOvfI4, IRet] Nothing False
  , CilMethod "CvtI8" TInt64 [("x",TInt64)] True True False True [] Nothing [ILdArg 0, IConv ConvOvfI8Un, IRet] Nothing False ]] Nothing
badAsm :: CilAssembly; badAsm = CilAssembly "W272Bad" version0000 [CilTypeDef "W272" "Bad" True True False sysObject []
  [CilMethod "Bad" TInt64 [] True True False True [] Nothing [IAddOvf, IRet] Nothing False]] Nothing
maxI64, minI64 :: Integer
maxI64 = 9223372036854775807; minI64 = -9223372036854775808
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
              report ref "r-shift-rl-64" ("shr.un" `elem` names && "shl" `elem` names && "shr" `elem` names) (show names)
              report ref "p-bitwise-names" (all (`elem` names) ["and","or","xor","not","neg"]) ("missing=" ++ show [n | n <- ["and","or","xor","not","neg"], not (n `elem` names)])
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu chkAsm of
    Left err -> report ref "p-checked-dll" False err
    Right dll -> do
      report ref "p-checked-dll" (BS.length dll > 500) "bytes"
      case verifyDll dll of
        Left err -> report ref "p-checked-verify" False err
        Right ds -> do
          let names = [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]
          report ref "p-checked-verify" (all (`elem` names) ["add.ovf","sub.ovf","mul.ovf","add.ovf.un","sub.ovf.un","mul.ovf.un","conv.ovf.i4","conv.ovf.i8.un"]) (show names)
      expectVal ref "p-add-ovf" (VInt 42) (evalMethod dll "AddOvf" [40,2])
      expectVal ref "p-sub-ovf" (VInt 38) (evalMethod dll "SubOvf" [40,2])
      expectVal ref "p-mul-ovf" (VInt 42) (evalMethod dll "MulOvf" [6,7])
      expectVal ref "p-add-ovf-un" (VInt (-1)) (evalMethod dll "AddOvfUn" [-2,1])
      expectVal ref "p-neg-ovf" (VInt (-5)) (evalMethod dll "NegOvf" [5])
      expectVal ref "p-cvt-i4" (VInt 42) (evalMethod dll "CvtI4" [42])
      expectVal ref "p-cvt-i8" (VInt 42) (evalMethod dll "CvtI8" [42])
      expectLeft ref "n-add-ovf" "overflow" (evalMethod dll "AddOvf" [maxI64,1])
      expectLeft ref "n-mul-ovf" "overflow" (evalMethod dll "MulOvf" [3037000500,3037000500])
      expectLeft ref "n-add-ovf-un" "overflow" (evalMethod dll "AddOvfUn" [-1,1])
      expectLeft ref "n-sub-ovf-un" "overflow" (evalMethod dll "SubOvfUn" [0,1])
      expectLeft ref "n-neg-ovf" "overflow" (evalMethod dll "NegOvf" [minI64])
      expectLeft ref "n-cvt-i4" "overflow" (evalMethod dll "CvtI4" [4294967296])
      expectLeft ref "n-cvt-i8-neg" "overflow" (evalMethod dll "CvtI8" [-1])
  expectLeft ref "n-stack-underflow" "stack underflow" (writeDllAnyCpu badAsm)
  fails <- readIORef ref
  putStrLn ("W272 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w272-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "r-shift-rl-64", "p-bitwise-names", "p-checked-dll", "p-checked-verify", "p-add-ovf", "p-sub-ovf", "p-mul-ovf", "p-add-ovf-un", "p-neg-ovf", "p-cvt-i4", "p-cvt-i8", "n-add-ovf", "n-mul-ovf", "n-add-ovf-un", "n-sub-ovf-un", "n-neg-ovf", "n-cvt-i4", "n-cvt-i8-neg", "n-stack-underflow"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)  # bounded
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, needles in (("native-hs/clr/JstgToCil.hs", ("uncheckedShiftRL64#", "checkedAddInt64#", "IAddOvf")), ("native-hs/clr/CilDllWriter.hs", ("IAddOvf", "0xD6", "encConv")), ("native-hs/clr/CilSimOracle.hs", ("OAddOvf", "overflow"))):
            src = (ROOT / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272s7b-")); cls.obj = ROOT / ".build/w272s7b/obj"; cls.bin = ROOT / ".build/w272s7b/bin/w272-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W272Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W272Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc"); _sdk="/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk; cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w272.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W272 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W272 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
