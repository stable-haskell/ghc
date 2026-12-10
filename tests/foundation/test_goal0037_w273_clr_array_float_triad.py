#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W273 triad (INV-QUAL-007): CLR Array#/MutableArray# clone/freeze slice ops + Double#/Float# atan2/float2Word#.
Regression: real .hs (cloneMutableArray# slice, freezeArray# off/len, cloneArray# pure slice, indexArray#,
+##/*##/sqrtDouble#/==##/<## and plusFloat#/timesFloat#/sqrtFloat#/eqFloat#/float2Int#) via StgToMstg -> mstgToDll;
clone*/freeze* arms took a single whole-array argument (arity mismatch on the pinned 9.14 (arr,off,len) shapes),
and atan2Double#/atan2Float#/foreign atan2,atan2f + float2Word# had no CLR lowering at all.
Positive: dll verifies (PE), "Clone" in metadata strings; hand Ast atan2Double#/atan2Float#/foreign atan2 and
float2Word# lower to Atan2/conv.u8 and verify.
Negative: cloneArray# 2-arg, atan2Double# 1-arg, float2Word# 2-arg and safe-ccall atan2 refuse loudly."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w273s7e/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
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
module W273E where
import GHC.Exts
arrEntry :: Int
arrEntry = runRW# (\\s1 -> case newArray# 3# (I# 11#) s1 of (# s2, a #) -> case writeArray# a 1# (I# 42#) s2 of s3 -> case cloneMutableArray# a 1# 2# s3 of (# s4, b #) -> case readArray# b 0# s4 of (# s5, v #) -> v)
cloneEntry :: Int
cloneEntry = runRW# (\\s1 -> case newArray# 3# (I# 0#) s1 of (# s2, a #) -> case writeArray# a 2# (I# 33#) s2 of s3 -> case freezeArray# a 0# 3# s3 of (# s4, f #) -> case indexArray# (cloneArray# f 1# 2#) 1# of (# v #) -> v)
dEntry :: Int
dEntry = case (16.0 :: Double) of D# v -> I# (double2Int# ((v +## 2.0##) *## sqrtDouble# v)) + I# (v ==## v) + I# (v <## 100.0##)
fEntry :: Int
fEntry = case (4.0 :: Float) of F# v -> I# (float2Int# (plusFloat# v (timesFloat# v (sqrtFloat# v)))) + I# (eqFloat# v v)
entry :: Int
entry = arrEntry + cloneEntry + dEntry + fEntry
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS; import qualified Data.ByteString.Char8 as BSC
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilDllWriter (writeDllAnyCpu)
import InTreeMstgPipeline (CompiledModule (..), compileHsToMstg, defaultInTreeConfig, InTreeConfig (..))
import JstgToCil (lowerDocWithName)
import Jstg.Ast (AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), Entity (..))
import MstgToCilDll (mstgToDll); import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W273E " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "ok" }
gId :: String -> AstIdent; gId n = AstIdent BindingEntity (Just "clr-kernels") (Just "Kernels") "v" n Nothing Nothing
topB :: String -> AstBinder; topB n = AstBinder (gId n) [AstRep "lifted"] (Just True)
dArg :: String -> AstArg; dArg h = AstLitArg (DoubleBits h)
iArg :: Integer -> AstArg; iArg k = AstLitArg (NumberLiteral "int" (show k))
vArg :: AstArg; vArg = AstVar (gId "void#")
docOf :: AstBind -> AstDoc; docOf b = AstDoc "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False [b]] [] [] []
primBind :: String -> String -> [AstArg] -> [AstRep] -> AstBind
primBind n p a r = AstBind (topB n) (AstClosure "reentrant" "current" [] [] (AstOp (PrimOp p) a r Nothing) (Just r) Nothing)
frnBind :: String -> String -> String -> [AstArg] -> [AstRep] -> AstBind
frnBind n sf lab a r = AstBind (topB n) (AstClosure "reentrant" "current" [] [] (AstOp (ForeignStatic "ccall" sf lab True) a r Nothing) (Just r) Nothing)
dRep, fRep, iRep :: [AstRep]; dRep = [AstRep "double"]; fRep = [AstRep "float"]; iRep = [AstRep "int"]
oneD, twoD :: String; oneD = "3ff0000000000000"; twoD = "4000000000000000"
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
            Right _ -> report ref "p-real-hs-verify" (BS.length dll > 1000) "bytes>1000"
          report ref "p-clone-metadata" (BSC.pack "Clone" `BS.isInfixOf` dll) "Clone in strings heap"
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  let posDocs = [ ("p-atan2d-prim", "Atan2", docOf (primBind "atan2d" "atan2Double#" [dArg oneD, dArg twoD] dRep))
                , ("p-atan2f-prim", "Atan2", docOf (primBind "atan2f" "atan2Float#" [dArg oneD, dArg twoD] fRep))
                , ("p-atan2-foreign", "Atan2", docOf (frnBind "atan2x" "unsafe" "atan2" [dArg oneD, dArg twoD, vArg] dRep))
                , ("p-atan2f-foreign", "Atan2", docOf (frnBind "atan2fx" "unsafe" "atan2f" [dArg oneD, dArg twoD, vArg] fRep))
                , ("p-float2word", "ConvU8", docOf (primBind "f2w" "float2Word#" [dArg "4045000000000000"] iRep)) ]
  mapM_ (\(nm, want, doc) -> checkAsmW ref nm want doc) posDocs
  expectLeft ref "n-clone-arity" "cloneArray#" (lowerDocWithName "W273E" (docOf (primBind "badclone" "cloneArray#" [iArg 1, iArg 2] [AstRep "lifted"])))
  expectLeft ref "n-atan2-arity" "atan2Double#" (lowerDocWithName "W273E" (docOf (primBind "badatan" "atan2Double#" [dArg oneD] dRep)))
  expectLeft ref "n-float2word-arity" "float2Word#" (lowerDocWithName "W273E" (docOf (primBind "badf2w" "float2Word#" [dArg oneD, dArg twoD] iRep)))
  expectLeft ref "n-atan2-safe" "atan2" (lowerDocWithName "W273E" (docOf (frnBind "badatans" "safe" "atan2" [dArg oneD, dArg twoD, vArg] dRep)))
  fails <- readIORef ref
  putStrLn ("W273E SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w273e-probe: FAILURES" >> exitFailure)
checkAsmW :: IORef Int -> String -> String -> AstDoc -> IO ()
checkAsmW ref name want doc = case lowerDocWithName "W273E" doc of
  Left e -> report ref name False e
  Right asm -> if want `isInfixOf` show asm then case writeDllAnyCpu asm of
    { Left e -> report ref name False e; Right dll -> case verifyDll dll of { Left e -> report ref name False e; Right _ -> report ref name True "verify-ok" } }
    else report ref name False ("missing " ++ want ++ " in " ++ take 120 (show asm))
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "p-clone-metadata", "p-atan2d-prim", "p-atan2f-prim", "p-atan2-foreign", "p-atan2f-foreign", "p-float2word", "n-clone-arity", "n-atan2-arity", "n-float2word-arity", "n-atan2-safe"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8"); g = (ROOT / "native-hs/clr/GhcClrRtsGen.hs").read_text(encoding="utf-8")
        for n in ("ghcArrayClone", '"cloneArray#"', '"cloneMutableArray#"', '"freezeArray#"', '"atan2Double#"', '"float2Word#"', "lowerAtan2Call"): self.assertIn(n, j)
        self.assertIn('"Clone"', g)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273s7e-")); cls.obj = ROOT / ".build/w273s7e/obj"; cls.bin = ROOT / ".build/w273s7e/bin/w273e-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W273EProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W273EHs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w273e.dll"; cls.work = cls.tmp / "ghcwork"; pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W273E SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W273E {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
