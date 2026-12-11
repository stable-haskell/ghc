#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W281 triad (INV-QUAL-007): CLR Float#/Double# math, NaN-safe comparisons, decoders. Regression: <=##/>=## as negated cgt/clt gave NaN<=x / NaN>=x = 1; fix is (a<b)||(a==b) / (a>b)||(a==b) via locals.
Positive: real .hs verifies + hand-asm NaN/eq/inf/arith simulate exactly. Negative: old sequence yields 1 on NaN; writer refuses IOr underflow. (FLAGS: -Wall -Werror, scoped -Wno-error=pattern-namespace-specifier for the pre-existing frontend adapter.)"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-error=pattern-namespace-specifier"]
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
HS_PROGRAM = """module W281Hs where
import GHC.Float (decodeFloat)
nanD :: Double; nanD = 0/0
bits :: Int
bits = (if nanD <= 1 then 1 else 0) + (if nanD >= 1 then 2 else 0) + (if nanD == nanD then 4 else 0) + (if nanD /= nanD then 8 else 0)
  + (if (1::Double) <= 2 then 16 else 0) + (if (2::Double) >= 2 then 32 else 0) + (if (1::Float) <= 2 then 64 else 0) + (if (1.5::Float) < 2.5 then 128 else 0)
entry :: Int
entry = let e1 = snd (decodeFloat (1.5::Float)); e2 = snd (decodeFloat (2.5::Double))
            d = ((1.5+2.25)*2-1) :: Double; f = ((1.5+2.25)*2-1) :: Float
        in bits + floor d + floor f + floor (negate f) + e1 + e2 + sinD d
sinD :: Double -> Int; sinD x = floor (sin (negate x) * 1000)
main :: Int; main = entry
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Environment (getArgs); import System.Exit (exitFailure); import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import qualified Data.ByteString as BS
import CilAst (CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..), CilType (..), CilTypeDef (..), ConvKind (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W281 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res)
nanD, infD :: Double; nanD = 0/0; infD = 1/0
cmpM :: String -> Double -> Double -> [CilInstr] -> CilMethod
cmpM n x y seqn = CilMethod n TInt64 [] True True False True [CilLocal TFloat64 False, CilLocal TFloat64 False] Nothing
  ([ILdcR8 x, IStLoc 0, ILdcR8 y, IStLoc 1] ++ seqn ++ [IConv ConvI8, IRet]) Nothing False
ab :: CilInstr -> [CilInstr]; ab i = [ILdLoc 0, ILdLoc 1, i]
leSeq, geSeq, oldLeSeq :: [CilInstr]
leSeq = ab IClt ++ ab ICeq ++ [IOr]; geSeq = ab ICgt ++ ab ICeq ++ [IOr]
oldLeSeq = ab ICgt ++ [ILdcI4 0, ICeq]
chkAsm :: CilAssembly; chkAsm = CilAssembly "W281Chk" version0000 [CilTypeDef "W281" "Chk" True True False sysObject []
  [ cmpM "NanLe" nanD 1 leSeq, cmpM "NanGe" nanD 1 geSeq, cmpM "NanEq" nanD nanD (ab ICeq)
  , cmpM "NanNe" nanD nanD (ab ICeq ++ [ILdcI4 0, ICeq]), cmpM "NanLt" nanD 1 (ab IClt)
  , cmpM "NanGt" nanD 1 (ab ICgt), cmpM "LeTrue" 1 2 leSeq, cmpM "LeEq" 2 2 leSeq
  , cmpM "GeEq" 2 2 geSeq, cmpM "LtInf" 1 infD (ab IClt), cmpM "OldLe" nanD 1 oldLeSeq
  , CilMethod "Arith" TFloat64 [] True True False True [] Nothing [ILdcR8 1.5, ILdcR8 2.25, IAdd, ILdcR8 2, IMul, ILdcR8 1, ISub, IRet] Nothing False
  , CilMethod "NegD" TFloat64 [] True True False True [] Nothing [ILdcR8 2.5, INeg, IRet] Nothing False ]] Nothing
badAsm :: CilAssembly; badAsm = CilAssembly "W281Bad" version0000 [CilTypeDef "W281" "Bad" True True False sysObject []
  [CilMethod "Bad" TInt64 [] True True False True [] Nothing [IOr, IRet] Nothing False]] Nothing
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
              let bodies = [map diName (mbiInstrs b) | b <- dsMethodBodies ds]
                  names = concat bodies
              report ref "p-real-hs-verify" (BS.length dll > 1000) (show (length names))
              report ref "r-nan-le-seq" (any (\ns -> ["ceq","or"] `isInfixOf` ns && "clt" `elem` takeWhile (/= "ceq") ns) bodies) "clt..ceq,or"
              report ref "r-nan-ge-seq" (any (\ns -> ["ceq","or"] `isInfixOf` ns && "cgt" `elem` takeWhile (/= "ceq") ns) bodies) "cgt..ceq,or"
              report ref "p-float-math-names" (all (`elem` names) ["add","sub","mul","neg","ldc.r8"]) ("missing=" ++ show [n | n <- ["add","sub","mul","neg","ldc.r8"], not (n `elem` names)])
              report ref "p-decode-names" ("shr.un" `elem` names && "call" `elem` names) "shr.un+call for decoders"
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu chkAsm of
    Left err -> report ref "p-chk-dll" False err
    Right dll -> do
      report ref "p-chk-dll" (BS.length dll > 500) "bytes"
      case verifyDll dll of
        Left err -> report ref "p-chk-verify" False err
        Right ds -> do
          let names = [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]
          report ref "p-chk-verify" (all (`elem` names) ["clt","cgt","ceq","or","ldc.r8","add","sub","mul","neg"]) (show names)
      expectVal ref "p-nan-le" (VInt 0) (evalMethod dll "NanLe" []); expectVal ref "p-nan-ge" (VInt 0) (evalMethod dll "NanGe" [])
      expectVal ref "p-nan-eq" (VInt 0) (evalMethod dll "NanEq" []); expectVal ref "p-nan-ne" (VInt 1) (evalMethod dll "NanNe" [])
      expectVal ref "p-nan-lt" (VInt 0) (evalMethod dll "NanLt" []); expectVal ref "p-nan-gt" (VInt 0) (evalMethod dll "NanGt" [])
      expectVal ref "p-le-true" (VInt 1) (evalMethod dll "LeTrue" [])
      expectVal ref "p-le-eq" (VInt 1) (evalMethod dll "LeEq" []); expectVal ref "p-ge-eq" (VInt 1) (evalMethod dll "GeEq" [])
      expectVal ref "p-lt-inf" (VInt 1) (evalMethod dll "LtInf" [])
      expectVal ref "p-arith" (VDouble 6.5) (evalMethod dll "Arith" []); expectVal ref "p-neg" (VDouble (-2.5)) (evalMethod dll "NegD" [])
      expectVal ref "n-old-le-nan" (VInt 1) (evalMethod dll "OldLe" [])
  expectLeft ref "n-stack-underflow" "stack underflow" (writeDllAnyCpu badAsm)
  fails <- readIORef ref
  putStrLn ("W281 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w281-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "r-nan-le-seq", "r-nan-ge-seq", "p-float-math-names", "p-decode-names", "p-chk-dll", "p-chk-verify", "p-nan-le", "p-nan-ge", "p-nan-eq", "p-nan-ne", "p-nan-lt", "p-nan-gt", "p-le-true", "p-le-eq", "p-ge-eq", "p-lt-inf", "p-arith", "p-neg", "n-old-le-nan", "n-stack-underflow"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, needles in (("native-hs/clr/JstgToCil.hs", ("isFloatCmp", "lowerFloatCmp", "NaN-safe Float Comparisons", "decodeFloat_Int#", "decodeDouble_2Int#")), ("native-hs/clr/CilDllWriter.hs", ("ldcR8Bytes", "castDoubleToWord64"))):
            src = (ROOT / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w281s9c-")); cls.obj = ROOT / ".build/w281s9c/obj"; cls.bin = ROOT / ".build/w281s9c/bin/w281-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W281Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W281Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc"); _sdk="/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk; cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w281.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W281 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W281 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
