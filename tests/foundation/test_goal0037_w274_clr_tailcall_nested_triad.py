#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W274 triad (INV-QUAL-007): CLR mutual tail recursion (tail.) + nested closures. Regression: mutual even/odd tail cycle emitted no FE14 tail. prefix in either
worker (only self-loop back-edges existed), and nested-in-nested closures
refused/mis-captured. Positive: real .hs via StgToMstg->mstgToDll verifies,
evN/odN bodies carry tail., oracle evaluates mutual+nested entries; hand-CIL mutual ITail evaluates deep. Negative: writer refuses tail. on non-call, non-terminal tail., and return-mismatched tail."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w274s7c/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
def find_tool(env, which, default):
    try: _java_probe()
    except Exception: pass
    e = os.environ.get(env, ""); hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
HS_PROGRAM = r"""
{-# LANGUAGE MagicHash #-}
module W274C where
import GHC.Exts (Int (..), (+#), (-#))
evN :: Int -> Int
evN (I# n) = case n of 0# -> I# 1#; _ -> odN (I# (n -# 1#))
odN :: Int -> Int
odN (I# n) = case n of 0# -> I# 0#; _ -> evN (I# (n -# 1#))
entryEv, entryOd :: Int; entryEv = evN (I# 100000#); entryOd = odN (I# 99999#)
entryNest :: Int; entryNest = let f (I# x) = let g (I# y) = I# (x +# y) in g (I# 10#) in f (I# 32#)
entryNest2 :: Int; entryNest2 = let a (I# x) = let b (I# y) = let c (I# z) = I# ((x +# y) +# z) in c (I# 3#) in b (I# 10#) in a (I# 29#)
entryNestMut :: Int
entryNestMut = let ev (I# n) = case n of 0# -> I# 1#; _ -> od (I# (n -# 1#))
                   od (I# n) = case n of 0# -> I# 0#; _ -> ev (I# (n -# 1#))
               in ev (I# 100#)
entryNestEsc :: Int; entryNestEsc = let f (I# x) = \(I# y) -> I# (x +# y) in f (I# 40#) 2
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Int (Int64); import qualified Data.ByteString as BS; import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CallSite (..), CilTypeRef (..), Label (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import GhcClrRtsGen (rtsTypeDefs); import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W274C " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectAnyLeft :: IORef Int -> String -> Either String a -> IO ()
expectAnyLeft ref name res = case res of { Left err -> report ref name True (take 120 err); Right _ -> report ref name False "ok" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res)
refT :: String -> CilTypeRef; refT n = CilTypeRef Nothing "W274C" n
siteEv, siteOd :: CallSite
siteEv = CallSite (refT "W274C") "Ev" False [] TInt64 [TInt64]
siteOd = CallSite (refT "W274C") "Od" False [] TInt64 [TInt64]
baseL :: Label; baseL = Label "base"
mutBody :: Int64 -> CallSite -> [CilInstr]
mutBody baseVal tgt = [ILdArg 0, ILdcI8 0, ICeq, IBrTrue baseL, ILdArg 0, ILdcI8 1, ISub, ITail (ICall tgt), IRet, ILabel baseL, ILdcI8 baseVal, IRet]
mutDef :: CilTypeDef; mutDef = CilTypeDef "W274C" "W274C" True True False sysObject []
  [ CilMethod "Ev" TInt64 [("n", TInt64)] True True False True [] Nothing (mutBody 1 siteOd) Nothing False
  , CilMethod "Od" TInt64 [("n", TInt64)] True True False True [] Nothing (mutBody 0 siteEv) Nothing False
  , CilMethod "NestInner" TInt64 [("cap", TInt64), ("y", TInt64)] True True False True [] Nothing [ILdArg 0, ILdArg 1, IAdd, IRet] Nothing False
  , CilMethod "NestOuter" TInt64 [("x", TInt64)] True True False True [] Nothing [ILdArg 0, ILdcI8 10, ICall (CallSite (refT "W274C") "NestInner" False [] TInt64 [TInt64, TInt64]), IRet] Nothing False
  , CilMethod "NestDeep" TInt64 [("x", TInt64)] True True False True [] Nothing [ILdArg 0, ILdcI8 10, IAdd, ILdcI8 3, ICall (CallSite (refT "W274C") "NestInner" False [] TInt64 [TInt64, TInt64]), IRet] Nothing False ]
mutAsm :: CilAssembly; mutAsm = CilAssembly "W274CMut" version0000 (rtsTypeDefs ++ [mutDef]) Nothing
badSite :: CallSite; badSite = CallSite (refT "W274C") "Ev" False [] TObject [TInt64]
badRetAsm :: CilAssembly; badRetAsm = CilAssembly "W274CMut" version0000 (rtsTypeDefs ++ [CilTypeDef "W274C" "BadRet" True True False sysObject [] [CilMethod "BadRet" TInt64 [("n", TInt64)] True True False True [] Nothing [ILdArg 0, ITail (ICall badSite), IRet] Nothing False]]) Nothing
isInfix :: String -> String -> Bool
isInfix needle hay = any (needle `isPrefixOf`) (tails hay) where
  isPrefixOf [] _ = True; isPrefixOf _ [] = False; isPrefixOf (a:as) (b:bs) = a == b && isPrefixOf as bs
  tails [] = [[]]; tails s@(_:r) = s : tails r
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [hsFile, dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "entryEv", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O0"] }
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
              report ref "p-real-hs-verify" (BS.length dll > 1000) "bytes"
              let nmByRva = [(rva, n) | (_, rva, _, n) <- dsMethodDefs ds]
                  tailsIn frag = length [() | b <- dsMethodBodies ds, Just n <- [lookup (mbiRva b) nmByRva], frag `isInfix` n, i <- mbiInstrs b, diName i == "tail."]
                  lifted = length [n | (_, _, _, n) <- dsMethodDefs ds, "$l" `isInfix` n]
              report ref "p-mutual-tail-prefix" (tailsIn "evN" >= 1 && tailsIn "odN" >= 1) ("ev=" ++ show (tailsIn "evN") ++ " od=" ++ show (tailsIn "odN"))
              report ref "p-nested-lifted" (lifted >= 4) ("lifted=" ++ show lifted)
              report ref "p-entries-present" (all (`elem` [n | (_, _, _, n) <- dsMethodDefs ds]) ["entryEv", "entryOd", "entryNest", "entryNest2", "entryNestMut", "entryNestEsc"]) "entries"
          report ref "p-real-eval-smoke" (case evalMethod dll "entryEv" [] of { Right _ -> True; Left _ -> False } && case evalMethod dll "entryNestMut" [] of { Right _ -> True; Left _ -> False }) "entries-evaluate"
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu mutAsm of
    Left err -> report ref "p-hand-mutual-dll" False err
    Right dll -> do
      report ref "p-hand-mutual-dll" (BS.length dll > 1000) "bytes"
      case verifyDll dll of { Left err -> report ref "p-hand-mutual-verify" False err; Right _ -> report ref "p-hand-mutual-verify" True "ok" }
      expectVal ref "p-hand-mutual-ev" (VInt 1) (evalMethod dll "Ev" [10000])
      expectVal ref "p-hand-mutual-od" (VInt 0) (evalMethod dll "Od" [10000])
      expectVal ref "p-hand-nested-eval" (VInt 42) (evalMethod dll "NestOuter" [32])
      expectVal ref "p-hand-nesteddeep-eval" (VInt 45) (evalMethod dll "NestDeep" [32])
      expectAnyLeft ref "n-tail-noncall" (writeDllAnyCpu (CilAssembly "W274CBad" version0000 (rtsTypeDefs ++ [CilTypeDef "W274C" "W274C" True True False sysObject [] [CilMethod "BadNonCall" TInt64 [("n", TInt64)] True True False True [] Nothing [ILdArg 0, ILdcI8 1, ITail IAdd, IRet] Nothing False]]) Nothing))
      expectAnyLeft ref "n-tail-nonterminal" (writeDllAnyCpu (CilAssembly "W274CBad" version0000 (rtsTypeDefs ++ [CilTypeDef "W274C" "W274C" True True False sysObject [] [CilMethod "BadNonTerm" TInt64 [("n", TInt64)] True True False True [] Nothing [ILdArg 0, ITail (ICall siteOd), ILdcI8 1, IAdd, IRet] Nothing False]]) Nothing))
  expectAnyLeft ref "n-tail-retmismatch" (writeDllAnyCpu badRetAsm)
  readIORef ref >>= \fails -> putStrLn ("W274C SUMMARY failures=" ++ show fails) >> unless (fails == 0) (hPutStrLn stderr "w274c-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "p-mutual-tail-prefix", "p-nested-lifted", "p-entries-present", "p-real-eval-smoke", "p-hand-nested-eval", "p-hand-nesteddeep-eval", "p-hand-mutual-dll", "p-hand-mutual-verify", "p-hand-mutual-ev", "p-hand-mutual-od", "n-tail-noncall", "n-tail-nonterminal", "n-tail-retmismatch"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), []); j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8")
        for n in ("ITail (ICall site)", "tailDepthSet", "collectLocalFuns"): self.assertIn(n, j)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274s7c-")); cls.obj = ROOT / ".build/w274s7c/obj"; cls.bin = ROOT / ".build/w274s7c/bin/w274c-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W274CProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W274C.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "w274c.dll"; cls.work = cls.tmp / "ghcwork"; pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W274C SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W274C {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
if __name__ == "__main__": unittest.main()
