#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w276-s7c triad (INV-QUAL-007): CLR sim-oracle e2e coverage.
Regression: real-.hs MutVar# unbox.any lanes refused (VRef); ClrFromMstg resume stopped at DLL bytes.
Positive (+): .bmstg resume eval fib20=6765, real-.hs MutVar# entry, JSTG swap=21, catch#/raise#=55.
Negative (-): null unbox.any, MutVar.Read null, catch# arity, corrupt resume, unknown method refuse."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path; sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
_JAVA: list[str] = []
def _java_probe() -> None:
    if not _JAVA: d = ROOT / ".build/w276s7c/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA.append("java")
def find_ghc():
    try: _java_probe()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", ""); hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return env if env and Path(env).is_file() else (hits[0] if hits else shutil.which("ghc"))
HS_PROGRAM = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module W276Hs where
import GHC.Prim; import GHC.Types
fibE :: Int -> Int; fibE n = go n where go 0 = 0; go 1 = 1; go k = go (k-1) + go (k-2)
mvE :: Int; mvE = case newMutVar# (I# 1#) realWorld# of (# s1, mv #) -> I# (loop mv s1 100# 0#)
  where loop mv s 0# acc = case readMutVar# mv s of (# _s2, I# v #) -> acc +# v
        loop mv s k acc = case readMutVar# mv s of (# s1, I# v #) -> case writeMutVar# mv (I# (v+# 1#)) s1 of s2 -> case atomicSwapMutVar# mv (I# (v+# 10#)) s2 of (# s3, _old #) -> loop mv s3 (k -# 1#) (acc +# v)
casE :: Int; casE = case newMutVar# (I# 5#) realWorld# of (# s1, mv #) -> case casMutVar# mv (I# 5#) (I# 9#) s1 of (# s2, _f, _p #) -> case readMutVar# mv s2 of (# _s3, I# v #) -> I# v
entry :: Int; entry = fibE 15 + mvE + casE
"""
PROBE_HS = r"""{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
module Main (main) where
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import qualified Data.ByteString as BS
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import ClrBenchCorpus (kernelEntry, lookupKernel)
import ClrFromMstg (ClrIrFormat (..), resumableEvalFromBytes)
import qualified GhcClrRtsGen as Rts
import InTreeMstgPipeline (CompiledModule (..), compileHsToMstg, defaultInTreeConfig, InTreeConfig (..))
import Jstg.Ast
import qualified JstgToCil as CLR
import MstgCodec (freezeBinary)
import MstgToCilDll (mstgToDll)
import PeCliVerifier (verifyDll)
import Data.IORef (modifyIORef', newIORef, readIORef)
import System.Environment (getArgs)
gId n = AstIdent BindingEntity (Just "w276") (Just "E2E") "v" n Nothing Nothing
lId n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)
topB n = AstBinder (gId n) [AstRep "lifted"] (Just True)
iB n o = AstBinder (lId n o) [AstRep "int"] Nothing
oB n o = AstBinder (lId n o) [AstRep "lifted"] Nothing
sB n o = AstBinder (lId n o) [AstRep "unlifted"] Nothing
funB nm o frees ps body = AstBind (AstBinder (lId nm o) [AstRep "lifted"] Nothing) (AstClosure "reentrant" "current" frees ps body (Just [AstRep "lifted"]) Nothing)
iArg k = AstLitArg (NumberLiteral "int" (show k))
nullS = AstLitArg NullAddrLiteral
pR nm as rs = AstOp (PrimOp nm) as (map AstRep rs) Nothing
cId n = AstIdent ConstructorEntity (Just "w276") (Just "E2E") "d" n Nothing Nothing
tId n = AstIdent TyconEntity (Just "w276") (Just "E2E") "t" n Nothing Nothing
tupD = AstConstructor (cId "(#,#)") (tId "(#,#)") 1 2 (UnboxedLayout "tuple")
mc scr nm o lanes body = AstCase scr (sB nm o) (MultiAlt (fromIntegral (length lanes))) [AstAlt DefaultAlt lanes body]
pairE a b = AstCon (cId "(#,#)") [a, b] []
plus a b = pR "+#" [a, b] ["int"]
mvDoc = AstDoc "2.2-draft" "w276" "E2E" [] [AstBindGroup False [AstBind (topB "w276Mv") rhs]] [tupD] [] []
  where rhs = AstClosure "reentrant" "current" [] [] body (Just [AstRep "int"]) Nothing
        body = mc (pR "newMutVar#" [iArg 5, nullS] ["lifted"]) "a" 10 [sB "s1" 11, oB "mv" 12]
          (mc (pR "writeMutVar#" [AstVar (lId "mv" 12), iArg 9, nullS] ["lifted"]) "b" 13 [sB "s2" 14, oB "u" 15]
          (mc (pR "atomicSwapMutVar#" [AstVar (lId "mv" 12), iArg 12, nullS] ["lifted"]) "c" 16 [sB "s3" 17, iB "old" 18]
          (mc (pR "readMutVar#" [AstVar (lId "mv" 12), nullS] ["lifted"]) "d" 19 [sB "s4" 20, iB "cur" 21]
          (plus (AstVar (lId "old" 18)) (AstVar (lId "cur" 21))))))
catchDoc = AstDoc "2.2-draft" "w276" "E2E" [] [AstBindGroup False [AstBind (topB "w276Catch") rhs]] [tupD] [] []
  where rhs = AstClosure "reentrant" "current" [] [] body (Just [AstRep "int"]) Nothing
        body = AstLet False [actB, hdlB] (mc (pR "catch#" [AstVar (lId "actR" 1100), AstVar (lId "hdlR" 1101), nullS] ["lifted"]) "st" 1110 [sB "s1" 1111, iB "v" 1112] (plus (AstVar (lId "v" 1112)) (iArg 0)))
        actB = funB "actR" 1100 [] [sB "s" 1102] (pR "raise#" [iArg 55] ["lifted"])
        hdlB = funB "hdlR" 1101 [] [oB "e" 1103, sB "s" 1104] (pairE nullS (AstVar (lId "e" 1103)))
miniDoc nm prim as = AstDoc "2.2-draft" "w276" "E2E" [] [AstBindGroup False [AstBind (topB nm) (AstClosure "reentrant" "current" [] [] (pR prim as ["lifted"]) (Just [AstRep "lifted"]) Nothing)]] [] [] []
rep ref nm ok det = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W276 " ++ nm ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 det)
eq ref nm want res = rep ref nm (res == Right want) (show res)
isRef ref nm res = rep ref nm (case res of { Right (VRef _) -> True; _ -> False }) (show res)
leftIn ref nm sub res = case res of { Left e -> rep ref nm (sub `isInfixOf` e) e; Right v -> rep ref nm False (show v) }
evalDoc ref nm want doc entry = case CLR.lowerDoc doc of { Left e -> rep ref nm False ("lower: " ++ e); Right asm -> case writeDll asm of { Left e -> rep ref nm False ("write: " ++ e); Right bs -> case verifyDll bs of { Left e -> rep ref nm False ("verify: " ++ e); Right _ -> eq ref nm want (evalMethod bs entry []) } } }
mkM n body = CilMethod n TInt64 [] True True False True [] Nothing body Nothing False
mvRef = CilTypeRef Nothing Rts.rtsAssemblyName "GhcMutVar"
handAsm = CilAssembly "w276hand" version0000 (Rts.rtsTypeDefs ++ [CilTypeDef Rts.rtsAssemblyName "W276Code" True True False sysObject [] [mUnbox, mReadNull]]) Nothing
mUnbox = mkM "UnboxNull" [ILdNull, IUnboxAny TInt64, IRet]
mReadNull = mkM "ReadNull" [ILdNull, ICall (CallSite mvRef "Read" False [] TObject [TClass mvRef]), IRet]
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  [hsFile, libdir, workDir] <- getArgs
  let fib = case lookupKernel "fib20" of { Just ks -> kernelEntry ks; Nothing -> error "fib20 missing" }
      fibBytes = freezeBinary fib
  r1 <- resumableEvalFromBytes FmtBmstg fibBytes "runFib20" []
  eq ref "r-resume-fib20" (VInt 6765) r1
  rBad <- resumableEvalFromBytes FmtBmstg (BS.take 16 fibBytes) "runFib20" []
  leftIn ref "n-corrupt-resume" "" rBad
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "entry", itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1"] }
  compiled <- compileHsToMstg cfg [hsFile]
  case compiled of
    Left e -> rep ref "r-realhs-mutvar" False ("compile: " ++ e)
    Right [cm] -> do
      case mstgToDll (cmDirect cm) of
        Left e -> rep ref "r-realhs-mutvar" False e
        Right dll -> do
          isRef ref "r-realhs-mutvar" (evalMethod dll "entry" [])
          leftIn ref "n-unknown-method" "no method named" (evalMethod dll "w276Nope" [])
    Right cms -> rep ref "r-realhs-mutvar" False (show (length cms))
  evalDoc ref "r-mutvar-swap" (VInt 21) mvDoc "w276Mv"
  evalDoc ref "r-catch-raise" (VInt 55) catchDoc "w276Catch"
  leftIn ref "n-catch-arity" "primop arity mismatch: catch#" (CLR.lowerDoc (miniDoc "w276Neg" "catch#" [iArg 1]) >>= \asm -> case verifyDll =<< writeDll asm of { Left e -> Left e; Right _ -> Right () })
  case writeDll handAsm of
    Left e -> rep ref "n-hand-dll" False e
    Right bs -> do
      leftIn ref "n-null-unbox" "unbox.any needs a value" (evalMethod bs "UnboxNull" [])
      leftIn ref "n-mutvar-null" "null reference" (evalMethod bs "ReadNull" [])
  fails <- readIORef ref; putStrLn ("W276 SUMMARY failures=" ++ show fails)
  if fails /= 0 then hPutStrLn stderr "w276-probe: FAILURES" >> exitFailure else return ()
"""
EXPECTED = ["r-resume-fib20", "r-realhs-mutvar", "r-mutvar-swap", "r-catch-raise", "n-corrupt-resume", "n-catch-arity", "n-unknown-method", "n-null-unbox", "n-mutvar-null"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):  # wiring
    def test_oracle_and_resume_wiring(self):
        o = (CLR / "CilSimOracle.hs").read_text(encoding="utf-8"); r = (CLR / "ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("VRef _ -> advance (v : stack2)", "unbox.any needs a value"): self.assertIn(n, o)
        for n in ("resumableEvalFromBytes", "evalEmittedDll", "Note [Resume-Emit-Evaluate End-To-End]"): self.assertIn(n, r)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "CilSimOracle.hs", CLR / "ClrFromMstg.hs"]), [])
class RuntimeTests(unittest.TestCase):  # noqa: E501
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276s7c-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        obj = ROOT / ".build/w276s7c/obj"; obj.mkdir(parents=True, exist_ok=True); binp = ROOT / ".build/w276s7c/bin/w276-probe"; binp.parent.mkdir(parents=True, exist_ok=True)
        probe = cls.tmp / "W276Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W276Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file()); _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk; cls.libdir = _run([ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        incs = [f"-i{ROOT/'native-hs'/d}" for d in ("clr", "mstg", "jstg", "codegen", "llvm", "wasmgc", "declscc", "driver", "ghcd", "plan", "native-cli", "frontend-tools")] + [f"-i{ROOT/'frontend/src'}", f"-i{cls.tmp}"]
        pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "ghc", "ghc-boot") for x in ("-package", p)]
        cls.build = _run([str(ghc), "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *incs, str(probe), "-outputdir", str(obj), "-o", str(binp)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(binp), str(hs), cls.libdir, str(cls.tmp / "work")], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA and self.ghc_ok, "javac probe / GHC 9.14 unavailable"); self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W276 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W276 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
