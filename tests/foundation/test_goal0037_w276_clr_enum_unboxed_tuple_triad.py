#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W276 triad (INV-QUAL-007): CLR tagToEnum#/dataToTag#/seq# + unboxed-tuple multi-returns (# a, b #).
Regression: bare dataToTag# and seq# refused as unknown primops; tagToEnum# refused nullary
constructors recorded as unboxed sums (ConSum tag 0); a wired (#,#) absent from the constructor
table fell back to the legacy ConR2 carrier, so multi-return methods mismatched their struct
return type and MultiAlt projection read nonexistent fields (invalid IL).
Positive: Ast docs lower, writeDllAnyCpu is deterministic, PeCliVerifier accepts, CilSimOracle
evaluates seq#/tuple cases. Negative: wrong-arity dataToTag#/seq#, tagToEnum# without tycon
annotation or over a non-nullary constructor refuse closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w276s7a/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
def find_ghc():
    try: _java_probe()
    except Exception: pass
    e = os.environ.get("PINNED_GHC914", ""); w = shutil.which("ghc"); hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return e if e and Path(e).is_file() else (w if w else (hits[0] if hits else None))
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (); import CilDllWriter (writeDllAnyCpu); import CilSimOracle (evalMethod)
import JstgToCil (lowerDocWithName)
import Jstg.Ast (AstAlt (..), AstAltCon (..), AstAltType (..), AstArg (..), AstBind (..), AstBinder (..), AstConstructor (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), AstTycon (..), ConstructorLayout (..), Entity (..))
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W276 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "ok" }
gId :: String -> AstIdent; gId n = AstIdent BindingEntity (Just "w276") (Just "Kernels") "v" n Nothing (Just 0)
conId :: String -> AstIdent; conId n = AstIdent ConstructorEntity (Just "w276") (Just "Kernels") "v" n Nothing (Just 0)
tyId :: String -> AstIdent; tyId n = AstIdent TyconEntity (Just "w276") (Just "Kernels") "v" n Nothing (Just 0)
topB :: String -> AstBinder; topB n = AstBinder (gId n) [AstRep "lifted"] (Just True)
argB :: String -> [AstRep] -> AstBinder; argB n r = AstBinder (gId n) r Nothing
iArg :: Integer -> AstArg; iArg k = AstLitArg (NumberLiteral "int" (show k))
iRep, i64Rep, liftRep :: [AstRep]; iRep = [AstRep "int"]; i64Rep = [AstRep "int64"]; liftRep = [AstRep "lifted"]
docOf :: [AstConstructor] -> [AstTycon] -> [AstBind] -> AstDoc
docOf cons tys binds = AstDoc "2.2-draft" "w276" "Kernels" [] [AstBindGroup False binds] cons tys []
primBind :: String -> String -> [AstArg] -> [AstRep] -> Maybe AstIdent -> AstBind
primBind n p a r ty = AstBind (topB n) (AstClosure "reentrant" "current" [] [] (AstOp (PrimOp p) a r ty) (Just r) Nothing)
paramPrim :: String -> String -> [AstRep] -> Int -> AstBind
paramPrim n p r nargs = AstBind (topB n) (AstClosure "reentrant" "current" [] (take nargs [argB "x" liftRep, argB "y" liftRep]) (AstOp (PrimOp p) (map (AstVar . gId) (take nargs ["x", "y"])) r Nothing) (Just r) Nothing)
checkDoc :: IORef Int -> String -> String -> AstDoc -> IO ()
checkDoc ref name want doc = case lowerDocWithName "W276" doc of
  Left e -> report ref name False e
  Right asm -> if want `isInfixOf` show asm then case writeDllAnyCpu asm of
    { Left e -> report ref name False e; Right dll -> case verifyDll dll of { Left e -> report ref name False e; Right _ -> report ref name (writeDllAnyCpu asm == Right dll) "verify+deterministic" } }
    else report ref name False ("missing " ++ want ++ " in " ++ take 160 (show asm))
checkEval :: IORef Int -> String -> String -> AstDoc -> String -> String -> IO ()
checkEval ref name want doc meth wantStr = case lowerDocWithName "W276" doc of
  Left e -> report ref name False e
  Right asm -> case writeDllAnyCpu asm of
    Left e -> report ref name False e
    Right dll -> case verifyDll dll of
      Left e -> report ref name False e
      Right _ -> case evalMethod dll meth [] of { Left e -> report ref name False e; Right v -> report ref name (wantStr `isInfixOf` show v && want `isInfixOf` show asm) (show v) }
tupleCon :: AstIdent; tupleCon = conId "(#,#)"
tupleCtor :: AstConstructor; tupleCtor = AstConstructor tupleCon (tyId "(#,#)") 1 2 (UnboxedLayout "tuple")
tupleCon3 :: AstIdent; tupleCon3 = conId "(#,#,#)"
tupleCtor3 :: AstConstructor; tupleCtor3 = AstConstructor tupleCon3 (tyId "(#,#,#)") 1 3 (UnboxedLayout "tuple")
bodyBind :: String -> AstExpr -> [AstRep] -> AstBind
bodyBind n body r = AstBind (topB n) (AstClosure "reentrant" "current" [] [] body (Just r) Nothing)
multiBody :: AstIdent -> [AstArg] -> [[AstRep]] -> [AstBinder] -> AstDoc
multiBody con args reps binders = docOf [] [] [bodyBind "pairEntry" (AstCase (AstCon con args reps) (argB "s" (map AstRep (replicate (length binders) "int"))) (MultiAlt (fromIntegral (length binders))) [AstAlt (DataAlt con) binders (AstOp (PrimOp "plusInt#") [AstVar (binderIdent (binders !! 0)), AstVar (binderIdent (binders !! 1))] iRep Nothing)]) iRep]
enumTycon :: AstIdent; enumTycon = tyId "E"
enumCons :: [AstConstructor]
enumCons = [AstConstructor (conId "A") enumTycon 1 0 (FieldReps []), AstConstructor (conId "B") enumTycon 2 0 (FieldReps [])]
enumSumCons :: [AstConstructor]
enumSumCons = [AstConstructor (conId "A") enumTycon 1 0 (UnboxedLayout "sum"), AstConstructor (conId "B") enumTycon 2 0 (UnboxedLayout "sum")]
enumFldCons :: [AstConstructor]
enumFldCons = [AstConstructor (conId "A") enumTycon 1 1 (FieldReps [AstRep "int"])]
enumTycons :: [AstTycon]; enumTycons = [AstTycon enumTycon [(conId "A", 1), (conId "B", 2)]]
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  checkDoc ref "p-dataTagSmall" "ConData" (docOf [] [] [paramPrim "dts" "dataToTagSmall#" i64Rep 1])
  checkDoc ref "p-tagToEnum-fields" "ConData" (docOf enumCons enumTycons [primBind "te" "tagToEnum#" [iArg 1] liftRep (Just enumTycon)])
  checkDoc ref "r-dataToTag" "ConData" (docOf [] [] [paramPrim "dt" "dataToTag#" i64Rep 1])
  checkDoc ref "r-tagToEnum-sum" "ConData" (docOf enumSumCons enumTycons [primBind "tes" "tagToEnum#" [iArg 2] liftRep (Just enumTycon)])
  checkEval ref "r-tagToEnum-eval" "ConData" (docOf enumSumCons enumTycons [primBind "tee" "tagToEnum#" [iArg 1] liftRep (Just enumTycon)]) "tee" "VRef"
  checkEval ref "r-seq-eval" "ILdcI4" (docOf [] [] [primBind "sq" "seq#" [iArg 7, iArg 9] iRep Nothing]) "sq" "VInt 9"
  checkEval ref "p-pair-multicase" "Vt2II" (docOf [tupleCtor] [] [bodyBind "pairEntry" (AstCase (AstCon tupleCon [iArg 3, iArg 4] [[AstRep "int"], [AstRep "int"]]) (argB "s" iRep) (MultiAlt 2) [AstAlt (DataAlt tupleCon) [argB "u" iRep, argB "v" iRep] (AstOp (PrimOp "plusInt#") [AstVar (gId "u"), AstVar (gId "v")] iRep Nothing)]) iRep]) "pairEntry" "VInt 7"
  checkDoc ref "p-pair-return" "Vt2II" (docOf [tupleCtor] [] [bodyBind "pairRet" (AstCon tupleCon [iArg 5, iArg 6] [[AstRep "int"], [AstRep "int"]]) [AstRep "int", AstRep "int"]])
  checkDoc ref "p-pair3-return" "ValueTuple2" (docOf [tupleCtor3] [] [bodyBind "pairRet3" (AstCon tupleCon3 [iArg 1, iArg 2, iArg 4] [[AstRep "int"], [AstRep "int"], [AstRep "int"]]) [AstRep "int", AstRep "int", AstRep "int"]])
  checkDoc ref "r-pair-ret-notable" "Vt2II" (docOf [] [] [bodyBind "pairRetNT" (AstCon tupleCon [iArg 5, iArg 6] [[AstRep "int"], [AstRep "int"]]) [AstRep "int", AstRep "int"]])
  checkEval ref "r-pair-notable-case" "Vt2II" (multiBody tupleCon [iArg 3, iArg 4] [[AstRep "int"], [AstRep "int"]] [argB "u" iRep, argB "v" iRep]) "pairEntry" "VInt 7"
  expectLeft ref "n-dataToTag-arity" "primop arity mismatch: dataToTag#" (lowerDocWithName "W276" (docOf [] [] [paramPrim "dt2" "dataToTag#" i64Rep 2]))
  expectLeft ref "n-seq-arity" "primop arity mismatch: seq#" (lowerDocWithName "W276" (docOf [] [] [primBind "sq3" "seq#" [iArg 1] iRep Nothing]))
  expectLeft ref "n-tagToEnum-notycon" "tagToEnum needs a tycon annotation" (lowerDocWithName "W276" (docOf enumCons enumTycons [primBind "te2" "tagToEnum#" [iArg 1] liftRep Nothing]))
  expectLeft ref "n-tagToEnum-nonnullary" "tagToEnum needs nullary constructors" (lowerDocWithName "W276" (docOf enumFldCons enumTycons [primBind "te3" "tagToEnum#" [iArg 1] liftRep (Just enumTycon)]))
  fails <- readIORef ref; putStrLn ("W276 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w276-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["p-dataTagSmall", "p-tagToEnum-fields", "r-dataToTag", "r-tagToEnum-sum", "r-tagToEnum-eval", "r-seq-eval", "p-pair-multicase", "p-pair-return", "p-pair3-return", "r-pair-ret-notable", "r-pair-notable-case", "n-dataToTag-arity", "n-seq-arity", "n-tagToEnum-notycon", "n-tagToEnum-nonnullary"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8")
        for n in ('"dataToTag#"', '"seq#"', 'lowerSeqOp', 'ConSum tag2 0', 'wiredTupleArity con'): self.assertIn(n, j)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276s7a-")); cls.obj = ROOT / ".build/w276s7a/obj"; cls.bin = ROOT / ".build/w276s7a/bin/w276-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W276Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/jstg", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W276 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W276 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
