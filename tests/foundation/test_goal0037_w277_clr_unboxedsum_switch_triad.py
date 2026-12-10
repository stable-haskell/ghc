#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s7a triad (INV-QUAL-007): CLR multi-alt unboxed sums + dense switch tables.
Regression: MultiAlt (# a | b | c #) sums refused "unsupported multi case"; dense PrimAlt/AlgAlt
tags off-base (1..n) or reordered fell back to beq chains instead of one ISwitch. Positive (+): denseSwitch plans any-base/any-order ranges; MultiAlt + AlgAlt sums and offset
PrimAlt lower to one ISwitch, verify via PeCliVerifier, simulate exactly (incl. sparse beq fallback).
Negative (-): duplicate lit/constructor tags, mixed tuple+sum MultiAlt, int32-out-of-range lit refuse."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
_JAVA: list[str] = []
def _java_probe() -> None:
    if not _JAVA:
        d = ROOT / ".build/w277s7a/javaprobe"; d.mkdir(parents=True, exist_ok=True)
        s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA.append("java")
def find_ghc() -> str:
    try: _java_probe()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return env if env and Path(env).is_file() else (hits[0] if hits else shutil.which("ghc") or "")
PROBE_HS = r"""{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
module Main (main) where
import Control.Monad (unless); import Data.List (isInfixOf); import System.Exit (exitFailure); import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilTypeDef (..), Label (..), SwitchPlan (..), denseSwitch)
import CilDllWriter (writeDll); import CilSimOracle (OracleValue (..), evalMethod); import PeCliVerifier (verifyDll)
import qualified Jstg.Ast as A; import qualified JstgToCil as CLR
import Data.IORef (modifyIORef', newIORef, readIORef)
rep ref nm ok det = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W277 " ++ nm ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 det)
eq ref nm want res = rep ref nm (res == Right want) (show res)
leftIn ref nm sub res = case res of { Left e -> rep ref nm (sub `isInfixOf` e) e; Right _ -> rep ref nm False "unexpected success" }
gId n = A.AstIdent A.BindingEntity (Just "w277") (Just "SW") "v" n Nothing Nothing
lId n o = A.AstIdent A.BindingEntity Nothing Nothing "v" n Nothing (Just o)
topB n = A.AstBinder (gId n) [A.AstRep "int"] (Just True)
iB n o = A.AstBinder (lId n o) [A.AstRep "int"] Nothing
i32B n o = A.AstBinder (lId n o) [A.AstRep "int32"] Nothing; oB n o = A.AstBinder (lId n o) [A.AstRep "lifted"] Nothing
cId n = A.AstIdent A.ConstructorEntity (Just "w277") (Just "SW") "d" n Nothing Nothing
tId n = A.AstIdent A.TyconEntity (Just "w277") (Just "SW") "t" n Nothing Nothing
iArg k = A.AstLitArg (A.NumberLiteral "int" (show k))
plus a b = A.AstOp (A.PrimOp "+#") [a, b] [A.AstRep "int"] Nothing
sumTy = tId "SumT"; sumC n tag = A.AstConstructor (cId n) sumTy tag 1 (A.UnboxedLayout "sum")
tupC = A.AstConstructor (cId "(#,#)") (tId "(#,#)") 1 2 (A.UnboxedLayout "tuple")
sumCons = [sumC "S1" 1, sumC "S2" 2, sumC "S3" 3]
sparseCons = [sumC "S1" 1, sumC "S3" 3, sumC "S9" 9]
mkSumDoc nm cons tys body = A.AstDoc "2.2-draft" "w277" "SW" []
  [A.AstBindGroup False [A.AstBind (topB nm) (A.AstClosure "reentrant" "current" [] [] body (Just [A.AstRep "int"]) Nothing)]]
  cons [A.AstTycon sumTy tys] []
sumArm cn bn o k = A.AstAlt (A.DataAlt (cId cn)) [iB bn o] (plus (A.AstVar (lId bn o)) (iArg k))
sumBody mk altTy = A.AstCase (A.AstCon (cId mk) [iArg 10] [])
  (oB "scr" 1) altTy [sumArm "S1" "x" 11 1, sumArm "S2" "y" 12 2, sumArm "S3" "z" 13 3]
tys123 = [(cId "S1", 1), (cId "S2", 2), (cId "S3", 3)]; tys139 = [(cId "S1", 1), (cId "S3", 3), (cId "S9", 9)]
multiOrd = mkSumDoc "sumE" sumCons tys123 (sumBody "S1" (A.MultiAlt 1))
multiRe = mkSumDoc "sumE" sumCons tys123 (A.AstCase (A.AstCon (cId "S2") [iArg 10] []) (oB "scr" 1) (A.MultiAlt 1)
  [sumArm "S3" "z" 13 3, sumArm "S1" "x" 11 1, sumArm "S2" "y" 12 2])
algSparse = mkSumDoc "sumE" sparseCons tys139 (A.AstCase (A.AstCon (cId "S3") [iArg 10] []) (oB "scr" 1) (A.AlgAlt sumTy)
  [sumArm "S1" "x" 11 1, sumArm "S3" "y" 12 2, sumArm "S9" "z" 13 3])
nB = iB "n" 20; cB = iB "c" 21; primArm lit k = A.AstAlt (A.LitAlt (A.NumberLiteral "int" lit)) [] (plus (A.AstVar (lId "c" 21)) (iArg k))
primDocOf arms = A.AstDoc "2.2-draft" "w277" "SW" []
  [A.AstBindGroup False [A.AstBind (topB "primE") (A.AstClosure "reentrant" "current" [] [nB]
      (A.AstCase (A.AstApp (lId "n" 20) []) cB (A.PrimAlt (A.AstRep "int")) arms) (Just [A.AstRep "int"]) Nothing)]]
  [] [] []
primDoc = primDocOf [primArm "7" 30, primArm "5" 10, primArm "6" 20, A.AstAlt A.DefaultAlt [] (plus (A.AstVar (lId "c" 21)) (iArg 99))]
dupPrimDoc = primDocOf [primArm "5" 10, primArm "5" 20]
oorDoc = A.AstDoc "2.2-draft" "w277" "SW" []
  [A.AstBindGroup False [A.AstBind (topB "primE") (A.AstClosure "reentrant" "current" [] [i32B "n" 20]
      (A.AstCase (A.AstApp (lId "n" 20) []) (i32B "c" 21) (A.PrimAlt (A.AstRep "int32"))
        [A.AstAlt (A.LitAlt (A.NumberLiteral "int" "3000000000")) [] (A.AstApp (lId "c" 21) []),
         A.AstAlt A.DefaultAlt [] (A.AstLit (A.NumberLiteral "int" "0"))]) (Just [A.AstRep "int"]) Nothing)]] [] [] []
dupSumDoc = mkSumDoc "sumE" sumCons tys123 (A.AstCase (A.AstCon (cId "S1") [iArg 10] []) (oB "scr" 1) (A.MultiAlt 1)
  [sumArm "S1" "x" 11 1, sumArm "S1" "y" 12 2, sumArm "S3" "z" 13 3])
mixDoc = mkSumDoc "sumE" (sumCons ++ [tupC]) tys123 (A.AstCase (A.AstCon (cId "S1") [iArg 10] []) (oB "scr" 1) (A.MultiAlt 2)
  [sumArm "S1" "x" 11 1, A.AstAlt (A.DataAlt (cId "(#,#)")) [iB "p" 14, iB "q" 15] (A.AstLit (A.NumberLiteral "int" "0"))])
hasSwitch asm = any (\m -> any (\i -> case i of ISwitch _ -> True; _ -> False) (metBody m)) (concatMap tdMethods (caTypes asm))
runDoc ref nm wantSwitch want doc entry = case CLR.lowerDoc doc of
  { Left e -> rep ref nm False ("lower: " ++ e)
  ; Right asm -> do
      rep ref (nm ++ "-switch") (hasSwitch asm == wantSwitch) "ISwitch shape"
      case writeDll asm of
        { Left e -> rep ref nm False ("write: " ++ e)
        ; Right bs -> case verifyDll bs of
            { Left e -> rep ref nm False ("verify: " ++ e)
            ; Right _ -> eq ref nm want (evalMethod bs entry []) } } }
main :: IO (); main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  rep ref "r-dense-offset" (denseSwitch [(5, Label "a"), (7, Label "c"), (6, Label "b")] == Just (SwitchPlan 5 [Label "a", Label "b", Label "c"])) "plan"
  rep ref "r-dense-sparse-none" (denseSwitch [(1, Label "a"), (3, Label "b")] == Nothing) "plan"
  rep ref "r-dense-dup-none" (denseSwitch [(1, Label "a"), (1, Label "b")] == Nothing && denseSwitch [] == Nothing) "plan"
  runDoc ref "p-multi-sum" True (VInt 11) multiOrd "sumE"
  runDoc ref "p-multi-sum-reord" True (VInt 12) multiRe "sumE"
  runDoc ref "p-alg-sparse-beq" False (VInt 12) algSparse "sumE"
  case CLR.lowerDoc primDoc of
    { Left e -> rep ref "p-prim-dense" False ("lower: " ++ e)
    ; Right asm -> do
        rep ref "p-prim-switch" (hasSwitch asm) "ISwitch shape"
        case writeDll asm of
          { Left e -> rep ref "p-prim-dense" False ("write: " ++ e)
          ; Right bs -> case verifyDll bs of
              { Left e -> rep ref "p-prim-dense" False ("verify: " ++ e)
              ; Right _ -> do
                  eq ref "p-prim-5" (VInt 15) (evalMethod bs "primE" [5])
                  eq ref "p-prim-6" (VInt 26) (evalMethod bs "primE" [6])
                  eq ref "p-prim-7" (VInt 37) (evalMethod bs "primE" [7])
                  eq ref "p-prim-def" (VInt 198) (evalMethod bs "primE" [99]) } } }
  leftIn ref "n-dup-prim" "duplicate literal" (CLR.lowerDoc dupPrimDoc)
  leftIn ref "n-dup-sum" "duplicate constructor" (CLR.lowerDoc dupSumDoc)
  leftIn ref "n-mixed-multi" "unsupported multi case" (CLR.lowerDoc mixDoc)
  leftIn ref "n-prim-oor" "out of range" (CLR.lowerDoc oorDoc)
  fails <- readIORef ref; putStrLn ("W277 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w277-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-dense-offset", "r-dense-sparse-none", "r-dense-dup-none", "p-multi-sum", "p-multi-sum-switch",
            "p-multi-sum-reord", "p-multi-sum-reord-switch", "p-alg-sparse-beq", "p-alg-sparse-beq-switch",
            "p-prim-switch", "p-prim-5", "p-prim-6", "p-prim-7", "p-prim-def", "n-dup-prim", "n-dup-sum",
            "n-mixed-multi", "n-prim-oor"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, needles in (("native-hs/clr/CilAst.hs", ("denseSwitch", "SwitchPlan")), ("native-hs/clr/JstgToCil.hs", ("multiSumLower", "spBase plan", "duplicate constructor tag", "duplicate literal alternative"))):
            src = (ROOT / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277s7a-")); cls.obj = ROOT / ".build/w277s7a/obj"; cls.bin = ROOT / ".build/w277s7a/bin/w277-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W277Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        cls.dll = cls.tmp / "w277.dll"
        pkgs = ["-package", "base", "-package", "containers", "-package", "bytestring", "-package", "ghc"]
        dirs = ["-inative-hs/clr", "-inative-hs/jstg", "-inative-hs/mstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp)]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *dirs, str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W277 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W277 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
