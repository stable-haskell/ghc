#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s8a: real MSTG optimizer passes (-O0/-O1/-O2).

Regression: eta-shaped wrappers (``\\a -> f a``) and closures with dead
parameters survived every tier, and known-constructor case folding
refused tick/charge-wrapped and literal scrutinees, so -O1/-O2 left
wrapper calls, dead args, and dead case dispatches in the bytecode.
Positive (+): eta wrappers lose their binder (call sites retarget),
dead parameters and their call-site arguments drop, tick-wrapped
known-constructor and literal cases fold, all tiers lint clean, and
``MstgEval`` agrees at -O0/-O1/-O2.
Negative (-): bare/argument uses, self-eta, arity-mismatched call
sites, cases with no matching or default arm, and shadowed malformed
modules are kept or refused fail-closed.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
OPT = ROOT / "native-hs/mstg/MstgOpt.hs"
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import MstgAst
import MstgEval (EvalError, EvalValue, evalModule)
import MstgLint (LintError, lintModule)
import MstgOpt (defaultOptEnv, passPeephole, runMstgPipeline)
import MstgOptGeneral (etaReduce)
import qualified StgMultiTargetPipeline as Multi
gI :: String -> MstgIdent; gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent; lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> MstgBinder; gB n = MstgBinder (gI n) [] (Just False)
lB :: String -> Integer -> MstgBinder; lB n o = MstgBinder (lI n o) [] Nothing
liftB :: String -> Integer -> MstgBinder; liftB n o = MstgBinder (lI n o) [MstgRep "lifted"] Nothing
pairC :: MstgIdent; pairC = MstgIdent (Just "p") (Just "P") "d" "Pair" Nothing Nothing
othC :: MstgIdent; othC = MstgIdent (Just "p") (Just "P") "d" "Other" Nothing Nothing
pairT :: MstgIdent; pairT = MstgIdent (Just "p") (Just "P") "t" "PairT" Nothing Nothing
cons :: [MstgDataCon]; cons = [MstgDataCon pairC pairT 1 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"]), MstgDataCon othC pairT 2 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"])]
mkMod :: [MstgItem] -> MstgModule; mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] cons [MstgTyCon pairT [(pairC, 1), (othC, 2)]] [] items
top :: String -> MstgRhs -> MstgItem; top n rhs = MBindGroup False [MstgBind (gB n) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs; clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
op :: String -> [MstgArg] -> MstgExpr; op o a = MOp (MPrimOp o) a [MstgRep "int"] Nothing
etaBind :: String -> MstgBind; etaBind tgt = MstgBind (lB "etaWrap" 100) (clos [lB "etaArg" 101] (MApp (gI tgt) [MVarArg (lI "etaArg" 101)]))
etaBody :: MstgExpr; etaBody = MLet False [etaBind "etaTgt"] (MApp (lI "etaWrap" 100) [lit "41"])
etaMod :: MstgModule; etaMod = mkMod [top "entry" (clos [] etaBody), top "etaTgt" (clos [lB "tgtArg" 110] (op "+#" [MVarArg (lI "tgtArg" 110), lit "1"])), top "consume" (clos [lB "conArg" 120] (MVar (lI "conArg" 120)))]
bareMod :: MstgModule; bareMod = mkMod [top "entry" (clos [] (MLet False [etaBind "etaTgt"] (MApp (gI "consume") [MVarArg (lI "etaWrap" 100)]))), top "etaTgt" (clos [lB "tgtArg" 110] (MVar (lI "tgtArg" 110))), top "consume" (clos [lB "conArg" 120] (MVar (lI "conArg" 120)))]
selfMod :: MstgModule; selfMod = mkMod [top "entry" (clos [] (MLet False [MstgBind (lB "etaWrap" 100) (clos [lB "etaArg" 101] (MApp (lI "etaWrap" 100) [MVarArg (lI "etaArg" 101)]))] (MApp (lI "etaWrap" 100) [lit "1"])))]
arityMod :: MstgModule; arityMod = mkMod [top "entry" (clos [] (MLet False [etaBind "etaTgt"] (MApp (lI "etaWrap" 100) [lit "1", lit "2"]))), top "etaTgt" (clos [lB "tgtArg" 110] (MVar (lI "tgtArg" 110)))]
deadBind :: MstgBind; deadBind = MstgBind (lB "deadWrap" 200) (clos [lB "usedPar" 201, lB "deadPar" 202] (op "+#" [MVarArg (lI "usedPar" 201), lit "0"]))
deadMod :: MstgModule; deadMod = mkMod [top "entry" (clos [] (MLet False [deadBind] (MApp (lI "deadWrap" 200) [lit "42", lit "5"])))]
deadArityMod :: MstgModule; deadArityMod = mkMod [top "entry" (clos [] (MLet False [deadBind] (MApp (lI "deadWrap" 200) [lit "42"])))]
caseAlts :: [MstgAlt]; caseAlts = [MstgAlt (MDataAlt pairC) [liftB "fldA" 301, liftB "fldB" 302] (op "+#" [MVarArg (lI "fldA" 301), MVarArg (lI "fldB" 302)]), MstgAlt MDefaultAlt [] (litE "0")]
litE :: String -> MstgExpr; litE n = MLit (NumberLit "int" n)
tickMod :: MstgModule; tickMod = mkMod [top "entry" (clos [] (MCase (MTick "prof" (MCon pairC [lit "40", lit "2"])) (lB "scrutT" 300) (MAlgAlt pairT) caseAlts))]
chargeMod :: MstgModule; chargeMod = mkMod [top "entry" (clos [] (MCase (MChargeBytes 8 (MCon pairC [lit "40", lit "2"])) (lB "scrutT" 300) (MAlgAlt pairT) caseAlts))]
missMod :: MstgModule; missMod = mkMod [top "entry" (clos [] (MCase (MTick "prof" (MCon pairC [lit "40", lit "2"])) (lB "scrutT" 300) (MAlgAlt pairT) [MstgAlt (MDataAlt othC) [liftB "othA" 310, liftB "othB" 311] (MVar (lI "othA" 310))]))]
litMod :: MstgModule; litMod = mkMod [top "entry" (clos [] (MCase (MLit (NumberLit "int" "42")) (lB "scrutL" 320) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "42")) [] (op "*#" [lit "6", lit "7"]), MstgAlt MDefaultAlt [] (litE "0")]))]
litMissMod :: MstgModule; litMissMod = mkMod [top "entry" (clos [] (MCase (MLit (NumberLit "int" "42")) (lB "scrutL" 320) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (litE "1")]))]
shadowMod :: MstgModule; shadowMod = mkMod [top "f" (MThunk (MLet False [MstgBind (lB "x" 0) (MThunk (litE "1"))] (MLet False [MstgBind (lB "x" 0) (MThunk (litE "2"))] (MVar (lI "x" 0)))))]
runPipe :: MstgModule -> Either [LintError] MstgModule; runPipe mm = runMstgPipeline (defaultOptEnv jvm25Profile) [passPeephole] mm
ev :: MstgModule -> Either EvalError EvalValue; ev mm = evalModule mm (gI "entry") []
tierStr :: Multi.MstgOptTier -> MstgModule -> String; tierStr tier mm = case Multi.runMstgOptTier tier jvm25Profile mm of Right m2 -> show (ev m2) ++ "|" ++ show (lintModule m2 == Right ()) ++ "|" ++ show ("etaWrap" `isInfixOf` show m2); Left e -> "LEFT:" ++ take 40 e
peep :: MstgModule -> String; peep mm = case runPipe mm of Right m2 -> show m2; Left e -> "LEFT:" ++ show (length e)
twice :: MstgModule -> Bool; twice mm = case runPipe mm of
  Right m1 -> case runPipe m1 of
    Right m2 -> m2 == m1
    Left _ -> False
  Left _ -> False
main :: IO (); main = do
  putStrLn ("lint-input:" ++ show (all (\m -> lintModule m == Right ()) [etaMod, tickMod, deadMod, litMod]))
  putStrLn ("tier-o0:" ++ tierStr Multi.OptNone etaMod) >> putStrLn ("tier-o1:" ++ tierStr Multi.OptSafe etaMod) >> putStrLn ("tier-o2:" ++ tierStr Multi.OptFull etaMod)
  putStrLn ("peep-eta:" ++ show (not ("etaWrap" `isInfixOf` peep etaMod) && "etaTgt" `isInfixOf` peep etaMod))
  putStrLn ("peep-deadpar:" ++ show (not ("deadPar" `isInfixOf` peep deadMod) && "usedPar" `isInfixOf` peep deadMod))
  putStrLn ("dead-eval:" ++ show (ev deadMod == ev (case runPipe deadMod of Right m2 -> m2; Left _ -> deadMod)))
  putStrLn ("tickfold:" ++ show (not ("MCase" `isInfixOf` peep tickMod))) >> putStrLn ("chargefold:" ++ show (not ("MCase" `isInfixOf` peep chargeMod)))
  putStrLn ("litfold:" ++ show (not ("MCase" `isInfixOf` peep litMod))) >> putStrLn ("tickmiss-kept:" ++ show ("MCase" `isInfixOf` peep missMod)) >> putStrLn ("litmiss-kept:" ++ show ("MCase" `isInfixOf` peep litMissMod))
  putStrLn ("eval-parity:" ++ show (ev etaMod == ev tickMod && ev tickMod == ev litMod && ev tickMod == ev chargeMod))
  putStrLn ("eta-bare-kept:" ++ show (etaReduce bareMod == bareMod)) >> putStrLn ("eta-self-kept:" ++ show (etaReduce selfMod == selfMod))
  putStrLn ("eta-arity-kept:" ++ show (etaReduce arityMod == arityMod)) >> putStrLn ("deadpar-arity-kept:" ++ show (etaReduce deadArityMod == deadArityMod))
  putStrLn ("idem:" ++ show (twice etaMod && twice tickMod && twice deadMod))
  case runPipe shadowMod of Left _ -> putStrLn "shadow:LEFT"; Right _ -> putStrLn "shadow:RIGHT"
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w275-s8a-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm", "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}" for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "containers", "-package", "bytestring", "-package", "directory", "-package", "unix", "-package", "filepath", "-package", "process",
            *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(w), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], cwd=str(w), capture_output=True, text=True, timeout=300)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        o, g = OPT.read_text(), GEN.read_text()
        for n in ("etaReduce", "countEtaSites", "malformedBinderInput"):
            self.assertIn(n, g)
        self.assertGreaterEqual(o.count("passEtaReduce"), 2)
        self.assertGreaterEqual(o.count("etaReduce"), 2)
        self.assertIn("passEtaReduce", o.split("defaultPipeline ::")[0])
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive_tiers(self):
        self.assertEqual(self.o.get("lint-input"), "True")
        self.assertEqual(self.o.get("tier-o0"), "Right (VInt 42)|True|True")
        self.assertEqual(self.o.get("tier-o1"), "Right (VInt 42)|True|False")
        self.assertEqual(self.o.get("tier-o2"), "Right (VInt 42)|True|False")
    def test_positive_passes(self):
        for k in ("peep-eta", "peep-deadpar", "dead-eval", "tickfold", "chargefold", "litfold", "eval-parity", "idem"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative(self):
        for k in ("tickmiss-kept", "litmiss-kept", "eta-bare-kept", "eta-self-kept", "eta-arity-kept", "deadpar-arity-kept"):
            self.assertEqual(self.o.get(k), "True", k)
        self.assertEqual(self.o.get("shadow"), "LEFT")
if __name__ == "__main__": unittest.main()
