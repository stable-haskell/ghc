#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w279-s6a: SpecConstr loop-carried constructors in MstgOpt (-O2).

Regression: recursive workers that head-case a Maybe/Either/pair
parameter and pass it unchanged into the recursive call re-dispatched
the tag test at every level; no spec-constr step existed, so -O2 kept
the per-iteration case. Positive (+): Maybe/Either/pair loop workers
gain f$spec<Con><tag> siblings (fields as parameters, no case in the
loop), the wrapper keeps the single entry dispatch, siblings are
idempotent, lint stays clean, and MstgEval agrees -O0 vs specConstr
vs the full -O2 defaultPipeline. Negative (-): branches that also use
the parameter as a value, keep the case binder live, pass on at the
wrong arity, call a non-self worker, or case over a three-constructor
tycon are left byte-identical; shadowed malformed modules fail closed.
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
import MstgOpt (defaultOptEnv, defaultPipeline, passName, passSpecConstr, runMstgPipeline)
import MstgOptGeneral (countSpecConstrSites, specConstr)
iR, lR :: MstgRep; iR = MstgRep "int"; lR = MstgRep "lifted"
gI :: String -> MstgIdent; gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent; lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> [MstgRep] -> MstgBinder; gB n rs = MstgBinder (gI n) rs (Just False)
lB :: String -> Integer -> [MstgRep] -> MstgBinder; lB n o rs = MstgBinder (lI n o) rs Nothing
mkC :: String -> MstgIdent; mkC n = MstgIdent (Just "p") (Just "P") "d" n Nothing Nothing
mkT :: String -> MstgIdent; mkT n = MstgIdent (Just "p") (Just "P") "t" n Nothing Nothing
nothC, justC, leftC, rightC, pairC, aC, bC, cC :: MstgIdent
nothC = mkC "Nothing"; justC = mkC "Just"; leftC = mkC "Left"; rightC = mkC "Right"; pairC = mkC "(,)"; aC = mkC "AC"; bC = mkC "BC"; cC = mkC "CC"
maybeT, eitherT, pairT, threeT :: MstgIdent
maybeT = mkT "MaybeT"; eitherT = mkT "EitherT"; pairT = mkT "PairT"; threeT = mkT "ThreeT"
cons :: [MstgDataCon]; cons = [MstgDataCon nothC maybeT 1 0 (FieldReps []), MstgDataCon justC maybeT 2 1 (FieldReps [iR]), MstgDataCon leftC eitherT 1 1 (FieldReps [iR]), MstgDataCon rightC eitherT 2 1 (FieldReps [iR]), MstgDataCon pairC pairT 1 2 (FieldReps [iR, iR]), MstgDataCon aC threeT 1 1 (FieldReps [iR]), MstgDataCon bC threeT 2 1 (FieldReps [iR]), MstgDataCon cC threeT 3 1 (FieldReps [iR])]
tys :: [MstgTyCon]; tys = [MstgTyCon maybeT [(nothC, 1), (justC, 2)], MstgTyCon eitherT [(leftC, 1), (rightC, 2)], MstgTyCon pairT [(pairC, 1)], MstgTyCon threeT [(aC, 1), (bC, 2), (cC, 3)]]
mkMod :: [MstgItem] -> MstgModule; mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] cons tys [] items
top :: String -> [MstgRep] -> MstgRhs -> MstgItem; top n rs rhs = MBindGroup False [MstgBind (gB n rs) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs; clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
litE :: String -> MstgExpr; litE n = MLit (NumberLit "int" n)
op :: String -> [MstgArg] -> MstgExpr; op o a = MOp (MPrimOp o) a [iR] Nothing
decRec :: String -> MstgIdent -> MstgBinder -> MstgBinder -> MstgExpr
decRec f pId nB decB = MLet False [MstgBind decB (MThunk (op "-#" [MVarArg (binderIdent nB), lit "1"]))] (MApp (gI f) [MVarArg pId, MVarArg (binderIdent decB)])
inner :: MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr
inner nB zeroE recE = MCase (MVar (binderIdent nB)) (lB "nscrut" 900 [iR]) (MPrimAlt iR) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] zeroE, MstgAlt MDefaultAlt [] recE]
entry :: String -> MstgIdent -> [String] -> MstgItem
entry f con fs = top "entry" [iR] (clos [] (MLet False [MstgBind (lB "ev" 50 [lR]) (MThunk (MCon con (map lit fs)))] (MApp (gI f) [MVarArg (lI "ev" 50), lit "3"])))
head2 :: MstgIdent -> MstgBinder -> MstgIdent -> [MstgAlt] -> MstgExpr
head2 pId cb ty alts = MCase (MVar pId) cb (MAlgAlt ty) alts
maybeWorker :: String -> MstgExpr -> MstgExpr -> MstgItem
maybeWorker f zeroE recE = top f [iR] (clos [pB, nB] (head2 (binderIdent pB) cbB maybeT [MstgAlt (MDataAlt nothC) [] (litE "0"), MstgAlt (MDataAlt justC) [yB] (inner nB zeroE recE)]))
  where pB = lB "mp" 1 [lR]; nB = lB "mn" 2 [iR]; yB = lB "my" 3 [iR]; cbB = lB "mcb" 4 [lR]
maybeMod :: MstgModule; maybeMod = mkMod [maybeWorker "loopMaybe" (MVar (lI "my" 3)) (decRec "loopMaybe" (lI "mp" 1) (lB "mn" 2 [iR]) (lB "mdec" 5 [iR])), entry "loopMaybe" justC ["41"]]
eitherMod :: MstgModule; eitherMod = mkMod [top "loopEither" [iR] (clos [eB, nB] (head2 (binderIdent eB) cbB eitherT [MstgAlt (MDataAlt leftC) [xB] (inner nB (MVar (binderIdent xB)) (decRec "loopEither" (binderIdent eB) nB decB)), MstgAlt (MDataAlt rightC) [yB] (MVar (binderIdent yB))])), entry "loopEither" leftC ["42"]] where eB = lB "ep" 11 [lR]; nB = lB "en" 12 [iR]; xB = lB "ex" 13 [iR]; yB = lB "ey" 14 [iR]; cbB = lB "ecb" 15 [lR]; decB = lB "edec" 16 [iR]
pairMod :: MstgModule; pairMod = mkMod [top "loopPair" [iR] (clos [qB, nB] (head2 (binderIdent qB) cbB pairT [MstgAlt (MDataAlt pairC) [aB, bB] (inner nB (op "+#" [MVarArg (binderIdent aB), MVarArg (binderIdent bB)]) (decRec "loopPair" (binderIdent qB) nB decB))])), entry "loopPair" pairC ["20", "22"]] where qB = lB "qp" 21 [lR]; nB = lB "qn" 22 [iR]; aB = lB "qa" 23 [iR]; bB = lB "qb" 24 [iR]; cbB = lB "qcb" 25 [lR]; decB = lB "qdec" 26 [iR]
badUseMod :: MstgModule; badUseMod = mkMod [maybeWorker "loopBadUse" (MCon justC [MVarArg (lI "mp" 1)]) (decRec "loopBadUse" (lI "mp" 1) (lB "mn" 2 [iR]) (lB "mdec" 5 [iR])), entry "loopBadUse" justC ["41"]]
badBinderMod :: MstgModule; badBinderMod = mkMod [maybeWorker "loopBadBinder" (MVar (lI "mcb" 4)) (decRec "loopBadBinder" (lI "mp" 1) (lB "mn" 2 [iR]) (lB "mdec" 5 [iR])), entry "loopBadBinder" justC ["41"]]
badArityMod :: MstgModule; badArityMod = mkMod [maybeWorker "loopBadArity" (MVar (lI "my" 3)) (MApp (gI "loopBadArity") [MVarArg (lI "mp" 1)]), entry "loopBadArity" justC ["41"]]
threeMod :: MstgModule; threeMod = mkMod [top "loopThree" [iR] (clos [pB, nB] (head2 (binderIdent pB) cbB threeT [MstgAlt (MDataAlt aC) [aB] (inner nB (MVar (binderIdent aB)) (decRec "loopThree" (binderIdent pB) nB decB)), MstgAlt (MDataAlt bC) [bB] (MVar (binderIdent bB)), MstgAlt (MDataAlt cC) [cB] (MVar (binderIdent cB))])), entry "loopThree" aC ["42"]] where pB = lB "tp" 41 [lR]; nB = lB "tn" 42 [iR]; aB = lB "ta" 43 [iR]; bB = lB "tb" 44 [iR]; cB = lB "tc" 45 [iR]; cbB = lB "tcb" 46 [lR]; decB = lB "tdec" 47 [iR]
nonRecMod :: MstgModule; nonRecMod = mkMod [top "loopNonRec" [iR] (clos [pB, nB] (head2 (binderIdent pB) cbB maybeT [MstgAlt (MDataAlt nothC) [] (litE "0"), MstgAlt (MDataAlt justC) [yB] (inner nB (MVar (binderIdent yB)) (decRec "otherH" (binderIdent pB) nB decB))])), top "otherH" [iR] (clos [lB "hx" 58 [lR], lB "hn" 59 [iR]] (litE "7")), entry "loopNonRec" justC ["41"]] where pB = lB "np" 51 [lR]; nB = lB "nn" 52 [iR]; yB = lB "ny" 53 [iR]; cbB = lB "ncb" 54 [lR]; decB = lB "ndec" 55 [iR]
shadowMod :: MstgModule; shadowMod = mkMod [top "f" [lR] (MThunk (MLet False [MstgBind (lB "x" 0 [lR]) (MThunk (litE "1"))] (MLet False [MstgBind (lB "x" 0 [lR]) (MThunk (litE "2"))] (MVar (lI "x" 0)))))]
positives :: [MstgModule]; positives = [maybeMod, eitherMod, pairMod]
ev :: MstgModule -> Either EvalError EvalValue; ev mm = evalModule mm (gI "entry") []
fullRes :: MstgModule -> Either [LintError] MstgModule; fullRes mm = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm
main :: IO (); main = do
  putStrLn ("lint-input:" ++ show (all (\m -> lintModule m == Right ()) (positives ++ [badUseMod, threeMod, nonRecMod])))
  putStrLn ("count:" ++ show (map countSpecConstrSites positives))
  putStrLn ("clone:" ++ show ("$specJust" `isInfixOf` show (specConstr maybeMod) && "$specLeft" `isInfixOf` show (specConstr eitherMod) && "$spec" `isInfixOf` show (specConstr pairMod)))
  putStrLn ("spec-eval:" ++ show (all (\m -> ev m == ev (specConstr m)) positives))
  putStrLn ("full-eval:" ++ show (all (\m -> case fullRes m of Right m2 -> ev m2 == ev m && "$spec" `isInfixOf` show m2 && lintModule m2 == Right (); Left _ -> False) positives))
  putStrLn ("pipe-names:" ++ show ("spec-constr" `elem` map passName defaultPipeline))
  putStrLn ("idem:" ++ show (all (\m -> specConstr (specConstr m) == specConstr m) positives))
  putStrLn ("neg-kept:" ++ show (all (\m -> specConstr m == m) [badUseMod, badBinderMod, badArityMod, threeMod, nonRecMod]))
  case runMstgPipeline (defaultOptEnv jvm25Profile) [passSpecConstr] shadowMod of Left _ -> putStrLn ("shadow:LEFT," ++ show (specConstr shadowMod == shadowMod)); Right _ -> putStrLn "shadow:RIGHT"
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w279-s6a-") as td:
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
        for n in ("specConstr", "countSpecConstrSites", "malformedBinderInput", "[Loop-Carried Constructor Specialization]"):
            self.assertIn(n, g)
        self.assertGreaterEqual(o.count("passSpecConstr"), 3)
        self.assertIn("passSpecConstr", o.split("defaultPipeline ::", 1)[1].split("\n]", 1)[0])
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive(self):
        self.assertEqual(self.o.get("lint-input"), "True")
        self.assertEqual(self.o.get("count"), "[1,1,1]")
        for k in ("clone", "spec-eval", "full-eval", "pipe-names", "idem"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative(self):
        self.assertEqual(self.o.get("neg-kept"), "True")
        self.assertEqual(self.o.get("shadow"), "LEFT,True")
if __name__ == "__main__": unittest.main()
