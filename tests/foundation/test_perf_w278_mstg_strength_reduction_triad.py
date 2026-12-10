#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w278-s6a: unboxed const folding, pow2 strength reduction, known-tag switch.

Regression: ``quotInt#``/``remInt#``/shift literals never folded (foldPrim had
no arms), one-operand-constant ``timesInt#``/``quotWord#``/``remWord#`` kept
division/multiply primops at every tier, and a tick-wrapped literal switch
with a preceding non-matching literal head refused to fold.
Positive (+): literal quot/rem/shift/negate fold with wrapped values,
``timesInt# x 8`` -> ``uncheckedShiftL#``, ``quotWord# x 8`` -> ``RL`` shift,
``remWord# x 8`` -> ``and#`` mask (sign-safe lanes only, ``-O2`` tier only),
literal switches fold through ticks; lint clean, ``MstgEval`` -O0 == -O2
where Eval supports the primop (refusal-parity at its div/shift boundary).
Negative (-): zero divisor, ``minBound quot -1``, variable-dividend signed
``quotInt#`` (bare RA shift would floor, not truncate), data-head switches,
and shadowed modules stay unfolded or refuse fail-closed.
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
import MstgEval (EvalError, EvalValue(..), evalModule)
import MstgLint (lintModule)
import MstgOpt (MstgToDo, defaultOptEnv, passPeephole, passStrengthReduce, runMstgPipeline)
import qualified StgMultiTargetPipeline as Multi
gI :: String -> MstgIdent; gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent; lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> MstgBinder; gB n = MstgBinder (gI n) [] (Just False)
lB :: String -> Integer -> MstgBinder; lB n o = MstgBinder (lI n o) [] Nothing
pairC :: MstgIdent; pairC = MstgIdent (Just "p") (Just "P") "d" "Pair" Nothing Nothing
othC :: MstgIdent; othC = MstgIdent (Just "p") (Just "P") "d" "Other" Nothing Nothing
pairT :: MstgIdent; pairT = MstgIdent (Just "p") (Just "P") "t" "PairT" Nothing Nothing
cons :: [MstgDataCon]; cons = [MstgDataCon pairC pairT 1 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"]), MstgDataCon othC pairT 2 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"])]
mkMod :: [MstgItem] -> MstgModule; mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] cons [MstgTyCon pairT [(pairC, 1), (othC, 2)]] [] items
top :: String -> MstgRhs -> MstgItem; top n rhs = MBindGroup False [MstgBind (gB n) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs; clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> String -> MstgArg; lit t n = MLitArg (NumberLit t n)
opR :: String -> String -> [MstgArg] -> MstgExpr; opR t o a = MOp (MPrimOp o) a [MstgRep t] Nothing
litE :: String -> MstgExpr; litE n = MLit (NumberLit "int" n)
nullMod :: MstgExpr -> MstgModule; nullMod body = mkMod [top "entry" (clos [] body)]
parMod :: String -> String -> String -> MstgModule; parMod t o c = mkMod [top "entry" (clos [lB "x" 1] (opR t o [MVarArg (lI "x" 1), lit t c]))]
ev0 :: MstgModule -> Either EvalError EvalValue; ev0 mm = evalModule mm (gI "entry") []
ev1 :: MstgModule -> Integer -> Either EvalError EvalValue; ev1 mm v = evalModule mm (gI "entry") [VInt v]
isL :: Either EvalError EvalValue -> Bool; isL (Left _) = True; isL _ = False
runP :: [MstgToDo] -> MstgModule -> MstgModule; runP ps mm = case runMstgPipeline (defaultOptEnv jvm25Profile) ps mm of Right m2 -> m2; Left _ -> mm
peep :: MstgModule -> String; peep mm = show (runP [passPeephole] mm)
strm :: MstgModule -> String; strm mm = show (runP [passStrengthReduce] mm)
has :: String -> String -> Bool; has s = isInfixOf s
foldQuot :: MstgModule; foldQuot = nullMod (opR "int" "quotInt#" [lit "int" "42", lit "int" "6"])
foldRem :: MstgModule; foldRem = nullMod (opR "int" "remInt#" [lit "int" "-42", lit "int" "5"])
foldShift :: MstgModule; foldShift = nullMod (opR "int" "uncheckedShiftRA#" [lit "int" "-16", lit "int" "2"])
foldNeg :: MstgModule; foldNeg = nullMod (opR "int" "negateInt#" [lit "int" "42"])
foldMul :: MstgModule; foldMul = nullMod (opR "int" "*#" [lit "int" "6", lit "int" "7"])
divZero :: MstgModule; divZero = nullMod (opR "int" "quotInt#" [lit "int" "42", lit "int" "0"])
minQuot :: MstgModule; minQuot = nullMod (opR "int" "quotInt#" [lit "int" "-9223372036854775808", lit "int" "-1"])
timesVar :: MstgModule; timesVar = parMod "int" "timesInt#" "8"
quotWordV :: MstgModule; quotWordV = parMod "word" "quotWord#" "8"
remWordV :: MstgModule; remWordV = parMod "word" "remWord#" "8"
quotIntVar :: MstgModule; quotIntVar = parMod "int" "quotInt#" "8"
quotIntLit :: MstgModule; quotIntLit = nullMod (opR "int" "quotInt#" [lit "int" "42", lit "int" "8"])
switchAlts :: String -> [MstgAlt]; switchAlts hit = [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (litE "1"), MstgAlt (MLitAlt (NumberLit "int" hit)) [] (opR "int" "*#" [lit "int" "6", lit "int" "7"]), MstgAlt MDefaultAlt [] (litE "9")]
switchMod :: MstgModule; switchMod = nullMod (MCase (MTick "prof" (MLit (NumberLit "int" "42"))) (lB "s" 5) (MPrimAlt (MstgRep "int")) (switchAlts "42"))
switchDef :: MstgModule; switchDef = nullMod (MCase (MChargeBytes 4 (MLit (NumberLit "int" "9"))) (lB "s" 5) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (litE "1"), MstgAlt MDefaultAlt [] (litE "7")])
switchData :: MstgModule; switchData = nullMod (MCase (MLit (NumberLit "int" "42")) (lB "s" 5) (MPrimAlt (MstgRep "int")) [MstgAlt (MDataAlt pairC) [lB "a" 6, lB "b" 7] (litE "1"), MstgAlt (MLitAlt (NumberLit "int" "42")) [] (litE "2")])
shadowMod :: MstgModule; shadowMod = mkMod [top "f" (MThunk (MLet False [MstgBind (lB "x" 0) (MThunk (litE "1"))] (MLet False [MstgBind (lB "x" 0) (MThunk (litE "2"))] (MVar (lI "x" 0)))))]
tierHas :: Multi.MstgOptTier -> MstgModule -> String -> Bool; tierHas tier mm needle = case Multi.runMstgOptTier tier jvm25Profile mm of Right m2 -> needle `has` show m2; Left _ -> False
twiceStr :: MstgModule -> Bool; twiceStr mm = let m1 = runP [passStrengthReduce] mm in runP [passStrengthReduce] m1 == m1
main :: IO (); main = do
  let mods = [foldQuot, foldRem, foldShift, foldNeg, timesVar, quotWordV, remWordV, quotIntVar, switchMod, switchDef]
  putStrLn ("lint-input:" ++ show (all (\m -> lintModule m == Right ()) mods))
  putStrLn ("foldquot:" ++ show (has "NumberLit \"int\" \"7\"" (peep foldQuot) && not (has "quotInt#" (peep foldQuot))))
  putStrLn ("foldrem:" ++ show (has "NumberLit \"int\" \"-2\"" (peep foldRem) && not (has "remInt#" (peep foldRem))))
  putStrLn ("foldshift:" ++ show (has "NumberLit \"int\" \"-4\"" (peep foldShift)))
  putStrLn ("foldneg:" ++ show (has "NumberLit \"int\" \"-42\"" (peep foldNeg)))
  putStrLn ("evalfold:" ++ show (ev0 foldQuot /= ev0 (runP [passPeephole] foldQuot) && ev0 (runP [passPeephole] foldQuot) == Right (VInt 7)))
  putStrLn ("evalparity:" ++ show (ev0 foldMul == ev0 (runP [passPeephole] foldMul) && ev0 foldNeg == ev0 (runP [passPeephole] foldNeg) && ev0 foldMul == Right (VInt 42)))
  putStrLn ("divzero-kept:" ++ show (has "quotInt#" (peep divZero)))
  putStrLn ("minquot-kept:" ++ show (has "quotInt#" (peep minQuot)))
  putStrLn ("times-shift:" ++ show (has "uncheckedShiftL#" (strm timesVar) && not (has "timesInt#" (strm timesVar))))
  putStrLn ("quotword-shift:" ++ show (has "uncheckedShiftRL#" (strm quotWordV) && not (has "quotWord#" (strm quotWordV))))
  putStrLn ("remword-mask:" ++ show (has "\"and#\"" (strm remWordV) && not (has "remWord#" (strm remWordV))))
  putStrLn ("quotintlit-ra:" ++ show (has "uncheckedShiftRA#" (strm quotIntLit)))
  putStrLn ("switchfold:" ++ show (not (has "MCase" (peep switchMod)) && ev0 switchMod == ev0 (runP [passPeephole] switchMod) && ev0 switchMod == Right (VInt 42)))
  putStrLn ("switchdef:" ++ show (not (has "MCase" (peep switchDef)) && ev0 switchDef == Right (VInt 7)))
  putStrLn ("quotintvar-kept:" ++ show (has "quotInt#" (strm quotIntVar) && not (has "uncheckedShiftRA#" (strm quotIntVar))))
  putStrLn ("switchdata-kept:" ++ show (has "MCase" (peep switchData)))
  putStrLn ("o2-only:" ++ show (tierHas Multi.OptFull timesVar "uncheckedShiftL#" && tierHas Multi.OptSafe timesVar "timesInt#" && not (tierHas Multi.OptSafe timesVar "uncheckedShiftL#")))
  putStrLn ("evalbound:" ++ show (isL (ev1 timesVar 21) && isL (ev1 (runP [passStrengthReduce] timesVar) 21)))
  putStrLn ("idem:" ++ show (twiceStr timesVar && twiceStr quotWordV && twiceStr remWordV))
  putStrLn ("lint-o2:" ++ show (case Multi.runMstgOptTier Multi.OptFull jvm25Profile timesVar of Right m2 -> lintModule m2 == Right (); Left _ -> False))
  case runMstgPipeline (defaultOptEnv jvm25Profile) [passStrengthReduce] shadowMod of Left _ -> putStrLn "shadow:LEFT"; Right _ -> putStrLn "shadow:RIGHT"
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w278-s6a-") as td:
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
        g, o = GEN.read_text(), OPT.read_text()
        for n in ("strengthReduceExpr", "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#", "quotInt#", "remInt#"):
            self.assertIn(n, g)
        for n in ("passStrengthReduce", "foldPrim", "quotWord#", "remWord#", "negateInt#"):
            self.assertIn(n, o)
        self.assertIn("passStrengthReduce", o.split("defaultPipeline =")[1].split("]")[0])
        self.assertNotIn("passStrengthReduce", (ROOT / "native-hs/mstg/StgMultiTargetPipeline.hs").read_text().split("optTierPasses OptSafe")[1].split("optTierPasses OptFull")[0])
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive(self):
        for k in ("lint-input", "foldquot", "foldrem", "foldshift", "foldneg", "evalfold", "evalparity"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_positive_strength(self):
        for k in ("times-shift", "quotword-shift", "remword-mask", "quotintlit-ra", "switchfold", "switchdef", "o2-only", "evalbound", "idem", "lint-o2"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative(self):
        for k in ("divzero-kept", "minquot-kept", "quotintvar-kept", "switchdata-kept"):
            self.assertEqual(self.o.get(k), "True", k)
        self.assertEqual(self.o.get("shadow"), "LEFT")
if __name__ == "__main__": unittest.main()
