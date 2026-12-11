#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w279-s6b: MstgOpt float-out invariant lambdas & dead-arm prune (-O2).

Regression: closures rebuilt per SIMD iteration / per recursive-call
and unreachable duplicate literal/default case arms survived -O2, so
inner loops paid allocation and dispatch the IR already proved dead.
Positive (+): a lambda capturing only loop-invariant locals floats
above MSimdCountedLoop and above a recursive let group (peeling case
alts), duplicate binderless literal arms and later default arms are
pruned keeping first-match/default-last order, results idempotent,
lint-clean, MstgEval agrees three ways (-O0, this pass, full pipeline).
Negative (-): lambdas capturing the loop index, an intervening let
binder, or case binders stay put; bindered literal duplicates and
distinct literals are kept; shadowed malformed modules fail closed.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
OPT = ROOT / "native-hs/mstg/MstgOpt.hs"
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import MstgAst
import MstgEval (EvalError, EvalValue, evalModule)
import MstgLint (LintError, lintModule)
import MstgOpt (defaultOptEnv, defaultPipeline, passFloatOutDeadArm, passName, runMstgPipeline)
import MstgOptGeneral (countDeadArmSites, countFloatOutSites, floatOutDeadArm, floatOutInvariant, pruneDeadAlts)
iR, lR :: MstgRep; iR = MstgRep "int"; lR = MstgRep "lifted"
gI :: String -> MstgIdent; gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent; lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> [MstgRep] -> MstgBinder; gB n rs = MstgBinder (gI n) rs (Just False)
lB :: String -> Integer -> [MstgRep] -> MstgBinder; lB n o rs = MstgBinder (lI n o) rs Nothing
mkMod :: [MstgItem] -> MstgModule; mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] [] items
top :: String -> [MstgRep] -> MstgRhs -> MstgItem; top n rs rhs = MBindGroup False [MstgBind (gB n rs) rhs]
clos :: [MstgIdent] -> [MstgBinder] -> MstgExpr -> MstgRhs; clos free args body = MClosure "updatable" "dont-care" free args body Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
litE :: String -> MstgExpr; litE n = MLit (NumberLit "int" n)
op :: String -> [MstgArg] -> MstgExpr; op o a = MOp (MPrimOp o) a [iR] Nothing
plusB :: [MstgBinder] -> MstgBinder -> MstgBinder -> MstgExpr; plusB _ a b = op "+#" [MVarArg (binderIdent a), MVarArg (binderIdent b)]
gBind :: MstgIdent -> MstgBinder -> MstgRhs
gBind capId yB = clos [capId] [yB] (op "+#" [MVarArg (binderIdent yB), MVarArg capId])
simdBody :: MstgBinder -> MstgBinder -> MstgIdent -> MstgExpr
simdBody gB2 idxB capId = MLet False [MstgBind gB2 (gBind capId (lB "sy" 70 [iR]))] (MApp (binderIdent gB2) [MVarArg (binderIdent idxB)])
simdMod :: MstgModule
simdMod = mkMod [top "entry" [iR] (clos [] [] (MLet False [MstgBind xB (MThunk (litE "40"))] (MSimdCountedLoop 8 idxB (lit "3") (simdBody gB2 idxB (binderIdent xB)))))]
  where xB = lB "sx" 71 [iR]; idxB = lB "sidx" 72 [iR]; gB2 = lB "sg" 73 [lR]
simdIdxMod :: MstgModule
simdIdxMod = mkMod [top "entry" [iR] (clos [] [] (MSimdCountedLoop 8 idxB (lit "3") (simdBody gB2 idxB (binderIdent idxB))))] where idxB = lB "sidx" 72 [iR]; gB2 = lB "sg" 73 [lR]
simdLetMod :: MstgModule
simdLetMod = mkMod [top "entry" [iR] (clos [] [] (MSimdCountedLoop 8 idxB (lit "3") (MLet False [MstgBind tB (MThunk (op "+#" [MVarArg (binderIdent idxB), lit "1"]))] (MLet False [MstgBind gB2 (gBind (binderIdent tB) (lB "sy" 70 [iR]))] (MApp (binderIdent gB2) [MVarArg (binderIdent tB)])))))]
  where idxB = lB "sidx" 72 [iR]; tB = lB "st" 74 [iR]; gB2 = lB "sg" 73 [lR]
recMod :: MstgModule
recMod = mkMod [top "entry" [iR] (clos [] [] (MLet False [MstgBind kB (MThunk (litE "40"))] (MLet True [MstgBind fB fRhs] (MApp (binderIdent fB) [lit "3"]))))]
  where kB = lB "rk" 81 [iR]; fB = lB "rf" 82 [lR]; nB = lB "rn" 83 [iR]; cbB = lB "rcb" 84 [iR]; gB2 = lB "rg" 85 [lR]; yB = lB "ry" 86 [iR]; dB = lB "rdec" 87 [iR]
        fRhs = clos [] [nB] (MCase (MVar (binderIdent nB)) cbB (MPrimAlt iR) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLet False [MstgBind gB2 (clos [binderIdent kB] [yB] (plusB [] yB kB))] (MApp (binderIdent gB2) [lit "0"])), MstgAlt MDefaultAlt [] (MLet False [MstgBind dB (MThunk (op "-#" [MVarArg (binderIdent nB), lit "1"]))] (MApp (binderIdent fB) [MVarArg (binderIdent dB)]))])
litAlt :: String -> String -> MstgAlt; litAlt n v = MstgAlt (MLitAlt (NumberLit "int" n)) [] (litE v)
defAlt :: String -> MstgAlt; defAlt v = MstgAlt MDefaultAlt [] (litE v)
caseMod :: String -> [MstgAlt] -> MstgModule
caseMod x alts = mkMod [top "entry" [iR] (clos [] [] (MLet False [MstgBind xB (MThunk (litE x))] (MCase (MVar (binderIdent xB)) cbB (MPrimAlt iR) alts)))] where xB = lB "cx" 91 [iR]; cbB = lB "ccb" 92 [iR]
altsDup, altsDefFirst, altsBindered :: [MstgAlt]
altsDup = [litAlt "1" "10", litAlt "1" "99", defAlt "30", defAlt "99"]
altsDefFirst = [defAlt "30", litAlt "1" "10", litAlt "1" "99", defAlt "99"]
altsBindered = [litAlt "1" "10", MstgAlt (MLitAlt (NumberLit "int" "1")) [lB "cb1" 93 [iR]] (litE "99"), defAlt "30"]
positives :: [MstgModule]; positives = [simdMod, recMod, caseMod "1" altsDup, caseMod "7" altsDup, caseMod "1" altsDefFirst]
negatives :: [MstgModule]; negatives = [simdIdxMod, simdLetMod, caseMod "1" altsBindered]
ev :: MstgModule -> Either EvalError EvalValue; ev mm = evalModule mm (gI "entry") []
fullRes :: MstgModule -> Either [LintError] MstgModule; fullRes mm = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm
entryBody :: MstgModule -> MstgExpr
entryBody mm = case mstgItems mm of (MBindGroup _ [MstgBind _ (MClosure _ _ _ _ body _ _)] : _) -> body; _ -> MLit NullAddrLit
isSimdHoisted, isRecHoisted :: MstgModule -> Bool
isSimdHoisted mm = case entryBody mm of MLet _ [_] (MLet _ [MstgBind _ (MClosure _ _ _ _ _ _ _)] (MSimdCountedLoop _ _ _ _)) -> True; _ -> False
isRecHoisted mm = case entryBody mm of MLet _ [_] (MLet False [MstgBind _ (MClosure _ _ _ _ _ _ _)] (MLet True _ _)) -> True; _ -> False
entryAlts :: MstgModule -> Int
entryAlts mm = case entryBody mm of MLet _ _ (MCase _ _ _ alts) -> length alts; _ -> -1
shadowMod :: MstgModule; shadowMod = mkMod [top "f" [lR] (MThunk (MLet False [MstgBind (lB "x" 0 [lR]) (MThunk (litE "1"))] (MLet False [MstgBind (lB "x" 0 [lR]) (MThunk (litE "2"))] (MVar (lI "x" 0)))))]
main :: IO (); main = do
  putStrLn ("lint-input:" ++ show (all (\m -> lintModule m == Right ()) positives))
  putStrLn ("counts:" ++ show (map countFloatOutSites [simdMod, recMod], map countDeadArmSites [caseMod "1" altsDup, caseMod "1" altsDefFirst]))
  putStrLn ("hoisted:" ++ show (isSimdHoisted (floatOutInvariant simdMod), isRecHoisted (floatOutInvariant recMod)))
  putStrLn ("alts:" ++ show (map (entryAlts . pruneDeadAlts) [caseMod "1" altsDup, caseMod "1" altsDefFirst]))
  putStrLn ("eval-pass:" ++ show (all (\m -> ev m == ev (floatOutDeadArm m)) positives))
  putStrLn ("full-eval:" ++ show (all (\m -> case fullRes m of Right m2 -> ev m2 == ev m && lintModule m2 == Right (); Left _ -> False) positives))
  putStrLn ("pipe-names:" ++ show ("float-out-dead-arm" `elem` map passName defaultPipeline))
  putStrLn ("idem:" ++ show (all (\m -> let m2 = floatOutDeadArm m in floatOutDeadArm m2 == m2) positives))
  putStrLn ("neg-kept:" ++ show (all (\m -> floatOutDeadArm m == m) negatives))
  case runMstgPipeline (defaultOptEnv jvm25Profile) [passFloatOutDeadArm] shadowMod of Left _ -> putStrLn ("shadow:LEFT," ++ show (floatOutDeadArm shadowMod == shadowMod)); Right _ -> putStrLn "shadow:RIGHT"
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w279-s6b-") as td:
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
        for n in ("floatOutDeadArm", "countFloatOutSites", "countDeadArmSites", "malformedBinderInput", "[Invariant Lambda Float-Out]"):
            self.assertIn(n, g)
        self.assertGreaterEqual(o.count("passFloatOutDeadArm"), 3)
        self.assertIn("passFloatOutDeadArm", o.split("defaultPipeline ::", 1)[1].split("\n]", 1)[0])
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive(self):
        self.assertEqual(self.o.get("lint-input"), "True")
        self.assertEqual(self.o.get("counts"), "([1,1],[2,2])")
        self.assertEqual(self.o.get("hoisted"), "(True,True)")
        self.assertEqual(self.o.get("alts"), "[2,2]")
        for k in ("eval-pass", "full-eval", "pipe-names", "idem"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative(self):
        self.assertEqual(self.o.get("neg-kept"), "True")
        self.assertEqual(self.o.get("shadow"), "LEFT,True")
if __name__ == "__main__": unittest.main()
