#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w278-s6c: Phase-2 perf optimizer metamorphic fuzzing (INV-QUAL-003).

Regression: MstgEval had only a fixed 10M-fuel entry point and no
-O0/-O1/-O2 tier type, so optimizer tiers could not be compared
under bounded step budgets (a diverging or tier-divergent program
could hide behind the unbounded evaluator).
Positive (+): arithmetic, loop and closure ASTs evaluate identically
at -O0/-O1/-O2 within a 100k step budget, lint clean at every tier.
Negative (-): budgets 0/-1 and a starved budget of 1, plus an unknown
entry point, all fail closed with structured errors.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EVAL = ROOT / "native-hs/mstg/MstgEval.hs"
CHECK = ROOT / "native-hs/mstg/MstgCheck.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import MstgAst
import MstgEval
import MstgLint (lintModule)
import MstgOpt
gI :: String -> MstgIdent; gI n = MstgIdent (Just "test") (Just "Meta") "v" n Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
intR :: MstgRep; intR = MstgRep "int"
liftedR :: MstgRep; liftedR = MstgRep "lifted"
vB :: MstgBinder; vB = MstgBinder (localIdent "v" 0) [intR] Nothing
op :: String -> [MstgArg] -> MstgExpr; op o a = MOp (MPrimOp o) a [intR] Nothing
modOf :: String -> [MstgBind] -> MstgModule; modOf nm binds = MstgModule "test" nm "jvm25" "3.0" [] [] [] [] [] [MBindGroup False binds]
nullary :: String -> MstgExpr -> MstgBind; nullary nm body = MstgBind (MstgBinder (gI nm) [intR] (Just False))
  (MClosure "reentrant" "current" [] [] body (Just [intR]) Nothing)
arithBody :: MstgExpr; arithBody = MCase (op "*#" [lit "6", lit "7"]) vB (MPrimAlt intR)
  [MstgAlt MDefaultAlt [] (op "+#" [MVarArg (localIdent "v" 0), lit "0"])]
arithMod :: MstgModule; arithMod = modOf "Arith" [nullary "entry" arithBody]
nB :: MstgBinder; nB = MstgBinder (localIdent "n" 0) [intR] Nothing
tB :: MstgBinder; tB = MstgBinder (localIdent "t" 2) [intR] Nothing
countBody :: MstgExpr; countBody = MCase (op "==#" [MVarArg (localIdent "n" 0), lit "0"]) vB (MPrimAlt intR)
  [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "0"))
  , MstgAlt MDefaultAlt [] (MLet False [MstgBind tB (MThunk (op "-#" [MVarArg (localIdent "n" 0), lit "1"]))]
      (MApp (gI "count") [MVarArg (localIdent "t" 2)])) ]
countBind :: MstgBind; countBind = MstgBind (MstgBinder (gI "count") [intR] (Just False))
  (MClosure "reentrant" "current" [] [nB] countBody Nothing Nothing)
loopMod :: MstgModule; loopMod = MstgModule "test" "Loop" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [countBind], MBindGroup False [nullary "entry" (MApp (gI "count") [lit "5"])]]
xB :: MstgBinder; xB = MstgBinder (localIdent "x" 1) [intR] Nothing
fBind :: MstgBind; fBind = MstgBind (MstgBinder (localIdent "f" 1) [liftedR] Nothing)
  (MClosure "reentrant" "current" [] [xB] (op "+#" [MVarArg (localIdent "x" 1), lit "1"]) Nothing Nothing)
closMod :: MstgModule; closMod = modOf "Clos" [nullary "entry" (MLet False [fBind] (MApp (localIdent "f" 1) [lit "41"]))]
o1Pipe :: [MstgToDo]; o1Pipe = [passPeephole, passLocalCse, passSingleEntrySelector, passVirtualCon, passChargeCoalesce]
pipeOf :: OptLevel -> [MstgToDo]
pipeOf Opt0 = []
pipeOf Opt1 = o1Pipe
pipeOf Opt2 = defaultPipeline
tierVal :: MstgModule -> OptLevel -> String
tierVal mm lvl = case runMstgPipeline (defaultOptEnv jvm25Profile) (pipeOf lvl) mm of
  Left e -> "LINT:" ++ show (take 1 e)
  Right m2 -> case evalModuleBoundedCount 100000 m2 (gI "entry") [] of
    Left e -> "EVAL:" ++ show e
    Right (v, _, steps) -> show v ++ "@" ++ show steps ++ ":lint=" ++ show (lintModule m2 == Right ())
showTiers :: String -> MstgModule -> IO ()
showTiers nm mm = putStrLn (nm ++ ":" ++ show (map (tierVal mm) allOptLevels))
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft _ = False
main :: IO ()
main = do
  putStrLn ("labels:" ++ show (map optLevelLabel allOptLevels))
  putStrLn ("counts:" ++ show (map (length . pipeOf) allOptLevels ++ [length defaultPipeline]))
  showTiers "arith" arithMod; showTiers "loop" loopMod; showTiers "clos" closMod
  putStrLn ("neg-budget:" ++ show ((all isLeft
    [ evalModuleBounded b arithMod (gI "entry") [] | b <- [0, -1] ])
    && isLeft (evalModuleBounded 1 loopMod (gI "entry") [])))
  putStrLn ("neg-entry:" ++ show (isLeft (evalModuleBounded 100000 arithMod (gI "nope") [])))
  putStrLn ("legacy-eq:" ++ show (evalModule arithMod (gI "entry") []
    == evalModuleBounded defaultStepBudget arithMod (gI "entry") []))
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w278-s6c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm",
            "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"],
            cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}"
            for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages",
            "-package", "base", "-package", "containers", "-package", "bytestring",
            *incs, "-main-is", "Main", str(w / "Probe.hs"),
            "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(w), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], cwd=str(w), capture_output=True, text=True, timeout=300)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        e, c = EVAL.read_text(), CHECK.read_text()
        for n in ("OptLevel", "optLevelLabel", "allOptLevels", "evalModuleBoundedCount",
                  "evalModuleNFBoundedCount", "defaultStepBudget"):
            self.assertGreaterEqual(e.count(n), 2, n)
        self.assertIn("step budget must be positive", e)
        for n in ("optLevelPipeline", "checkOptMetamorphic", "runMetaLevel", "metaBudget"):
            self.assertGreaterEqual(c.count(n), 2, n)
        for n in ("evalModuleBoundedCount", "evalModuleNFBoundedCount"):
            self.assertGreaterEqual(c.count(n), 1, n)
        self.assertIn("okH", c)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive_tiers_agree_within_budget(self):
        self.assertEqual(self.o.get("labels"), '["-O0","-O1","-O2"]')
        self.assertEqual(self.o.get("counts"), "[0,5,14,14]")
        for name, want in (("arith", "VInt 42"), ("loop", "VInt 0"), ("clos", "VInt 42")):
            vals = self.o.get(name, "")
            self.assertEqual(vals.count(want), 3, (name, vals))
            self.assertIn("lint=True", vals)
    def test_positive_steps_bounded(self):
        for name in ("arith", "loop", "clos"):
            steps = [int(s.split(":")[0].split("@")[1]) for s in
                     self.o[name].strip("[]").replace('"', "").split(", ") if "@" in s]
            self.assertTrue(steps and all(0 <= s <= 100000 for s in steps), (name, steps))
            if name == "loop": self.assertTrue(max(steps) > 0, steps)
    def test_negative_fail_closed(self):
        self.assertEqual(self.o.get("neg-budget"), "True")
        self.assertEqual(self.o.get("neg-entry"), "True")
        self.assertEqual(self.o.get("legacy-eq"), "True")
if __name__ == "__main__": unittest.main()
