#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s8a: duplicate-binding CSE + constructor specialization.

Regression: duplicate local bindings and cases on manifest constructors
survived ``--opt-mstg=none`` / zero-pass linted compiles, because only
dead-binding elimination and wrapper inlining ran in the cleanup.
Positive (+): equal-RHS local bindings fold to the keeper, direct /
let-bound / top-bound known-constructor cases fold to the matching arm,
and the result passes the ``-dmstg-lint`` boundary at zero passes.
Negative (-): differing RHSs, group-referencing recursive duplicates,
and known-constructor cases with no matching/default arm are kept;
malformed shadow modules pass through unchanged and are refused.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
UNI = ROOT / "native-hs/mstg/UnifiedMstgPhasePipe.hs"
MULTI = ROOT / "native-hs/mstg/StgMultiTargetPipeline.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import MstgAst
import MstgLint (lintModule)
import UnifiedMstgPhasePipe
import qualified StgMultiTargetPipeline as Multi
gI :: String -> MstgIdent
gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent
lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> MstgBinder
gB n = MstgBinder (gI n) [] Nothing
lB :: String -> Integer -> MstgBinder
lB n o = MstgBinder (lI n o) [] Nothing
liftedB :: String -> Integer -> MstgBinder
liftedB n o = MstgBinder (lI n o) [MstgRep "lifted"] Nothing
pairC, otherC, pairT :: MstgIdent
pairC = MstgIdent (Just "p") (Just "P") "d" "Pair" Nothing Nothing
otherC = MstgIdent (Just "p") (Just "P") "d" "Other" Nothing Nothing
pairT = MstgIdent (Just "p") (Just "P") "t" "PairT" Nothing Nothing
cons :: [MstgDataCon]
cons = [MstgDataCon pairC pairT 1 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"]), MstgDataCon otherC pairT 2 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"])]
mkMod :: [MstgItem] -> MstgModule
mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] cons [MstgTyCon pairT [(pairC, 1), (otherC, 2)]] [] items
top :: String -> MstgRhs -> MstgItem
top n rhs = MBindGroup False [MstgBind (gB n) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs
clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> MstgArg
lit n = MLitArg (NumberLit "int" n)
thunkLit :: String -> MstgRhs
thunkLit n = MThunk (MLit (NumberLit "int" n))
casePair :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
casePair scrut b alts = MCase scrut b (MAlgAlt pairT) alts
dupBody, specBoundBody, recBody, missBody, topBody :: MstgExpr
dupBody = MLet False [MstgBind (lB "keepMe" 0) (thunkLit "7")] (MLet False [MstgBind (lB "dropMe" 1) (thunkLit "7")] (MLet False [MstgBind (lB "diffMe" 2) (thunkLit "9")] (MApp (gI "g") [MVarArg (lI "keepMe" 0), MVarArg (lI "dropMe" 1), MVarArg (lI "diffMe" 2)])))
specBoundBody = MLet False [MstgBind (liftedB "boundV" 20) (MThunk (MCon pairC [lit "5", lit "6"]))] (casePair (MVar (lI "boundV" 20)) (liftedB "scrutB" 21) [MstgAlt (MDataAlt pairC) [liftedB "fldOne" 22, liftedB "fldTwo" 23] (MVar (lI "fldTwo" 23)), MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
recBody = MLet True [MstgBind (lB "recKeep" 40) (thunkLit "7"), MstgBind (lB "recDrop" 41) (thunkLit "7"), MstgBind (lB "recA" 42) (MThunk (MApp (gI "g") [MVarArg (lI "recA" 42)])), MstgBind (lB "recB" 43) (MThunk (MApp (gI "g") [MVarArg (lI "recA" 42)]))] (MApp (gI "g") [MVarArg (lI "recKeep" 40), MVarArg (lI "recDrop" 41), MVarArg (lI "recA" 42), MVarArg (lI "recB" 43)])
missBody = casePair (MCon pairC [lit "1", lit "2"]) (liftedB "scrutM" 30) [MstgAlt (MDataAlt otherC) [liftedB "othOne" 31, liftedB "othTwo" 32] (MVar (lI "othOne" 31))]
topBody = casePair (MVar (gI "topCon")) (liftedB "scrutT" 50) [MstgAlt (MDataAlt pairC) [liftedB "topOne" 51, liftedB "topTwo" 52] (MVar (lI "topTwo" 52)), MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))]
cleanMod :: MstgModule
cleanMod = mkMod [ top "dupEntry" (clos [] dupBody)
  , top "specDirect" (clos [liftedB "argA" 10] (casePair (MCon pairC [MVarArg (lI "argA" 10), lit "3"]) (liftedB "scrutD" 11) [MstgAlt (MDataAlt pairC) [liftedB "fldA" 12, liftedB "fldB" 13] (MVar (lI "fldA" 12)), MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))]))
  , top "specBound" (clos [] specBoundBody), top "specMiss" (clos [] missBody), top "specTop" (clos [] topBody)
  , top "recDup" (clos [] recBody)
  , top "topCon" (MConRhs "dont-care" pairC [lit "7", lit "8"] Nothing)
  , top "g" (clos [liftedB "z" 60] (MVar (lI "z" 60))) ]
shadowMod :: MstgModule
shadowMod = mkMod [top "f" (MThunk (MLet False [MstgBind (lB "x" 0) (thunkLit "1")] (MLet False [MstgBind (lB "x" 0) (thunkLit "2")] (MVar (lI "x" 0)))))]
bodyOf :: MstgModule -> String -> String
bodyOf mm n = case [r | MBindGroup _ bs <- mstgItems mm, MstgBind b r <- bs, miName (binderIdent b) == n] of
  (MClosure _ _ _ _ bd _ _ : _) -> show bd; _ -> "NONE"
main :: IO ()
main = do
  let folded = foldDuplicateBindings cleanMod; specd = specializeKnownConstructors cleanMod
      cleaned = cleanupOptModule cleanMod
  putStrLn ("lint-input:" ++ show (lintModule cleanMod == Right ()))
  putStrLn ("dup-folded:" ++ show (not ("dropMe" `isInfixOf` bodyOf folded "dupEntry") && "keepMe" `isInfixOf` bodyOf folded "dupEntry")) >> putStrLn ("dup-diff-kept:" ++ show ("diffMe" `isInfixOf` bodyOf folded "dupEntry"))
  putStrLn ("dup-entry:" ++ bodyOf folded "dupEntry") >> putStrLn ("rec-fold:" ++ show (not ("recDrop" `isInfixOf` bodyOf folded "recDup") && "recB" `isInfixOf` bodyOf folded "recDup" && "recKeep" `isInfixOf` bodyOf folded "recDup"))
  putStrLn ("spec-direct:" ++ show (not ("MCase" `isInfixOf` bodyOf specd "specDirect") && "argA" `isInfixOf` bodyOf specd "specDirect" && not ("fldA" `isInfixOf` bodyOf specd "specDirect")))
  putStrLn ("spec-bound:" ++ show (not ("MCase" `isInfixOf` bodyOf specd "specBound") && "\"6\"" `isInfixOf` bodyOf specd "specBound")) >> putStrLn ("spec-top:" ++ show (not ("MCase" `isInfixOf` bodyOf specd "specTop") && "\"8\"" `isInfixOf` bodyOf specd "specTop"))
  putStrLn ("spec-miss-kept:" ++ show ("MCase" `isInfixOf` bodyOf specd "specMiss"))
  putStrLn ("cleanup-bound-dead:" ++ show (not ("boundV" `isInfixOf` bodyOf cleaned "specBound") && not ("MCase" `isInfixOf` bodyOf cleaned "specBound")))
  putStrLn ("lint-clean:" ++ show (lintModule cleaned == Right ())) >> putStrLn ("idem:" ++ show (cleanupOptModule cleaned == cleaned)) >> putStrLn ("multi-same:" ++ show (Multi.foldDuplicateBindings cleanMod == folded && Multi.specializeKnownConstructors cleanMod == specd))
  putStrLn ("malformed-fold:" ++ show (foldDuplicateBindings shadowMod == shadowMod)) >> putStrLn ("malformed-spec:" ++ show (specializeKnownConstructors shadowMod == shadowMod)) >> putStrLn ("malformed-cleanup:" ++ show (cleanupOptModule shadowMod == shadowMod))
  case runMstgOptPhaseLint jvm25Profile (Just []) True cleanMod of
    Right mm2 -> putStrLn ("phase-clean:" ++ show (not ("dropMe" `isInfixOf` bodyOf mm2 "dupEntry") && not ("MCase" `isInfixOf` bodyOf mm2 "specBound") && "keepMe" `isInfixOf` bodyOf mm2 "dupEntry"))
    Left e -> putStrLn ("phase-clean:LEFT:" ++ e)
  case runMstgOptPhaseLint jvm25Profile (Just []) True shadowMod of
    Right _ -> putStrLn "phase-shadow:RIGHT"
    Left e -> putStrLn ("phase-shadow:LEFT:" ++ show ("shadow" `isInfixOf` e))
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w274-s8a-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm", "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}" for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "containers", "-package", "bytestring", "-package", "directory", "-package", "unix", "-package", "filepath",
            *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=120)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        u, m = UNI.read_text(), MULTI.read_text()
        head = u.split(") where")[0]
        for n in ("foldDuplicateBindings", "specializeKnownConstructors", "cleanupOptModule", "malformedBinderInput"):
            self.assertIn(n, head + u)
        self.assertIn("specializeKnownConstructors (foldDuplicateBindings", u)
        self.assertIn("lint-guarded", u)
        for n in ("foldDuplicateBindings", "specializeKnownConstructors", "cleanupOptModule"):
            self.assertGreaterEqual(m.count(n), 2)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive_fold(self):
        self.assertEqual(self.o.get("lint-input"), "True")
        self.assertEqual(self.o.get("dup-folded"), "True")
        self.assertEqual(self.o.get("rec-fold"), "True")
        self.assertNotIn("dropMe", self.o.get("dup-entry", ""))
    def test_positive_specialize(self):
        for k in ("spec-direct", "spec-bound", "spec-top", "cleanup-bound-dead"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_positive_lint_phase(self):
        for k in ("lint-clean", "idem", "multi-same", "phase-clean"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative_kept(self):
        for k in ("dup-diff-kept", "spec-miss-kept"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative_malformed(self):
        for k in ("malformed-fold", "malformed-spec", "malformed-cleanup"):
            self.assertEqual(self.o.get(k), "True", k)
        self.assertEqual(self.o.get("phase-shadow"), "LEFT:True")
if __name__ == "__main__": unittest.main()
