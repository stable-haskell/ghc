#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w276-s8a: strict-argument worker specialization, lint-graded.

Regression: strict scalar workers (``f x y = x +# y``, countdown ``cd``)
had no ``f$worker`` sibling; known saturated call sites (literal or
scalar-rep variable arguments) stayed on the wrapper ``MApp`` path.
Positive (+): ``strictWorkerWrapper`` emits ``f$worker``/``cd$worker``,
retargets known sites to ``MDirectCall``, leaves unknown sites alone,
is idempotent, and ``MstgEval`` -O0 == -O2 (default pipeline) on entry
and recursive countdown entries with ``MstgLint`` clean.
Negative (-): lifted-rep, non-strict, foreign-body and arity-mismatched
sites are never specialized; shadow-malformed input is unchanged by the
pass and refused (``Left``) by the linted pipeline.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"; OPT = ROOT / "native-hs/mstg/MstgOpt.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import MstgAst
import MstgEval (EvalValue (..), evalModule)
import MstgLint (lintErrors)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgOptGeneral (countStrictWorkerSites, strictWorkerWrapper)
gI :: String -> MstgIdent
gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent
lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> [String] -> MstgBinder
gB n rs = MstgBinder (gI n) (map MstgRep rs) Nothing
lB :: String -> Integer -> [String] -> MstgBinder
lB n o rs = MstgBinder (lI n o) (map MstgRep rs) Nothing
mkMod :: [MstgItem] -> MstgModule
mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] [] items
top :: String -> [String] -> MstgRhs -> MstgItem
top n rs rhs = MBindGroup False [MstgBind (gB n rs) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs
clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> MstgArg
lit t = MLitArg (NumberLit "int" t)
plus :: MstgIdent -> MstgIdent -> MstgExpr
plus a b = MOp (MPrimOp "+#") [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
fBody :: MstgExpr
fBody = plus (lI "x" 0) (lI "y" 1)
cdBody :: MstgExpr
cdBody = MLet True [ MstgBind (lB "t" 2 ["int"]) (MThunk (MOp (MPrimOp "-#") [MVarArg (lI "n" 0), lit "1"] [MstgRep "int"] Nothing))
  , MstgBind (lB "a2" 4 ["int"]) (MThunk (plus (lI "acc" 1) (lI "n" 0))) ]
  (MCase (MVar (lI "n" 0)) (lB "scr" 5 ["int"]) (MPrimAlt (MstgRep "int"))
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar (lI "acc" 1))
    , MstgAlt MDefaultAlt [lB "d" 6 ["int"]] (MApp (gI "cd") [MVarArg (lI "t" 2), MVarArg (lI "a2" 4)]) ])
posMod :: MstgModule
posMod = mkMod
  [ top "f" ["int"] (clos [lB "x" 0 ["int"], lB "y" 1 ["int"]] fBody)
  , top "cd" ["int"] (clos [lB "n" 0 ["int"], lB "acc" 1 ["int"]] cdBody)
  , top "lazyFn" ["int"] (clos [lB "x" 0 ["int"]] (MLit (NumberLit "int" "42")))
  , top "ffiFn" ["int"] (clos [lB "x" 0 ["int"]] (MOp (MForeignStatic "c" "P" "lab" False) [MVarArg (lI "x" 0)] [MstgRep "int"] Nothing))
  , top "main" [] (clos [] (MApp (gI "f") [lit "10", lit "5"]))
  , top "entry" [] (clos [lB "a" 0 ["int"]] (MApp (gI "f") [MVarArg (lI "a" 0), lit "3"]))
  , top "entryLift" [] (clos [lB "b" 0 ["lifted"]] (MApp (gI "f") [MVarArg (lI "b" 0), lit "3"]))
  , top "badArity" [] (clos [lB "a" 0 ["int"]] (MApp (gI "f") [MVarArg (lI "a" 0)]))
  , top "useLazy" [] (clos [] (MApp (gI "lazyFn") [lit "1"]))
  , top "useFfi" [] (clos [] (MApp (gI "ffiFn") [lit "1"]))
  , top "run" [] (clos [] (MApp (gI "cd") [lit "5", lit "0"])) ]
shadowMod :: MstgModule
shadowMod = mkMod [top "f" ["int"] (MThunk (MLet False [MstgBind (lB "x" 0 ["int"]) (MThunk (MLit (NumberLit "int" "1")))] (MLet False [MstgBind (lB "x" 0 ["int"]) (MThunk (MLit (NumberLit "int" "2")))] (MVar (lI "x" 0)))))]
names :: MstgModule -> [String]
names mm = [miName (binderIdent b) | MBindGroup _ bs <- mstgItems mm, MstgBind b _ <- bs]
bodyOf :: MstgModule -> String -> String
bodyOf mm n = case [r | MBindGroup _ bs <- mstgItems mm, MstgBind b r <- bs, miName (binderIdent b) == n] of
  (MClosure _ _ _ _ bd _ _ : _) -> show bd; _ -> "NONE"
ev :: MstgModule -> String -> Either String EvalValue
ev mm n = case evalModule mm (gI n) [] of
  Right v -> Right v; Left e -> Left (show e)
showE :: Either String EvalValue -> String
showE (Right (VInt i)) = "VInt:" ++ show i
showE other = "OTHER:" ++ show other
pipeLines :: [String]
pipeLines = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline posMod of
  Right pm -> [ "pipe-lint:" ++ show (lintErrors pm == [])
    , "pipe-worker:" ++ show ("f$worker" `elem` names pm || "MDirectCall" `isInfixOf` bodyOf pm "main")
    , "pipe-eval:" ++ showE (ev pm "main") ++ "|" ++ showE (ev pm "run") ]
  Left es -> ["pipe-lint:LEFT:" ++ show (length es)]
shadowLine :: String
shadowLine = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline shadowMod of
  Right _ -> "pipe-shadow:RIGHT"; Left _ -> "pipe-shadow:LEFT"
main :: IO ()
main = do
  let w = strictWorkerWrapper jvm25Profile posMod
      w2 = strictWorkerWrapper jvm25Profile w
      out = [ "count:" ++ show (countStrictWorkerSites jvm25Profile posMod)
        , "worker-f:" ++ show ("f$worker" `elem` names w), "worker-cd:" ++ show ("cd$worker" `elem` names w)
        , "worker-lazy:" ++ show ("lazyFn$worker" `elem` names w), "worker-ffi:" ++ show ("ffiFn$worker" `elem` names w)
        , "main-body:" ++ bodyOf w "main", "entry-body:" ++ bodyOf w "entry"
        , "lift-body:" ++ bodyOf w "entryLift", "arity-body:" ++ bodyOf w "badArity"
        , "cdself:" ++ show ("\"cd$worker\"" `isInfixOf` bodyOf w "cd")
        , "lint-pass:" ++ show (lintErrors posMod == [] && lintErrors w == []), "idem:" ++ show (w2 == w)
        , "eval-main:" ++ showE (ev posMod "main") ++ "|" ++ showE (ev w "main")
        , "eval-run:" ++ showE (ev posMod "run") ++ "|" ++ showE (ev w "run")
        , "eval-eq:" ++ show (ev posMod "main" == ev w "main" && ev posMod "run" == ev w "run")
        , "malformed:" ++ show (strictWorkerWrapper jvm25Profile shadowMod == shadowMod) ]
  mapM_ putStrLn (out ++ pipeLines ++ [shadowLine])
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w276-s8a-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0; subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}", f"-i{w/'native-hs/jstg'}"]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "containers", "-package", "bytestring", *incs,
            "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=120)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        g, o = GEN.read_text(), OPT.read_text()
        self.assertIn("strictWorkerWrapper", g); self.assertIn("countStrictWorkerSites", g)
        self.assertIn("passStrictWorkerWrapper", o); self.assertIn("strictWorkerWrapper", o)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_worker(self):
        self.assertGreaterEqual(int(self.o.get("count", "0")), 3)
        self.assertEqual(self.o.get("worker-f"), "True"); self.assertEqual(self.o.get("worker-cd"), "True")
        self.assertIn("MDirectCall", self.o.get("main-body", "")); self.assertIn("$worker", self.o.get("main-body", ""))
        self.assertIn("MDirectCall", self.o.get("entry-body", ""))
    def test_positive_equivalence(self):
        self.assertEqual(self.o.get("lint-pass"), "True"); self.assertEqual(self.o.get("idem"), "True")
        self.assertEqual(self.o.get("eval-eq"), "True"); self.assertEqual(self.o.get("eval-main"), "VInt:15|VInt:15")
        self.assertEqual(self.o.get("eval-run"), "VInt:15|VInt:15"); self.assertEqual(self.o.get("cdself"), "False")
        self.assertEqual(self.o.get("pipe-lint"), "True"); self.assertEqual(self.o.get("pipe-eval"), "VInt:15|VInt:15")
        self.assertEqual(self.o.get("pipe-worker"), "True")
    def test_negative_sites(self):
        self.assertEqual(self.o.get("worker-lazy"), "False"); self.assertEqual(self.o.get("worker-ffi"), "False")
        self.assertNotIn("$worker", self.o.get("lift-body", "")); self.assertNotIn("$worker", self.o.get("arity-body", ""))
        self.assertEqual(self.o.get("malformed"), "True"); self.assertEqual(self.o.get("pipe-shadow"), "LEFT")
if __name__ == "__main__": unittest.main()
