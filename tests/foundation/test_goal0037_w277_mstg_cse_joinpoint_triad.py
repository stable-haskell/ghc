#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s8a: safe local CSE + join-point preservation.
Regression: duplicate pure thunk binds in a let chain were recomputed;
a join point could escape as a value or be jumped at wrong arity unchecked.
Positive (+): ``localCse`` merges identical pure non-recursive let-chain
binds, idempotent, lint-clean, ``MstgEval`` -O0 == CSE == -O2 pipeline.
Negative (-): no merge across case/join barriers or for impure RHS;
``jumped-to`` joins never merged; join-as-value/arity lint refused;
shadow-malformed input unchanged (pipeline ``Left``).
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"; OPT = ROOT / "native-hs/mstg/MstgOpt.hs"; LINT = ROOT / "native-hs/mstg/MstgLint.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import MstgAst
import MstgEval (EvalValue (..), evalModule)
import MstgLint (LintError (..), lintErrors)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgOptGeneral (countCseSites, localCse)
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
prim :: String -> MstgIdent -> MstgIdent -> MstgExpr
prim op a b = MOp (MPrimOp op) [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
plus :: MstgIdent -> MstgIdent -> MstgExpr
plus = prim "+#"
let1 :: String -> Integer -> MstgExpr -> MstgExpr -> MstgExpr
let1 n o e body = MLet False [MstgBind (lB n o ["int"]) (MThunk e)] body
xI, yI :: MstgIdent
xI = lI "x" 0; yI = lI "y" 1
sumXY :: MstgExpr
sumXY = plus xI yI
calcBody :: MstgExpr
calcBody = let1 "a" 10 sumXY (let1 "b" 11 sumXY (let1 "c" 12 (prim "*#" xI yI)
  (let1 "d" 13 sumXY (let1 "e" 14 (plus (lI "a" 10) (lI "b" 11)) (let1 "f" 15 (plus (lI "c" 12) (lI "d" 13)) (plus (lI "e" 14) (lI "f" 15)))))))
posMod :: MstgModule
posMod = mkMod [ top "calc" ["int"] (clos [lB "x" 0 ["int"], lB "y" 1 ["int"]] calcBody)
  , top "main" [] (clos [] (MApp (gI "calc") [lit "10", lit "5"])) ]
branchBody :: MstgExpr
branchBody = let1 "a" 10 sumXY (MCase (MVar (lI "a" 10)) (lB "s" 14 ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (let1 "b" 11 sumXY (plus (lI "b" 11) (lI "a" 10)))
  , MstgAlt MDefaultAlt [] (MVar (lI "a" 10)) ])
branchMod :: MstgModule
branchMod = mkMod [top "br" ["int"] (clos [lB "x" 0 ["int"], lB "y" 1 ["int"]] branchBody)]
fgn :: MstgExpr
fgn = MOp (MForeignStatic "c" "P" "lab" False) [MVarArg xI] [MstgRep "int"] Nothing
impureMod :: MstgModule
impureMod = mkMod [top "imp" ["int"] (clos [lB "x" 0 ["int"]] (let1 "a" 10 fgn (let1 "b" 11 fgn (plus (lI "a" 10) (lI "b" 11)))))]
joinBind :: MstgBind
joinBind = MstgBind (lB "j" 20 ["int"]) (MClosure "jumped-to" "current" [] [lB "q" 21 ["int"]] (plus (lI "q" 21) (lI "q" 21)) Nothing Nothing)
mkJoinMod :: MstgExpr -> MstgModule
mkJoinMod body = mkMod [ top "sink" ["int"] (clos [lB "v" 30 ["int"]] (MVar (lI "v" 30)))
  , top "jmain" [] (clos [] (MLetNoEscape False [joinBind] body)) ]
joinMod, badEscMod, badArityMod :: MstgModule
joinMod = mkJoinMod (MApp (lI "j" 20) [lit "21"])
badEscMod = mkJoinMod (MApp (gI "sink") [MVarArg (lI "j" 20)])
badArityMod = mkJoinMod (MApp (lI "j" 20) [])
shadowMod :: MstgModule
shadowMod = mkMod [top "f" ["int"] (MThunk (MLet False [MstgBind (lB "x" 0 ["int"]) (MThunk (MLit (NumberLit "int" "1")))] (MLet False [MstgBind (lB "x" 0 ["int"]) (MThunk (MLit (NumberLit "int" "2")))] (MVar (lI "x" 0)))))]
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
    , "pipe-eval:" ++ showE (ev pm "main"), "pipe-b:" ++ show ("\"b\"" `isInfixOf` bodyOf pm "calc") ]
  Left es -> ["pipe-lint:LEFT:" ++ show (length es), "pipe-eval:LEFT", "pipe-b:LEFT"]
shadowLine :: String
shadowLine = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline shadowMod of
  Right _ -> "pipe-shadow:RIGHT"; Left _ -> "pipe-shadow:LEFT"
joinLint :: MstgModule -> String
joinLint mm = show [m | e <- lintErrors mm, let m = lintMessage e, "join point" `isInfixOf` m]
main :: IO ()
main = do
  let c = localCse posMod
      out = [ "count:" ++ show (countCseSites posMod), "count-after:" ++ show (countCseSites c)
        , "idem:" ++ show (localCse c == c), "lint-pass:" ++ show (lintErrors posMod == [] && lintErrors c == [])
        , "calc-b:" ++ show ("\"b\"" `isInfixOf` bodyOf c "calc"), "calc-d:" ++ show ("\"d\"" `isInfixOf` bodyOf c "calc")
        , "calc-a:" ++ show ("\"a\"" `isInfixOf` bodyOf c "calc"), "branch-count:" ++ show (countCseSites branchMod)
        , "impure-count:" ++ show (countCseSites impureMod), "join-count:" ++ show (countCseSites joinMod)
        , "join-intact:" ++ show ("jumped-to" `isInfixOf` bodyOf (localCse joinMod) "jmain")
        , "bad-escape:" ++ joinLint badEscMod, "bad-arity:" ++ joinLint badArityMod
        , "eval-main:" ++ showE (ev posMod "main") ++ "|" ++ showE (ev c "main")
        , "eval-join:" ++ showE (ev joinMod "jmain") ++ "|" ++ showE (ev (localCse joinMod) "jmain")
        , "malformed:" ++ show (localCse shadowMod == shadowMod) ]
  mapM_ putStrLn (out ++ pipeLines ++ [shadowLine])
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w277-s8a-") as td:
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
        g, o, l = GEN.read_text(), OPT.read_text(), LINT.read_text()
        self.assertTrue(all(x in t for x, t in [("localCse", g), ("countCseSites", g), ("passLocalCse", o), ("joinPointErrors", l)]))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_cse(self):
        self.assertGreaterEqual(int(self.o.get("count", "0")), 2)
        self.assertEqual(self.o.get("calc-b"), "False"); self.assertEqual(self.o.get("calc-d"), "False"); self.assertEqual(self.o.get("calc-a"), "True")
    def test_positive_equivalence(self):
        self.assertEqual(self.o.get("count-after"), "0"); self.assertEqual(self.o.get("idem"), "True"); self.assertEqual(self.o.get("lint-pass"), "True")
        self.assertEqual(self.o.get("pipe-lint"), "True"); self.assertEqual(self.o.get("eval-main"), "VInt:95|VInt:95")
        self.assertEqual(self.o.get("pipe-eval"), "VInt:95"); self.assertEqual(self.o.get("pipe-b"), "False")
        self.assertEqual(self.o.get("eval-join"), "VInt:42|VInt:42"); self.assertEqual(self.o.get("join-intact"), "True")
    def test_negative_barriers(self):
        self.assertEqual(self.o.get("branch-count"), "0"); self.assertEqual(self.o.get("impure-count"), "0"); self.assertEqual(self.o.get("join-count"), "0")
        self.assertEqual(self.o.get("malformed"), "True"); self.assertEqual(self.o.get("pipe-shadow"), "LEFT")
        self.assertIn("escapes as value", self.o.get("bad-escape", "")); self.assertIn("arity", self.o.get("bad-arity", ""))
if __name__ == "__main__": unittest.main()
