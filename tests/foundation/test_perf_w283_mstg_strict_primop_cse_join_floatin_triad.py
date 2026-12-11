#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Perf w283-s6a: strict primop CSE + join-point float-in (MstgOptGeneral).
Regression: duplicate strict scalar primops inside case branches / join
bodies were recomputed (localCse resets availability at barriers), and a
scalar binding used only inside a jumped-to join was built outside it.
Positive (+): branch/join duplicates merge to the pre-barrier keeper, the
single-use keeper floats into the join body, lint-pre == lint-post == [],
idempotent, MstgEval and the linted default pipeline agree.
Negative (-): foreign (impure), trapping quot, and lifted-rep duplicates
never merge; shadowing-malformed input passes through and the pipeline
refuses it (Left) before pass 0.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"; OPT = ROOT / "native-hs/mstg/MstgOpt.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (findIndex, isInfixOf, isPrefixOf, tails)
import MstgAst
import MstgEval (EvalValue (..), evalModule)
import MstgLint (lintErrors)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgOptGeneral (countStrictPrimopCseJoinSites, strictPrimopCseJoinFloatIn)
gI :: String -> MstgIdent; gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent; lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> [String] -> MstgBinder; gB n rs = MstgBinder (gI n) (map MstgRep rs) Nothing
lB :: String -> Integer -> [String] -> MstgBinder; lB n o rs = MstgBinder (lI n o) (map MstgRep rs) Nothing
mkMod :: [MstgItem] -> MstgModule; mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] [] items
top :: String -> [String] -> MstgRhs -> MstgItem; top n rs rhs = MBindGroup False [MstgBind (gB n rs) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs; clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> MstgArg; lit t = MLitArg (NumberLit "int" t)
prim :: String -> MstgIdent -> MstgIdent -> MstgExpr; prim op a b = MOp (MPrimOp op) [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
let1 :: String -> Integer -> MstgExpr -> MstgExpr -> MstgExpr; let1 n o e body = MLet False [MstgBind (lB n o ["int"]) (MThunk e)] body
xI :: MstgIdent; xI = lI "x" 0; yI :: MstgIdent; yI = lI "y" 1
calcBody :: MstgExpr; calcBody = let1 "a" 10 (prim "+#" xI yI) (MCase (MVar (lI "a" 10)) (lB "s" 14 ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "15")) [] (let1 "b" 11 (prim "+#" xI yI) (prim "+#" (lI "b" 11) (lI "a" 10)))
  , MstgAlt MDefaultAlt [] (MVar (lI "a" 10)) ])
joinBody :: MstgExpr; joinBody = let1 "p" 10 (prim "*#" xI yI)
  (MLetNoEscape False [MstgBind (lB "j" 20 ["int"]) (MClosure "jumped-to" "current" [] [lB "q" 21 ["int"]]
    (let1 "r" 11 (prim "*#" xI yI) (prim "+#" (lI "r" 11) (lI "q" 21))) Nothing Nothing)] (MApp (lI "j" 20) [lit "2"]))
posMod :: MstgModule; posMod = mkMod [ top "calc" ["int"] (clos [lB "x" 0 ["int"], lB "y" 1 ["int"]] calcBody)
  , top "jcalc" ["int"] (clos [lB "x" 0 ["int"], lB "y" 1 ["int"]] joinBody)
  , top "main" [] (clos [] (MApp (gI "calc") [lit "10", lit "5"]))
  , top "jmain" [] (clos [] (MApp (gI "jcalc") [lit "10", lit "5"])) ]
dupMod :: String -> MstgModule; dupMod op = mkMod [top "f" ["int"] (clos [lB "x" 0 ["int"]] (let1 "a" 10 (prim op xI xI) (let1 "b" 11 (prim op xI xI) (prim "+#" (lI "a" 10) (lI "b" 11)))))]
fgnMod :: MstgModule; fgnMod = mkMod [top "f" ["int"] (clos [lB "x" 0 ["int"]]
  (let1 "a" 10 (MOp (MForeignStatic "c" "P" "lab" False) [MVarArg xI] [MstgRep "int"] Nothing)
    (let1 "b" 11 (MOp (MForeignStatic "c" "P" "lab" False) [MVarArg xI] [MstgRep "int"] Nothing) (prim "+#" (lI "a" 10) (lI "b" 11)))))]
liftMod :: MstgModule; liftMod = mkMod [top "f" ["int"] (clos [lB "x" 0 ["int"]]
  (MLet False [MstgBind (lB "a" 10 ["lifted"]) (MThunk (prim "+#" xI xI))]
    (MLet False [MstgBind (lB "b" 11 ["lifted"]) (MThunk (prim "+#" xI xI))] (MVar (lI "a" 10)))))]
shadowMod :: MstgModule; shadowMod = mkMod [top "f" ["int"] (MThunk (MLet False [MstgBind (lB "x" 0 ["int"]) (MThunk (MLit (NumberLit "int" "1")))] (MLet False [MstgBind (lB "x" 0 ["int"]) (MThunk (MLit (NumberLit "int" "2")))] (MVar (lI "x" 0)))))]
bodyOf :: MstgModule -> String -> String; bodyOf mm n = case [r | MBindGroup _ bs <- mstgItems mm, MstgBind b r <- bs, miName (binderIdent b) == n] of
  (MClosure _ _ _ _ bd _ _ : _) -> show bd; _ -> "NONE"
posOf :: String -> String -> Maybe Int; posOf needle hay = findIndex (needle `isPrefixOf`) (tails hay)
ev :: MstgModule -> String -> Either String EvalValue; ev mm n = case evalModule mm (gI n) [] of { Right v -> Right v; Left e -> Left (show e) }
showE :: Either String EvalValue -> String; showE (Right (VInt i)) = "VInt:" ++ show i; showE other = "OTHER:" ++ show other
pipeLine :: String; pipeLine = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline posMod of
  Right pm -> "pipe:" ++ show (lintErrors pm == []) ++ "|" ++ showE (ev pm "main") ++ "|" ++ showE (ev pm "jmain")
  Left es -> "pipe:LEFT:" ++ show (length es)
shadowLine :: String; shadowLine = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline shadowMod of
  Right _ -> "pipe-shadow:RIGHT"; Left _ -> "pipe-shadow:LEFT"
main :: IO (); main = do
  let c = strictPrimopCseJoinFloatIn posMod
      jb = bodyOf c "jcalc"; oj = bodyOf posMod "jcalc"
      pAt s = posOf "miName = \"p\"" s; jAt s = posOf "\"jumped-to\"" s
      out = [ "count:" ++ show (countStrictPrimopCseJoinSites posMod)
        , "count-after:" ++ show (countStrictPrimopCseJoinSites c)
        , "idem:" ++ show (strictPrimopCseJoinFloatIn c == c)
        , "lint-pre:" ++ show (lintErrors posMod == []), "lint-post:" ++ show (lintErrors c == [])
        , "branch-b:" ++ show ("miName = \"b\"" `isInfixOf` bodyOf c "calc")
        , "join-r:" ++ show ("miName = \"r\"" `isInfixOf` jb)
        , "float-before:" ++ show (pAt oj < jAt oj), "float-after:" ++ show (jAt jb < pAt jb)
        , "eval:" ++ showE (ev posMod "main") ++ "|" ++ showE (ev c "main") ++ "|" ++ showE (ev posMod "jmain") ++ "|" ++ showE (ev c "jmain")
        , "quot-count:" ++ show (countStrictPrimopCseJoinSites (dupMod "quotInt64#"))
        , "fgn-count:" ++ show (countStrictPrimopCseJoinSites fgnMod)
        , "lift-count:" ++ show (countStrictPrimopCseJoinSites liftMod)
        , "malformed:" ++ show (strictPrimopCseJoinFloatIn shadowMod == shadowMod) ]
  mapM_ putStrLn (out ++ [pipeLine, shadowLine])
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w283-s6a-") as td:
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
        self.assertTrue(all(x in t for x, t in [("strictPrimopCseJoinFloatIn", GEN.read_text()),
            ("countStrictPrimopCseJoinSites", GEN.read_text()), ("passStrictPrimopCseJoinFloatIn", OPT.read_text()),
            ("malformedBinderInput", GEN.read_text())]))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive(self):
        self.assertGreaterEqual(int(self.o.get("count", "0")), 3)
        self.assertEqual(self.o.get("count-after"), "0"); self.assertEqual(self.o.get("idem"), "True")
        self.assertEqual(self.o.get("lint-pre"), "True"); self.assertEqual(self.o.get("lint-post"), "True")
        self.assertEqual(self.o.get("branch-b"), "False"); self.assertEqual(self.o.get("join-r"), "False")
        self.assertEqual(self.o.get("float-before"), "True"); self.assertEqual(self.o.get("float-after"), "True")
        self.assertEqual(self.o.get("eval"), "VInt:30|VInt:30|VInt:52|VInt:52")
        self.assertEqual(self.o.get("pipe"), "True|VInt:30|VInt:52")
    def test_negative(self):
        self.assertEqual(self.o.get("quot-count"), "0"); self.assertEqual(self.o.get("fgn-count"), "0")
        self.assertEqual(self.o.get("lift-count"), "0"); self.assertEqual(self.o.get("malformed"), "True")
        self.assertEqual(self.o.get("pipe-shadow"), "LEFT")
if __name__ == "__main__": unittest.main()
