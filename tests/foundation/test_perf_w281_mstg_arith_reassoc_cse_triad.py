#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w281-s6b: MstgOpt integer identities, reassociation, duplicate-primop CSE.

Regression: ``x + 0``, ``x * 1`` and let-chained ``(x + c1) + c2`` survived
the optimizer (peephole folds literal pairs only), and duplicate sized
primop thunks (``plusWord#``) were outside the CSE whitelist.
Positive (+): identities drop, the chain collapses to ``x + 7``, duplicate
word-primop bindings merge, lint stays clean and Eval -O0 == -O2.
Negative (-): ``x * 0`` / ``0 - x`` / subtrahend reassociation and
cross-alternative reassociation refuse; shadowed modules pass through
unchanged and are refused (Left) by the linted pipeline.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"
OPT = ROOT / "native-hs/mstg/MstgOpt.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import MstgAst
import MstgEval
import MstgLint (lintErrors)
import MstgOpt
import MstgOptGeneral
gI :: String -> MstgIdent
gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent
lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> MstgBinder
gB n = MstgBinder (gI n) [] Nothing
lB :: String -> Integer -> MstgBinder
lB n o = MstgBinder (lI n o) [] Nothing
mkMod :: [MstgItem] -> MstgModule
mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] [] items
top :: String -> MstgRhs -> MstgItem
top n rhs = MBindGroup False [MstgBind (gB n) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs
clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
litI :: String -> MstgArg
litI n = MLitArg (NumberLit "int" n)
opE :: String -> MstgArg -> MstgArg -> MstgExpr
opE op a b = MOp (MPrimOp op) [a, b] [MstgRep "int"] Nothing
opW :: MstgArg -> MstgArg -> MstgExpr
opW a b = MOp (MPrimOp "plusWord#") [a, b] [MstgRep "word"] Nothing
xA :: MstgArg
xA = MVarArg (lI "x" 0)
-- f x = let t = x+3 in let u = t+4 in let v = u*1 in v+0  (expect 17 at x=10)
fBody :: MstgExpr
fBody = MLet False [MstgBind (lB "t" 1) (MThunk (opE "+#" xA (litI "3")))]
  (MLet False [MstgBind (lB "u" 2) (MThunk (opE "+#" (MVarArg (lI "t" 1)) (litI "4")))]
  (MLet False [MstgBind (lB "v" 3) (MThunk (opE "*#" (MVarArg (lI "u" 2)) (litI "1")))]
  (opE "+#" (MVarArg (lI "v" 3)) (litI "0"))))
arithMod :: MstgModule
arithMod = mkMod [top "f" (clos [lB "x" 0] fBody)
  , top "g" (clos [lB "x" 0] (opE "*#" xA (litI "0")))
  , top "h" (clos [lB "x" 0] (opE "-#" (litI "0") xA))
  , top "s" (clos [lB "x" 0] (MLet False [MstgBind (lB "t" 1) (MThunk (opE "+#" xA (litI "3")))]
      (opE "-#" (litI "10") (MVarArg (lI "t" 1)))))]
-- duplicate plusWord# thunks (outside old CSE whitelist)
dupBody :: MstgExpr
dupBody = MLet False [MstgBind (lB "a" 1) (MThunk (opW xA (MLitArg (NumberLit "word" "2"))))]
  (MLet False [MstgBind (lB "b" 2) (MThunk (opW xA (MLitArg (NumberLit "word" "2"))))]
  (opW (MVarArg (lI "a" 1)) (MVarArg (lI "b" 2))))
dupMod :: MstgModule
dupMod = mkMod [top "w" (clos [lB "x" 0] dupBody)]
shadowMod :: MstgModule
shadowMod = mkMod [top "f" (MThunk (MLet False [MstgBind (lB "x" 0) (MThunk (MLit (NumberLit "int" "1")))]
  (MLet False [MstgBind (lB "x" 0) (MThunk (MLit (NumberLit "int" "2")))] (MVar (lI "x" 0)))))]
bodyOf :: MstgModule -> String -> String
bodyOf mm n = case [r | MBindGroup _ bs <- mstgItems mm, MstgBind b r <- bs, miName (binderIdent b) == n] of
  (MClosure _ _ _ _ bd _ _ : _) -> show bd; _ -> "NONE"
optMod :: MstgModule
optMod = arithReassoc arithMod
cseMod :: MstgModule
cseMod = localCse dupMod
main :: IO ()
main = do
  let raw = evalModule arithMod (gI "f") [VInt 10]
      o2 = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline arithMod
  putStrLn ("sites:" ++ show (countArithSites arithMod))
  putStrLn ("reassoc7:" ++ show ("NumberLit \"int\" \"7\"" `isInfixOf` bodyOf optMod "f"))
  putStrLn ("ident-gone:" ++ show (not ("\"*#\"" `isInfixOf` bodyOf optMod "f") && not ("NumberLit \"int\" \"0\"" `isInfixOf` bodyOf optMod "f")))
  putStrLn ("mul0-kept:" ++ show (bodyOf optMod "g" == bodyOf arithMod "g"))
  putStrLn ("sub0-kept:" ++ show (bodyOf optMod "h" == bodyOf arithMod "h"))
  putStrLn ("subtrahend-kept:" ++ show (bodyOf optMod "s" == bodyOf arithMod "s"))
  putStrLn ("cse-sites:" ++ show (countCseSites dupMod))
  putStrLn ("cse-merged:" ++ show (not ("\"b\"" `isInfixOf` bodyOf cseMod "w")))
  putStrLn ("lint:" ++ show (null (lintErrors optMod) && null (lintErrors cseMod)))
  putStrLn ("shadow-id:" ++ show (arithReassoc shadowMod == shadowMod))
  putStrLn ("eval-raw:" ++ show raw)
  case o2 of
    Right mm2 -> putStrLn ("eval-o2:" ++ show (evalModule mm2 (gI "f") [VInt 10]) ++ "|idem:" ++ show (arithReassoc mm2 == mm2))
    Left e -> putStrLn ("eval-o2:LEFT:" ++ show (length e))
  case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline shadowMod of
    Left _ -> putStrLn "pipe-shadow:LEFT"
    Right _ -> putStrLn "pipe-shadow:RIGHT"
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w281-s6b-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}", f"-i{w/'native-hs/jstg'}"]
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
        self.assertIn("arithReassoc", GEN.read_text()); self.assertIn("passArithReassoc", OPT.read_text())
        self.assertIn("passArithReassoc", OPT.read_text().split("defaultPipeline ::")[1])
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive(self):
        self.assertGreater(int(self.o["sites"]), 0)
        self.assertEqual(self.o["reassoc7"], "True"); self.assertEqual(self.o["ident-gone"], "True")
        self.assertEqual(self.o["lint"], "True"); self.assertEqual(self.o["eval-raw"], "Right (VInt 17)")
        self.assertEqual(self.o["eval-o2"], "Right (VInt 17)|idem:True")
    def test_positive_cse(self):
        self.assertGreater(int(self.o["cse-sites"]), 0); self.assertEqual(self.o["cse-merged"], "True")
    def test_negative(self):
        for k in ("mul0-kept", "sub0-kept", "subtrahend-kept", "shadow-id"):
            self.assertEqual(self.o[k], "True", k)
        self.assertEqual(self.o["pipe-shadow"], "LEFT")
if __name__ == "__main__": unittest.main()
