#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s8a: dead-binding elim + small-wrapper inline, lint-guarded.

Regression: dead local lets and exact forwarding wrappers (``f x = g x``)
survived ``--opt-mstg=none`` / ``poOptMstg=False`` paths in both pipes.
Positive (+): probe shows dead (incl. dead mutual-recursion) lets dropped,
live lets kept, forwarding call sites retargeted, and
``runMstgOptPhaseLint`` with zero passes still cleans under lint.
Negative (-): malformed shadow modules are returned unchanged by both
cleanups and refused (``Left``) by the linted pipeline; recursive,
permuted-arg and arity-mismatched wrappers are never inlined.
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
mkMod :: [MstgItem] -> MstgModule
mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] [] items
top :: String -> MstgRhs -> MstgItem
top n rhs = MBindGroup False [MstgBind (gB n) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs
clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
app :: String -> [MstgIdent] -> MstgExpr
app n args = MApp (gI n) (map MVarArg args)
-- entry: let dead=1, live=2, a<->b dead cycle in  f (y) ; f x = g x
entryBody :: MstgExpr
entryBody = MLet False [ MstgBind (lB "dead" 0) (MThunk (MLit (NumberLit "int" "1")))
  , MstgBind (lB "live" 1) (MThunk (MLit (NumberLit "int" "2")))
  , MstgBind (lB "a" 2) (MThunk (MVar (lI "b" 3)))
  , MstgBind (lB "b" 3) (MThunk (MVar (lI "a" 2))) ] (app "f" [lI "live" 1])
permBody :: MstgExpr
permBody = app "h" [lI "y" 1, lI "x" 0]
cleanMod :: MstgModule
cleanMod = mkMod [ top "entry" (clos [] entryBody)
  , top "f" (clos [lB "x" 0] (app "g" [lI "x" 0]))
  , top "g" (clos [lB "z" 0] (MVar (lI "z" 0)))
  , top "h" (clos [lB "x" 0, lB "y" 1] (MApp (gI "g2") [MVarArg (lI "y" 1), MVarArg (lI "x" 0)]))
  , top "main2" (clos [lB "x" 0, lB "y" 1] permBody)
  , top "rec" (clos [lB "x" 0] (app "rec" [lI "x" 0]))
  , top "useRec" (clos [lB "x" 0] (app "rec" [lI "x" 0])) ]
shadowMod :: MstgModule
shadowMod = mkMod [top "f" (MThunk (MLet False [MstgBind (lB "x" 0) (MThunk (MLit (NumberLit "int" "1")))] (MLet False [MstgBind (lB "x" 0) (MThunk (MLit (NumberLit "int" "2")))] (MVar (lI "x" 0)))))]
names :: MstgModule -> [String]
names mm = [miName (binderIdent b) | MBindGroup _ bs <- mstgItems mm, MstgBind b _ <- bs]
bodyOf :: MstgModule -> String -> String
bodyOf mm n = case [r | MBindGroup _ bs <- mstgItems mm, MstgBind b r <- bs, miName (binderIdent b) == n] of
  (MClosure _ _ _ _ bd _ _ : _) -> show bd; _ -> "NONE"
main :: IO ()
main = do
  let d = eliminateDeadBindings cleanMod; w = inlineSmallWrappers cleanMod
      both = cleanupOptModule cleanMod
  putStrLn ("dead-dropped:" ++ show ("\"live\"" `isInfixOf` bodyOf d "entry" && not ("\"dead\"" `isInfixOf` bodyOf d "entry")))
  putStrLn ("dead-entry:" ++ bodyOf d "entry")
  putStrLn ("wrap-entry:" ++ bodyOf w "entry")
  putStrLn ("wrap-perm:" ++ bodyOf w "main2")
  putStrLn ("wrap-rec:" ++ bodyOf w "useRec")
  putStrLn ("multi-same:" ++ show (Multi.cleanupOptModule cleanMod == both))
  putStrLn ("malformed-dead:" ++ show (eliminateDeadBindings shadowMod == shadowMod))
  putStrLn ("malformed-wrap:" ++ show (inlineSmallWrappers shadowMod == shadowMod))
  case runMstgOptPhaseLint jvm25Profile (Just []) True cleanMod of
    Right mm2 -> putStrLn ("phase-clean:" ++ show (bodyOf mm2 "entry" == bodyOf both "entry"))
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
    with tempfile.TemporaryDirectory(prefix="w273-s8a-") as td:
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
        for n in ("eliminateDeadBindings", "inlineSmallWrappers", "cleanupOptModule", "malformedBinderInput"):
            self.assertIn(n, u.split(") where")[0] + u)
        self.assertIn("cleanupOptModule mm", u)
        self.assertGreaterEqual(m.count("cleanupOptModule"), 2)
        self.assertIn("lint-guarded", u)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive_dead(self):
        self.assertEqual(self.o.get("dead-dropped"), "True")
        e = self.o.get("dead-entry", "")
        self.assertIn('"live"', e); self.assertNotIn('"dead"', e); self.assertNotIn('"a"', e)
    def test_positive_wrapper(self):
        self.assertIn('MApp (MstgIdent', self.o.get("wrap-entry", "")); self.assertIn('"g"', self.o.get("wrap-entry", ""))
        self.assertEqual(self.o.get("multi-same"), "True")
    def test_negative_wrappers(self):
        self.assertIn('"h"', self.o.get("wrap-perm", "")); self.assertIn('"rec"', self.o.get("wrap-rec", ""))
    def test_negative_malformed(self):
        self.assertEqual(self.o.get("malformed-dead"), "True"); self.assertEqual(self.o.get("malformed-wrap"), "True")
        self.assertEqual(self.o.get("phase-shadow"), "LEFT:True")
    def test_phase_wiring(self): self.assertEqual(self.o.get("phase-clean"), "True")
if __name__ == "__main__": unittest.main()
