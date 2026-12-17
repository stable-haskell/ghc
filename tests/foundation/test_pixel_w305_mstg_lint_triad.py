#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 305 triad: MSTG lint unlifted/merged-lane parity (MstgLint/MstgTotal).

Regression: flattened FieldReps refused merged alt binders, void alt
binders, flattened RubbishLit con args and multi-lane var con args.
Positive (+): flattened singleton shapes still pass, void binder
contributes no lanes. Negative (-): lane drift, empty-spelling
RubbishLit reps, empty/duplicate case heads, join as TMC step refuse.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import Data.List (intercalate)
import MstgAst
import MstgLint (LintError (..), lintModule)
import MstgTotal (hasDuplicate)
gid :: String -> MstgIdent
gid n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
lid :: String -> Integer -> MstgIdent
lid n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
mb :: MstgIdent -> [String] -> MstgBinder
mb i rs = MstgBinder i (map MstgRep rs) Nothing
conC :: MstgDataCon
conC = MstgDataCon (gid "C") (gid "T") 1 2 (FieldReps (map MstgRep ["int", "lifted"]))
conD :: MstgDataCon
conD = MstgDataCon (gid "D") (gid "T") 2 1 (FieldReps (map MstgRep ["int"]))
modWith :: [MstgDataCon] -> MstgExpr -> MstgModule
modWith cs body = MstgModule "test" "Main" (tpName jvm25Profile) "3.0" [] [] cs [] []
  [MBindGroup False [MstgBind (mb (gid "f") []) (MClosure "reentrant" "current" [] [] body Nothing Nothing)]]
caseWith :: [MstgAlt] -> MstgExpr
caseWith alts = MCase (MLit (NumberLit "int" "0")) (mb (lid "s" 90) ["lifted"]) MPolyAlt alts
altMod :: MstgDataCon -> [MstgBinder] -> MstgModule
altMod con (b : bs) = modWith [conC, conD] (caseWith [MstgAlt (MDataAlt (case con of MstgDataCon i _ _ _ _ -> i)) (b : bs) (MVar (binderIdent b))])
altMod _ [] = modWith [] (MLit (NumberLit "int" "0"))
row :: String -> Either [LintError] () -> IO ()
row k r = putStrLn (k ++ "=" ++ case r of Right () -> "Right ok"; Left es -> "Left " ++ take 160 (intercalate "," [lintMessage e | e <- es]))
main :: IO ()
main = do
  row "alt-merged" (lintModule (altMod conC [mb (lid "a" 1) ["int", "lifted"]]))
  row "alt-void" (lintModule (altMod conD [mb (lid "v" 2) [], mb (lid "a" 3) ["int"]]))
  row "alt-flat" (lintModule (altMod conC [mb (lid "a" 4) ["int"], mb (lid "b" 5) ["lifted"]]))
  row "alt-drift" (lintModule (altMod conC [mb (lid "a" 6) ["word"], mb (lid "b" 7) ["lifted"]]))
  row "con-rubbish-flat" (lintModule (modWith [conC] (MCon (gid "C") [MLitArg (RubbishLit (map MstgRep ["int", "lifted"]))])))
  row "con-lane-bad" (lintModule (modWith [conC] (MCon (gid "C") [MLitArg (RubbishLit (map MstgRep ["int"]))])))
  row "rubbish-empty-spelling" (lintModule (modWith [] (MLit (RubbishLit [MstgRep ""]))))
  row "empty-alts" (lintModule (modWith [] (caseWith [])))
  row "dup-lit-alt" (lintModule (modWith [] (caseWith [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "0")), MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "0"))])))
  row "dup-default-alt" (lintModule (modWith [] (caseWith [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0")), MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))])))
  row "tmc-join-escape" (lintModule (modWith [conC] (MLetNoEscape False [MstgBind (mb (lid "j" 8) []) (MClosure "jumped-to" "current" [] [mb (lid "x" 9) ["int"]] (MVar (lid "x" 9)) Nothing Nothing)] (MTmcLoop (mb (lid "h" 10) ["lifted"]) (MLitArg (NumberLit "int" "0")) (MLit (NumberLit "int" "0")) (gid "C") (lid "j" 8) (gid "t")))))
  putStrLn ("hasdup=" ++ show (hasDuplicate [1, 2, 1 :: Int]) ++ "/" ++ show (hasDuplicate [1, 2, 3 :: Int]))
'''
def find_tool(name):
    hits = sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    return hits[-1] if hits else shutil.which(name) or ""
def run(cmd, cwd, timeout=600):
    return subprocess.run(cmd, capture_output=True, cwd=str(cwd), timeout=timeout)
class W305TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w305-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); ghc = os.environ.get("PINNED_GHC") or find_tool("ghc")
        assert ghc and Path(ghc).is_file(), "pinned GHC 9.14 not found"
        src = cls.work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.bin = cls.work / "harness"
        cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-hide-all-packages", "-package", "base",
               "-package", "containers", "-package", "bytestring", f"-i{ROOT / 'native-hs/mstg'}",
               f"-i{ROOT / 'native-hs/jstg'}", "-main-is", "Main", str(src),
               "-outputdir", str(cls.work / "obj"), "-o", str(cls.bin)]
        proc = run(cmd, ROOT, timeout=900)
        assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]
        out = run([str(cls.bin)], cls.work, timeout=120)
        assert out.returncode == 0, (out.stdout + proc.stderr).decode(errors="replace")
        cls.out = dict(line.split("=", 1) for line in out.stdout.decode().splitlines() if "=" in line)
        probe = cls.work / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"JAVAC-OK\"); } }\n", encoding="utf-8")
        cls.jdir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe],
                                extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")),
                                javac_bin=find_tool("javac") or None)
    def ok(self, k): self.assertEqual(self.out.get(k), "Right ok", self.out)
    def left(self, k, frag): self.assertIn(frag, self.out.get(k, ""), self.out)
    def test_1_regression_merged_and_void_alt_binders(self):
        self.ok("alt-merged"); self.ok("alt-void"); self.ok("con-rubbish-flat")
    def test_2_positive_flat_and_hasduplicate(self):
        self.ok("alt-flat"); self.assertEqual(self.out.get("hasdup"), "True/False", self.out)
    def test_3_negative_drift_rubbish_and_case_heads(self):
        self.left("alt-drift", "alt binder reps disagree")
        self.left("con-lane-bad", "constructor argument count disagrees")
        self.left("rubbish-empty-spelling", "needs a spelling")
        self.left("empty-alts", "case with no alternatives")
        self.left("dup-lit-alt", "duplicate case alternative head")
        self.left("dup-default-alt", "duplicate case alternative head")
        self.left("tmc-join-escape", "join point escapes as TMC step function")
    def test_4_javac_probe(self): self.assertTrue((Path(self.jdir) / "Probe.class").is_file())
if __name__ == "__main__": unittest.main()
