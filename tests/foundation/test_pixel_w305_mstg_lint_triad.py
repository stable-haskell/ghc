#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 305 triad: MSTG lint unlifted/merged-lane parity (MstgLint/MstgTotal).

Regression: flattened FieldReps refused merged alt binders, void alt
binders, flattened RubbishLit con args and multi-lane var con args.
Positive (+): flattened singleton shapes still pass, void binder
contributes no lanes. Negative (-): lane drift, empty-spelling
RubbishLit reps, empty/duplicate case heads, join as TMC step refuse.

Wave395 correction: the empty-alternative refusal also fired on the
canonical SHOW-A1 reconstructed marker (StgToMstg 'emitEmptyCase'):
a '$jvm_empty_case' binder carrying the dead-end callee's concrete
result reps over a saturated 'MApp' to a proven dead-ending callee
(intra top-level reentrant closure or import external stamped
'dead_end'). That shape alone is admitted; returning/no-evidence
callees, malformed markers and drifted reps still refuse.

Wave403 tightening: an identity present in both the top-level and
external tables refuses (producer emits exactly one table per identity;
lint never picks whichever stamp accepts), a 'Just False'/missing
'dead_end' stamp refuses, and the marker ordinal must be a producer
ordinal ('emptyCaseBinderId' allocates 0, 1, ...; zero stays admitted,
negative refuses). Zero-argument scrutinees refuse: both producer
triggers require saturated arity >= 1.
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
-- SHOW-A1 reconstructed empty-case marker (StgToMstg 'emitEmptyCase').
ecBinder :: [String] -> MstgBinder
ecBinder rs = MstgBinder (localIdent "$jvm_empty_case" 0) (map MstgRep rs) Nothing
ecMod :: [MstgExternal] -> [MstgBind] -> MstgModule
ecMod exts binds = MstgModule "test" "Main" (tpName jvm25Profile) "3.0" [] [] [] [] exts [MBindGroup True binds]
gBind :: String -> [MstgBinder] -> Maybe [MstgRep] -> Maybe Bool -> MstgBind
gBind upd formals treps dead = MstgBind (mb (gid "g") []) (MClosure upd "current" [] formals (MLit (NumberLit "int" "0")) treps dead)
fBind :: MstgExpr -> MstgBind
fBind body = MstgBind (mb (gid "f") []) (MClosure "reentrant" "current" [] [] body Nothing Nothing)
lit0 :: MstgArg
lit0 = MLitArg (NumberLit "int" "0")
appG :: Int -> MstgExpr
appG n = MApp (gid "g") (replicate n lit0)
appE :: Int -> MstgExpr
appE n = MApp (gid "err") (replicate n lit0)
justReps :: [String] -> Maybe [MstgRep]
justReps rs = Just (map MstgRep rs)
extErr :: Integer -> String -> Maybe [MstgRep] -> Maybe Bool -> MstgExternal
extErr arity lf reps dead = MstgExternal (gid "err") arity lf "other" reps dead
extG :: Integer -> Maybe Bool -> MstgExternal
extG arity dead = MstgExternal (gid "g") arity "function" "other" Nothing dead
x1 :: [MstgBinder]
x1 = [mb (lid "x" 1) ["int"]]
x2 :: [MstgBinder]
x2 = [mb (lid "x" 1) ["int"], mb (lid "y" 2) ["lifted"]]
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
  row "ec-intra-prim" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-intra-poly" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["lifted"]) (Just True), fBind (MCase (appG 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-intra-multi" (lintModule (ecMod [] [gBind "reentrant" x2 (justReps ["int", "lifted"]) (Just True), fBind (MCase (appG 2) (ecBinder ["int", "lifted"]) (MMultiAlt 2) [])]))
  -- NoFib real/ben-raytrace Image.hs, $wgenerateImageM at -O1. The
  -- external describes the lifted function, the binder its Int# result.
  let imported = MstgIdent (Just "array-0.5.8.0") (Just "Data.Array.Base") "v" "dOUBLE_SCALE1" Nothing Nothing
      extCase ident arity details dead rs alt =
        lintModule (ecMod [MstgExternal ident arity "function" details (justReps ["lifted"]) dead]
          [fBind (MCase (MApp ident [lit0]) (mb (lid "$jvm_empty_case" 3) rs) alt [])])
      image = extCase imported 1 "other" (Just True)
      intAlt = MPrimAlt (MstgRep "int")
  row "ec-import-image" (image ["int"] intAlt)
  row "ec-import-multi" (extCase (gid "err") 1 "other" (Just True) ["word","int"] (MMultiAlt 2))
  row "ec-import-return" (extCase imported 1 "other" Nothing ["int"] intAlt)
  row "ec-import-pap" (extCase imported 2 "other" (Just True) ["int"] intAlt)
  row "ec-import-con" (extCase imported 1 "con-worker" (Just True) ["int"] intAlt)
  row "ec-import-alt-drift" (image ["word"] intAlt)
  row "ec-import-noreps" (lintModule (ecMod [extErr 1 "function" Nothing (Just True)] [fBind (MCase (appE 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-import-justreps" (lintModule (ecMod [extErr 2 "function" (justReps ["int"]) (Just True)] [fBind (MCase (appE 2) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-returning" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) Nothing, fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-updatable" (lintModule (ecMod [] [gBind "updatable" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-arity" (lintModule (ecMod [] [gBind "reentrant" x2 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-reps-drift" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["word"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-import-noevidence" (lintModule (ecMod [extErr 1 "function" Nothing Nothing] [fBind (MCase (appE 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-import-thunk" (lintModule (ecMod [extErr 1 "thunk" Nothing (Just True)] [fBind (MCase (appE 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-import-arity" (lintModule (ecMod [extErr 2 "function" Nothing (Just True)] [fBind (MCase (appE 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-import-reps-drift" (lintModule (ecMod [extErr 1 "function" (justReps ["word"]) (Just True)] [fBind (MCase (appE 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-import-dupe" (lintModule (ecMod [extErr 1 "function" Nothing (Just True), extErr 1 "function" Nothing (Just True)] [fBind (MCase (appE 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-ordinary-binder" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (mb (lid "s" 90) ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-global-binder" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (mb (gid "$jvm_empty_case") ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-empty-reps" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder []) (MMultiAlt 0) [])]))
  row "ec-boxed-rep" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["boxed"]) (Just True), fBind (MCase (appG 1) (ecBinder ["boxed"]) (MPrimAlt (MstgRep "boxed")) [])]))
  row "ec-alttype-lifted" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) MPolyAlt [])]))
  row "ec-multi-arity" (lintModule (ecMod [] [gBind "reentrant" x2 (justReps ["int", "lifted"]) (Just True), fBind (MCase (appG 2) (ecBinder ["int", "lifted"]) (MMultiAlt 1) [])]))
  row "ec-exported" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (MstgBinder (localIdent "$jvm_empty_case" 0) [MstgRep "int"] (Just True)) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-scrut-lit" (lintModule (ecMod [] [fBind (MCase (MLit (NumberLit "int" "0")) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-scrut-var" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (MVar (gid "g")) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-intra-falsedead" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just False), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-import-falsedead" (lintModule (ecMod [extErr 1 "function" Nothing (Just False)] [fBind (MCase (appE 1) (ecBinder ["lifted"]) MPolyAlt [])]))
  row "ec-conflict-intra-ok-ext-missing" (lintModule (ecMod [extG 1 Nothing] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-conflict-ext-ok-intra-missing" (lintModule (ecMod [extG 1 (Just True)] [gBind "reentrant" x1 (justReps ["int"]) Nothing, fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-conflict-both-ok" (lintModule (ecMod [extG 1 (Just True)] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-negative-ordinal" (lintModule (ecMod [] [gBind "reentrant" x1 (justReps ["int"]) (Just True), fBind (MCase (appG 1) (MstgBinder (localIdent "$jvm_empty_case" (-1)) [MstgRep "int"] Nothing) (MPrimAlt (MstgRep "int")) [])]))
  row "ec-zero-arg" (lintModule (ecMod [] [gBind "reentrant" [] (justReps ["int"]) (Just True), fBind (MCase (appG 0) (ecBinder ["int"]) (MPrimAlt (MstgRep "int")) [])]))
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
    def test_5_regression_show_a1_empty_case(self):
        self.ok("ec-intra-prim"); self.ok("ec-intra-poly"); self.ok("ec-intra-multi")
        self.ok("ec-import-noreps"); self.ok("ec-import-justreps")
    def test_imported_function_and_result_reps(self):
        self.ok("ec-import-image")
        self.ok("ec-import-multi")

    def test_imported_function_requires_dead_end_and_valid_marker(self):
        for name in ("ec-import-return", "ec-import-pap", "ec-import-con", "ec-import-alt-drift"):
            self.left(name, "case with no alternatives")

    def test_6_negative_empty_case_evidence(self):
        for k in ("ec-returning", "ec-updatable", "ec-arity", "ec-reps-drift",
                  "ec-import-noevidence", "ec-import-thunk", "ec-import-arity",
                  "ec-import-reps-drift", "ec-import-dupe"):
            self.left(k, "case with no alternatives")
    def test_7_negative_malformed_marker(self):
        for k in ("ec-ordinary-binder", "ec-global-binder", "ec-empty-reps",
                  "ec-boxed-rep", "ec-alttype-lifted", "ec-multi-arity",
                  "ec-exported", "ec-scrut-lit", "ec-scrut-var"):
            self.left(k, "case with no alternatives")
    def test_8_negative_conflicting_evidence(self):
        # Regression: wave395 picked whichever stamp accepted (||).
        for k in ("ec-conflict-intra-ok-ext-missing", "ec-conflict-ext-ok-intra-missing",
                  "ec-conflict-both-ok"):
            self.left(k, "case with no alternatives")
    def test_9_negative_false_deadend_ordinal_zeroarg(self):
        for k in ("ec-intra-falsedead", "ec-import-falsedead",
                  "ec-negative-ordinal", "ec-zero-arg"):
            self.left(k, "case with no alternatives")
if __name__ == "__main__": unittest.main()
