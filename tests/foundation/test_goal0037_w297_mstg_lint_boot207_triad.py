#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w297-g01 triad: boot-207 lint blockers in the MSTG bridge.

Regression: .jstg.json docs reuse local identities (v:ds:0) at
different reps across scopes, so fromJstgDoc modules died with
"binder rep drift"; zero-width-field constructors (HRefl arity=2,
field_reps=[]) died on arity agreement; mixed-lane primops
(writeWordArray# int+word) died on literal-type agreement.
Positive (+): bridge-renamed doc lints clean with fresh ordinal,
short/empty field reps pass, mixed-lane primops pass, uniform
same-lane primop passes, cached_javac Loader probe runs.
Negative (-): direct (unbridged) drift still refused, reps>arity
and negative arity refused, uniform primop on mixed lanes refused.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "w297-g01"
HARNESS = r'''
module Main (main) where
import Data.List (intercalate)
import Jstg.Ast hiding (FieldReps, UnboxedLayout, DoubleBits, FloatBits, ForeignDynamic, ForeignStatic)
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgLint (LintError (..), lintModule)
gid :: String -> MstgIdent
gid n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
lid :: String -> Integer -> MstgIdent
lid n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
mb :: MstgIdent -> [String] -> MstgBinder
mb i rs = MstgBinder i (map MstgRep rs) Nothing
modWith :: [MstgDataCon] -> [MstgItem] -> MstgModule
modWith cs items = MstgModule "test" "Main" (tpName jvm25Profile) "3.0" [] [] cs [] [] items
topM :: String -> MstgRhs -> MstgItem
topM n rhs = MBindGroup False [MstgBind (mb (gid n) []) rhs]
closureM :: String -> [MstgBinder] -> MstgExpr -> MstgItem
closureM n args body = topM n (MClosure "reentrant" "current" [] args body Nothing Nothing)
primMod :: String -> String -> String -> String -> MstgModule
primMod _name op t1 t2 = modWith [] [topM "x" (MThunk (MOp (MPrimOp op)
  [MLitArg (NumberLit t1 "0"), MLitArg (NumberLit t2 "1")] [] Nothing))]
conMod :: Integer -> [String] -> MstgModule
conMod arity reps = modWith [MstgDataCon (gid "HRefl") (gid "HEq") 1 arity (FieldReps (map MstgRep reps))]
  [topM "x" (MThunk (MLit (NumberLit "int" "1")))]
driftDirect :: MstgModule
driftDirect = modWith [] [ closureM "f1" [mb (lid "ds" 0) ["lifted"]] (MVar (lid "ds" 0))
                         , closureM "f2" [mb (lid "ds" 0) ["int"]] (MVar (lid "ds" 0)) ]
astLid :: String -> AstIdent
astLid n = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just 0)
astTop :: String -> String -> AstBind
astTop n rep = AstBind (AstBinder (AstIdent BindingEntity (Just "test") (Just "Main") "v" n Nothing Nothing) [] Nothing)
  (AstClosure "reentrant" "current" [] [AstBinder (astLid "ds") [AstRep rep] Nothing] (AstApp (astLid "ds") []) Nothing Nothing)
driftDoc :: AstDoc
driftDoc = AstDoc "2.2" "test" "Main" [] [AstBindGroup True [astTop "f1" "lifted", astTop "f2" "int"]] [] [] []
dsOrds :: MstgModule -> String
dsOrds mm = intercalate "," (concatMap itemOrds (mstgItems mm))
  where
    itemOrds (MBindGroup _ binds) = concatMap bindOrds binds
    itemOrds (MStringItem _ _) = []
    bindOrds (MstgBind _ (MClosure _ _ _ args _ _ _)) = [show o | binder <- args, MstgBinder i _ _ <- [binder], miName i == "ds", Just o <- [miOrdinal i]]
    bindOrds (MstgBind _ _) = []
flat :: String -> String
flat = take 200 . filter (/= '\n')
row :: String -> Either [LintError] () -> IO ()
row k (Right _) = putStrLn (k ++ "=Right ok")
row k (Left errs) = putStrLn (k ++ "=Left " ++ flat (unwords [lintMessage e | e <- errs]))
main :: IO ()
main = do
  row "datacon-short" (lintModule (conMod 2 []))
  row "datacon-exact" (lintModule (conMod 1 ["lifted"]))
  row "drift-direct" (lintModule driftDirect)
  row "prim-uniform-bad" (lintModule (primMod "x" "plusInt#" "int" "word"))
  row "prim-uniform-good" (lintModule (primMod "x" "plusInt#" "int" "int"))
  row "prim-mixed-write" (lintModule (primMod "x" "writeWordArray#" "int" "word"))
  row "prim-mixed-shift" (lintModule (primMod "x" "uncheckedShiftL#" "word" "int"))
  putStrLn ("datacon-long=Left " ++ flat (case lintModule (conMod 1 ["lifted", "lifted"]) of Left errs -> unwords [lintMessage e | e <- errs]; Right () -> "no-error"))
  putStrLn ("datacon-neg=Left " ++ flat (case lintModule (conMod (-1) []) of Left errs -> unwords [lintMessage e | e <- errs]; Right () -> "no-error"))
  case fromJstgDoc jvm25Profile driftDoc of
    Left err -> putStrLn ("drift-bridge=Left " ++ flat err)
    Right mm -> do row "drift-bridge" (lintModule mm); putStrLn ("ds-ords=" ++ dsOrds mm)
'''
def find_tool(name):
    hits = sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")) or sorted(glob.glob(f"/nix/store/*ghc-9.14*/bin/{name}"))
    return hits[-1] if hits else shutil.which(name) or ""
def find_ghc():
    return os.environ.get("PINNED_GHC") or find_tool("ghc")
def run(cmd, cwd, timeout=600):
    return subprocess.run(cmd, capture_output=True, cwd=str(cwd), timeout=timeout)
class W297TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w297-g01-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        ghc = find_ghc(); assert ghc and Path(ghc).is_file(), "pinned GHC 9.14 not found"
        src = cls.work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.bin = cls.work / "harness"
        cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-hide-all-packages",
               "-package", "base", "-package", "containers", "-package", "bytestring",
               f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/jstg'}",
               "-main-is", "Main", str(src), "-outputdir", str(cls.work / "obj"), "-o", str(cls.bin)]
        proc = run(cmd, ROOT, timeout=900)
        assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]
        out = run([str(cls.bin)], cls.work, timeout=120)
        assert out.returncode == 0, (out.stdout + out.stderr).decode(errors="replace")
        cls.out = {}
        for line in out.stdout.decode().splitlines():
            if "=" in line:
                k, v = line.split("=", 1); cls.out[k] = v
        probe = cls.work / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"JAVAC-OK\"); } }\n", encoding="utf-8")
        cls.jdir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe],
                                extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")),
                                javac_bin=find_tool("javac") or None)
        java = find_tool("java"); assert java, "java not found"
        cls.jout = run([java, "-cp", str(cls.jdir), "Probe"], cls.work, timeout=120).stdout.decode().strip()
    def test_1_regression_bridge_alpha_renames_drift(self):
        self.assertEqual(self.out.get("drift-bridge"), "Right ok", str(self.out))
        ords = self.out.get("ds-ords", "").split(",")
        self.assertEqual(len(ords), 2, self.out)
        self.assertNotEqual(ords[0], ords[1], self.out)
    def test_2_positive_short_reps_and_mixed_lanes(self):
        for k in ("datacon-short", "datacon-exact", "prim-mixed-write", "prim-mixed-shift", "prim-uniform-good"):
            self.assertEqual(self.out.get(k), "Right ok", (k, str(self.out)))
        self.assertEqual(self.jout, "JAVAC-OK")
    def test_3_negative_refusals_stay_fail_closed(self):
        self.assertIn("binder rep drift", self.out.get("drift-direct", ""))
        self.assertIn("constructor arity disagrees with field reps", self.out.get("datacon-long", ""))
        self.assertIn("rep arity must be non-negative", self.out.get("datacon-neg", ""))
        self.assertIn("primop literal operand types disagree", self.out.get("prim-uniform-bad", ""))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
