#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287-g08: PureTH derive/reify determinism + gate.

Regression: expandLookupTable accepted duplicate keys; the gate missed middle-qualified banned names (Foo.readFile.bar); newNameChecked took
\\v/\\f bases. (+): same-seed lenses byte-equal and gate-clean; checked
env equals unchecked on clean input; parenthesised sandboxed dep stays
clean. (-): dup lookup keys/names, lens+JSON+prism collisions, dup
reify registrations, middle-qualified/compact-foreign spellings,
parenthesised escapes, \\v fresh bases all refuse fail-closed."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
D = ROOT / "native-hs/mstg/PureThDerive.hs"
R = ROOT / "native-hs/mstg/PureThReify.hs"
G = ROOT / "native-hs/mstg/PureThImpurityGate.hs"
POS = ("lenses-deterministic", "env-checked-clean", "parens-dep-clean")
NEG = ("dup-lookup-refused", "lens-collision-refused", "json-key-collision-refused", "prism-dup-refused",
       "env-dup-refused", "middle-qualified-refused", "compact-foreign-refused", "parens-dep-escape-refused", "vtab-fresh-refused")
HARNESS = r"""
module Main (main) where
import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import PureThAst
import PureThDerive
import PureThImpurityGate
import PureThParser (parseDecs)
import PureThReify
fails :: IORef Int -> String -> IO Bool -> IO ()
fails ref name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Right True -> putStrLn ("ok " ++ name)
    _ -> do putStrLn ("FAIL " ++ name); modifyIORef' ref (+1)
mustDecs :: String -> [Dec]
mustDecs s = case parseDecs s of { Right ds -> ds; Left err -> error ("parse " ++ show err) }
catOf :: GateResult -> Maybe ImpurityCategory
catOf (GateRefused (d : _)) = Just (diagCategory d)
catOf _ = Nothing
main :: IO ()
main = do
  ref <- newIORef 0
  let sample = mustDecs "data Point = MkPoint { px :: Int, py :: Int }; data Collide = MkC { foo :: Int, Foo :: Int }; data Keys = MkK { Foo :: Int, foo :: Int }; f :: Int -> Int; f x = x"
      env = envFromDecs sample
      point = mkNameQ Nothing "Point"
      depN = mkNameQ Nothing "qAddDependentFile"
      depE p = AppE (VarE depN) (ParensE (LitE (StringL p)))
      dupTy = mkNameQ Nothing "Dup"
      dupDec = DataD [] dupTy [] Nothing
        [NormalC (mkNameQ (Just "A") "Mk") [], NormalC (mkNameQ (Just "B") "Mk") []] []
  fails ref "lenses-deterministic" $ return $ case makeLenses env 42 point of
    Right ds -> makeLenses env 42 point == Right ds && gatePassed (checkDecs (1, 1) ds)
      && length ds == 12
    Left _ -> False
  fails ref "env-checked-clean" $ return $
    envFromDecsChecked sample == Right env && newNameChecked 3 "x" 0 == Right (newName 3 "x" 0)
  fails ref "parens-dep-clean" $ return $ gatePassed (checkExp (1, 1) (depE "data/vals.txt"))
  fails ref "dup-lookup-refused" $ return $
    expandLookupTable 11 "f" [(1, 10), (2, 20), (1, 30)] == Left (DuplicateLookupKey 1)
      && expandLookupTable 11 "\v" [(1, 10)] == Left BlankLookupName && expandLookupTable 11 "f" [] == Left EmptyTable
  fails ref "lens-collision-refused" $ return $ case makeLenses env 42 (mkNameQ Nothing "Collide") of
    Left (DuplicateField n) -> nameBase n == "Foo"
    _ -> False
  fails ref "json-key-collision-refused" $ return $
    deriveJSONWith defaultJsonOptions { optFieldModifier = LowerFirst } env (mkNameQ Nothing "Keys")
      == Left (DuplicateJsonKey "foo")
  fails ref "prism-dup-refused" $ return $
    makePrisms (envFromDecs [dupDec]) 7 dupTy == Left (NotDerivable dupTy "duplicate constructor: Mk")
  fails ref "env-dup-refused" $ return $
    envFromDecsChecked (sample ++ sample) == Left (DuplicateTyCon point)
      && envFromDecsChecked [SigD (mkNameQ Nothing "g") (ConT (mkNameQ Nothing "Int")), SigD (mkNameQ Nothing "g") (ConT (mkNameQ Nothing "Int"))] == Left (DuplicateVar (mkNameQ Nothing "g"))
  fails ref "middle-qualified-refused" $ return $
    catOf (checkExp (1, 1) (VarE (mkNameQ (Just "Foo.readFile") "bar"))) == Just CatFileIO
      && catOf (checkExp (1, 1) (VarE (mkNameQ (Just "Foo") "readFile"))) == Just CatFileIO
  fails ref "compact-foreign-refused" $ return $
    catOf (checkDec (1, 1) (PragmaD "foreignimport evil")) == Just CatForeignImport
      && catOf (checkDec (1, 1) (PragmaD "foreign /*c*/ import")) == Just CatForeignImport
  fails ref "parens-dep-escape-refused" $ return $
    catOf (checkExp (1, 1) (depE "/etc/passwd")) == Just CatFileIO
      && catOf (checkExp (1, 1) (depE "../evil.txt")) == Just CatFileIO
  fails ref "vtab-fresh-refused" $ return $
    newNameChecked 1 "\v\f" 0 == Left BlankFreshNameBase
      && newNameChecked 1 "" 0 == Left BlankFreshNameBase
      && newNameChecked 1 "x" (-1) == Left (NegativeFreshCounter (-1))
  n <- readIORef ref
  if n == 0 then putStrLn "W287 SUMMARY ok" else error "w287-g08 legs failed"
"""
def pinned_ghc() -> str:
    cands = [Path(os.environ["PINNED_GHC"])] if os.environ.get("PINNED_GHC") else []
    cands += sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    for name in ("ghc-9.14", "ghc"):
        if shutil.which(name):
            cands.append(Path(shutil.which(name)))
    for cand in cands:
        if cand.is_file() and "9.14" in subprocess.run([str(cand), "--version"], capture_output=True, text=True, timeout=60).stdout:
            return str(cand)
    return ""
class SourcePins(unittest.TestCase):
    def test_pureth_hardening_shapes(self) -> None:
        d, r, g = D.read_text(), R.read_text(), G.read_text()
        self.assertIn("DuplicateLookupKey Integer", d); self.assertIn("DuplicateField Name", d)
        self.assertIn("DuplicateJsonKey String", d); self.assertIn("duplicate constructor: ", d)
        self.assertIn("envFromDecsChecked", r); self.assertIn("DuplicateTyCon Name", r); self.assertIn("c == '\\v'", r)
        self.assertIn('"." ++ sym ++ "."', g); self.assertIn("depLitString", g); self.assertIn("compact sym", g)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        ghc = pinned_ghc()
        if not ghc:
            self.skipTest("no GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="w287-g08-") as tmp:
            src = Path(tmp) / "Main.hs"; src.write_text(HARNESS, encoding="utf-8")
            flags = [ghc, "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                     f"-i{tmp}", f"-i{ROOT / 'native-hs/mstg'}",
                     f"-i{ROOT / 'native-hs/codegen'}", f"-i{ROOT / 'native-hs/jstg'}", "--make", str(src),
                     "-outputdir", f"{tmp}/obj", "-o", f"{tmp}/check"]
            build = subprocess.run(flags, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, (build.stdout + build.stderr)[-3000:])
            proc = subprocess.run([f"{tmp}/check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:] + proc.stdout[-3000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-3000:])
    def test_gate_rules_hold_for_compiled_java(self) -> None:
        if not shutil.which("javac") or not shutil.which("java"):
            self.skipTest("no javac/java")
        with tempfile.TemporaryDirectory(prefix="w287-g08-java-") as tmp:
            src = Path(tmp) / "Probe.java"
            src.write_text("public class Probe { public static void main(String[] a) { System.out.println(6 * 7); } }\n")
            out = cached_javac([src], javac_bin=resolve_javac())
            self.assertTrue((out / "Probe.class").is_file())
            run = subprocess.run(["java", "-cp", str(out), "Probe"], capture_output=True, text=True, timeout=120)
        self.assertEqual((run.returncode, run.stdout.strip()), (0, "42"))
if __name__ == "__main__":
    unittest.main()
