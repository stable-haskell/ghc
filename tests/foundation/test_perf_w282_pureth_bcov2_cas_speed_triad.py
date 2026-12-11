#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w282-s6b: PureTH BCOv2 eval + CAS cache speed (INV-COMP-008).
Regression: evalSplice re-ran bounds+gate (buildSpliceModule recheck), expandExp
re-ran expDepth at every frame (O(depth*size)), let-vars were a linear assoc list,
recursive-let detection materialized varOccs lists, wordToInt recomputed 2^63/2^64;
epochSpliceKey hashed epochFingerprint twice, expandClosure re-traversed kept
declarations to a fixpoint, keepFor rebuilt its sets from two list passes.
(+): arith/let/epoch round-trip, unrelated-edit CAS hit, wide-tree expansion fast.
(-): blank epoch parts, malformed keys, cross-target hits, negative fuel,
over-deep and self-loop splices all refuse deterministically."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
EVAL = ROOT / "native-hs/mstg/PureThBcoV2Eval.hs"
CAS = ROOT / "native-hs/mstg/PureThCasCache.hs"
POS = ("eval-arith-let", "expand-wide-fast", "epoch-roundtrip-invalidation", "cas-unrelated-hit")
NEG = ("epoch-refuses-blank", "cas-checked-refuses", "bounds-refuse", "selfloop-fuel-refuses")
HARNESS = r"""
module Main (main) where
import Control.Exception (SomeException, evaluate, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.CPUTime (getCPUTime)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThParser (parseDecs, parseExp)
import PureThReify (envFromDecs)
fails :: IORef Int -> String -> IO Bool -> IO ()
fails ref name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Right True -> putStrLn ("ok " ++ name)
    _ -> do putStrLn ("FAIL " ++ name); modifyIORef' ref (+1)
mustExp :: String -> Exp
mustExp s = case parseExp s of { Right e -> e; Left err -> error ("parse " ++ show err) }
forceR :: Either SpliceError Integer -> Either SpliceError Integer
forceR (Right v) = v `seq` Right v
forceR l = l
ev :: String -> Either SpliceError Integer
ev s = case parseExp s of { Right e -> forceR (evalSpliceInt defaultEvalConfig e); Left err -> Left (UnsupportedExp (show err)) }
decs :: String -> [Dec]
decs s = either (const []) id (parseDecs s)
main :: IO ()
main = do
  ref <- newIORef 0
  let sample = decs "data Point a = MkPoint { px :: a, py :: Int }; data Two = A | B; f :: Int -> Int; f x = x"
      env0 = envFromDecs sample
      envU = envFromDecs (sample ++ decs "helper :: Int; helper = 1")
      envC = envFromDecs (decs "data Point a = MkPoint { px :: a, py :: Int, pz :: Int }; data Two = A | B; f :: Int -> Int; f x = x")
      wide = foldl (\acc _ -> AppE acc (VarE (mkNameQ Nothing "f"))) (ListE [LitE (IntegerL i) | i <- [1 .. 20000]]) [1 .. 300 :: Int]
      ep1 = mkEpoch "c1" "r1" "g1" >>= \e -> Right e
  fails ref "eval-arith-let" $ return $
    ev "6 * 7" == Right 42 && ev "(1 + 2) * (3 + 4)" == Right 21
      && ev "let x = 6 in x * 7" == Right 42 && ev "negate 5" == Right (-5)
  fails ref "expand-wide-fast" $ do
    t0 <- getCPUTime
    r <- evaluate (case expandExp defaultEvalConfig { ecMaxDepth = 100000 } wide of { Right e -> expDepth e `seq` Right e; l -> l })
    t1 <- getCPUTime
    return (case r of { Right _ -> (t1 - t0) < 5000000000000; Left _ -> False })
  fails ref "epoch-roundtrip-invalidation" $ return $ case (ep1, mkEpoch "c1" "r2" "g1") of
    (Right e1, Right e2) ->
      let e = mustExp "f 42"; c = cacheInsertEpoch e1 e env0 (CasEntry 7 "jvm-unknown-java25-ghc") emptyCache
      in case cacheLookupEpoch e1 e env0 c of
           Just hit -> ceValue hit == 7 && cacheLookupEpoch e2 e env0 c == Nothing
             && not (matchesEpoch e2 e env0 (epochSpliceKey e1 e env0))
           Nothing -> False
    _ -> False
  fails ref "cas-unrelated-hit" $ return $
    spliceKey (mustExp "f 42") env0 == spliceKey (mustExp "f 42") envU
      && spliceKey (mustExp "MkPoint") env0 /= spliceKey (mustExp "MkPoint") envC
      && spliceKey (mustExp "f 42") env0 == spliceKey (mustExp "f 42") envC
  fails ref "epoch-refuses-blank" $ return $
    mkEpoch "" "r" "g" == Left EmptyCompilerFingerprint
      && mkEpoch "c" "  " "g" == Left BlankRtsFingerprint
      && mkEpoch "c" "r" "g\NULx" == Left BlankCodegenFingerprint
  fails ref "cas-checked-refuses" $ return $
    cacheInsertChecked (CasKey "zz" "yy") (CasEntry 1 "t") emptyCache == Left MalformedCasKey
      && cacheInsertChecked (spliceKey (mustExp "6 * 7") env0) (CasEntry 1 " ") emptyCache == Left BlankEntryTarget
      && cacheLookupTarget "other" (spliceKey (mustExp "6 * 7") env0) (cacheInsert (spliceKey (mustExp "6 * 7") env0) (CasEntry 1 "jvm") emptyCache) == Nothing
  fails ref "bounds-refuse" $ return $ case ev "6 * 7" of
    _ -> forceR (evalSpliceInt defaultEvalConfig { ecFuel = -1 } (mustExp "6 * 7")) == Left (FuelExhausted (-1))
      && (case evalSpliceInt defaultEvalConfig (foldl (\a _ -> ParensE a) (mustExp "1") [1 .. 300 :: Int]) of { Left (SpliceTooDeep _ _) -> True; _ -> False })
  fails ref "selfloop-fuel-refuses" $ return $
    (case ev "let x = x in x" of { Left FuelExhausted {} -> True; _ -> False })
  n <- readIORef ref
  putStrLn ("W282 SUMMARY " ++ if n == 0 then "ok" else "failures=" ++ show n)
  if n == 0 then return () else error "w282-s6b legs failed"
"""
class SourcePins(unittest.TestCase):
    def test_speed_shapes_present(self) -> None:
        e, c = EVAL.read_text(), CAS.read_text()
        self.assertIn("buildSpliceModuleChecked", e); self.assertIn("occursVar", e)
        self.assertIn("maxDepthsBy", e); self.assertIn("Map.Map Name MstgIdent", e)
        self.assertNotIn("2 ^ (63 :: Int)", e); self.assertNotIn("`elem` varOccs", e)
        self.assertIn("closureEntryNames", c); self.assertIn("let fp = epochFingerprint epoch", c)
        scen = c.split("epochSpliceKey :: Epoch -> Exp -> ReifyEnv -> CasKey")[1].split("cacheLookupEpoch")[0]
        self.assertEqual(scen.count("epochFingerprint epoch"), 1)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        if not shutil.which("ghc"):
            self.skipTest("no GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="w282-s6b-") as tmp:
            src = Path(tmp) / "Main.hs"; src.write_text(HARNESS, encoding="utf-8")
            flags = ["ghc", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", f"-i{tmp}", f"-i{ROOT / 'native-hs/mstg'}",
                     f"-i{ROOT / 'native-hs/codegen'}", f"-i{ROOT / 'native-hs/jstg'}", "--make", str(src),
                     "-outputdir", f"{tmp}/obj", "-o", f"{tmp}/check"]
            build = subprocess.run(flags, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, (build.stdout + build.stderr)[-3000:])
            proc = subprocess.run([f"{tmp}/check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-3000:] + proc.stdout[-3000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-3000:])
if __name__ == "__main__":
    unittest.main()
