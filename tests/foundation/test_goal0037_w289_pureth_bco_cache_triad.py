#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-g12: PureTH BCO determinism + epoch cache.
Regression: cacheInsertEpoch/cacheLookupEpoch with Epoch "" "r" "g" inserted (size=1) and hit (Just 43); epochSpliceKey minted a well-formed key, laundering a blank fingerprint.
(+): evalDeterministic/buildSpliceModule repeat byte-identical; evalCrossTargetAgree=43 on all 7 targets; single-component drift changes both key halves.
(-): invalid epoch fail-closed (sentinel halves, insert no-op, lookup miss); fuel failure agreement exact; cachePruneToKeys/evictHookKeys evict retired epochs deterministically, counters preserved, prune idempotent. cached_javac verifier re-checks deterministic hook stats."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / "native-hs/mstg/PureThBcoV2Eval.hs"; CAS = ROOT / "native-hs/mstg/PureThCasCache.hs"; HK = ROOT / "native-hs/mstg/StgToMstgThHook.hs"
MARKERS = ("eval-deterministic-repeat", "cross-target-agree", "epoch-drift-both-halves", "invalid-epoch-fail-closed", "agree-failure-fail-closed", "epoch-prune-eviction")
HARNESS = r"""
module Main (main) where
import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThCrossTarget (standardEpoch)
import PureThParser (SpliceUnit (..), parseExp, parseSpliceUnit)
import PureThReify (emptyReifyEnv)
import StgToMstgThHook
import System.Environment (getArgs)
fails :: IORef Int -> String -> IO Bool -> IO ()
fails ref name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Right True -> putStrLn ("ok " ++ name)
    _ -> do putStrLn ("FAIL " ++ name); modifyIORef' ref (+1)
mustExp :: String -> Exp; mustExp s = case parseExp s of { Right e -> e; Left err -> error ("parse " ++ show err) }
src :: String; src = unlines ["{-# LANGUAGE TemplateHaskell #-}", "module M where", "-- @pureth-splice $(6 * 7 + 1)", "answer = $(6 * 7 + 1)"]
ep2 :: Epoch; ep2 = Epoch "ghc-9.14-p2" "jvm-rts-bcov2-v2" "bcov2-v2"
hookE :: Exp; hookE = case parseSpliceUnit "$(6 * 7 + 1)" of { Right (UnitSplice _ x) -> x; other -> error ("hookexpr " ++ show other) }
main :: IO ()
main = do
  args <- getArgs
  outPath <- case args of { [p] -> return p; _other -> error "want outfile arg" }
  ref <- newIORef 0
  let e = mustExp "6 * 7 + 1"
      cfg = defaultEvalConfig
      entry43 = CasEntry 43 "jvm-unknown-java25-ghc"
      kStd = epochSpliceKey standardEpoch e emptyReifyEnv
      kEp2 = epochSpliceKey ep2 e emptyReifyEnv
      kHookStd = epochSpliceKey standardEpoch hookE emptyReifyEnv
      badEp = Epoch "" "r" "g"
      driftOf c r g = epochSpliceKey (Epoch c r g) e emptyReifyEnv
      driftC = driftOf "ghc-9.14-p1" "jvm-rts-bcov2" "bcov2-jvm-ncg-llvm-clr-wasmgc"
      driftR = driftOf "ghc-9.14" "jvm-rts-bcov2-p1" "bcov2-jvm-ncg-llvm-clr-wasmgc"
      driftG = driftOf "ghc-9.14" "jvm-rts-bcov2" "bcov2-p1"
      bothDrift k = ckExprHash k /= ckExprHash kStd && ckEnvHash k /= ckEnvHash kStd && validCasKey k
      validCache = cacheInsertEpoch standardEpoch e emptyReifyEnv entry43 emptyCache
  fails ref "eval-deterministic-repeat" $ return $
    evalDeterministic cfg e == evalSplice cfg e && fmap (renderExp . srExp) (evalSplice cfg e) == Right "43"
      && fmap srValue (evalDeterministic cfg e) == Right 43
      && evalSplice cfg e == evalSplice cfg e
      && buildSpliceModule cfg e == buildSpliceModule cfg e
      && (case (buildSpliceModule cfg e, buildSpliceModule cfg e) of
           (Right a, Right b) -> show a == show b; _other -> False)
  fails ref "cross-target-agree" $ return $
    length crossTargets == 7 && evalCrossTargetAgree cfg e == Right 43
      && map (\t -> evalSpliceInt cfg { ecTarget = t } e) crossTargets == replicate 7 (Right 43)
  fails ref "epoch-drift-both-halves" $ return $
    bothDrift driftC && bothDrift driftR && bothDrift driftG && bothDrift kEp2
      && epochSpliceKey standardEpoch e emptyReifyEnv == kStd
      && epochFingerprint (Epoch "ab" "c" "g") /= epochFingerprint (Epoch "a" "bc" "g")
      && epochSpliceKey (Epoch "ab" "c" "g") e emptyReifyEnv /= epochSpliceKey (Epoch "a" "bc" "g") e emptyReifyEnv
  fails ref "invalid-epoch-fail-closed" $ return $
    let badKey = epochSpliceKey badEp e emptyReifyEnv
    in ckExprHash badKey == "" && ckEnvHash badKey == "" && not (validCasKey badKey)
      && cacheSize (cacheInsertEpoch badEp e emptyReifyEnv entry43 emptyCache) == 0
      && cacheInsertEpoch badEp e emptyReifyEnv entry43 validCache == validCache
      && cacheLookupEpoch badEp e emptyReifyEnv validCache == Nothing
      && cacheLookupEpoch standardEpoch e emptyReifyEnv validCache == Just entry43
      && epochSpliceKeyChecked badEp e emptyReifyEnv == Left EmptyCompilerFingerprint
      && cacheInsertEpochChecked badEp e emptyReifyEnv entry43 emptyCache == Left (InvalidEpoch EmptyCompilerFingerprint)
      && not (matchesEpoch badEp e emptyReifyEnv kStd)
  fails ref "agree-failure-fail-closed" $ return $
    evalCrossTargetAgree cfg { ecFuel = 0 } e == Left (FuelExhausted 0)
      && evalCrossTargetAgree cfg { ecFuel = -1 } e == Left (FuelExhausted (-1))
      && evalDeterministic cfg { ecFuel = -1 } e == Left (FuelExhausted (-1))
      && evalSpliceInt cfg { ecFuel = -5 } e == Left (FuelExhausted (-5))
  fails ref "epoch-prune-eviction" $ return $
    let c2 = cacheInsertEpoch ep2 e emptyReifyEnv entry43 validCache
        pruned = cachePruneToKeys [kStd] c2
        (r1, st1) = runThHookOnSource defaultThPolicy emptyThHookState "M" src
        hookEvict = case r1 of
          Right _m -> evictHookKeys [kHookStd] st1 { thsCache = cacheInsertEpoch ep2 hookE emptyReifyEnv entry43 (thsCache st1) }
          Left _err -> emptyThHookState
    in cacheSize c2 == 2 && cacheSize pruned == 1 && cachePruneToKeys [kStd] pruned == pruned
      && cacheLookupEpoch standardEpoch e emptyReifyEnv pruned == Just entry43 && cacheLookupEpoch ep2 e emptyReifyEnv pruned == Nothing
      && cacheSize (cachePruneToKeys [] c2) == 0 && cacheSize (thsCache hookEvict) == 1 && thsEvals hookEvict == thsEvals st1
      && cacheLookupEpoch standardEpoch hookE emptyReifyEnv (thsCache hookEvict) == Just entry43
      && cacheLookupEpoch ep2 hookE emptyReifyEnv (thsCache hookEvict) == Nothing && evictHookKeys [kHookStd] hookEvict == hookEvict
  let freshStats = case runThHookOnSource defaultThPolicy emptyThHookState "M" src of
        (Right _m, st) -> thHookStatsLine st; (Left err, _st) -> "error " ++ show err
  writeFile outPath (freshStats ++ "\n" ++ freshStats ++ "\nvalue=" ++ either (\err -> "error " ++ show err) show (evalSpliceInt cfg e) ++ "\n")
  n <- readIORef ref
  putStrLn ("W289 SUMMARY " ++ if n == 0 then "ok" else "failures=" ++ show n)
  if n == 0 then return () else error "w289-g12 legs failed"
"""
def pinned_ghc() -> str:
    cands = ([Path(os.environ["PINNED_GHC"])] if os.environ.get("PINNED_GHC") else []) + sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")) + [Path(shutil.which(n)) for n in ("ghc-9.14", "ghc") if shutil.which(n)]
    for cand in cands:
        if cand.is_file() and "9.14" in subprocess.run([str(cand), "--version"], capture_output=True, text=True, timeout=60).stdout:
            return str(cand)
    return ""
class SourcePins(unittest.TestCase):
    def test_bco_cache_shapes(self) -> None:
        e, c, h = EV.read_text(), CAS.read_text(), HK.read_text()
        self.assertIn("evalDeterministic", e); self.assertIn("evalCrossTargetAgree", e)
        self.assertIn("invalidEpochKey", c); self.assertIn("cachePruneToKeys", c); self.assertIn("evictHookKeys", h)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        ghc = pinned_ghc()
        if not ghc: self.skipTest("no GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="w289-g12-") as tmp:
            src = Path(tmp) / "Main.hs"; src.write_text(HARNESS, encoding="utf-8")
            flags = [ghc, "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", f"-i{tmp}", f"-i{ROOT / 'native-hs/mstg'}",
                     f"-i{ROOT / 'native-hs/codegen'}", f"-i{ROOT / 'native-hs/jstg'}", "--make", str(src),
                     "-outputdir", f"{tmp}/obj", "-o", f"{tmp}/check"]
            build = subprocess.run(flags, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, (build.stdout + build.stderr)[-3000:])
            stats = Path(tmp) / "stats.txt"
            proc = subprocess.run([f"{tmp}/check", str(stats)], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stderr[-3000:] + proc.stdout[-3000:])
            for marker in MARKERS:
                self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
            self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-3000:])
            jc = Path(tmp) / "StatsCheck.java"; jc.write_text("import java.nio.file.*; import java.util.*; public class StatsCheck { public static void main(String[] a) throws Exception { List<String> l = Files.readAllLines(Path.of(a[0])); if (l.size() != 3 || !l.get(0).equals(l.get(1)) || !l.get(0).contains(\"evals=1\") || !l.get(2).equals(\"value=43\")) System.exit(1); } }\n", encoding="utf-8")
            classes = cached_javac([jc], javac_bin=resolve_javac())
            jr = subprocess.run(["java", "-cp", str(classes), "StatsCheck", str(stats)], capture_output=True, text=True, timeout=120)
            self.assertEqual(jr.returncode, 0, jr.stderr[-500:])
if __name__ == "__main__":
    unittest.main()
