#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-g11: PureTH hook epoch cache + splice expansion.

Regression: evalSplice accepted a blank target triple (Right 43 for
ecTarget="  "); blankPart missed vertical-tab/form-feed whitespace so
mkEpoch "\\v" "r" "g" returned Right; expandExp never expanded splices
inside let RHS / where bodies; the hook cached under plain spliceKey
(no epoch), probed the cache before bounds/gate, and inserted unchecked.
(+): let-RHS splice expands then evaluates to 43; hook miss-then-hit
under the standard epoch key, rotation to a new epoch re-evaluates.
(-): blank/vtab targets and epochs refuse fail-closed (validateEpoch,
epochSpliceKeyChecked, checked insert/lookup), and a hand-poisoned
epoch entry cannot launder a negative-fuel or blank-target splice
through the hook (no hit counted, cache unchanged)."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / "native-hs/mstg/PureThBcoV2Eval.hs"
CAS = ROOT / "native-hs/mstg/PureThCasCache.hs"
HK = ROOT / "native-hs/mstg/StgToMstgThHook.hs"
POS = ("let-rhs-expands-evals", "hook-epoch-miss-hit", "hook-epoch-rotation")
NEG = ("blank-target-refused", "vtab-epoch-refused", "hook-poison-before-cache")
HARNESS = r"""
module Main (main) where
import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThCrossTarget (standardEpoch)
import PureThParser (SpliceUnit (..), parseExp, parseSpliceUnit)
import PureThReify (emptyReifyEnv)
import StgToMstgThHook
fails :: IORef Int -> String -> IO Bool -> IO ()
fails ref name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Right True -> putStrLn ("ok " ++ name)
    _ -> do putStrLn ("FAIL " ++ name); modifyIORef' ref (+1)
mustExp :: String -> Exp
mustExp s = case parseExp s of { Right e -> e; Left err -> error ("parse " ++ show err) }
src :: String
src = unlines ["{-# LANGUAGE TemplateHaskell #-}", "module M where", "-- @pureth-splice $(6 * 7 + 1)", "answer = $(6 * 7 + 1)"]
ep2 :: Epoch
ep2 = Epoch "ghc-9.14-p2" "jvm-rts-bcov2-v2" "bcov2-v2"
hookE :: Exp
hookE = case parseSpliceUnit "$(6 * 7 + 1)" of { Right (UnitSplice _ x) -> x; other -> error ("hookexpr " ++ show other) }
main :: IO ()
main = do
  ref <- newIORef 0
  let e = mustExp "6 * 7 + 1"
      keyStd = epochSpliceKey standardEpoch hookE emptyReifyEnv
  fails ref "let-rhs-expands-evals" $ return $ case expandExp defaultEvalConfig (mustExp "let x = $(6 * 7) in x + 1") of
    Right out -> "42" `isInfixOf` renderExp out && evalSpliceInt defaultEvalConfig out == Right 43
    Left _ -> False
  fails ref "hook-epoch-miss-hit" $ return $ case runThHookOnSource defaultThPolicy emptyThHookState "M" src of
    (Right m1, st1) -> case runThHookOnSource defaultThPolicy st1 "M" src of
      (Right m2, st2) -> thsEvals st1 == 1 && thsHits st1 == 0 && thsHits st2 == 1 && thsEvals st2 == 1
        && map esKey (thmSplices m1) == [keyStd] && map esKey (thmSplices m2) == [keyStd]
        && map esValue (thmSplices m2) == [43] && not (map esCacheHit (thmSplices m1) == [True])
      _other -> False
    _other -> False
  fails ref "hook-epoch-rotation" $ return $ case runThHookOnSource defaultThPolicy emptyThHookState "M" src of
    (Right _m1, st1) -> case runThHookOnSource defaultThPolicy { tpEpoch = ep2 } st1 "M" src of
      (Right m2, st2) -> thsEvals st2 == 2 && thsHits st2 == 0 && cacheSize (thsCache st2) == 2
        && map esKey (thmSplices m2) == [epochSpliceKey ep2 hookE emptyReifyEnv]
      _other -> False
    _other -> False
  fails ref "blank-target-refused" $ return $
    evalSpliceInt defaultEvalConfig { ecTarget = "  " } e == Left (UnsupportedExp "blank target triple")
      && evalSpliceInt defaultEvalConfig { ecTarget = "\v" } e == Left (UnsupportedExp "blank target triple")
      && blankPart " x " == False && not (blankPart "x") && blankPart "" && blankPart " \t\n"
  fails ref "vtab-epoch-refused" $ return $
    mkEpoch "\v" "r" "g" == Left BlankCompilerFingerprint
      && mkEpoch "c" "\f" "g" == Left BlankRtsFingerprint
      && validateEpoch (Epoch "" "r" "g") == Left EmptyCompilerFingerprint
      && validateEpoch standardEpoch == Right standardEpoch && epochValid standardEpoch
      && epochSpliceKeyChecked (Epoch "\v" "r" "g") e emptyReifyEnv == Left BlankCompilerFingerprint
      && cacheInsertEpochChecked (Epoch "" "r" "g") e emptyReifyEnv (CasEntry 1 "jvm-unknown-java25-ghc") emptyCache == Left (InvalidEpoch EmptyCompilerFingerprint)
      && cacheLookupEpochTarget (Epoch "" "r" "g") "jvm-unknown-java25-ghc" e emptyReifyEnv
           (cacheInsertEpoch standardEpoch e emptyReifyEnv (CasEntry 43 "jvm-unknown-java25-ghc") emptyCache) == Nothing
      && matchesEpoch standardEpoch hookE emptyReifyEnv keyStd && not (matchesEpoch (Epoch "" "r" "g") hookE emptyReifyEnv keyStd)
  fails ref "hook-poison-before-cache" $ return $
    let poison = cacheInsertEpoch standardEpoch hookE emptyReifyEnv (CasEntry 99 "jvm-unknown-java25-ghc") emptyCache
        stP = emptyThHookState { thsCache = poison }
        (rN, stN) = runThHookOnSource defaultThPolicy { tpFuel = -1 } stP "M" src
        (rB, stB) = runThHookOnSource defaultThPolicy { tpTarget = "  " } stP "M" src
    in rN == Left (ThEval (FuelExhausted (-1))) && thsHits stN == 0 && thsEvals stN == 0 && thsCache stN == poison
      && rB == Left (ThEval (UnsupportedExp "blank target triple")) && thsEvals stB == 0 && thsCache stB == poison
  n <- readIORef ref
  putStrLn ("W286 SUMMARY " ++ if n == 0 then "ok" else "failures=" ++ show n)
  if n == 0 then return () else error "w286-g11 legs failed"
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
    def test_hook_epoch_shapes(self) -> None:
        e, c, h = EV.read_text(), CAS.read_text(), HK.read_text()
        self.assertIn("blankTarget (ecTarget cfg)", e)
        self.assertIn("mapM (expandDec cfg) ds", e)
        self.assertIn("all isSpace s", c)
        self.assertIn("validateEpoch", c); self.assertIn("InvalidEpoch EpochError", c)  # epoch validation
        self.assertIn("tpEpoch", h); self.assertIn("spliceCheckBounds cfg e", h)
        self.assertIn("cacheInsertEpochChecked epoch e env entry", h); self.assertIn("cacheLookupEpochTarget epoch (ecTarget cfg)", h)
        self.assertNotIn("spliceKey e env", h)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        ghc = pinned_ghc()
        if not ghc:
            self.skipTest("no GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="w286-g11-") as tmp:
            src = Path(tmp) / "Main.hs"; src.write_text(HARNESS, encoding="utf-8")
            flags = [ghc, "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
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
