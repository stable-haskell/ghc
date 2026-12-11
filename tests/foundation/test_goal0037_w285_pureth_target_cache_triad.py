#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285-s10b: PureTH target-scoped splice caching.

Regression: evalEpochCached returned a hit for an entry stamped with a
different target (JVM entry served a CLR request), and expandNestedLoc
bypassed the nesting-depth bound that expandExp enforces.
(+): same-target miss-then-hit; cross-target miss re-evaluates and
re-stamps; expandNestedLoc keeps spans; backend selection is explicit
for all seven targets. (-): blank target triple refuses fail-closed
before any cache probe (cache unchanged), over-deep nested expansion
refuses deterministically."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
XT = ROOT / "native-hs/mstg/PureThCrossTarget.hs"
CAS = ROOT / "native-hs/mstg/PureThCasCache.hs"
EV = ROOT / "native-hs/mstg/PureThBcoV2Eval.hs"
POS = ("target-miss-then-hit", "nestedloc-span-kept", "backend-exhaustive")
NEG = ("blank-target-refused", "nestedloc-depth-refused")
HARNESS = r"""
module Main (main) where
import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThCrossTarget
import PureThParser (parseExp)
import PureThReify (emptyReifyEnv)
import Data.List (isInfixOf)
fails :: IORef Int -> String -> IO Bool -> IO ()
fails ref name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Right True -> putStrLn ("ok " ++ name)
    _ -> do putStrLn ("FAIL " ++ name); modifyIORef' ref (+1)
mustExp :: String -> Exp
mustExp s = case parseExp s of { Right e -> e; Left err -> error ("parse " ++ show err) }
deepExp :: Int -> Exp
deepExp n = go n
  where go 0 = LitE (IntegerL 1)
        go k = ParensE (go (k - 1))
fst3 :: (a, b, c) -> a
fst3 (a, _b, _c) = a
snd3 :: (a, b, c) -> b
snd3 (_a, b, _c) = b
third3 :: (a, b, c) -> c
third3 (_a, _b, c) = c
jvmCfg, clrCfg :: EvalConfig
jvmCfg = defaultEvalConfig
clrCfg = defaultEvalConfig { ecTarget = "clr-unknown-net10-ghc" }
main :: IO ()
main = do
  ref <- newIORef 0
  let e = mustExp "(6 * 7) + 1"
  fails ref "target-miss-then-hit" $ return $ case evalEpochCached standardEpoch jvmCfg e emptyReifyEnv emptyCache of
    (Right 43, cJvm, False) -> case evalEpochCached standardEpoch clrCfg e emptyReifyEnv cJvm of
      (Right 43, cClr, False) -> case evalEpochCached standardEpoch clrCfg e emptyReifyEnv cClr of
        (Right 43, cClr2, True) -> cacheSize cClr == 1 && cacheSize cClr2 == 1
          && cacheLookupEpochTarget standardEpoch "clr-unknown-net10-ghc" e emptyReifyEnv cClr == Just (CasEntry 43 "clr-unknown-net10-ghc")
          && cacheLookupEpochTarget standardEpoch "jvm-unknown-java25-ghc" e emptyReifyEnv cClr == Nothing
        _other -> False
      _other -> False
    _other -> False
  fails ref "nestedloc-span-kept" $ return $ case expandNestedLoc defaultEvalConfig (2, 5) e of
    Right (out, spanOut) -> spanOut == (2, 5) && renderExp out == renderExp e
    Left _ -> False
  fails ref "backend-exhaustive" $ return $
    map xTargetBackend allXTargets == [BJvm, BClr, BWasmGc, BNcg, BNcg, BLlvm, BNcg]
      && map xTargetTriple allXTargets == crossTargets
  fails ref "blank-target-refused" $ return $
    let hand = cacheInsertEpoch standardEpoch e emptyReifyEnv (CasEntry 99 "jvm-unknown-java25-ghc") emptyCache
        res = evalEpochCached standardEpoch defaultEvalConfig { ecTarget = "  " } e emptyReifyEnv hand
    in fst3 res == Left (UnsupportedExp "blank target triple") && not (third3 res) && snd3 res == hand
  fails ref "nestedloc-depth-refused" $ return $ case expandNestedLoc defaultEvalConfig { ecMaxDepth = 2 } (2, 5) (deepExp 10) of
    Left err -> "exceeds bound" `isInfixOf` err
    Right _ -> False
  n <- readIORef ref
  putStrLn ("W285 SUMMARY " ++ if n == 0 then "ok" else "failures=" ++ show n)
  if n == 0 then return () else error "w285-s10b legs failed"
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
    def test_target_binding_shapes(self) -> None:
        x, c, e = XT.read_text(), CAS.read_text(), EV.read_text()
        self.assertIn("cacheLookupEpochTarget epoch (ecTarget cfg)", x)
        self.assertIn("blankPart (ecTarget cfg)", x)
        self.assertIn("blankPart", c.split(") where")[0])
        self.assertIn("expandNestedLoc cfg loc e = case expandExp cfg e of", e)
        self.assertIn("XLinuxX86_64 -> BNcg", x)
        self.assertIn("XLinuxArm32 -> BNcg", x)
        self.assertNotIn("_other -> BNcg", x)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        ghc = pinned_ghc()
        if not ghc:
            self.skipTest("no GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="w285-s10b-") as tmp:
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
