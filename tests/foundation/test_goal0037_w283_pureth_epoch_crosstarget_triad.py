#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w283-s10b: PureTH BCOv2+CAS epoch cross-target binding.
Regression: proveCrossTarget used plain spliceKey (epoch drift invisible),
cacheHitsAcrossTargets counted hits for malformed keys, no checked
epoch+target lookup, and no cached evaluator ran bounds/gate before probing.
(+): all JVM/NCG/LLVM/CLR/WasmGC legs agree under epochSpliceKey; cached
eval misses once then hits; unrelated targets hit their entry.
(-): impure splice refused before cache probe (hand-inserted entry cannot
launder it), retired epoch / wrong target miss, blank-target insert and
negative fuel refuse with cache unchanged, malformed key counts zero."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
XT = ROOT / "native-hs/mstg/PureThCrossTarget.hs"
CAS = ROOT / "native-hs/mstg/PureThCasCache.hs"
EV = ROOT / "native-hs/mstg/PureThBcoV2Eval.hs"
POS = ("epoch-cross-agree", "backend-legs", "cached-miss-then-hit", "epoch-rotation-reeval")
NEG = ("impure-gate-before-cache", "epoch-target-miss", "checked-insert-blank", "fuel-malformed-refuse")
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
fails :: IORef Int -> String -> IO Bool -> IO ()
fails ref name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Right True -> putStrLn ("ok " ++ name)
    _ -> do putStrLn ("FAIL " ++ name); modifyIORef' ref (+1)
mustExp :: String -> Exp
mustExp s = case parseExp s of { Right e -> e; Left err -> error ("parse " ++ show err) }
ep2 :: Epoch
ep2 = Epoch "ghc-9.14" "jvm-rts-bcov2-v2" "bcov2-jvm-ncg-llvm-clr-wasmgc"
isGate :: Either SpliceError Integer -> Bool
isGate (Left (GateRefusals _)) = True
isGate _ = False
fst3 :: (a, b, c) -> a
fst3 (a, _b, _c) = a
snd3 :: (a, b, c) -> b
snd3 (_a, b, _c) = b
third3 :: (a, b, c) -> c
third3 (_a, _b, c) = c
main :: IO ()
main = do
  ref <- newIORef 0
  let e = mustExp "(6 * 7) + 1"
      proofs = proveCrossTargetEpoch standardEpoch defaultEvalConfig e emptyReifyEnv
      key = epochSpliceKey standardEpoch e emptyReifyEnv
  fails ref "epoch-cross-agree" $ return $
    targetsAgreeOn proofs 43 && all (\p -> xpKey p == key) proofs
      && length proofs == 7 && spliceKey e emptyReifyEnv /= key
  fails ref "backend-legs" $ return $
    map (\(n, _b, _t) -> n) backendLegs == ["jvm", "ncg", "llvm", "clr", "wasmgc"]
      && map xBackendName [BJvm, BNcg, BLlvm, BClr, BWasmGc] == ["jvm", "ncg", "llvm", "clr", "wasmgc"]
      && xTargetBackend XJvm == BJvm && xTargetBackend XDarwinArm64 == BNcg
      && xTargetBackend XLinuxRv64 == BLlvm && xTargetBackend XClr == BClr
      && xTargetBackend XWasm == BWasmGc
      && all (\(_n, b, t) -> xTargetBackend t == b) backendLegs
  fails ref "cached-miss-then-hit" $ return $ case evalEpochCached standardEpoch defaultEvalConfig e emptyReifyEnv emptyCache of
    (Right 43, c1, False) -> case evalEpochCached standardEpoch defaultEvalConfig e emptyReifyEnv c1 of
      (Right 43, c2, True) -> cacheSize c1 == 1 && cacheSize c2 == 1
        && cacheLookupEpochTarget standardEpoch "jvm-unknown-java25-ghc" e emptyReifyEnv c1 == Just (CasEntry 43 "jvm-unknown-java25-ghc")
      _other -> False
    _other -> False
  fails ref "epoch-rotation-reeval" $ return $ case evalEpochCached standardEpoch defaultEvalConfig e emptyReifyEnv emptyCache of
    (Right 43, c1, False) -> case evalEpochCached ep2 defaultEvalConfig e emptyReifyEnv c1 of
      (Right 43, c2, False) -> cacheSize c2 == 2
        && cacheLookupEpoch ep2 e emptyReifyEnv c2 == Just (CasEntry 43 "jvm-unknown-java25-ghc")
        && not (matchesEpoch ep2 e emptyReifyEnv (epochSpliceKey standardEpoch e emptyReifyEnv))
      _other -> False
    _other -> False
  fails ref "impure-gate-before-cache" $ return $ case parseExp "unsafePerformIO x" of
    Right imp -> let hand = cacheInsertEpoch standardEpoch imp emptyReifyEnv (CasEntry 99 "jvm-unknown-java25-ghc") emptyCache
                     res = evalEpochCached standardEpoch defaultEvalConfig imp emptyReifyEnv hand
                     proofs2 = proveCrossTargetEpoch standardEpoch defaultEvalConfig imp emptyReifyEnv
                 in isGate (fst3 res) && not (third3 res) && cacheSize (snd3 res) == 1
                      && snd3 res == hand && all (\p -> isGate (xpValue p)) proofs2
                      && all (\p -> xpKey p == epochSpliceKey standardEpoch imp emptyReifyEnv) proofs2
    Left _ -> False
  fails ref "epoch-target-miss" $ return $ case evalEpochCached standardEpoch defaultEvalConfig e emptyReifyEnv emptyCache of
    (Right 43, c1, False) -> cacheLookupEpochTarget ep2 "jvm-unknown-java25-ghc" e emptyReifyEnv c1 == Nothing
      && cacheLookupEpochTarget standardEpoch "clr-unknown-net10-ghc" e emptyReifyEnv c1 == Nothing
      && cacheLookupEpochTarget standardEpoch "  " e emptyReifyEnv c1 == Nothing
    _other -> False
  fails ref "checked-insert-blank" $ return $
    cacheInsertEpochChecked standardEpoch e emptyReifyEnv (CasEntry 1 " ") emptyCache == Left BlankEntryTarget
      && cacheInsertEpochChecked standardEpoch e emptyReifyEnv (CasEntry 1 "\t") emptyCache == Left BlankEntryTarget
  fails ref "fuel-malformed-refuse" $ return $
    let (v, c, h) = evalEpochCached standardEpoch defaultEvalConfig { ecFuel = -1 } e emptyReifyEnv emptyCache
    in v == Left (FuelExhausted (-1)) && not h && cacheSize c == 0
      && cacheHitsAcrossTargets (CasKey "zz" "yy") == (CasKey "zz" "yy", 0, 0)
      && cacheHitsAcrossTargets key == (key, 1, 6)
      && mkEpoch "" "r" "g" == Left EmptyCompilerFingerprint
  n <- readIORef ref
  putStrLn ("W283 SUMMARY " ++ if n == 0 then "ok" else "failures=" ++ show n)
  if n == 0 then return () else error "w283-s10b legs failed"
"""
class SourcePins(unittest.TestCase):
    def test_epoch_binding_shapes(self) -> None:
        x, c, e = XT.read_text(), CAS.read_text(), EV.read_text()
        self.assertIn("proveCrossTargetEpoch", x); self.assertIn("evalEpochCached", x)
        self.assertIn("epochSpliceKey epoch e env", x); self.assertIn("spliceCheckGate cfg e", x)
        self.assertIn("cacheInsertEpochChecked", c); self.assertIn("cacheLookupEpochTarget", c)
        self.assertIn("spliceCheckGate", e); self.assertIn("standardEpoch", x)
        for leg in ("jvm", "ncg", "llvm", "clr", "wasmgc"):
            self.assertIn(f'"{leg}"', x)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        ghc = shutil.which("ghc-9.14") or shutil.which("ghc")
        if not ghc:
            self.skipTest("no GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="w283-s10b-") as tmp:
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
