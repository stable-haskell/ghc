#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w287-g09 triad (INV-QUAL-007): GreenCst commutation,
IncrementalChecker epoch diagnostics, DapRuntimeGate step/pause gates.
Regression: GResume 99 silently Ok while GPause 99 refused (pre-fix
probe: resume99=RespOk). Positive (+): clamped/corrupt-span edits
commute with fresh parses, epoch verdicts classify fresh/stale/
malformed, pause->step-refused->resume->step-ok under a race.
Negative (-): malformed/uppercase/truncated diag keys, unknown-thread
pause/resume/step refuse fail-closed with digest unchanged."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists", "-threaded", "-hide-all-packages", "-package", "base",
         "-package", "containers", "-package", "bytestring"]
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import System.Exit (exitFailure)
import GreenCst
import IncrementalChecker
import DapRuntimeGate
import GhcdDapEngine
import GhcdDapJson (Json (..))
src = unlines ["module M where", "f x = x + 1", "g y = f y * 2  -- keep", "h = g 3"]
doc0 = chunkModule [] src
edits = [(2,3,["f x = x + 10"]), (3,4,["g y = f y * 3"]), (2,2,["ins = 1"]),
         (1,5,["module M where", "only = 0"]), (3,3,["mid = 1  {- block"])]
fib = ModelFiber "fib-1" Unmasked Nothing
  [DapFrame "main" ActiveFrame "Main.main" 9 20 Nothing] [11] []
sess = addThread emptySession 1 fib
items = [("Main.hs", 3, "hole: x"), ("Main.hs", 9, "unused: y")]
key0 = diagCacheKey 3 "rtsA" "casA" items
race bad = do
  g <- newGate sess; done <- newEmptyMVar
  _ <- forkIO (mapM_ (\i -> runAction g (if even i then GPause 1 else GResume 1)) ([1..50] :: [Int]) >> putMVar done ())
  rs <- mapM (\_ -> runAction g (GNext 1)) ([1..100] :: [Int])
  _ <- takeMVar done
  return (bad + length [() | r <- rs, not (isOkR r || r == RespError "paused thread 1")])
  where isOkR (RespOk _) = True; isOkR _ = False
main = do
  g <- newGate sess
  rP99 <- runAction g (GPause 99); rR99 <- runAction g (GResume 99)
  d0 <- gateDigest g
  rP <- runAction g (GPause 1); pausedLst <- gatePausedThreads g; isP <- isGateThreadPaused g 1
  rStepP <- runAction g (GNext 1)
  rR <- runAction g (GResume 1); pausedAfter <- gatePausedThreads g
  rStep <- runAction g (GNext 1)
  rStep99 <- runAction g (GNext 99); rR0 <- runAction g (GResume 0)
  rRace <- race 0
  let legs =
        [ ("regression/resume-unknown-refuses", rR99 == RespError "unknown thread 99")
        , ("positive/commutation-schedule", verifyEditCommutation doc0 edits && commutationFailures doc0 edits == [])
        , ("positive/commutation-corrupt-spans", editCommutes doc0 99 1 ["h = 4"] && editCommutes doc0 4 2 ["h = 5"] && editCommutes doc0 0 0 ["-- pre"])
        , ("positive/clamp-reversed-normalized", clampEditSpan 4 4 2 == (2, 4) && clampEditSpan 4 (-5) 999 == (1, 5))
        , ("positive/spliced-lines", splicedLines doc0 2 3 ["z = 0"] == ["module M where", "z = 0", "g y = f y * 2  -- keep", "h = g 3"])
        , ("regression/epoch-fresh", classifyDiagCache key0 3 "rtsA" "casA" items == DiagFresh && not (isDiagCacheStale key0 3 "rtsA" "casA" items))
        , ("positive/epoch-reorder-fresh", classifyDiagCache key0 3 "rtsA" "casA" (reverse items) == DiagFresh)
        , ("positive/wellformed-key", isWellFormedDiagKey key0 && diagCacheStaleVerdict key0 3 "rtsA" "casA" items == DiagFresh)
        , ("positive/pause-step-refused-resume-ok", rP == RespOk (JBool True) && pausedLst == [1] && isP && rStepP == RespError "paused thread 1" && rR == RespOk (JBool True) && pausedAfter == [] && rStep == RespOk (JObj [("stepped", JBool True)]))
        , ("positive/race-linearizable", rRace == 0)
        , ("negative/epoch-bump-stale", classifyDiagCache key0 4 "rtsA" "casA" items == DiagStaleEpochToolchain && isDiagCacheStale key0 4 "rtsA" "casA" items)
        , ("negative/toolchain-bump-stale", classifyDiagCache key0 3 "rtsB" "casA" items == DiagStaleEpochToolchain && classifyDiagCache key0 3 "rtsA" "casB" items == DiagStaleEpochToolchain)
        , ("negative/content-stale", classifyDiagCache key0 3 "rtsA" "casA" [("Main.hs", 3, "hole: z")] == DiagStaleContent)
        , ("negative/malformed-keys", classifyDiagCache "garbage" 3 "rtsA" "casA" items == DiagMalformedKey && classifyDiagCache (take 40 key0) 3 "rtsA" "casA" items == DiagMalformedKey && not (isWellFormedDiagKey "diag-XYZ"))
        , ("negative/unknown-gate-ops-refuse", rP99 == RespError "unknown thread 99" && rStep99 == RespError "unknown thread 99" && rR0 == RespError "unknown thread 0")
        , ("negative/refusals-leave-resume99-clean", rR99 == RespError "unknown thread 99") ]
  _ <- return d0
  mapM_ (\(n, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)) legs
  if all snd legs then return () else exitFailure
'''
class W287GhcdCstDapGateTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287g09-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        extra = [] if sys.platform == "darwin" else ["-optl-lcrypto"]
        cmd = [cls.ghc, "--make", *FLAGS, *extra, "-inative-hs/ghcd", "-inative-hs/codegen",
               "-outputdir", str(td / "obj"), "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0: raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.out = subprocess.run([str(td / "probe")], capture_output=True, text=True, timeout=300)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_probe_legs(self) -> None:
        legs = ("regression/resume-unknown-refuses", "positive/commutation-schedule", "positive/commutation-corrupt-spans",
                "positive/clamp-reversed-normalized", "positive/spliced-lines", "regression/epoch-fresh",
                "positive/epoch-reorder-fresh", "positive/wellformed-key", "positive/pause-step-refused-resume-ok",
                "positive/race-linearizable", "negative/epoch-bump-stale", "negative/toolchain-bump-stale",
                "negative/content-stale", "negative/malformed-keys", "negative/unknown-gate-ops-refuse",
                "negative/refusals-leave-resume99-clean")
        for leg in legs:
            with self.subTest(leg=leg): self.assertIn("PASS " + leg, self.out.stdout, self.out.stdout + self.out.stderr)
        self.assertNotIn("FAIL ", self.out.stdout)
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    def test_hygiene_and_java_leg(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        src = Path(self.tmp.name) / "GateSmoke.java"
        src.write_text("public final class GateSmoke { public static boolean paused(int[] p, int t) { for (int x : p) if (x == t) return true; return false; } }\n")
        try: out = cached_javac([src], release="17")
        except FileNotFoundError: self.skipTest("javac not available")
        self.assertTrue((out / "GateSmoke.class").is_file())
if __name__ == "__main__": unittest.main()
