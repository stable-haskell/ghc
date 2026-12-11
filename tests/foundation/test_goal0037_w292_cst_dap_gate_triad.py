#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w292-g06: sequential CST commutation + heap-aware DAP eval gate.
Regression: commutationFailures checked every schedule edit against the
original document (spans refer to the evolving text), and ReqEvaluate used
the session-free evalSafePoint/atSafePoint, so a fiber whose demand head is
blackholed (blockedOn=Nothing, active top frame) evaluated/forced instead
of refusing as blocked. Positive (+): sequential schedules splice and
verify in order; safe fibers still evaluate and step. Negative (-):
corrupt spans clamp deterministically; MVar, empty-stack and catch-topped
evaluations refuse session byte-identical."""
from __future__ import annotations
import hashlib, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
FILES = [GHCD / n for n in ("GreenCst.hs", "GhcdDapEngine.hs", "DapRuntimeGate.hs")]
GHC_PIN = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r'''
module Main (main) where
import GhcdDapEngine
import DapRuntimeGate
import GreenCst (applyEditSchedule, chunkModule, clampEditSpan, commutationFailures,
  docLines, editCommutes, sequentialCommutationFailures, splicedLines, verifyEditCommutation)
import GhcdDapJson (Json (..))
import System.Exit (exitFailure, exitSuccess)
main :: IO ()
main = do rs <- sequence cases; gs <- gateCases
          let allRs = rs ++ gs
          mapM_ (\(n, ok) -> putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ n)) allRs
          if all snd allRs then exitSuccess else exitFailure
  where
    src = "module M where\nf :: Int -> Int\nf x = x + 1\ng :: Int -> Int\ng y = y * 2\n"
    doc = chunkModule [] src
    sched = [(2, 2, ["-- inserted"]), (4, 5, ["f x = x + 10"])]
    expected = ["module M where", "-- inserted", "f :: Int -> Int", "f x = x + 10", "g :: Int -> Int", "g y = y * 2"]
    finalLines = docLines (applyEditSchedule doc sched)
    docCmt = chunkModule [] "module M where\n{- c\nstill\n-}\nf = 1\n"
    act = DapFrame "main" ActiveFrame "Main.main (Main.hs:9:3)" 9 20 (Just "strictAdd")
    cth = DapFrame "handler" CatchFrame "Main.h (Main.hs:5:1)" 5 5 Nothing
    fib blk frs dem = ModelFiber "fib-1" Unmasked blk frs dem []
    heapE = [(11, HThunk "Main.x" 1 2 Nothing), (12, HThunk "Main.y" 0 1 (Just 2)), (14, HPrim 42)]
    sess f = withHeap (addThread emptySession 1 f) heapE
    sSafe = sess (fib Nothing [act] [11]); sBH = sess (fib Nothing [act] [12])
    sMv = sess (fib (Just "takeMVar# mv3") [act] [11]); sEmpty = sess (fib Nothing [] [])
    sCatch = sess (fib Nothing [cth] [11])
    bhMsg = RespError "blocked thread 1: BlackHole #12 (Main.y) owned by Fiber #2"
    ev s force = dispatch s (ReqEvaluate 1 "42" force)
    refAll s msg = all (\r -> dispatch s r == (s, RespError msg)) [ReqNext 1, ReqStepIn 1, ReqStepOut 1, ReqStepDemand 1]
    cases =
      [ return ("regression-seq-splice", finalLines == expected)
      , return ("regression-seq-verify", verifyEditCommutation doc sched && commutationFailures doc sched == [] && sequentialCommutationFailures doc sched == [])
      , return ("regression-seq-not-independent", splicedLines doc 4 5 ["f x = x + 10"] /= expected && finalLines !! 4 == "g :: Int -> Int")
      , return ("regression-eval-blackhole-refused", ev sBH False == (sBH, bhMsg) && ev sBH True == (sBH, bhMsg) && evalSafePointIn sBH 1 (fib Nothing [act] [12]) == Just "blocked thread 1: BlackHole #12 (Main.y) owned by Fiber #2")
      , return ("plus-single-edits-commute", editCommutes doc 3 4 ["f x = x + 2"] && editCommutes doc 6 6 ["h = 3"] && editCommutes docCmt 3 4 ["changed"])
      , return ("plus-eval-safe-value", ev sSafe False == (sSafe, RespOk (JObj [("result", JStr "42"), ("type", JStr "value")])) && evalSafePointIn sSafe 1 (fib Nothing [act] [11]) == Nothing)
      , return ("plus-safe-step-still-ok", snd (dispatch sSafe (ReqNext 1)) == RespOk (JObj [("stepped", JBool True)]) && refAll sBH "blocked thread 1: BlackHole #12 (Main.y) owned by Fiber #2")
      , return ("plus-clamp-deterministic", clampEditSpan 5 9 2 == (2, 6) && clampEditSpan 5 (-4) 99 == (1, 6) && splicedLines doc 9 2 ["--x"] == splicedLines doc 2 6 ["--x"])
      , return ("neg-corrupt-span-commutes", editCommutes doc 9 2 ["--x"] && editCommutes doc (-3) 99 ["module M where"] && clampEditSpan 5 9 2 == clampEditSpan 5 9 2)
      , return ("neg-eval-mvar-refused", ev sMv False == (sMv, RespError "blocked thread 1: takeMVar# mv3") && ev sMv True == ev sMv False)
      , return ("neg-eval-empty-and-catch-refused", ev sEmpty False == (sEmpty, RespError "not at safe point: empty stack thread 1") && ev sCatch False == (sCatch, RespError "not at safe point: CatchFrame frame handler")) ]
    gateCases = do
      gB <- newGate sBH; rSh <- runAction gB (GEvalShadow 1 "42"); rFo <- runAction gB (GEvalForce 1 "42")
      dB0 <- sessionDigest gB; rPc <- runAction gB (GPauseCond 1 "42"); dB1 <- sessionDigest gB
      gS <- newGate sSafe; rEv <- runAction gS (GEvalShadow 1 "42"); rNx <- runAction gS (GNext 1)
      return [ ("gate-eval-blackhole-refused", rSh == bhMsg && rFo == bhMsg && rPc == RespOk (JBool False) && dB0 == dB1)
             , ("gate-eval-safe-ok", rEv == RespOk (JObj [("result", JStr "42"), ("type", JStr "value")]) && rNx == RespOk (JObj [("stepped", JBool True)])) ]
'''
JAVA_SRC = r'''
import java.security.MessageDigest;
public class Sha256 {
  public static void main(String[] args) throws Exception {
    byte[] d = MessageDigest.getInstance("SHA-256").digest(System.in.readAllBytes());
    StringBuilder sb = new StringBuilder();
    for (byte b : d) sb.append(String.format("%02x", b));
    System.out.println(sb);
  }
}
'''
EXPECTED_LINES = ["module M where", "-- inserted", "f :: Int -> Int", "f x = x + 10", "g :: Int -> Int", "g y = y * 2"]
def ghc_bin():
    return GHC_PIN if Path(GHC_PIN).exists() else (shutil.which("ghc") or "")
def build(tmp, src, out):
    objs = tmp / ("objs-" + out.name)
    cmd = [ghc_bin(), *FLAGS, "-package", "containers", "-package", "bytestring", "-package", "time",
           "-outputdir=" + str(objs), "-i" + str(GHCD), "-i" + str(ROOT / "native-hs/codegen"),
           str(src), "-o", str(out)]
    r = subprocess.run(cmd, capture_output=True, timeout=1200)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
class CstDapGateTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not ghc_bin(): raise unittest.SkipTest("needs pinned ghc")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w292-g06-"))
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def run_probe(self):
        r = subprocess.run([str(self.tmp / "probe")], capture_output=True, timeout=300)
        self.assertEqual(r.returncode, 0, r.stdout.decode("utf-8", "replace"))
        return r.stdout
    def test_regression_sequential_and_eval(self):
        out = self.run_probe()
        for label in ("regression-seq-splice", "regression-seq-verify", "regression-seq-not-independent", "regression-eval-blackhole-refused"):
            self.assertIn(("[PASS] " + label).encode(), out, label)
    def test_plus_positive_paths(self):
        out = self.run_probe()
        for label in ("plus-single-edits-commute", "plus-eval-safe-value", "plus-safe-step-still-ok", "plus-clamp-deterministic", "gate-eval-safe-ok"):
            self.assertIn(("[PASS] " + label).encode(), out, label)
        q = subprocess.run([str(self.tmp / "dapcheck")], capture_output=True, timeout=300)
        self.assertEqual(q.returncode, 0, q.stdout[-1000:])
    def test_negative_fail_closed(self):
        out = self.run_probe()
        for label in ("neg-corrupt-span-commutes", "neg-eval-mvar-refused", "neg-eval-empty-and-catch-refused", "gate-eval-blackhole-refused"):
            self.assertIn(("[PASS] " + label).encode(), out, label)
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        for needle, idx in (("applyEditSchedule", 0), ("sequentialCommutationFailures", 0), ("evalSafePointIn", 1), ("atSafePointIn s tid live", 2)):
            self.assertIn(needle, texts[idx], needle)
        for flag in FLAGS[1:]:
            self.assertIn(flag, (GHCD / "ghcd-dap.cabal").read_text(encoding="utf-8"), flag)
            self.assertIn(flag, (GHCD / "ghcd-cst.cabal").read_text(encoding="utf-8"), flag)
        for t in texts:
            self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|Thread\.suspend|Thread\.stop|\.suspend\(\)", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
    def test_java_sha_oracle(self):
        src = self.tmp / "Sha256.java"; src.write_text(JAVA_SRC, encoding="utf-8")
        javac_pin = next((str(p) for p in sorted(Path("/nix/store").glob("*temurin-bin-25*/bin/javac"))), "")
        classes = cached_javac([src], javac_bin=javac_pin or None)
        java = (str(Path(javac_pin).parent / "java") if javac_pin else "") or shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
        payload = ("\n".join(EXPECTED_LINES) + "\n").encode()
        r = subprocess.run([java, "-cp", str(classes), "Sha256"], input=payload, capture_output=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr[-500:])
        self.assertEqual(r.stdout.decode().strip(), hashlib.sha256(payload).hexdigest())
if __name__ == "__main__": unittest.main()
