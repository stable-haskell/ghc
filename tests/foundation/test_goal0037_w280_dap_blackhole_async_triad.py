#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s7d: DAP safe-point stepping surfaces blocked waits.
Regression: stepSafePoint read only fiberBlockedOn, so a fiber whose demand
chain head is a BlackHole (blockedOn=Nothing) stepped/forced instead of
refusing with the wait reason. Positive (+): safe fibers step+journal,
MVar/blackhole waits surface structured in HsXStack/TSO/gate, pauses refuse.
Negative (-): every step/stepDemand on MVar, blackhole (other/self), and
unknown reasons refuses session-byte-identical; no Thread suspension API."""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
FILES = [GHCD / n for n in ("GhcdDapEngine.hs", "DapRuntimeGate.hs")]
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r'''
module Main (main) where
import GhcdDapEngine
import DapRuntimeGate
import GhcdDapJson (Json (..))
import System.Exit (exitFailure, exitSuccess)
main :: IO ()
main = do rs0 <- sequence cases; gs <- gateCase
          let rs = rs0 ++ gs ++ [("gate-suite", all snd gs)]
          mapM_ (\(n, ok) -> putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ n)) rs
          if all snd rs then exitSuccess else exitFailure
  where
    act = DapFrame "main" ActiveFrame "Main.main (Main.hs:9:3)" 9 20 (Just "strictAdd")
    thkF = DapFrame "force y" ThunkUpdateFrame "Main.y (Main.hs:3:5)" 3 3 Nothing
    heapE k = [(11, HThunk "Main.x" 1 2 Nothing), (12, HThunk "Main.y" 0 1 (Just k)), (13, HCon "Main.Cons" [11])]
    sess blk frs dem k = withHeap (addThread emptySession 1 (ModelFiber "fib-1" Unmasked blk frs dem [])) (heapE k)
    sSafe = sess Nothing [act] [11] 2; sMv = sess (Just "takeMVar# mv3") [act] [11] 2
    sBH = sess Nothing [act, thkF] [12] 2; sBHself = sess Nothing [act] [12] 1
    sGen = sess (Just "STM retry") [act] [11] 2
    steps = [ReqStepIn 1, ReqNext 1, ReqStepOut 1, ReqStepDemand 1]
    ref s r = let (s', resp) = dispatch s r in (s', resp)
    refAll s msg = all (\r -> ref s r == (s, RespError msg)) steps
    jsonFld k (Just (JObj fs)) = lookup k fs; jsonFld _ _ = Nothing
    kindOf s = case jsonFld "waitReason" (hsXStackJson s 1) of Just (JObj fs) -> lookup "kind" fs; _ -> Nothing
    safeOf s = jsonFld "atSafePoint" (hsXStackJson s 1)
    fibOf s = case sessThreads s of [(_t, f)] -> f; _other -> ModelFiber "?" Unmasked Nothing [] [] []
    gateCase = do
      g <- newGate sBH; d0 <- sessionDigest g; rN <- runAction g (GNext 1); wr <- gateWaitReason g 1
      rD <- runAction g (GStepDemand 1); pC <- runAction g (GPauseCond 1 "Main.Cons"); d1 <- sessionDigest g
      gS <- newGate sSafe; wrS <- gateWaitReason gS 1; rS <- runAction gS (GNext 1)
      gM <- newGate sMv; wrM <- gateWaitReason gM 1; rM <- runAction gM (GStepIn 1)
      return [ ("gate-blackhole-step-refused", rN == RespError "blocked thread 1: BlackHole #12 (Main.y) owned by Fiber #2" && rD == rN && d0 == d1)
             , ("gate-waitreason-surfaced", wr == Just (WaitBlackHole 12 "Main.y" 2) && wrM == Just (WaitMVar "takeMVar# mv3") && wrS == Nothing)
             , ("gate-condpause-blackhole-nopause", pC == RespOk (JBool False) && d0 == d1)
             , ("gate-safe-step-ok", wrS == Nothing && rS == RespOk (JObj [("stepped", JBool True)]))
             , ("gate-mvar-step-refused", rM == RespError "blocked thread 1: takeMVar# mv3") ]
    cases =
      [ return ("regression-blackhole-next-refused", refAll sBH "blocked thread 1: BlackHole #12 (Main.y) owned by Fiber #2")
      , return ("regression-blackhole-nojournal", null (sessJournal (fst (ref sBH (ReqNext 1)))) && snd (dispatch (fst (ref sBH (ReqNext 1))) ReqStepBack) == RespError "empty journal: nothing to step back to")
      , return ("plus-safe-steps", all (\r -> snd (ref sSafe r) == RespOk (JObj [("stepped", JBool True)])) [ReqNext 1, ReqStepIn 1] && length (sessJournal (fst (ref sSafe (ReqNext 1)))) == 1)
      , return ("plus-safe-waitnone", waitReasonOf sSafe 1 (fibOf sSafe) == Nothing && kindOf sSafe == Nothing && safeOf sSafe == Just (JBool True))
      , return ("plus-blackhole-waitkind", waitReasonOf sBH 1 (fibOf sBH) == Just (WaitBlackHole 12 "Main.y" 2) && kindOf sBH == Just (JStr "blackhole") && safeOf sBH == Just (JBool False))
      , return ("plus-mvar-waitkind", kindOf sMv == Just (JStr "mvar") && jsonFld "blockedOn" (Just (case snd (dispatch sMv (ReqTsoState 1)) of RespOk j -> j; RespError _e -> JNull)) == Just (JStr "takeMVar# mv3") && (case jsonFld "waitReason" (Just (case snd (dispatch sMv (ReqTsoState 1)) of RespOk j -> j; RespError _e -> JNull)) of Just (JObj fs) -> lookup "kind" fs; _ -> Nothing) == Just (JStr "mvar"))
      , return ("neg-mvar-all-steps-refused", refAll sMv "blocked thread 1: takeMVar# mv3")
      , return ("neg-blackhole-self-refused", refAll sBHself "blocked thread 1: BlackHole #12 (Main.y) owned by Fiber #1")
      , return ("neg-generic-blocked-refused", refAll sGen "blocked thread 1: STM retry" && kindOf sGen == Just (JStr "blocked"))
      , return ("neg-no-unsafe-suspension", not dapUsesUnsafeThreadSuspension && waitReasonText (WaitMVar "takeMVar# mv3") == "takeMVar# mv3") ]
'''
def env(poison=None):
    e = dict(os.environ); e["PATH"] = poison or (FAST + e.get("PATH", "")); e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e
def run(cmd, poison=None, timeout=1200):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, env=env(poison))
def farm_cabal(tmp):
    farm = tmp / "farm"; d = farm / "dap"; d.mkdir(parents=True)
    for s in GHCD.glob("*.hs"): (d / s.name).symlink_to(s)
    lines = [l for l in (GHCD / "ghcd-dap.cabal").read_text().splitlines() if not l.startswith("cabal-version:")]
    needle = "    , GhcdMcpTypes\n"
    (d / "ghcd-dap.cabal").write_text("cabal-version: 2.4\n" + "\n".join(lines).replace(needle, needle + "    , GotInfoLayout\n", 1) + "\n")
    (farm / "codegen").symlink_to(ROOT / "native-hs/codegen")
    (farm / "cabal.project").write_text("packages: ./dap/ghcd-dap.cabal\nwrite-ghc-environment-files: never\n")
    r = run(["cabal", "build", "--project-dir=" + str(farm), "ghcd-dap:ghcd-dap"])
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
def ghc_build(tmp, src, out):
    objs = tmp / "objs"; objs.mkdir(exist_ok=True)
    cmd = ["ghc", *FLAGS, "-outputdir=" + str(objs), "-i" + str(GHCD), "-i" + str(ROOT / "native-hs/codegen"), str(src), "-o", str(out)]
    r = run(cmd); assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
class DapBlackholeAsyncTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w280-s7d-")); (cls.tmp / "empty").mkdir()
        farm_cabal(cls.tmp); (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        ghc_build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        ghc_build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_regression_wired(self):
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        for needle in ("WaitBlackHole", "waitReasonOf", "Note [DAP blocked fiber wait reasons]"):
            self.assertIn(needle, texts[0])
        self.assertIn("gateWaitReason", texts[1]); self.assertIn("atSafePoint tid live", texts[1]); self.assertIn("atSafePointIn", texts[0])
        for flag in FLAGS[1:]: self.assertIn(flag, (GHCD / "ghcd-dap.cabal").read_text(encoding="utf-8"), flag)
        for t in texts:
            self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|Thread\.suspend|Thread\.stop|\.suspend\(\)", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_plus_safe_and_surfaced(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("plus-safe-steps", "plus-blackhole-waitkind", "gate-waitreason-surfaced", "gate-safe-step-ok"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
        q = run([str(self.tmp / "dapcheck")], poison=str(self.tmp / "empty"))
        self.assertEqual(q.returncode, 0, q.stdout[-1000:])
    def test_negative_blocked_waits_refuse(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("regression-blackhole-next-refused", "regression-blackhole-nojournal", "neg-mvar-all-steps-refused",
                      "neg-blackhole-self-refused", "neg-generic-blocked-refused", "neg-no-unsafe-suspension",
                      "gate-blackhole-step-refused", "gate-condpause-blackhole-nopause", "gate-mvar-step-refused"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
if __name__ == "__main__": unittest.main()
