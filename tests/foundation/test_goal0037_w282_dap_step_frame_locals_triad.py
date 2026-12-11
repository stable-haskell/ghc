#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w282-s7a: DAP step-over/step-out source mapping + frame locals.
Regression: stepping out of (or completing) a callee whose call sits on the
caller's last line advanced the caller to endLine+1, manufacturing a corrupt
frame that refused every later step and ReqVariables inspection. Positive (+):
mid-span step-over/step-out keep exact depth/line mapping, locals resolve
deterministically (byte-identical render + JSON round-trip) before/after
steps, stepBack restores a cascaded completion. Negative (-): blocked/catch
steps and unstopped local inspection refuse session-byte-identical."""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
FILES = [GHCD / n for n in ("GhcdDapEngine.hs", "GhcdDapJson.hs", "DapRuntimeGate.hs")]
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r'''
module Main (main) where
import GhcdDapEngine
import DapRuntimeGate
import GhcdDapJson (Json (..), parseJson, renderJson)
import System.Exit (exitFailure, exitSuccess)
main :: IO ()
main = do rs0 <- sequence cases; gs <- gateCase
          let rs = rs0 ++ gs ++ [("gate-suite", all snd gs)]
          mapM_ (\(n, ok) -> putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ n)) rs
          if all snd rs then exitSuccess else exitFailure
  where
    grand = DapFrame "main" ActiveFrame "Main.main (Main.hs:1:1)" 5 20 (Just "run")
    callerMid = DapFrame "run" ActiveFrame "Main.run (Main.hs:5:1)" 9 20 (Just "strictAdd")
    callerLast = DapFrame "run" ActiveFrame "Main.run (Main.hs:5:1)" 20 20 (Just "strictAdd")
    callee = DapFrame "strictAdd" ActiveFrame "Main.strictAdd (Main.hs:3:1)" 3 10 Nothing
    calleeEnd = DapFrame "strictAdd" ActiveFrame "Main.strictAdd (Main.hs:3:1)" 10 10 Nothing
    catF = DapFrame "handler" CatchFrame "Main.h (Main.hs:2:3)" 2 5 Nothing
    heap = [(11, HThunk "Main.x" 1 2 Nothing), (14, HPrim 42)]
    sess blk frs = withHeap (addThread emptySession 1 (ModelFiber "fib-1" Unmasked blk frs [] [("r0", "Main.x")])) heap
    sLast = sess Nothing [callee, callerLast]; sGrand = sess Nothing [callee, callerLast, grand]
    sMid = sess Nothing [callee, callerMid]; sEnd = sess Nothing [calleeEnd, callerLast]
    sBlk = sess (Just "takeMVar# mv3") [callee, callerMid]; sCat = sess Nothing [catF, callerMid]
    framesOf s = case sessThreads s of [(_t, f)] -> [(frameName fr, frameLine fr, frameCallTarget fr) | fr <- fiberFrames f]; _other -> [("?", -1, Nothing)]
    isE (RespError _) = True; isE _ = False
    varVal n (RespOk (JObj [("variables", JArr vs)])) = case [v | JObj kv <- vs, lookup "name" kv == Just (JStr n), Just (JStr v) <- [lookup "value" kv]] of (v : _) -> v; [] -> ""
    varVal _ _ = ""
    gateCase = do
      g <- newGate sGrand; rO <- runAction g (GStepOut 1); d0 <- sessionDigest g
      rV1 <- runAction g (GVariables 1001); rV2 <- runAction g (GVariables 1001); d1 <- sessionDigest g
      _rP <- runAction g (GPause 1); rN <- runAction g (GNext 1); d2 <- sessionDigest g
      gt <- gateThreads g
      return [ ("gate-stepout-cascades", rO == RespOk (JObj [("stepped", JBool True)]) && gt == [(1, 1)])
             , ("gate-locals-deterministic", rV1 == rV2 && varVal "name" rV1 == "main" && varVal "line" rV1 == "6" && d0 == d1)
             , ("gate-paused-step-refused", rN == RespError "paused thread 1" && d1 == d2) ]
    cases =
      [ return ("regression-stepout-caller-last", framesOf (fst (dispatch sLast (ReqStepOut 1))) == [] && length (sessJournal (fst (dispatch sLast (ReqStepOut 1)))) == 1)
      , return ("regression-next-completes-onto-last", framesOf (fst (dispatch sEnd (ReqNext 1))) == [])
      , return ("regression-cascade-to-grandcaller", framesOf (fst (dispatch sGrand (ReqStepOut 1))) == [("main", 6, Nothing)])
      , return ("regression-no-brick-after-cascade", snd (dispatch (fst (dispatch sLast (ReqStepOut 1))) (ReqNext 1)) == RespOk (JObj [("stepped", JBool False)]) && varVal "name" (snd (dispatch (fst (dispatch sLast (ReqStepOut 1))) (ReqVariables 1001))) == "")
      , return ("plus-midcaller-stepout-depth1", framesOf (fst (dispatch sMid (ReqStepOut 1))) == [("run", 10, Nothing)] && length (sessJournal (fst (dispatch sMid (ReqStepOut 1)))) == 1)
      , return ("plus-stepover-never-pushes", framesOf (fst (dispatch sMid (ReqNext 1))) == [("strictAdd", 4, Nothing), ("run", 9, Just "strictAdd")])
      , return ("plus-stepin-out-roundtrip", let (s1, _) = dispatch (sess Nothing [callerMid]) (ReqStepIn 1); (s2, _) = dispatch s1 (ReqStepOut 1) in framesOf s1 == [("strictAdd", 1, Nothing), ("run", 9, Just "strictAdd")] && framesOf s2 == [("run", 10, Nothing)])
      , return ("plus-locals-deterministic", let r1 = snd (dispatch sMid (ReqVariables 1001)); r2 = snd (dispatch sMid (ReqVariables 1001)) in r1 == r2 && varVal "name" r1 == "strictAdd" && varVal "line" r1 == "3" && varVal "callTarget" r1 == "<none>" && (case r1 of RespOk j -> parseJson (renderJson j) == Right j && renderJson j == renderJson j; RespError _e -> False))
      , return ("plus-locals-after-stepout", let (s1, _) = dispatch sMid (ReqStepOut 1); r1 = snd (dispatch s1 (ReqVariables 1001)); r2 = snd (dispatch s1 (ReqVariables 1001)) in r1 == r2 && varVal "name" r1 == "run" && varVal "line" r1 == "10" && varVal "callTarget" r1 == "<none>")
      , return ("plus-stepback-restores-cascade", let (s1, _) = dispatch sGrand (ReqStepOut 1); (s2, r2) = dispatch s1 ReqStepBack in not (isE r2) && framesOf s2 == [("strictAdd", 3, Nothing), ("run", 20, Just "strictAdd"), ("main", 5, Just "run")])
      , return ("neg-blocked-steps-refused", fst (dispatch sBlk (ReqStepOut 1)) == sBlk && fst (dispatch sBlk (ReqNext 1)) == sBlk && snd (dispatch sBlk (ReqStepOut 1)) == RespError "blocked thread 1: takeMVar# mv3")
      , return ("neg-catch-top-step-refused", fst (dispatch sCat (ReqNext 1)) == sCat && isE (snd (dispatch sCat (ReqStepOut 1))))
      , return ("neg-unstopped-locals-refused", fst (dispatch sBlk (ReqVariables 1001)) == sBlk && isE (snd (dispatch sBlk (ReqVariables 1001))) && isE (snd (dispatch sBlk (ReqScopes 1 1))))
      , return ("neg-unknown-ref-refused", snd (dispatch sMid (ReqVariables 999999)) == RespError "unknown variablesReference 999999" && fst (dispatch sMid (ReqVariables 999999)) == sMid) ]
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
    cg = ROOT / "native-hs/codegen"
    if (cg / "GotInfoLayout.hs").exists(): (farm / "codegen").symlink_to(cg)
    else:
        (farm / "codegen").mkdir()
        got = subprocess.run(["git", "-C", str(ROOT), "show", "HEAD:native-hs/codegen/GotInfoLayout.hs"], capture_output=True, timeout=120)
        assert got.returncode == 0, got.stderr[-1000:]
        (farm / "codegen" / "GotInfoLayout.hs").write_bytes(got.stdout)
    (farm / "cabal.project").write_text("packages: ./dap/ghcd-dap.cabal\nwrite-ghc-environment-files: never\n")
    r = run(["cabal", "build", "--project-dir=" + str(farm), "ghcd-dap:ghcd-dap"])
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
def ghc_build(tmp, src, out):
    objs = tmp / "objs"; objs.mkdir(exist_ok=True)
    cg = ROOT / "native-hs/codegen"
    inc = cg if cg.exists() else tmp / "farm/codegen"
    cmd = ["ghc", *FLAGS, "-outputdir=" + str(objs), "-i" + str(GHCD), "-i" + str(inc), str(src), "-o", str(out)]
    r = run(cmd)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
class DapStepFrameLocalsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w282-s7a-")); (cls.tmp / "empty").mkdir()
        farm_cabal(cls.tmp); (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        ghc_build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        ghc_build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
        ghc_build(cls.tmp, GHCD / "GhcdDapSteppingCheck.hs", cls.tmp / "stepcheck")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_regression_wired(self):
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        self.assertIn("returnToCaller", texts[0]); self.assertIn("Note [DAP stepping semantics]", texts[0])
        self.assertIn("renderJson", texts[1]); self.assertIn("parseJson", texts[1]); self.assertIn("runStep", texts[2])
        for flag in FLAGS[1:]: self.assertIn(flag, (GHCD / "ghcd-dap.cabal").read_text(encoding="utf-8"), flag)
        for t in texts: self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|Thread\.suspend|Thread\.stop|\.suspend\(\)", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_plus_step_mapping_and_locals(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("plus-midcaller-stepout-depth1", "plus-stepover-never-pushes", "plus-stepin-out-roundtrip",
                      "plus-locals-deterministic", "plus-locals-after-stepout", "plus-stepback-restores-cascade", "gate-stepout-cascades"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
        for exe in ("dapcheck", "stepcheck"):
            q = run([str(self.tmp / exe)], poison=str(self.tmp / "empty"))
            self.assertEqual(q.returncode, 0, q.stdout[-1000:])
    def test_negative_stopped_invariants(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("regression-stepout-caller-last", "regression-next-completes-onto-last", "regression-cascade-to-grandcaller",
                      "regression-no-brick-after-cascade", "neg-blocked-steps-refused", "neg-catch-top-step-refused",
                      "neg-unstopped-locals-refused", "neg-unknown-ref-refused", "gate-locals-deterministic", "gate-paused-step-refused"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
if __name__ == "__main__": unittest.main()
