#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w278-s7d: DAP shadow watch evaluation over suspended closures.
Regression: ReqEvaluate/GPauseCond evaluated watches at catch/blocked/empty/
corrupt/thunk-update frames with no safe-point gate (effect watches logged,
value watches paused unsteppable threads); gate digest omitted the effects
log, so shadow isolation was unobservable. Positive (+): safe-point watches
peek unchanged, effect fences at engine only, stepOut re-gates to new top.
Negative (-): unsafe shapes refuse byte-identical. Farm adds GotInfoLayout."""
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
import Data.List (isInfixOf)
import GhcdDapJson (Json (..))
import System.Exit (exitFailure, exitSuccess)
main :: IO ()
main = do rs0 <- sequence cases; gs <- gateCase
          let rs = rs0 ++ gs ++ [("gate-suite", all snd gs)]
          mapM_ (\(n, ok) -> putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ n)) rs
          if all snd rs then exitSuccess else exitFailure
  where
    act = DapFrame "main" ActiveFrame "Main.main (Main.hs:9:3)" 9 20 (Just "strictAdd")
    cat = DapFrame "handler" CatchFrame "Main.h (Main.hs:2:3)" 2 5 Nothing
    thkF = DapFrame "force x" ThunkUpdateFrame "Main.x (Main.hs:2:5)" 2 2 Nothing
    badL = DapFrame "bad" ActiveFrame "Main.bad (Main.hs:9:3)" 99 3 Nothing
    heap = [(11, HThunk "Main.x" 1 2 Nothing), (12, HThunk "Main.y" 0 1 (Just 1)), (13, HCon "Main.Cons" [11])]
    sess blk frs = withHeap (addThread emptySession 1 (ModelFiber "fib-1" Unmasked blk frs [11] [("r0", "Main.x")])) heap
    sAct = sess Nothing [act]; sCat = sess Nothing [cat]; sBlk = sess (Just "MVar") [act]
    sEmp = sess Nothing []; sBad = sess Nothing [badL]; sThk = sess Nothing [thkF]
    sUnw = fst (dispatch (sess Nothing [act, cat]) (ReqStepOut 1))
    sOut = fst (dispatch sAct (ReqStepOut 1))
    unsafe = [sCat, sBlk, sEmp, sBad, sThk]
    isE (RespError _) = True; isE _ = False
    fld k (RespOk (JObj fs)) = lookup k fs; fld _ _ = Nothing
    typ r = fld "type" r
    ev s e f = dispatch s (ReqEvaluate 1 e f)
    refU s e f = let (s', r) = ev s e f in s' == s && isE r
    hx = hsXStackJson
    safeAt s = case hx s 1 of Just (JObj fs) -> lookup "atSafePoint" fs == Just (JBool True); _ -> False
    depthOf s = case hx s 1 of Just (JObj fs) -> lookup "depth" fs; _ -> Nothing
    gateCase = do
      g <- newGate sAct; d0 <- sessionDigest g
      rV <- runAction g (GEvalShadow 1 "Main.Cons"); rT <- runAction g (GEvalShadow 1 "Main.x")
      rE <- runAction g (GEvalShadow 1 "writeMutVar# mv 1"); d1 <- sessionDigest g
      rP <- runAction g (GPauseCond 1 "Main.Cons"); gd <- gateDigest g
      g2 <- newGate sCat; d2 <- gateDigest g2
      pC <- runAction g2 (GPauseCond 1 "Main.Cons"); eC <- runAction g2 (GEvalShadow 1 "writeMutVar# mv 1")
      d3 <- gateDigest g2
      gB <- newGate sBlk; pB <- runAction gB (GPauseCond 1 "Main.Cons")
      gE <- newGate sEmp; pE <- runAction gE (GPauseCond 1 "Main.Cons")
      gU <- newGate (sess Nothing [act, cat]); _ <- runAction gU (GStepOut 1)
      rUx <- runAction gU (GHsXStack 1); dU0 <- sessionDigest gU
      rUe <- runAction gU (GEvalShadow 1 "Main.Cons"); dU1 <- sessionDigest gU
      rUnk <- runAction g (GEvalShadow 99 "Main.Cons"); d4 <- sessionDigest g
      return [ ("gate-shadow-value-isolated", typ rV == Just (JStr "value"))
             , ("gate-shadow-thunk-isolated", typ rT == Just (JStr "thunk") && d0 == d1)
             , ("gate-shadow-effect-discarded", typ rE == Just (JStr "fence") && d0 == d1)
             , ("gate-pausecond-safe-value-pauses", rP == RespOk (JBool True) && "paused=[1]" `isInfixOf` gd)
             , ("gate-pausecond-catch-nopause", pC == RespOk (JBool False) && d2 == d3)
             , ("gate-shadow-catch-effect-refused", isE eC && d2 == d3)
             , ("gate-pausecond-blocked-nopause", pB == RespOk (JBool False))
             , ("gate-pausecond-empty-nopause", pE == RespOk (JBool False))
             , ("gate-unwind-hsxstack-unsafe", fld "depth" rUx == Just (JNum 1) && fld "atSafePoint" rUx == Just (JBool False))
             , ("gate-unwind-shadow-refused", isE rUe && dU0 == dU1)
             , ("gate-shadow-unknown-refused", isE rUnk && d1 == d4) ]
    cases =
      [ return ("safe-thunk-peek-unchanged", ev sAct "Main.x" False == (sAct, RespOk (JObj [("result", JStr "<thunk: Main.x +env(1W,2R)>"), ("type", JStr "thunk")])))
      , return ("safe-value-unchanged", typ (snd (ev sAct "Main.Cons" False)) == Just (JStr "value") && fst (ev sAct "Main.Cons" False) == sAct)
      , return ("safe-blackhole-peek", typ (snd (ev sAct "Main.y" False)) == Just (JStr "thunk") && fst (ev sAct "Main.y" False) == sAct)
      , return ("safe-force-blackhole", typ (snd (ev sAct "Main.y" True)) == Just (JStr "forced") && fst (ev sAct "Main.y" True) == sAct)
      , return ("safe-effect-fence-logged-engine", typ (snd (ev sAct "writeMutVar# mv 1" False)) == Just (JStr "fence") && sessEffects (fst (ev sAct "writeMutVar# mv 1" False)) == ["writeMutVar# mv 1 :: writeMutVar#"])
      , return ("safe-unknown-refused", refU sAct "Nope.nope" False)
      , return ("safe-control-hsxstack", safeAt sAct && depthOf sAct == Just (JNum 1))
      , return ("unsafe-thunk-refused", all (\s -> refU s "Main.x" False) unsafe)
      , return ("unsafe-value-refused", all (\s -> refU s "Main.Cons" False) unsafe)
      , return ("unsafe-effect-refused-nolog", all (\s -> refU s "writeMutVar# mv 1" False && null (sessEffects (fst (ev s "writeMutVar# mv 1" False)))) unsafe)
      , return ("unsafe-force-refused", all (\s -> refU s "Main.y" True) unsafe)
      , return ("unwind-to-catch-refused", refU sUnw "Main.Cons" False && not (safeAt sUnw) && depthOf sUnw == Just (JNum 1))
      , return ("unwind-to-empty-refused", refU sOut "Main.x" False && depthOf sOut == Just (JNum 0) && not (safeAt sOut)) ]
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
class DapShadowEvalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w278-s7d-")); (cls.tmp / "empty").mkdir()
        farm_cabal(cls.tmp); (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        ghc_build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        ghc_build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_regression_wired(self):
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        for needle in ("evalSafePoint", "Note [Shadow watch safe points]", "atSafePoint"):
            self.assertIn(needle, texts[0])
        self.assertIn("sessEffects s", texts[1]); self.assertIn("atSafePoint tid live", texts[1])
        for flag in FLAGS[1:]: self.assertIn(flag, (GHCD / "ghcd-dap.cabal").read_text(encoding="utf-8"), flag)
        for t in texts: self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|python", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_plus_safe_shadow_isolation(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("safe-thunk-peek-unchanged", "safe-value-unchanged", "gate-shadow-effect-discarded", "gate-pausecond-safe-value-pauses", "gate-suite", "safe-control-hsxstack"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
        q = run([str(self.tmp / "dapcheck")], poison=str(self.tmp / "empty"))
        self.assertEqual(q.returncode, 0, q.stdout[-1000:])
    def test_negative_unsafe_and_unwound_refuse(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("unsafe-thunk-refused", "unsafe-value-refused", "unsafe-effect-refused-nolog",
                      "unsafe-force-refused", "unwind-to-catch-refused", "unwind-to-empty-refused",
                      "gate-pausecond-catch-nopause", "gate-shadow-catch-effect-refused",
                      "gate-unwind-shadow-refused", "gate-shadow-unknown-refused"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
if __name__ == "__main__": unittest.main()
