#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s5d: DAP safe-point conditional breakpoints + HsXStack triad.
Regression: value/hit-only conditions paused at catch/blocked frames (no safe
point), ReqCheckCond accepted an empty source, and no explicit HsXStack frame
inspection existed. Positive (+): ReqHsXStack/GHsXStack render the explicit
stack read-only; value/hit gates pause only at a safe point; thunk never does.
Negative (-): unknown/0/negative/huge threads, bad lines, empty sources,
empty/corrupt stacks and over-long GPauseCond refuse or no-pause untouched,
without the writer lock (poisoned PATH at probe runtime). Cabal farm copy in
/tmp only adds the pre-existing missing GotInfoLayout home module."""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
FILES = [GHCD / n for n in ("GhcdDapEngine.hs", "DapRuntimeGate.hs")]
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
        "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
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
    badL = DapFrame "bad" ActiveFrame "Main.bad (Main.hs:9:3)" 99 3 Nothing
    heap = [(11, HThunk "Main.x" 1 2 Nothing), (13, HCon "Main.Cons" [11])]
    sess blk frs = withHeap (addThread emptySession 1 (ModelFiber "fib-1" Unmasked blk frs [11] [("r0", "Main.x")])) heap
    sAct = sess Nothing [act]; sCat = sess Nothing [cat]; sBlk = sess (Just "MVar") [act]
    sEmp = sess Nothing []; sBad = sess Nothing [badL]
    isE (RespError _) = True; isE _ = False
    isOk (RespOk _) = True; isOk _ = False
    fld k (RespOk (JObj fs)) = lookup k fs; fld _ _ = Nothing
    pT r = fld "paused" r == Just (JBool True); pF r = fld "paused" r == Just (JBool False)
    setV s = fst (dispatch s (ReqSetCondBp "Main.hs" 9 "Main.Cons" Nothing))
    setHit = fst (dispatch sAct (ReqSetCondBp "Main.hs" 9 "" (Just 2)))
    setThk = fst (dispatch sAct (ReqSetCondBp "Main.hs" 9 "Main.x" Nothing))
    hx s t = snd (dispatch s (ReqHsXStack t)); cc s f l = snd (dispatch s (ReqCheckCond 1 f l))
    gateCase = do
      g <- newGate sAct; _ <- runAction g (GSetCondBp "Main.hs" 9 "Main.Cons")
      hitV <- runAction g (GHitCondBp 1 "Main.hs" 9); hx1 <- runAction g (GHsXStack 1)
      hxBad <- runAction g (GHsXStack 0); lng <- runAction g (GPauseCond 1 (replicate 2000 'x'))
      eHit <- runAction g (GHitCondBp 1 "" 9)
      g2 <- newGate sCat; _ <- runAction g2 (GSetCondBp "Main.hs" 9 "Main.Cons")
      hitCat <- runAction g2 (GHitCondBp 1 "Main.hs" 9); d2 <- gateDigest g2
      return [ ("gate-value-pauses", hitV == RespOk (JBool True))
             , ("gate-hsxstack-ok", fld "depth" hx1 == Just (JNum 1) && isOk hx1)
             , ("gate-hsxstack-zero-refused", isE hxBad)
             , ("gate-overlong-pausecond-refused", isE lng)
             , ("gate-empty-source-refused", eHit == RespError "missing source")
             , ("gate-hit-catch-nopause", hitCat == RespOk (JBool False) && "paused=[]" `isInfixOf` d2) ]
    cases =
      [ return ("hsxstack-live", fld "depth" (hx sAct 1) == Just (JNum 1) && fld "atSafePoint" (hx sAct 1) == Just (JBool True))
      , return ("hsxstack-names", "main" `isInfixOf` show (hx sAct 1))
      , return ("hsxstack-catch-unsafe", fld "atSafePoint" (hx sCat 1) == Just (JBool False))
      , return ("hsxstack-badline-unsafe", fld "atSafePoint" (hx sBad 1) == Just (JBool False))
      , return ("hsxstack-empty-ok", fld "depth" (hx sEmp 1) == Just (JNum 0) && fld "atSafePoint" (hx sEmp 1) == Just (JBool False))
      , return ("hsxstack-unknown-refused", isE (hx sAct 99) && fst (dispatch sAct (ReqHsXStack 99)) == sAct)
      , return ("hsxstack-zero-refused", isE (hx sAct 0))
      , return ("hsxstack-negative-refused", isE (hx sAct (-3)))
      , return ("hsxstack-huge-refused", isE (hx sAct 999999999999))
      , return ("cond-value-safe-pauses", pT (cc (setV sAct) "Main.hs" 9))
      , return ("cond-hitonly-safe-pauses", pT (cc setHit "Main.hs" 9))
      , return ("cond-thunk-nopause", pF (cc setThk "Main.hs" 9) && fst (dispatch setThk (ReqCheckCond 1 "Main.hs" 9)) == setThk)
      , return ("cond-nogate-nopause", pF (cc sAct "Main.hs" 9))
      , return ("cond-value-catch-nopause", pF (cc (setV sCat) "Main.hs" 9) && fst (dispatch (setV sCat) (ReqCheckCond 1 "Main.hs" 9)) == setV sCat)
      , return ("cond-value-blocked-nopause", pF (cc (setV sBlk) "Main.hs" 9))
      , return ("cond-empty-source-refused", cc sAct "" 9 == RespError "missing source")
      , return ("cond-badline-refused", isE (cc sAct "Main.hs" 0))
      , return ("cond-unknown-thread-refused", isE (snd (dispatch sAct (ReqCheckCond 99 "Main.hs" 9)))) ]
'''
def env(poison=None):
    e = dict(os.environ); e["PATH"] = poison or (FAST + e.get("PATH", ""))
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e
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
class DapHsXStackTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276-s5d-")); (cls.tmp / "empty").mkdir()
        farm_cabal(cls.tmp); (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        ghc_build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        ghc_build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_regression_wired(self):
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        for needle in ("ReqHsXStack", "frameSafePoint", "hsXStackJson", "Note [HsXStack explicit frame inspection]"):
            self.assertIn(needle, texts[0])
        self.assertIn("GHsXStack", texts[1]); self.assertIn("stepSafePoint", texts[1])
        for flag in FLAGS[1:]:
            self.assertIn(flag, (GHCD / "ghcd-dap.cabal").read_text(encoding="utf-8"), flag)
        for t in texts:
            self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|python", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_plus_hsxstack_and_safe_conditional(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("hsxstack-live", "cond-value-safe-pauses", "gate-value-pauses", "gate-suite"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
        q = run([str(self.tmp / "dapcheck")], poison=str(self.tmp / "empty"))
        self.assertEqual(q.returncode, 0, q.stdout[-1000:])
    def test_negative_fail_closed(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("hsxstack-unknown-refused", "hsxstack-empty-ok", "cond-value-catch-nopause",
                      "cond-value-blocked-nopause", "cond-empty-source-refused",
                      "gate-overlong-pausecond-refused", "gate-hit-catch-nopause"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
if __name__ == "__main__":
    unittest.main()
