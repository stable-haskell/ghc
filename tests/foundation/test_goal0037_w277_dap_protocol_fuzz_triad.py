#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w277-s5d: --dap wire hardening triad. Regression: duplicate Content-Length took first value (loop takes last), trailing-space lengths refused, bad lengths misreported missing, unbounded seq accepted, gate pause check+dispatch raced. (+): round-trip, trailing-space/tab lengths, monotone seq, pause/refuse/continue/step, clean race. (-): duplicate/malformed/oversize/truncated/LF frames, huge/replayed seq, unknown pause, truncated/oversize JSON refuse fail-closed."""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
FILES = [GHCD / n for n in ("GhcdDapEngine.hs", "DapRuntimeGate.hs", "GhcdDapJson.hs")]
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
        "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r'''
module Main (main) where
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.List (isInfixOf)
import GhcdDapEngine
import DapRuntimeGate
import GhcdDapJson (Json (..), parseJson, renderJson)
import qualified Data.ByteString.Char8 as B8
import System.Exit (exitFailure, exitSuccess)
import System.Timeout (timeout)
main :: IO ()
main = do rs0 <- sequence cases; gs <- gateCase
          let rs = rs0 ++ gs ++ [("gate-suite", all snd gs)]
          mapM_ (\(n, ok) -> putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ n)) rs
          if all snd rs then exitSuccess else exitFailure
  where
    df s = decodeFrame (B8.pack s)
    dupL = "GhcdDapEngine.decodeFrame: duplicate Content-Length"
    badL = "GhcdDapEngine.decodeFrame: bad Content-Length"
    isOk (RespOk _) = True; isOk _ = False
    s0 = livePausedSession
    sP = fst (dispatch s0 (ReqPause 1))
    sC = fst (dispatch sP (ReqContinue 1))
    fr = DapFrame "f" ActiveFrame "Main.f (Main.hs:1:1)" 1 1000000 Nothing
    deep = addThread emptySession 1 (ModelFiber "fib-1" Unmasked Nothing (replicate 400 fr) [] [])
    classify :: [DapResponse] -> Int -> Int -> Int -> (Int, Int, Int)
    classify [] ok rf bd = (ok, rf, bd)
    classify (r : rest) ok rf bd
      | isOk r = classify rest (ok + 1) rf bd
      | r == RespError "paused thread 1" = classify rest ok (rf + 1) bd
      | otherwise = classify rest ok rf (bd + 1)
    gateCase = do
      g <- newGate s0; _ <- runAction g (GPause 1); refused <- runAction g (GNext 1)
      _ <- runAction g (GResume 1); stepped <- runAction g (GNext 1)
      g2 <- newGate deep; done <- newEmptyMVar
      _ <- forkIO (do _ <- runAction g2 (GStepIn 1); _ <- runAction g2 (GPause 1); putMVar done ())
      rs <- mapM (\_ -> runAction g2 (GNext 1)) [1 .. 300 :: Int]
      mR <- timeout 30000000 (takeMVar done)
      dig <- gateDigest g2; post <- runAction g2 (GNext 1)
      let (okN, rfN, bdN) = classify rs 0 0 0
      return [ ("gate-pause-step-refuses", refused == RespError "paused thread 1")
             , ("gate-resume-step-ok", isOk stepped)
             , ("gate-race-clean", bdN == 0 && okN + rfN == 300 && mR == Just ())
             , ("gate-race-post-pause-refuses", post == RespError "paused thread 1" && "paused=[1]" `isInfixOf` dig) ]
    cases =
      [ return ("frame-roundtrip", decodeFrame (encodeFrame (B8.pack "{}")) == Right (B8.pack "{}"))
      , return ("frame-trailing-space-ok", df "Content-Length: 2 \r\n\r\n{}" == Right (B8.pack "{}"))
      , return ("frame-trailing-tab-ok", df "Content-Length: 2\t\r\n\r\n{}" == Right (B8.pack "{}"))
      , return ("frame-cl0-json-refused", df "Content-Length: 0\r\n\r\n" == Right B8.empty && case parseJson B8.empty of Left _ -> True; Right _ -> False)
      , return ("json-roundtrip", parseJson (renderJson (JObj [("seq", JNum 1)])) == Right (JObj [("seq", JNum 1)]))
      , return ("seq-bounds-ok", validateSeq 0 == Right 0 && validateSeq 1 == Right 1 && validateSeq maxSeq == Right maxSeq)
      , return ("seq-order-ok", checkSeqOrder 1 2 == Right 2 && checkSeqOrder 0 maxSeq == Right maxSeq)
      , return ("pause-step-refuses-untouched", snd (dispatch sP (ReqNext 1)) == RespError "paused thread 1" && fst (dispatch sP (ReqNext 1)) == sP)
      , return ("continue-step-ok", isOk (snd (dispatch sC (ReqNext 1))))
      , return ("regression-dup-cl-refused", df "Content-Length: 2\r\nContent-Length: 500\r\n\r\n{}" == Left dupL)
      , return ("regression-dup-cl-equal-refused", df "Content-Length: 2\r\nContent-Length: 2\r\n\r\n{}" == Left dupL)
      , return ("regression-bad-cl-negative", df "Content-Length: -5\r\n\r\n{}" == Left badL)
      , return ("regression-bad-cl-junk", df "Content-Length: 2x\r\n\r\n{}" == Left badL)
      , return ("regression-bad-cl-overflow", df "Content-Length: 99999999999999999999999\r\n\r\n{}" == Left badL)
      , return ("regression-seq-huge-refused", validateSeq (maxSeq + 1) == Left ("bad seq " ++ show (maxSeq + 1)) && validateSeq 999999999999 == Left "bad seq 999999999999")
      , return ("seq-stale-refused", case checkSeqOrder 2 2 of Left m -> "stale seq 2" `isInfixOf` m; Right _ -> False)
      , return ("seq-backwards-refused", case checkSeqOrder 5 4 of Left _ -> True; Right _ -> False)
      , return ("frame-short-body-refused", df "Content-Length: 500\r\n\r\n{}" == Left "GhcdDapEngine.decodeFrame: short body")
      , return ("frame-trunc-header-refused", df "Content-Length: 2\r\n{}" == Left "GhcdDapEngine.decodeFrame: missing header terminator")
      , return ("frame-missing-cl-refused", df "Content-Type: text\r\n\r\n{}" == Left "GhcdDapEngine.decodeFrame: missing Content-Length")
      , return ("frame-too-large-refused", df "Content-Length: 1048577\r\n\r\n{}" == Left "GhcdDapEngine.decodeFrame: frame too large")
      , return ("frame-lf-only-refused", case df "Content-Length: 2\n\n{}" of Left _ -> True; Right _ -> False)
      , return ("seq-negative-refused", validateSeq (-1) == Left "bad seq -1" && case checkSeqOrder (-1) 2 of Left _ -> True; Right _ -> False)
      , return ("pause-unknown-refused", snd (dispatch s0 (ReqPause 99)) == RespError "unknown thread 99" && fst (dispatch s0 (ReqPause 99)) == s0)
      , return ("json-truncated-refused", case parseJson (B8.pack "{\"seq\":1") of Left _ -> True; Right _ -> False)
      , return ("json-oversize-refused", case parseJson (B8.replicate 1048577 'x') of Left _ -> True; Right _ -> False) ]
'''
def env(poison=None):
    e=dict(os.environ); e["PATH"]=poison or (FAST+e.get("PATH","")); e["CABAL_JOBS"]="2"; e["GHC_NUM_THREADS"]="2"; return e
def run(cmd, poison=None, timeout=1200):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, env=env(poison))
def codegen_dir(tmp):
    src=ROOT/"native-hs/codegen"; farm=tmp/"codegen"
    if src.exists(): farm.symlink_to(src)
    else:
        farm.mkdir(); r=run(["git","-C",str(ROOT),"show","HEAD:native-hs/codegen/GotInfoLayout.hs"])
        assert r.returncode==0, r.stderr[-2000:]; (farm/"GotInfoLayout.hs").write_bytes(r.stdout)
    return farm
def farm_cabal(tmp, codegen):
    farm=tmp/"farm"; d=farm/"dap"; d.mkdir(parents=True)
    for s in GHCD.glob("*.hs"): (d/s.name).symlink_to(s)
    lines=[l for l in (GHCD/"ghcd-dap.cabal").read_text().splitlines() if not l.startswith("cabal-version:")]
    n="    , GhcdMcpTypes\n"; (d/"ghcd-dap.cabal").write_text("cabal-version: 2.4\n"+"\n".join(lines).replace(n,n+"    , GotInfoLayout\n",1)+"\n")
    (farm/"codegen").symlink_to(codegen); (farm/"cabal.project").write_text("packages: ./dap/ghcd-dap.cabal\nwrite-ghc-environment-files: never\n")
    r=run(["cabal","build","--project-dir="+str(farm),"ghcd-dap:ghcd-dap"]); assert r.returncode==0,(r.stdout+r.stderr)[-4000:].decode("utf-8","replace")
def ghc_build(tmp, codegen, src, out):
    objs=tmp/"objs"; objs.mkdir(exist_ok=True)
    r=run(["ghc",*FLAGS,"-outputdir="+str(objs),"-i"+str(GHCD),"-i"+str(codegen),str(src),"-o",str(out)])
    assert r.returncode==0,(r.stdout+r.stderr)[-4000:].decode("utf-8","replace")
class DapWireFuzzTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp=Path(tempfile.mkdtemp(prefix="w277-s5d-")); (cls.tmp/"empty").mkdir(); cls.addClassCleanup(shutil.rmtree,cls.tmp,ignore_errors=True)
        cls.codegen=codegen_dir(cls.tmp); farm_cabal(cls.tmp,cls.codegen); (cls.tmp/"Probe.hs").write_text(PROBE,encoding="utf-8")
        ghc_build(cls.tmp,cls.codegen,cls.tmp/"Probe.hs",cls.tmp/"probe")
        ghc_build(cls.tmp,cls.codegen,GHCD/"GhcdDapCheck.hs",cls.tmp/"dapcheck")
    def probe_out(self):
        r=run([str(self.tmp/"probe")],poison=str(self.tmp/"empty")); self.assertEqual(r.returncode,0,r.stdout.decode()); return r.stdout
    def test_regression_wired(self):
        texts=[f.read_text(encoding="utf-8") for f in FILES]
        for needle in ("duplicate Content-Length","bad Content-Length","checkSeqOrder","maxSeq","contentLengthValues"): self.assertIn(needle,texts[0])
        self.assertIn("withMVar (gatePaused g)",texts[1])
        for flag in FLAGS[1:]: self.assertIn(flag,(GHCD/"ghcd-dap.cabal").read_text(encoding="utf-8"),flag)
        for t in texts: self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|python",t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]),[]); self.assertLessEqual(len(Path(__file__).read_text().splitlines()),145)
    def test_plus_framing_seq_pause(self):
        out=self.probe_out()
        for label in ("frame-roundtrip","frame-trailing-space-ok","seq-bounds-ok","seq-order-ok","pause-step-refuses-untouched","continue-step-ok","gate-race-clean","gate-suite"): self.assertIn(("[PASS] "+label).encode(),out,label)
        q=run([str(self.tmp/"dapcheck")],poison=str(self.tmp/"empty")); self.assertEqual(q.returncode,0,q.stdout[-1000:].decode("utf-8","replace"))
    def test_negative_fail_closed(self):
        out=self.probe_out()
        for label in ("regression-dup-cl-refused","regression-bad-cl-negative","regression-seq-huge-refused","frame-short-body-refused","frame-too-large-refused","frame-lf-only-refused","seq-stale-refused","pause-unknown-refused","json-truncated-refused","json-oversize-refused","gate-race-post-pause-refuses"): self.assertIn(("[PASS] "+label).encode(),out,label)
if __name__=="__main__": unittest.main()
