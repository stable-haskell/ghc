#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s7d: DAP multi-thread enumeration + stopped inspection.
Regression: ReqThreads listed live fibers in insertion-reversed order and
ReqScopes/ReqVariables answered for running/blocked/empty/corrupt fibers;
gateThreads was unsorted despite its canonical-order contract. Positive (+):
six live TSO fibers enumerate in thread-id order (engine + gate), fibers
stopped at a safe point publish scopes and resolve locals/registers, heap
peeks unchanged. Negative (-): unstopped scope/variable inspection refuses
fail-closed with the session byte-identical. Farm adds GotInfoLayout."""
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
    act n l e = DapFrame n ActiveFrame ("Main." ++ n ++ " (Main.hs:9:3)") l e (Just "strictAdd")
    catF = DapFrame "handler" CatchFrame "Main.h (Main.hs:2:3)" 2 5 Nothing
    fib lbl blk frs = ModelFiber lbl Unmasked blk frs [11] [("r0", "Main.x"), ("w0", "42")]
    heap = [(11, HThunk "Main.x" 1 2 Nothing), (13, HCon "Main.Cons" [11])]
    bhSess = addThread (withHeap emptySession [(11, HThunk "Main.x" 1 2 (Just 1))]) 7 (fib "fib-bh" Nothing [act "main" 9 20])
    -- Scrambled spawn order: addThread prepends, so raw order is reversed.
    sess = foldl (\s (t, f) -> addThread s t f) (withHeap emptySession heap)
      [ (3, fib "fib-3" (Just "MVar") [act "main" 9 20])
      , (1, fib "fib-1" Nothing [act "main" 9 20, act "strictAdd" 3 10])
      , (5, fib "fib-5" Nothing [])
      , (2, fib "fib-2" Nothing [act "worker" 4 12])
      , (6, fib "fib-6" Nothing [act "bad" 99 3])
      , (4, fib "fib-4" Nothing [catF]) ]
    isE (RespError _) = True; isE _ = False
    errMsg (RespError m) = m; errMsg _ = ""
    fld k (RespOk (JObj fs)) = lookup k fs; fld _ _ = Nothing
    threadIds r = case fld "threads" r of
      Just (JArr ts) -> [ n | JObj kv <- ts, Just (JNum n) <- [lookup "id" kv] ]
      _ -> []
    scopeRefs r = case fld "scopes" r of
      Just (JArr ss) -> [ n | JObj kv <- ss, Just (JNum n) <- [lookup "variablesReference" kv] ]
      _ -> []
    varNames r = case fld "variables" r of
      Just (JArr vs) -> [ v | JObj kv <- vs, Just (JStr v) <- [lookup "name" kv] ]
      _ -> []
    refU req = let (s', r) = dispatch sess req in s' == sess && isE r
               && "not stopped at safe point" `isInfixOf` errMsg r
    threadsR = snd (dispatch sess ReqThreads)
    gateCase = do
      g <- newGate sess; d0 <- sessionDigest g
      rT <- runAction g GThreads; gt <- gateThreads g
      rS2 <- runAction g (GScopes 2 1); rS3 <- runAction g (GScopes 3 1)
      rV1 <- runAction g (GVariables 1501); rV3 <- runAction g (GVariables 3501)
      d1 <- sessionDigest g
      rU <- runAction g (GScopes 99 1)
      return [ ("gate-threads-canonical", threadIds rT == [1, 2, 3, 4, 5, 6])
             , ("gate-threads-depths-sorted", gt == [(1, 2), (2, 1), (3, 1), (4, 1), (5, 0), (6, 1)])
             , ("gate-scopes-stopped-ok", scopeRefs rS2 == [2001, 2501])
             , ("gate-scopes-unstopped-refused", errMsg rS3 == errMsg (snd (dispatch sess (ReqScopes 3 1))) && isE rS3)
             , ("gate-variables-stopped-regs", varNames rV1 == ["r0", "w0"])
             , ("gate-variables-unstopped-refused", isE rV3 && "not stopped at safe point" `isInfixOf` errMsg rV3)
             , ("gate-unknown-thread-refused", errMsg rU == "unknown thread 99")
             , ("gate-inspection-read-only", d0 == d1) ]
    cases =
      [ return ("regression-unstopped-vars-refused", refU (ReqVariables 3001))
      , return ("regression-unstopped-scopes-refused", refU (ReqScopes 3 1))
      , return ("regression-threads-canonical-order", threadIds threadsR == [1, 2, 3, 4, 5, 6] && fst (dispatch sess ReqThreads) == sess)
      , return ("plus-stopped-scopes-refs", scopeRefs (snd (dispatch sess (ReqScopes 1 2))) == [1002, 1502] && scopeRefs (snd (dispatch sess (ReqScopes 2 1))) == [2001, 2501])
      , return ("plus-stopped-locals", varNames (snd (dispatch sess (ReqVariables 1002))) == ["name", "kind", "provenance", "line", "callTarget"])
      , return ("plus-stopped-regs", varNames (snd (dispatch sess (ReqVariables 1501))) == ["r0", "w0"] && varNames (snd (dispatch sess (ReqVariables 2501))) == ["r0", "w0"])
      , return ("plus-heap-peek-unchanged", case fld "variables" (snd (dispatch sess (ReqVariables 13))) of Just (JArr vs) -> length vs == 2; _ -> False)
      , return ("plus-stoppedRefusal-direct", stoppedRefusal 1 (fib "fib-1" Nothing [act "main" 9 20]) == Nothing && stoppedRefusal 3 (fib "fib-3" (Just "MVar") [act "main" 9 20]) == Just "thread 3 not stopped at safe point: blocked thread 3: MVar")
      , return ("neg-blocked-vars-refused", refU (ReqVariables 3001) && refU (ReqVariables 3501))
      , return ("neg-catch-vars-refused", refU (ReqVariables 4001) && refU (ReqScopes 4 1))
      , return ("neg-empty-vars-refused", refU (ReqScopes 5 1) && let (s', r) = dispatch sess (ReqVariables 5001) in s' == sess && errMsg r == "unknown variablesReference 5001")
      , return ("neg-corruptline-vars-refused", refU (ReqVariables 6001) && refU (ReqScopes 6 1))
      , return ("neg-blocked-message-exact", errMsg (snd (dispatch sess (ReqScopes 3 1))) == "thread 3 not stopped at safe point: blocked thread 3: MVar")
      , return ("neg-blackhole-inspection-refused", stoppedRefusalIn bhSess 7 (fib "fib-bh" Nothing [act "main" 9 20]) == Just "thread 7 not stopped at safe point: blocked thread 7: BlackHole #11 (Main.x) owned by Fiber #1" && fst (dispatch bhSess (ReqScopes 7 1)) == bhSess && isE (snd (dispatch bhSess (ReqScopes 7 1))) && isE (snd (dispatch bhSess (ReqVariables 7001))))
      , return ("neg-unknown-thread-still-refused", snd (dispatch sess (ReqScopes 99 1)) == RespError "unknown thread 99" && fst (dispatch sess (ReqScopes 99 1)) == sess)
      , return ("neg-unknown-ref-still-refused", snd (dispatch sess (ReqVariables 999999)) == RespError "unknown variablesReference 999999") ]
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
class DapConcurrentThreadsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w279-s7d-")); (cls.tmp / "empty").mkdir()
        farm_cabal(cls.tmp); (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        ghc_build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        ghc_build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_regression_wired(self):
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        for needle in ("stoppedRefusal", "Note [Concurrent thread enumeration and stopped inspection]", "sortBy"):
            self.assertIn(needle, texts[0])
        for needle in ("GThreads", "GScopes", "sort [(tid"):
            self.assertIn(needle, texts[1])
        for flag in FLAGS[1:]: self.assertIn(flag, (GHCD / "ghcd-dap.cabal").read_text(encoding="utf-8"), flag)
        for t in texts: self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|python", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
    def test_plus_stopped_enumeration_and_inspection(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("regression-threads-canonical-order", "plus-stopped-scopes-refs", "plus-stopped-locals", "plus-stopped-regs", "plus-heap-peek-unchanged", "gate-threads-canonical", "gate-threads-depths-sorted", "gate-scopes-stopped-ok", "gate-suite"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
        q = run([str(self.tmp / "dapcheck")], poison=str(self.tmp / "empty"))
        self.assertEqual(q.returncode, 0, q.stdout[-1000:])
    def test_negative_unstopped_refused(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        for label in ("regression-unstopped-vars-refused", "regression-unstopped-scopes-refused", "neg-blocked-vars-refused", "neg-catch-vars-refused", "neg-empty-vars-refused", "neg-corruptline-vars-refused", "neg-blocked-message-exact", "neg-blackhole-inspection-refused", "neg-unknown-thread-still-refused", "neg-unknown-ref-still-refused", "gate-scopes-unstopped-refused", "gate-variables-unstopped-refused", "gate-inspection-read-only"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
if __name__ == "__main__": unittest.main()
