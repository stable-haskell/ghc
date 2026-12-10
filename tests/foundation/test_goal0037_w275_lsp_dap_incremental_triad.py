#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s5d: in-process --lsp/--dap incremental parity triad.

Regression: upstream kind/fixity/header edits (HSig changes with the
signature text unchanged) were fingerprint-equal, so transitive
importers were never invalidated; and line steps ran on catch/thunk
frames, blocked fibers and corrupt line cursors. Positive (+):
signature edits cascade to importers while body-only edits prune,
active-frame steps journal, existing DAP checks stay green under
-Wall -Werror Cabal libs (farm copies only add the pre-existing
missing home-modules to the /tmp cabal copies; flags unchanged).
Negative (-): unsafe steps and bad breakpoints refuse with the
session untouched, all with a poisoned PATH (no external compiler
or interpreter is spawned at runtime).
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
FILES = [GHCD / n for n in ("IncrementalChecker.hs", "LspServer.hs", "GhcdDapEngine.hs")]
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
        "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates"]
PROBE = r'''
module Main (main) where
import IncrementalChecker
import LspServer
import GhcdDapEngine
import System.Exit (exitFailure, exitSuccess)
main :: IO ()
main = do
  mapM_ (\(n, ok) -> putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ n)) cases
  if all snd cases then exitSuccess else exitFailure
  where
    mkd n s b = Decl n s SigComplete True b Nothing [] False False False
    dA = [mkd "f" (Just "Int") "1"]
    ws = workspaceAddFile (workspaceAddFile emptyWorkspace 2
      "module B where\nimport A\ng = f\n" [] [mkd "g" (Just "Int") "f"] [("g", "f")] [])
      1 "module A where\nf :: Int\nf = 1\n" [] dA [] []
    fib frs blk = ModelFiber "fib" Unmasked blk frs [] []
    sess frs blk = addThread emptySession 1 (fib frs blk)
    act = DapFrame "m" ActiveFrame "p" 1 3 Nothing
    cat = DapFrame "c" CatchFrame "p" 1 3 Nothing
    bad = DapFrame "b" ActiveFrame "p" 9 3 Nothing
    thk = DapFrame "t" ThunkUpdateFrame "p" 2 2 Nothing
    isE (RespError _) = True; isE _ = False
    jd = length . sessJournal
    changed ds = fst (workspacePlanEdit ws 1 ds)
    cases =
      [ ("sig-cascades", changed [mkd "f" (Just "Bool") "1"] == [1, 2])
      , ("body-prunes", changed [mkd "f" (Just "Int") "2"] == [1])
      , ("kind-cascades", changed [(mkd "f" (Just "Int") "1") {declKindElab = False}] == [1, 2])
      , ("fixity-cascades", changed [(mkd "f" (Just "Int") "1") {declFixity = Just (9, AssocL)}] == [1, 2])
      , ("header-cascades", changed [(mkd "f" (Just "Int") "1") {declIsHeader = True}] == [1, 2])
      , ("unknown-empty", workspacePlanEdit ws 9 dA == ([], False))
      , ("next-active-ok", jd (fst (dispatch (sess [act] Nothing) (ReqNext 1))) == 1)
      , ("next-catch-refused", isE (snd (dispatch (sess [cat] Nothing) (ReqNext 1)))
          && fst (dispatch (sess [cat] Nothing) (ReqNext 1)) == sess [cat] Nothing)
      , ("next-blocked-refused", isE (snd (dispatch (sess [act] (Just "MVar")) (ReqNext 1)))
          && jd (fst (dispatch (sess [act] (Just "MVar")) (ReqNext 1))) == 0)
      , ("next-badline-refused", isE (snd (dispatch (sess [bad] Nothing) (ReqNext 1))))
      , ("stepin-catch-refused", isE (snd (dispatch (sess [cat] Nothing) (ReqStepIn 1))))
      , ("stepout-blocked-refused", isE (snd (dispatch (sess [act] (Just "x")) (ReqStepOut 1))))
      , ("demand-thunk-ok", case dispatch (sess [act, thk] Nothing) (ReqStepDemand 1) of
          (_, RespOk _) -> True; _ -> False)
      , ("bad-bp-refused", isE (snd (dispatch emptySession (ReqSetBreakpoints "A.hs" [0]))))
      , ("unknown-thread-refused", isE (snd (dispatch emptySession (ReqNext 99)))) ]
'''
def env(poison=None):
    e = dict(os.environ); e["PATH"] = poison or (FAST + e.get("PATH", ""))
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e
def run(cmd, cwd=None, poison=None, timeout=1200):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, cwd=cwd, env=env(poison))
def farm_cabal(tmp):
    farm = tmp / "farm"
    for pkg, cabal, needle, add in (
            ("lsp", "ghcd-lsp.cabal", "    , LspServer\n", "    , GreenCst\n    , GhcdSlice9\n"),
            ("dap", "ghcd-dap.cabal", "    , GhcdMcpTypes\n", "    , GotInfoLayout\n")):
        d = farm / pkg; d.mkdir(parents=True)
        for s in GHCD.glob("*.hs"): (d / s.name).symlink_to(s)
        lines = [l for l in (GHCD / cabal).read_text().splitlines()
                 if not l.startswith("cabal-version:")]
        (d / cabal).write_text("cabal-version: 2.4\n" + "\n".join(lines).replace(needle, needle + add, 1) + "\n")
    (farm / "codegen").symlink_to(ROOT / "native-hs/codegen")
    (farm / "cabal.project").write_text(
        "packages: ./lsp/ghcd-lsp.cabal\npackages: ./dap/ghcd-dap.cabal\nwrite-ghc-environment-files: never\n")
    r = run(["cabal", "build", "--project-dir=" + str(farm), "ghcd-lsp:ghcd-lsp", "ghcd-dap:ghcd-dap"])
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
def ghc_build(tmp, src, out):
    objs = tmp / "objs"; objs.mkdir(exist_ok=True)
    cmd = ["ghc", *FLAGS, "-outputdir=" + str(objs), "-i" + str(GHCD),
           "-i" + str(ROOT / "native-hs/codegen"), str(src), "-o", str(out)]
    r = run(cmd); assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
class LspDapIncrementalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s5d-"))
        (cls.tmp / "empty").mkdir()
        farm_cabal(cls.tmp)
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        ghc_build(cls.tmp, cls.tmp / "Probe.hs", cls.tmp / "probe")
        ghc_build(cls.tmp, GHCD / "GhcdDapCheck.hs", cls.tmp / "dapcheck")
        ghc_build(cls.tmp, GHCD / "GhcdDapSteppingCheck.hs", cls.tmp / "stepcheck")
    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_regression_wired(self):
        texts = [f.read_text(encoding="utf-8") for f in FILES]
        self.assertIn("ABI2", texts[0])
        for t in texts[:2]:
            self.assertIn("abiFingerprintDecls", t)
        for needle in ("stepSafePoint", "Note [DAP step safe-points]"):
            self.assertIn(needle, texts[2])
        for cabal in ("ghcd-lsp.cabal", "ghcd-dap.cabal"):
            for flag in FLAGS[1:]:
                self.assertIn(flag, (GHCD / cabal).read_text(encoding="utf-8"), flag)
        for t in texts:
            self.assertIsNone(re.search(r"System\.Process|readProcess|callProcess|rawSystem|python", t))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_plus_invalidation_steps_and_existing_checks(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        self.assertEqual(r.returncode, 0, r.stdout.decode())
        self.assertEqual(r.stdout.decode().count("[PASS]"), 15)
        for chk in ("dapcheck", "stepcheck"):
            q = run([str(self.tmp / chk)], poison=str(self.tmp / "empty"))
            self.assertEqual(q.returncode, 0, (chk, q.stdout[-1000:]))
    def test_negative_fail_closed(self):
        r = run([str(self.tmp / "probe")], poison=str(self.tmp / "empty"))
        for label in ("next-catch-refused", "next-blocked-refused", "next-badline-refused",
                      "bad-bp-refused", "unknown-thread-refused", "unknown-empty"):
            self.assertIn(("[PASS] " + label).encode(), r.stdout, label)
if __name__ == "__main__":
    unittest.main()
