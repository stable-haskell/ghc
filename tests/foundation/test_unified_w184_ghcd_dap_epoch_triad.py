#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W184-11 unified-ghcd-dap: INV-COMP-008 epoch pins on attach/breakpoints.

Audit of ``native-hs/ghcd/GhcdDapEngine.hs`` and ``DapRuntimeGate.hs``
(Goal 0037 fold-ghcd-into-ghc) found two gaps against INV-COMP-008
(strict cache/daemon epoch invalidation) plus unvalidated DAP ``seq``:

* ``ReqSetBreakpoints`` and the attach path (``launch`` ->
  ``parkLiveThread``) carry no generation pin, while ``ReqHotSwap`` /
  ``ReqSyncBreakpoints`` / ``ReqHotSwapDiff`` refuse stale generations
  fail-closed.  A stale (pre-reload) client could silently rebind
  breakpoints or park the live fiber at the wrong epoch.
* No DAP ``seq`` validator exists anywhere: negative sequence numbers
  pass the wire layer silently.  Negative thread/frame/reference/fuel/
  info-id/generation values already refuse fail-closed in ``dispatch``;
  this suite pins that behaviour so it cannot regress.

The fix (additive only, no existing message/behaviour changed) adds to
``GhcdDapEngine``: ``validateSeq`` / ``validateThreadId`` /
``validateFrameId``, ``attachAtGeneration`` and
``setBreakpointsAtGeneration``; and to ``DapRuntimeGate``: ``runAttach``
/ ``runSetBpAt`` writer-lock wrappers.

INV-QUAL-007 triad mapping (all legs live in this module, executed
against the real Haskell sources via a strict ``-Wall -Werror``
probe build):

* regression: the epoch-pinned attach/breakpoint API refuses a stale
  generation with the session byte-identical, and ``validateSeq``
  refuses a negative ``seq``.  Pre-fix the probe does not compile
  (``Variable not in scope: attachAtGeneration``), proving the gap.
* positive (+): attach at the current generation parks thread 1 and
  echoes the generation; breakpoints install at the current
  generation; the gate wrappers agree verbatim; valid seq/thread/frame
  ids validate clean.
* negative (-): bad (``-1``) and stale generations, empty source, bad
  line ``0``, negative ``seq``/thread/frame ids, and every negative
  reference/fuel/info-id/generation path through ``dispatch`` and the
  gate refuse fail-closed with session/gate digests unchanged.
"""

from __future__ import annotations

import glob
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
OUT = Path("/tmp/w184-ghcd-dap-epoch")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PROBE_SRC = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DapRuntimeGate
  ( GateAction (..)
  , newGate
  , runAction
  , runAttach
  , runSetBpAt
  , sessionDigest
  )
import GhcdDapEngine
  ( DapRequest (..)
  , DapResponse (..)
  , attachAtGeneration
  , dispatch
  , livePausedSession
  , sessBreakpoints
  , setBreakpointsAtGeneration
  , setGeneration
  , validateFrameId
  , validateSeq
  , validateThreadId
  )
import GhcdDapJson (Json (..))

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

isOk :: DapResponse -> Bool
isOk (RespOk _) = True
isOk _ = False

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  let s0 = livePausedSession
      s7 = setGeneration s0 7

  -- Regression: epoch-pinned attach refuses a stale generation with
  -- the session byte-identical (INV-COMP-008).
  let (sStale, rStale) = attachAtGeneration s7 3
  checkEq ref "regression-attach-stale-refuses"
    (RespError "stale generation 3 (current 7)") rStale
  check ref "regression-attach-stale-untouched" (sStale == s7)
  let (sStaleBp, rStaleBp) = setBreakpointsAtGeneration s7 "A.hs" [9] 3
  checkEq ref "regression-setbp-stale-refuses"
    (RespError "stale generation 3 (current 7)") rStaleBp
  check ref "regression-setbp-stale-untouched" (sStaleBp == s7)
  checkEq ref "regression-seq-negative-refuses"
    (Left "bad seq -1" :: Either String Int) (validateSeq (-1))

  -- Positive (+): attach/breakpoints at the current generation work
  -- end to end; gate wrappers agree; valid ids validate clean.
  let (sAtt, rAtt) = attachAtGeneration s7 7
  check ref "positive-attach-ok" (isOk rAtt)
  checkEq ref "positive-attach-generation"
    (RespOk (JObj [("attached", JBool True), ("threadId", JNum 1), ("generation", JNum 7)]))
    rAtt
  let (_, rSt) = dispatch sAtt (ReqStackTrace 1)
  check ref "positive-attach-parked" (isOk rSt)
  let (sBp, rBp) = setBreakpointsAtGeneration s7 "Main.hs" [9] 7
  check ref "positive-setbp-ok" (isOk rBp)
  checkEq ref "positive-setbp-lines" [9]
    (maybe [] id (lookup "Main.hs" (sessBreakpoints sBp)))
  let (_, rSt2) = dispatch sBp (ReqStackTrace 1)
  check ref "positive-setbp-live" (isOk rSt2)
  checkEq ref "positive-seq-ok"
    (Right 4 :: Either String Int) (validateSeq 4)
  checkEq ref "positive-frame-ok"
    (Right 2 :: Either String Int) (validateFrameId 2)
  checkEq ref "positive-thread-ok"
    (Right 1 :: Either String Int) (validateThreadId 1)
  gPos <- newGate s7
  rGAtt <- runAttach gPos 7
  check ref "positive-gate-attach-ok" (isOk rGAtt)
  rGBp <- runSetBpAt gPos "Main.hs" [9] 7
  check ref "positive-gate-setbp-ok" (isOk rGBp)
  gLive <- newGate sBp
  rGLive <- runAction gLive (GStackTrace 1)
  check ref "positive-gate-live" (isOk rGLive)

  -- Negative (-): every malformed/negative/stale input refuses
  -- fail-closed with digests unchanged.
  let (sBad, rBad) = attachAtGeneration s7 (-1)
  checkEq ref "negative-attach-bad-gen"
    (RespError "bad generation -1") rBad
  check ref "negative-attach-bad-untouched" (sBad == s7)
  let (sBadBp, rBadBp) = setBreakpointsAtGeneration s7 "Main.hs" [9] (-1)
  checkEq ref "negative-setbp-bad-gen"
    (RespError "bad generation -1") rBadBp
  check ref "negative-setbp-bad-untouched" (sBadBp == s7)
  let (sEmpty, rEmpty) = setBreakpointsAtGeneration s7 "" [9] 7
  checkEq ref "negative-setbp-empty-source"
    (RespError "missing source") rEmpty
  check ref "negative-setbp-empty-untouched" (sEmpty == s7)
  let (sLine, rLine) = setBreakpointsAtGeneration s7 "Main.hs" [9, 0] 7
  checkEq ref "negative-setbp-bad-line"
    (RespError "bad breakpoint line 0") rLine
  check ref "negative-setbp-line-untouched" (sLine == s7)
  checkEq ref "negative-seq-refuses"
    (Left "bad seq -4" :: Either String Int) (validateSeq (-4))
  checkEq ref "negative-frame-zero"
    (Left "unknown frame 0" :: Either String Int) (validateFrameId 0)
  checkEq ref "negative-frame-neg"
    (Left "unknown frame -2" :: Either String Int) (validateFrameId (-2))
  checkEq ref "negative-thread-neg"
    (Left "unknown thread -5" :: Either String Int) (validateThreadId (-5))
  checkEq ref "negative-thread-zero"
    (Left "unknown thread 0" :: Either String Int) (validateThreadId 0)
  let (sNeg1, rNeg1) = dispatch s0 (ReqScopes 1 (-2))
  checkEq ref "negative-scopes-frame"
    (RespError "unknown frame -2") rNeg1
  check ref "negative-scopes-untouched" (sNeg1 == s0)
  let (sNeg2, rNeg2) = dispatch s0 (ReqVariables (-3))
  checkEq ref "negative-variables-ref"
    (RespError "unknown variablesReference -3") rNeg2
  check ref "negative-variables-untouched" (sNeg2 == s0)
  let (sNeg3, rNeg3) = dispatch s0 (ReqShadowInspect 1 14 (-1))
  checkEq ref "negative-fuel" (RespError "bad fuel -1") rNeg3
  check ref "negative-fuel-untouched" (sNeg3 == s0)
  let (sNeg4, rNeg4) = dispatch s0 (ReqToggleBp (-1))
  checkEq ref "negative-info-id" (RespError "bad info id -1") rNeg4
  check ref "negative-info-untouched" (sNeg4 == s0)
  let (sNeg5, rNeg5) = dispatch s0 (ReqHotSwap (-1))
  checkEq ref "negative-hotswap-gen" (RespError "bad generation -1") rNeg5
  check ref "negative-hotswap-untouched" (sNeg5 == s0)
  let (sNeg6, rNeg6) = dispatch s0 (ReqStackTrace (-9))
  checkEq ref "negative-thread-trace"
    (RespError "unknown thread -9") rNeg6
  check ref "negative-trace-untouched" (sNeg6 == s0)
  gNeg <- newGate s0
  beforeNeg <- sessionDigest gNeg
  rNNeg1 <- runAction gNeg (GNext (-1))
  checkEq ref "negative-gate-step"
    (RespError "unknown thread -1") rNNeg1
  rNNeg2 <- runAction gNeg (GStackTrace (-2))
  checkEq ref "negative-gate-trace"
    (RespError "unknown thread -2") rNNeg2
  rNNeg3 <- runAttach gNeg (-1)
  checkEq ref "negative-gate-attach"
    (RespError "bad generation -1") rNNeg3
  rNNeg4 <- runSetBpAt gNeg "Main.hs" [9] 41
  checkEq ref "negative-gate-setbp-stale"
    (RespError "stale generation 41 (current 0)") rNNeg4
  afterNeg <- sessionDigest gNeg
  checkEq ref "negative-gate-digest-stable" beforeNeg afterNeg

  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    raise unittest.SkipTest("no GHC on PATH")


def _build_probe() -> tuple[bool, str, Path | None]:
    OUT.mkdir(parents=True, exist_ok=True)
    BIN.mkdir(parents=True, exist_ok=True)
    dep = OUT / "dep"
    dep.mkdir(parents=True, exist_ok=True)
    # Sparse worktrees may not check out native-hs/codegen; the HEAD
    # blob is the identical compilation input for the probe's dep.
    shown = subprocess.run(
        ["git", "show", "HEAD:native-hs/codegen/GotInfoLayout.hs"],
        cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=60,
    )
    if shown.returncode != 0:
        return (False, "cannot read HEAD GotInfoLayout.hs", None)
    (dep / "GotInfoLayout.hs").write_bytes(shown.stdout)
    probe = OUT / "EpochProbe.hs"
    probe.write_text(PROBE_SRC)
    exe = BIN / "epoch-probe"
    ghc = _find_ghc()
    cmd = (
        [ghc, "--make", "-O1"] + STRICT_FLAGS + [
            "-hide-all-packages",
            "-package", "base",
            "-package", "bytestring",
            "-package", "containers",
            "-i" + str(GHCD),
            "-i" + str(dep),
            "-outputdir", str(OUT / "obj"),
            "-o", str(exe),
            str(probe),
        ]
    )
    proc = subprocess.run(
        cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300,
    )
    log = proc.stdout.decode("utf-8", "replace") + proc.stderr.decode(
        "utf-8", "replace")
    if proc.returncode != 0 or not exe.exists():
        return (False, log[-4000:], None)
    return (True, log[-2000:], exe)


class EpochTriad(unittest.TestCase):
    exe: Path | None = None
    build_ok: bool = False
    build_log: str = ""
    output: str = ""
    returncode: int = -1

    @classmethod
    def setUpClass(cls) -> None:
        ok, log, exe = _build_probe()
        cls.build_ok = ok
        cls.build_log = log
        if not ok:
            cls.exe = None
            return
        cls.exe = exe
        proc = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=120,
        )
        cls.output = proc.stdout.decode(
            "utf-8", "replace") + proc.stderr.decode("utf-8", "replace")
        cls.returncode = proc.returncode

    def _lines(self, prefix: str) -> list[str]:
        return [
            line for line in self.output.splitlines()
            if ("ok - " + prefix) in line or ("FAIL - " + prefix) in line
        ]

    def _assert_prefix_green(self, prefix: str) -> None:
        self.assertTrue(
            self.build_ok,
            "probe build failed (failing-first reproducer):\n"
            + self.build_log[-4000:],
        )
        self.assertIsNotNone(self.exe)
        self.assertEqual(
            0, self.returncode,
            "probe exited nonzero:\n" + self.output[-4000:],
        )
        lines = self._lines(prefix)
        self.assertGreater(len(lines), 0, "no probe lines for " + prefix)
        bad = [line for line in lines if line.startswith("FAIL")]
        self.assertEqual([], bad, "failing probe lines:\n" + "\n".join(bad))

    def test_regression_stale_epoch_refused(self) -> None:
        """Stale attach/breakpoints refuse; negative seq refused."""
        self._assert_prefix_green("regression-")

    def test_positive_epoch_pinned_roundtrip(self) -> None:
        """Current-generation attach/breakpoints work end to end."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_refused_fail_closed(self) -> None:
        """Bad/stale/negative inputs refuse; digests unchanged."""
        self._assert_prefix_green("negative-")


if __name__ == "__main__":
    unittest.main()
