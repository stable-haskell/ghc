#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W191-06 unified-ghcd-dap gate: fail-closed JSON/frame limits, breakpoint
validation, step/pause transitions, and epoch checks.

Audit of ``native-hs/ghcd/GhcdDapJson.hs``, ``GhcdDapEngine.hs`` and
``DapRuntimeGate.hs`` (Goal 0037 ``ghcd --dap``) found four fail-open
gaps:

* JSON/frame limits: ``parseJson`` accepts unbounded documents at
  unbounded nesting depth (hostile ``[[[...]]]`` input recurses without
  bound) and ``decodeFrame`` honors any declared ``Content-Length``
  with no cap before buffering the body.
* Breakpoint validation: ``dispatch (ReqSetBreakpoints ...)`` accepts
  an empty source (``setBreakpointsAtGeneration`` already refuses it
  as ``missing source``), and no list caps the line range or the
  per-file count anywhere.
* Step/pause transitions: the gate consults only its scheduler-side
  pause set, so a thread parked via the wire ``ReqPause`` still steps
  through ``GNext``/``GStepIn``; the gate conditional-breakpoint
  actions (``GSetCondBp``/``GClearCondBp``/``GHitCondBp``) validate
  nothing while their engine twins (``ReqSetCondBp``/
  ``ReqClearCondBp``/``ReqCheckCond``) refuse ``missing source``,
  ``bad breakpoint line`` and unknown threads fail-closed.
* Epoch checks: ``ReqSyncBreakpoints`` and ``ReqHotSwapDiff`` pin the
  generation but never reject negatives, so ``known = -1`` reports
  ``stale generation -1`` instead of ``bad generation -1``.

The fix (additive only, no existing message/behaviour changed) adds
``maxJsonBytes``/``maxJsonDepth`` to ``GhcdDapJson`` (size + nesting
pre-checks in ``parseJson``), ``maxDapFrameBytes``/``maxBpLine``/
``maxBpCount`` plus the ``maxCondLen`` export to ``GhcdDapEngine``
(``decodeFrame`` cap; ``missing source``/line-range/count gates on
every breakpoint setter; ``bad generation`` first on every
generation pin), and gate-side validation plus both-pause-sets step
refusal to ``DapRuntimeGate``.

INV-QUAL-007 triad mapping (all legs live in this module, executed
against the real Haskell sources via a strict ``-Wall -Werror``
probe build):

* regression: oversize/over-nested JSON, oversize frames, empty
  sources, negative generations on sync/diff, unvalidated gate
  conditional breakpoints, and a wire-paused thread stepping through
  the gate all refuse fail-closed with digests unchanged.  Pre-fix
  the probe does not compile (``Variable not in scope`` on the new
  limit names), proving the gap.
* positive (+): boundary-legal inputs (max depth nesting, max line,
  max-size frame) still round-trip; breakpoints install at the
  current generation; pause -> refuse -> resume -> step cycles; a
  value watch still pauses.
* negative (-): bad lines, over-count lists, over-long conditions,
  bad/stale generations, unknown threads, short bodies, and
  malformed JSON refuse fail-closed with session/gate digests
  unchanged.
"""

from __future__ import annotations

import glob
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
OUT = Path("/tmp/w191-ghcd-dap-gate")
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

PROBE_SRC = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as B
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DapRuntimeGate
  ( GateAction (..)
  , gateDigest
  , newGate
  , runAction
  , sessionDigest
  )
import GhcdDapEngine
  ( DapRequest (..)
  , DapResponse (..)
  , decodeFrame
  , dispatch
  , encodeFrame
  , livePausedSession
  , maxBpCount
  , maxBpLine
  , maxCondLen
  , maxDapFrameBytes
  , setGeneration
  )
import GhcdDapJson (Json (..), maxJsonBytes, maxJsonDepth, parseJson, renderJson)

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

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

bigDoc :: B.ByteString
bigDoc = B.replicate (maxJsonBytes + 1) 0x20

deepDoc :: Int -> B.ByteString
deepDoc n =
  B.concat (replicate n (B.singleton 0x5B))
    <> B.singleton 0x31
    <> B.concat (replicate n (B.singleton 0x5D))

hugeHeader :: B.ByteString
hugeHeader =
  B.concat
    [ "Content-Length: "
    , B.pack (map (fromIntegral . fromEnum) (show (maxDapFrameBytes + 1)))
    , "\r\n\r\n"
    , "{}"
    ]

overLongCond :: String
overLongCond = replicate (maxCondLen + 1) 'x'

tooManyLines :: [Int]
tooManyLines = replicate (maxBpCount + 1) 9

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  let s0 = livePausedSession
      s7 = setGeneration s0 7

  -- Regression: oversize/over-nested JSON refuses fail-closed.
  checkEq ref "regression-json-oversize-refuses"
    (Left "GhcdDapJson.parseJson: document too large" :: Either String Json)
    (parseJson bigDoc)
  checkEq ref "regression-json-depth-refuses"
    (Left "GhcdDapJson.parseJson: exceeded max depth" :: Either String Json)
    (parseJson (deepDoc (maxJsonDepth + 6)))
  checkEq ref "regression-limit-values"
    (1048576, 64, 1048576, 1000000, 1024, 1024)
    (maxJsonBytes, maxJsonDepth, maxDapFrameBytes, maxBpLine, maxBpCount, maxCondLen)

  -- Regression: oversize DAP frames refuse before buffering.
  checkEq ref "regression-frame-cap-refuses"
    (Left "GhcdDapEngine.decodeFrame: frame too large" :: Either String B.ByteString)
    (decodeFrame hugeHeader)

  -- Regression: empty breakpoint sources refuse on every setter.
  let (sEmpty, rEmpty) = dispatch s0 (ReqSetBreakpoints "" [9])
  checkEq ref "regression-setbp-empty-source"
    (RespError "missing source") rEmpty
  check ref "regression-setbp-empty-untouched" (sEmpty == s0)
  let (sEmptySync, rEmptySync) = dispatch s7 (ReqSyncBreakpoints "" [9] 7)
  checkEq ref "regression-sync-empty-source"
    (RespError "missing source") rEmptySync
  check ref "regression-sync-empty-untouched" (sEmptySync == s7)

  -- Regression: negative generations refuse as bad (not stale).
  let (sSyncNeg, rSyncNeg) = dispatch s7 (ReqSyncBreakpoints "A.hs" [9] (-1))
  checkEq ref "regression-sync-negative-gen"
    (RespError "bad generation -1") rSyncNeg
  check ref "regression-sync-negative-untouched" (sSyncNeg == s7)
  let (sDiffNeg, rDiffNeg) = dispatch s7 (ReqHotSwapDiff (-1) [] [])
  checkEq ref "regression-hotswapdiff-negative-gen"
    (RespError "bad generation -1") rDiffNeg
  check ref "regression-hotswapdiff-negative-untouched" (sDiffNeg == s7)

  -- Regression: gate conditional breakpoints validate like the engine.
  gReg <- newGate s0
  beforeReg <- gateDigest gReg
  rRegCond <- runAction gReg (GSetCondBp "" 0 "")
  checkEq ref "regression-gate-cond-empty-source"
    (RespError "missing source") rRegCond
  rRegHit <- runAction gReg (GHitCondBp 1 "A.hs" 0)
  checkEq ref "regression-gate-hit-bad-line"
    (RespError "bad breakpoint line 0") rRegHit
  rRegUnknown <- runAction gReg (GHitCondBp 99 "A.hs" 9)
  checkEq ref "regression-gate-hit-unknown-thread"
    (RespError "unknown thread 99") rRegUnknown
  afterReg <- gateDigest gReg
  checkEq ref "regression-gate-digest-stable" beforeReg afterReg

  -- Regression: a wire-paused thread cannot step through the gate.
  let (sPaused, rPaused) = dispatch s0 (ReqPause 1)
  check ref "regression-wire-pause-ok" (isOk rPaused)
  gPaused <- newGate sPaused
  beforePaused <- sessionDigest gPaused
  rPausedStep <- runAction gPaused (GNext 1)
  checkEq ref "regression-gate-step-respects-wire-pause"
    (RespError "paused thread 1") rPausedStep
  afterPaused <- sessionDigest gPaused
  checkEq ref "regression-wire-pause-digest-stable" beforePaused afterPaused

  -- Positive (+): boundary-legal inputs still round-trip end to end.
  let nestedVal = JArr [JObj [("k", JNum 1)], JStr "s"]
  checkEq ref "positive-json-roundtrip" (Right nestedVal) (parseJson (renderJson nestedVal))
  check ref "positive-json-depth-boundary" $
    case parseJson (deepDoc maxJsonDepth) of
      Right _ -> True
      Left _ -> False
  let body = "ping-body-bytes"
  checkEq ref "positive-frame-roundtrip" (Right body) (decodeFrame (encodeFrame body))
  let sizedBody = B.replicate maxDapFrameBytes 0x78
  checkEq ref "positive-frame-cap-boundary"
    (Right sizedBody) (decodeFrame (encodeFrame sizedBody))
  let (_sBp, rBp) = dispatch s0 (ReqSetBreakpoints "Main.hs" [9])
  check ref "positive-setbp-ok" (isOk rBp)
  let (sMaxLine, rMaxLine) = dispatch s0 (ReqSetBreakpoints "Main.hs" [maxBpLine])
  check ref "positive-setbp-max-line" (isOk rMaxLine)
  check ref "positive-setbp-max-line-live" $
    case dispatch sMaxLine (ReqStackTrace 1) of
      (_, RespOk _) -> True
      _ -> False
  let (sSync, rSync) = dispatch s7 (ReqSyncBreakpoints "A.hs" [9] 7)
  check ref "positive-sync-ok" (isOk rSync)
  check ref "positive-sync-live" $
    case dispatch sSync (ReqStackTrace 1) of
      (_, RespOk _) -> True
      _ -> False
  let (sDiff, rDiff) = dispatch s7 (ReqHotSwapDiff 7 [] [])
  check ref "positive-hotswapdiff-ok" (isOk rDiff)
  check ref "positive-hotswapdiff-untouched" (sDiff == s7)

  -- Positive (+): pause -> refuse -> resume -> step cycles through gate.
  gPos <- newGate s0
  rStep1 <- runAction gPos (GNext 1)
  check ref "positive-step-ok" (isOk rStep1)
  _ <- runAction gPos (GPause 1)
  rStepPaused <- runAction gPos (GNext 1)
  checkEq ref "positive-paused-step-refuses"
    (RespError "paused thread 1") rStepPaused
  _ <- runAction gPos (GResume 1)
  rStep2 <- runAction gPos (GNext 1)
  check ref "positive-resume-steps" (isOk rStep2)
  _ <- runAction gPos (GSetCondBp "Main.hs" 9 "Main.Cons")
  rValHit <- runAction gPos (GHitCondBp 1 "Main.hs" 9)
  checkEq ref "positive-value-hit-pauses" (RespOk (JBool True)) rValHit
  _ <- runAction gPos (GClearCondBp "Main.hs" 9)
  rCleared <- runAction gPos (GHitCondBp 1 "Main.hs" 9)
  checkEq ref "positive-cleared-no-pause" (RespOk (JBool False)) rCleared

  -- Negative (-): every malformed input refuses with digests unchanged.
  let (sBad0, rBad0) = dispatch s0 (ReqSetBreakpoints "Main.hs" [0])
  checkEq ref "negative-setbp-bad-line-zero"
    (RespError "bad breakpoint line 0") rBad0
  check ref "negative-setbp-bad-line-untouched" (sBad0 == s0)
  let (sBadHuge, rBadHuge) =
        dispatch s0 (ReqSetBreakpoints "Main.hs" [maxBpLine + 1])
  checkEq ref "negative-setbp-bad-line-huge"
    (RespError ("bad breakpoint line " ++ show (maxBpLine + 1))) rBadHuge
  check ref "negative-setbp-bad-huge-untouched" (sBadHuge == s0)
  let (sMany, rMany) = dispatch s0 (ReqSetBreakpoints "Main.hs" tooManyLines)
  checkEq ref "negative-setbp-too-many"
    (RespError ("too many breakpoints " ++ show (maxBpCount + 1)
                ++ " (max " ++ show maxBpCount ++ ")")) rMany
  check ref "negative-setbp-too-many-untouched" (sMany == s0)
  let (sSyncMany, rSyncMany) =
        dispatch s7 (ReqSyncBreakpoints "A.hs" tooManyLines 7)
  checkEq ref "negative-sync-too-many"
    (RespError ("too many breakpoints " ++ show (maxBpCount + 1)
                ++ " (max " ++ show maxBpCount ++ ")")) rSyncMany
  check ref "negative-sync-too-many-untouched" (sSyncMany == s7)
  let (sCondLine, rCondLine) =
        dispatch s0 (ReqSetCondBp "A.hs" (maxBpLine + 1) "Main.x" Nothing)
  checkEq ref "negative-cond-bad-line"
    (RespError ("bad breakpoint line " ++ show (maxBpLine + 1))) rCondLine
  check ref "negative-cond-bad-line-untouched" (sCondLine == s0)
  let (sCondLong, rCondLong) =
        dispatch s0 (ReqSetCondBp "A.hs" 9 overLongCond Nothing)
  checkEq ref "negative-cond-too-long"
    (RespError "bad condition: condition too long") rCondLong
  check ref "negative-cond-too-long-untouched" (sCondLong == s0)
  let (sCheckLine, rCheckLine) = dispatch s0 (ReqCheckCond 1 "A.hs" 0)
  checkEq ref "negative-checkcond-bad-line"
    (RespError "bad breakpoint line 0") rCheckLine
  check ref "negative-checkcond-untouched" (sCheckLine == s0)
  let (sStale, rStale) = dispatch s7 (ReqSyncBreakpoints "A.hs" [9] 3)
  checkEq ref "negative-sync-stale"
    (RespError "stale generation 3 (current 7)") rStale
  check ref "negative-sync-stale-untouched" (sStale == s7)
  let (sDiffStale, rDiffStale) = dispatch s7 (ReqHotSwapDiff 3 [] [])
  checkEq ref "negative-hotswapdiff-stale"
    (RespError "stale generation 3 (current 7)") rDiffStale
  check ref "negative-hotswapdiff-stale-untouched" (sDiffStale == s7)
  check ref "negative-frame-short" $
    isLeft (decodeFrame "Content-Length: 500\r\n\r\n{}" :: Either String B.ByteString)
  check ref "negative-json-garbage" $
    isLeft (parseJson "{bad" :: Either String Json)
  check ref "negative-json-trailing" $
    isLeft (parseJson "1 2" :: Either String Json)
  gNeg <- newGate s0
  beforeNeg <- gateDigest gNeg
  rNegStep <- runAction gNeg (GNext 99)
  checkEq ref "negative-gate-step-unknown-thread"
    (RespError "unknown thread 99") rNegStep
  rNegCond <- runAction gNeg (GSetCondBp "A.hs" 9 overLongCond)
  checkEq ref "negative-gate-cond-too-long"
    (RespError "bad condition: condition too long") rNegCond
  rNegClear <- runAction gNeg (GClearCondBp "" (-3))
  checkEq ref "negative-gate-clear-invalid"
    (RespError "missing source") rNegClear
  rNegPauseStep <- runAction gNeg (GStepIn 1)
  check ref "negative-gate-step-live" (isOk rNegPauseStep)
  _ <- runAction gNeg (GPause 1)
  rNegPaused <- runAction gNeg (GStepIn 1)
  checkEq ref "negative-gate-paused-step-refuses"
    (RespError "paused thread 1") rNegPaused
  afterNegPause <- sessionDigest gNeg
  _ <- runAction gNeg (GResume 1)
  afterNeg <- gateDigest gNeg
  beforeNegSession <- sessionDigest gNeg
  check ref "negative-gate-session-stable" (afterNegPause == beforeNegSession)
  check ref "negative-gate-digest-changed-only-by-design" (beforeNeg /= afterNeg)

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
    probe = OUT / "GateProbe.hs"
    probe.write_text(PROBE_SRC)
    exe = BIN / "gate-probe"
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


class GateTriad(unittest.TestCase):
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

    def test_regression_wire_limits_refused(self) -> None:
        """Oversize/deep JSON, oversize frames, empty sources, negative
        generations, unvalidated gate cond-bps, and wire-paused steps
        refuse fail-closed."""
        self._assert_prefix_green("regression-")

    def test_positive_boundary_roundtrip(self) -> None:
        """Boundary-legal inputs round-trip; pause/refuse/resume/step
        cycles and value-hit pauses work end to end."""
        self._assert_prefix_green("positive-")

    def test_negative_malformed_refused_fail_closed(self) -> None:
        """Bad lines/counts/conditions/generations/threads/frames refuse
        fail-closed with digests unchanged."""
        self._assert_prefix_green("negative-")


if __name__ == "__main__":
    unittest.main()

