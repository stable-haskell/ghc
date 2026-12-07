#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC heap tail lowering field-count,
closure packing, and safepoint liveness (w185-10).

Defect (owned files ``native-hs/wasmgc/WasmGcHeapLowering.hs``,
``native-hs/wasmgc/WasmGcClosureLayout.hs`` and
``native-hs/wasmgc/WasmGcRtsSafepoint.hs``): the descriptor gates
pinned declaration shapes but never connected them to use sites.

* ``checkClosureShapes`` pinned the five canonical descriptor
  payloads, yet a lowering pass could still emit ``struct.get`` /
  ``struct.set`` / ``struct.new`` naming an out-of-range type index,
  a non-struct type, or a field index past the declared field count
  while every gate stayed silent.
* ``layoutClosureModule`` exposed the descriptor census as data with
  no packing gate: an empty, sparse, duplicated, absurd-count, or
  ``FUN``-less descriptor list lowered without complaint while
  field-index consumers read the wrong slots.
* ``checkYieldSpill`` (spill discipline) and ``checkWeakRef`` (root
  discipline) never connected: a yield boundary could spill frames
  whose live slots named unregistered handles and both checks still
  passed in isolation.

Fix: ``structFieldCount`` / ``checkStructFieldAccess`` (wired into
``emitProbeBytes`` before any emission),
``maxClosureFields`` / ``checkClosureFieldCounts``, and
``checkSafepointLiveness`` (yield-spill boundary plus per-slot
registration).  All refusals keep their ``heap-lowering:`` /
``refuse-wasmgc:`` / ``rts-safepoint:`` prefixes; no encoder byte
changes, so existing goldens still hold.

Triad (INV-QUAL-007), self-contained Haskell probe over the pure
slices (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: the pinned per-descriptor field counts, probe-wide
  field-access admission, byte-stable probe emission, dense packing
  admission, and registered-root liveness admission;
* positive (+): nested-body field uses, kind/census agreement,
  empty-boundary admission, total field-count projection, and the
  intact tail-call gates;
* negative (-): past-end field indices, non-struct targets, packing
  drift, unregistered live slots, and truncated safepoint bytes --
  every leg fail-closed with the slice prefix.

Failing-first evidence: against the pre-fix sources the negative
plants are admitted by the old gates (``checkClosureShapes`` is
declaration-only, no packing gate exists, and ``checkYieldSpill``
plus ``checkWeakRef`` pass the unregistered-slot boundary in
isolation), while the new entry points do not exist there at all;
after the fix all legs pass.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Mandated make binary (realized store path); ``PATH`` make is the
# fallback.
MANDATED_MAKES = (
    "/nix/store/306s97mvw5slpgg7hnb26xy3dh4xk0-gnumake-4.4.1/bin/make",
    "/nix/store/531m4dgjqpmnq3ljh98yy0-gnumake-4.4.1/bin/make",
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w185 probe: WasmGC heap tail lowering field-count, closure
-- packing, and safepoint liveness triad.
module Main (main) where

import Data.List (isInfixOf)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst
  ( BlockType (..)
  , Instr (..)
  , SubType
  , WasmFunc (..)
  , WasmModule (..)
  , flattenTypes
  )
import WasmGcClosureLayout
  ( ClosureDesc (..)
  , ClosureKind (..)
  , ClosureLayout (..)
  , checkClosureFieldCounts
  , closureKindCounts
  , layoutCensusB3
  , maxClosureFields
  )
import WasmGcHeapLowering
  ( checkClosureShapes
  , checkRecContractive
  , checkReturnCallTypes
  , checkStructFieldAccess
  , checkTailPositions
  , closureHeaderIdx
  , closureRecGroup
  , conStructIdx
  , emitProbeBytes
  , papStructIdx
  , probeHeapModule
  , structFieldCount
  , tailSigIdx
  , thunkStructIdx
  )
import WasmGcRtsSafepoint
  ( FrameKind (..)
  , PollPoint (..)
  , RootDesc (..)
  , RootKind (..)
  , SafepointTable (..)
  , StackFrame (..)
  , checkSafepointLiveness
  , decodeSafepointTable
  , encodeSafepointTable
  , maxLiveSlot
  )

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The flattened canonical descriptor group.
flat :: [SubType]
flat = flattenTypes [closureRecGroup]

-- | A densely packed five-descriptor layout mirroring the canonical
-- group: FUN(1) / THUNK(2) / CON(2) / CON(3) / FUN(0).
goodLayout :: ClosureLayout
goodLayout =
  ClosureLayout
    1
    5
    [ ClosureDesc 0 CK_Fun 1 []
    , ClosureDesc 1 CK_Thunk 2 [0]
    , ClosureDesc 2 CK_Con 2 [0]
    , ClosureDesc 3 CK_Con 3 [0]
    , ClosureDesc 4 CK_Fun 0 []
    ]
    1
    1
    2
    [0]

-- | Live explicit frames: an update frame holding slots 1-2 and a
-- catch frame holding slot 3, both spilled.
liveFrames :: [StackFrame]
liveFrames =
  [ StackFrame 0 FrUpdate [1, 2] 0x00 True
  , StackFrame 1 FrCatch [3] 0x01 True
  ]

-- | The registered roots covering every live slot above.
liveRoots :: [RootDesc]
liveRoots =
  [ RootDesc 1 RootWeak True
  , RootDesc 2 RootWeak True
  , RootDesc 3 RootStable True
  ]

-- | Poll checkpoints for the truncation fixture table.
fixturePolls :: [PollPoint]
fixturePolls = [PollPoint 0 64, PollPoint 1 128]

-- | The truncation fixture table over the live frames.
fixtureTable :: SafepointTable
fixtureTable = SafepointTable fixturePolls liveFrames

-- | Replace one defined function body (by absolute index) with a
-- plant body.
mutateBody :: WasmModule -> Word32 -> [Instr] -> WasmModule
mutateBody wmod idx body =
  wmod {wmFuncs = go 0 (wmFuncs wmod)}
  where
    target :: Int
    target = fromIntegral idx
    go :: Int -> [WasmFunc] -> [WasmFunc]
    go _ [] = []
    go n (func : rest)
      | n == target = func {wfBody = body} : rest
      | otherwise = func : go (n + 1) rest

-- | True when the refusal carries the wanted slice prefix.
isRefusal :: String -> Either String a -> Bool
isRefusal prefix (Left err) = prefix `isInfixOf` err
isRefusal _ (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Positive projections
-- ---------------------------------------------------------------------------

-- | The probe emission verifies with byte-stable output: the new
-- field-count gate runs before emission without changing a byte.
emissionVerifies :: Bool
emissionVerifies =
  case emitProbeBytes probeHeapModule of
    Right (bytes, _) -> BS.length bytes == 243
    Left _ -> False

-- | Struct uses nested in block bodies plus default allocation admit.
nestedAdmits :: Bool
nestedAdmits =
  checkStructFieldAccess flat nestedMod == Right ()
  where
    nestedMod :: WasmModule
    nestedMod =
      mutateBody
        probeHeapModule
        1
        [ I_Block BT_Empty [I_StructGet conStructIdx 1, I_StructSet thunkStructIdx 1]
        , I_StructNewDefault conStructIdx
        , I_StructNew papStructIdx
        ]

-- | The kind totals and the fused B3 census agree on the good layout.
packingAgrees :: Bool
packingAgrees =
  closureKindCounts goodLayout == (2, 2, 1)
    && layoutCensusB3 goodLayout == ((2, 2, 1), [(0, 1), (1, 1), (2, 2), (3, 1)])

-- | An empty boundary and a spilled frame with no live slots admit
-- without roots.
emptyLivenessAdmits :: Bool
emptyLivenessAdmits =
  checkSafepointLiveness [] [] == Right ()
    && checkSafepointLiveness [StackFrame 9 FrApply [] 0x02 True] [] == Right ()
    && checkSafepointLiveness [] [RootDesc 1 RootWeak True] == Right ()

-- | Field counts project totally over the canonical indices.
projectionTotal :: Bool
projectionTotal =
  map (structFieldCount flat) [closureHeaderIdx, conStructIdx, papStructIdx, thunkStructIdx]
    == [Right 1, Right 2, Right 3, Right 2]

-- | The pre-existing tail-call and contractiveness gates still admit
-- the probe module.
tailGatesHold :: Bool
tailGatesHold =
  checkRecContractive [closureRecGroup] == Right ()
    && checkClosureShapes [closureRecGroup] == Right ()
    && checkReturnCallTypes probeHeapModule == Right ()
    && checkTailPositions probeHeapModule == Right ()

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let pastEnd =
        [ asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructGet conStructIdx 2]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 4 [I_StructSet thunkStructIdx 2]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructGet closureHeaderIdx 1]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructGet papStructIdx 3]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1
                [I_Block BT_Empty [I_StructGet conStructIdx 9]]))
        ]
      nonStruct =
        [ asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructGet tailSigIdx 0]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructNew tailSigIdx]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructNewDefault tailSigIdx]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructNew 9999]))
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructGet 9999 0]))
        ]
      packing =
        [ asUnit (checkClosureFieldCounts (goodLayout {clDescs = []}))
        , asUnit
            (checkClosureFieldCounts
              (goodLayout
                {clDescs = [ClosureDesc 0 CK_Fun 1 [], ClosureDesc 2 CK_Con 2 [0]]}))
        , asUnit
            (checkClosureFieldCounts
              (goodLayout
                {clDescs = [ClosureDesc 0 CK_Fun 1 [], ClosureDesc 0 CK_Con 2 [0]]}))
        , asUnit
            (checkClosureFieldCounts
              (goodLayout
                {clDescs = [ClosureDesc 0 CK_Fun 1 [], ClosureDesc 1 CK_Con (maxClosureFields + 1) [0]]}))
        , asUnit
            (checkClosureFieldCounts
              (goodLayout {clDescs = [ClosureDesc 0 CK_Con 1 []]}))
        ]
      unregistered =
        [ asUnit
            (checkSafepointLiveness [StackFrame 0 FrUpdate [7] 0x00 True] liveRoots)
        , asUnit (checkSafepointLiveness liveFrames [])
        , asUnit
            (checkSafepointLiveness
              [StackFrame 0 FrUpdate [1] 0x00 True] [RootDesc 1 RootWeak False])
        , asUnit
            (checkSafepointLiveness
              [StackFrame 0 FrUpdate [1] 0x00 True] [RootDesc 1 RootEphemeronKey True])
        , asUnit
            (checkSafepointLiveness
              [StackFrame 0 FrUpdate [1, 1] 0x00 True] [RootDesc 1 RootWeak True])
        , asUnit
            (checkSafepointLiveness
              [StackFrame 0 FrUpdate [maxLiveSlot + 1] 0x00 True]
              [RootDesc (maxLiveSlot + 1) RootWeak True])
        , asUnit
            (checkSafepointLiveness
              [StackFrame 0 FrUpdate [1] 0x00 False] [RootDesc 1 RootWeak True])
        , asUnit
            (checkSafepointLiveness
              [StackFrame 0 FrUpdate [1] 0x09 True] [RootDesc 1 RootWeak True])
        ]
      encodedTable :: ByteString
      encodedTable = BS.pack (encodeSafepointTable fixtureTable)
      trunc =
        [ asUnit (decodeSafepointTable BS.empty)
        , asUnit (decodeSafepointTable (BS.pack [0x00]))
        , asUnit (decodeSafepointTable (BS.take 3 encodedTable))
        , asUnit (decodeSafepointTable (BS.take (BS.length encodedTable `div` 2) encodedTable))
        , asUnit (decodeSafepointTable (BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]))
        , asUnit (decodeSafepointTable (encodedTable `BS.append` BS.pack [0x00]))
        ]
  results <-
    sequence
      [ check "regression/field-counts-pinned"
          ( structFieldCount flat closureHeaderIdx == Right 1
              && structFieldCount flat conStructIdx == Right 2
              && structFieldCount flat papStructIdx == Right 3
              && structFieldCount flat thunkStructIdx == Right 2
              && isRefusal "heap-lowering:" (asUnit (structFieldCount flat tailSigIdx))
          )
      , check "regression/probe-field-access-admits"
          (checkStructFieldAccess flat probeHeapModule == Right ())
      , check "regression/probe-emission-verifies" emissionVerifies
      , check "regression/layout-packing-admits"
          (checkClosureFieldCounts goodLayout == Right [1, 2, 2, 3, 0])
      , check "regression/liveness-admits"
          (checkSafepointLiveness liveFrames liveRoots == Right ())
      , check "positive/nested-field-access" nestedAdmits
      , check "positive/packing-kind-agreement" packingAgrees
      , check "positive/liveness-empty-admits" emptyLivenessAdmits
      , check "positive/field-projection-total" projectionTotal
      , check "positive/tail-gates-hold" tailGatesHold
      , check "negative/field-index-past-end"
          (all (isRefusal "heap-lowering:") pastEnd)
      , check "negative/non-struct-target"
          (all (isRefusal "heap-lowering:") nonStruct)
      , check "negative/packing-drift"
          (all (isRefusal "refuse-wasmgc:") packing)
      , check "negative/unregistered-live-slot"
          (all (isRefusal "rts-safepoint:") unregistered)
      , check "negative/truncated-safepoint-bytes"
          ((all (isRefusal "rts-safepoint:") trunc)
            && isRefusal "rts-safepoint:"
              (asUnit (decodeSafepointTable (BS.take (BS.length encodedTable - 1) encodedTable))))
      ]
  bytesOk <- writeProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w185 wasmgc tail heap triad"
      exitFailure

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- | Emit the probe module for the external wasmtime leg when
-- W185_WASM_OUT names a path; True when unset.
writeProbeBytes :: IO Bool
writeProbeBytes = do
  mOut <- lookupEnv "W185_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path ->
      case emitProbeBytes probeHeapModule of
        Left err -> do
          hPutStrLn stderr ("bytes emit failed: " ++ err)
          return False
        Right (bytes, _) -> do
          BS.writeFile path bytes
          return True
"""


REGRESSION_LINES = (
    "PASS regression/field-counts-pinned",
    "PASS regression/probe-field-access-admits",
    "PASS regression/probe-emission-verifies",
    "PASS regression/layout-packing-admits",
    "PASS regression/liveness-admits",
)

POSITIVE_LINES = (
    "PASS positive/nested-field-access",
    "PASS positive/packing-kind-agreement",
    "PASS positive/liveness-empty-admits",
    "PASS positive/field-projection-total",
    "PASS positive/tail-gates-hold",
)

NEGATIVE_LINES = (
    "PASS negative/field-index-past-end",
    "PASS negative/non-struct-target",
    "PASS negative/packing-drift",
    "PASS negative/unregistered-live-slot",
    "PASS negative/truncated-safepoint-bytes",
)

BYTES_LINES = ("PASS bytes/emit-ok",)

MAKE_TARGETS = (
    "check-wasmgc-gc-heap",
    "check-wasmgc-closure-slice",
    "check-wasmgc-safepoint",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _make() -> str:
    for cand in MANDATED_MAKES:
        if Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    found = shutil.which("make")
    return found if found else "make"


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the tail-heap probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW185Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    env = dict(os.environ)
    env["W185_WASM_OUT"] = str(tmp / "w185-tail-heap-probe.wasm")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return build, run


def _run_make(target: str, timeout: int) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    env["PINNED_GHC"] = _ghc() or env.get("PINNED_GHC", PINNED_GHC_DEFAULT)
    return subprocess.run(
        [_make(), "--no-print-directory", target],
        capture_output=True, text=True, timeout=timeout, cwd=str(ROOT),
        env=env,
    )


class MbW185Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.wasm_path = tmp / "w185-tail-heap-probe.wasm"
        cls.make_runs = {t: _run_make(t, 900) for t in MAKE_TARGETS}

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: exact failing-first reproducers -----------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited lowering not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- emitted bytes land on disk (engine validation of this probe
    # stays informational inside the slice checks: stock
    # ``wasmtime compile`` rejects the GC/return_call probe typing
    # without feature flags, so no engine assertion lives here) ------

    def test_bytes_emitted(self) -> None:
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w185-tail-heap-probe.wasm")

    # -- multibackend coherence guards --------------------------------

    def test_wasmgc_make_targets(self) -> None:
        for target in MAKE_TARGETS:
            with self.subTest(target=target):
                run = self.make_runs[target]
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"make {target} failed:\n"
                    f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)

