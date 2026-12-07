#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC writer/heap/array-SIMD totality (w204-03).

Audits four owned modules (``native-hs/wasmgc/``) for strict
``-Wall -Werror -Wcompat`` totality across GHC 9.8.4 + 9.14, zero
partial Prelude calls, and fail-closed LEB128 / section / heap /
SIMD-alignment refusals:

* ``WasmGcAst``: ``lookupSubType`` / ``funcTypeOf`` indexed with the
  partial ``(!!)`` landmine (INV-QUAL-004) -- one adjacent guard edit
  away from a crash.  Both now ride the total ``indexList``
  (``drop`` + match) probe with byte-identical results.
* ``WasmGcBinaryWriter`` / ``WasmGcArraySimd``: the B11 linear passes
  (``dedupeFuncTypesB11``, ``assignImportTypesB11``,
  ``canonVecTableB11``) accumulated through lazy ``Prelude.foldl`` --
  a space-leak risk on large tables.  All three now use strict
  ``Data.List.foldl'`` via ``import qualified Data.List (foldl')``
  (GHC 9.8.4 + 9.14 compatible), with identical outputs.
* ``WasmGcHeapLowering``: audited clean -- total ``lookupSubIdx``
  helper, explicit constructor matches, ``foldr`` only, every
  descriptor/field/tail refusal already fail-closed.

INV-QUAL-007 triad mapping (all legs live in this module,
self-contained Haskell probe over the pure slices, INV-TEST-004
scope discipline -- no benchmark emitters):

* regression: the total-index boundary contract (the new ``indexList``
  entry point, absent pre-fix), strict-fold agreement between each
  reference and B11 twin, byte-stable probe emission, and the intact
  closure/tail gates;
* positive (+): flatten/tail-census/subtype-closure agreement,
  array/SIMD codec round-trips, the memmove copy model, and boxed
  i31 boundary admission;
* negative (-): i31 overflow, SIMD align/mask violations, copy
  out-of-bounds, heap edge/shape violations, writer const-bound and
  section-order refusals, and truncated LEB128 -- every leg
  fail-closed with the slice prefix.

Failing-first evidence: pre-fix sources expose the partial ``(!!)``
indexing and lazy ``foldl`` accumulation the new legs pin (the
``indexList`` entry point does not exist there at all); post-fix all
legs pass with byte-identical emission.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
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

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w204 probe: WasmGC writer/heap/array-SIMD totality triad.
module Main (main) where

import Data.List (isInfixOf, sort)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import qualified Data.Set as Set

import WasmGcAst
  ( FuncType (..)
  , Instr (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmImport (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , SubType
  , flattenTypes
  , flattenTypesB3
  , funcTypeOf
  , indexList
  , lookupSubType
  )
import WasmGcBinaryWriter
  ( assignImportTypes
  , assignImportTypesB11
  , dedupeFuncTypes
  , dedupeFuncTypesB11
  , isCanonicalOrder
  , planSections
  , remapFuncTypeIdx
  , remapFuncTypeIdxB11
  , writeWasmEither
  )
import WasmGcHeapLowering
  ( boxI31
  , checkAcyclicB11
  , checkBrOnCastEdge
  , checkClosureShapes
  , checkRecContractive
  , checkReturnCallTypes
  , checkStructFieldAccess
  , checkTailPositions
  , closureHeaderIdx
  , closureRecGroup
  , collectTailSites
  , collectTailSitesB11
  , conStructIdx
  , emitProbeBytes
  , heapSupersClosure
  , heapSupersClosureB11
  , isHeapSubtype
  , isHeapSubtypeB11
  , probeHeapModule
  , structFieldCount
  , tailSigIdx
  )
import WasmGcArraySimd
  ( ArrayElem (..)
  , ArrayOp (..)
  , ArrayVal (..)
  , CopyOrder (..)
  , CopySpec (..)
  , NullGuard (..)
  , SimdVec (..)
  , SimdWidth (..)
  , VecArith (..)
  , canonVecTable
  , canonVecTableB11
  , checkArrayAccess
  , checkArrayCopyBounds
  , checkArrayOp
  , checkCopyWidths
  , checkPrimopTable
  , checkPrimopTableB11
  , checkStoreVal
  , checkVec
  , decodeArrayOpAll
  , decodeArrayOpAt
  , decodeVecAll
  , decodeVecAt
  , encodeArrayOp
  , encodeVec
  , encodeVecBytesB3
  , simArrayCopy
  )

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The flattened canonical descriptor group.
flat :: [SubType]
flat = flattenTypes [closureRecGroup]

-- | The shared tail-call signature in 'FuncType' form.
tailSig :: FuncType
tailSig = FuncType [VT_I32] [VT_I32]

-- | Duplicated function-type descriptors: the third repeats the first.
dupSigs :: [FuncType]
dupSigs = [tailSig, FuncType [] [VT_I32], tailSig]

-- | One import naming an already-flattened signature.
oneImp :: [WasmImport]
oneImp = [WasmImport "env" "f" tailSig]

-- | Duplicated vector descriptors: positions 0 and 2 agree.
dupVecs :: [SimdVec]
dupVecs = [VecOp VAdd W32x4, VecSplat W32x4, VecOp VAdd W32x4]

-- | Sample vectors covering arithmetic, splat, shuffle, and memargs.
sampleVecs :: [SimdVec]
sampleVecs =
  [ VecOp VAdd W32x4
  , VecOp VMul W64x2
  , VecOp VSub WF64x2
  , VecSplat W32x4
  , VecShuffle [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23]
  , VecLoad 2 0
  , VecStore 2 16
  ]

-- | Sample array operations covering every constructor.
sampleOps :: [ArrayOp]
sampleOps =
  [ ArrNewDefault 1
  , ArrGet 1
  , ArrGetS 1
  , ArrGetU 1
  , ArrSet 1
  , ArrLen
  , ArrCopy 1 1
  ]

-- | Forward-overlapping same-buffer copy: destination starts strictly
-- inside the source range, so the model descends from the last lane.
overlapSpec :: CopySpec
overlapSpec =
  CopySpec True 4 4 0 1 2

-- | Disjoint same-buffer copy: ascending from the first lane.
ascSpec :: CopySpec
ascSpec =
  CopySpec True 4 4 0 2 2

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

-- | The strict B11 folds agree byte-for-byte with the reference folds.
foldsAgree :: Bool
foldsAgree =
  dedupeFuncTypes dupSigs == dedupeFuncTypesB11 dupSigs
    && assignImportTypes flat oneImp == assignImportTypesB11 flat oneImp
    && assignImportTypes flat [] == assignImportTypesB11 flat []
    && canonVecTable dupVecs == canonVecTableB11 dupVecs
    && remapFuncTypeIdx [0, 1, 0] 2 == Right 0
    && remapFuncTypeIdxB11 [0, 1, 0] 2 == Right 0

-- | The linear tail census carries the same multiset as the reference.
censusAgrees :: Bool
censusAgrees =
  let bodies = concatMap wfBody (wmFuncs probeHeapModule)
  in sort (map show (collectTailSites bodies))
      == sort (map show (collectTailSitesB11 bodies))
      && not (null (collectTailSites bodies))

-- | The B11 subtype closure agrees with the reference membership set.
closureAgrees :: Bool
closureAgrees =
  sort (heapSupersClosure flat conStructIdx)
    == Set.toAscList (heapSupersClosureB11 flat conStructIdx)
    && isHeapSubtype flat conStructIdx closureHeaderIdx
    && isHeapSubtypeB11 flat conStructIdx closureHeaderIdx
    && not (isHeapSubtype flat closureHeaderIdx conStructIdx)
    && checkAcyclicB11 flat == Right ()

-- | Every sample vector encodes identically through the B3 builder
-- and round-trips through the decoders.
codecRoundTrips :: Bool
codecRoundTrips =
  all (\v -> encodeVecBytesB3 v == encodeVec v) sampleVecs
    && all roundTrips sampleVecs
    && decodeVecAll (BS.pack (concatMap encodeVec sampleVecs))
      == Right sampleVecs
    && decodeArrayOpAll (BS.pack (concatMap encodeArrayOp sampleOps))
      == Right sampleOps
  where
    roundTrips :: SimdVec -> Bool
    roundTrips v =
      decodeVecAt (BS.pack (encodeVec v)) 0 == Right (v, length (encodeVec v))

-- | The pure copy model pins memmove order in both directions.
memmovePins :: Bool
memmovePins =
  checkArrayCopyBounds overlapSpec == Right CopyDesc
    && checkArrayCopyBounds ascSpec == Right CopyAsc
    && simArrayCopy [1, 2, 3, 4] overlapSpec == Right [1, 1, 2, 4]
    && simArrayCopy [1, 2, 3, 4] ascSpec == Right [1, 2, 1, 2]

-- | Boxed i31 admits both boundary values.
i31BoundaryAdmits :: Bool
i31BoundaryAdmits =
  boxI31 (-(2 ^ (30 :: Int))) == Right (fromInteger (-(2 ^ (30 :: Int))))
    && boxI31 (2 ^ (30 :: Int) - 1) == Right (fromInteger (2 ^ (30 :: Int) - 1))

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let i31neg =
        [ asUnit (boxI31 (-(2 ^ (30 :: Int)) - 1))
        , asUnit (boxI31 (2 ^ (30 :: Int)))
        ]
      simdneg =
        [ asUnit (checkVec (VecLoad 5 0))
        , asUnit (checkVec (VecStore 9 0))
        , asUnit (checkVec (VecShuffle (replicate 15 0)))
        , asUnit (checkVec (VecShuffle (replicate 16 32)))
        , asUnit (decodeVecAt BS.empty 0)
        , asUnit (decodeVecAt (BS.pack [0x00]) 0)
        , asUnit
            (decodeVecAll
              (BS.pack (encodeVec (VecOp VAdd W32x4) ++ [0x00])))
        ]
      copyneg =
        [ asUnit
            (checkArrayCopyBounds
              (CopySpec True 4 4 (-1) 0 1))
        , asUnit
            (checkArrayCopyBounds
              (CopySpec True 4 4 3 0 2))
        , asUnit
            (checkArrayCopyBounds
              (CopySpec True 4 4 0 3 2))
        , asUnit
            (simArrayCopy [1, 2, 3, 4]
              (CopySpec False 4 4 0 0 2))
        , asUnit
            (simArrayCopy [1, 2, 3]
              (CopySpec True 4 4 0 0 2))
        , asUnit
            (simArrayCopy [1, 2, 3, 4]
              (CopySpec True 4 4 0 0 (-1)))
        ]
      heapneg =
        [ asUnit (checkBrOnCastEdge flat tailSigIdx conStructIdx)
        , asUnit (checkBrOnCastEdge flat conStructIdx tailSigIdx)
        , asUnit (checkBrOnCastEdge flat 9999 conStructIdx)
        , asUnit
            (checkStructFieldAccess flat
              (mutateBody probeHeapModule 1 [I_StructGet conStructIdx 2]))
        , asUnit (structFieldCount flat tailSigIdx)
        , asUnit (structFieldCount flat 9999)
        ]
      arrayneg =
        [ asUnit (checkArrayAccess Unguarded (ArrGet 0))
        , asUnit (checkArrayAccess Unguarded (ArrCopy 0 0))
        , asUnit (checkArrayOp 0 (ArrGet 0))
        , asUnit (checkStoreVal ArrW8 ValRef)
        , asUnit (checkCopyWidths ArrW8 ArrW64)
        , asUnit (checkCopyWidths (ArrRef 0) ArrW8)
        ]
      writerneg =
        [ asUnit
            (writeWasmEither
              (mutateBody probeHeapModule 0 [I_I32Const (2 ^ (31 :: Int))]))
        , asUnit
            (writeWasmEither
              (mutateBody probeHeapModule 0 [I_I64Const (2 ^ (63 :: Int))]))
        , asUnit (decodeArrayOpAt BS.empty 0)
        , asUnit (decodeArrayOpAt (BS.pack [0x00]) 0)
        , asUnit (decodeArrayOpAt (BS.pack [0xFB]) 0)
        , asUnit
            (decodeArrayOpAll
              (BS.pack (concatMap encodeArrayOp sampleOps ++ [0x00])))
        ]
  results <-
    sequence
      [ check "regression/total-index-boundary"
          ( indexList [10, 20, 30 :: Int] 0 == Just 10
              && indexList [10, 20, 30 :: Int] 2 == Just 30
              && indexList [10, 20, 30 :: Int] 3 == (Nothing :: Maybe Int)
              && indexList [10, 20, 30 :: Int] (-1) == (Nothing :: Maybe Int)
              && lookupSubType probeHeapModule 999 == Nothing
              && funcTypeOf probeHeapModule 0 == Just tailSig
              && funcTypeOf probeHeapModule 999 == Nothing
          )
      , check "regression/writer-linear-fold-agrees" foldsAgree
      , check "regression/probe-emission-bytes"
          ( case emitProbeBytes probeHeapModule of
              Right (bytes, summary) ->
                BS.length bytes == 243
                  && sumTypeCount summary == 5
                  && sumFuncCount summary == 5
              Left _ -> False
          )
      , check "regression/heap-closure-gates-admit"
          ( checkRecContractive [closureRecGroup] == Right ()
              && checkClosureShapes [closureRecGroup] == Right ()
              && checkReturnCallTypes probeHeapModule == Right ()
              && checkTailPositions probeHeapModule == Right ()
              && checkPrimopTable == Right ()
              && checkPrimopTableB11 == Right ()
          )
      , check "positive/flatten-agrees"
          (flattenTypes [closureRecGroup] == flattenTypesB3 [closureRecGroup])
      , check "positive/tail-census-agrees" censusAgrees
      , check "positive/subtype-closure-agrees" closureAgrees
      , check "positive/simd-codec-roundtrip" codecRoundTrips
      , check "positive/copy-memmove-model" memmovePins
      , check "positive/i31-box-boundary" i31BoundaryAdmits
      , check "negative/i31-overflow"
          (all (isRefusal "heap-lowering:") i31neg)
      , check "negative/simd-align-mask"
          (all (isRefusal "array-simd:") simdneg)
      , check "negative/copy-out-of-bounds"
          (all (isRefusal "array-simd:") copyneg)
      , check "negative/heap-edge-refusals"
          (all (isRefusal "heap-lowering:") heapneg)
      , check "negative/array-guard-width"
          (all (isRefusal "array-simd:") arrayneg)
      , check "negative/writer-const-and-section"
          ( all (isRefusal "writer:") (take 2 writerneg)
              && all (isRefusal "array-simd:") (drop 2 writerneg)
              && not (isCanonicalOrder [(3, [1]), (1, [1])])
              && isCanonicalOrder (planSections [(3, [1]), (1, [1])])
              && planSections [(1, []), (3, [9])] == [(3, [9])]
          )
      ]
  bytesOk <- writeProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w204 wasmgc writer heap triad"
      exitFailure

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- | Emit the probe module when W204_WASM_OUT names a path; True when
-- unset.
writeProbeBytes :: IO Bool
writeProbeBytes = do
  mOut <- lookupEnv "W204_WASM_OUT"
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
    "PASS regression/total-index-boundary",
    "PASS regression/writer-linear-fold-agrees",
    "PASS regression/probe-emission-bytes",
    "PASS regression/heap-closure-gates-admit",
)

POSITIVE_LINES = (
    "PASS positive/flatten-agrees",
    "PASS positive/tail-census-agrees",
    "PASS positive/subtype-closure-agrees",
    "PASS positive/simd-codec-roundtrip",
    "PASS positive/copy-memmove-model",
    "PASS positive/i31-box-boundary",
)

NEGATIVE_LINES = (
    "PASS negative/i31-overflow",
    "PASS negative/simd-align-mask",
    "PASS negative/copy-out-of-bounds",
    "PASS negative/heap-edge-refusals",
    "PASS negative/array-guard-width",
    "PASS negative/writer-const-and-section",
)

BYTES_LINES = ("PASS bytes/emit-ok",)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    This probe links only base/bytestring/containers, so the flag is
    unused here, but every ``tests/foundation`` harness centralizes it
    so Linux (``sys.platform.startswith('linux')``) legs never drop it.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    return env


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the w204 probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW204Probe.hs"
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
         *_ghc_link_opts(),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        env=_env(),
    )
    if build.returncode != 0:
        return build, build
    env = _env()
    env["W204_WASM_OUT"] = str(tmp / "w204-probe.wasm")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return build, run


class MbW204Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w204-probe.wasm"

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: total-index and strict-fold audit pins ---------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited slice not -Wall -Werror "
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

    # -- emitted bytes land on disk ----------------------------------

    def test_bytes_emitted(self) -> None:
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w204-probe.wasm")

    # -- build-hygiene guard: tempdir -outputdir containment ---------

    def test_no_build_artifacts_under_native_hs(self) -> None:
        """The probe build must leave zero ``.hi``/``.o`` under ``native-hs/``."""
        strays = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.is_file() and p.suffix in (".hi", ".o"))
        self.assertEqual(strays, [])

    # -- portability guards ------------------------------------------

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


if __name__ == "__main__":
    unittest.main(verbosity=2)

