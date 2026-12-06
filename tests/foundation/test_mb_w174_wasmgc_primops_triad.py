#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: carry/overflow primop pairs (w174).

Defect (owned files under ``native-hs/wasmgc/``): the genuine GHC
9.14 ``addWordC#``, ``subWordC#``, ``addIntC#``, ``subIntC#`` and
``plusWord2#`` (dual-lane ``(# _, _ #)`` results) hit the stock
``unsupported primop`` refusal on the WasmGC lane.

Fix (See Note [Carry and overflow pairs in WasmGC] in
``MstgToWasmGc``): five ``carryPair`` rows compose the existing
``i64`` add/sub/xor/and/shr_u/lt_u opcodes per lane, in the same
dual-lane path as ``quotRemInt#``. No new opcode, so verifiers,
writer, heap lowering and sim oracle already cover the output; the
sim and binary-decoded legs must agree on every probe.

Triad (INV-QUAL-007), self-authored in-memory MSTG fixtures:

* regression: ``maxBound + 1`` / ``0 - 1`` carries, signed overflow;
* positive (+): no-carry, boundary and ``plusWord2#`` high-first order;
* negative (-): bad arities, a Double# operand, ``timesWord2#`` and
  ``timesInt2#`` (128-bit products) still refused.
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
    "/nix/store/306s97mvw5slpgg7hnb26xy37dhy4xk0-gnumake-4.4.1/bin/make",
    "/nix/store/531m4zdgqpmnqnfqi19y3lj4kh98yy0-gnumake-4.4.1/bin/make",
)

# wasmtime 47 on this host; ``$WASMTIME`` and ``PATH`` win when
# present (mirrors the PINNED_GHC convention above).
WASMTIME_DEFAULT = (
    "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3"
    "/bin/wasmtime"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w174 probe: carry/overflow primop pairs (i64 composition).
module Main (main) where

import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcBinaryWriter (writeWasm)
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
import WasmGcVerifier (verifyWasmModule)

intR :: MstgRep
intR = MstgRep "int"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

dblR :: MstgRep
dblR = MstgRep "double"

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

mkModule :: [MstgBinder] -> MstgExpr -> MstgModule
mkModule params body =
  MstgModule
    { mstgUnit = "main"
    , mstgName = "Main"
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind
                (bnd (glob "main") [])
                (MClosure "updatable" "dont-care" [] params body (Just [intR]) Nothing)
            ]
        ]
    }

-- | One lane of a dual-lane primop applied to two literals
-- (See Note [Carry and overflow pairs in WasmGC]).
lane :: String -> Integer -> Integer -> Int -> MstgModule
lane op a b which = mkModule [] $
  MCase (xop op [num a, num b] [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
    [ MstgAlt MDefaultAlt
        [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]]
        (MVar (localIdent (if which == 0 then "x" else "y") (fromIntegral (which + 1))))
    ]

arityMod :: MstgModule
arityMod = mkModule [] $
  MCase (xop "addWordC#" [num 1] [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
    [MstgAlt MDefaultAlt [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]] (MVar (localIdent "x" 1))]

arityThreeMod :: MstgModule
arityThreeMod = mkModule [] $
  MCase (xop "plusWord2#" [num 1, num 2, num 3] [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
    [MstgAlt MDefaultAlt [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]] (MVar (localIdent "x" 1))]

-- | A Double#-sorted variable where the i64 lane is expected.
doubleOperandMod :: MstgModule
doubleOperandMod = mkModule [] $
  MLet False
    [ MstgBind
        (MstgBinder (localIdent "d" 1) [dblR] Nothing)
        (MThunk (xop "castWord64ToDouble#" [num 1] [dblR]))
    ]
    (MCase (xop "addIntC#" [MVarArg (localIdent "d" 1), num 1] [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
      [MstgAlt MDefaultAlt [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]] (MVar (localIdent "x" 1))])

wideMod :: String -> MstgModule
wideMod op = mkModule [] $
  MCase (xop op [num 1, num 2] [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
    [MstgAlt MDefaultAlt [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]] (MVar (localIdent "x" 1))]

runVals :: MstgModule -> Either String [Integer]
runVals mod_ = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> Left err
  Right wm -> case verifyWasmModule wm of
    Left verr -> Left ("verify: " ++ verr)
    Right _ -> case (runWasmModule wm [], runWasmBytes (writeWasm wm) []) of
      (Right o1, Right o2)
        | outValues o1 == outValues o2 -> Right (outValues o1)
        | otherwise -> Left "sim/bytes disagree"
      (Left e, _) -> Left ("sim: " ++ e)
      (_, Left e) -> Left ("bytes: " ++ e)

refusesWith :: MstgModule -> String -> Bool
refusesWith mod_ frag = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> frag `isInfixOf` err
  Right _ -> False
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

-- | Emit a module for the external wasmtime leg when W174_WASM_OUT
-- names a path; True when unset. The overflow flag lane exercises
-- xor, and, shr_u and add together.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W174_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile (lane "addIntC#" 1 2 1) (glob "main") of
      Left err -> do
        hPutStrLn stderr ("bytes emit failed: " ++ err)
        return False
      Right wm -> case verifyWasmModule wm of
        Left verr -> do
          hPutStrLn stderr ("bytes verify failed: " ++ verr)
          return False
        Right _ -> do
          BS.writeFile path (writeWasm wm)
          return True

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/addWordC#-carry-flag" (runVals (lane "addWordC#" (-1) 1 1) == Right [1])
      , check "regression/addWordC#-wraps-value" (runVals (lane "addWordC#" (-1) 1 0) == Right [0])
      , check "regression/subWordC#-borrow-flag" (runVals (lane "subWordC#" 0 1 1) == Right [1])
      , check "regression/addIntC#-overflow-flag" (runVals (lane "addIntC#" 9223372036854775807 1 1) == Right [1])
      , check "regression/subIntC#-overflow-flag" (runVals (lane "subIntC#" (-9223372036854775808) 1 1) == Right [1])
      , check "regression/plusWord2#-high-word" (runVals (lane "plusWord2#" (-1) (-1) 0) == Right [1])
      , check "positive/addWordC#-no-carry" (runVals (lane "addWordC#" 2 3 1) == Right [0])
      , check "positive/addWordC#-value" (runVals (lane "addWordC#" 2 3 0) == Right [5])
      , check "positive/subWordC#-no-borrow" (runVals (lane "subWordC#" 5 3 1) == Right [0])
      , check "positive/subWordC#-value" (runVals (lane "subWordC#" 5 3 0) == Right [2])
      , check "positive/addIntC#-no-overflow" (runVals (lane "addIntC#" 9223372036854775807 (-1) 1) == Right [0])
      , check "positive/addIntC#-negative-overflow" (runVals (lane "addIntC#" (-9223372036854775808) (-1) 1) == Right [1])
      , check "positive/addIntC#-value-wraps" (runVals (lane "addIntC#" 9223372036854775807 1 0) == Right [-9223372036854775808])
      , check "positive/subIntC#-no-overflow" (runVals (lane "subIntC#" (-1) 9223372036854775807 1) == Right [0])
      , check "positive/subIntC#-positive-overflow" (runVals (lane "subIntC#" 9223372036854775807 (-1) 1) == Right [1])
      , check "positive/subIntC#-value" (runVals (lane "subIntC#" 10 3 0) == Right [7])
      , check "positive/plusWord2#-no-carry-high" (runVals (lane "plusWord2#" 1 2 0) == Right [0])
      , check "positive/plusWord2#-low-word" (runVals (lane "plusWord2#" (-1) (-1) 1) == Right [-2])
      , check "positive/plusWord2#-carry-from-one" (runVals (lane "plusWord2#" (-1) 1 0) == Right [1])
      , check "negative/arity-1" (refusesWith arityMod "primop arity disagrees with operand count")
      , check "negative/arity-3" (refusesWith arityThreeMod "primop arity disagrees with operand count")
      , check "negative/double-operand" (refusesWith doubleOperandMod "argument sort disagrees (expected int)")
      , check "negative/timesWord2-unsupported" (refusesWith (wideMod "timesWord2#") "unsupported primop: timesWord2#")
      , check "negative/timesInt2-unsupported" (refusesWith (wideMod "timesInt2#") "unsupported primop: timesInt2#")
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w174 carry/overflow pairs"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/addWordC#-carry-flag",
    "PASS regression/addWordC#-wraps-value",
    "PASS regression/subWordC#-borrow-flag",
    "PASS regression/addIntC#-overflow-flag",
    "PASS regression/subIntC#-overflow-flag",
    "PASS regression/plusWord2#-high-word",
)

POSITIVE_LINES = (
    "PASS positive/addWordC#-no-carry",
    "PASS positive/addWordC#-value",
    "PASS positive/subWordC#-no-borrow",
    "PASS positive/subWordC#-value",
    "PASS positive/addIntC#-no-overflow",
    "PASS positive/addIntC#-negative-overflow",
    "PASS positive/addIntC#-value-wraps",
    "PASS positive/subIntC#-no-overflow",
    "PASS positive/subIntC#-positive-overflow",
    "PASS positive/subIntC#-value",
    "PASS positive/plusWord2#-no-carry-high",
    "PASS positive/plusWord2#-low-word",
    "PASS positive/plusWord2#-carry-from-one",
)

NEGATIVE_LINES = (
    "PASS negative/arity-1",
    "PASS negative/arity-3",
    "PASS negative/double-operand",
    "PASS negative/timesWord2-unsupported",
    "PASS negative/timesInt2-unsupported",
)

BYTES_LINES = ("PASS bytes/emit-ok",)

MAKE_TARGETS = (
    "check-wasmgc-canonical-e2e",
    "check-wasmgc-phase2",
    "check-wasmgc-array-simd",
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


def _wasmtime() -> str | None:
    """Resolve wasmtime 47, or None (the wasmtime leg skips)."""
    candidates = [os.environ.get("WASMTIME"), shutil.which("wasmtime"),
                  WASMTIME_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the carry probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW174Probe.hs"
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
    env["W174_WASM_OUT"] = str(tmp / "w174-carry-probe.wasm")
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


class MbW174Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w174-carry-probe.wasm"
        cls.make_runs = {t: _run_make(t, 900) for t in MAKE_TARGETS}

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact failing-first shapes now lower --------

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

    # -- emitted bytes validate under the real engine ----------------

    def test_bytes_emitted(self) -> None:
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w174-carry-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w174-carry-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the carry/overflow module:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    # -- multibackend coherence guards -------------------------------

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
