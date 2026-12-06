#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: fabsDouble#/fabsFloat# (w172).

Defect (owned files under ``native-hs/wasmgc/``): the genuine GHC
9.14 ``fabsDouble# :: Double# -> Double#`` and ``fabsFloat# ::
Float# -> Float#`` hit the stock ``unsupported primop`` refusal on
the WasmGC lane. ``max x (negateDouble# x)`` is no substitute: it
keeps the sign of ``-0.0`` and mishandles NaN.

Fix (See Note [Absolute value in WasmGC] in ``MstgToWasmGc``):
``WasmGcAst`` gains ``I_F64Abs`` (``f64.abs``, ``0x99``);
``primSpec`` gains both rows (``f1``; ``Float#`` rides ``f64``);
both verifiers decode ``0x99`` as ``[f64] -> [f64]``; all three
``WasmGcBinaryWriter`` encoders emit it; the five
``WasmGcHeapLowering`` sweeps thread it; ``WasmGcSimOracle`` applies
``abs``; ``PerfWasmgcEmitB3Check`` admits it.

Triad (INV-QUAL-007), self-authored in-memory MSTG fixtures
(INV-TEST-004). Sign/payload-sensitive operands travel as ``i64.const``
words through the reinterpret pair, since an ``f64.const`` literal
re-encodes every NaN canonically.

* regression: abs of -2.5, of -0.0 (becomes +0.0), of a negative
  payload NaN (sign cleared, payload kept), and ``fabsFloat#``;
* positive (+): +1.0, -inf, a negative subnormal word, idempotence,
  numeric truncation after abs, and ``negateDouble#`` still flipping;
* negative (-): bad arities, an Int# operand, ``fabsInt#`` still
  unsupported, ``double2Word#`` of abs(-inf) and of a negative
  operand still trapping, and arms disagreeing on value sorts.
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
-- | w172 probe: fabsDouble#/fabsFloat# (f64.abs).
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

dblR :: MstgRep
dblR = MstgRep "double"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (localIdent name ord) [intR] Nothing

lD :: String -> Integer -> MstgBinder
lD name ord = MstgBinder (localIdent name ord) [dblR] Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

dbl :: String -> MstgArg
dbl hex = MLitArg (DoubleBits hex)

var :: MstgIdent -> MstgArg
var = MVarArg

caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut binder alts = MCase scrut binder (MPrimAlt intR) alts

xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet binder rhs body = MLet False [MstgBind binder rhs] body

thunkOf :: MstgExpr -> MstgRhs
thunkOf = MThunk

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

-- | Bits of fabsDouble# applied to a Double# built from a word. The
-- word travels as an i64.const so NaN payloads and sign bits survive
-- both sim legs (See Note [Absolute value in WasmGC]).
absWord :: String -> Integer -> MstgModule
absWord op w = mkModule [] $
  mlet (lD "d" 1) (thunkOf (xop "castWord64ToDouble#" [num w] [dblR])) $
    mlet (lD "a" 2) (thunkOf (xop op [var (localIdent "d" 1)] [dblR])) $
      xop "castDoubleToWord64#" [var (localIdent "a" 2)] [intR]

-- | Bits of fabs applied to a literal double.
absLit :: String -> String -> MstgModule
absLit op hex = mkModule [] $
  mlet (lD "a" 1) (thunkOf (xop op [dbl hex] [dblR])) $
    xop "castDoubleToWord64#" [var (localIdent "a" 1)] [intR]

-- | Regression: fabsDouble# (-2.5) = 2.5 (0x4004000000000000).
negTwoHalfMod :: MstgModule
negTwoHalfMod = absLit "fabsDouble#" "C004000000000000"

-- | Regression: fabsDouble# (-0.0) = +0.0 (bits 0), unlike max x (-x).
negZeroMod :: MstgModule
negZeroMod = absLit "fabsDouble#" "8000000000000000"

-- | Regression: fabsDouble# clears only the sign of a payload NaN
-- 0xFFF8000000000001 and keeps the payload (no trap, no canonicalise).
negNanMod :: MstgModule
negNanMod = absWord "fabsDouble#" (-2251799813685247)

-- | Regression: fabsFloat# (-2.5) rides the f64 lane.
floatNegMod :: MstgModule
floatNegMod = absLit "fabsFloat#" "C004000000000000"

-- | Positive: fabs of +1.0 is unchanged.
posOneMod :: MstgModule
posOneMod = absLit "fabsDouble#" "3FF0000000000000"

-- | Positive: fabs (-inf) = +inf.
negInfMod :: MstgModule
negInfMod = absLit "fabsDouble#" "FFF0000000000000"

-- | Positive: the negative subnormal word 0x8000000000000001 maps to 1.
negSubMod :: MstgModule
negSubMod = absWord "fabsDouble#" (-9223372036854775807)

-- | Positive: fabs is idempotent (fabs (fabs (-2.5))).
idemMod :: MstgModule
idemMod = mkModule [] $
  mlet (lD "a" 1) (thunkOf (xop "fabsDouble#" [dbl "C004000000000000"] [dblR])) $
    mlet (lD "b" 2) (thunkOf (xop "fabsDouble#" [var (localIdent "a" 1)] [dblR])) $
      xop "castDoubleToWord64#" [var (localIdent "b" 2)] [intR]

-- | Positive: numeric double2Int# of fabs (-7.0) = 7.
truncAbsMod :: MstgModule
truncAbsMod = mkModule [] $
  mlet (lD "a" 1) (thunkOf (xop "fabsDouble#" [dbl "C01C000000000000"] [dblR])) $
    xop "double2Int#" [var (localIdent "a" 1)] [intR]

-- | Positive: negateDouble# still flips (-1.0 -> bits of -1.0 negated = 1.0).
negateStillMod :: MstgModule
negateStillMod = mkModule [] $
  mlet (lD "a" 1) (thunkOf (xop "negateDouble#" [dbl "BFF0000000000000"] [dblR])) $
    xop "castDoubleToWord64#" [var (localIdent "a" 1)] [intR]

-- | Negative: two operands where the table fixes one.
arityMod :: MstgModule
arityMod = mkModule [] $
  xop "fabsDouble#" [dbl "3FF0000000000000", dbl "3FF0000000000000"] [dblR]

-- | Negative: no operands where the table fixes one.
floatArityMod :: MstgModule
floatArityMod = mkModule [] $ xop "fabsFloat#" [] [dblR]

tParam :: MstgBinder
tParam = MstgBinder (localIdent "t" 1) [intR] Nothing

-- | Negative: an Int# variable where the f64 lane is expected.
intOpMod :: MstgModule
intOpMod = mkModule [tParam] $ xop "fabsDouble#" [var (localIdent "t" 1)] [dblR]

-- | Negative: there is no integer abs primop; stays refused.
fabsIntMod :: MstgModule
fabsIntMod = mkModule [] $ xop "fabsInt#" [num 1] [intR]

-- | Negative: abs (-inf) is +inf, which the numeric truncation
-- still traps on.
truncInfMod :: MstgModule
truncInfMod = mkModule [] $
  mlet (lD "a" 1) (thunkOf (xop "fabsDouble#" [dbl "FFF0000000000000"] [dblR])) $
    xop "double2Word#" [var (localIdent "a" 1)] [intR]

-- | Negative: a negative operand still traps in double2Word# without fabs.
truncNegMod :: MstgModule
truncNegMod = mkModule [] $ xop "double2Word#" [dbl "BFF0000000000000"] [intR]

-- | Negative: the f64 result of fabs cannot join an i64 arm in one case.
sortMod :: MstgModule
sortMod = mkModule [tParam] $
  caseInt (MVar (localIdent "t" 1)) (lI "s" 2)
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
        (xop "castDoubleToWord64#" [dbl "3FF0000000000000"] [intR])
    , MstgAlt MDefaultAlt []
        (xop "fabsDouble#" [dbl "3FF0000000000000"] [dblR])
    ]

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

-- | True when the module compiles and verifies but both sim legs
-- trap with the expected fragment (fail closed, never a value).
trapsWith :: MstgModule -> String -> Bool
trapsWith mod_ frag = case compileModule wasmGcProfile mod_ (glob "main") of
  Left _ -> False
  Right wm -> case verifyWasmModule wm of
    Left _ -> False
    Right _ -> case (runWasmModule wm [], runWasmBytes (writeWasm wm) []) of
      (Left e1, Left e2) -> frag `isInfixOf` e1 && frag `isInfixOf` e2
      _ -> False
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

-- | Emit the regression module bytes for the external wasmtime leg
-- when W172_WASM_OUT names a path; always True when unset.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W172_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile negTwoHalfMod (glob "main") of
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
      [ check "regression/abs-neg-2.5" (runVals negTwoHalfMod == Right [4612811918334230528])
      , check "regression/abs-negzero-poszero" (runVals negZeroMod == Right [0])
      , check "regression/abs-neg-payload-nan" (runVals negNanMod == Right [9221120237041090561])
      , check "regression/abs-float-neg-2.5" (runVals floatNegMod == Right [4612811918334230528])
      , check "positive/abs-pos-1.0" (runVals posOneMod == Right [4607182418800017408])
      , check "positive/abs-neginf" (runVals negInfMod == Right [9218868437227405312])
      , check "positive/abs-neg-subnormal" (runVals negSubMod == Right [1])
      , check "positive/abs-idempotent" (runVals idemMod == Right [4612811918334230528])
      , check "positive/abs-then-trunc-7" (runVals truncAbsMod == Right [7])
      , check "positive/negate-still-flips" (runVals negateStillMod == Right [4607182418800017408])
      , check "negative/abs-arity-2" (refusesWith arityMod "primop arity disagrees with operand count")
      , check "negative/abs-float-arity-0" (refusesWith floatArityMod "primop arity disagrees with operand count")
      , check "negative/abs-int-operand" (refusesWith intOpMod "argument sort disagrees (expected double)")
      , check "negative/fabs-int-unsupported" (refusesWith fabsIntMod "unsupported primop: fabsInt#")
      , check "negative/abs-inf-trunc-traps" (trapsWith truncInfMod "invalid conversion to integer")
      , check "negative/trunc-neg-still-traps" (trapsWith truncNegMod "invalid conversion to integer")
      , check "negative/lanes-disagree" (refusesWith sortMod "case alternatives disagree on value sorts")
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w172 fabsDouble#/fabsFloat#"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/abs-neg-2.5",
    "PASS regression/abs-negzero-poszero",
    "PASS regression/abs-neg-payload-nan",
    "PASS regression/abs-float-neg-2.5",
)

POSITIVE_LINES = (
    "PASS positive/abs-pos-1.0",
    "PASS positive/abs-neginf",
    "PASS positive/abs-neg-subnormal",
    "PASS positive/abs-idempotent",
    "PASS positive/abs-then-trunc-7",
    "PASS positive/negate-still-flips",
)

NEGATIVE_LINES = (
    "PASS negative/abs-arity-2",
    "PASS negative/abs-float-arity-0",
    "PASS negative/abs-int-operand",
    "PASS negative/fabs-int-unsupported",
    "PASS negative/abs-inf-trunc-traps",
    "PASS negative/trunc-neg-still-traps",
    "PASS negative/lanes-disagree",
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
    """Build the fabs probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW172Probe.hs"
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
    env["W172_WASM_OUT"] = str(tmp / "w172-abs-probe.wasm")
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


class MbW172Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w172-abs-probe.wasm"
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
            msg="probe did not emit w172-abs-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w172-abs-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the 0x99 module:\n"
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
