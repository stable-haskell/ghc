#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: unsigned float-to-word conversions (w165).

Defect (fixed in this slice, owned files under
``native-hs/wasmgc/``): the two unsigned ``f64``-to-``i64``
truncations genuine ``.hs`` float/word code needs --
``double2Word#`` and ``float2Word#`` (both in the JVM lane sets
beside the signed ``double2Int#``/``float2Int#`` twins) -- hit the
stock ``unsupported primop`` refusal on the WasmGC lane, while the
signed twins, the inverse ``word2Double#``/``word2Float#``
(``i64.trunc_f64_s``/``f64.convert_i64_u``), and the JVM lane sets
(``JvmPrimopLower.doubleConvOpSet``) already cover the family: a
pure multibackend parity gap. Every ``Word#`` above ``maxBound ::
Int`` (in particular the whole ``[2^63, 2^64)`` range) was
unrepresentable through the conversion lane.

Fix (same owned tree, see Note [Float-word conversions in WasmGC]
in ``MstgToWasmGc``):

* ``WasmGcAst`` gains ``I_I64TruncUF64``; ``MstgToWasmGc.primSpec``
  gains the two ``f2i`` rows (one ``f64`` lane in, one ``i64`` lane
  out -- ``Word#`` rides ``i64`` exactly like ``Int#``) so the
  data-driven table, both sort gates, and the arity gate cover them
  with no per-site special-casing;
* ``WasmGcVerifier`` + ``WasmGcPhase2Verifier`` decode ``0xB1`` and
  check it as ``[f64] -> [i64]``; ``WasmGcBinaryWriter`` encodes it
  on all three paths (validity check, ``encInstr``,
  ``encInstrAppendB9``, ``putInstrB3``); ``WasmGcHeapLowering``
  threads it through all five sweeps; ``WasmGcSimOracle`` decodes
  ``0xB1`` and evaluates the unsigned WebAssembly semantics (trap
  on NaN, negatives, and magnitudes at or above ``2^64``; the bit
  pattern wraps into ``VI64`` modulo ``2^64``);
* ``PerfWasmgcEmitB3Check`` admits the new instruction to the
  encoder-agreement corpus. ``native-hs/clr/`` and ``native-hs/llvm/``
  are untouched in this slice.

Triad layout (INV-QUAL-007), all on self-authored in-memory MSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: the exact failing-first shapes -- ``double2Word#``
  over ``200.0``, the ``int2Float#``/``divideFloat#``/``float2Word#``
  chain over ``65.9``, the ``2^63`` wrap (``-9223372036854775808``
  as the signed ``i64`` reading of ``0x8000000000000000``), and the
  ``plusFloat#``/``float2Word#`` widened-``Float#`` chain --
  compile, verify and simulate to the expected values (refused
  before the fix);
* positive (+): truncation-toward-zero (``399/100 = 3.99 -> 3``,
  ``1/2 = 0.5 -> 0``), zero, the maximum exactly-representable
  integer (``2^53 - 1``), an above-32-bit magnitude
  (``10000000001/2 = 5000000000.5 -> 5000000000``), the
  ``int2Double#``/``word2Double#`` round trips, and two conversions
  summed through ``+#``;
* negative (-): bad arities on both new spellings, an ``Int#``
  operand where the ``f64`` lane is expected, plus four
  fail-closed traps -- NaN, a negative, ``2^64``, and the signed
  twin ``double2Int#`` trapping on the same ``2^63`` input the
  unsigned lane wraps (the lane-difference pin).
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

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w165 probe: unsigned float-to-word conversions.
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

flt :: String -> MstgArg
flt hex = MLitArg (FloatBits hex)

var :: MstgIdent -> MstgArg
var = MVarArg

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

dop :: String -> [MstgArg] -> MstgExpr
dop op args = MOp (MPrimOp op) args [dblR] Nothing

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

-- | Regression: double2Int#'s unsigned twin over 200.0.
roundMod :: MstgModule
roundMod = mkModule [] $ xop "double2Word#" [dbl "4069000000000000"] [intR]

-- | Regression: Float# rides f64 (See Note [Float widening]), so the
-- int2Float#/divideFloat#/float2Word# chain over 659/10 = 65.9
-- truncates to 65.
floatMod :: MstgModule
floatMod = mkModule [] $
  mlet (lD "f" 1) (thunkOf (xop "int2Float#" [num 659] [dblR])) $
    mlet (lD "t" 2) (thunkOf (xop "int2Float#" [num 10] [dblR])) $
      mlet (lD "q" 3) (thunkOf (dop "divideFloat#" [var (localIdent "f" 1), var (localIdent "t" 2)])) $
        xop "float2Word#" [var (localIdent "q" 3)] [intR]

-- | Regression: 2^63 is out of the signed lane but in range for the
-- unsigned lane; the i64 bit pattern 0x8000000000000000 reads back
-- as -9223372036854775808 through the signed VI64 value channel.
wideMod :: MstgModule
wideMod = mkModule [] $ xop "double2Word#" [num 9223372036854775808] [intR]

-- | Regression: plusFloat#(1.0f, 2.0f) = 3.0 through float2Word#.
plusMod :: MstgModule
plusMod = mkModule [] $
  mlet (lD "s" 1) (thunkOf (dop "plusFloat#" [flt "3F800000", flt "40000000"])) $
    xop "float2Word#" [var (localIdent "s" 1)] [intR]

-- | Positive: 399/100 = 3.99 truncates toward zero to 3.
truncMod :: MstgModule
truncMod = mkModule [] $
  mlet (lD "x" 1) (thunkOf (dop "/##" [num 399, num 100])) $
    xop "double2Word#" [var (localIdent "x" 1)] [intR]

-- | Positive: zero converts to zero.
zeroMod :: MstgModule
zeroMod = mkModule [] $ xop "double2Word#" [num 0] [intR]

-- | Positive: 2^53 - 1 is the largest exactly-representable
-- integer and converts exactly.
maxExactMod :: MstgModule
maxExactMod = mkModule [] $ xop "double2Word#" [num 9007199254740991] [intR]

-- | Positive: 10000000001/2 = 5000000000.5 truncates to 5000000000,
-- above the 32-bit range (a 64-bit lane pin).
above32Mod :: MstgModule
above32Mod = mkModule [] $
  mlet (lD "h" 1) (thunkOf (dop "/##" [num 10000000001, num 2])) $
    xop "double2Word#" [var (localIdent "h" 1)] [intR]

-- | Positive: 1/2 = 0.5 truncates toward zero to 0.
fracZeroMod :: MstgModule
fracZeroMod = mkModule [] $
  mlet (lD "h" 1) (thunkOf (dop "/##" [num 1, num 2])) $
    xop "double2Word#" [var (localIdent "h" 1)] [intR]

-- | Positive: int2Double# then double2Word# round-trips small
-- integers.
roundtripMod :: MstgModule
roundtripMod = mkModule [] $
  mlet (lD "d" 1) (thunkOf (xop "int2Double#" [num 200] [dblR])) $
    xop "double2Word#" [var (localIdent "d" 1)] [intR]

-- | Positive: word2Double# then double2Word# round-trips small
-- words.
wordRoundMod :: MstgModule
wordRoundMod = mkModule [] $
  mlet (lD "w" 1) (thunkOf (xop "word2Double#" [num 200] [dblR])) $
    xop "double2Word#" [var (localIdent "w" 1)] [intR]

-- | Positive: two conversions summed through +# (200 + 3 = 203).
combinedMod :: MstgModule
combinedMod = mkModule [] $
  mlet (lD "x" 1) (thunkOf (dop "/##" [num 399, num 100])) $
    mlet (lI "a" 2) (thunkOf (xop "double2Word#" [dbl "4069000000000000"] [intR])) $
      mlet (lI "b" 3) (thunkOf (xop "double2Word#" [var (localIdent "x" 1)] [intR])) $
        iop "+#" [var (localIdent "a" 2), var (localIdent "b" 3)]

-- | Negative: two operands where the table fixes one.
arityMod :: MstgModule
arityMod = mkModule [] $
  xop "double2Word#" [dbl "4069000000000000", dbl "4069000000000000"] [intR]

-- | Negative: no operands where the table fixes one.
floatArityMod :: MstgModule
floatArityMod = mkModule [] $ xop "float2Word#" [] [intR]

tParam :: MstgBinder
tParam = MstgBinder (localIdent "t" 1) [intR] Nothing

-- | Negative: an Int# variable where the f64 lane is expected.
intOpMod :: MstgModule
intOpMod = mkModule [tParam] $ xop "double2Word#" [var (localIdent "t" 1)] [intR]

-- | Negative: quiet NaN traps fail-closed in both sim legs.
nanMod :: MstgModule
nanMod = mkModule [] $ xop "double2Word#" [dbl "7FF8000000000000"] [intR]

-- | Negative: a negative double traps fail-closed in both sim legs.
negMod :: MstgModule
negMod = mkModule [] $
  mlet (lD "p" 1) (thunkOf (MLit (DoubleBits "3FF8000000000000"))) $
    mlet (lD "n" 2) (thunkOf (dop "negateDouble#" [var (localIdent "p" 1)])) $
      xop "double2Word#" [var (localIdent "n" 2)] [intR]

-- | Negative: exactly 2^64 traps fail-closed in both sim legs.
hugeMod :: MstgModule
hugeMod = mkModule [] $ xop "double2Word#" [num 18446744073709551616] [intR]

-- | Negative: the signed twin traps on the 2^63 input the unsigned
-- lane wraps (the lane-difference pin).
signedTwinMod :: MstgModule
signedTwinMod = mkModule [] $ xop "double2Int#" [num 9223372036854775808] [intR]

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
-- when W165_WASM_OUT names a path; always True when unset.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W165_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile roundMod (glob "main") of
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
      [ check "regression/double-word-200" (runVals roundMod == Right [200])
      , check "regression/float-word-65" (runVals floatMod == Right [65])
      , check "regression/wide-2^63-wraps" (runVals wideMod == Right [-9223372036854775808])
      , check "regression/float-plus-3" (runVals plusMod == Right [3])
      , check "positive/trunc-399-3" (runVals truncMod == Right [3])
      , check "positive/zero-0" (runVals zeroMod == Right [0])
      , check "positive/max-exact-2^53-1" (runVals maxExactMod == Right [9007199254740991])
      , check "positive/above-32bit-5000000000" (runVals above32Mod == Right [5000000000])
      , check "positive/frac-half-0" (runVals fracZeroMod == Right [0])
      , check "positive/int-roundtrip-200" (runVals roundtripMod == Right [200])
      , check "positive/word-roundtrip-200" (runVals wordRoundMod == Right [200])
      , check "positive/combined-203" (runVals combinedMod == Right [203])
      , check "negative/double-word-arity-2" (refusesWith arityMod "primop arity disagrees")
      , check "negative/float-word-arity-0" (refusesWith floatArityMod "primop arity disagrees")
      , check "negative/double-word-int-operand" (refusesWith intOpMod "argument sort disagrees (expected double)")
      , check "negative/nan-traps" (trapsWith nanMod "invalid conversion to integer")
      , check "negative/negative-traps" (trapsWith negMod "invalid conversion to integer")
      , check "negative/huge-2^64-traps" (trapsWith hugeMod "invalid conversion to integer")
      , check "negative/signed-twin-traps-2^63" (trapsWith signedTwinMod "invalid conversion to integer")
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w165 unsigned float-to-word conversions"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/double-word-200",
    "PASS regression/float-word-65",
    "PASS regression/wide-2^63-wraps",
    "PASS regression/float-plus-3",
)

POSITIVE_LINES = (
    "PASS positive/trunc-399-3",
    "PASS positive/zero-0",
    "PASS positive/max-exact-2^53-1",
    "PASS positive/above-32bit-5000000000",
    "PASS positive/frac-half-0",
    "PASS positive/int-roundtrip-200",
    "PASS positive/word-roundtrip-200",
    "PASS positive/combined-203",
)

NEGATIVE_LINES = (
    "PASS negative/double-word-arity-2",
    "PASS negative/float-word-arity-0",
    "PASS negative/double-word-int-operand",
    "PASS negative/nan-traps",
    "PASS negative/negative-traps",
    "PASS negative/huge-2^64-traps",
    "PASS negative/signed-twin-traps-2^63",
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
    """Build the float/word probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW165Probe.hs"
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
    env["W165_WASM_OUT"] = str(tmp / "w165-float-probe.wasm")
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


class MbW165Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w165-float-probe.wasm"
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
            msg="probe did not emit w165-float-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w165-float-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the 0xB1 module:\n"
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

    def test_w160_wasmgc_tier4_still_passes(self) -> None:
        import sys
        w160 = ROOT / "tests" / "foundation" \
            / "test_mb_w160_wasmgc_tier4_triad.py"
        self.assertTrue(w160.is_file(), msg="w160 triad file missing")
        run = subprocess.run(
            [sys.executable, str(w160), "-v", "MbW160Triad"],
            capture_output=True, text=True, timeout=3000, cwd=str(ROOT),
        )
        self.assertEqual(
            run.returncode, 0,
            msg="w160 wasmgc tier4 regressed after w165 edit:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)


