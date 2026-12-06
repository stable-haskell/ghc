#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: Double#/Word64# bitcasts (w168).

Defect (fixed in this slice, owned files under
``native-hs/wasmgc/``): the genuine GHC 9.14 IEEE bitcasts
``castDoubleToWord64# :: Double# -> Word64#`` and
``castWord64ToDouble# :: Word64# -> Double#`` hit the stock
``unsupported primop`` refusal on the WasmGC lane. Numeric
conversions (``double2Word#`` / ``word2Double#``, ``i64.trunc_f64_u``
/ ``f64.convert_i64_u``) are a different family: they round and trap
on NaN, infinities and out-of-range magnitudes, and ``-0.0`` becomes
``0``. Real ``.hs`` code (decode/encode, byte builders, hashing)
needs the bit-preserving pair. The JVM lane already lowers the same
spellings (``doubleBitsToWord`` / ``longBitsToDouble``): a pure
multibackend parity gap. The binary32 twins stay refused because
``Float#`` is widened onto ``f64`` and this subset has no ``f32``
lane.

Fix (same owned tree, see Note [Double-word bitcasts in WasmGC]
in ``MstgToWasmGc``):

* ``WasmGcAst`` gains ``I_I64ReinterpretF64`` and
  ``I_F64ReinterpretI64``; ``MstgToWasmGc.primSpec`` gains the two
  rows (``f2i`` / ``i2f``: ``Word64#`` rides ``i64`` exactly like
  ``Word#``) so the data-driven table, both sort gates, and the
  arity gate cover them with no per-site special-casing;
  ``floatBitcastGap`` refuses ``castFloatToWord32#`` and
  ``castWord32ToFloat#`` with a dedicated f32-lane message;
* ``WasmGcVerifier`` + ``WasmGcPhase2Verifier`` decode ``0xBD``
  (``i64.reinterpret_f64``) and ``0xBF`` (``f64.reinterpret_i64``)
  and check them as ``[f64] -> [i64]`` and ``[i64] -> [f64]``;
  ``WasmGcBinaryWriter`` encodes both on all three paths;
  ``WasmGcHeapLowering`` threads both through all five sweeps;
  ``WasmGcSimOracle`` decodes both and copies the IEEE bits with
  ``GHC.Float.castDoubleToWord64`` / ``castWord64ToDouble`` (total:
  NaN payloads, infinities and both signed zeros are defined; the
  signed ``VI64`` channel is the two's-complement reading);
* ``PerfWasmgcEmitB3Check`` admits both instructions to the
  encoder-agreement corpus.

Triad layout (INV-QUAL-007), all on self-authored in-memory MSTG
fixtures (never the canonical kernels, INV-TEST-004). Non-canonical
NaN payloads travel as ``i64.const`` words through the reinterpret
pair: an ``f64.const`` literal re-encodes every NaN to the canonical
quiet pattern, so a ``DoubleBits`` payload would make the two sim
legs disagree for a codec reason that is not this primop.

* regression: the exact failing-first shapes -- ``castDoubleToWord64#``
  of ``1.0`` and of ``-0.0`` (the signed reading of
  ``0x8000000000000000``, which numeric truncation turns into ``0``),
  and word round-trips of the canonical quiet NaN and a payload NaN
  (neither traps) -- compile, verify and simulate to the expected
  bits (refused before the fix);
* positive (+): ``+0.0``, both infinities, the ``200.0`` bit pattern,
  a subnormal word (``1``) round trip, the all-ones word, a signaling
  NaN word, ``xorI#`` of a bitcast with itself, and the numeric
  truncation of ``-0.0`` staying ``0`` so the two families did not
  collapse;
* negative (-): bad arities on both new spellings, an ``Int#``
  operand where the ``f64`` lane is expected, a ``Double#`` operand
  where the ``i64`` lane is expected, both binary32 spellings pinned
  to the f32-lane refusal, ``double2Word#`` of ``+inf`` and of a
  quiet NaN still trapping, and a case whose arms return the two
  new lanes (``i64`` bits versus ``f64``) refused because the arms
  disagree on value sorts. A non-recursive ``main`` infers its
  result from the body, so a lone ``Double#`` tail is a well-typed
  ``f64`` function rather than a tail-sort mismatch.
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
-- | w168 probe: Double#/Word64# bitcasts.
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

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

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

-- | Word64# bits through castWord64ToDouble# then castDoubleToWord64#.
-- The i64.const never becomes an f64.const, so NaN payloads survive
-- both sim legs (See Note [Double-word bitcasts in WasmGC]).
wordRound :: Integer -> MstgModule
wordRound w = mkModule [] $
  mlet (lD "d" 1) (thunkOf (xop "castWord64ToDouble#" [num w] [dblR])) $
    xop "castDoubleToWord64#" [var (localIdent "d" 1)] [intR]

-- | Regression: 1.0 bits are 0x3FF0000000000000.
oneMod :: MstgModule
oneMod = mkModule [] $ xop "castDoubleToWord64#" [dbl "3FF0000000000000"] [intR]

-- | Regression: -0.0 bits are 0x8000000000000000, which the signed
-- VI64 channel reads as minBound. Numeric truncation yields 0.
negZeroMod :: MstgModule
negZeroMod = mkModule [] $ xop "castDoubleToWord64#" [dbl "8000000000000000"] [intR]

-- | Regression: canonical quiet NaN 0x7FF8000000000000 round-trips
-- and does not trap (double2Word# of the same bits traps).
qnanMod :: MstgModule
qnanMod = wordRound 9221120237041090560

-- | Regression: a payload NaN 0x7FF8000000000001 round-trips.
payloadMod :: MstgModule
payloadMod = wordRound 9221120237041090561

-- | Positive: +0.0 bits are 0.
posZeroMod :: MstgModule
posZeroMod = mkModule [] $ xop "castDoubleToWord64#" [dbl "0000000000000000"] [intR]

-- | Positive: +inf bits are 0x7FF0000000000000.
posInfMod :: MstgModule
posInfMod = mkModule [] $ xop "castDoubleToWord64#" [dbl "7FF0000000000000"] [intR]

-- | Positive: -inf bits are 0xFFF0000000000000.
negInfMod :: MstgModule
negInfMod = mkModule [] $ xop "castDoubleToWord64#" [dbl "FFF0000000000000"] [intR]

-- | Positive: 200.0 bits are 0x4069000000000000 (numeric truncation
-- of the same literal is 200).
twoHundredMod :: MstgModule
twoHundredMod = mkModule [] $ xop "castDoubleToWord64#" [dbl "4069000000000000"] [intR]

-- | Positive: the subnormal word 1 round-trips. Numeric truncation
-- of that double is 0.
subMod :: MstgModule
subMod = wordRound 1

-- | Positive: the all-ones word round-trips as signed -1.
onesMod :: MstgModule
onesMod = wordRound (-1)

-- | Positive: a signaling NaN word 0x7FF0000000000001 round-trips
-- and does not trap.
snanMod :: MstgModule
snanMod = wordRound 9218868437227405313

-- | Positive: the bitcast is an i64 and xorI# with itself is 0.
xorMod :: MstgModule
xorMod = mkModule [] $
  mlet (lI "a" 1) (thunkOf (xop "castDoubleToWord64#" [dbl "3FF0000000000000"] [intR])) $
    iop "xorI#" [var (localIdent "a" 1), var (localIdent "a" 1)]

-- | Positive: numeric truncation of -0.0 stays 0, so the bitcast
-- lane did not replace double2Word#.
truncNegZeroMod :: MstgModule
truncNegZeroMod = mkModule [] $ xop "double2Word#" [dbl "8000000000000000"] [intR]

-- | Negative: two operands where the table fixes one.
arityMod :: MstgModule
arityMod = mkModule [] $
  xop "castDoubleToWord64#" [dbl "3FF0000000000000", dbl "3FF0000000000000"] [intR]

-- | Negative: no operands where the table fixes one.
wordArityMod :: MstgModule
wordArityMod = mkModule [] $ xop "castWord64ToDouble#" [] [dblR]

tParam :: MstgBinder
tParam = MstgBinder (localIdent "t" 1) [intR] Nothing

dParam :: MstgBinder
dParam = MstgBinder (localIdent "d" 1) [dblR] Nothing

-- | Negative: an Int# variable where the f64 lane is expected.
intOpMod :: MstgModule
intOpMod = mkModule [tParam] $ xop "castDoubleToWord64#" [var (localIdent "t" 1)] [intR]

-- | Negative: a Double# variable where the i64 lane is expected.
dblOpMod :: MstgModule
dblOpMod = mkModule [dParam] $ xop "castWord64ToDouble#" [var (localIdent "d" 1)] [dblR]

-- | Negative: binary32 bitcast stays refused (no f32 lane).
floatToWordMod :: MstgModule
floatToWordMod = mkModule [] $ xop "castFloatToWord32#" [dbl "3FF0000000000000"] [intR]

-- | Negative: the inverse binary32 bitcast stays refused.
wordToFloatMod :: MstgModule
wordToFloatMod = mkModule [] $ xop "castWord32ToFloat#" [num 1] [dblR]

-- | Negative: +inf still traps on the numeric truncation lane.
truncInfMod :: MstgModule
truncInfMod = mkModule [] $ xop "double2Word#" [dbl "7FF0000000000000"] [intR]

-- | Negative: a quiet NaN still traps on the numeric truncation lane.
truncNanMod :: MstgModule
truncNanMod = mkModule [] $ xop "double2Word#" [dbl "7FF8000000000000"] [intR]

-- | Negative: the two new result lanes cannot join in one case.
-- Result inference follows the body, so this is the fail-closed
-- sort bound (See Note [Double-word bitcasts in WasmGC]).
sortMod :: MstgModule
sortMod = mkModule [tParam] $
  caseInt (MVar (localIdent "t" 1)) (lI "s" 2)
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
        (xop "castDoubleToWord64#" [dbl "3FF0000000000000"] [intR])
    , MstgAlt MDefaultAlt []
        (xop "castWord64ToDouble#" [num 1] [dblR])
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
-- when W168_WASM_OUT names a path; always True when unset.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W168_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile oneMod (glob "main") of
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
      [ check "regression/cast-1.0-bits" (runVals oneMod == Right [4607182418800017408])
      , check "regression/cast-negzero-minBound" (runVals negZeroMod == Right [-9223372036854775808])
      , check "regression/qnan-roundtrip" (runVals qnanMod == Right [9221120237041090560])
      , check "regression/payload-nan-roundtrip" (runVals payloadMod == Right [9221120237041090561])
      , check "positive/poszero-0" (runVals posZeroMod == Right [0])
      , check "positive/posinf-bits" (runVals posInfMod == Right [9218868437227405312])
      , check "positive/neginf-bits" (runVals negInfMod == Right [-4503599627370496])
      , check "positive/cast-200-bits" (runVals twoHundredMod == Right [4641240890982006784])
      , check "positive/subnormal-word-1" (runVals subMod == Right [1])
      , check "positive/allones-roundtrip" (runVals onesMod == Right [-1])
      , check "positive/snan-roundtrip" (runVals snanMod == Right [9218868437227405313])
      , check "positive/xor-self-0" (runVals xorMod == Right [0])
      , check "positive/trunc-negzero-stays-0" (runVals truncNegZeroMod == Right [0])
      , check "negative/double-cast-arity-2" (refusesWith arityMod "primop arity disagrees with operand count")
      , check "negative/word-cast-arity-0" (refusesWith wordArityMod "primop arity disagrees with operand count")
      , check "negative/double-cast-int-operand" (refusesWith intOpMod "argument sort disagrees (expected double)")
      , check "negative/word-cast-double-operand" (refusesWith dblOpMod "argument sort disagrees (expected int)")
      , check "negative/float-to-word32-f32" (refusesWith floatToWordMod "castFloatToWord32# needs an f32 lane (unsupported)")
      , check "negative/word32-to-float-f32" (refusesWith wordToFloatMod "castWord32ToFloat# needs an f32 lane (unsupported)")
      , check "negative/trunc-inf-still-traps" (trapsWith truncInfMod "invalid conversion to integer")
      , check "negative/trunc-nan-still-traps" (trapsWith truncNanMod "invalid conversion to integer")
      , check "negative/lanes-disagree" (refusesWith sortMod "case alternatives disagree on value sorts")
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w168 Double#/Word64# bitcasts"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/cast-1.0-bits",
    "PASS regression/cast-negzero-minBound",
    "PASS regression/qnan-roundtrip",
    "PASS regression/payload-nan-roundtrip",
)

POSITIVE_LINES = (
    "PASS positive/poszero-0",
    "PASS positive/posinf-bits",
    "PASS positive/neginf-bits",
    "PASS positive/cast-200-bits",
    "PASS positive/subnormal-word-1",
    "PASS positive/allones-roundtrip",
    "PASS positive/snan-roundtrip",
    "PASS positive/xor-self-0",
    "PASS positive/trunc-negzero-stays-0",
)

NEGATIVE_LINES = (
    "PASS negative/double-cast-arity-2",
    "PASS negative/word-cast-arity-0",
    "PASS negative/double-cast-int-operand",
    "PASS negative/word-cast-double-operand",
    "PASS negative/float-to-word32-f32",
    "PASS negative/word32-to-float-f32",
    "PASS negative/trunc-inf-still-traps",
    "PASS negative/trunc-nan-still-traps",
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
    """Build the bitcast probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW168Probe.hs"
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
    env["W168_WASM_OUT"] = str(tmp / "w168-bitcast-probe.wasm")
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


class MbW168Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w168-bitcast-probe.wasm"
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
            msg="probe did not emit w168-bitcast-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w168-bitcast-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the 0xBD module:\n"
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
