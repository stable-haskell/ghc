#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC float sqrt and rounding (w179).

Defect (owned files under ``native-hs/wasmgc/``): the genuine GHC 9.14
``sqrtFloat#`` hit the stock ``unsupported primop`` refusal on the
WasmGC lane (only ``sqrtDouble#`` had a row), and the WebAssembly
``f64.ceil``/``f64.floor``/``f64.trunc``/``f64.nearest`` opcodes
(``0x9B``..``0x9E``) were absent from the AST, writer, both verifiers
and the sim oracle.

Fix (See Note [Float rounding in WasmGC] in ``MstgToWasmGc``):
``sqrtFloat#`` reuses ``I_F64Sqrt`` (Float# rides f64); the four
rounding instructions are threaded through ``WasmGcAst``,
``WasmGcBinaryWriter``, ``WasmGcVerifier``, ``WasmGcPhase2Verifier``,
``WasmGcSimOracle`` and ``WasmGcHeapLowering``. GHC 9.14 has no
ceil/floor primop, so those are instruction-level; the probe drives
them through a hand-built module on the sim and binary-decoded legs.

Triad (INV-QUAL-007):

* regression: ``sqrtFloat#`` lowers; ceil(-0.5) is -0.0;
  nearest(2.5) is 2.0 (half to even);
* positive (+): all four opcodes over fractions, NaN, infinities,
  signed zeros and 2^52+ magnitudes; sqrtFloat# values;
* negative (-): sqrtFloat# arity/sort refusals, NaN float2Int# trap,
  truncated-opcode and wrong-stack-type modules fail closed.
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
-- | w179 probe: sqrtFloat# and f64 ceil/floor/trunc/nearest.
module Main (main) where

import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
import WasmGcVerifier (verifyWasmModule)

intR :: MstgRep
intR = MstgRep "int"

fltR :: MstgRep
fltR = MstgRep "float"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

mkModule :: MstgExpr -> MstgModule
mkModule body =
  MstgModule
    { mstgUnit = "main", mstgName = "Main", mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
    , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind (bnd (glob "main") [])
                (MClosure "updatable" "dont-care" [] [] body (Just [intR]) Nothing)
            ]
        ]
    }

-- | float2Int# (sqrtFloat# (int2Float# n)) as a closure returning int.
sqrtF :: [MstgArg] -> MstgModule
sqrtF operands = mkModule $
  MCase (xop "int2Float#" [num 1000000] [fltR]) (bnd (localIdent "f" 1) [fltR]) (MPrimAlt fltR)
    [ MstgAlt MDefaultAlt []
        ( MCase (xop "sqrtFloat#" (operands ++ [MVarArg (localIdent "f" 1) | null operands]) [fltR])
            (bnd (localIdent "s" 2) [fltR]) (MPrimAlt fltR)
            [ MstgAlt MDefaultAlt []
                ( MCase (xop "float2Int#" [MVarArg (localIdent "s" 2)] [intR])
                    (bnd (localIdent "r" 3) [intR]) (MPrimAlt intR)
                    [MstgAlt MDefaultAlt [] (MVar (localIdent "r" 3))] )
            ]
        )
    ]

-- | sqrtFloat# of a negative float, then float2Int# (NaN traps).
sqrtNeg :: MstgModule
sqrtNeg = mkModule $
  MCase (xop "int2Float#" [num (-4)] [fltR]) (bnd (localIdent "f" 1) [fltR]) (MPrimAlt fltR)
    [ MstgAlt MDefaultAlt []
        ( MCase (xop "sqrtFloat#" [MVarArg (localIdent "f" 1)] [fltR])
            (bnd (localIdent "s" 2) [fltR]) (MPrimAlt fltR)
            [ MstgAlt MDefaultAlt []
                ( MCase (xop "float2Int#" [MVarArg (localIdent "s" 2)] [intR])
                    (bnd (localIdent "r" 3) [intR]) (MPrimAlt intR)
                    [MstgAlt MDefaultAlt [] (MVar (localIdent "r" 3))] )
            ]
        )
    ]

-- | sqrtFloat# applied to an Int#-sorted variable (wrong lane).
sqrtIntOperand :: MstgModule
sqrtIntOperand = mkModule $
  MCase (xop "+#" [num 1, num 3] [intR]) (bnd (localIdent "i" 1) [intR]) (MPrimAlt intR)
    [ MstgAlt MDefaultAlt []
        ( MCase (xop "sqrtFloat#" [MVarArg (localIdent "i" 1)] [fltR]) (bnd (localIdent "s" 2) [fltR]) (MPrimAlt fltR)
            [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))] )
    ]

-- | Sim and binary-decoded legs must agree.
runBoth :: WasmModule -> [Integer] -> Either String [Integer]
runBoth wm args = case verifyWasmModule wm of
  Left verr -> Left ("verify: " ++ verr)
  Right _ -> case (runWasmModule wm args, runWasmBytes (writeWasm wm) args) of
    (Right o1, Right o2)
      | outValues o1 == outValues o2 -> Right (outValues o1)
      | otherwise -> Left "sim/bytes disagree"
    (Left e, _) -> Left ("sim: " ++ e)
    (_, Left e) -> Left ("bytes: " ++ e)

runVals :: MstgModule -> Either String [Integer]
runVals mod_ = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> Left err
  Right wm -> runBoth wm []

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

-- | main :: i64 -> i64 reinterpreting its argument as f64, applying
-- one instruction sequence, and returning the result bits.
f64Module :: [Instr] -> WasmModule
f64Module ops = WasmModule
  { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [VT_I64] [VT_I64]))]]
  , wmImports = []
  , wmFuncs = [WasmFunc 0 [] ([I_LocalGet 0, I_F64ReinterpretI64] ++ ops ++ [I_I64ReinterpretF64]) "main"]
  , wmGlobals = []
  , wmExports = [ExpFunc "main" 0]
  , wmStart = Nothing
  , wmElems = []
  , wmMems = []
  }

bitsOf :: Double -> Integer
bitsOf = toInteger . castDoubleToWord64

-- | Run one rounding instruction over a double, comparing bit patterns.
applied :: Instr -> Double -> Either String Double
applied op x = case runBoth (f64Module [op]) [bitsOf x] of
  Left e -> Left e
  Right [r] -> Right (castWord64ToDouble (fromInteger (r `mod` 2 ^ (64 :: Int)) :: Word64))
  Right other -> Left ("unexpected results " ++ show other)

-- | Bit-exact expectation (distinguishes -0.0 and checks NaN-ness).
sameBits :: Either String Double -> Double -> Bool
sameBits (Right got) want
  | isNaN want = isNaN got
  | otherwise = castDoubleToWord64 got == castDoubleToWord64 want
sameBits (Left _) _ = False

nan, inf :: Double
nan = 0 / 0
inf = 1 / 0

emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W179_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> do
      let wm = f64Module [I_F64Ceil, I_F64Floor, I_F64Trunc, I_F64Nearest]
      case verifyWasmModule wm of
        Left verr -> do
          hPutStrLn stderr ("bytes verify failed: " ++ verr)
          return False
        Right _ -> BS.writeFile path (writeWasm wm) >> return True

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/sqrtFloat#-lowers" (runVals (sqrtF []) == Right [1000])
      , check "regression/ceil-negative-fraction-keeps-minus-zero" (sameBits (applied I_F64Ceil (-0.5)) (-0.0))
      , check "regression/nearest-half-to-even-2.5" (sameBits (applied I_F64Nearest 2.5) 2.0)
      , check "positive/ceil-1.2" (sameBits (applied I_F64Ceil 1.2) 2.0)
      , check "positive/ceil-minus-1.2" (sameBits (applied I_F64Ceil (-1.2)) (-1.0))
      , check "positive/floor-1.8" (sameBits (applied I_F64Floor 1.8) 1.0)
      , check "positive/floor-minus-1.2" (sameBits (applied I_F64Floor (-1.2)) (-2.0))
      , check "positive/floor-0.3-plus-zero" (sameBits (applied I_F64Floor 0.3) 0.0)
      , check "positive/trunc-minus-1.9" (sameBits (applied I_F64Trunc (-1.9)) (-1.0))
      , check "positive/trunc-minus-0.4-minus-zero" (sameBits (applied I_F64Trunc (-0.4)) (-0.0))
      , check "positive/nearest-3.5" (sameBits (applied I_F64Nearest 3.5) 4.0)
      , check "positive/nearest-minus-2.5" (sameBits (applied I_F64Nearest (-2.5)) (-2.0))
      , check "positive/nearest-0.5-plus-zero" (sameBits (applied I_F64Nearest 0.5) 0.0)
      , check "positive/nan-passes-all" (and [isNaN g | op <- [I_F64Ceil, I_F64Floor, I_F64Trunc, I_F64Nearest], Right g <- [applied op nan]])
      , check "positive/infinities-pass-all" (and [sameBits (applied op v) v | op <- [I_F64Ceil, I_F64Floor, I_F64Trunc, I_F64Nearest], v <- [inf, -inf]])
      , check "positive/signed-zero-passes-all" (and [sameBits (applied op v) v | op <- [I_F64Ceil, I_F64Floor, I_F64Trunc, I_F64Nearest], v <- [0.0, -0.0]])
      , check "positive/large-magnitude-identity" (and [sameBits (applied op v) v | op <- [I_F64Ceil, I_F64Floor, I_F64Trunc, I_F64Nearest], v <- [4503599627370496, -9007199254740993, 1.0e300]])
      , check "positive/sqrtFloat#-exact" (runVals (sqrtF []) == Right [1000])
      , check "positive/f64-sqrt-nearest-chain" (runBoth (f64Module [I_F64Sqrt, I_F64Nearest]) [bitsOf 6.0] == Right [bitsOf 2.0])
      , check "negative/sqrtFloat#-arity-2" (refusesWith (sqrtF [num 1, num 2]) "primop arity disagrees with operand count")
      , check "negative/sqrtFloat#-int-operand" (refusesWith sqrtIntOperand "argument sort disagrees")
      , check "negative/sqrtFloat#-nan-float2Int-traps" (either (const True) (const False) (runVals sqrtNeg))
      , check "negative/ceilDouble#-no-primop" (refusesWith (mkModule (xop "ceilDouble#" [num 1] [intR])) "unsupported primop: ceilDouble#")
      , check "negative/ceil-on-i64-stack-rejected" (either (const True) (const False) (verifyWasmModule (WasmModule
            { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [VT_I64] [VT_I64]))]]
            , wmImports = [], wmFuncs = [WasmFunc 0 [] [I_LocalGet 0, I_F64Ceil, I_I64ReinterpretF64] "main"]
            , wmGlobals = [], wmExports = [ExpFunc "main" 0], wmStart = Nothing, wmElems = [], wmMems = [] })))
      , check "negative/truncated-opcode-bytes-rejected" (either (const True) (const False)
            (runWasmBytes (BS.take 20 (writeWasm (f64Module [I_F64Ceil]))) [0]))
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w179 float sqrt and rounding"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/sqrtFloat#-lowers",
    "PASS regression/ceil-negative-fraction-keeps-minus-zero",
    "PASS regression/nearest-half-to-even-2.5",
)

POSITIVE_LINES = (
    "PASS positive/ceil-1.2",
    "PASS positive/ceil-minus-1.2",
    "PASS positive/floor-1.8",
    "PASS positive/floor-minus-1.2",
    "PASS positive/floor-0.3-plus-zero",
    "PASS positive/trunc-minus-1.9",
    "PASS positive/trunc-minus-0.4-minus-zero",
    "PASS positive/nearest-3.5",
    "PASS positive/nearest-minus-2.5",
    "PASS positive/nearest-0.5-plus-zero",
    "PASS positive/nan-passes-all",
    "PASS positive/infinities-pass-all",
    "PASS positive/signed-zero-passes-all",
    "PASS positive/large-magnitude-identity",
    "PASS positive/sqrtFloat#-exact",
    "PASS positive/f64-sqrt-nearest-chain",
)

NEGATIVE_LINES = (
    "PASS negative/sqrtFloat#-arity-2",
    "PASS negative/sqrtFloat#-int-operand",
    "PASS negative/sqrtFloat#-nan-float2Int-traps",
    "PASS negative/ceilDouble#-no-primop",
    "PASS negative/ceil-on-i64-stack-rejected",
    "PASS negative/truncated-opcode-bytes-rejected",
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
    """Build the float probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW179Probe.hs"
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
    env["W179_WASM_OUT"] = str(tmp / "w179-subword-probe.wasm")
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


class MbW179Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w179-subword-probe.wasm"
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
            msg="probe did not emit w179-subword-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w179-subword-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the float sqrt/rounding module:\n"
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
