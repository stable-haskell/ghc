#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC dual-lane quot/rem and div/mod (w179).

Defect (owned files under ``native-hs/wasmgc/``): the floored pair
``divModInt#`` hit the stock ``unsupported primop`` refusal on the
WasmGC lane; only the truncating ``quotRemInt#``/``quotRemWord#``
pairs had a lowering.

Fix (See Note [Floored division pair in WasmGC] in ``MstgToWasmGc``):
``divModInt#`` joins the dual-lane ``carryPair`` path, composed from
existing i64 opcodes (guarded truncated quotient/remainder plus a
floor correction). No new opcode is needed, so the AST, binary writer,
both verifiers, heap lowering and sim oracle already cover the output;
the probe runs them end to end (sim leg == binary-decoded leg). The
sized ``quotRemIntN#``/``quotRemWordN#`` pairs stay refused (the w176
and w178 triads pin that).

Triad (INV-QUAL-007):

* regression: ``divModInt# (-7) 2 = (-4, 1)`` (floored, unlike
  ``quotRemInt#``'s ``(-3, -1)``);
* positive (+): ``divModInt#``, ``quotRemInt#`` and ``quotRemWord#``
  agree with native ``divMod``/``quotRem`` over a signed grid
  including ``minBound``/``maxBound`` and divisor ``-1``;
* negative (-): zero divisors trap on every pair, bad arity and a
  Double# operand are refused, ``quotRemInt8#`` stays refused.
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
-- | w179 probe: divModInt#, quotRemInt# and quotRemWord# lanes.
module Main (main) where

import Data.Word (Word64)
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

-- | One lane (0 = first, 1 = second) of a dual-lane primop.
lane :: String -> [MstgArg] -> Int -> MstgModule
lane op args which = mkModule $
  MCase (xop op args [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
    [ MstgAlt MDefaultAlt
        [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]]
        (MVar (localIdent (if which == 0 then "x" else "y") (fromIntegral (which + 1))))
    ]

lane2 :: String -> Integer -> Integer -> Int -> MstgModule
lane2 op a b = lane op [num a, num b]

-- | divModInt# applied to a Double#-sorted variable (wrong lane).
doubleOperandMod :: MstgModule
doubleOperandMod = mkModule $
  MLet False
    [ MstgBind (MstgBinder (localIdent "d" 1) [dblR] Nothing)
        (MThunk (xop "castWord64ToDouble#" [num 1] [dblR]))
    ]
    (MCase (xop "divModInt#" [MVarArg (localIdent "d" 1), num 1] [intR, intR]) (bnd (localIdent "w" 9) []) (MMultiAlt 2)
      [MstgAlt MDefaultAlt [bnd (localIdent "x" 1) [intR], bnd (localIdent "y" 2) [intR]] (MVar (localIdent "x" 1))])

-- | Sim and binary-decoded legs must agree.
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

-- | Compare modulo 2^64 (lanes are raw i64 bit patterns).
sameLane :: Either String [Integer] -> Integer -> Bool
sameLane (Right [v]) want = v `mod` 2 ^ (64 :: Int) == want `mod` 2 ^ (64 :: Int)
sameLane _ _ = False

grid :: [(Integer, Integer)]
grid =
  [ (n, d)
  | n <- [7, -7, 0, 1, -1, 6, -6, minB, maxB, minB + 1]
  , d <- [2, -2, 3, -3, 1, -1, 7, -7, minB, maxB]
  ]
  where
    minB = toInteger (minBound :: Int)
    maxB = toInteger (maxBound :: Int)

-- | Wrap to the i64 range the way @Int@ arithmetic does.
wrapI :: Integer -> Integer
wrapI v = (v + 2 ^ (63 :: Int)) `mod` 2 ^ (64 :: Int) - 2 ^ (63 :: Int)

divModOk :: Bool
divModOk = and
  [ sameLane (runVals (lane2 "divModInt#" n d 0)) (wrapI (n `div` d))
      && sameLane (runVals (lane2 "divModInt#" n d 1)) (n `mod` d)
  | (n, d) <- grid
  ]

quotRemOk :: Bool
quotRemOk = and
  [ sameLane (runVals (lane2 "quotRemInt#" n d 0)) (wrapI (n `quot` d))
      && sameLane (runVals (lane2 "quotRemInt#" n d 1)) (n `rem` d)
  | (n, d) <- grid
  ]

-- | Unsigned pair against native Word64 arithmetic.
quotRemWordOk :: Bool
quotRemWordOk = and
  [ sameLane (runVals (lane2 "quotRemWord#" n d 0)) (toInteger (wn `quot` wd))
      && sameLane (runVals (lane2 "quotRemWord#" n d 1)) (toInteger (wn `rem` wd))
  | (n, d) <- grid
  , d /= 0
  , let wn = fromInteger n :: Word64
  , let wd = fromInteger d :: Word64
  ]

isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False

emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W179_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile (lane2 "divModInt#" (-7) 2 1) (glob "main") of
      Left err -> do
        hPutStrLn stderr ("bytes emit failed: " ++ err)
        return False
      Right wm -> case verifyWasmModule wm of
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
      [ check "regression/divModInt#-floored-quotient" (runVals (lane2 "divModInt#" (-7) 2 0) == Right [-4])
      , check "regression/divModInt#-floored-remainder" (runVals (lane2 "divModInt#" (-7) 2 1) == Right [1])
      , check "regression/quotRemInt#-stays-truncating" (runVals (lane2 "quotRemInt#" (-7) 2 0) == Right [-3])
      , check "positive/divModInt#-grid-matches-native" divModOk
      , check "positive/quotRemInt#-grid-matches-native" quotRemOk
      , check "positive/quotRemWord#-grid-matches-native" quotRemWordOk
      , check "positive/divModInt#-neg-neg" (runVals (lane2 "divModInt#" (-7) (-2) 0) == Right [3])
      , check "positive/divModInt#-minBound-by-minus-one-no-trap" (runVals (lane2 "divModInt#" (-9223372036854775808) (-1) 1) == Right [0])
      , check "positive/divModInt#-exact-no-adjust" (runVals (lane2 "divModInt#" (-6) 3 0) == Right [-2])
      , check "negative/divModInt#-zero-divisor-traps-quot" (isLeft' (runVals (lane2 "divModInt#" 5 0 0)))
      , check "negative/divModInt#-zero-divisor-traps-mod" (isLeft' (runVals (lane2 "divModInt#" 5 0 1)))
      , check "negative/quotRemInt#-zero-divisor-traps" (isLeft' (runVals (lane2 "quotRemInt#" 5 0 0)))
      , check "negative/quotRemWord#-zero-divisor-traps" (isLeft' (runVals (lane2 "quotRemWord#" 5 0 1)))
      , check "negative/divModInt#-arity-1" (refusesWith (lane "divModInt#" [num 1] 0) "primop arity disagrees with operand count")
      , check "negative/divModInt#-arity-3" (refusesWith (lane "divModInt#" [num 1, num 2, num 3] 0) "primop arity disagrees with operand count")
      , check "negative/divModInt#-double-operand" (refusesWith doubleOperandMod "argument sort disagrees")
      , check "negative/quotRemInt8#-stays-refused" (refusesWith (lane2 "quotRemInt8#" 1 2 0) "unsupported primop: quotRemInt8#")
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w179 dual-lane quot/rem and div/mod"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/divModInt#-floored-quotient",
    "PASS regression/divModInt#-floored-remainder",
    "PASS regression/quotRemInt#-stays-truncating",
)

POSITIVE_LINES = (
    "PASS positive/divModInt#-grid-matches-native",
    "PASS positive/quotRemInt#-grid-matches-native",
    "PASS positive/quotRemWord#-grid-matches-native",
    "PASS positive/divModInt#-neg-neg",
    "PASS positive/divModInt#-minBound-by-minus-one-no-trap",
    "PASS positive/divModInt#-exact-no-adjust",
)

NEGATIVE_LINES = (
    "PASS negative/divModInt#-zero-divisor-traps-quot",
    "PASS negative/divModInt#-zero-divisor-traps-mod",
    "PASS negative/quotRemInt#-zero-divisor-traps",
    "PASS negative/quotRemWord#-zero-divisor-traps",
    "PASS negative/divModInt#-arity-1",
    "PASS negative/divModInt#-arity-3",
    "PASS negative/divModInt#-double-operand",
    "PASS negative/quotRemInt8#-stays-refused",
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
    """Build the divmod probe ``-Wall -Werror`` clean and run it."""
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
    env["W179_WASM_OUT"] = str(tmp / "w179-divmod-probe.wasm")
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
        cls.wasm_path = tmp / "w179-divmod-probe.wasm"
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
            msg="probe did not emit w179-divmod-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w179-divmod-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the divModInt# module:\n"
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
