#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: signed sub-word integer primops (w176).

Defect (owned files under ``native-hs/wasmgc/``): the genuine GHC
9.14 ``Int8#``/``Int16#``/``Int32#`` primops (``intToInt8#``,
``plusInt8#``, ``quotInt16#``, ``uncheckedShiftRLInt32#``,
``int8ToWord8#``, ...) hit the stock ``unsupported primop`` refusal
on the WasmGC lane.

Fix (See Note [Signed sub-word integers in WasmGC] in
``MstgToWasmGc``): ``sizedIntRows`` adds nineteen rows per width on
the sign-extended ``i64`` lane, re-narrowing with the existing
``narrowS``/``narrowMask`` fragments. No new opcode, so verifiers,
writer, heap lowering and sim oracle already cover the output; the
sim and binary-decoded legs must agree on every probe.

Triad (INV-QUAL-007), self-authored in-memory MSTG fixtures:

* regression: ``127 + 1`` wrap to ``-128``, ``minBound quot -1``,
  logical right shift of a negative value;
* positive (+): all three widths, comparisons, narrowing, Word casts;
* negative (-): bad arities, a Double# operand, ``quotRemInt8#`` and
  ``timesInt8#``-adjacent unknown spellings still refused.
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
-- | w176 probe: signed sub-word integer primops (i64 composition).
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

-- | A sub-word primop result widened back to @Int#@ (or the @Word#@
-- twin for the Word casts), so the closure still returns @int@
-- (See Note [Signed sub-word integers in WasmGC]).
sub :: String -> String -> [Integer] -> MstgModule
sub opName spelling operands = mkModule [] $
  MCase (xop opName (map num operands) [rep]) (bnd (localIdent "w" 9) [rep]) (MPrimAlt rep)
    [ MstgAlt MDefaultAlt []
        ( MCase (xop widen [MVarArg (localIdent "w" 9)] [intR]) (bnd (localIdent "r" 8) [intR]) (MPrimAlt intR)
            [MstgAlt MDefaultAlt [] (MVar (localIdent "r" 8))]
        )
    ]
  where
    rep = MstgRep spelling
    widen = case spelling of
      "int" -> "chr#"
      "word8" -> "word8ToWord#"
      "word16" -> "word16ToWord#"
      "word32" -> "word32ToWord#"
      other -> other ++ "ToInt#"

-- | Compare\/shift primop whose result already is @Int#@.
cmp :: String -> [Integer] -> MstgModule
cmp opName operands = sub opName "int" operands

arityMod :: MstgModule
arityMod = sub "plusInt8#" "int8" [1]

arityThreeMod :: MstgModule
arityThreeMod = sub "negateInt16#" "int16" [1, 2, 3]

-- | A Double#-sorted variable where the i64 lane is expected.
doubleOperandMod :: MstgModule
doubleOperandMod = mkModule [] $
  MLet False
    [ MstgBind
        (MstgBinder (localIdent "d" 1) [dblR] Nothing)
        (MThunk (xop "castWord64ToDouble#" [num 1] [dblR]))
    ]
    (MCase (xop "plusInt32#" [MVarArg (localIdent "d" 1), num 1] [MstgRep "int32"]) (bnd (localIdent "w" 9) [MstgRep "int32"]) (MPrimAlt (MstgRep "int32"))
      [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])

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

-- | Emit a module for the external wasmtime leg when W176_WASM_OUT
-- names a path; True when unset. The wrap exercises add and the
-- shl\/shr_s narrow together.
emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W176_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile (sub "plusInt8#" "int8" [127, 1]) (glob "main") of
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
      [ check "regression/plusInt8#-wraps" (runVals (sub "plusInt8#" "int8" [127,1]) == Right [-128])
      , check "regression/quotInt8#-minBound-by-minus-one" (runVals (sub "quotInt8#" "int8" [-128,-1]) == Right [-128])
      , check "regression/remInt8#-minBound-by-minus-one" (runVals (sub "remInt8#" "int8" [-128,-1]) == Right [0])
      , check "regression/uncheckedShiftRLInt8#-negative" (runVals (sub "uncheckedShiftRLInt8#" "int8" [-128,1]) == Right [64])
      , check "regression/uncheckedShiftRLInt16#-by-zero" (runVals (sub "uncheckedShiftRLInt16#" "int16" [-5,0]) == Right [-5])
      , check "regression/negateInt32#-minBound" (runVals (sub "negateInt32#" "int32" [-2147483648]) == Right [-2147483648])
      , check "positive/intToInt8#-narrows" (runVals (sub "intToInt8#" "int8" [300]) == Right [44])
      , check "positive/intToInt16#-narrows-negative" (runVals (sub "intToInt16#" "int16" [40000]) == Right [-25536])
      , check "positive/intToInt32#-narrows" (runVals (sub "intToInt32#" "int32" [4294967297]) == Right [1])
      , check "positive/plusInt16#-wraps" (runVals (sub "plusInt16#" "int16" [32767,1]) == Right [-32768])
      , check "positive/plusInt32#-no-wrap" (runVals (sub "plusInt32#" "int32" [40,2]) == Right [42])
      , check "positive/subInt8#-wraps" (runVals (sub "subInt8#" "int8" [-128,1]) == Right [127])
      , check "positive/subInt32#-value" (runVals (sub "subInt32#" "int32" [5,9]) == Right [-4])
      , check "positive/timesInt8#-wraps" (runVals (sub "timesInt8#" "int8" [100,3]) == Right [44])
      , check "positive/timesInt16#-value" (runVals (sub "timesInt16#" "int16" [-7,6]) == Right [-42])
      , check "positive/quotInt32#-truncates" (runVals (sub "quotInt32#" "int32" [-7,2]) == Right [-3])
      , check "positive/remInt16#-sign" (runVals (sub "remInt16#" "int16" [-7,2]) == Right [-1])
      , check "positive/negateInt8#-value" (runVals (sub "negateInt8#" "int8" [5]) == Right [-5])
      , check "positive/negateInt8#-minBound-wraps" (runVals (sub "negateInt8#" "int8" [-128]) == Right [-128])
      , check "positive/ltInt8#-signed" (runVals (cmp "ltInt8#" [-1,1]) == Right [1])
      , check "positive/geInt16#-signed" (runVals (cmp "geInt16#" [-1,1]) == Right [0])
      , check "positive/eqInt32#-equal" (runVals (cmp "eqInt32#" [7,7]) == Right [1])
      , check "positive/neInt32#-equal" (runVals (cmp "neInt32#" [7,7]) == Right [0])
      , check "positive/leInt8#-equal" (runVals (cmp "leInt8#" [3,3]) == Right [1])
      , check "positive/gtInt16#-less" (runVals (cmp "gtInt16#" [3,4]) == Right [0])
      , check "positive/uncheckedShiftLInt8#-wraps" (runVals (sub "uncheckedShiftLInt8#" "int8" [65,1]) == Right [-126])
      , check "positive/uncheckedShiftRAInt8#-sign-fills" (runVals (sub "uncheckedShiftRAInt8#" "int8" [-128,3]) == Right [-16])
      , check "positive/uncheckedShiftRLInt32#-value" (runVals (sub "uncheckedShiftRLInt32#" "int32" [-1,28]) == Right [15])
      , check "positive/int8ToWord8#-masks" (runVals (sub "int8ToWord8#" "word8" [-1]) == Right [255])
      , check "positive/int32ToWord32#-masks" (runVals (sub "int32ToWord32#" "word32" [-2]) == Right [4294967294])
      , check "positive/word16ToInt16#-sign-extends" (runVals (sub "word16ToInt16#" "int16" [65535]) == Right [-1])
      , check "positive/int16ToInt#-identity" (runVals (sub "int16ToInt#" "int" [-300]) == Right [-300])
      , check "negative/arity-1" (refusesWith arityMod "primop arity disagrees with operand count")
      , check "negative/arity-3" (refusesWith arityThreeMod "primop arity disagrees with operand count")
      , check "negative/double-operand" (refusesWith doubleOperandMod "argument sort disagrees (expected int)")
      , check "negative/quotRemInt8-unsupported" (refusesWith (sub "quotRemInt8#" "int8" [1, 2]) "unsupported primop: quotRemInt8#")
      , check "negative/timesInt8-unknown-spelling" (refusesWith (sub "mulInt8#" "int8" [1, 2]) "unsupported primop: mulInt8#")
      , check "negative/indexInt8Array-unsupported" (refusesWith (sub "indexInt8Array#" "int8" [1, 2]) "unsupported primop: indexInt8Array#")
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w176 signed sub-word primops"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/plusInt8#-wraps",
    "PASS regression/quotInt8#-minBound-by-minus-one",
    "PASS regression/remInt8#-minBound-by-minus-one",
    "PASS regression/uncheckedShiftRLInt8#-negative",
    "PASS regression/uncheckedShiftRLInt16#-by-zero",
    "PASS regression/negateInt32#-minBound",
)

POSITIVE_LINES = (
    "PASS positive/intToInt8#-narrows",
    "PASS positive/intToInt16#-narrows-negative",
    "PASS positive/intToInt32#-narrows",
    "PASS positive/plusInt16#-wraps",
    "PASS positive/plusInt32#-no-wrap",
    "PASS positive/subInt8#-wraps",
    "PASS positive/subInt32#-value",
    "PASS positive/timesInt8#-wraps",
    "PASS positive/timesInt16#-value",
    "PASS positive/quotInt32#-truncates",
    "PASS positive/remInt16#-sign",
    "PASS positive/negateInt8#-value",
    "PASS positive/negateInt8#-minBound-wraps",
    "PASS positive/ltInt8#-signed",
    "PASS positive/geInt16#-signed",
    "PASS positive/eqInt32#-equal",
    "PASS positive/neInt32#-equal",
    "PASS positive/leInt8#-equal",
    "PASS positive/gtInt16#-less",
    "PASS positive/uncheckedShiftLInt8#-wraps",
    "PASS positive/uncheckedShiftRAInt8#-sign-fills",
    "PASS positive/uncheckedShiftRLInt32#-value",
    "PASS positive/int8ToWord8#-masks",
    "PASS positive/int32ToWord32#-masks",
    "PASS positive/word16ToInt16#-sign-extends",
    "PASS positive/int16ToInt#-identity",
)

NEGATIVE_LINES = (
    "PASS negative/arity-1",
    "PASS negative/arity-3",
    "PASS negative/double-operand",
    "PASS negative/quotRemInt8-unsupported",
    "PASS negative/timesInt8-unknown-spelling",
    "PASS negative/indexInt8Array-unsupported",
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
    """Build the sub-word probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW176Probe.hs"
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
    env["W176_WASM_OUT"] = str(tmp / "w176-subword-probe.wasm")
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


class MbW176Triad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w176-subword-probe.wasm"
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
            msg="probe did not emit w176-subword-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w176-subword-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the signed sub-word module:\n"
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
