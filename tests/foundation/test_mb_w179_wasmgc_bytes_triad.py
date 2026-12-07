#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC ByteArray# bulk operations (w179).

Defect (owned files under ``native-hs/wasmgc/``): ``copyByteArray#`` and
``compareByteArrays#`` lowered, but the genuine GHC 9.14
``copyMutableByteArray#`` and ``setByteArray#`` hit the stock
``unsupported primop`` refusal on the WasmGC lane.

Fix (See Note [Bulk byte-array operations in WasmGC] in
``MstgToWasmGc``): ``copyMutableByteArray#`` is an overlap-safe
``memmove`` loop (descending when ``soff < doff``), ``setByteArray#`` a
counted fill; both reuse the per-frame loop scratch local and trap on a
negative length before any write.

Triad (INV-QUAL-007):

* regression: both primops lower and compute the expected bytes;
* positive (+): forward and backward overlap, cross-array move, zero
  length, set low-byte truncation, copy/compare/size interplay;
* negative (-): arity/sort refusals, negative length, out-of-range
  span and out-of-range fill all trap or refuse (fail closed).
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
-- | w179 probe: copyMutableByteArray# and setByteArray#.
module Main (main) where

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

arrR :: MstgRep
arrR = MstgRep "ref:ByteArr"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

v :: String -> Integer -> MstgArg
v name o = MVarArg (localIdent name o)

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

-- | Statement sequencing: each step is a state-erased int-returning
-- primop whose result binder is discarded.
steps :: [(String, [MstgArg])] -> MstgExpr -> MstgExpr
steps ss final = go (zip [100 ..] ss)
  where
    go [] = final
    go ((o, (op, args)) : rest) =
      MCase (xop op args [intR]) (bnd (localIdent "s" o) [intR]) (MPrimAlt intR)
        [MstgAlt MDefaultAlt [] (go rest)]

-- | let a = newByteArray# 16 in <steps> ; checksum of a[0..6].
withArr :: [(String, [MstgArg])] -> MstgExpr
withArr ss = MLet False [MstgBind (bnd (localIdent "a" 1) [arrR]) (MThunk (xop "newByteArray#" [num 16] [arrR]))]
  (steps (fill ++ ss) (sumBytes 7))
  where
    fill = [("writeWord8Array#", [v "a" 1, num i, num (i + 1)]) | i <- [0 .. 6]]

-- | Base-256 positional encoding of the first n bytes (n <= 7 keeps the
-- value inside i64).
sumBytes :: Integer -> MstgExpr
sumBytes n = go 0 (num 0)
  where
    go i acc
      | i >= n = case acc of
          MVarArg ident -> MVar ident
          MLitArg l -> MLit l
      | otherwise =
          MLet False [MstgBind (bnd (localIdent "r" (200 + i)) [intR]) (MThunk (xop "indexWord8Array#" [v "a" 1, num i] [intR]))]
            ( MLet False [MstgBind (bnd (localIdent "m" (300 + i)) [intR]) (MThunk (xop "*#" [acc, num 256] [intR]))]
                ( MLet False [MstgBind (bnd (localIdent "t" (400 + i)) [intR]) (MThunk (xop "+#" [v "m" (300 + i), v "r" (200 + i)] [intR]))]
                    (go (i + 1) (v "t" (400 + i))) ) )

-- | Base-256 digits of the first seven bytes, as the expected value.
enc :: [Integer] -> Integer
enc = foldl (\acc b -> acc * 256 + b) 0

base :: [Integer]
base = [1 .. 7]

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

traps :: MstgModule -> Bool
traps m = either (const True) (const False) (runVals m)

a1 :: MstgArg
a1 = v "a" 1

-- | copyMutableByteArray# a so a do n
cmv :: Integer -> Integer -> Integer -> (String, [MstgArg])
cmv so d n = ("copyMutableByteArray#", [a1, num so, a1, num d, num n])

st :: Integer -> Integer -> Integer -> (String, [MstgArg])
st o n val = ("setByteArray#", [a1, num o, num n, num val])

emitProbeBytes :: IO Bool
emitProbeBytes = do
  mOut <- lookupEnv "W179_WASM_OUT"
  case mOut of
    Nothing -> return True
    Just path ->
      case compileModule wasmGcProfile (mkModule (withArr [cmv 0 2 5, st 12 3 7])) (glob "main") of
        Left err -> hPutStrLn stderr ("compile failed: " ++ err) >> return False
        Right wm -> case verifyWasmModule wm of
          Left verr -> hPutStrLn stderr ("bytes verify failed: " ++ verr) >> return False
          Right _ -> BS.writeFile path (writeWasm wm) >> return True

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/copyMutableByteArray#-lowers" (runVals (mkModule (withArr [cmv 0 8 4])) == Right [enc base])
      , check "regression/setByteArray#-lowers" (runVals (mkModule (withArr [st 0 3 9])) == Right [enc [9, 9, 9, 4, 5, 6, 7]])
      , check "positive/forward-overlap-moves-backwards" (runVals (mkModule (withArr [cmv 0 2 5])) == Right [enc [1, 2, 1, 2, 3, 4, 5]])
      , check "positive/backward-overlap-moves-forwards" (runVals (mkModule (withArr [cmv 2 0 5])) == Right [enc [3, 4, 5, 6, 7, 6, 7]])
      , check "positive/self-copy-identity" (runVals (mkModule (withArr [cmv 3 3 4])) == Right [enc base])
      , check "positive/zero-length-copy-noop" (runVals (mkModule (withArr [cmv 0 4 0])) == Right [enc base])
      , check "positive/zero-length-set-noop" (runVals (mkModule (withArr [st 0 0 99])) == Right [enc base])
      , check "positive/set-truncates-to-low-byte" (runVals (mkModule (withArr [st 5 3 0x1FF])) == Right [enc [1, 2, 3, 4, 5, 255, 255]])
      , check "positive/set-then-copy-chain" (runVals (mkModule (withArr [st 8 4 42, cmv 8 0 4])) == Right [enc [42, 42, 42, 42, 5, 6, 7]])
      , check "negative/copyMutableByteArray#-arity-4" (refusesWith (mkModule (xop "copyMutableByteArray#" [num 1, num 2, num 3, num 4] [intR])) "primop arity disagrees with operand count")
      , check "negative/setByteArray#-arity-3" (refusesWith (mkModule (xop "setByteArray#" [num 1, num 2, num 3] [intR])) "primop arity disagrees with operand count")
      , check "negative/setByteArray#-int-array-operand" (refusesWith (mkModule (xop "setByteArray#" [num 1, num 2, num 3, num 4] [intR])) "argument sort disagrees")
      , check "negative/copy-negative-length-traps" (traps (mkModule (withArr [cmv 4 4 (-1)])))
      , check "negative/set-negative-length-traps" (traps (mkModule (withArr [st 4 (-1) 1])))
      , check "negative/copy-source-out-of-range-traps" (traps (mkModule (withArr [cmv 14 0 4])))
      , check "negative/copy-dest-out-of-range-traps" (traps (mkModule (withArr [cmv 0 14 4])))
      , check "negative/set-out-of-range-traps" (traps (mkModule (withArr [st 14 4 1])))
      ]
  bytesOk <- emitProbeBytes
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w179 bulk byte-array operations"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/copyMutableByteArray#-lowers",
    "PASS regression/setByteArray#-lowers",
)

POSITIVE_LINES = (
    "PASS positive/forward-overlap-moves-backwards",
    "PASS positive/backward-overlap-moves-forwards",
    "PASS positive/self-copy-identity",
    "PASS positive/zero-length-copy-noop",
    "PASS positive/zero-length-set-noop",
    "PASS positive/set-truncates-to-low-byte",
    "PASS positive/set-then-copy-chain",
)

NEGATIVE_LINES = (
    "PASS negative/copyMutableByteArray#-arity-4",
    "PASS negative/setByteArray#-arity-3",
    "PASS negative/setByteArray#-int-array-operand",
    "PASS negative/copy-negative-length-traps",
    "PASS negative/set-negative-length-traps",
    "PASS negative/copy-source-out-of-range-traps",
    "PASS negative/copy-dest-out-of-range-traps",
    "PASS negative/set-out-of-range-traps",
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
    """Build the bytes probe ``-Wall -Werror`` clean and run it."""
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
    env["W179_WASM_OUT"] = str(tmp / "w179-bytes-probe.wasm")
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
        cls.wasm_path = tmp / "w179-bytes-probe.wasm"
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
            msg="probe did not emit w179-bytes-probe.wasm")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w179-bytes-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [wasmtime, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the bulk byte-array module:\n"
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
