#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC SmallArray# boxed arrays (w179).

Defect (owned files under ``native-hs/wasmgc/``): the genuine GHC 9.14
``newSmallArray#``, ``readSmallArray#``, ``writeSmallArray#``,
``indexSmallArray#``, ``sizeofSmallArray#`` and ``unsafeFreezeSmallArray#``
hit the stock ``unsupported primop`` refusal on the WasmGC lane (boxed
arrays were a documented next gap).

Fix (See Note [Boxed small arrays in WasmGC] in ``MstgToWasmGc``): a
conditional ``$SmallArr`` = ``array (mut (ref null $Closure))`` subtype,
emitted only for modules using the primops, lowers the six operations
onto ``array.new`` / ``array.get`` / ``array.set`` / ``array.len``.

Triad (INV-QUAL-007):

* regression: each of the six primops lowers and computes the expected
  boxed payloads (simulator and emitted bytes agree);
* positive (+): last-write-wins, full overwrite, zero-length and
  single-cell arrays, freeze aliasing, coexistence with the sync-cell
  subtype;
* negative (-): operand-count and sort refusals, out-of-range read /
  index / write traps (fail closed).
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
-- | w179 probe: boxed SmallArray# / SmallMutableArray# primops.
module Main (main) where

import Data.List (isInfixOf)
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

intR, int64R, liftedR, arrR, unliftedR, byteR :: MstgRep
intR = MstgRep "int"
int64R = MstgRep "int64"
liftedR = MstgRep "lifted"
arrR = MstgRep "ref:SmallArr"
unliftedR = MstgRep "unlifted"
byteR = MstgRep "ref:ByteArr"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

ihC :: MstgIdent
ihC = MstgIdent (Just "main") (Just "Main") "d" "I#" Nothing Nothing

intT :: MstgIdent
intT = MstgIdent (Just "main") (Just "Main") "t" "IntBox" Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

v :: String -> Integer -> MstgArg
v name o = MVarArg (localIdent name o)

xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

argExpr :: MstgArg -> MstgExpr
argExpr (MVarArg ident) = MVar ident
argExpr (MLitArg l) = MLit l

mkModule :: MstgExpr -> MstgModule
mkModule body =
  MstgModule
    { mstgUnit = "main", mstgName = "Main", mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
    , mstgDataCons = [MstgDataCon ihC intT 1 1 (FieldReps [int64R])]
    , mstgTyCons = [MstgTyCon intT [(ihC, 1)]], mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind (bnd (glob "main") [])
                (MClosure "updatable" "dont-care" [] [] body (Just [intR]) Nothing)
            ]
        ]
    }

liftedB :: String -> Integer -> MstgBinder
liftedB name o = bnd (localIdent name o) [liftedR]

-- | Statement sequencing over state-erased int-returning primops.
steps :: [(String, [MstgArg])] -> MstgExpr -> MstgExpr
steps ss final = go (zip [100 ..] ss)
  where
    go [] = final
    go ((o, (op, args)) : rest) =
      MCase (xop op args [intR]) (bnd (localIdent "s" o) [intR]) (MPrimAlt intR)
        [MstgAlt MDefaultAlt [] (go rest)]

-- | Boxed @I# 11@, @I# 22@, @I# 33@, @I# 44@ bound as b0..b3.
boxes :: MstgExpr -> MstgExpr
boxes body = foldr bind body (zip [0 ..] [11, 22, 33, 44 :: Integer])
  where
    bind (i, x) k =
      MLet False
        [MstgBind (liftedB "b" i) (MConRhs "caf" ihC [MLitArg (NumberLit "int64" (show x))] Nothing)]
        k

-- | let a = newSmallArray# n b0 in body.
arrayLet :: Integer -> MstgExpr -> MstgExpr
arrayLet n body =
  MLet False [MstgBind (bnd (localIdent "a" 1) [arrR]) (MThunk (xop "newSmallArray#" [num n, v "b" 0] [arrR]))] body

withArr :: Integer -> [(String, [MstgArg])] -> MstgExpr -> MstgExpr
withArr n ss final = boxes (arrayLet n (steps ss final))

a1 :: MstgArg
a1 = v "a" 1

-- | Base-256 positional encoding of the unboxed payloads read at the
-- given indices through the named read primop on the given array.
readEnc :: String -> MstgArg -> [Integer] -> MstgExpr
readEnc op arr idxs = go (zip [0 ..] idxs) (num 0)
  where
    go [] acc = argExpr acc
    go ((k, i) : rest) acc =
      MCase (xop op [arr, num i] [liftedR]) (liftedB "e" (500 + k)) (MAlgAlt intT)
        [ MstgAlt (MDataAlt ihC) [bnd (localIdent "x" (600 + k)) [intR]]
            ( MLet False [MstgBind (bnd (localIdent "m" (700 + k)) [intR]) (MThunk (xop "*#" [acc, num 256] [intR]))]
                ( MLet False [MstgBind (bnd (localIdent "t" (800 + k)) [intR]) (MThunk (xop "+#" [v "m" (700 + k), v "x" (600 + k)] [intR]))]
                    (go rest (v "t" (800 + k))) ) )
        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
        ]

enc :: [Integer] -> Integer
enc = foldl (\acc b -> acc * 256 + b) 0

allIdx :: [Integer]
allIdx = [0, 1, 2, 3]

wr :: Integer -> Integer -> (String, [MstgArg])
wr i k = ("writeSmallArray#", [a1, num i, v "b" k])

-- | freeze a, then read through the frozen alias after a later write.
frozenAlias :: MstgExpr
frozenAlias =
  boxes (arrayLet 4
    ( MLet False [MstgBind (bnd (localIdent "f" 2) [arrR]) (MThunk (xop "unsafeFreezeSmallArray#" [a1] [arrR]))]
        (steps [wr 2 3] (readEnc "indexSmallArray#" (v "f" 2) allIdx)) ))

-- | Every op plus a sync cell: both conditional subtypes coexist.
mixed :: MstgExpr
mixed =
  boxes (arrayLet 4
    ( steps [wr 0 2]
        ( MLet False [MstgBind (bnd (localIdent "c" 3) [unliftedR]) (MThunk (xop "newMutVar#" [v "b" 1] [unliftedR]))]
            ( MCase (xop "readMutVar#" [v "c" 3] [liftedR]) (liftedB "mv" 900) (MAlgAlt intT)
                [ MstgAlt (MDataAlt ihC) [bnd (localIdent "y" 901) [intR]]
                    ( MCase (xop "readSmallArray#" [a1, num 0] [liftedR]) (liftedB "sa" 902) (MAlgAlt intT)
                        [ MstgAlt (MDataAlt ihC) [bnd (localIdent "z" 903) [intR]]
                            ( MLet False [MstgBind (bnd (localIdent "t" 904) [intR]) (MThunk (xop "+#" [v "y" 901, v "z" 903] [intR]))]
                                (MVar (localIdent "t" 904)) )
                        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
                        ] )
                , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
                ] ) ) ))

-- | Real-shaped site on a byte array passed where a small array is due.
wrongSort :: MstgExpr
wrongSort =
  MLet False [MstgBind (bnd (localIdent "ba" 1) [byteR]) (MThunk (xop "newByteArray#" [num 8] [byteR]))]
    ( MCase (xop "readSmallArray#" [v "ba" 1, num 0] [liftedR]) (liftedB "e" 2) (MAlgAlt intT)
        [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))] )

-- | An op at the wrong operand count, result discarded.
badArity :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
badArity op args reps =
  MCase (xop op args reps) (bnd (localIdent "s" 1) reps) MPolyAlt
    [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))]

runBoth :: WasmModule -> Either String [Integer]
runBoth wm = case verifyWasmModule wm of
  Left verr -> Left ("verify: " ++ verr)
  Right _ -> case (runWasmModule wm [], runWasmBytes (writeWasm wm) []) of
    (Right o1, Right o2)
      | outValues o1 == outValues o2 -> Right (outValues o1)
      | otherwise -> Left "sim/bytes disagree"
    (Left e, _) -> Left ("sim: " ++ e)
    (_, Left e) -> Left ("bytes: " ++ e)

runVals :: MstgModule -> Either String [Integer]
runVals mod_ = compileModule wasmGcProfile mod_ (glob "main") >>= runBoth

refusesWith :: MstgModule -> String -> Bool
refusesWith mod_ frag = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> frag `isInfixOf` err
  Right _ -> False

traps :: MstgModule -> Bool
traps m = either (const True) (const False) (runVals m)

emit :: String -> MstgModule -> IO Bool
emit envName mod_ = do
  mOut <- lookupEnv envName
  case mOut of
    Nothing -> return True
    Just path -> case compileModule wasmGcProfile mod_ (glob "main") of
      Left err -> hPutStrLn stderr ("compile failed: " ++ err) >> return False
      Right wm -> case verifyWasmModule wm of
        Left verr -> hPutStrLn stderr ("bytes verify failed: " ++ verr) >> return False
        Right _ -> BS.writeFile path (writeWasm wm) >> return True

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

readAll :: MstgExpr
readAll = readEnc "readSmallArray#" a1 allIdx

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/newSmallArray#-readSmallArray#-lower" (runVals (mkModule (withArr 4 [] readAll)) == Right [enc [11, 11, 11, 11]])
      , check "regression/writeSmallArray#-lowers" (runVals (mkModule (withArr 4 [wr 1 1] readAll)) == Right [enc [11, 22, 11, 11]])
      , check "regression/indexSmallArray#-lowers" (runVals (mkModule (withArr 4 [wr 3 3] (readEnc "indexSmallArray#" a1 allIdx))) == Right [enc [11, 11, 11, 44]])
      , check "regression/sizeofSmallArray#-lowers" (runVals (mkModule (withArr 4 [] (xop "sizeofSmallArray#" [a1] [intR]))) == Right [4])
      , check "regression/unsafeFreezeSmallArray#-lowers" (runVals (mkModule frozenAlias) == Right [enc [11, 11, 44, 11]])
      , check "positive/last-write-wins" (runVals (mkModule (withArr 4 [wr 2 1, wr 2 3] readAll)) == Right [enc [11, 11, 44, 11]])
      , check "positive/all-cells-written" (runVals (mkModule (withArr 4 [wr 0 3, wr 1 2, wr 2 1, wr 3 0] readAll)) == Right [enc [44, 33, 22, 11]])
      , check "positive/zero-length-array-size" (runVals (mkModule (withArr 0 [] (xop "sizeofSmallArray#" [a1] [intR]))) == Right [0])
      , check "positive/single-cell-array" (runVals (mkModule (withArr 1 [wr 0 2] (readEnc "readSmallArray#" a1 [0]))) == Right [33])
      , check "positive/coexists-with-sync-cell" (runVals (mkModule mixed) == Right [55])
      , check "negative/newSmallArray#-arity-1" (refusesWith (mkModule (badArity "newSmallArray#" [num 1] [arrR])) "primop arity disagrees with operand count")
      , check "negative/readSmallArray#-arity-1" (refusesWith (mkModule (badArity "readSmallArray#" [num 1] [liftedR])) "primop arity disagrees with operand count")
      , check "negative/writeSmallArray#-arity-2" (refusesWith (mkModule (badArity "writeSmallArray#" [num 1, num 2] [intR])) "primop arity disagrees with operand count")
      , check "negative/sizeofSmallArray#-arity-2" (refusesWith (mkModule (badArity "sizeofSmallArray#" [num 1, num 2] [intR])) "primop arity disagrees with operand count")
      , check "negative/byte-array-where-small-array-due" (refusesWith (mkModule wrongSort) "argument sort disagrees")
      , check "negative/int-literal-as-stored-value" (refusesWith (mkModule (withArr 4 [("writeSmallArray#", [a1, num 0, num 7])] readAll)) "argument sort disagrees")
      , check "negative/read-past-end-traps" (traps (mkModule (withArr 4 [] (readEnc "readSmallArray#" a1 [4]))))
      , check "negative/read-negative-index-traps" (traps (mkModule (withArr 4 [] (readEnc "readSmallArray#" a1 [-1]))))
      , check "negative/index-past-end-traps" (traps (mkModule (withArr 4 [] (readEnc "indexSmallArray#" a1 [9]))))
      , check "negative/write-past-end-traps" (traps (mkModule (withArr 4 [wr 4 1] readAll)))
      , check "negative/write-into-empty-array-traps" (traps (mkModule (withArr 0 [wr 0 1] readAll)))
      ]
  okMixed <- emit "W179_WASM_OUT" (mkModule mixed)
  okFrozen <- emit "W179_WASM_OUT2" (mkModule frozenAlias)
  bytesCheck <- check "bytes/emit-ok" (okMixed && okFrozen)
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w179 boxed small-array operations"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/newSmallArray#-readSmallArray#-lower",
    "PASS regression/writeSmallArray#-lowers",
    "PASS regression/indexSmallArray#-lowers",
    "PASS regression/sizeofSmallArray#-lowers",
    "PASS regression/unsafeFreezeSmallArray#-lowers",
)

POSITIVE_LINES = (
    "PASS positive/last-write-wins",
    "PASS positive/all-cells-written",
    "PASS positive/zero-length-array-size",
    "PASS positive/single-cell-array",
    "PASS positive/coexists-with-sync-cell",
)

NEGATIVE_LINES = (
    "PASS negative/newSmallArray#-arity-1",
    "PASS negative/readSmallArray#-arity-1",
    "PASS negative/writeSmallArray#-arity-2",
    "PASS negative/sizeofSmallArray#-arity-2",
    "PASS negative/byte-array-where-small-array-due",
    "PASS negative/int-literal-as-stored-value",
    "PASS negative/read-past-end-traps",
    "PASS negative/read-negative-index-traps",
    "PASS negative/index-past-end-traps",
    "PASS negative/write-past-end-traps",
    "PASS negative/write-into-empty-array-traps",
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
    src = tmp / "MbW179SmallArrProbe.hs"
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
    env["W179_WASM_OUT"] = str(tmp / "w179-smallarr-probe.wasm")
    env["W179_WASM_OUT2"] = str(tmp / "w179-smallarr-frozen.wasm")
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


class MbW179SmallArrTriad(unittest.TestCase):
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
        cls.wasm_paths = (tmp / "w179-smallarr-probe.wasm",
                          tmp / "w179-smallarr-frozen.wasm")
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
        for path in self.wasm_paths:
            self.assertTrue(
                path.is_file(), msg=f"probe did not emit {path.name}")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        for path in self.wasm_paths:
            with self.subTest(module=path.name):
                self.assertTrue(
                    path.is_file(), msg=f"probe did not emit {path.name}")
                out = path.with_suffix(".cwasm")
                run = subprocess.run(
                    [wasmtime, "compile", str(path), "-o", str(out)],
                    capture_output=True, text=True, timeout=300,
                )
                self.assertEqual(
                    run.returncode, 0,
                    msg="wasmtime compile rejected the small-array "
                    f"module:\n{(run.stdout + run.stderr)[-4000:]}")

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
