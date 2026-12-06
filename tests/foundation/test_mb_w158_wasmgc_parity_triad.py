#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: tag-conversion lowering (w158).

Defect (fixed in this slice, owned file
``native-hs/wasmgc/MstgToWasmGc.hs``): ``tagToEnum#`` and ``dataToTag#``
-- which genuine ``.hs`` code emits constantly (boolean combinators
rebox comparisons through ``tagToEnum#``; derived code reads tags
through ``dataToTag#``) -- hit the stock ``unsupported primop``
refusal on the WasmGC lane, while ``StgToMstg.resultTyconField``
already annotates exactly ``tagToEnum#`` sites with the enumeration
result tycon (``MstgLint`` enforces it) and the JVM lane already
dispatches both spellings (``MstgToJvmClass.cTagOp``). Pure
multibackend parity gap.

Fix (same owned file, see Note [Tag conversions in WasmGC]):

* ``tagToEnum#`` evaluates its single ``i64`` tag, then chains one
  ``if`` per constructor of the annotated tycon (ascending GHC tag
  order): arm ``k`` tests ``t == k - 1`` and builds the constructor
  with the stored 1-based tag; out-of-range tags trap.
* ``dataToTag#`` reads field 0 of the operand's own static heap type
  (closure root or tycon base), widens to ``i64`` and subtracts one,
  so ``dataToTag# (tagToEnum# t) == t`` on every valid tag.
* fail closed: missing/unknown/non-enumeration tycon, non-lifted
  result lane, non-heap operand, bad arity all refuse.

``native-hs/clr/`` and ``native-hs/llvm/`` (``w156-slot-06``),
``native-hs/codegen/`` / ``native-hs/mstg/`` (``w155-slot-01``),
``native-hs/plan/``, ``native-hs/jstg/`` and ``native-hs/driver/``
(``w157-slot-02``) are unchanged in this slice.

Triad layout (INV-QUAL-007), all on self-authored in-memory MSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: the exact failing-first shapes -- ``tagToEnum#`` over a
  variable tag cased to ``10``/``20``, and the
  ``dataToTag# (tagToEnum# t)`` round trip -- compile, verify and
  simulate to the expected values (refused before the fix);
* positive (+): literal tags, a three-constructor enumeration, a
  constructor-let operand, a ``False`` boundary operand and a generic
  ``$Closure``-sorted operand (compile + verify);
* negative (-): missing result tycon, unknown tycon, non-enumeration
  tycon, unboxed/literal/extern operands, wrong result lanes and bad
  arities all refuse with the documented message fragment.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

WASMGCC = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"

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
    "/nix/store/531m4zdgqpmqnfqi19y3lj4rnkh98yy0-gnumake-4.4.1/bin/make",
)

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w158 probe: tag-conversion lowering behavior.
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcBinaryWriter (writeWasm)
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
import WasmGcVerifier (verifyWasmModule)

intR :: MstgRep
intR = MstgRep "int"

liftedR :: MstgRep
liftedR = MstgRep "lifted"

addrR :: MstgRep
addrR = MstgRep "addr"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

boolTy :: MstgIdent
boolTy = glob "Bool"

falseCon :: MstgIdent
falseCon = glob "False"

trueCon :: MstgIdent
trueCon = glob "True"

triTy :: MstgIdent
triTy = glob "Tri"

triA :: MstgIdent
triA = glob "TriA"

triB :: MstgIdent
triB = glob "TriB"

triC :: MstgIdent
triC = glob "TriC"

pairTy :: MstgIdent
pairTy = glob "Pair"

pairCon :: MstgIdent
pairCon = glob "MkPair"

tParam :: MstgBinder
tParam = bnd (localIdent "t" 1) [intR]

xParam :: MstgBinder
xParam = bnd (localIdent "x" 11) [liftedR]

aParam :: MstgBinder
aParam = bnd (localIdent "a" 12) [addrR]

allCons :: [MstgDataCon]
allCons =
  [ MstgDataCon falseCon boolTy 1 0 (FieldReps [])
  , MstgDataCon trueCon boolTy 2 0 (FieldReps [])
  , MstgDataCon triA triTy 1 0 (FieldReps [])
  , MstgDataCon triB triTy 2 0 (FieldReps [])
  , MstgDataCon triC triTy 3 0 (FieldReps [])
  , MstgDataCon pairCon pairTy 1 1 (FieldReps [MstgRep "int"])
  ]

allTycons :: [MstgTyCon]
allTycons =
  [ MstgTyCon boolTy [(falseCon, 1), (trueCon, 2)]
  , MstgTyCon triTy [(triA, 1), (triB, 2), (triC, 3)]
  , MstgTyCon pairTy [(pairCon, 1)]
  ]

mkModule :: [MstgBinder] -> MstgExpr -> MstgModule
mkModule params body =
  MstgModule
    { mstgUnit = "main"
    , mstgName = "Main"
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = allCons
    , mstgTyCons = allTycons
    , mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind
                (bnd (glob "main") [])
                (MClosure "updatable" "dont-care" [] params body (Just [intR]) Nothing)
            ]
        ]
    }

tagBool :: MstgArg -> MstgExpr
tagBool tag =
  MCase
    (MOp (MPrimOp "tagToEnum#") [tag] [liftedR] (Just boolTy))
    (bnd (localIdent "b" 2) [liftedR])
    (MAlgAlt boolTy)
    [ MstgAlt (MDataAlt falseCon) [] (MLit (NumberLit "int" "10"))
    , MstgAlt (MDataAlt trueCon) [] (MLit (NumberLit "int" "20"))
    ]

-- | Regression: variable tag cased to @10@/@20@ (refused before).
regressionMod :: MstgModule
regressionMod = mkModule [tParam] (tagBool (MVarArg (localIdent "t" 1)))

-- | Regression: the round trip is the identity on valid tags.
roundMod :: MstgModule
roundMod = mkModule [tParam] $
  MLet False
    [ MstgBind (bnd (localIdent "b" 2) [liftedR])
        (MClosure "updatable" "dont-care" [] []
          (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1)] [liftedR] (Just boolTy))
          (Just [liftedR]) Nothing)
    ]
    (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "b" 2)] [intR] Nothing)

-- | Positive: literal tags take the matching arm.
litMod :: MstgModule
litMod = mkModule [tParam] $
  MCase
    (tagBool (MLitArg (NumberLit "int" "1")))
    (bnd (localIdent "w" 3) [intR])
    (MPrimAlt intR)
    [ MstgAlt (MLitAlt (NumberLit "int" "20")) [] (MLit (NumberLit "int" "7"))
    , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "9"))
    ]

-- | Positive: three-constructor enumeration dispatches in tag order.
triMod :: MstgModule
triMod = mkModule [tParam] $
  MCase
    (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1)] [liftedR] (Just triTy))
    (bnd (localIdent "b" 2) [liftedR])
    (MAlgAlt triTy)
    [ MstgAlt (MDataAlt triA) [] (MLit (NumberLit "int" "1"))
    , MstgAlt (MDataAlt triB) [] (MLit (NumberLit "int" "2"))
    , MstgAlt (MDataAlt triC) [] (MLit (NumberLit "int" "3"))
    ]

-- | Positive: constructor-let operand reads the stored tag.
conMod :: MstgModule
conMod = mkModule [tParam] $
  MLet False
    [ MstgBind (bnd (localIdent "b" 2) [liftedR])
        (MConRhs "con" trueCon [] Nothing)
    ]
    (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "b" 2)] [intR] Nothing)

-- | Positive: first-constructor boundary reads @0@.
falseMod :: MstgModule
falseMod = mkModule [tParam] $
  MLet False
    [ MstgBind (bnd (localIdent "b" 2) [liftedR])
        (MConRhs "con" falseCon [] Nothing)
    ]
    (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "b" 2)] [intR] Nothing)

-- | Positive: generic @$Closure@-sorted operand compiles and verifies.
-- No execution leg: a heap argument cannot cross the @i64@ sim boundary.
genericMod :: MstgModule
genericMod = mkModule [xParam]
  (MCase (MVar (localIdent "x" 11))
    (bnd (localIdent "b" 2) [liftedR])
    MPolyAlt
    [ MstgAlt MDefaultAlt []
        (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "b" 2)] [intR] Nothing)
    ])

-- | Negative fixtures: each must refuse with the documented fragment.
missingTyconMod :: MstgModule
missingTyconMod = mkModule [tParam]
  (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1)] [liftedR] Nothing)

unknownTyconMod :: MstgModule
unknownTyconMod = mkModule [tParam]
  (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1)] [liftedR] (Just (glob "Nope")))

nonEnumMod :: MstgModule
nonEnumMod = mkModule [tParam]
  (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1)] [liftedR] (Just pairTy))

unboxedMod :: MstgModule
unboxedMod = mkModule [tParam]
  (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "t" 1)] [intR] Nothing)

litOperandMod :: MstgModule
litOperandMod = mkModule [tParam]
  (MOp (MPrimOp "dataToTag#") [MLitArg (NumberLit "int" "0")] [intR] Nothing)

externMod :: MstgModule
externMod = mkModule [aParam]
  (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "a" 12)] [intR] Nothing)

badRepsMod :: MstgModule
badRepsMod = mkModule [tParam]
  (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1)] [intR] (Just boolTy))

badDataRepsMod :: MstgModule
badDataRepsMod = mkModule [tParam]
  (MOp (MPrimOp "dataToTag#") [MVarArg (localIdent "b" 2)] [liftedR] Nothing)

arityMod :: MstgModule
arityMod = mkModule [tParam]
  (MOp (MPrimOp "tagToEnum#") [MVarArg (localIdent "t" 1), MVarArg (localIdent "t" 1)] [liftedR] (Just boolTy))

arityDataMod :: MstgModule
arityDataMod = mkModule [tParam]
  (MOp (MPrimOp "dataToTag#") [] [intR] Nothing)

runVals :: MstgModule -> [Integer] -> Either String [Integer]
runVals mod_ argv = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> Left err
  Right wm -> case verifyWasmModule wm of
    Left verr -> Left ("verify: " ++ verr)
    Right _ -> case (runWasmModule wm argv, runWasmBytes (writeWasm wm) argv) of
      (Right o1, Right o2)
        | outValues o1 == outValues o2 -> Right (outValues o1)
        | otherwise -> Left "sim/bytes disagree"
      (Left e, _) -> Left ("sim: " ++ e)
      (_, Left e) -> Left ("bytes: " ++ e)

compilesClean :: MstgModule -> Bool
compilesClean mod_ = case compileModule wasmGcProfile mod_ (glob "main") of
  Left _ -> False
  Right wm -> case verifyWasmModule wm of
    Left _ -> False
    Right _ -> True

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

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/tag-false-is-10" (runVals regressionMod [0] == Right [10])
      , check "regression/tag-true-is-20" (runVals regressionMod [1] == Right [20])
      , check "regression/roundtrip-0" (runVals roundMod [0] == Right [0])
      , check "regression/roundtrip-1" (runVals roundMod [1] == Right [1])
      , check "positive/literal-tag" (runVals litMod [0] == Right [7])
      , check "positive/tri-0" (runVals triMod [0] == Right [1])
      , check "positive/tri-1" (runVals triMod [1] == Right [2])
      , check "positive/tri-2" (runVals triMod [2] == Right [3])
      , check "positive/con-true-is-1" (runVals conMod [0] == Right [1])
      , check "positive/con-false-is-0" (runVals falseMod [0] == Right [0])
      , check "positive/generic-closure-compiles" (compilesClean genericMod)
      , check "negative/missing-tycon" (refusesWith missingTyconMod "needs result tycon")
      , check "negative/unknown-tycon" (refusesWith unknownTyconMod "unknown tycon")
      , check "negative/non-enumeration" (refusesWith nonEnumMod "needs an enumeration tycon")
      , check "negative/unboxed-operand" (refusesWith unboxedMod "must be a reference")
      , check "negative/literal-operand" (refusesWith litOperandMod "must be a reference")
      , check "negative/extern-operand" (refusesWith externMod "must be a reference")
      , check "negative/tag-result-lane" (refusesWith badRepsMod "single lifted value")
      , check "negative/data-result-lane" (refusesWith badDataRepsMod "single int lane")
      , check "negative/tag-arity" (refusesWith arityMod "primop arity disagrees")
      , check "negative/data-arity" (refusesWith arityDataMod "primop arity disagrees")
      ]
  -- Out-of-range tags trap in the oracle (fail closed, never a value).
  trapOk <- case compileModule wasmGcProfile regressionMod (glob "main") of
    Left _ -> pure False
    Right wm -> case runWasmModule wm [5] of
      Left _ -> check "negative/out-of-range-traps" True
      Right out -> check ("negative/out-of-range-traps (yielded " ++ show (outValues out) ++ ")") False
  if and results && trapOk
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w158 tag conversions"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/tag-false-is-10",
    "PASS regression/tag-true-is-20",
    "PASS regression/roundtrip-0",
    "PASS regression/roundtrip-1",
)

POSITIVE_LINES = (
    "PASS positive/literal-tag",
    "PASS positive/tri-0",
    "PASS positive/tri-1",
    "PASS positive/tri-2",
    "PASS positive/con-true-is-1",
    "PASS positive/con-false-is-0",
    "PASS positive/generic-closure-compiles",
)

NEGATIVE_LINES = (
    "PASS negative/missing-tycon",
    "PASS negative/unknown-tycon",
    "PASS negative/non-enumeration",
    "PASS negative/unboxed-operand",
    "PASS negative/literal-operand",
    "PASS negative/extern-operand",
    "PASS negative/tag-result-lane",
    "PASS negative/data-result-lane",
    "PASS negative/tag-arity",
    "PASS negative/data-arity",
    "PASS negative/out-of-range-traps",
)

MAKE_TARGETS = (
    "check-wasmgc-canonical-e2e",
    "check-wasmgc-phase2",
    "check-wasmgc-safepoint",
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


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the tag-conversion probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW158Probe.hs"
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
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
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


class MbW158Triad(unittest.TestCase):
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

    # -- multibackend coherence guards -------------------------------

    def test_wasmgc_make_targets(self) -> None:
        for target in MAKE_TARGETS:
            with self.subTest(target=target):
                run = self.make_runs[target]
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"make {target} failed:\n"
                    f"{(run.stdout + run.stderr)[-4000:]}")

    def _run_w149_subset(self, tests: tuple[str, ...]) -> subprocess.CompletedProcess[str]:
        import sys
        w149 = ROOT / "tests" / "foundation" \
            / "test_mb_w149_clr_wasmgc_llvm_triad.py"
        self.assertTrue(w149.is_file(), msg="w149 triad file missing")
        return subprocess.run(
            [sys.executable, str(w149), "-v",
             *(f"MbW149Triad.{name}" for name in tests)],
            capture_output=True, text=True, timeout=3000, cwd=str(ROOT),
        )

    def test_w149_wasmgc_legs_still_pass(self) -> None:
        run = self._run_w149_subset((
            "test_probe_builds_wall_werror_clean",
            "test_probe_runs_green",
            "test_regression_group_floats",
            "test_group_float_source_pins",
            "test_positive_singles_and_noescape_float",
            "test_wasmgc_closure_slice_verifier",
            "test_negative_shapes_refuse",
        ))
        self.assertEqual(
            run.returncode, 0,
            msg="w149 wasmgc legs failed after w158 edit:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    def test_w149_clr_llvm_coherence(self) -> None:
        missing = [rel for rel in ("native-hs/clr", "native-hs/llvm")
                   if not (ROOT / rel).is_dir()]
        if missing:
            raise unittest.SkipTest(
                "sparse worktree without " + ", ".join(missing)
                + " (owned-scope checkout; coherence legs need those trees)")
        run = self._run_w149_subset((
            "test_clr_driver_suite",
            "test_llvm_proto_suite",
        ))
        self.assertEqual(
            run.returncode, 0,
            msg="w149 clr/llvm coherence failed after w158 edit:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)
