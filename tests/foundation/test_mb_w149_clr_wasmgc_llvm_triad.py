#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: recursive-group closure float (w149).

Defect (fixed in this slice, owned file
``native-hs/wasmgc/MstgToWasmGc.hs``): a recursive (``MLet True`` /
``MLetNoEscape True``) group whose members capture enclosing locals
(GHC worker groups and mutual loop nests such as ``go``/``safe``)
hit the stock ``cannot lift`` refusal, because ``discover`` only lifts
closed local closures and the float pass (``optFloatClosures``) bailed
on every multi-binding group. Single recursive lets had the same
hole in miniature: the binder itself was counted as a capture, so a
self-recursive worker never floated.

Fix (same owned file, see Note [Floated recursive groups in WasmGC]
and Note [Floated capturing closures in WasmGC]):

* ``tryFloatGroup`` / ``GroupPlan`` / ``groupFloatArgs`` /
  ``floatGroupPlans`` lambda-lift a whole capturing group at once:
  every member with captures (or the action-use signal when
  capture-free) gains a fresh top-level closure with its captures as
  leading parameters, and every saturated direct call -- self-calls,
  mutual calls, calls from the group body -- rewrites through the
  float environment. Members without captures stay behind in a
  residual group (or the group splices away when every member
  floats). Anything outside the supported shape (non-closure or
  nullary member, void/unresolvable capture, higher-order/partial
  or value use, leftover free locals) bails ``Nothing`` and the
  group stays exactly as the stock lowering refuses it.
* ``floatClosureArgs`` excludes the self-reference from the capture
  set, so self-recursive workers float exactly like non-recursive
  ones (the recursive call rewrites to the fresh top identity).
* ``floatExpr`` routes multi-binding ``MLet``/``MLetNoEscape``
  groups through ``tryFloatGroup`` instead of bailing.
* No ``Debug.Trace`` remains: the slice builds ``-Wall -Werror``
  clean (enforced by the probe build below).

``native-hs/clr/`` and ``native-hs/llvm/`` are unchanged in this
slice; their real verifier suites (``check-clr-driver``,
``check-llvm-proto``) run below as multibackend coherence guards,
alongside the WasmGC closure-layout verifier
(``check-wasmgc-closure-slice``) that compiles the edited lowering.

Triad layout (INV-QUAL-007), all on self-authored in-memory MSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: a mutual ``go``/``safe`` group capturing an outer
  parameter floats to two fresh tops with ``[capture, arg]``
  parameters and the emptied ``MLet`` splices away;
* positive (+): a self-recursive single capturing closure floats
  with the self-reference rewritten (never captured), and the same
  mutual group floats under ``MLetNoEscape``;
* negative (-): a higher-order value use, a void-representation
  capture, and a nullary group member each refuse the whole group
  closed (no ``wfloat$`` tops, group preserved).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

WASMGCC = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"

# Pinned GHC default (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC``
# and ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Mandated make binary; ``PATH`` make is the fallback.
MANDATED_MAKE = (
    "/nix/store/531m4zdgqpmqnfqi19y3lj4rnkr98yy0-gnumake-4.4.1/bin/make"
)

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w149 probe: recursive-group closure float behavior.
module Main (main) where

import Data.List (isInfixOf, isPrefixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , localIdent
  )
import MstgToWasmGc (optFloatClosures)

intR :: MstgRep
intR = MstgRep "int"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

topIdent :: MstgIdent
topIdent = glob "top"

nIdent :: MstgIdent
nIdent = localIdent "n" 10

xIdent :: MstgIdent
xIdent = localIdent "x" 11

wildIdent :: MstgIdent
wildIdent = localIdent "wild" 12

goIdent :: MstgIdent
goIdent = localIdent "go" 1

safeIdent :: MstgIdent
safeIdent = localIdent "safe" 2

voidIdent :: MstgIdent
voidIdent = localIdent "void#" 13

extIdent :: MstgIdent
extIdent = glob "extPrint"

-- | One capturing member: @self x = <body>@.
mkMember :: MstgIdent -> MstgExpr -> MstgBind
mkMember self body =
  MstgBind
    (bnd self [intR])
    (MClosure "updatable" "dont-care" [] [bnd xIdent [intR]] body (Just [intR]) Nothing)

callBody :: MstgIdent -> MstgExpr
callBody callee =
  MCase
    (MVar nIdent)
    (bnd wildIdent [intR])
    (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (MDirectCall callee [MVarArg xIdent] [])]

mkModule :: [MstgBinder] -> MstgExpr -> MstgModule
mkModule params topBody =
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
                (bnd topIdent [])
                (MClosure "updatable" "dont-care" [] params topBody (Just [intR]) Nothing)
            ]
        ]
    }

stdModule :: MstgExpr -> MstgModule
stdModule = mkModule [bnd nIdent [intR]]

-- | Regression: mutual @go@/@safe@ group capturing @n@ floats together.
regressionMod :: MstgModule
regressionMod =
  stdModule
    ( MLet
        True
        [ mkMember goIdent (callBody safeIdent)
        , mkMember safeIdent (callBody goIdent)
        ]
        (MDirectCall goIdent [MVarArg nIdent] [])
    )

-- | Positive: self-recursive single capturing closure floats with the
-- self-reference rewritten (never captured).
singleMod :: MstgModule
singleMod =
  stdModule
    ( MLet
        True
        [mkMember goIdent (callBody goIdent)]
        (MDirectCall goIdent [MVarArg nIdent] [])
    )

-- | Positive: the same mutual group under 'MLetNoEscape' floats too.
noescapeMod :: MstgModule
noescapeMod =
  stdModule
    ( MLetNoEscape
        True
        [ mkMember goIdent (callBody safeIdent)
        , mkMember safeIdent (callBody goIdent)
        ]
        (MDirectCall goIdent [MVarArg nIdent] [])
    )

-- | Negative: a value use (@MVar go@) refuses the whole group.
valueUseMod :: MstgModule
valueUseMod =
  stdModule
    ( MLet
        True
        [ mkMember goIdent (callBody safeIdent)
        , mkMember safeIdent (callBody goIdent)
        ]
        (MVar goIdent)
    )

-- | Negative: a void-rep capture refuses the float.
voidMod :: MstgModule
voidMod =
  mkModule [bnd nIdent [intR], bnd voidIdent []]
    ( MLet
        False
        [ MstgBind
            (bnd (localIdent "k" 20) [intR])
            ( MClosure
                "updatable"
                "dont-care"
                []
                [bnd xIdent [intR]]
                ( MCase
                    (MVar voidIdent)
                    (bnd wildIdent [intR])
                    (MPrimAlt intR)
                    [MstgAlt MDefaultAlt [] (MDirectCall extIdent [MVarArg xIdent] [])]
                )
                (Just [intR])
                Nothing
            )
        ]
        (MDirectCall (localIdent "k" 20) [MVarArg nIdent] [])
    )

-- | Negative: a nullary group member refuses the whole group.
nullaryMod :: MstgModule
nullaryMod =
  stdModule
    ( MLet
        True
        [ MstgBind
            (bnd goIdent [intR])
            (MClosure "updatable" "dont-care" [] [] (MVar nIdent) (Just [intR]) Nothing)
        , mkMember safeIdent (callBody goIdent)
        ]
        (MDirectCall safeIdent [MVarArg nIdent] [])
    )

isFloatName :: String -> Bool
isFloatName = isPrefixOf "wfloat$"

topBindNames :: MstgModule -> [String]
topBindNames mod_ =
  [miName (binderIdent b) | MBindGroup _ binds <- mstgItems mod_, MstgBind b _ <- binds]

floatCount :: MstgModule -> Int
floatCount = length . filter isFloatName . topBindNames

floatParams :: MstgModule -> [[MstgIdent]]
floatParams mod_ =
  [ map binderIdent args
  | MBindGroup _ binds <- mstgItems mod_
  , MstgBind b rhs <- binds
  , isFloatName (miName (binderIdent b))
  , MClosure _ _ _ args _ _ _ <- [rhs]
  ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  let outR = optFloatClosures regressionMod
      outS = optFloatClosures singleMod
      outN = optFloatClosures noescapeMod
      outV = optFloatClosures valueUseMod
      outW = optFloatClosures voidMod
      outZ = optFloatClosures nullaryMod
  results <-
    sequence
      [ check "regression/group-floats-two" (floatCount outR == 2)
      , check
          "regression/group-params-capture-first"
          (floatParams outR == [[nIdent, xIdent], [nIdent, xIdent]])
      , check "regression/group-splices-away" (not ("MLet" `isInfixOf` show outR))
      , check "positive/single-self-rec-floats" (floatCount outS == 1)
      , check
          "positive/single-self-not-captured"
          (floatParams outS == [[nIdent, xIdent]])
      , check "positive/noescape-group-floats-two" (floatCount outN == 2)
      , check
          "negative/value-use-refuses"
          (floatCount outV == 0 && "MLet" `isInfixOf` show outV)
      , check
          "negative/void-capture-refuses"
          (floatCount outW == 0 && "MLet" `isInfixOf` show outW)
      , check
          "negative/nullary-member-refuses"
          (floatCount outZ == 0 && "MLet" `isInfixOf` show outZ)
      ]
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w149 group float"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/group-floats-two",
    "PASS regression/group-params-capture-first",
    "PASS regression/group-splices-away",
)

POSITIVE_LINES = (
    "PASS positive/single-self-rec-floats",
    "PASS positive/single-self-not-captured",
    "PASS positive/noescape-group-floats-two",
)

NEGATIVE_LINES = (
    "PASS negative/value-use-refuses",
    "PASS negative/void-capture-refuses",
    "PASS negative/nullary-member-refuses",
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
    mandated = Path(MANDATED_MAKE)
    if mandated.is_file() and os.access(mandated, os.X_OK):
        return str(mandated)
    found = shutil.which("make")
    return found if found else "make"


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the float probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW149Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers", "-package", "directory",
         "-package", "filepath", "-package", "process",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=120,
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


class MbW149Triad(unittest.TestCase):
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
        cls.wasmgc_slice = _run_make("check-wasmgc-closure-slice", 900)
        cls.clr_driver = _run_make("check-clr-driver", 900)
        cls.llvm_proto = _run_make("check-llvm-proto", 900)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact failing-first shape now floats --------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited lowering not -Wall -Werror "
            "clean):\n" + (self.probe_build.stdout or "")
            + (self.probe_build.stderr or ""),
        )

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="probe failed:\n" + self.probe_out[-4000:],
        )
        self.assertNotIn("FAIL ", self.probe_out)
        self.assertNotIn("PROBE-FAIL", self.probe_out)

    def test_regression_group_floats(self) -> None:
        """Mutual capturing group floats to two tops; let splices away."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_group_float_source_pins(self) -> None:
        """The fix is present and trace-free in the owned lowering."""
        text = WASMGCC.read_text(encoding="utf-8")
        self.assertIn("Note [Floated recursive groups in WasmGC]", text)
        self.assertIn("data GroupPlan", text)
        self.assertIn("tryFloatGroup", text)
        # Both multi-binding paths route through the group float.
        self.assertEqual(
            text.count("tryFloatGroup top reps env shadow rec binds body st"),
            2,
        )
        # Self-references are uses, never captures.
        self.assertIn("ident /= binderIdent binder", text)
        # No debug tracing remains (INV-QUAL-004 -Wall -Werror gate).
        self.assertNotIn("Debug.Trace", text)
        self.assertIsNone(re.search(r"(?m)^\s*in\s+trace\s*\(", text))
        self.assertIsNone(re.search(r"\btrace\s*\(\"", text))
        self.assertIsNone(re.search(r"\btrace\s+\"", text))

    # -- positive: valid shapes float + real suites stay green -------

    def test_positive_singles_and_noescape_float(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_wasmgc_closure_slice_verifier(self) -> None:
        proc = self.wasmgc_slice
        self.assertEqual(
            proc.returncode, 0,
            msg="check-wasmgc-closure-slice failed:\n"
            + (proc.stdout + proc.stderr)[-4000:],
        )
        self.assertIn("closure-slice: 12/12 passed", proc.stdout)
        self.assertNotIn("FAIL ", proc.stdout)

    def test_clr_driver_suite(self) -> None:
        proc = self.clr_driver
        self.assertEqual(
            proc.returncode, 0,
            msg="check-clr-driver failed:\n"
            + (proc.stdout + proc.stderr)[-4000:],
        )

    def test_llvm_proto_suite(self) -> None:
        proc = self.llvm_proto
        self.assertEqual(
            proc.returncode, 0,
            msg="check-llvm-proto failed:\n"
            + (proc.stdout + proc.stderr)[-4000:],
        )

    # -- negative: unfloatable shapes refuse closed ------------------

    def test_negative_shapes_refuse(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)


if __name__ == "__main__":
    unittest.main()

