#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 wasmgc-phase2 triad: rbTreeInsert binder-rep drift + CLI contract (w202-01).

``job-1624`` (``x86_64-linux-9``) failed ``make check-wasmgc-phase2`` with::

    FAIL rbTreeInsert/opt0 prepare prepare failed: lint: [LintError {lintScope = "module", lintMessage = "binder rep drift: v:w:106"}]
    FAIL rbTreeInsert/opt6 prepare prepare failed: opt6: [LintError {lintScope = "input:module", lintMessage = "binder rep drift: v:w:106"}]
    ...
    FAIL poisoned CLI exit (want "ExitSuccess", got "ExitFailure 1")

Root causes (both fixed in this slice, assertions untouched per
INV-TEST-003):

* MSTG representation: ``kernRbTreeInsert`` reused the local identity
  ``("w", 106)`` with two representations in one module. The
  ``balance`` decision subtrees derive binders from ordinal base 100,
  so ``checkRAt 100`` introduces a ``ref:RbTy`` case binder
  ``("w", 106)`` (``w``'s ``b+6`` slot), while ``blackHeight`` bound an
  ``int`` case scrutinee at the same ``("w", 106)``. ``MstgLint``
  keys representation consistency on the bare local identity
  module-wide, hence the drift. The fix moves the ``blackHeight``
  colour-scrutinee binder to the free ordinal ``5006`` and corrects the
  ``balance`` note (module-wide, not per-function).
* CLI contract: ``wasmgc-bench-runner`` unconditionally prepared every
  kernel and exited non-zero when any row failed, including under
  ``--list-kernels``. Listing is now a pure contract: print the kernel
  names and exit 0 without preparing anything, so listing stays green
  (and tool-free) however the kernels fare.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact failing-first reproducers -- ``prepareKernel``
  for ``rbTreeInsert`` at opt0 (was ``Left "lint: ... v:w:106"``) and
  at opt6 (was ``Left "opt6: ... v:w:106"``), the merged-module
  ``lintErrors`` free of ``binder rep drift``, and the poisoned-PATH
  ``--list-kernels`` run exiting 0 -- fail before the fix and pass
  after.
* positive (+): ``rbTreeInsert`` evaluates to its expected
  ``15120 + 1000000 * blackHeight = [4015120]`` at both opt levels,
  simulator values agree with the evaluator, the corpus still holds 15
  uniquely-named kernels, and the full runner exits 0 with
  ``rbTreeInsert opt0/opt6 values=[4015120] ... OK`` rows.
* negative (-): a synthetic module reusing one local identity with
  ``int`` and ``ref:T`` reps is refused by ``lintErrors`` with a
  ``binder rep drift`` diagnostic and fails the optimizer pipeline
  closed (``Left``), and the poisoned-PATH listing records zero tool
  hits (hostile ``clang``/``ld``/``as``/``wasm-ld``/``python`` shims).

Portability: probes build with ``ghc --make -Wall -Werror`` (both
``PINNED_GHC`` 9.14 and ``GHC98`` 9.8.4 legs) at ``-O0`` so
memory-bounded lanes can run them; the optimizer-pipeline behaviour
(incl. opt6) is still exercised at probe *runtime* via
``prepareKernel``/``runMstgPipeline``. The ``-O1`` authority stays
``make check-wasmgc-phase2``. The ``_ghc_link_opts`` helper still
centralizes the Linux-only ``-optl-lcrypto`` flag
(``sys.platform.startswith('linux')``), and ``-outputdir`` always
points inside the per-test tempdir so no ``.hi``/``.o`` leaks under
``native-hs/``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w202-01 probe: rbTreeInsert binder-rep-drift regression + fix legs.
module Main (main) where

import Data.List (isInfixOf, nub)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , mstgVersion
  , wasmGcProfile
  )
import MstgLint (LintError (..), lintErrors)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import WasmGcBenchCorpus (BenchKernel (..), benchCorpus, kernelByName)
import WasmGcBenchRun (Prepared (..), prepareKernel)
import WasmGcMultiLinker (mergeMstgModules)
import WasmGcPhase2Sim (Phase2Outcome (..))

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- | A module reusing one local identity with two representations.
-- 'lintErrors' must refuse it with a rep-drift diagnostic and the
-- optimizer pipeline must fail closed.
driftMod :: MstgModule
driftMod =
  MstgModule
    { mstgUnit = "wo55"
    , mstgName = "Drift"
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = mstgVersion
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems =
        [ MBindGroup
            False
            [ MstgBind driftInt (MThunk (MLit (NumberLit "int" "1")))
            , MstgBind driftRef (MThunk (MLit (NumberLit "int" "2")))
            ]
        ]
    }
  where
    driftInt =
      MstgBinder
        (MstgIdent Nothing Nothing "v" "w" Nothing (Just 9001))
        [MstgRep "int"]
        Nothing
    driftRef =
      MstgBinder
        (MstgIdent Nothing Nothing "v" "w" Nothing (Just 9001))
        [MstgRep "ref:T"]
        Nothing

mergedLintClean :: BenchKernel -> Bool
mergedLintClean kern = case mergeMstgModules (bkModules kern) of
  Left _ -> False
  Right merged -> null (lintErrors merged)

valuesMatch :: BenchKernel -> Bool
valuesMatch kern = case (prepareKernel kern 0, prepareKernel kern 6) of
  (Right p0, Right p6) ->
    prepEval p0 == bkExpected kern && prepEval p6 == bkExpected kern
  _ -> False

simAgrees :: BenchKernel -> Bool
simAgrees kern = case (prepareKernel kern 0, prepareKernel kern 6) of
  (Right p0, Right p6) ->
    poValues (prepOutcome p0) == prepEval p0
      && poValues (prepOutcome p6) == prepEval p6
  _ -> False

corpusShape :: Bool
corpusShape =
  length benchCorpus == 15
    && length (nub (map bkName benchCorpus)) == 15

driftLintRefused :: Bool
driftLintRefused =
  any (isInfixOf "binder rep drift" . lintMessage) (lintErrors driftMod)

driftOptRefused :: Bool
driftOptRefused =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline driftMod of
    Left _ -> True
    Right _ -> False

main :: IO ()
main = case kernelByName "rbTreeInsert" of
  Nothing -> do
    putStrLn "FAIL regression/rbtree-present"
    hPutStrLn stderr "PROBE-FAIL: rbTreeInsert kernel missing"
    exitFailure
  Just kern -> do
    results <-
      sequence
        [ check "regression/rbtree-opt0-prepare-ok" (isRight (prepareKernel kern 0))
        , check "regression/rbtree-opt6-prepare-ok" (isRight (prepareKernel kern 6))
        , check "regression/rbtree-merged-lint-clean" (mergedLintClean kern)
        , check "positive/rbtree-values" (valuesMatch kern)
        , check "positive/rbtree-sim-agrees" (simAgrees kern)
        , check "positive/corpus-fifteen-unique" corpusShape
        , check "negative/synthetic-drift-lint-refused" driftLintRefused
        , check "negative/synthetic-drift-opt-refused" driftOptRefused
        ]
    if and results
      then exitSuccess
      else do
        hPutStrLn stderr "PROBE-FAIL: w202-01 rbtree triad"
        exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/rbtree-opt0-prepare-ok",
    "PASS regression/rbtree-opt6-prepare-ok",
    "PASS regression/rbtree-merged-lint-clean",
)

POSITIVE_LINES = (
    "PASS positive/rbtree-values",
    "PASS positive/rbtree-sim-agrees",
    "PASS positive/corpus-fifteen-unique",
)

NEGATIVE_LINES = (
    "PASS negative/synthetic-drift-lint-refused",
    "PASS negative/synthetic-drift-opt-refused",
)

KERNEL_NAMES = (
    "fib20",
    "tak",
    "collatz27",
    "tailSum100000",
    "mutualEvenOdd100000",
    "adtTreeSum",
    "listMapFold",
    "higherOrderPap",
    "diamondLazySharing",
    "nqueens8",
    "rbTreeInsert",
    "unboxedQuotRem",
    "multiModMath",
    "multiModList",
    "wasiPrintSum",
)

SHIM_NAMES = ("clang", "ld", "as", "wasm-ld", "python", "python3")

RBTREE_ROWS = (
    "rbTreeInsert opt0 values=[4015120]",
    "rbTreeInsert opt6 values=[4015120]",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _ghc98() -> str | None:
    """Resolve a GHC 9.8.4 for the cross-version cleanliness leg."""
    cand = os.environ.get("GHC98")
    if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
        return cand
    found = shutil.which("ghc-9.8.4")
    if found:
        return found
    for via in sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc")):
        if via.is_file() and os.access(via, os.X_OK):
            return str(via)
    return None


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    return env


def _build(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str],
        Path, Path]:
    """Build the w202-01 probe and runner ``-Wall -Werror`` clean.

    Both binaries share one ``-outputdir`` inside ``tmp`` so the
    second build reuses the first one's objects; nothing lands under
    ``native-hs/``.
    """
    src = tmp / "MbW202Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir(exist_ok=True)
    probe = tmp / "probe"
    runner = tmp / "runner"
    common = (
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded",
         "-rtsopts",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg"]
        + _ghc_link_opts()
    )
    build_probe = subprocess.run(
        common + ["-main-is", "Main", str(src),
                  "-outputdir", str(objdir), "-o", str(probe)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
        env=_env(),
    )
    build_runner = subprocess.run(
        common + ["-main-is", "Main",
                  "native-hs/wasmgc/WasmGcBenchMain.hs",
                  "-outputdir", str(objdir), "-o", str(runner)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
        env=_env(),
    )
    return build_probe, build_runner, probe, runner


class MbW202Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.runner_build, cls.probe, cls.runner = \
            _build(ghc, tmp)
        cls.probe_run = None
        cls.runner_run = None
        cls.list_run = None
        cls.list_hits = None
        if cls.probe_build.returncode == 0 and cls.probe.is_file():
            cls.probe_run = subprocess.run(
                [str(cls.probe)], capture_output=True, text=True,
                timeout=300, env=_env(),
            )
        if cls.runner_build.returncode == 0 and cls.runner.is_file():
            cls.runner_run = subprocess.run(
                [str(cls.runner)], capture_output=True, text=True,
                timeout=300, cwd=str(ROOT), env=_env(),
            )
            shim_dir = tmp / "shims"
            shim_dir.mkdir(exist_ok=True)
            hits = shim_dir / "hits.log"
            if hits.exists():
                hits.unlink()
            for tool in SHIM_NAMES:
                shim = shim_dir / tool
                shim.write_text(
                    "#!/bin/sh\necho %s >> %s\nexit 1\n" % (tool, hits),
                    encoding="utf-8",
                )
                shim.chmod(0o755)
            poisoned = _env()
            poisoned["PATH"] = "%s%s%s" % (
                shim_dir, os.pathsep, poisoned.get("PATH", ""))
            cls.list_run = subprocess.run(
                [str(cls.runner), "--list-kernels"],
                capture_output=True, text=True, timeout=120,
                cwd=str(ROOT), env=poisoned,
            )
            cls.list_hits = hits.read_text(encoding="utf-8") \
                if hits.exists() else ""
        cls.probe_out = (
            (cls.probe_run.stdout + cls.probe_run.stderr)
            if cls.probe_run is not None else ""
        )
        cls.run_out = (
            (cls.runner_run.stdout + cls.runner_run.stderr)
            if cls.runner_run is not None else ""
        )
        cls.list_out = (
            (cls.list_run.stdout + cls.list_run.stderr)
            if cls.list_run is not None else ""
        )

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact failing-first shapes ------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited slice not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_runner_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.runner_build.returncode, 0,
            msg="runner build failed (edited slice not -Wall -Werror "
            f"clean):\n{self.runner_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertIsNotNone(self.probe_run, msg="probe never ran")
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        self.assertIsNotNone(self.probe_run, msg="probe never ran")
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_regression_poisoned_list_exits_zero(self) -> None:
        """job-1624: poisoned ``--list-kernels`` exited 1; now 0."""
        self.assertIsNotNone(self.list_run, msg="list run never ran")
        self.assertEqual(
            self.list_run.returncode, 0,
            msg="poisoned --list-kernels failed:\n"
            f"{self.list_out[-4000:]}")
        for name in KERNEL_NAMES:
            with self.subTest(kernel=name):
                self.assertIn(name, self.list_run.stdout)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        self.assertIsNotNone(self.probe_run, msg="probe never ran")
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_positive_runner_run_green(self) -> None:
        self.assertIsNotNone(self.runner_run, msg="runner never ran")
        self.assertEqual(
            self.runner_run.returncode, 0,
            msg=f"runner run failed:\n{self.run_out[-4000:]}")
        for row in RBTREE_ROWS:
            with self.subTest(row=row):
                self.assertIn(row, self.runner_run.stdout)
        self.assertIn("rbTreeInsert opt0", self.runner_run.stdout)
        self.assertIn(" OK", self.runner_run.stdout)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        self.assertIsNotNone(self.probe_run, msg="probe never ran")
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_negative_poisoned_shims_silent(self) -> None:
        """Adversarial PATH: listing must not reach any host tool."""
        self.assertIsNotNone(self.list_run, msg="list run never ran")
        self.assertEqual(self.list_hits, "")

    # -- cross-version cleanliness -----------------------------------

    def test_ghc98_wall_werror_clean(self) -> None:
        ghc98 = _ghc98()
        if ghc98 is None:
            self.skipTest("no GHC 9.8.4 available (GHC98/PATH/nix)")
        tmp = Path(self.tmpdir.name) / "ghc98"
        objdir = tmp / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        for main in ("native-hs/wasmgc/WasmGcBenchMain.hs",
                     "native-hs/wasmgc/WasmGcPhase2Check.hs"):
            with self.subTest(main=main):
                proc = subprocess.run(
                    [ghc98, "--make", "-Wall", "-Werror", "-fno-code",
                     "-inative-hs/wasmgc", "-inative-hs/mstg",
                     "-inative-hs/jstg",
                     "-main-is", "Main", main,
                     "-outputdir", str(objdir),
                     "-o", str(tmp / "out")],
                    capture_output=True, text=True, timeout=600,
                    cwd=str(ROOT), env=_env(),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"{main} not -Wall -Werror clean under 9.8.4:\n"
                    f"{proc.stderr[-4000:]}")

    # -- portability guards -------------------------------------------

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])

    def test_no_artifact_leaks(self) -> None:
        """Builds use tempdir -outputdir: no .hi/.o under native-hs/."""
        leaks = sorted(
            str(p) for p in (ROOT / "native-hs").rglob("*")
            if p.suffix in (".hi", ".o")
        )
        self.assertEqual(leaks, [])


if __name__ == "__main__":
    unittest.main(verbosity=2)

