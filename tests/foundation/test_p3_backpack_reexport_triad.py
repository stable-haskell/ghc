# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 Backpack
``_fail``-lane refusal defect (``backpack/reexport`` work order).

Defect -- after ``.bkp`` execution was unblocked (``21b953edf``), every
``backpack_*`` lane on a subset compiler refusing ``--backpack`` (the
``jvm-unknown-java25-ghc`` driver: ``error: unrecognized arguments:
--backpack``, exit 2, observed live) reported ``FAIL:COMPILE`` with the
driver's own diagnostic -- except the ``_fail`` lanes
(``backpack_compile_fail``, ``backpack_typecheck_fail``). A lane
refusal is a nonzero exit, so ``run_one`` fell through to the upstream
failure-golden comparison and reported ``FAIL:STDERR_MISMATCH``:
``55`` ``backpack/should_fail`` cells plus ``backpack/should_run``
``T15379-DataToTag`` (overlapping ``DataToTag`` instances,
``GHC-43085``) were misclassified as rejected-for-the-wrong-reason
when the compiler had never attempted the recipe at all.

Fix (``scripts/run_full_testsuite_matrix.py``): the ``COMPILE_FAIL``
verdict path short-circuits a lane refusal -- a ``backpack_*`` lane
whose compiler exits 2 naming the ``--backpack`` flag -- to
``FAIL:COMPILE`` carrying the driver's own diagnostic
(``EXPECTED_BROKEN`` with raw ``FAIL:COMPILE`` when gated), exactly
like the ``COMPILE_OK`` lanes. The rule keys on the runner lane plus
the usage-error signal, never on test or driver names, so stock GHC
(exit 1 for genuine failures, verified live) never triggers it.

Scope (``INV-TEST-001..004``): no oracle, threshold, normalizer, or
classification is weakened -- stock verdicts are byte-identical before
and after (``135`` ``PASS`` + ``4`` ``EXPECTED_BROKEN`` + ``2``
``UNEXPECTED_PASS`` + ``2`` ``BLOCKED:makefile_test`` over the four
suites), and genuinely unsupported shapes stay honest
(``makefile_test`` ``BLOCKED``, missing recipes ``SKIPPED``).

Representatives -- the work-order ``backpack/reexport`` ``bkpreex01``,
``bkpreex02``, ``bkpreex06``, ``bkpreex07``, ``bkpreex08`` (all
``backpack_typecheck``, all stock-``PASS``), plus the
``backpack/should_compile`` and ``backpack/should_run`` suites. The
exact live reproducer is upstream ``T15379-DataToTag``
(``backpack/should_run``, ``backpack_compile_fail``): its verbatim
recipe and ``.stderr`` golden are committed under
``fixtures/testsuite_backpack/`` (byte-identical to the pinned GHC
source, SHA-256 pinned in the fix commit), so the regression leg
replays the identical lane/refusal/golden shape with no ``testsuite/``
checkout required.

Regression leg: the exact failing-first reproducer shape -- a
``backpack_*_fail`` recipe with a genuine upstream golden on a
refusing compiler -- reported ``FAIL:STDERR_MISMATCH`` before the fix
and reports ``FAIL:COMPILE`` after, on ``normal`` and ``O2`` and on
both ``_fail`` runners.
Positive (``+``) leg: valid boundary/general inputs across the repaired
path -- a genuine stock rejection still matches its golden byte-for-
byte (``correctly rejected``) on both ``_fail`` runners, a corrupt
recipe (``GHC-58481`` parse refusal) is still correctly rejected, and
a genuine stock failure on the ``COMPILE_OK`` lane still reports
``FAIL:COMPILE`` (the short-circuit leaks nowhere).
Negative (``-``) leg: missing recipes stay ``SKIPPED`` and
``makefile_test`` entries stay ``BLOCKED`` without spawning any
compiler, and a lane refusal never reports ``PASS``, ``BLOCKED``, or
``SKIPPED`` and never matches a golden.
"""

import importlib.util
import json
import shutil
import stat
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
FIXTURES = REPO / "tests" / "foundation" / "fixtures" / "testsuite_backpack"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Work-order representatives: reexport typecheck lanes, all stock-PASS.
REPRESENTATIVES = ("backpack/reexport:bkpreex01",
                   "backpack/reexport:bkpreex02",
                   "backpack/reexport:bkpreex06",
                   "backpack/reexport:bkpreex07",
                   "backpack/reexport:bkpreex08")

# The exact live reproducer (upstream backpack/should_run
# T15379-DataToTag, backpack_compile_fail): verbatim recipe + golden.
REPRO = "T15379-DataToTag"


def _load(mod_name):
    spec = importlib.util.spec_from_file_location(
        mod_name, SCRIPTS / (mod_name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[mod_name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")


def _pinned_ghc():
    for cand in (shutil.which("ghc"),
                 "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"
                 "-ghc-jvm-native-oracle-9.14/bin/ghc"):
        if cand and Path(cand).is_file():
            return cand
    return None


def _fixture_bytes(name):
    return (FIXTURES / name).read_bytes()


def _stage_tree(parent, stems, goldens):
    """Stage a fake ghcsource root plus goldens from committed fixtures."""
    root = Path(parent) / "ghcsource"
    suite = root / "testsuite" / "tests" / "backpack" / "triad"
    suite.mkdir(parents=True, exist_ok=True)
    for stem in stems:
        shutil.copy(FIXTURES / (stem + ".bkp"), suite / (stem + ".bkp"))
    for name, data in goldens.items():
        (suite / name).write_bytes(data)
    return root


def _repro_tree(parent):
    """Stage the exact reproducer recipe plus its upstream golden."""
    return _stage_tree(parent, (REPRO,),
                       {REPRO + ".stderr": _fixture_bytes(REPRO + ".stderr")})


class ReexportRepresentativesTest(unittest.TestCase):
    """The work-order reexport cells are ``backpack_typecheck`` lanes."""

    def test_representatives_are_typecheck_lanes(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"]: t for t in catalog["tests"]}
        for rid in REPRESENTATIVES:
            with self.subTest(rep=rid):
                self.assertIn(rid, by_id)
                self.assertEqual(by_id[rid]["r"], "backpack_typecheck")


class _Harness(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="p3bkpref-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.out = self.tmp / "out"
        (self.out / ".scratch").mkdir(parents=True, exist_ok=True)

    def _test(self, name, runner, **extra):
        t = {"id": "backpack/triad:" + name, "b": 16,
             "s": "backpack/triad",
             "f": "testsuite/tests/backpack/triad/all.T", "l": 1,
             "n": name, "r": runner, "col": 0}
        t.update(extra)
        return t

    def _shim(self):
        shim = self.tmp / "jvm-ghc"
        shim.write_text(
            "#!/bin/sh\nexec %s -B %s executable \"$@\"\n"
            % (sys.executable, SCRIPTS / "ghc_jvm.py"),
            encoding="utf-8")
        shim.chmod(shim.stat().st_mode
                   | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        return str(shim)

    def _shim_args(self, root, way="normal"):
        return SimpleNamespace(
            way=way, target="jvm-temurin", ghcsource=str(root),
            compiler=self._shim(), test_timeout=60)


class FailLaneRefusalRegressionTest(_Harness):
    """Exact failing-first reproducer: ``_fail`` lane, refusing compiler.

    Pre-fix this reported ``FAIL:STDERR_MISMATCH``: the driver's lane
    refusal (exit 2 naming ``--backpack``) was compared against the
    upstream ``GHC-43085`` golden as if the recipe had been attempted.
    """

    def test_fail_lanes_report_fail_compile_on_refusal(self):
        root = _repro_tree(self.tmp)
        for runner in ("backpack_compile_fail",
                       "backpack_typecheck_fail"):
            for way in ("normal", "O2"):
                with self.subTest(runner=runner, way=way):
                    rec = matrix.run_one(
                        self._test(REPRO, runner),
                        self._shim_args(root, way=way), self.out)
                    self.assertEqual(rec["status"], "FAIL:COMPILE", rec)
                    self.assertEqual(rec.get("actual_exit"), 2, rec)
                    self.assertIn("unrecognized arguments: --backpack",
                                  rec["detail"], rec)


class GenuineRejectionPositiveTest(_Harness):
    """Valid inputs across the repaired path (needs the pinned oracle)."""

    def setUp(self):
        super().setUp()
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live stock proof")
        self.ghc = ghc

    def _stock_args(self, root, way="normal"):
        return SimpleNamespace(
            way=way, target="stock-ghc-oracle", ghcsource=str(root),
            compiler=self.ghc, test_timeout=120)

    def test_genuine_rejection_matches_golden(self):
        # Boundary: the exact reproducer recipe genuinely rejected by
        # stock GHC still verifies against its upstream golden on both
        # ``_fail`` runners -- the short-circuit never fires for an
        # attempted compilation (stock exits 1, never 2).
        root = _repro_tree(self.tmp)
        for runner in ("backpack_compile_fail",
                       "backpack_typecheck_fail"):
            with self.subTest(runner=runner):
                rec = matrix.run_one(
                    self._test(REPRO, runner),
                    self._stock_args(root), self.out)
                self.assertEqual(rec["status"], "PASS", rec)
                self.assertIn("correctly rejected: stderr vs "
                              + REPRO + ".stderr", rec["detail"], rec)

    def test_corrupt_recipe_rejected(self):
        # Corrupt input (``GHC-58481`` parse refusal) fails closed: the
        # recipe is rejected (no unexpected compile success) without
        # any golden staged. The committed caret-rendered transcript
        # stays untouched for the cluster triad's cassette parity.
        root = _stage_tree(self.tmp, ("bktribad",), {})
        rec = matrix.run_one(
            self._test("bktribad", "backpack_compile_fail"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("correctly rejected: no stderr oracle",
                      rec["detail"], rec)

    def test_compile_lane_genuine_failure_unchanged(self):
        # The ``COMPILE_OK`` lane never short-circuits: a genuinely
        # broken recipe on stock still reports ``FAIL:COMPILE``.
        root = _repro_tree(self.tmp)
        rec = matrix.run_one(
            self._test(REPRO, "backpack_compile"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "FAIL:COMPILE", rec)


class LaneRefusalNegativeTest(_Harness):
    """Refusals and unsupported shapes fail closed without fabrication."""

    def _no_compiler_args(self, root):
        return SimpleNamespace(
            way="normal", target="jvm-temurin", ghcsource=str(root),
            compiler=str(self.tmp / "no-such-compiler"),
            test_timeout=60)

    def test_missing_recipe_skipped_without_spawning(self):
        # The no-such-compiler proves no compiler is spawned: a missing
        # recipe short-circuits to ``SKIPPED`` first.
        root = _stage_tree(self.tmp, (), {})
        rec = matrix.run_one(
            self._test("nosuchrecipe", "backpack_compile"),
            self._no_compiler_args(root), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_BACKPACK_RECIPE", rec["detail"])

    def test_cabal_entry_stays_blocked_without_spawning(self):
        root = _stage_tree(self.tmp, (), {})
        test = {"id": "backpack/cabal:bkpcabal01", "b": 16,
                "s": "backpack/cabal",
                "f": "testsuite/tests/backpack/cabal/all.T", "l": 1,
                "n": "bkpcabal01", "r": "makefile_test", "col": 0}
        rec = matrix.run_one(test, self._no_compiler_args(root), self.out)
        self.assertEqual(rec["status"], "BLOCKED", rec)
        self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"])

    def test_refusal_never_passes_blocks_or_skips(self):
        # The shim needs no GHC: the refusal happens in driver arg
        # parsing. A lane refusal must never verdict ``PASS``,
        # ``BLOCKED``, or ``SKIPPED``, and must carry the driver's own
        # diagnostic rather than matching any golden.
        root = _repro_tree(self.tmp)
        for runner in ("backpack_compile_fail",
                       "backpack_typecheck_fail"):
            with self.subTest(runner=runner):
                rec = matrix.run_one(
                    self._test(REPRO, runner),
                    self._shim_args(root), self.out)
                self.assertEqual(rec["status"], "FAIL:COMPILE", rec)
                self.assertIn("--backpack", rec["detail"], rec)


if __name__ == "__main__":
    unittest.main()
