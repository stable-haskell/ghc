# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 Backpack
cluster remediation (``ts-cluster-o2-backpack-blocked``: ``135``
``backpack/`` tests BLOCKED on ``jvm-temurin/O2``).

Defect -- after ``.bkp`` execution was unblocked (``21b953edf``) and
``_fail``-lane refusals were fixed (``9a079dd8f``), every JVM-lane
Backpack success-lane refusal reported ``FAIL:COMPILE``: the driver
(``jvm-unknown-java25-ghc``: ``error: unrecognized arguments:
--backpack``, exit 2, observed live) refuses the ``--backpack`` lane
flag at arg-parse time, before reading any recipe -- even a trivially
concrete two-unit recipe. The recipe was never attempted, yet the
verdict read as a product compile failure. The product genuinely lacks
Backpack elaboration: indefinite units, signatures,
thinning/renaming, and per-unit instantiation need upstream
``--backpack`` indefinite-``.hi`` semantics, and the pinned frontend
has no ``.hsig``/Backpack support (no matches in
``frontend/``/``backend/``/``jvm/``/``native-hs/``) -- so no
``backpack/`` recipe can pass on the JVM lane in this slot, and a
general driver-side elaborator would be a multi-slot feature, not a
per-test special-case.

Fix (``scripts/run_full_testsuite_matrix.py``): a general lane+signal
rule -- a ``backpack_*`` success-expected lane
(``backpack_compile``, ``backpack_typecheck``, ``backpack_run``)
whose compiler refuses the lane itself (exit 2 naming ``--backpack``)
reports ``BLOCKED:UNSUPPORTED_BACKPACK`` with the driver's own
diagnostic, exactly like ``BLOCKED:UNSUPPORTED_RUNNER`` for
``cabal``/``makefile_test``/``run_command`` entries and
``BLOCKED:UNSUPPORTED_C_INPUTS`` for native companions. The rule keys
on the runner lane plus the usage-error signal, never on test or
driver names, so stock GHC (exit 1 for genuine failures, verified
live) never triggers it. ``_fail`` lanes keep the ``FAIL:COMPILE``
classification (a refusal is still a compile failure there, never a
golden comparison), missing recipes stay ``SKIPPED``, and
expect-broken gates are never consumed by a never-attempted lane.

Scope (``INV-TEST-001..004``): no oracle, threshold, normalizer, or
classification is weakened -- stock verdicts are byte-identical before
and after (genuine rejections still match goldens, genuine stock
failures still ``FAIL:COMPILE``, signature/thinning recipes still
execute on the oracle), and unsupported shapes stay honest.

Regression leg: the exact failing-first reproducer shape -- a JVM-lane
``backpack_*`` success-lane refusal (the upstream ``T15379-DataToTag``
recipe plus a concrete two-unit recipe) reported ``FAIL:COMPILE``
before the fix and reports ``BLOCKED:UNSUPPORTED_BACKPACK`` after, on
``normal`` and ``O2`` and on all three success-expected lanes.
Positive (``+``) leg: valid boundary/general inputs across the repaired
path -- stock GHC still executes the concrete, run, fail, and
signature/thinning recipes (the classification never fires for an
attempted compilation), a genuine stock failure on the ``COMPILE_OK``
lane still reports ``FAIL:COMPILE``, and the ``_fail``-lane refusal
classification is retained byte-for-byte.
Negative (``-``) leg: corrupt and cyclic recipes fail closed on the
oracle with no hang, missing recipes stay ``SKIPPED`` and
``cabal``/``makefile``/``run_command`` entries stay
``BLOCKED:UNSUPPORTED_RUNNER`` without spawning any compiler, a gated
refusal never consumes ``expect_broken``, and a lane refusal never
reports ``PASS`` and never matches a golden.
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
# T15379-DataToTag, indefinite-unit + thinning recipe): verbatim
# recipe + golden, committed under fixtures/.
REPRO = "T15379-DataToTag"

# Synthetic general-shape probes (committed cassettes, byte-identical
# to the pinned oracle): concrete compile, run, genuine failure,
# signature/thinning typecheck, self-dependency cycle, bad exit code,
# corrupt recipe.
CONCRETE = "bktricompile"
RUN = "bktrirun"
FAIL = "bktrifail"
SIGTHIN = "bktritc"
CYCLE = "bktricyc"
EXIT = "bktriexit"
BAD = "bktribad"

SUCCESS_LANES = ("backpack_compile", "backpack_typecheck", "backpack_run")
FAIL_LANES = ("backpack_compile_fail", "backpack_typecheck_fail")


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
    """Stage a fake ghcsource plus goldens from committed fixtures."""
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


class ClusterScopeTest(unittest.TestCase):
    """The work-order cluster is Backpack lanes plus cabal/make entries."""

    def test_representatives_are_typecheck_lanes(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"]: t for t in catalog["tests"]}
        for rid in REPRESENTATIVES:
            with self.subTest(rep=rid):
                self.assertIn(rid, by_id)
                self.assertEqual(by_id[rid]["r"], "backpack_typecheck")

    def test_cluster_shapes_are_known_lanes(self):
        # Every backpack/ id is either an executed backpack_* lane (the
        # remediated surface) or a cabal/process entry that stays
        # BLOCKED:UNSUPPORTED_RUNNER (needs cabal or make, never just
        # ghc --backpack) -- no other shape may hide in the cluster.
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        allowed = set(matrix.BACKPACK_RUNNERS) | {"makefile_test",
                                                  "run_command"}
        lane_ids = [t for t in catalog["tests"]
                    if str(t.get("id", "")).startswith("backpack")]
        self.assertGreater(len(lane_ids), 100)
        for t in lane_ids:
            with self.subTest(tid=t["id"]):
                self.assertIn(t.get("r"), allowed, t["id"])

    def test_cabal_entries_are_makefile_or_run_command_lanes(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cabal = [t for t in catalog["tests"]
                 if str(t.get("id", "")).startswith("backpack/cabal")]
        self.assertGreater(len(cabal), 0)
        for t in cabal:
            with self.subTest(tid=t["id"]):
                self.assertIn(t.get("r"),
                              ("makefile_test", "run_command"))


class _Harness(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="p3bkps2-"))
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


class LaneRefusalReclassificationRegressionTest(_Harness):
    """Exact failing-first shape: success-lane refusal was FAIL:COMPILE.

    Pre-fix these reported ``FAIL:COMPILE``: the driver's lane refusal
    (exit 2 naming ``--backpack``) read as a product compile failure
    even though no recipe was attempted. Post-fix the same signal
    reports the missing feature explicitly.
    """

    def test_success_lanes_report_unsupported_backpack(self):
        for recipe in (REPRO, CONCRETE):
            root = _repro_tree(self.tmp) if recipe == REPRO else \
                _stage_tree(self.tmp, (recipe,), {})
            for runner in SUCCESS_LANES:
                for way in ("normal", "O2"):
                    with self.subTest(recipe=recipe, runner=runner,
                                      way=way):
                        rec = matrix.run_one(
                            self._test(recipe, runner),
                            self._shim_args(root, way=way), self.out)
                        self.assertEqual(rec["status"], "BLOCKED", rec)
                        self.assertIn("BLOCKED:UNSUPPORTED_BACKPACK",
                                      rec["detail"], rec)
                        self.assertIn("runner=" + runner, rec["detail"],
                                      rec)
                        self.assertIn("unrecognized arguments: --backpack",
                                      rec["detail"], rec)
                        self.assertEqual(rec.get("actual_exit"), 2, rec)


class OracleValidityPositiveTest(_Harness):
    """Valid inputs across the repaired path (needs the pinned oracle).

    The reclassification must never fire for an attempted compilation:
    stock GHC executes the concrete, run, fail, and
    signature/thinning shapes, and genuine stock failures keep their
    honest verdicts. The ``_fail``-lane refusal classification is
    retained byte-for-byte on the JVM shim (no oracle needed there).
    """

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

    def test_stock_executes_concrete_recipe(self):
        # Boundary: the trivially concrete multi-unit recipe the JVM
        # driver refuses unread is valid input -- stock compiles it.
        root = _stage_tree(self.tmp, (CONCRETE,), {})
        rec = matrix.run_one(
            self._test(CONCRETE, "backpack_compile"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)

    def test_stock_runs_backpack_program(self):
        # General: a multi-unit run recipe links and executes with the
        # upstream stdout (golden staged from the committed cassette).
        root = _stage_tree(self.tmp, (RUN,),
                           {RUN + ".stdout":
                            _fixture_bytes(RUN + ".run.stdout")})
        rec = matrix.run_one(
            self._test(RUN, "backpack_run"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)

    def test_stock_run_propagates_guest_exit_code(self):
        # Boundary: a linked program exiting nonzero (exit 3) reports
        # ``FAIL:RUNTIME`` with the guest code -- run-lane exit
        # semantics transfer unchanged through the Backpack path.
        root = _stage_tree(self.tmp, (EXIT,), {})
        rec = matrix.run_one(
            self._test(EXIT, "backpack_run"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "FAIL:RUNTIME", rec)
        self.assertIn("exit 3", rec["detail"], rec)

    def test_stock_rejects_genuine_failure_against_upstream_golden(self):
        # Valid: a genuinely broken recipe is still correctly rejected
        # against its upstream golden -- the refusal rule never fires
        # for an attempted compilation (stock exits 1, never 2). The
        # cluster's exact reproducer carries the real upstream
        # ``.stderr`` golden (progress lines merged in, exactly like
        # ``testlib``); the matrix always compiles with the
        # no-caret diagnostic baseline, so synthetic bare-``ghc``
        # cassettes are parity data only, never goldens here.
        root = _repro_tree(self.tmp)
        rec = matrix.run_one(
            self._test(REPRO, "backpack_compile_fail"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("correctly rejected: stderr vs "
                      + REPRO + ".stderr", rec["detail"], rec)

    def test_stock_genuine_failure_on_compile_lane_unchanged(self):
        # The ``COMPILE_OK`` lane never short-circuits: a genuine
        # stock failure still reports ``FAIL:COMPILE``.
        root = _stage_tree(self.tmp, (FAIL,), {})
        rec = matrix.run_one(
            self._test(FAIL, "backpack_compile"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "FAIL:COMPILE", rec)

    def test_stock_executes_signature_thinning_recipe(self):
        # Corpus: the indefinite-unit + thinning/renaming shape that
        # requires upstream indefinite-``.hi`` semantics executes on
        # the oracle -- only the subset JVM lane must refuse it.
        root = _stage_tree(self.tmp, (SIGTHIN,), {})
        rec = matrix.run_one(
            self._test(SIGTHIN, "backpack_typecheck"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)

    def test_fail_lane_refusal_classification_retained(self):
        # Retained: a ``_fail``-lane refusal is still a compile
        # failure on the JVM lane, never a golden comparison and
        # never ``BLOCKED`` -- the prior triad's contract holds.
        root = _repro_tree(self.tmp)
        for runner in FAIL_LANES:
            with self.subTest(runner=runner):
                rec = matrix.run_one(
                    self._test(REPRO, runner),
                    self._shim_args(root), self.out)
                self.assertEqual(rec["status"], "FAIL:COMPILE", rec)
                self.assertIn("unrecognized arguments: --backpack",
                              rec["detail"], rec)


class ClosedRefusalNegativeTest(_Harness):
    """Adversarial and unsupported inputs fail closed deterministically."""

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

    def _no_compiler_args(self, root):
        return SimpleNamespace(
            way="normal", target="jvm-temurin", ghcsource=str(root),
            compiler=str(self.tmp / "no-such-compiler"),
            test_timeout=60)

    def test_corrupt_recipe_rejected_without_hang(self):
        # Corrupt input (``GHC-58481`` parse refusal) fails closed:
        # rejected without any golden staged and without hanging.
        root = _stage_tree(self.tmp, (BAD,), {})
        rec = matrix.run_one(
            self._test(BAD, "backpack_compile_fail"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("correctly rejected", rec["detail"], rec)

    def test_cyclic_recipe_fails_closed(self):
        # Adversarial: a self-dependent unit is refused (no cycle
        # hang, no golden needed) -- verified live as ``PASS``
        # (``correctly rejected: no stderr oracle``), never BLOCKED.
        root = _stage_tree(self.tmp, (CYCLE,), {})
        rec = matrix.run_one(
            self._test(CYCLE, "backpack_compile_fail"),
            self._stock_args(root), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("correctly rejected", rec["detail"], rec)

    def test_missing_recipe_skipped_without_spawning(self):
        # The no-such-compiler proves no compiler is spawned: a
        # missing recipe short-circuits to ``SKIPPED`` first.
        root = _stage_tree(self.tmp, (), {})
        rec = matrix.run_one(
            self._test("nosuchrecipe", "backpack_compile"),
            self._no_compiler_args(root), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_BACKPACK_RECIPE", rec["detail"])

    def test_cabal_and_run_command_stay_blocked_without_spawning(self):
        root = _stage_tree(self.tmp, (), {})
        for rid, runner in (("backpack/cabal:bkpcabal01",
                             "makefile_test"),
                            ("backpack/cabal:bkpcabal02",
                             "makefile_test"),
                            ("backpack/cabal:bkpcabal07",
                             "run_command")):
            test = {"id": rid, "b": 16, "s": "backpack/cabal",
                    "f": "testsuite/tests/backpack/cabal/all.T", "l": 1,
                    "n": rid.split(":")[1], "r": runner, "col": 0}
            with self.subTest(rid=rid):
                rec = matrix.run_one(
                    test, self._no_compiler_args(root), self.out)
                self.assertEqual(rec["status"], "BLOCKED", rec)
                self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"])

    def test_gated_refusal_consumes_no_expectation(self):
        # Boundary: an expect_broken-gated success lane the compiler
        # cannot attempt reports BLOCKED, never EXPECTED_BROKEN --
        # a never-attempted recipe consumes no expectation.
        root = _repro_tree(self.tmp)
        test = self._test(REPRO, "backpack_typecheck",
                          xb=[23080], g=["expect_broken"])
        rec = matrix.run_one(test, self._shim_args(root), self.out)
        self.assertEqual(rec["status"], "BLOCKED", rec)
        self.assertIn("BLOCKED:UNSUPPORTED_BACKPACK", rec["detail"])

    def test_refusal_never_passes_or_matches_golden(self):
        # The shim needs no GHC: the refusal happens in driver arg
        # parsing. A lane refusal must never verdict ``PASS`` and
        # must never match an upstream golden, on any lane.
        root = _repro_tree(self.tmp)
        for runner in SUCCESS_LANES + FAIL_LANES:
            with self.subTest(runner=runner):
                rec = matrix.run_one(
                    self._test(REPRO, runner),
                    self._shim_args(root), self.out)
                self.assertNotEqual(rec["status"], "PASS", rec)
                self.assertNotIn("STDERR_MISMATCH", rec["status"], rec)
                self.assertNotIn("correctly rejected", rec["detail"], rec)


if __name__ == "__main__":
    unittest.main()
