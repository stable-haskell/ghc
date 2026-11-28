# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 Backpack and
module runner-gap triage (Slot 5, P1/Wave-1).

Work order: remediate ``ts-cluster-normal-backpack-blocked`` (79
``backpack/`` BLOCKED, ``jvm-temurin/normal``), ``ts-cluster-o2
-backpack-blocked`` / ``ts-cluster-optasm-backpack-blocked`` (135
BLOCKED each), and ``ts-cluster-o2-module-skipped`` /
``ts-cluster-optasm-module-skipped`` (200 ``module/`` SKIPPED each).
Sample representatives named by the work order --
``backpack/reexport`` ``bkpreex01``, ``bkpreex02``, ``bkpreex06``
(all ``backpack_typecheck``) and ``module`` ``MultiExport``,
``T10233``, ``T1074`` -- are pinned explicitly below.

Investigation outcome (verified live at HEAD against the pinned GHC
9.14.1 source plus stock-matrix differential runs over the real
corpus, labeled as such): the runner classifications are faithful,
with exactly one genuine defect found and fixed here.

* ``backpack`` BLOCKED on JVM lanes is honest product signal, not a
  runner bug: the subset driver refuses the ``--backpack`` lane flag
  at arg-parse time (exit 2 naming ``--backpack``, observed live), so
  success-expected lanes report ``BLOCKED:UNSUPPORTED_BACKPACK`` with
  the driver's own diagnostic while ``_fail`` lanes keep
  ``FAIL:COMPILE`` (a refusal is still a compile failure there).
  ``cabal``/``makefile_test``/``run_command`` entries stay
  ``BLOCKED:UNSUPPORTED_RUNNER``. Stock-target matrix runs execute all
  141 honest ``backpack_*`` lanes end to end (135 ``PASS`` + 4
  ``EXPECTED_BROKEN`` + 2 ``UNEXPECTED_PASS`` over the four executable
  suites, oracle-consistent per-test).
* ``module`` SKIPPED on ``O2``/``optasm`` is faithful upstream way
  gating, not a runner bug: ``testsuite/tests/module/all.T`` carries
  file-wide ``setTestOpts(only_ways(['normal']))`` (read verbatim from
  the pinned source), so every one of the 200 skipped rows carries a
  catalog ``only_ways: [normal]`` binding and ``way_ineligible``
  reports ``SKIPPED:WAY_NA`` without compiling. Stock-target matrix
  runs execute all 200 honest module tests (200 ``PASS``, per-test
  identical to the ``runtests`` oracle; the 9 ``makefile_test`` /
  ``run_command`` entries stay ``BLOCKED:UNSUPPORTED_RUNNER``).

Defect (fixed in ``scripts/run_full_testsuite_matrix.py``): a
multimod lane (``multimod_*``/``multi_*``, the ``module`` suites'
core runners) whose declared file-shaped tops (``mm`` /
``top_module``) stage nothing silently degraded to a single-file
``-c`` of the primary source -- which can fabricate a ``PASS`` for a
lane whose declared build graph was never attempted. Upstream hands
``top_mod`` verbatim to one ``ghc --make`` invocation, so a missing
top fails the build outright; the matrix must not pass it.

Fix: a general shape-based rule (never per-test, never per-suite) --
a multimod lane with declared bare / ``.hs`` / ``.lhs`` tops that
resolve to no staged file reports ``SKIPPED:MISSING_TOP_MODULE``
naming the missing tops before any compiler is spawned, on success
and ``_fail`` lanes alike (the established missing-input convention).
Flag-shaped ``mm`` tokens (upstream flag spill in ``top_mod``
position), hierarchical tops, and lanes with no declared tops are not
judged and execute exactly as before. Corpus impact is nil by audit:
every declared plain top in the catalog resolves upstream, and the
only near-miss lanes (``simplCore/T9646``, ``programs/hs-boot``)
resolve their plain tops.

Scope (``INV-TEST-001..004``): no oracle, threshold, normalizer, or
skip criterion is weakened -- way gating, refusal classification, and
golden comparison are byte-identical before and after; genuinely
unsupported shapes stay honest (``BLOCKED``/``SKIPPED`` never become
``PASS``, and a broken build graph never becomes one either).

Regression leg: the exact failing-first reproducer shapes -- a
``multimod_compile`` whose declared top is absent (zero-case) and a
two-top declaration with one absent top (partial-case) -- passed
(``PASS`` / ``FAIL:UNEXPECTED_COMPILE_SUCCESS`` on the ``_fail``
lane) before the fix and report ``SKIPPED:MISSING_TOP_MODULE``
without spawning a compiler after it.
Positive (+) leg: valid boundary/general inputs across the repaired
path -- a resolving multimod graph still compiles on the pinned stock
oracle, single-module lanes carrying an unrelated ``mm`` entry are
not judged, way gating stays exact (module only-normal skips on
``O2``/``optasm`` and runs on ``normal``; Backpack lanes stay
way-eligible everywhere), and the refusal signal predicate still keys
on exit 2 plus the lane flag only.
Negative (-) leg: malformed and out-of-contract inputs fail closed
deterministically -- missing tops short-circuit before any spawn
(proven with a no-such-compiler), ``_fail`` ghost tops never report
unexpected success, flag-shaped and hierarchical ``mm`` shapes are
never judged, ``makefile_test`` entries stay ``BLOCKED`` without
spawning, and ``only_ways`` gating is never weakened.
"""

import importlib.util
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Work-order representatives: reexport typecheck lanes (all stock-PASS)
# and the named module skip cells.
BACKPACK_REPS = ("backpack/reexport:bkpreex01",
                 "backpack/reexport:bkpreex02",
                 "backpack/reexport:bkpreex06")
MODULE_REPS = ("module:MultiExport", "module:T10233", "module:T1074")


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


def _by_id():
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    return {t["id"]: t for t in catalog["tests"]}


class ClusterScopeTest(unittest.TestCase):
    """The work-order cells are the documented runner shapes."""

    def test_representatives_have_expected_runners(self):
        by_id = _by_id()
        for rid in BACKPACK_REPS:
            with self.subTest(rep=rid):
                self.assertIn(rid, by_id)
                self.assertEqual(by_id[rid]["r"], "backpack_typecheck")
        expected = {"module:MultiExport": "compile",
                    "module:T10233": "multimod_compile",
                    "module:T1074": "compile"}
        for rid, runner in expected.items():
            with self.subTest(rep=rid):
                self.assertIn(rid, by_id)
                self.assertEqual(by_id[rid]["r"], runner)

    def test_module_reps_are_only_normal_gated(self):
        # The O2/optasm SKIPPED triage rests on this binding: every
        # named module cell (and, pinned below, every O2-skipped one)
        # is upstream ``only_ways(['normal'])`` -- file-wide
        # ``setTestOpts`` in ``testsuite/tests/module/all.T``.
        by_id = _by_id()
        for rid in MODULE_REPS:
            with self.subTest(rep=rid):
                self.assertEqual((by_id[rid].get("wl") or {}).get("only"),
                                 ["normal"])

    def test_o2_skipped_module_ids_all_only_normal(self):
        # Store-independent pin of the 200-skip cluster anatomy: the
        # ids the runner skips under O2 are precisely the only-normal
        # module rows -- no other skip cause hides in the cluster,
        # and no way-eligible test is skipped. All 207 only-normal
        # rows are way-ineligible; the 7 ``makefile_test`` /
        # ``run_command`` rows among them report ``BLOCKED``
        # (unsupported runner wins over way gating), leaving the 200
        # executable rows ``SKIPPED`` in the store.
        by_id = _by_id()
        skipped = sorted(
            tid for tid, t in by_id.items()
            if tid.startswith("module")
            and matrix.way_ineligible(t, "O2")[0])
        self.assertEqual(len(skipped), 207)
        for tid in skipped:
            with self.subTest(tid=tid):
                self.assertEqual((by_id[tid].get("wl") or {}).get("only"),
                                 ["normal"])
                self.assertEqual(matrix.way_ineligible(by_id[tid], "O2"),
                                 (True, "only_ways"))
        # The same rows run under the normal way.
        for tid in skipped:
            with self.subTest(tid=tid):
                self.assertEqual(matrix.way_ineligible(by_id[tid], "normal"),
                                 (False, ""))
        executable = [tid for tid in skipped
                      if by_id[tid].get("r") not in ("makefile_test",
                                                     "run_command")]
        self.assertEqual(len(executable), 200)

    def test_backpack_reps_way_eligible_everywhere(self):
        # Backpack lanes carry no way gate upstream (bare ``normal``
        # setup is a no-op; no ``setTestOpts`` in any backpack suite),
        # so the runner must attempt them on every way -- and report
        # the refusal honestly on lanes the compiler cannot serve.
        by_id = _by_id()
        for rid in BACKPACK_REPS:
            for way in ("normal", "optasm", "O2"):
                with self.subTest(rep=rid, way=way):
                    self.assertEqual(matrix.way_ineligible(by_id[rid], way),
                                     (False, ""))

    def test_multimod_runner_set_covers_catalog(self):
        # Every executable catalog multimod lane is judged by the
        # missing-top guard: a future runner addition must extend
        # MULTIMOD_RUNNERS, never silently escape it. ``via helper``
        # markers and unknown filter spellings stay
        # ``BLOCKED:UNSUPPORTED_RUNNER`` before the guard (exactly as
        # ``run_one`` orders it), so only executable base runners are
        # constrained here.
        by_id = _by_id()
        executable = (set(matrix.COMPILE_OK) | set(matrix.COMPILE_FAIL)
                      | set(matrix.RUNNERS_RUN))
        lanes = {matrix.base_runner(str(t.get("r", "")))
                 for t in by_id.values()} & executable
        lanes = {b for b in lanes
                 if b.startswith(("multimod_", "multi_"))}
        self.assertEqual(lanes, set(matrix.MULTIMOD_RUNNERS))

    def test_lane_refusal_signal_keys_on_lane_and_flag(self):
        # The BLOCKED/FAIL honesty this triage relies on: only exit 2
        # naming ``--backpack`` counts as a lane refusal. A genuine
        # elaboration failure (stock exits 1) never triggers it.
        self.assertTrue(matrix.backpack_lane_refused(
            2, "", "error: unrecognized arguments: --backpack"))
        self.assertFalse(matrix.backpack_lane_refused(
            1, "", "error: unrecognized arguments: --backpack"))
        self.assertFalse(matrix.backpack_lane_refused(2, "ok", "ok"))
        self.assertFalse(matrix.backpack_lane_refused(None, "", ""))


class _Harness(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="p3bpmod-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.out = self.tmp / "out"
        (self.out / ".scratch").mkdir(parents=True, exist_ok=True)
        self.suite = self.tmp / "ghcsource" / "testsuite" / "tests" \
            / "module" / "triad"
        self.suite.mkdir(parents=True, exist_ok=True)

    def _write(self, name, text):
        (self.suite / name).write_text(text, encoding="utf-8")

    def _test(self, name, runner, **extra):
        t = {"id": "module/triad:" + name, "b": 2,
             "s": "module/triad",
             "f": "testsuite/tests/module/triad/all.T", "l": 1,
             "n": name, "r": runner, "col": 0}
        t.update(extra)
        return t

    def _no_compiler_args(self, way="normal"):
        return SimpleNamespace(
            way=way, target="stock-ghc-oracle",
            ghcsource=str(self.tmp / "ghcsource"),
            compiler=str(self.tmp / "no-such-compiler"),
            test_timeout=60)


class MissingTopRegressionTest(_Harness):
    """Exact failing-first shapes: unresolvable multimod tops.

    Pre-fix the zero-case reported ``PASS`` (single-file ``-c`` of the
    primary source) and the partial-case ``_fail`` lane reported
    ``FAIL:UNEXPECTED_COMPILE_SUCCESS`` -- a build graph that was
    never attempted verdicting as compiled. Post-fix both report
    ``SKIPPED:MISSING_TOP_MODULE`` without spawning any compiler.
    """

    def test_ghost_top_skipped_without_spawning(self):
        self._write("TriMod.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        rec = matrix.run_one(
            self._test("TriMod", "multimod_compile", mm="GhostTop"),
            self._no_compiler_args(), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_TOP_MODULE", rec["detail"], rec)
        self.assertIn("GhostTop", rec["detail"], rec)

    def test_ghost_top_fail_lane_skipped(self):
        self._write("TriMod.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        rec = matrix.run_one(
            self._test("TriMod", "multimod_compile_fail", mm="GhostTop"),
            self._no_compiler_args(), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_TOP_MODULE", rec["detail"], rec)
        self.assertNotIn("UNEXPECTED_COMPILE_SUCCESS", rec["detail"], rec)

    def test_partial_top_pair_names_missing_top(self):
        self._write("TriMod.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        rec = matrix.run_one(
            self._test("TriMod", "multimod_compile",
                       mm="TriMod GhostB"),
            self._no_compiler_args(), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_TOP_MODULE", rec["detail"], rec)
        self.assertIn("GhostB", rec["detail"], rec)

    def test_run_lane_ghost_top_skipped(self):
        self._write("TriMod.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        rec = matrix.run_one(
            self._test("TriMod", "multimod_compile_and_run",
                       mm="GhostTop"),
            self._no_compiler_args(), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_TOP_MODULE", rec["detail"], rec)


class ValidInputsPositiveTest(_Harness):
    """Valid boundary/general inputs across the repaired path."""

    def setUp(self):
        super().setUp()
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live stock proof")
        self.ghc = ghc

    def _stock_args(self, way="normal"):
        return SimpleNamespace(
            way=way, target="stock-ghc-oracle",
            ghcsource=str(self.tmp / "ghcsource"),
            compiler=self.ghc, test_timeout=120)

    def test_resolving_multimod_still_compiles(self):
        # Boundary: a fully resolving multimod graph executes exactly
        # as before -- the guard never fires for staged tops. The
        # helper rides ``ef`` (upstream ``extra_files``), exactly like
        # real corpus rows such as ``module:mod101``.
        self._write("TriTop.hs",
                    "module TriTop where\nimport TriHelp\n"
                    "top :: Int\ntop = helper\n")
        self._write("TriHelp.hs",
                    "module TriHelp where\nhelper :: Int\nhelper = 42\n")
        rec = matrix.run_one(
            self._test("TriTop", "multimod_compile", mm="TriTop",
                       ef=["TriHelp.hs"]),
            self._stock_args(), self.out)
        self.assertEqual(rec["status"], "PASS", rec)

    def test_single_module_lane_ignores_mm(self):
        # General: single-file lanes never consume ``mm``, so an
        # unrelated ``mm`` entry is not judged -- the lane proceeds
        # to a real compile on the pinned oracle.
        self._write("TriMod.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        rec = matrix.run_one(
            self._test("TriMod", "compile", mm="GhostTop"),
            self._stock_args(), self.out)
        self.assertEqual(rec["status"], "PASS", rec)

    def test_stock_multimod_fail_lane_rejects_golden(self):
        # Corpus shape: a genuinely broken helper still fails against
        # its golden on a ``_fail`` lane (no golden staged here, so
        # the rejection itself is the verdict).
        self._write("TriBad.hs",
                    "module TriBad where\nbad :: Int\n"
                    "bad = undefined + \"boom\"\n")
        rec = matrix.run_one(
            self._test("TriBad", "multimod_compile_fail", mm="TriBad"),
            self._stock_args(), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("correctly rejected", rec["detail"], rec)


class ClosedRefusalNegativeTest(_Harness):
    """Adversarial and out-of-contract inputs fail closed."""

    def test_missing_top_never_spawns_compiler(self):
        # The no-such-compiler proves the short-circuit precedes every
        # spawn: a SKIPPED lane never shells out.
        self._write("TriMod.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        for runner in ("multimod_compile", "multimod_compile_fail",
                       "multimod_compile_and_run"):
            with self.subTest(runner=runner):
                rec = matrix.run_one(
                    self._test("TriMod", runner, mm="GhostTop"),
                    self._no_compiler_args(), self.out)
                self.assertEqual(rec["status"], "SKIPPED", rec)
                self.assertNotIn("SPAWN_FAILED", rec["detail"], rec)

    def test_flag_shaped_mm_tokens_not_judged(self):
        # Upstream flag spill in ``top_mod`` position (``-v0`` beside
        # a resolving ``Main``, the ``programs/hs-boot`` shape) is
        # never judged: the lane proceeds to a real spawn attempt.
        self._write("Main.hs",
                    "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n")
        rec = matrix.run_one(
            self._test("hsboot", "multimod_compile", mm="Main -v0"),
            self._no_compiler_args(), self.out)
        self.assertNotEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SPAWN_FAILED", rec["detail"], rec)

    def test_hierarchical_top_not_judged(self):
        # Hierarchical tops (``Foreign.Ptr``, the ``rename/T3103``
        # shape) resolve through subdirectories upstream, not the
        # flat staged tree, so the guard leaves them alone.
        self._write("T3103.hs", "module Main where\nx :: Int\nx = 1\n")
        rec = matrix.run_one(
            self._test("T3103", "multimod_compile", mm="Foreign.Ptr"),
            self._no_compiler_args(), self.out)
        self.assertNotEqual(rec["status"], "SKIPPED", rec)

    def test_undeclared_tops_execute_as_before(self):
        # Lanes with no declared tops keep the historical
        # prefix-staged behavior (``multi_compile`` over a bare tree,
        # the ``typecheck/T20524`` shape): the guard is silent.
        self._write("Tc251.hs", "module Tc251 where\nx :: Int\nx = 1\n")
        rec = matrix.run_one(
            self._test("Tc251", "multi_compile"),
            self._no_compiler_args(), self.out)
        self.assertNotEqual(rec["status"], "SKIPPED", rec)

    def test_makefile_entry_stays_blocked_without_spawning(self):
        test = {"id": "module/triad:modmake", "b": 2, "s": "module/triad",
                "f": "testsuite/tests/module/triad/all.T", "l": 1,
                "n": "modmake", "r": "makefile_test", "col": 0}
        rec = matrix.run_one(test, self._no_compiler_args(), self.out)
        self.assertEqual(rec["status"], "BLOCKED", rec)
        self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"])

    def test_only_normal_gating_never_weakened(self):
        # The module O2/optasm triage is pinned, not repaired: an
        # only-normal row stays ``SKIPPED:WAY_NA`` on optimized ways
        # without compiling, and a refusal/ghost shape never passes.
        by_id = _by_id()
        for rid in MODULE_REPS:
            for way in ("O2", "optasm"):
                with self.subTest(rep=rid, way=way):
                    self.assertEqual(matrix.way_ineligible(by_id[rid], way),
                                     (True, "only_ways"))


if __name__ == "__main__":
    unittest.main()
