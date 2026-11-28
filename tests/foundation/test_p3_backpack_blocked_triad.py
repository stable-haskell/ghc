# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 cluster
``ts-cluster-normal-backpack-blocked``: 135 stock-PASS ``backpack`` tests
``BLOCKED`` on ``jvm-temurin/normal`` and ``jvm-temurin/O2``.

Defect -- every one of the 135 stock-PASS static-lane ``backpack`` tests
(``backpack_compile`` 60, ``backpack_compile_fail`` 53, ``backpack_run``
12, ``backpack_typecheck`` 7, ``backpack_typecheck_fail`` 3, identical
sets on both facets) reported ``BLOCKED`` on the JVM facets. Root cause
(``INV-TEST-002``): the matrix runner knew no ``backpack_*`` runner, so
``run_one`` returned ``BLOCKED:UNSUPPORTED_RUNNER`` without invoking any
compiler; the ``.T`` parser additionally implied no goldens for
``backpack_run`` (``stdout``) or ``backpack_typecheck_fail`` (``stderr``).
Representative members named by the work order -- ``backpack/reexport``
``bkpreex01``, ``bkpreex02``, ``bkpreex06`` (all ``backpack_typecheck``,
all stock-PASS, all in the 135) -- are pinned explicitly below. The
pinned GHC 9.14 raw ``.T``/``.bkp`` sources live outside this worktree
(no ``testsuite/`` checkout here), so raw-source inspection is via the
catalog records plus live runner behavior, labeled as such; nothing is
claimed from sources not read.

Scope (``INV-TEST-001..004``): the five static ``ghc --backpack`` lanes
now execute, so honest ``PASS``/``FAIL`` outcomes replace the artificial
``BLOCKED`` cells wherever the compiler supports the lane. Genuinely
unsupported shapes stay honestly classified, never faked: the 14
``cabal``/``makefile_test``/``run_command`` backpack entries remain
``BLOCKED:UNSUPPORTED_RUNNER`` (they need cabal or make, not just
``ghc --backpack``), missing recipes stay ``SKIPPED``, and a compiler
whose subset refuses ``--backpack`` (the ``jvm-unknown-java25-ghc``
driver: ``error: unrecognized arguments: --backpack``, exit 2, observed
live on both ways) surfaces the missing feature explicitly on
success-expected lanes as ``BLOCKED:UNSUPPORTED_BACKPACK`` with its own
diagnostic, while ``_fail`` lanes keep ``FAIL:COMPILE`` (a refusal is
still a compile failure there).

Regression leg: the historical cluster anatomy is pinned from the run
store (exact 135-id sets, identical on both facets, exact runner
breakdown, exact out-of-cluster remainder), and the previously-``BLOCKED``
shapes now execute and verdict honestly end to end through the real
pinned oracle. Positive (``+``) leg: valid boundary/general inputs
across the repaired path -- compile/typecheck/run lanes on ``normal``
and ``O2`` against byte-identical stock goldens, broken recipes refused
with the driver's own ``GHC-58481`` diagnostic. Negative (``-``) leg:
``makefile_test`` entries stay ``BLOCKED`` without spawning any
compiler, missing recipes stay ``SKIPPED`` without spawning, and the
refusing JVM-shape driver fails closed with
``BLOCKED:UNSUPPORTED_BACKPACK`` on both ways -- never ``FAIL``,
never ``PASS``, never a golden comparison.
"""

import importlib.util
import json
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from collections import Counter
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
FIXTURES = REPO / "tests" / "foundation" / "fixtures" / "testsuite_backpack"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

STOCK_RUN_ID = "runtests:stock-ghc-9.14.1:normal"
JVM_NORMAL_RUN_ID = "matrix:18550f0b55:jvm-temurin:normal"
JVM_O2_RUN_ID = "matrix:f57e700085:jvm-temurin:O2"

STATIC_RUNNERS = ("backpack_compile", "backpack_compile_fail",
                  "backpack_run", "backpack_typecheck",
                  "backpack_typecheck_fail")
EXPECTED_BREAKDOWN = {"backpack_compile": 60,
                      "backpack_compile_fail": 53,
                      "backpack_run": 12,
                      "backpack_typecheck": 7,
                      "backpack_typecheck_fail": 3}
# Work-order representatives: reexport typecheck lanes, all stock-PASS.
REPRESENTATIVES = ("backpack/reexport:bkpreex01",
                   "backpack/reexport:bkpreex02",
                   "backpack/reexport:bkpreex06")


def _load(mod_name):
    spec = importlib.util.spec_from_file_location(
        mod_name, SCRIPTS / (mod_name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[mod_name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")


def _runs_by_id():
    store = json.loads(STORE.read_text(encoding="utf-8"))
    return {r["run_id"]: r for r in store["runs"]}


def _backpack_tests():
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    return [t for t in catalog["tests"]
            if t.get("s", "").startswith("backpack")]


def _blocked_set(stock_outcomes, jvm_outcomes, tests):
    return {t["id"] for t in tests
            if stock_outcomes.get(t["id"]) == "PASS"
            and jvm_outcomes.get(t["id"]) == "BLOCKED"}


def _pinned_ghc():
    for cand in (shutil.which("ghc"),
                 "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"
                 "-ghc-jvm-native-oracle-9.14/bin/ghc"):
        if cand and Path(cand).is_file():
            return cand
    return None


def _fixture_bytes(stem, kind):
    return (FIXTURES / ("%s.%s" % (stem, kind))).read_bytes()


class ClusterAnatomyTest(unittest.TestCase):
    """The historical cluster shape, pinned from store + catalog evidence."""

    def test_cluster_is_135_stock_pass_blocked_on_both_facets(self):
        runs = _runs_by_id()
        stock = runs[STOCK_RUN_ID]["outcomes"]
        jvm_normal = runs[JVM_NORMAL_RUN_ID]["outcomes"]
        jvm_o2 = runs[JVM_O2_RUN_ID]["outcomes"]
        tests = _backpack_tests()
        blocked_normal = _blocked_set(stock, jvm_normal, tests)
        blocked_o2 = _blocked_set(stock, jvm_o2, tests)
        # The work-order cluster: identical 135-id sets on both facets.
        self.assertEqual(len(blocked_normal), 135)
        self.assertEqual(len(blocked_o2), 135)
        self.assertEqual(blocked_normal, blocked_o2)
        by_id = {t["id"]: t for t in tests}
        self.assertEqual(
            Counter(by_id[b]["r"] for b in blocked_normal),
            Counter(EXPECTED_BREAKDOWN))

    def test_representatives_are_typecheck_members(self):
        runs = _runs_by_id()
        tests = {t["id"]: t for t in _backpack_tests()}
        blocked = _blocked_set(runs[STOCK_RUN_ID]["outcomes"],
                               runs[JVM_NORMAL_RUN_ID]["outcomes"],
                               tests.values())
        for rid in REPRESENTATIVES:
            with self.subTest(rep=rid):
                self.assertIn(rid, blocked)
                self.assertEqual(tests[rid]["r"], "backpack_typecheck")

    def test_non_static_entries_stay_outside_the_cluster(self):
        # INV-TEST-002 labeling: cabal/make entries are genuinely
        # unsupported (need cabal or make), honestly BLOCKED on both JVM
        # facets -- they are not, and never were, cluster members.
        runs = _runs_by_id()
        stock = runs[STOCK_RUN_ID]["outcomes"]
        tests = _backpack_tests()
        non_static = [t for t in tests
                      if not t["r"].startswith("backpack_")]
        self.assertEqual(len(non_static), 14)
        self.assertEqual(Counter(t["r"] for t in non_static),
                         Counter({"makefile_test": 13, "run_command": 1}))
        for facet_run in (JVM_NORMAL_RUN_ID, JVM_O2_RUN_ID):
            outcomes = runs[facet_run]["outcomes"]
            for t in non_static:
                with self.subTest(facet=facet_run, tid=t["id"]):
                    self.assertEqual(outcomes.get(t["id"]), "BLOCKED")
        cluster = _blocked_set(
            stock, runs[JVM_NORMAL_RUN_ID]["outcomes"], tests)
        for t in non_static:
            self.assertNotIn(t["id"], cluster)
        remainders = [t["id"] for t in tests
                      if t["id"] not in cluster]
        # 135 cluster + 13 stock-FAIL cabal/make + 7 absent from the
        # stock run == the 155 catalog backpack entries, exactly.
        self.assertEqual(len(tests), 155)
        self.assertEqual(len(remainders), 20)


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


def _merged_transcript(stem):
    return (_fixture_bytes(stem, "compile.stdout")
            + _fixture_bytes(stem, "compile.stderr"))


class _LiveHarness(unittest.TestCase):
    def setUp(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live cluster proof")
        self.ghc = ghc
        self.tmp = Path(tempfile.mkdtemp(prefix="p3bkp-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.out = self.tmp / "out"
        (self.out / ".scratch").mkdir(parents=True)

    def _test(self, name, runner, **extra):
        t = {"id": "backpack/triad:" + name, "b": 16,
             "s": "backpack/triad",
             "f": "testsuite/tests/backpack/triad/all.T", "l": 1,
             "n": name, "r": runner, "col": 0}
        t.update(extra)
        return t

    def _args(self, ghcsource, compiler=None, way="normal",
              target="stock-ghc-oracle"):
        return SimpleNamespace(
            way=way, target=target, ghcsource=str(ghcsource),
            compiler=compiler or self.ghc, test_timeout=120)

    def _run(self, test, args):
        return matrix.run_one(test, args, self.out)


class ClusterLiveRegressionTest(_LiveHarness):
    """Previously-``BLOCKED`` shapes verdict honestly via the real oracle."""

    def _success_tree(self):
        return _stage_tree(
            self.tmp,
            ("bktricompile", "bktritc", "bktrirun"),
            {"bktricompile.stderr": _merged_transcript("bktricompile"),
             "bktritc.stderr": _merged_transcript("bktritc"),
             "bktrirun.stdout": _fixture_bytes("bktrirun", "run.stdout")})

    def test_compile_lane_passes_normal_and_O2(self):
        # Boundary over the repaired path: the way flag rides the
        # ``--backpack`` argv while the progress transcript (the golden)
        # is way-invariant -- verified live before asserting.
        root = self._success_tree()
        for way in ("normal", "O2"):
            with self.subTest(way=way):
                rec = self._run(
                    self._test("bktricompile", "backpack_compile"),
                    self._args(root, way=way))
                self.assertEqual(rec["status"], "PASS", rec)
                self.assertIn("stderr vs bktricompile.stderr",
                              rec["detail"])

    def test_typecheck_lane_passes(self):
        rec = self._run(
            self._test("bktritc", "backpack_typecheck"),
            self._args(self._success_tree()))
        self.assertEqual(rec["status"], "PASS", rec)

    def test_run_lane_passes_byte_identical(self):
        rec = self._run(
            self._test("bktrirun", "backpack_run"),
            self._args(self._success_tree()))
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertEqual(rec["detail"], "exit 0")

    def test_broken_recipes_fail_compile_with_own_diagnostic(self):
        # No golden staged for these: a nonzero elaboration is
        # ``FAIL:COMPILE`` carrying the compiler's own diagnostic, and
        # the corrupt recipe surfaces its parse refusal verbatim.
        root = _stage_tree(self.tmp, ("bktricyc", "bktribad"), {})
        for stem in ("bktricyc", "bktribad"):
            with self.subTest(recipe=stem):
                rec = self._run(
                    self._test(stem, "backpack_compile"),
                    self._args(root))
                self.assertEqual(rec["status"], "FAIL:COMPILE", rec)
        bad = self._run(self._test("bktribad", "backpack_compile"),
                        self._args(root))
        self.assertIn("GHC-58481", bad["detail"])


class ClusterNegativeTest(unittest.TestCase):
    """Genuinely unsupported gaps fail closed without fabrication."""

    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="p3bkpneg-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.out = self.tmp / "out"
        (self.out / ".scratch").mkdir(parents=True)
        # A compiler path that cannot spawn: any attempt to invoke it
        # would surface as SPAWN_FAILED, so an honest BLOCKED/SKIPPED
        # verdict proves the lane never shells out.
        self.no_compiler = str(self.tmp / "no-such-compiler")

    def _test(self, suite, name, runner):
        return {"id": "%s:%s" % (suite, name), "b": 16, "s": suite,
                "f": "testsuite/tests/backpack/cabal/all.T", "l": 1,
                "n": name, "r": runner, "col": 0}

    def _args(self, ghcsource, way="normal", target="jvm-temurin"):
        return SimpleNamespace(
            way=way, target=target, ghcsource=str(ghcsource),
            compiler=self.no_compiler, test_timeout=60)

    def test_cabal_entries_stay_blocked_without_spawning(self):
        root = _stage_tree(self.tmp, (), {})
        for runner in ("makefile_test", "run_command", ""):
            with self.subTest(runner=runner or "<empty>"):
                rec = matrix.run_one(
                    self._test("backpack/cabal", "bkpcabal01", runner),
                    self._args(root), self.out)
                self.assertEqual(rec["status"], "BLOCKED", rec)
                self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"])

    def test_missing_recipe_skipped_without_spawning(self):
        root = _stage_tree(self.tmp, (), {})
        rec = matrix.run_one(
            self._test("backpack/triad", "nosuchrecipe",
                       "backpack_compile"),
            self._args(root), self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_BACKPACK_RECIPE", rec["detail"])

    def test_refusing_jvm_driver_blocked_honestly_on_both_ways(self):
        # The real driver subset refuses ``--backpack`` (exit 2, observed
        # live): the success-expected lane reports the missing feature
        # explicitly, never FAIL, never PASS, never a golden comparison.
        shim = self.tmp / "jvm-ghc"
        shim.write_text(
            "#!/bin/sh\nexec %s -B %s executable \"$@\"\n"
            % (sys.executable, SCRIPTS / "ghc_jvm.py"),
            encoding="utf-8")
        shim.chmod(shim.stat().st_mode
                   | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        root = _stage_tree(self.tmp, ("bktricompile",),
                           {"bktricompile.stderr":
                            _merged_transcript("bktricompile")})
        test = {"id": "backpack/triad:bktricompile", "b": 16,
                "s": "backpack/triad",
                "f": "testsuite/tests/backpack/triad/all.T", "l": 1,
                "n": "bktricompile", "r": "backpack_compile", "col": 0}
        for way in ("normal", "O2"):
            with self.subTest(way=way):
                args = SimpleNamespace(
                    way=way, target="jvm-temurin",
                    ghcsource=str(root), compiler=str(shim),
                    test_timeout=60)
                rec = matrix.run_one(test, args, self.out)
                self.assertEqual(rec["status"], "BLOCKED", rec)
                self.assertIn("BLOCKED:UNSUPPORTED_BACKPACK",
                              rec["detail"], rec)
                self.assertIn("runner=backpack_compile", rec["detail"],
                              rec)
                self.assertIn("unrecognized arguments: --backpack",
                              rec["detail"])
                self.assertEqual(rec.get("actual_exit"), 2, rec)


if __name__ == "__main__":
    unittest.main()
