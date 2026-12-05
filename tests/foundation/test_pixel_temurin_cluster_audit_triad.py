# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: temurin-jar/graal-jar top-cluster audit (Dec 2026).

Live taxonomy (read-only ``docs/reports/testsuite-pixel-normal.json`` with
``docs/testing/testsuite-catalog.json``, canonical ``stock-ghc-9.14.1``
baseline ``runtests:stock-ghc-9.14.1:normal``):

* ``temurin-jar/opt @ 8aec8382272a`` (2026-12-04, freshest) top clusters:
  ``simplCore/compile`` 63, ``backpack/backpack_compile`` 60,
  ``rts/compile_and_run`` 56, ``ffi/compile_and_run`` 54,
  ``haddock/compile`` 54, ``backpack/backpack_compile_fail`` 53,
  ``codeGen/compile_and_run`` 52, ``rename/multimod_compile`` 52,
  ``partial-sigs/compile`` 48.
* ``graal-jar/normal @ 8aec8382272a`` (same commit) is taxonomy-identical
  down the whole top-9 (only ``rts`` counts differ, 60 vs 56): every
  leading failure lands before either VM executes.
* ``temurin-jar/normal @ 9b964fb1c`` (2026-12-03, stale) still shows the
  pre-fix ``should_fail/compile_fail`` families on top
  (``typecheck`` 690, ``parser`` 223, ``rename`` 192) -- the exact
  stderr-envelope class already repaired and pinned by
  ``test_pixel_temurin_shouldfail_stderr_triad``; the lane awaits a fresh
  ingest, not a new fix.

Runner/wrapper fidelity verdict (``scripts/run_upstream_runtests.py`` +
``scripts/ghc_testsuite_target_wrapper.py``, read, not weakened): no
concrete wrapper/classpath/sandbox/timeout/normalizer defect was verified
against these clusters. The leading compile-mode families never reach the
wrapper; the wrapper refuses unsupported shapes fail-closed (exit 2 with
an ``UNSUPPORTED`` diagnostic -- never a silent pass), preserves exact
byte streams (no capture/decode/rewrite of stdin/stdout/stderr), and the
runtime ``rts``/``ffi`` clusters are C/native-linker product scope. Per
``INV-TEST-003`` no harness behavior is adjusted here: this triad only
pins the taxonomy deterministically.

* regression: the live store reproduces the exact pinned top-9 ranking for
  both fresh facets, the shared top-8 taxonomy identity, and the stale
  temurin-normal should_fail head;
* positive (``+``): synthetic stock-PASS -> jar-FAIL fixtures cluster
  deterministically by suite/runner/transition with the documented
  ranking, closed-glob exclusion, and open/closed accounting;
* negative (``-``): corrupt statuses, missing baselines, and near-miss
  baseline labels fail closed.
"""

import importlib.util
import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

TEMURIN_OPT_RUN = "runtests:temurin-jar:opt:8aec8382272a"
GRAAL_NORMAL_RUN = "runtests:graal-jar:normal:8aec8382272a"
TEMURIN_NORMAL_RUN = "runtests:temurin-jar:normal:9b964fb1c"

# (suite_top, runner, transition, count) -- exact analyzer output.
PINNED_TEMURIN_OPT_TOP9 = [
    ("simplCore", "compile", "PASS->FAIL", 63),
    ("backpack", "backpack_compile", "PASS->FAIL", 60),
    ("rts", "compile_and_run", "PASS->FAIL", 56),
    ("ffi", "compile_and_run", "PASS->FAIL", 54),
    ("haddock", "compile", "PASS->FAIL", 54),
    ("backpack", "backpack_compile_fail", "PASS->FAIL", 53),
    ("codeGen", "compile_and_run", "PASS->FAIL", 52),
    ("rename", "multimod_compile", "PASS->FAIL", 52),
    ("partial-sigs", "compile", "PASS->FAIL", 48),
]

PINNED_GRAAL_NORMAL_TOP9 = [
    ("simplCore", "compile", "PASS->FAIL", 63),
    ("backpack", "backpack_compile", "PASS->FAIL", 60),
    ("rts", "compile_and_run", "PASS->FAIL", 60),
    ("ffi", "compile_and_run", "PASS->FAIL", 54),
    ("haddock", "compile", "PASS->FAIL", 54),
    ("backpack", "backpack_compile_fail", "PASS->FAIL", 53),
    ("codeGen", "compile_and_run", "PASS->FAIL", 52),
    ("rename", "multimod_compile", "PASS->FAIL", 52),
    ("partial-sigs", "compile", "PASS->FAIL", 48),
]

PINNED_TEMURIN_NORMAL_TOP3 = [
    ("typecheck", "compile_fail", "PASS->FAIL", 690),
    ("parser", "compile_fail", "PASS->FAIL", 223),
    ("rename", "compile_fail", "PASS->FAIL", 192),
]


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")


def _live_clusters():
    store = json.loads(STORE.read_text(encoding="utf-8"))
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    by_id = {t["id"]: t for t in catalog["tests"]}
    stock = apc.pick_stock_baseline(store["runs"])["outcomes"]
    latest = {}
    for run in store["runs"]:
        key = (run["target"], run["way"])
        if key in {("temurin-jar", "opt"), ("graal-jar", "normal"),
                   ("temurin-jar", "normal")}:
            if key not in latest or run["timestamp"] > latest[key]["timestamp"]:
                latest[key] = run
    return {k: apc.compute_clusters(stock, r, by_id) for k, r in latest.items()}


def _shape(clusters, n):
    return [(c["suite_top"], c["runner"], c["transition"], c["count"])
            for c in clusters[:n]]


class LiveTaxonomyRegressionTest(unittest.TestCase):
    """Regression leg: the live store reproduces the pinned taxonomy."""

    @classmethod
    def setUpClass(cls):
        cls.clusters = _live_clusters()

    def test_temurin_opt_top9_pinned(self):
        clusters = self.clusters[("temurin-jar", "opt")]
        self.assertEqual(clusters[0]["run_id"], TEMURIN_OPT_RUN)
        self.assertEqual(_shape(clusters, 9), PINNED_TEMURIN_OPT_TOP9)

    def test_graal_normal_top9_pinned(self):
        clusters = self.clusters[("graal-jar", "normal")]
        self.assertEqual(clusters[0]["run_id"], GRAAL_NORMAL_RUN)
        self.assertEqual(_shape(clusters, 9), PINNED_GRAAL_NORMAL_TOP9)

    def test_fresh_facets_share_vm_independent_taxonomy(self):
        # Same commit, same top-8 (suite, runner, transition): nothing in
        # the lead fails inside a VM, so no VM-specific wrapper defect is
        # hiding in the ranking. Only the rts counts differ (60 vs 56).
        temurin = _shape(self.clusters[("temurin-jar", "opt")], 8)
        graal = _shape(self.clusters[("graal-jar", "normal")], 8)
        self.assertEqual([t[:3] for t in temurin], [t[:3] for t in graal])
        self.assertEqual([t[3] for t in temurin], [63, 60, 56, 54, 54, 53, 52, 52])
        self.assertEqual([t[3] for t in graal], [63, 60, 60, 54, 54, 53, 52, 52])

    def test_stale_temurin_normal_head_is_should_fail(self):
        clusters = self.clusters[("temurin-jar", "normal")]
        self.assertEqual(clusters[0]["run_id"], TEMURIN_NORMAL_RUN)
        self.assertEqual(_shape(clusters, 3), PINNED_TEMURIN_NORMAL_TOP3)


def _synthetic(stock_outcomes, jar_outcomes, by_id):
    latest = {"run_id": "j", "target": "temurin-jar", "way": "opt",
              "outcomes": dict(jar_outcomes)}
    return apc.compute_clusters(dict(stock_outcomes), latest, by_id)


class ClusterPositiveTest(unittest.TestCase):
    """Positive (``+``): valid cluster shapes rank deterministically."""

    def test_ranking_orders_by_count_then_suite(self):
        by_id = {"a:T1": {"r": "compile"}, "a:T2": {"r": "compile"},
                 "b:T3": {"r": "compile_and_run"},
                 "c:T4": {"r": "compile"}}
        stock = {tid: "PASS" for tid in by_id}
        jar = {"a:T1": "FAIL", "a:T2": "FAIL", "b:T3": "FAIL",
               "c:T4": "FAIL:COMPILE"}
        clusters = _synthetic(stock, jar, by_id)
        self.assertEqual(
            [(c["suite_top"], c["transition"], c["count"]) for c in clusters],
            [("a", "PASS->FAIL", 2),
             ("b", "PASS->FAIL", 1),
             ("c", "PASS->FAIL:COMPILE", 1)])

    def test_non_regressions_never_cluster(self):
        by_id = {"a:T1": {"r": "compile"}, "a:T2": {"r": "compile"}}
        stock = {"a:T1": "PASS", "a:T2": "SKIPPED"}
        jar = {"a:T1": "PASS", "a:T2": "FAIL"}
        self.assertEqual(_synthetic(stock, jar, by_id), [])

    def test_closed_globs_account_without_dropping(self):
        by_id = {"a:T1": {"r": "compile"}, "a:T2": {"r": "compile"}}
        stock = {tid: "PASS" for tid in by_id}
        jar = {tid: "FAIL" for tid in by_id}
        latest = {"run_id": "j", "target": "temurin-jar", "way": "opt",
                  "outcomes": dict(jar)}
        clusters = apc.compute_clusters(dict(stock), latest, by_id,
                                        closed_globs=("a:T1",))
        self.assertEqual(len(clusters), 1)
        self.assertEqual(clusters[0]["count"], 2)
        self.assertEqual(clusters[0]["open_count"], 1)
        self.assertEqual(clusters[0]["closed_count"], 1)
        self.assertEqual(clusters[0]["status"], "open")

    def test_error_sig_family_split(self):
        self.assertEqual(apc.normalize_error_sig("FAIL"), "FAIL")
        self.assertEqual(apc.normalize_error_sig("FAIL:COMPILE"), "COMPILE")
        self.assertEqual(
            apc.normalize_error_sig("FAIL:COMPILE_TIMEOUT"), "TIMEOUT")


class FailClosedNegativeTest(unittest.TestCase):
    """Negative (``-``): corrupt and baseline-less stores refuse."""

    def test_corrupt_status_refused(self):
        import tempfile
        store = {"schema": 1, "runs": [
            {"run_id": "s", "commit": "c0", "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock", "way": "normal", "outcomes": {"s:t0": "PASS"}},
            {"run_id": "j", "commit": "c1", "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": {"s:t0": "BOGUS"}},
        ]}
        with tempfile.TemporaryDirectory() as td:
            path = str(Path(td) / "store.json")
            Path(path).write_text(json.dumps(store), encoding="utf-8")
            with self.assertRaises(apc.StoreError):
                apc.analyze(path, None)

    def test_missing_baseline_fails_closed(self):
        runs = [{"run_id": "j", "commit": "c1",
                 "timestamp": "2026-01-02T00:00:00Z",
                 "target": "temurin-jar", "way": "opt",
                 "outcomes": {"s:t0": "FAIL"}}]
        with self.assertRaises(apc.MissingBaselineError):
            apc.pick_stock_baseline(runs)

    def test_near_miss_label_is_not_a_baseline(self):
        runs = [
            {"run_id": "s", "commit": "c0", "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock-ghc", "way": "normal",
             "outcomes": {"s:t0": "PASS"}},
            {"run_id": "j", "commit": "c1", "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": {"s:t0": "FAIL"}},
        ]
        with self.assertRaises(apc.MissingBaselineError):
            apc.pick_stock_baseline(runs)
        self.assertIn(("stock-ghc", "normal"), apc.facet_series(runs))


if __name__ == "__main__":
    unittest.main()
