# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: temurin-jar pixel cluster RCA.

Pins the top failure/timeout cluster for the ``temurin-jar`` facet and the
analyzer baseline-label contract that makes the RCA computable:

* regression: a store carrying only the canonical ``"stock"`` baseline
  label (what ``testsuite_pixel_matrix.resolve_runtests_target`` writes
  since the ``stock-ghc-oracle`` -> ``stock`` canonicalization) previously
  raised ``MissingBaselineError`` and ``--check`` failed on the live
  store; it must now analyze with ``stock`` as baseline;
* positive: temurin-jar-shaped fixtures (stock-PASS rows regressing to
  jar ``FAIL``) cluster deterministically by suite/runner/transition with
  the documented ranking, and ``facet_series`` never leaks a stock run
  into a facet;
* negative: a store with no stock label at all still fails closed with
  ``MissingBaselineError``; near-miss labels (``"stock-ghc"``) are not
  baselines; corrupt statuses are still refused.

Observed live breakdown (read-only
``docs/reports/testsuite-pixel-normal.json``, runs
``runtests:temurin-jar:normal:7d09fba6d`` /
``runtests:temurin-jar:opt:9647e6f53``, 2026-11-28/29; graal-jar facets
are byte-identical because every failure lands before any VM executes):

* 7147 coarse FAIL + 38 EXPECTED_BROKEN + 1 PASS
  (``dependent/should_fail:T19495`` only) of 7186 attempts;
* detail-signature split of the 7141 non-PASS notes: 5262
  ``adapter-refuses-minus-c`` (stale: fixed post-run by the ``-c``
  compile-only lane), 1067 other exit-non-0 (of which 458
  ``envelope-let-outside-producer-scope`` -- the genuine missing
  RTS/compiler feature -- plus 222 further adapter refusals since fixed
  for ``-fdefer-type-errors``/``-XTemplateHaskellQuotes``/module-name
  sources, residual ``-package ghc``/``containers`` and C/``.cmm``
  inputs), 299 stderr-mismatch (genuine diagnostic divergence),
  16 framework pre_cmd failures, 3 fragile, 36 ghc-pkg library-dirs;
* zero ``FAIL:COMPILE_TIMEOUT`` rows: the lane title notwithstanding,
  temurin-jar shows no timeout cluster -- everything dies at compile
  invocation, never on the JVM.
"""

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")

# Pinned live observation (see module docstring).  Kept as a constant so
# the RCA ranking stays reviewable without reading the read-only store.
OBSERVED_TEMURIN_BREAKDOWN = {
    "facet": "temurin-jar/normal",
    "run_id": "runtests:temurin-jar:normal:7d09fba6d",
    "attempts": 7186,
    "coarse": {"FAIL": 7147, "EXPECTED_BROKEN": 38, "PASS": 1},
    "signatures": {
        "adapter-refuses-minus-c": 5262,
        "other-exit-non-0": 1067,
        "of-which-envelope-let-outside-producer-scope": 458,
        "stderr-mismatch": 299,
        "framework-pre-cmd-failed": 16,
    },
    "timeouts": 0,
}


def _run(rid, commit, ts, target, way, outcomes):
    return {"run_id": rid, "commit": commit, "timestamp": ts,
            "target": target, "way": way, "outcomes": outcomes}


def _write_store(testcase, store):
    tmp = Path(testcase._tmp.name)
    path = tmp / "store.json"
    path.write_text(json.dumps(store), encoding="utf-8")
    return str(path)


def _temurin_store(stock_label):
    """Minimal stock + temurin-jar store mirroring the live shape."""
    stock = {"s:t0": "PASS", "s:t1": "PASS", "s:t2": "PASS",
             "s:t3": "PASS", "s:t4": "PASS", "s:t5": "PASS"}
    jar = {"s:t0": "FAIL", "s:t1": "FAIL", "s:t2": "FAIL",
           "s:t3": "FAIL:COMPILE", "s:t4": "PASS", "s:t5": "SKIPPED"}
    return {"schema": 1, "runs": [
        _run("stock:base", "c0", "2026-01-01T00:00:00Z",
             stock_label, "normal", dict(stock)),
        _run("runtests:temurin-jar:normal:abc", "c1",
             "2026-01-02T00:00:00Z", "temurin-jar", "normal", dict(jar)),
    ]}


class CanonicalBaselineRegressionTest(unittest.TestCase):
    """Regression leg: the canonical ``stock`` label is the baseline."""

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)

    def test_canonical_stock_label_baseline_resolves(self):
        store = _temurin_store("stock")
        base = apc.pick_stock_baseline(store["runs"])
        self.assertEqual(base["run_id"], "stock:base")

    def test_legacy_stock_label_still_resolves(self):
        store = _temurin_store("stock-ghc-oracle")
        base = apc.pick_stock_baseline(store["runs"])
        self.assertEqual(base["run_id"], "stock:base")

    def test_earliest_run_wins_across_mixed_labels(self):
        runs = [
            _run("new-canonical", "c9", "2026-02-01T00:00:00Z",
                 "stock", "normal", {"s:t0": "PASS"}),
            _run("old-legacy", "c0", "2026-01-01T00:00:00Z",
                 "stock-ghc-oracle", "normal", {"s:t0": "PASS"}),
        ]
        self.assertEqual(apc.pick_stock_baseline(runs)["run_id"],
                         "old-legacy")

    def test_analyze_runs_on_canonical_store(self):
        report = apc.analyze(_write_store(self, _temurin_store("stock")),
                             None)
        facets = {(f["target"], f["way"]): f
                  for f in report["parity"]}
        self.assertIn(("temurin-jar", "normal"), facets)
        row = facets[("temurin-jar", "normal")]["runs"][-1]
        self.assertEqual(row["vs_stock"]["stock_pass"], 6)
        self.assertEqual(row["vs_stock"]["matched_pass"], 1)
        self.assertEqual(row["vs_stock"]["regressed_fail"], 4)


class TemurinClusterPositiveTest(unittest.TestCase):
    """Positive leg: temurin-jar-shaped regressions cluster deterministically."""

    def test_stock_runs_never_leak_into_facets(self):
        series = apc.facet_series(_temurin_store("stock")["runs"])
        self.assertNotIn(("stock", "normal"), series)
        legacy = apc.facet_series(
            _temurin_store("stock-ghc-oracle")["runs"])
        self.assertNotIn(("stock-ghc-oracle", "normal"), legacy)
        self.assertIn(("temurin-jar", "normal"), series)

    def test_cluster_ranking_matches_observed_breakdown_order(self):
        by_id = {
            "ado:T1": {"r": "compile_and_run"},
            "ado:T2": {"r": "compile_and_run"},
            "typecheck:T3": {"r": "compile"},
        }
        stock = {tid: "PASS" for tid in by_id}
        latest = {"run_id": "j", "target": "temurin-jar", "way": "normal",
                  "outcomes": {"ado:T1": "FAIL", "ado:T2": "FAIL",
                               "typecheck:T3": "FAIL:COMPILE"}}
        clusters = apc.compute_clusters(stock, latest, by_id)
        self.assertEqual(
            [(c["suite_top"], c["transition"], c["count"]) for c in clusters],
            [("ado", "PASS->FAIL", 2),
             ("typecheck", "PASS->FAIL:COMPILE", 1)])
        # The pinned live observation ranks the same way: the largest
        # compile-refusal family first, timeouts absent.
        sigs = OBSERVED_TEMURIN_BREAKDOWN["signatures"]
        self.assertGreater(sigs["adapter-refuses-minus-c"],
                           sigs["of-which-envelope-let-outside-producer-scope"])
        self.assertGreater(
            sigs["of-which-envelope-let-outside-producer-scope"],
            OBSERVED_TEMURIN_BREAKDOWN["timeouts"])
        self.assertEqual(OBSERVED_TEMURIN_BREAKDOWN["timeouts"], 0)

    def test_error_sig_family_split_for_jar_statuses(self):
        self.assertEqual(apc.normalize_error_sig("FAIL"), "FAIL")
        self.assertEqual(apc.normalize_error_sig("FAIL:COMPILE"), "COMPILE")
        self.assertEqual(
            apc.normalize_error_sig("FAIL:COMPILE_TIMEOUT"), "TIMEOUT")


class FailClosedNegativeTest(unittest.TestCase):
    """Negative leg: missing/near-miss baselines and corrupt cells refuse."""

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)

    def test_no_stock_label_fails_closed(self):
        store = {"schema": 1, "runs": [
            _run("j", "c1", "2026-01-02T00:00:00Z",
                 "temurin-jar", "normal", {"s:t0": "FAIL"}),
        ]}
        with self.assertRaises(apc.MissingBaselineError):
            apc.pick_stock_baseline(store["runs"])
        with self.assertRaises(apc.StoreError):
            apc.analyze(_write_store(self, store), None)

    def test_near_miss_label_is_not_a_baseline(self):
        runs = [_run("s", "c0", "2026-01-01T00:00:00Z",
                     "stock-ghc", "normal", {"s:t0": "PASS"}),
                _run("j", "c1", "2026-01-02T00:00:00Z",
                     "temurin-jar", "normal", {"s:t0": "FAIL"})]
        with self.assertRaises(apc.MissingBaselineError):
            apc.pick_stock_baseline(runs)
        # ... and it surfaces as its own facet, never as the baseline.
        self.assertIn(("stock-ghc", "normal"), apc.facet_series(runs))

    def test_corrupt_status_still_refused(self):
        store = {"schema": 1, "runs": [
            _run("s", "c0", "2026-01-01T00:00:00Z",
                 "stock", "normal", {"s:t0": "PASS"}),
            _run("j", "c1", "2026-01-02T00:00:00Z",
                 "temurin-jar", "normal", {"s:t0": "BOGUS"}),
        ]}
        with self.assertRaises(apc.StoreError):
            apc.analyze(_write_store(self, store), None)


if __name__ == "__main__":
    unittest.main()
