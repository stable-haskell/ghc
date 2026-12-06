# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: multi-facet cluster/delta coverage + hover denominator.

Two real defects found by the ``catalog-unexp`` audit:

1. ``scripts/analyze_pixel_clusters.py::analyze_runs`` reuses the loop
   variable ``runs`` for the per-facet run list inside its
   ``for (target, way), runs in series.items()`` loop, shadowing the
   full-store ``runs`` list.  The trailing ``compute_error_sig_clusters``
   and ``compute_facet_deltas`` calls then see only the last sorted
   facet instead of every facet.
2. ``scripts/testsuite_pixel_matrix.py::_unified_row_label_html`` builds
   its ``executed`` denominator as ``passed + xpass + xfail + fail +
   compile_fail + timeouts + blocked``, but ``tally["fail"]`` already
   includes the ``compile_fail``/``timeouts`` splits (see
   ``_tally_summary_counts``), so compile failures and timeouts count
   twice and the hover ``% run`` understates PASS.

* regression: a synthetic two-facet store analyzed with
  ``by_error_sig=True`` + ``include_delta=True`` must surface error-sig
  clusters and facet deltas for *both* facets (pre-fix: only the last
  sorted facet); a hover label over a run with one ``FAIL:COMPILE`` and
  one ``FAIL:COMPILE_TIMEOUT`` must render the single-count denominator
  (pre-fix: ``28.6%``, post-fix: ``40.0% run``);
* positive (``+``): exact per-facet error-signature clusters, deltas,
  and hover metrics over fixture transitions, plus agreement between
  the error-signature facets and the remediation-delta facets on the
  live store;
* negative (``-``): unknown hover statuses raise ``ValueError``,
  a missing stock baseline raises ``StoreError``, cross-facet deltas
  are refused, and single-run facets yield no clusters or deltas
  (never fabricated ones).
"""

from __future__ import annotations

import importlib.util
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
STORE = ROOT / "docs" / "reports" / "testsuite-pixel-normal.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py")
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")
tpm = _load("testsuite_pixel_matrix")


def _run(rid, commit, ts, target, way, outcomes):
    return {
        "run_id": rid,
        "commit": commit,
        "timestamp": ts,
        "target": target,
        "way": way,
        "outcomes": outcomes,
    }


def _two_facet_store():
    """Stock baseline + two two-run JVM facets with distinct regressions."""
    tids = ["s:T1", "s:T2", "s:T3"]
    all_pass = {tid: "PASS" for tid in tids}
    return {
        "schema": 1,
        "runs": [
            _run("stock:base", "c0", "2026-01-01T00:00:00Z",
                 "stock", "normal", dict(all_pass)),
            _run("m:c1:normal", "c1", "2026-01-02T00:00:00Z",
                 "jvm", "normal", dict(all_pass)),
            _run("m:c2:normal", "c2", "2026-01-03T00:00:00Z",
                 "jvm", "normal",
                 {"s:T1": "FAIL", "s:T2": "PASS", "s:T3": "PASS"}),
            _run("m:c1:optasm", "c1", "2026-01-02T00:00:00Z",
                 "jvm", "optasm", dict(all_pass)),
            _run("m:c2:optasm", "c2", "2026-01-03T00:00:00Z",
                 "jvm", "optasm",
                 {"s:T1": "PASS", "s:T2": "FAIL:COMPILE_TIMEOUT",
                  "s:T3": "PASS"}),
        ],
    }


def _hover_fixture():
    """Six catalog tests: 2 PASS, runtime FAIL, COMPILE, TIMEOUT, SKIP."""
    tids = ["u:T%d" % n for n in range(1, 7)]
    catalog = {"tests": [{"id": tid} for tid in tids]}
    run = _run("m:hover", "c9", "2026-01-04T00:00:00Z", "jvm", "normal", {
        "u:T1": "PASS",
        "u:T2": "PASS",
        "u:T3": "FAIL",
        "u:T4": "FAIL:COMPILE",
        "u:T5": "FAIL:COMPILE_TIMEOUT",
        "u:T6": "SKIPPED",
    })
    return catalog, run


class ShadowingRegressionTest(unittest.TestCase):
    """Regression leg: every facet must reach the trailing analyses."""

    def test_error_sig_clusters_cover_all_facets(self):
        store = _two_facet_store()
        report = apc.analyze_runs(
            store["runs"], {}, store_path="synthetic",
            by_error_sig=True, include_delta=True)
        facets = {(c["target"], c["way"])
                  for c in report["error_sig_clusters"]}
        self.assertEqual(facets, {("jvm", "normal"), ("jvm", "optasm")})

    def test_facet_deltas_cover_all_facets(self):
        store = _two_facet_store()
        report = apc.analyze_runs(
            store["runs"], {}, store_path="synthetic",
            by_error_sig=True, include_delta=True)
        facets = {(d["target"], d["way"])
                  for d in report["facet_deltas"]}
        self.assertEqual(facets, {("jvm", "normal"), ("jvm", "optasm")})

    def test_hover_denominator_counts_each_test_once(self):
        catalog, run = _hover_fixture()
        html = tpm._unified_row_label_html(catalog, run, None, None)
        # Correct denominator: 2 passed + 0 xpass + 0 xfail + 3 fail
        # + 0 blocked = 5 executed of 6 total.
        self.assertIn("PASS 2 (40.0% run", html)
        self.assertIn("33.3% all", html)


class PositiveTest(unittest.TestCase):
    """Positive (+) leg: exact multi-facet clusters, deltas, hover."""

    def test_error_sig_cluster_members_per_facet(self):
        store = _two_facet_store()
        clusters = apc.compute_error_sig_clusters(store["runs"], {})
        by_facet = {(c["target"], c["way"]): c for c in clusters}
        self.assertEqual(set(by_facet), {("jvm", "normal"),
                                          ("jvm", "optasm")})
        normal = by_facet[("jvm", "normal")]
        self.assertEqual(normal["members"], ["s:T1"])
        self.assertEqual(normal["transition"], "PASS->FAIL")
        optasm = by_facet[("jvm", "optasm")]
        self.assertEqual(optasm["members"], ["s:T2"])
        self.assertEqual(optasm["transition"],
                         "PASS->FAIL:COMPILE_TIMEOUT")

    def test_facet_delta_members_per_facet(self):
        store = _two_facet_store()
        deltas = {(d["target"], d["way"]): d
                  for d in apc.compute_facet_deltas(store["runs"])}
        self.assertEqual(set(deltas), {("jvm", "normal"),
                                        ("jvm", "optasm")})
        self.assertEqual(deltas[("jvm", "normal")]["regressed"], ["s:T1"])
        self.assertEqual(deltas[("jvm", "optasm")]["regressed"], ["s:T2"])
        self.assertEqual(deltas[("jvm", "optasm")]["timeout_eliminated"],
                         [])

    def test_hover_metrics_exact_percentages(self):
        catalog, run = _hover_fixture()
        html = tpm._unified_row_label_html(catalog, run, None, None)
        self.assertIn("PASS 2 (40.0% run", html)
        tally, _total = tpm._canonical_summary_tally(run)
        self.assertEqual(tally["fail"], 3)
        self.assertEqual(tally["compile_fail"], 1)
        self.assertEqual(tally["timeouts"], 1)

    def test_live_store_sig_and_delta_facets_agree(self):
        store = apc.load_store(str(STORE))
        runs = store["runs"]
        sig_facets = {(c["target"], c["way"]) for c in
                      apc.compute_error_sig_clusters(runs, {})}
        delta_facets = {(d["target"], d["way"]) for d in
                        apc.compute_facet_deltas(runs)}
        multi = {k for k, v in apc.facet_series(runs).items()
                 if len(v) >= 2}
        # Every multi-run facet gets a remediation delta; only facets
        # with a genuine PASS -> non-PASS regression yield an
        # error-signature cluster (no fabricated clusters).
        self.assertEqual(delta_facets, multi)
        self.assertLessEqual(sig_facets, multi)
        self.assertTrue(sig_facets)


class NegativeTest(unittest.TestCase):
    """Negative (-) leg: corrupt inputs fail closed, never fabricated."""

    def test_unknown_hover_status_raises(self):
        catalog, run = _hover_fixture()
        run = dict(run, outcomes=dict(run["outcomes"]))
        run["outcomes"]["u:T1"] = "BOGUS"
        with self.assertRaises(ValueError):
            tpm._unified_row_label_html(catalog, run, None, None)

    def test_missing_baseline_refused(self):
        store = _two_facet_store()
        store["runs"] = [r for r in store["runs"]
                         if r["target"] != "stock"]
        with self.assertRaises(apc.StoreError):
            apc.analyze_runs(store["runs"], {}, store_path="synthetic",
                             by_error_sig=True, include_delta=True)

    def test_cross_facet_delta_refused(self):
        store = _two_facet_store()
        with self.assertRaises(apc.StoreError):
            apc.compute_facet_delta(store["runs"][1], store["runs"][3])

    def test_single_run_facet_yields_nothing(self):
        store = _two_facet_store()
        single = [store["runs"][0], store["runs"][1], store["runs"][3]]
        self.assertEqual(apc.compute_error_sig_clusters(single, {}), [])
        self.assertEqual(apc.compute_facet_deltas(single), [])


if __name__ == "__main__":
    unittest.main()
