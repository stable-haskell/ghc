# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Wave-1 UNEXPECTED_PASS taxonomy (w147 catalog).

Live taxonomy (read-only ``docs/reports/testsuite-pixel-normal.json``
with ``docs/testing/testsuite-catalog.json``): the fresh Wave-1
``temurin-jar:opt @ 8aec8382272a`` lane carries ``5833 PASS / 1613 FAIL /
363 UNEXPECTED_PASS / 6 EXPECTED_BROKEN`` and ``graal-jar:normal`` at the
same commit carries ``5807 / 1639 / 364 / 6``.  Every one of the 363
``temurin-jar`` XPASS cells is stock-``PASS`` (283 of them in the ``th``
suite: ``th/compile`` 140, ``th/compile_fail`` 107,
``th/compile_and_run`` 34): upstream ``runtests.py`` evaluated the
``.T`` ``expect_broken`` markers in the JVM-lane environment and the
tests passed anyway.  That is upstream's own verdict taxonomy kept
verbatim (``INV-TEST-001``: ``ingest_runtests`` classifies with
``apply_gates=False``) -- never a matrix-side gate inference, and never
a functional failure.

Defects repaired in this slice (see Note [Gated verdicts are not
failures] in ``scripts/analyze_pixel_clusters.py`` and Note [Gated
verdicts survive retry collapse] in
``scripts/testsuite_pixel_matrix.py``):

* ``_cell_status`` ranked only the four ungated coarse statuses, so both
  gated verdicts fell into the silent ``9`` fallback bucket: a
  ``[PASS, unexpected_pass]`` retry group collapsed to bare ``PASS``,
  erasing the expectation signal;
* the compact ``summarize`` payload dropped the gated residual buckets
  (``expected_broken`` / ``unexpected_pass`` / ``not_run``), so the 363
  XPASS cells vanished from the ``--cluster-report`` payload;
* gated transitions had no cluster tracking at all (parity clusters
  cover exactly ``REGRESSED``), and commit-over-commit surfaces keyed on
  ``PASS`` vs ``non-PASS`` risked reading gated landings as regressions.

* regression: retry collapse keeps the gated signal, the compact
  summary carries the gated buckets, gated cells cluster exactly, and
  error-signature / delta surfaces skip gated landings;
* positive (``+``): JUnit ``unexpected pass`` verdicts ingest verbatim,
  gated clusters rank deterministically, and the live Wave-1 residual
  buckets pin exactly;
* negative (``-``): corrupt statuses, unknown IDs, and baseless stores
  fail closed; gated surfaces stay empty (never fabricated) without
  gated cells; ``SKIPPED``/``BLOCKED`` evaporation keeps its triage
  signal.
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


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
apc = _load("analyze_pixel_clusters")


def _gated_catalog():
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "triad"}],
        "tests": [
            {"id": "s:plain", "b": 1, "s": "s", "n": "plain",
             "r": "compile", "col": 0},
            {"id": "s:gated", "b": 1, "s": "s", "n": "gated",
             "r": "compile", "col": 1,
             "g": ["expect_broken"], "xb": ["ticket-1"]},
        ],
    }


class RetryCollapseRegressionTest(unittest.TestCase):
    """Regression: gated verdicts survive retry collapse, FAIL still wins."""

    @classmethod
    def setUpClass(cls):
        cls.by_id = {t["id"]: t for t in _gated_catalog()["tests"]}

    def test_xpass_beats_bare_pass(self):
        # An ungated test whose runner already evaluated the expectation
        # (raw ``unexpected_pass``) must keep that signal over a bare
        # PASS retry: the old 9-bucket collapsed this to PASS.
        self.assertEqual(
            tpm._cell_status(["PASS", "unexpected_pass"],
                             self.by_id["s:plain"], "normal"),
            "UNEXPECTED_PASS")

    def test_xfail_beats_skipped(self):
        self.assertEqual(
            tpm._cell_status(["SKIPPED", "fail_expected"],
                             self.by_id["s:plain"], "normal"),
            "EXPECTED_BROKEN")

    def test_fail_still_wins_over_gated(self):
        # INV-TEST-003: gates never weaken a failure verdict.
        self.assertEqual(
            tpm._cell_status(["unexpected_pass", "FAIL"],
                             self.by_id["s:plain"], "normal"),
            "FAIL")
        self.assertEqual(
            tpm._cell_status(["PASS", "FAIL"],
                             self.by_id["s:gated"], "normal"),
            "EXPECTED_BROKEN")

    def test_gated_test_classifies_through_gates(self):
        self.assertEqual(
            tpm.classify_ingested("PASS", self.by_id["s:gated"], "normal"),
            "UNEXPECTED_PASS")
        self.assertEqual(
            tpm.classify_ingested("FAIL", self.by_id["s:gated"], "normal"),
            "EXPECTED_BROKEN")


class GatedSurfaceRegressionTest(unittest.TestCase):
    """Regression: gated buckets cluster, summarize, and stay unregressed."""

    def _store(self):
        by_id = {"a:T1": {"r": "compile"}, "a:T2": {"r": "compile"},
                 "b:T3": {"r": "compile_and_run"},
                 "c:T4": {"r": "compile"}, "c:T5": {"r": "compile"}}
        stock = {tid: "PASS" for tid in by_id}
        prev = {"a:T1": "PASS", "a:T2": "PASS", "b:T3": "PASS",
                "c:T4": "FAIL", "c:T5": "PASS"}
        latest = {"a:T1": "UNEXPECTED_PASS", "a:T2": "EXPECTED_BROKEN",
                  "b:T3": "FAIL", "c:T4": "PASS", "c:T5": "SKIPPED"}
        return by_id, stock, prev, latest

    def test_gated_clusters_account_every_gated_cell(self):
        by_id, stock, _prev, latest = self._store()
        run = {"run_id": "j", "target": "temurin-jar", "way": "opt",
               "outcomes": dict(latest)}
        clusters = apc.compute_gated_clusters(dict(stock), run, by_id)
        self.assertEqual(sum(c["count"] for c in clusters), 2)
        self.assertEqual(
            [(c["suite_top"], c["transition"]) for c in clusters],
            [("a", "PASS->EXPECTED_BROKEN"),
             ("a", "PASS->UNEXPECTED_PASS")])
        # Parity clusters never cover gated transitions.
        self.assertEqual(
            [c["transition"]
             for c in apc.compute_clusters(dict(stock), run, by_id)],
            ["PASS->FAIL"])

    def test_summarize_carries_gated_buckets(self):
        by_id, stock, prev, latest = self._store()
        runs = [
            {"run_id": "s", "commit": "c0",
             "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock", "way": "normal", "outcomes": dict(stock)},
            {"run_id": "p", "commit": "c1",
             "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": dict(prev)},
            {"run_id": "j", "commit": "c2",
             "timestamp": "2026-01-03T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": dict(latest)},
        ]
        report = apc.analyze_runs(runs, by_id, store_path="s",
                                 catalog_path=None)
        compact = apc.summarize(report)
        self.assertEqual(len(compact["gated_clusters"]), 2)
        facet = [f for f in compact["facets"]
                 if f["target"] == "temurin-jar"][0]
        self.assertEqual(facet["unexpected_pass"], 1)
        self.assertEqual(facet["expected_broken"], 1)
        self.assertEqual(facet["regressed_fail"], 1)
        self.assertIn("Gated clusters", apc.render_markdown(report))

    def test_errsig_skips_gated_landings_keeps_evaporation(self):
        _by_id, stock, prev, latest = self._store()
        runs = [
            {"run_id": "p", "commit": "c1",
             "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": dict(prev)},
            {"run_id": "j", "commit": "c2",
             "timestamp": "2026-01-03T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": dict(latest)},
        ]
        clusters = apc.compute_error_sig_clusters(runs, {})
        sigs = {(c["errsig"], c["transition"]) for c in clusters}
        self.assertNotIn(("UNEXPECTED_PASS", "PASS->UNEXPECTED_PASS"), sigs)
        self.assertNotIn(("EXPECTED_BROKEN", "PASS->EXPECTED_BROKEN"), sigs)
        # SKIPPED evaporation stays triage signal.
        self.assertIn(("SKIPPED", "PASS->SKIPPED"), sigs)

    def test_delta_gated_landing_is_not_regressed(self):
        _by_id, _stock, prev, latest = self._store()
        before = {"run_id": "p", "commit": "c1",
                  "target": "temurin-jar", "way": "opt",
                  "outcomes": dict(prev)}
        after = {"run_id": "j", "commit": "c2",
                 "target": "temurin-jar", "way": "opt",
                 "outcomes": dict(latest)}
        delta = apc.compute_facet_delta(before, after)
        self.assertEqual(delta["regressed"], ["b:T3", "c:T5"])
        self.assertEqual(delta["counts"]["regressed"], 2)
        self.assertEqual(delta["fixed"], ["c:T4"])


class IngestPositiveTest(unittest.TestCase):
    """Positive (``+``): upstream XPASS verdicts ingest verbatim end to end."""

    def test_junit_unexpected_pass_stays_unexpected_pass(self):
        import tempfile
        catalog = {"tests": [
            {"id": "s:T1", "n": "T1", "r": "compile"},
            {"id": "s:T2", "n": "T2", "r": "compile"},
        ]}
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "j.xml"
            junit.write_text(
                "<testsuites><testsuite>"
                "<testcase classname=\"normal\" name=\"T1(normal)\">"
                "<failure type=\"Unexpected pass\">broke expected</failure>"
                "</testcase>"
                "<testcase classname=\"normal\" name=\"T2(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            summary = Path(tmp) / "summary.txt"
            summary.write_text(
                "Unexpected passes:\n"
                "   s  T2 [expected-broken] (normal)\n",
                encoding="utf-8")
            (run,) = tpm.ingest_runtests(
                str(junit), by_id, summary_path=str(summary),
                target="temurin-jar", way="normal", commit="c" * 40)
            # No catalog gate marks T1/T2 broken: the XPASS verdicts are
            # upstream's own taxonomy, kept verbatim (INV-TEST-001).
            self.assertEqual(run["outcomes"]["s:T1"], "UNEXPECTED_PASS")
            self.assertEqual(run["outcomes"]["s:T2"], "UNEXPECTED_PASS")

    def test_classify_never_folds_xpass_into_fail(self):
        plain = {"id": "s:x", "r": "compile"}
        for raw in ("unexpected_pass", "UNEXPECTED_PASS", "XPASS",
                    "pass_unexpected"):
            with self.subTest(raw=raw):
                self.assertEqual(
                    tpm.classify_ingested(raw, plain, "normal"),
                    "UNEXPECTED_PASS")
                self.assertEqual(tpm.canonical_status("UNEXPECTED_PASS"),
                                 "UNEXPECTED_PASS")

    def test_tally_splits_xpass_from_fail(self):
        tally, total = tpm._canonical_summary_tally(
            {"outcomes": {"a": "PASS", "b": "UNEXPECTED_PASS",
                          "c": "EXPECTED_BROKEN", "d": "FAIL",
                          "e": "FAIL:COMPILE"}})
        self.assertEqual((tally["xpass"], tally["xfail"], tally["fail"],
                          tally["compile_fail"], total),
                         (1, 1, 2, 1, 5))
        text = tpm.format_synthesized_summary(
            {"outcomes": {"a": "PASS", "b": "UNEXPECTED_PASS",
                          "c": "FAIL"}})
        self.assertIn("1 unexpected passes", text)
        self.assertIn("1 unexpected failures", text)

    def test_gated_ranking_and_closed_globs(self):
        by_id = {"a:T1": {"r": "compile"}, "a:T2": {"r": "compile"},
                 "b:T3": {"r": "compile_and_run"}}
        stock = {tid: "PASS" for tid in by_id}
        run = {"run_id": "j", "target": "temurin-jar", "way": "opt",
               "outcomes": {"a:T1": "UNEXPECTED_PASS",
                            "a:T2": "UNEXPECTED_PASS",
                            "b:T3": "EXPECTED_BROKEN"}}
        clusters = apc.compute_gated_clusters(dict(stock), run, by_id,
                                              closed_globs=("a:T1",))
        self.assertEqual(
            [(c["suite_top"], c["transition"], c["count"]) for c in clusters],
            [("a", "PASS->UNEXPECTED_PASS", 2),
             ("b", "PASS->EXPECTED_BROKEN", 1)])
        self.assertEqual(clusters[0]["open_count"], 1)
        self.assertEqual(clusters[0]["closed_count"], 1)
        self.assertEqual(clusters[0]["status"], "open")


class LiveWave1PositiveTest(unittest.TestCase):
    """Positive (``+``): the live Wave-1 residual buckets pin exactly."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))
        cls.by_id = {t["id"]: t
                     for t in json.loads(CATALOG.read_text(
                         encoding="utf-8"))["tests"]}
        cls.stock = apc.pick_stock_baseline(
            cls.store["runs"])["outcomes"]
        cls.runs = {r["run_id"]: r for r in cls.store["runs"]}
        cls.temurin = cls.runs[TEMURIN_OPT_RUN]
        cls.graal = cls.runs[GRAAL_NORMAL_RUN]

    def test_wave1_coarse_buckets_pin(self):
        from collections import Counter
        self.assertEqual(
            dict(sorted(Counter(
                self.temurin["outcomes"].values()).items())),
            {"EXPECTED_BROKEN": 6, "FAIL": 1613, "PASS": 5833,
             "UNEXPECTED_PASS": 363})
        self.assertEqual(
            dict(sorted(Counter(
                self.graal["outcomes"].values()).items())),
            {"EXPECTED_BROKEN": 6, "FAIL": 1639, "PASS": 5807,
             "UNEXPECTED_PASS": 364})

    def test_every_xpass_cell_is_stock_pass(self):
        for run in (self.temurin, self.graal):
            xp = [t for t, v in run["outcomes"].items()
                  if v == "UNEXPECTED_PASS"]
            self.assertTrue(xp)
            self.assertTrue(all(self.stock.get(t) == "PASS" for t in xp))

    def test_gated_clusters_pin_wave1_head(self):
        from collections import Counter
        for run, total in ((self.temurin, 363), (self.graal, 364)):
            clusters = apc.compute_gated_clusters(
                dict(self.stock), run, self.by_id)
            self.assertEqual(sum(c["count"] for c in clusters), total)
            head = clusters[0]
            self.assertEqual(
                (head["suite_top"], head["runner"], head["transition"],
                 head["count"]),
                ("th", "compile", "PASS->UNEXPECTED_PASS", 140))
            self.assertEqual(
                Counter(c["transition"] for c in clusters),
                {"PASS->UNEXPECTED_PASS": len(clusters)})
            # No gated cell hides in the functional-failure clusters.
            for c in apc.compute_clusters(dict(self.stock), run, self.by_id):
                self.assertNotIn(c["transition"],
                                 ("PASS->UNEXPECTED_PASS",
                                  "PASS->EXPECTED_BROKEN"))

    def test_parity_and_summary_carry_gated_buckets(self):
        report = apc.analyze_runs(
            [r for r in self.store["runs"]
             if r["run_id"] in {TEMURIN_OPT_RUN, GRAAL_NORMAL_RUN,
                                apc.pick_stock_baseline(
                                    self.store["runs"])["run_id"]}],
            self.by_id, store_path=str(STORE), catalog_path=str(CATALOG))
        facets = {(f["target"], f["way"]): f
                  for f in apc.summarize(report)["facets"]}
        self.assertEqual(
            facets[("temurin-jar", "opt")]["unexpected_pass"], 363)
        self.assertEqual(
            facets[("graal-jar", "normal")]["unexpected_pass"], 364)
        compact = apc.summarize(report)
        self.assertEqual(
            sum(c["count"] for c in compact["gated_clusters"]),
            363 + 364)
        self.assertGreater(compact["open_gated_cluster_count"], 0)


class FailClosedNegativeTest(unittest.TestCase):
    """Negative (``-``): corrupt and empty gated inputs refuse or stay empty."""

    def test_corrupt_status_fails_closed(self):
        with self.assertRaises(ValueError):
            tpm.canonical_status("BOGUS")
        import tempfile
        store = {"schema": 1, "runs": [
            {"run_id": "s", "commit": "c0", "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock", "way": "normal", "outcomes": {"s:t": "PASS"}},
            {"run_id": "j", "commit": "c1", "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "opt",
             "outcomes": {"s:t": "BOGUS"}},
        ]}
        with tempfile.TemporaryDirectory() as td:
            path = str(Path(td) / "store.json")
            Path(path).write_text(json.dumps(store), encoding="utf-8")
            with self.assertRaises(apc.StoreError):
                apc.analyze(path, None)

    def test_unknown_runtests_ids_fail_closed(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "j.xml"
            junit.write_text(
                "<testsuites><testsuite>"
                "<testcase classname=\"normal\" name=\"Nope(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError):
                tpm.ingest_runtests(str(junit), {}, target="jvm",
                                    way="normal")

    def test_gated_surfaces_empty_without_gated_cells(self):
        stock = {"a:T1": "PASS", "a:T2": "PASS"}
        run = {"run_id": "j", "commit": "c", "timestamp": "t",
               "target": "temurin-jar", "way": "opt",
               "outcomes": {"a:T1": "FAIL", "a:T2": "PASS"}}
        by_id = {"a:T1": {"r": "compile"}, "a:T2": {"r": "compile"}}
        self.assertEqual(apc.compute_gated_clusters(dict(stock), run, by_id),
                         [])
        report = apc.analyze_runs(
            [{"run_id": "s", "commit": "c0",
              "timestamp": "2026-01-01T00:00:00Z",
              "target": "stock", "way": "normal", "outcomes": dict(stock)},
             run], by_id, store_path="s", catalog_path=None)
        compact = apc.summarize(report)
        self.assertEqual(compact["gated_clusters"], [])
        self.assertEqual(compact["open_gated_cluster_count"], 0)
        self.assertNotIn("Gated clusters", apc.render_markdown(report))
        # ... while the functional failure still clusters and the
        # error-signature surface still only sees real failures.
        self.assertEqual(len(report["clusters"]), 1)
        self.assertEqual(
            apc.compute_error_sig_clusters([dict(run, run_id="p",
                                                 commit="c1",
                                                 timestamp="2026-01-01T00:00:00Z",
                                                 outcomes=dict(stock)),
                                            run], by_id)[0]["errsig"],
            "FAIL")

    def test_missing_baseline_fails_closed(self):
        with self.assertRaises(apc.MissingBaselineError):
            apc.pick_stock_baseline([{
                "run_id": "j", "commit": "c1",
                "timestamp": "2026-01-02T00:00:00Z",
                "target": "temurin-jar", "way": "opt",
                "outcomes": {"s:t": "FAIL"}}])


if __name__ == "__main__":
    unittest.main()
