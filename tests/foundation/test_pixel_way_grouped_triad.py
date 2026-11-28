# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 50 INV-QUAL-007 triad: unified all-ways pixel matrix by way.

Positive (+): synthetic multi-way runs (stock/temurin/graal across
normal/optasm/O2, including two stock rows in normal) render in exact
way-group order with stock above the dashed divider, gutter delta
labels, and the Diff-vs-Stock toggle.

Negative (-): a way with no ingested stock baseline renders an honest
placeholder without crashing; corrupt or empty runs fail closed.

Regression: the real ``docs/reports/testsuite-pixel-normal.html``
renders cleanly, passes ``scripts/check_dashboard_js.py``
(``node --check``), and the existing pixel-matrix + dashboard-chrome
suites stay green.
"""

import importlib.util
import json
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
RUNS_JSON = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
RENDERED_HTML = REPO / "docs" / "reports" / "testsuite-pixel-normal.html"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")


def _mini_catalog():
    return {
        "bands": [{"order": 1, "id": "b-one"}],
        "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0},
            {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T",
             "l": 2, "n": "b", "r": "compile", "col": 1},
            {"id": "s:c", "b": 1, "s": "s", "f": "s/all.T",
             "l": 3, "n": "c", "r": "compile", "col": 2},
            {"id": "s:d", "b": 1, "s": "s", "f": "s/all.T",
             "l": 4, "n": "d", "r": "compile", "col": 3},
        ],
    }


def _run(rid, commit, ts, target, way, outcomes, summary=None):
    run = {"run_id": rid, "commit": commit, "timestamp": ts,
           "target": target, "way": way, "outcomes": outcomes}
    if summary is not None:
        run["summary_text"] = summary
        run["summary_source"] = "runtests"
    return run


def _multiway():
    runs_data = {"runs": [
        _run("s0", "aaaaaaaaaaaaaaaa", "2026-01-01T00:00:00+00:00",
             "stock-ghc-oracle", "normal",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "FAIL", "s:d": "PASS"},
             summary="OVERALL SUMMARY stock normal first"),
        _run("s0b", "bbbbbbbbbbbbbbbb", "2026-01-02T00:00:00+00:00",
             "stock-ghc-oracle", "normal",
             {"s:a": "PASS", "s:b": "FAIL",
              "s:c": "FAIL", "s:d": "PASS"},
             summary="OVERALL SUMMARY stock normal second"),
        _run("n1", "1111111111111111", "2026-01-03T00:00:00+00:00",
             "jvm-temurin", "normal",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "NOT_RUN", "s:d": "PASS"}),
        _run("n2", "2222222222222222", "2026-01-04T00:00:00+00:00",
             "jvm-temurin", "normal",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "PASS", "s:d": "PASS"}),
        _run("g1", "3333333333333333", "2026-01-05T00:00:00+00:00",
             "jvm-graal", "normal",
             {"s:a": "FAIL", "s:b": "PASS",
              "s:c": "PASS", "s:d": "PASS"}),
        _run("o1", "4444444444444444", "2026-01-06T00:00:00+00:00",
             "jvm-temurin", "optasm",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "PASS", "s:d": "PASS"}),
        _run("t1", "5555555555555555", "2026-01-07T00:00:00+00:00",
             "jvm-temurin", "O2",
             {"s:a": "PASS", "s:b": "FAIL",
              "s:c": "PASS", "s:d": "PASS"}),
    ]}
    return _mini_catalog(), runs_data


class UnifiedPositiveTest(unittest.TestCase):
    def test_way_groups_in_canonical_order(self):
        catalog, runs_data = _multiway()
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups],
                         ["normal", "opt", "O2"])
        by_key = dict(groups)
        self.assertEqual(
            [r["run_id"] for r in by_key["normal"]],
            ["s0", "s0b", "n1", "n2", "g1"])
        self.assertEqual(
            [r["run_id"] for r in by_key["opt"]], ["o1"])
        self.assertEqual(
            [r["run_id"] for r in by_key["O2"]], ["t1"])
        self.assertEqual(tpm.way_group_key("opt"), "opt")
        self.assertEqual(tpm.way_group_key("optasm"), "opt")
        self.assertEqual(tpm.way_group_key("normal"), "normal")
        self.assertEqual(tpm.way_group_key("O2"), "O2")
        self.assertEqual(tpm.way_group_key("threaded1"), "threaded1")
        self.assertEqual(tpm.way_group_title("normal"),
                         "=== normal (-O0) ===")
        self.assertEqual(tpm.way_group_title("opt"),
                         "=== opt / optasm (-O1) ===")
        self.assertEqual(tpm.way_group_title("O2"), "=== O2 (-O2) ===")

    def test_stock_rows_above_dashed_divider(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        normal_band = doc.index("=== normal (-O0) ===")
        opt_band = doc.index("=== opt / optasm (-O1) ===")
        o2_band = doc.index("=== O2 (-O2) ===")
        self.assertLess(normal_band, opt_band)
        self.assertLess(opt_band, o2_band)
        normal_block = doc[normal_band:opt_band]
        self.assertIn("---", normal_block)
        divider = normal_block.index("---")
        self.assertLess(normal_block.index("data-commit=\"aaaaaaaaaaaaaaaa\""),
                        divider)
        self.assertLess(normal_block.index("data-commit=\"bbbbbbbbbbbbbbbb\""),
                        divider)
        self.assertGreater(normal_block.index("data-commit=\"1111111111111111\""),
                           divider)
        self.assertGreater(normal_block.index("data-commit=\"3333333333333333\""),
                           divider)
        self.assertLess(
            normal_block.index("data-commit=\"bbbbbbbbbbbbbbbb\""),
            normal_block.index("data-commit=\"1111111111111111\""))
        self.assertLess(
            normal_block.index("data-commit=\"2222222222222222\""),
            normal_block.index("data-commit=\"3333333333333333\""))

    def test_gutter_metrics_and_toggle(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("PASS 4 (100.0%)", doc)
        self.assertIn("+1 vs prior", doc)
        self.assertIn("100.0% of stock", doc)
        self.assertIn("50.0% of stock", doc)
        self.assertIn("first row", doc)
        self.assertIn("OVERALL SUMMARY stock normal first", doc)
        self.assertIn("All Outcomes", doc)
        self.assertIn("Diff vs Stock Oracle", doc)
        self.assertIn('id="modeAll"', doc)
        self.assertIn('id="modeDiff"', doc)
        self.assertIn("wayGroupKey", tpm.VIEWER_JS)
        self.assertIn("unifiedGroups", tpm.VIEWER_JS)
        self.assertIn("uhoverX", tpm.VIEWER_JS)
        self.assertIn("U_DIFF_DIM", tpm.VIEWER_JS)

    def test_row_stats_parity_and_delta(self):
        catalog, runs_data = _multiway()
        by_id = {r["run_id"]: r for r in runs_data["runs"]}
        stock_latest = tpm.unified_group_stock(
            [r for r in runs_data["runs"]
             if tpm.way_group_key(r["way"]) == "normal"])
        self.assertEqual(stock_latest["run_id"], "s0b")
        passed, delta, parity, denom = tpm.unified_row_stat(
            catalog, by_id["n2"], by_id["n1"], stock_latest)
        # Latest stock (s0b) passes a and d; n2 passes all four.
        self.assertEqual(passed, 4)
        self.assertEqual(delta, 1)
        self.assertEqual(denom, 2)
        self.assertAlmostEqual(parity, 100.0)
        _p, first_delta, _pp, _dd = tpm.unified_row_stat(
            catalog, by_id["n1"], None, stock_latest)
        self.assertIsNone(first_delta)


class UnifiedNegativeTest(unittest.TestCase):
    def test_missing_stock_baseline_renders_honest_placeholder(self):
        catalog = _mini_catalog()
        runs_data = {"runs": [
            _run("o1", "4444444444444444", "2026-01-06T00:00:00+00:00",
                 "jvm-temurin", "optasm",
                 {"s:a": "PASS", "s:b": "PASS",
                  "s:c": "PASS", "s:d": "PASS"}),
        ]}
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups], ["opt"])
        self.assertIsNone(tpm.unified_group_stock(groups[0][1]))
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("=== opt / optasm (-O1) ===", doc)
        self.assertIn("ustock-missing", doc)
        self.assertIn("stock-ghc-oracle / optasm", doc)
        self.assertIn("not yet ingested", doc)
        passed, _delta, parity, denom = tpm.unified_row_stat(
            catalog, runs_data["runs"][0], None, None)
        self.assertEqual(passed, 4)
        self.assertIsNone(parity)
        self.assertEqual(denom, 0)

    def test_corrupt_unified_cell_fails_closed(self):
        import copy
        catalog, runs_data = _multiway()
        bad = copy.deepcopy(runs_data)
        bad["runs"][3]["outcomes"]["s:a"] = "BOGUS_STATUS"
        with self.assertRaises(ValueError):
            tpm.unified_row_stat(catalog, bad["runs"][3])
        with self.assertRaises(ValueError):
            tpm.render_html(catalog, bad)

    def test_empty_store_renders_no_waygroups(self):
        catalog = _mini_catalog()
        self.assertEqual(tpm.unified_way_groups({"runs": []}), [])
        doc = tpm.render_html(catalog, {"runs": []})
        self.assertIn('id="unifiedMatrix"', doc)
        self.assertNotIn('<div class="wayband">', doc)
        self.assertNotIn('<div class="waygroup"', doc)


class UnifiedRegressionTest(unittest.TestCase):
    def test_real_page_renders_unified_matrix(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(RUNS_JSON.read_text(encoding="utf-8"))
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups],
                         ["normal", "opt", "O2"])
        doc = tpm.render_html(catalog, runs_data)
        for token in ("=== normal (-O0) ===",
                      "=== opt / optasm (-O1) ===",
                      "=== O2 (-O2) ===",
                      "ubasedivider", "urowlabel",
                      "All Outcomes", "Diff vs Stock Oracle",
                      "unifiedMatrix", "ucanvas", "10796"):
            with self.subTest(token=token):
                self.assertIn(token, doc)

    def test_rendered_html_passes_js_lint(self):
        checker = _load("check_dashboard_js")
        self.assertTrue(RENDERED_HTML.is_file())
        html_text = RENDERED_HTML.read_text(encoding="utf-8")
        errors = checker.lint_html_js(html_text,
                                      label=str(RENDERED_HTML))
        self.assertEqual(errors, [])
        self.assertIn("unifiedMatrix", html_text)

    def test_existing_suites_stay_green(self):
        for suite in ("tests.foundation.test_testsuite_pixel_matrix",
                      "tests.foundation.test_dashboard_chrome_triad"):
            proc = subprocess.run(
                [sys.executable, "-m", "unittest", suite],
                cwd=str(REPO), capture_output=True, text=True,
                timeout=900)
            self.assertEqual(
                proc.returncode, 0,
                msg="suite %s failed:\n%s\n%s"
                % (suite, proc.stdout[-2000:], proc.stderr[-2000:]))


if __name__ == "__main__":
    unittest.main()
