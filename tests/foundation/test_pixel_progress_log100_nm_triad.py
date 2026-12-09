# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 104: log-near-100% progress axis + N/M labels.

Regression: the old Progress Over Time chart used the fixed catalog
denominator (every way implied all 10,801 catalog tests ran) on a
linear 0-100% axis, so 99.0% -> 99.6% -> 99.9% creep was invisible and
partial-way tooltips (e.g. ``threaded1``) read ``16.5%`` instead of the
way's real pass rate.
Positive (+): 99.6% vs 99.9% separate by >= 15% of the chart height on
the log-near-100% axis, 100% > 99.9% > 99% > 90% > 50% > 0% order
strictly, real N/M labels appear in the legend and tooltips for
partial-way runs, the Log/Linear toggle renders, and
``check_dashboard_js`` passes on the re-rendered page.
Negative (-): M == 0, pct < 0, pct > 100, or None fail closed cleanly
with zero undefined fractions, zero ZeroDivisionError, and zero
ValueError.
"""

import importlib.util
import json
import re
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
HTML = REPO / "docs" / "reports" / "testsuite-pixel-normal.html"
RUNS_JSON = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG_JSON = REPO / "docs" / "testing" / "testsuite-catalog.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
check = _load("check_dashboard_js")


def _mini_catalog(ncols=6):
    return {"bands": [{"order": 1, "id": "b-one"}],
            "tests": [{"id": "s:t%02d" % i, "b": 1, "s": "s",
                       "f": "s/all.T", "l": i + 1, "n": "t%02d" % i,
                       "r": "compile", "col": i}
                      for i in range(ncols)]}


def _mini_runs():
    # threaded1-like partial way: only 2 of 6 columns carry a definitive
    # verdict, so applicable M (2) is far below the catalog total (6).
    return {"runs": [
        {"run_id": "r1", "commit": "aaa111", "timestamp": "2026-01-01T00:00:00Z",
         "target": "stock", "way": "threaded1",
         "outcomes": {"s:t00": "PASS"}},
        {"run_id": "r2", "commit": "bbb222", "timestamp": "2026-01-02T00:00:00Z",
         "target": "stock", "way": "threaded1",
         "outcomes": {"s:t00": "PASS", "s:t01": "FAIL"}},
    ]}


class LogNear100AxisTest(unittest.TestCase):
    """Regression + positive (+) leg: the log-near-100% mapping."""

    def test_regression_99_6_and_99_9_clearly_separated(self):
        y96 = tpm.progress_y_log100(99.6)
        y99 = tpm.progress_y_log100(99.9)
        self.assertIsNotNone(y96)
        self.assertIsNotNone(y99)
        # 99.6% sits strictly below 99.9% by >= 15% of the chart height.
        self.assertGreaterEqual(y96 - y99, 0.15)

    def test_positive_100_above_99_9_above_rest(self):
        ys = [tpm.progress_y_log100(p)
              for p in (100.0, 99.9, 99.0, 90.0, 50.0, 0.0)]
        for y in ys:
            self.assertIsNotNone(y)
        for higher, lower in zip(ys, ys[1:]):
            self.assertLess(higher, lower)
        self.assertAlmostEqual(ys[0], 0.0)
        self.assertAlmostEqual(ys[-1], 1.0)

    def test_positive_linear_axis_endpoints(self):
        self.assertAlmostEqual(tpm.progress_y_linear(100.0), 0.0)
        self.assertAlmostEqual(tpm.progress_y_linear(0.0), 1.0)
        self.assertAlmostEqual(tpm.progress_y_linear(50.0), 0.5)

    def test_positive_pct_uses_applicable_denominator(self):
        self.assertAlmostEqual(tpm.progress_pct(1815, 1826),
                               100.0 * 1815 / 1826)
        self.assertAlmostEqual(tpm.progress_pct(8455, 8467),
                               100.0 * 8455 / 8467)
        self.assertGreater(tpm.progress_pct(1815, 1826), 99.0)


class NmLabelsTest(unittest.TestCase):
    """Positive (+) leg: real N/M labels in legend and tooltips."""

    def test_positive_mini_nm_labels_in_legend_and_tooltips(self):
        catalog, runs_data = _mini_catalog(), _mini_runs()
        payload = tpm.conformance_progress_series(catalog, runs_data)
        self.assertEqual(len(payload["series"]), 1)
        latest = payload["series"][0]
        self.assertEqual((latest["latest_passed"],
                          latest["latest_applicable"]), (1, 2))
        doc = tpm.render_html(catalog, runs_data)
        svg = doc.split('<svg id="progressChart"')[1].split("</svg>")[0]
        legend = doc.split('<div class="prog-legend"')[1].split("</div>")[0]
        # Legend carries the real N / M beside the %.
        self.assertIn("1 / 2", legend)
        self.assertIn("50.0%", legend)
        # Tooltips carry the real N / M, never the catalog total.
        self.assertIn("1 / 2 (50.0%)", svg)
        self.assertNotIn("/ 6", svg)
        # Both Y-scale grids render; log is default, toggle present.
        self.assertIn('data-scale="log"', doc)
        self.assertIn('data-scale="linear"', doc)
        self.assertIn("Log near 100%", doc)
        self.assertIn("Linear 0", doc)
        for label in ("100%", "99.9%", "99%", "90%", "50%", "0%"):
            self.assertIn(">%s<" % label, doc)
        self.assertNotIn("NaN", doc)
        self.assertNotIn("isNaN", doc)
        self.assertEqual(check.lint_html_js(doc, label="mini-progress"), [])

    def test_positive_real_page_nm_labels_and_toggle(self):
        page = HTML.read_text(encoding="utf-8")
        catalog = json.loads(CATALOG_JSON.read_text(encoding="utf-8"))
        runs_data = json.loads(RUNS_JSON.read_text(encoding="utf-8"))
        # Derive the expected N/M labels from the committed store via
        # the implementation itself, then require them on the page.
        by_run = {(r.get("target"), r.get("way")): r
                  for r in runs_data["runs"]}
        checked = 0
        for key in (("stock-stable-ghc", "threaded1"),
                    ("stock-stable-ghc", "normal")):
            run = by_run.get(key)
            self.assertIsNotNone(run, "missing run %r" % (key,))
            passed, applicable = tpm.progress_applicable_counts(
                catalog, run)
            nm = "%s / %s" % ("{:,}".format(passed),
                              "{:,}".format(applicable))
            self.assertIn(nm, page, "legend/tooltip N/M %s missing" % nm)
            checked += 1
        self.assertEqual(checked, 2)
        self.assertIn("Log near 100%", page)
        self.assertIn("Linear 0", page)
        self.assertIn('data-scale="log"', page)
        self.assertIn('data-scale="linear"', page)
        for label in ("100%", "99.9%", "99%", "90%", "50%", "0%"):
            self.assertIn(">%s<" % label, page)
        # No undefined-fraction tokens, no emoji anywhere on the page.
        self.assertNotIn("NaN", page)
        self.assertNotIn("isNaN", page)
        self.assertFalse(
            re.search(r"[\U0001F300-\U0001FAFF\u2600-\u27BF\u2B00-\u2BFF]",
                      page))
        # The bundled viewer script still parses via node --check.
        self.assertEqual(check.lint_file(HTML), [])


class FailClosedTest(unittest.TestCase):
    """Negative (-) leg: degenerate inputs fail closed cleanly."""

    def test_negative_zero_denominator_and_bad_pct(self):
        for passed, applicable in ((0, 0), (5, 0), (1, -2), (-1, 5),
                                   (6, 5), (None, 5), (5, None),
                                   ("99", 100), (50, "100"),
                                   (True, 5), (5, True),
                                   (float("inf"), float("inf"))):
            with self.subTest(passed=passed, applicable=applicable):
                self.assertIsNone(tpm.progress_pct(passed, applicable))
        for bad in (None, -0.5, 100.5, "99.9", True, [99.0]):
            with self.subTest(bad=bad):
                self.assertIsNone(tpm.progress_y_log100(bad))
                self.assertIsNone(tpm.progress_y_linear(bad))
        # Valid endpoints never raise and never yield undefined values.
        for good in (0, 1, 99, 99.9, 100, 50.0):
            y_log = tpm.progress_y_log100(good)
            y_lin = tpm.progress_y_linear(good)
            self.assertTrue(0.0 <= y_log <= 1.0)
            self.assertTrue(0.0 <= y_lin <= 1.0)
            self.assertEqual(y_log, y_log)
            self.assertEqual(y_lin, y_lin)

    def test_negative_all_skipped_store_renders_empty_state(self):
        catalog = _mini_catalog(3)
        runs_data = {"runs": [
            {"run_id": "r0", "commit": "ccc333",
             "timestamp": "2026-01-03T00:00:00Z",
             "target": "stock", "way": "normal", "outcomes": {}}]}
        payload = tpm.conformance_progress_series(catalog, runs_data)
        self.assertEqual(payload["series"], [])
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("No conformance runs recorded yet", doc)
        self.assertNotIn('<table class="prog-leg-tbl">', doc)
        self.assertNotIn("NaN", doc)
        self.assertNotIn("isNaN", doc)

    def test_progress_legend_renders_target_by_way_table_triad(self):
        """Triad (+ / - / regression, cockpit feedback 2026-12-09):
        Progress series legend renders as a Target x Way table (.prog-leg-tbl)
        with interactive .prog-leg toggles and em-dash empty cells."""
        catalog = _mini_catalog(4)
        ids = [t["id"] for t in catalog["tests"]]
        runs_data = {"runs": [
            {"run_id": "r1", "commit": "aaa111111",
             "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock", "way": "normal",
             "outcomes": {ids[0]: "PASS", ids[1]: "PASS", ids[2]: "PASS", ids[3]: "PASS"}},
            {"run_id": "r2", "commit": "aaa111111",
             "timestamp": "2026-01-01T01:00:00Z",
             "target": "stock", "way": "opt",
             "outcomes": {ids[0]: "PASS", ids[1]: "PASS", ids[2]: "FAIL:exit", ids[3]: "PASS"}},
            {"run_id": "r3", "commit": "bbb222222",
             "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "normal",
             "outcomes": {ids[0]: "PASS", ids[1]: "PASS", ids[2]: "PASS", ids[3]: "FAIL:exit"}},
        ]}
        doc = tpm.render_html(catalog, runs_data)
        legend = doc.split('<div class="prog-legend"')[1].split("</div>")[0]
        # Regression: rendered as a table with Target header and way columns.
        self.assertIn('<table class="prog-leg-tbl">', legend)
        self.assertIn('<th scope="col">Target</th>', legend)
        self.assertIn('<th scope="col">Normal</th>', legend)
        # Positive (+): interactive toggle buttons preserved + sparse cell gets em-dash.
        self.assertEqual(legend.count('class="prog-leg"'), 3)
        self.assertIn('<td class="prog-leg-empty">\u2014</td>', legend)
        self.assertIn('<th scope="row">stock</th>', legend)
        self.assertIn('<th scope="row">temurin-jar</th>', legend)


if __name__ == "__main__":
    unittest.main()
