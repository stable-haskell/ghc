#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 46 INV-QUAL-007 triad: unified cockpit chrome across 4 dashboards.

Positive (+): all 4 rendered HTML dashboards share one top nav (all sibling
links, exact ``aria-current="page"`` on the page's own link), one right-aligned
SVG Moon/Sun ``#themeBtn`` toggle, and one ``localStorage`` key
(``ghc_jvm_theme``); zero emojis, zero external CDN URLs.

Negative (-): unknown ``active_id`` fails closed with ``ValueError``; hostile
markup passed through helper-controlled paths renders as inert text.

Regression: existing dashboard suites (relevant focused classes) stay green,
and preserved page-specific IDs/sections survive the chrome wiring.
"""

from __future__ import annotations

import importlib.util
import re
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
REPORTS = REPO / "docs" / "reports"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


chrome = _load("dashboard_chrome")

PAGES = (
    ("project", "project-dashboard.html"),
    ("estimation", "estimation-dashboard.html"),
    ("perf", "perf-dashboard.html"),
    ("testsuite", "testsuite-pixel-normal.html"),
)

SIBLING_HREFS = (
    "project-dashboard.html",
    "perf-dashboard.html",
    "testsuite-pixel-normal.html",
    "estimation-dashboard.html",
)

_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_EXTERNAL_TAG_RE = re.compile(
    r"<(?:link[^>]+href|script[^>]+src)\s*=\s*[\"']https?://", re.IGNORECASE
)


def _read(page_file: str) -> str:
    return (REPORTS / page_file).read_text(encoding="utf-8")


class CockpitChromePositiveTest(unittest.TestCase):
    """Positive (+): shared nav, toggle, key, and palette on all 4 pages."""

    def test_dashboard_pages_contract(self):
        self.assertEqual(
            tuple(entry[2] for entry in chrome.DASHBOARD_PAGES),
            SIBLING_HREFS)
        self.assertEqual(chrome.THEME_STORAGE_KEY, "ghc_jvm_theme")

    def test_chrome_css_carries_project_palette_and_nav(self):
        css = chrome.chrome_css()
        for token in (
                ":root {", '[data-theme="dark"]',
                "--bg-page: #f8fafc", "--bg-page: #0b1120",
                "--accent-engine: #0d9488",
                ".cockpit-nav", ".nav-pill", ".nav-pill.active",
                ".theme-btn"):
            self.assertIn(token, css)
        self.assertNotRegex(css, _EMOJI_RE)
        self.assertIsNone(_EXTERNAL_TAG_RE.search(css))

    def test_theme_toggle_js_compact_and_keyed(self):
        js = chrome.theme_toggle_js()
        self.assertLess(len(js.encode("utf-8")), 600)
        for token in ('localStorage.getItem("ghc_jvm_theme")',
                      'localStorage.setItem("ghc_jvm_theme"',
                      "document.documentElement.dataset.theme",
                      'getElementById("themeBtn")',
                      "addEventListener", "click"):
            self.assertIn(token, js)

    def test_nav_marks_exactly_own_page_active(self):
        for active_id, _, _ in chrome.DASHBOARD_PAGES:
            nav = chrome.render_cockpit_nav(active_id)
            self.assertEqual(nav.count('aria-current="page"'), 1)
            own_href = dict((p, h) for p, _, h in chrome.DASHBOARD_PAGES)[active_id]
            self.assertIn('href="%s" aria-current="page"' % own_href, nav)

    def test_all_rendered_dashboards_share_chrome(self):
        for active_id, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                self.assertIn('class="cockpit-nav"', html)
                for href in SIBLING_HREFS:
                    self.assertIn('href="%s"' % href, html)
                own = dict(PAGES)[active_id]
                self.assertEqual(html.count('aria-current="page"'), 1)
                self.assertIn('href="%s" aria-current="page"' % own, html)
                self.assertIn('id="themeBtn"', html)
                self.assertIn("<svg", html)
                self.assertIn("ghc_jvm_theme", html)
                self.assertNotRegex(html, _EMOJI_RE)
                self.assertIsNone(_EXTERNAL_TAG_RE.search(html))

    def test_all_rendered_dashboards_carry_palette_vars(self):
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                self.assertIn("--bg-page: #f8fafc", html)
                self.assertIn("--bg-page: #0b1120", html)
                self.assertIn('[data-theme="dark"]', html)


class CockpitChromeNegativeTest(unittest.TestCase):
    """Negative (-): unknown ids fail closed; hostile markup never injects."""

    def test_unknown_active_id_raises_value_error(self):
        for bad in ("unknown", "", "PROJECT", "project-dashboard.html",
                    "<script>", "perf "):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    chrome.render_cockpit_nav(bad)

    def test_hostile_right_extra_html_is_escaped(self):
        nav = chrome.render_cockpit_nav(
            "project", '<script>alert(1)</script><a href="x">y</a>')
        self.assertNotIn("<script>", nav)
        self.assertNotIn('<a href="x">', nav)
        self.assertIn("&lt;script&gt;", nav)

    def test_hostile_page_title_is_escaped(self):
        original = chrome.DASHBOARD_PAGES
        evil = (("project", 'Pwn <script>alert(1)</script>',
                 "project-dashboard.html"),)
        chrome.DASHBOARD_PAGES = evil + tuple(
            entry for entry in original if entry[0] != "project")
        try:
            nav = chrome.render_cockpit_nav("project")
        finally:
            chrome.DASHBOARD_PAGES = original
        self.assertNotIn("<script>", nav)
        self.assertIn("&lt;script&gt;", nav)


class CockpitChromeRegressionTest(unittest.TestCase):
    """Regression: page-specific contracts survive the chrome wiring."""

    def test_project_dashboard_ids_and_sections_survive(self):
        html = _read("project-dashboard.html")
        for token in ("Executive KPI Strip", "kpi-grid",
                      "Currently In Progress", "tracks-section",
                      "commit-tip", "gantt-tip"):
            self.assertIn(token, html)

    def test_estimation_dashboard_sections_survive(self):
        html = _read("estimation-dashboard.html")
        for token in ("Key Metrics", "Estimation Loss Over Time",
                      "Predicted vs Actual Parity",
                      "Per-Class Calibration Summary",
                      "Chronological Sample Ledger",
                      'id="loss-svg"', 'id="loss-tip"'):
            self.assertIn(token, html)

    def test_perf_dashboard_charts_and_tables_survive(self):
        html = _read("perf-dashboard.html")
        for token in ("Managed/Native Performance Dashboard",
                      "Longitudinal", "Per-cell comparison table",
                      "<svg", "<table"):
            self.assertIn(token, html)

    def test_testsuite_pixel_matrix_canvas_and_tips_survive(self):
        html = _read("testsuite-pixel-normal.html")
        for token in ('<canvas id="raster"', 'id="tip"',
                      'id="compTip"', 'id="compLegend"',
                      'id="bands"', "window.PIXEL_MATRIX"):
            self.assertIn(token, html)

    def _run_suite(self, module: str, class_name: str):
        suite = unittest.TestLoader().loadTestsFromName(
            "%s.%s" % (module, class_name))
        self.assertGreater(suite.countTestCases(), 0,
                           "%s has no tests" % class_name)
        result = unittest.TextTestRunner(verbosity=0).run(suite)
        self.assertTrue(result.wasSuccessful(),
                        "%s: %d failures, %d errors" % (
                            class_name, len(result.failures),
                            len(result.errors)))

    def test_existing_project_dashboard_focused_classes_green(self):
        self._run_suite("tests.foundation.test_project_dashboard",
                        "PositiveRenderTest")
        self._run_suite("tests.foundation.test_project_dashboard",
                        "NegativeValidationTest")

    def test_existing_estimation_dashboard_classes_green(self):
        self._run_suite("tests.foundation.test_estimation_dashboard",
                        "WalkForwardPositiveTest")
        self._run_suite("tests.foundation.test_estimation_dashboard",
                        "FailClosedNegativeTest")
        self._run_suite("tests.foundation.test_estimation_dashboard",
                        "RealDataRegressionTest")

    def test_existing_testsuite_pixel_matrix_focused_classes_green(self):
        self._run_suite("tests.foundation.test_testsuite_pixel_matrix",
                        "HtmlViewerTest")
        self._run_suite("tests.foundation.test_testsuite_pixel_matrix",
                        "HtmlUxTest")
        self._run_suite("tests.foundation.test_testsuite_pixel_matrix",
                        "CompositionChartTest")

    def test_existing_perf_dashboard_render_tests_green(self):
        self._run_suite("tests.bench.test_perf_dashboard", "RenderTests")


if __name__ == "__main__":
    unittest.main()
