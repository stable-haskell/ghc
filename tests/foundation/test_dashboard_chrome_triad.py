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

Lane 49 (pixel-locked identical top header & nav bar): ``PixelLockedChromeTest``
below pins the INV-QUAL-007 triad for the locked geometry — ``scrollbar-gutter``,
full-bleed ``.cockpit-nav-wrap`` as the first visible element, one canonical
``.cockpit-nav`` geometry, identical pill order, pinned ``#themeBtn``, shared
``.cockpit-page`` / ``.cockpit-header`` style, and zero conflicting non-zero
``body { padding: ... }`` overrides across all 4 rendered dashboards.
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
    ("flagship", "flagship-dashboard.html"),
    ("stackage", "stackage-dashboard.html"),
    ("guide", "ghc-ng-architecture.html"),
)

SIBLING_HREFS = (
    "project-dashboard.html",
    "perf-dashboard.html",
    "testsuite-pixel-normal.html",
    "estimation-dashboard.html",
    "flagship-dashboard.html",
    "stackage-dashboard.html",
    "ghc-ng-architecture.html",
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


class PixelLockedChromeTest(unittest.TestCase):
    """Lane 49 INV-QUAL-007 triad: pixel-locked identical top bar + headers."""

    _NAV_HREF_RE = re.compile(r'href="([^"]+)"')
    _NAV_WRAP_RE = re.compile(
        r'<div class="cockpit-nav-wrap">(.*?)</nav></div>', re.DOTALL)
    _BODY_BLOCK_RE = re.compile(r'(?<![.\w-])body\s*\{([^}]*)\}', re.IGNORECASE)
    _PADDING_RE = re.compile(r'padding\s*:\s*([^;}]+)', re.IGNORECASE)

    def test_chrome_css_carries_pixel_lock_contract(self):
        css = chrome.chrome_css()
        for token in (
                "scrollbar-gutter: stable",
                "body { margin: 0; padding: 0; }",
                ".cockpit-nav-wrap",
                "width: 100%",
                "max-width: 1440px",
                "min-height: 48px",
                "padding: 10px 24px",
                "font-size: 13px",
                "font-weight: 600",
                "padding: 6px 12px",
                "margin-left: auto",
                "width: 34px; height: 34px;",
                ".cockpit-page",
                ".cockpit-header",
                "font-size: 22px",
                "font-weight: 700",
                "var(--text-muted)"):
            self.assertIn(token, css)

    def test_rendered_nav_is_wrapped_and_button_pinned_last(self):
        nav = chrome.render_cockpit_nav("project")
        self.assertTrue(
            nav.startswith('<div class="cockpit-nav-wrap">'), nav[:80])
        self.assertTrue(nav.endswith("</nav></div>"), nav[-40:])
        self.assertIn("</button></nav></div>", nav)
        self.assertLess(nav.index('class="nav-pill'),
                        nav.index('id="themeBtn"'))

    def test_all_rendered_pages_share_pixel_locked_chrome(self):
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                self.assertIn("scrollbar-gutter: stable", html)
                self.assertIn("cockpit-nav-wrap", html)
                self.assertIn("max-width: 1440px", html)
                self.assertIn("cockpit-header", html)

    def test_all_rendered_pages_share_identical_nav_order(self):
        orders = []
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                match = self._NAV_WRAP_RE.search(html)
                self.assertIsNotNone(
                    match, "%s has no .cockpit-nav-wrap" % page_file)
                orders.append(self._NAV_HREF_RE.findall(match.group(1)))
        self.assertEqual(orders[0], list(SIBLING_HREFS))
        for order in orders[1:]:
            self.assertEqual(order, orders[0])

    def test_nav_wrap_is_first_visible_element_in_body(self):
        script_re = re.compile(
            r"\A\s*(<script\b.*?</script>\s*)?"
            r'<div class="cockpit-nav-wrap">', re.DOTALL | re.IGNORECASE)
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                after_body = html.split("<body>", 1)[1]
                self.assertRegex(after_body, script_re)

    def test_zero_conflicting_nonzero_body_padding(self):
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                for block in self._BODY_BLOCK_RE.findall(html):
                    for value in self._PADDING_RE.findall(block):
                        parts = value.strip().split()
                        self.assertTrue(
                            parts and all(
                                p in ("0", "0px") for p in parts),
                            "%s has conflicting body padding: %r"
                            % (page_file, value))

    def test_right_extra_keeps_theme_button_pinned(self):
        nav = chrome.render_cockpit_nav("project", "v1.2-badge")
        self.assertIn("v1.2-badge", nav)
        self.assertTrue(nav.endswith("</button></nav></div>"), nav[-40:])
        self.assertLess(nav.index("v1.2-badge"), nav.index('id="themeBtn"'))
        hostile = chrome.render_cockpit_nav(
            "perf", '<script>alert(1)</script><span class="x">y</span>')
        self.assertNotIn("<script>", hostile)
        self.assertNotIn('<span class="x">', hostile)
        self.assertIn("&lt;script&gt;", hostile)
        self.assertTrue(hostile.startswith('<div class="cockpit-nav-wrap">'))
        self.assertTrue(hostile.endswith("</button></nav></div>"))


class Lane68ScreenshotModeTest(unittest.TestCase):
    """Lane 68 INV-QUAL-007 triad: unified screenshot (privacy blur) mode.

    Positive (+): every dashboard carries ``#redactBtn`` (Eye ``ico-eye`` /
    Eye-Off ``ico-eye-off``), the shared ``ghc_jvm_redact`` key, and a real
    CSS ``filter: blur(`` engine -- never ``****`` text replacement.

    Negative (-): zero ``backdrop-filter``, zero gradients, zero emoji, and
    ``#themeBtn`` stays pinned last before ``</nav></div>``.

    Regression: ``check_dashboard_js.py`` and ``check_all_dashboards.py``
    pass across all 7 rendered dashboards.
    """

    _REDACT_TERMS = (
        "GHC", "ghc-ng", "stable-ghc", "Haskell", "JVM", "Java", "Temurin",
        "GraalVM", "Graal", "MSTG", "JSTG", "STG", "Cmm", "CoreCLR", ".NET",
        "WasmGC", "Wasm", "LLVM", "NCG", "PureTH", "DeclSCC", "ghcd",
        "Cabal", "Stackage", "NoFib", "Hackage", "ghcup", "Pandoc",
        "Cardano", "Simplex", "ShellCheck", "alex", "happy", "hscolour",
        "Moritz", "MoGGT", "zw3rk", "angerman", "pkg-cas", "HsSyn", "HLS",
        "iserv", "liblink", "iohk-nix", "blst", "secp256k1", "libsodium",
    )

    def test_redact_storage_key_contract(self):
        self.assertEqual(chrome.REDACT_STORAGE_KEY, "ghc_jvm_redact")

    def test_nav_carries_eye_toggle_before_pinned_theme_button(self):
        nav = chrome.render_cockpit_nav("project")
        self.assertIn('id="redactBtn"', nav)
        self.assertIn("ico-eye", nav)
        self.assertIn("ico-eye-off", nav)
        self.assertIn('aria-pressed="false"', nav)
        self.assertIn("Screenshot mode (blur identifying terms)", nav)
        self.assertLess(nav.index('id="redactBtn"'),
                        nav.index('id="themeBtn"'))
        self.assertTrue(nav.endswith("</button></nav></div>"), nav[-40:])
        # "Exit screenshot mode" is the toggled title swapped in by the
        # redact JS (See dashboard_chrome.redact_toggle_js), not static
        # nav markup: the nav carries the entry title, the JS owns the
        # exit title.
        self.assertIn("Exit screenshot mode", chrome.redact_toggle_js())

    def test_redact_js_blurs_with_css_never_star_replacement(self):
        js = chrome.redact_toggle_js()
        # The key lives in ``var K='ghc_jvm_redact'`` and is dereferenced
        # via ``localStorage.getItem(K)`` / ``localStorage.setItem(K, ..)``
        # (See dashboard_chrome.redact_toggle_js), never inlined per call.
        self.assertIn("var K='ghc_jvm_redact'", js)
        self.assertIn("ghc_jvm_redact", js)
        self.assertIn("localStorage.getItem(K)", js)
        self.assertIn("localStorage.setItem(K,", js)
        self.assertIn("localStorage.getItem", js)
        self.assertIn("localStorage.setItem", js)
        self.assertIn('getElementById("redactBtn")', js)
        self.assertIn("redact-blur", js)
        self.assertIn("redact-svg-blur", js)
        self.assertIn("MutationObserver", js)
        self.assertNotIn("****", js)
        for term in self._REDACT_TERMS:
            with self.subTest(term=term):
                self.assertIn(term, js)

    def test_chrome_css_blur_engine_without_backdrop_or_gradients(self):
        css = chrome.chrome_css()
        self.assertIn(
            '[data-redact="1"] .redact-blur { '
            "filter: blur(5.5px); user-select: none; "
            "display: inline-block; }", css)
        self.assertIn(
            '[data-redact="1"] .redact-svg-blur { filter: blur(4.5px); }',
            css)
        self.assertIn(".redact-btn", css)
        self.assertNotIn("backdrop-filter", css)
        self.assertNotIn("linear-gradient", css)
        self.assertNotIn("****", css)
        self.assertNotRegex(css, _EMOJI_RE)

    def test_all_rendered_dashboards_carry_screenshot_mode(self):
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                self.assertIn('id="redactBtn"', html)
                self.assertIn("ico-eye", html)
                self.assertIn("ghc_jvm_redact", html)
                self.assertIn("filter: blur(", html)
                self.assertNotIn("****", html)
                self.assertNotRegex(html, _EMOJI_RE)

    def test_negative_no_backdrop_emoji_and_theme_pinned_last(self):
        css = chrome.chrome_css()
        self.assertNotIn("backdrop-filter", css)
        js = chrome.redact_toggle_js()
        self.assertNotIn("backdrop-filter", js)
        nav = chrome.render_cockpit_nav("perf", "v9-badge")
        self.assertNotIn("backdrop-filter", nav)
        self.assertNotRegex(nav, _EMOJI_RE)
        self.assertTrue(nav.endswith("</button></nav></div>"), nav[-40:])
        self.assertLess(nav.index("v9-badge"), nav.index('id="redactBtn"'))
        self.assertLess(nav.index('id="redactBtn"'),
                        nav.index('id="themeBtn"'))
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html = _read(page_file)
                match = re.search(
                    r'<div class="cockpit-nav-wrap">(.*?)</nav></div>',
                    html, re.DOTALL)
                self.assertIsNotNone(match)
                block = match.group(1)
                self.assertIn('id="redactBtn"', block)
                self.assertLess(block.index('id="redactBtn"'),
                                block.index('id="themeBtn"'))
                self.assertTrue(block.rstrip().endswith("</button>"))
                self.assertNotIn("backdrop-filter", html)
                self.assertIsNone(
                    _EXTERNAL_TAG_RE.search(html))

    def test_regression_dashboard_js_lint_passes(self):
        import subprocess
        import sys
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "check_dashboard_js.py")],
            capture_output=True, text=True, timeout=300, cwd=str(REPO))
        self.assertEqual(proc.returncode, 0,
                         "check_dashboard_js.py failed:\n%s%s"
                         % (proc.stdout, proc.stderr))
        self.assertIn("js-lint OK", proc.stdout)

    def test_regression_all_dashboards_gate_passes(self):
        import subprocess
        import sys
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "check_all_dashboards.py")],
            capture_output=True, text=True, timeout=300, cwd=str(REPO))
        self.assertEqual(proc.returncode, 0,
                         "check_all_dashboards.py failed:\n%s%s"
                         % (proc.stdout, proc.stderr))


if __name__ == "__main__":
    unittest.main()
