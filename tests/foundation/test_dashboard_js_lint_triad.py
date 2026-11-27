# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for scripts/check_dashboard_js.py."""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import check_dashboard_js as jslint  # noqa: E402


class DashboardJsLintTriadTest(unittest.TestCase):
    """Positive, negative, and regression tests for dashboard JS linting."""

    def test_positive_valid_inline_scripts_pass(self):
        html = (
            "<!doctype html><html><body>"
            "<script>var a = 1; function f(x){return x + a;}</script>"
            "<script>document.addEventListener('DOMContentLoaded',"
            "function(){console.log(f(2));});</script>"
            "</body></html>"
        )
        self.assertEqual(jslint.lint_html_js(html, label="valid.html"), [])

    def test_negative_stray_brace_regression_fails_closed(self):
        # Exact regression shape from commit 4fb43879c (stray trailing '}').
        broken = (
            "<html><body><script>"
            "document.addEventListener('DOMContentLoaded',function(){"
            "try{var x=1;}catch(e){}})}"
            "</script></body></html>"
        )
        errs = jslint.lint_html_js(broken, label="broken.html")
        self.assertEqual(len(errs), 1)
        self.assertIn("JS syntax error", errs[0])

    def test_negative_unclosed_script_and_external_src_fail_closed(self):
        unclosed = "<html><body><script>var x = 1;</body></html>"
        errs = jslint.lint_html_js(unclosed, label="unclosed.html")
        self.assertTrue(any("unbalanced <script>" in e for e in errs))

        ext = '<html><body><script src="https://cdn.example/x.js"></script></body></html>'
        errs2 = jslint.lint_html_js(ext, label="ext.html")
        self.assertTrue(any("external HTTP(S) src" in e for e in errs2))

    def test_regression_all_shipped_dashboards_pass_node_check(self):
        existing = [ROOT / p for p in jslint.DEFAULT_DASHBOARDS
                    if (ROOT / p).is_file()]
        self.assertGreaterEqual(len(existing), 4,
                                "expected all 4 HTML dashboards on disk")
        for path in existing:
            errs = jslint.lint_file(path)
            self.assertEqual(errs, [], f"{path} failed JS lint: {errs}")


if __name__ == "__main__":
    unittest.main()
