#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 + / - / regression triad for Lane 98.

Covers the Category Performance Spider/Radar SVG, the explicit
``Why N < M`` warm-eligible missing-reason accounting, and the
same-commit cohort transparency pill on ``perf-dashboard.html`` (and
``PERF-DASHBOARD.md``).
"""

from __future__ import annotations

import json
import math
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
REPORTS = ROOT / "docs" / "reports"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as pd  # noqa: E402

_EMOJI_RE = re.compile(
    "[\U0001F000-\U0001FAFF\u2600-\u26FF\u2700-\u27BF\u2B00-\u2BFF\uFE0F]")


def _lane98_cells() -> dict:
    """Two-backend cells spanning several spider categories."""
    def cell(temurin: float | None, graalvm: float | None) -> dict:
        entry: dict = {
            "warm_ratio": temurin,
            "native_warm_ms": 1.0 if temurin else None,
        }
        if graalvm is not None:
            entry["graalvm_warm_ratio"] = graalvm
            entry["graalvm_warm_native_ms"] = 1.0
        return entry

    return {
        "fib:default": cell(2.0, 4.0),
        "tak:default": cell(8.0, 2.0),
        "bytearray-compare-copy:eq": cell(0.5, 0.5),
        "json-parse-render:default": cell(1.0, None),
        "thread-ring:default": cell(3.0, 3.0),
        "ffi-downcall-upcall:unsafe-downcall": cell(5.0, 5.0),
        "bignum-arith-show:sentinel-t22671": {
            "warm_ratio": None,
            "native_warm_ms": None,
            "cold_ratio": 0.3,
        },
    }


def _mixed_history() -> dict:
    latest_cells = _lane98_cells()
    carried_cells = {
        "fib:default": {
            "warm_ratio": 1.5,
            "llvm_phaseb_warm_ratio": 1.2,
            "llvm_phaseb_warm_native_ms": 1.0,
            "llvm_phaseb_warm_ms": 1.2,
        },
    }
    return {
        "snapshots": [
            {"id": "wave-1", "commit": "aaaa11111",
             "cells": carried_cells,
             "llvm_phaseb_warm": {"geomean_ratio": 1.2},
             "backend_provenance": {
                 "llvm_phaseb": [{"verdict": "accept"}]}},
            {"id": "wave-2", "commit": "bbbb22222",
             "cells": latest_cells,
             "suite_summary": {"geomean_warm_ratio": 2.0,
                               "paired_cells": 6}},
        ]
    }


class Lane98RegressionTriad(unittest.TestCase):
    """Regression: Lane 98 blocks render on the real dashboard outputs."""

    def test_regression_html_has_spider_coverage_and_cohort(self) -> None:
        html = (REPORTS / "perf-dashboard.html").read_text(encoding="utf-8")
        self.assertIn('role="img" aria-label="Category performance spider',
                      html)
        self.assertIn("1.0x parity", html)
        self.assertIn("<details", html)
        self.assertIn("Why N &lt; M", html)
        self.assertIn("cohort-pill", html)
        self.assertTrue("Same-commit cohort" in html
                        or "Mixed-commit carry-forward" in html)
        md = (REPORTS / "PERF-DASHBOARD.md").read_text(encoding="utf-8")
        self.assertIn("### Category spider", md)
        self.assertIn("Why N < M", md)
        self.assertIn("Commit cohort:", md)

    def test_regression_no_emoji_nan_or_fake_warm_coverage(self) -> None:
        html = (REPORTS / "perf-dashboard.html").read_text(encoding="utf-8")
        self.assertEqual(_EMOJI_RE.findall(html), [])
        self.assertNotIn("NaN", html)
        self.assertNotIn("42/39", html)
        # Trend tooltips use the warm-eligible denominator everywhere, so
        # the cold-inflated 38/42 must be gone from the whole dashboard.
        self.assertNotIn("38/42", html)
        # Temurin resolved every warm-eligible cell: the warm-eligible
        # denominator (38/38) must appear, never the cold-inflated 38/42.
        self.assertIn("38/38 warm-eligible", html)


class Lane98PositiveTriad(unittest.TestCase):
    """Positive (+): accurate spider geometry, cohorts, reason buckets."""

    def test_positive_spider_geomean_and_log_radial_coordinates(self) -> None:
        cells = _lane98_cells()
        categories, series, uncategorized = pd.spider_category_geomeans(cells)
        self.assertEqual(uncategorized, [])
        arith = series["temurin"]["Arith & Bignum"]
        self.assertEqual((arith["resolved"], arith["total"]), (2, 2))
        self.assertAlmostEqual(arith["geomean"], math.sqrt(2.0 * 8.0))
        cold = series["temurin"]["Cold Startup"]
        self.assertAlmostEqual(cold["geomean"], 0.3)
        svg = pd.svg_spider(categories, series,
                            pd.coverage_accounting(cells), None)
        # Log-radial check on the Temurin Strings marker (geomean
        # sqrt(0.5 * 1.0)): radius fraction is
        # (log10(v) - log10(0.5)) / (log10(10) - log10(0.5)) of R=195.
        value = math.sqrt(0.5 * 1.0)
        frac = ((math.log10(value) - math.log10(0.5))
                / (math.log10(10.0) - math.log10(0.5)))
        expected_r = 195.0 * frac
        n = len(categories)
        idx = categories.index("Strings & Arrays")
        angle = -math.pi / 2.0 + idx * 2.0 * math.pi / n
        ex = 440.0 + expected_r * math.cos(angle)
        ey = 252.0 + expected_r * math.sin(angle)
        self.assertIn(f'cx="{ex:.1f}" cy="{ey:.1f}"', svg)
        self.assertIn("stroke-dasharray", svg)
        # Exact tooltip with N/M coverage for a full and a partial axis.
        self.assertIn("Temurin 25 \u00b7 Strings &amp; Arrays: 0.71x geomean "
                      "(2/2 warm cells)", svg)
        self.assertIn("1.0x parity", svg)
        # Partial backend (GraalVM missing json-parse-render) still plots
        # its resolved axes with an honest 1/2 tooltip, no 1.0x fill-in.
        self.assertIn("GraalVM 25 \u00b7 Strings &amp; Arrays: 0.50x geomean "
                      "(1/2 warm cells)", svg)

    def test_positive_same_commit_renders_green_pill(self) -> None:
        history = {
            "snapshots": [
                {"id": "wave-1", "commit": "abc",
                 "cells": {"fib:default": {"warm_ratio": 2.0}}},
                {"id": "wave-2", "commit": "abc",
                 "cells": {"fib:default": {"warm_ratio": 2.0,
                                           "graalvm_warm_ratio": 3.0}}},
            ]
        }
        status = pd.commit_cohort_status(history)
        self.assertEqual(status["state"], "same")
        pill = pd.render_cohort_pill_html(status)
        self.assertIn("cohort-same", pill)
        self.assertIn("Same-commit cohort (abc)", pill)

    def test_positive_mixed_commit_renders_amber_pill_with_shas(self) -> None:
        history = _mixed_history()
        status = pd.commit_cohort_status(history)
        self.assertEqual(status["state"], "mixed")
        pill = pd.render_cohort_pill_html(status)
        self.assertIn("cohort-mixed", pill)
        self.assertIn("bbbb22222", pill)
        self.assertIn("aaaa11111", pill)
        line = pd.render_cohort_markdown_line(status)
        self.assertIn("mixed-commit carry-forward", line)
        self.assertIn("bbbb22222", line)

    def test_positive_missing_reason_classifier_buckets(self) -> None:
        cold = "bignum-arith-show:sentinel-t22671"
        self.assertEqual(pd.classify_missing_reason(cold, None), "cold-only")
        self.assertEqual(
            pd.classify_missing_reason(
                "fib:default",
                {"status": "target-timeout", "reason": "wall timeout 300s"}),
            "timeout")
        self.assertEqual(
            pd.classify_missing_reason(
                "tak:default",
                {"status": "native-compile-or-run-failed",
                 "reason": "ghc -O2 failed"}),
            "compile-fail")
        self.assertEqual(
            pd.classify_missing_reason(
                "tak:default",
                {"status": "unsupported-canonical-gap",
                 "reason": "unknown primop: plusAddr#"}),
            "unsupported-primop")
        self.assertEqual(
            pd.classify_missing_reason("tak:default", None), "not-run")
        self.assertEqual(
            pd.classify_missing_reason(
                "tak:default", {"status": "mystery", "reason": "huh"}),
            "not-run")

    def test_positive_series_cells_use_warm_eligible_denominator(self) -> None:
        snapshot = {
            "cells": _lane98_cells(),
            "suite_summary": {"paired_cells": 6, "paired_cold_cells": 2},
            "graalvm_warm": {"resolved_cells": 5, "total_cells": 7},
        }
        # Denominator is max(EXPECTED_BACKEND_CELLS, snapshot cells) minus
        # the cold-only cells present (7-cell fixture -> 39 - 1 = 38).
        self.assertEqual(
            pd._multibackend_series_cells(snapshot, "suite_warm"),
            "6/38 warm-eligible (+1 cold-only)")
        self.assertEqual(
            pd._multibackend_series_cells(snapshot, "graalvm_warm"),
            "5/38 warm-eligible (+1 cold-only)")
        # Cold series keep the plain N/M count (denominator is still
        # max(EXPECTED_BACKEND_CELLS, snapshot cells)).
        self.assertEqual(
            pd._multibackend_series_cells(snapshot, "suite_cold"), "2/39")
        # Leading-pair parsing feeds opacity/partial decisions past the
        # warm-eligible suffix.
        self.assertEqual(
            pd._parse_cells_coverage("38/38 warm-eligible (+4 cold-only)"),
            (38, 38))
        self.assertEqual(pd._parse_cells_coverage("38/42"), (38, 42))
        self.assertIsNone(pd._parse_cells_coverage("n/a"))
        self.assertTrue(pd._is_full_coverage(
            pd._parse_cells_coverage("38/38 warm-eligible (+1 cold-only)")))
        self.assertFalse(pd._is_full_coverage(
            pd._parse_cells_coverage("37/38 warm-eligible (+1 cold-only)")))

    def test_positive_coverage_accounting_distinguishes_denominators(self) -> None:
        cells = _lane98_cells()
        acct = pd.coverage_accounting(cells)
        self.assertEqual(
            (acct["temurin"]["resolved"], acct["temurin"]["eligible"]),
            (6, 6))
        self.assertEqual(
            (acct["graalvm"]["resolved"], acct["graalvm"]["eligible"]),
            (5, 6))
        self.assertEqual(
            acct["graalvm"]["missing"]["not-run"],
            ["json-parse-render:default"])
        self.assertEqual(acct["temurin"]["cold_only"],
                         ["bignum-arith-show:sentinel-t22671"])


class Lane98NegativeTriad(unittest.TestCase):
    """Negative (-): degenerate inputs fail closed, never fabricate 1.0x."""

    def test_negative_degenerate_ratios_never_plot_or_crash(self) -> None:
        cells = {
            "fib:default": {"warm_ratio": 0.0},
            "tak:default": {"warm_ratio": float("nan")},
            "collatz:default": {"warm_ratio": -3.0},
            "primes:default": {"warm_ratio": "fast"},
            "bignum-arith-show:sentinel-t22671": {"cold_ratio": None},
        }
        categories, series, _ = pd.spider_category_geomeans(cells)
        self.assertNotIn("temurin", series)
        self.assertEqual(pd.svg_spider(categories, series, None), "")
        self.assertEqual(pd.svg_spider([], {}, None), "")
        acct = pd.coverage_accounting(cells)
        self.assertEqual(acct["temurin"]["resolved"], 0)
        self.assertEqual(acct["temurin"]["eligible"], 4)
        html = pd.render_coverage_accounting_html(acct, cells)
        self.assertIn("0/4", html)
        self.assertNotIn("1.0x", html.replace("1.0x parity", ""))

    def test_negative_empty_history_has_no_cohort_or_crash(self) -> None:
        status = pd.commit_cohort_status({"snapshots": []})
        self.assertEqual(status["state"], "unknown")
        self.assertEqual(pd.render_cohort_pill_html(status), "")
        self.assertEqual(pd.render_cohort_markdown_line(status), "")
        self.assertEqual(pd.coverage_accounting({})["temurin"]["eligible"], 0)


if __name__ == "__main__":
    unittest.main()
