#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 86 triad: unified NoFib input-size/time scaling graph.

- Regression: ``render_nofib_scaling_html`` renders ONE default-visible
  ``<svg>`` (not 3+ stacked visible SVGs), and ``LLVM BC``, ``WasmGC``
  and ``CLR`` are explicitly represented in the legend (plotted when
  canonical data exists, otherwise as ``(no canonical NoFib yet)``).
- Positive (+): synthetic canonical ``llvm_nofib_summary`` /
  ``wasmgc_nofib_summary`` / ``clr_nofib_summary`` light up all 5
  polylines with ``N/M`` opacity weighting and valid ``<title>``
  tooltips.
- Negative (-): empty/missing ``scaling_data`` or ``0/0`` coverage
  degrades cleanly with no division-by-zero or crashes.
"""

from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

from scripts.perf_nofib_scaling import (  # noqa: E402
    UNIFIED_INFO,
    UNIFIED_KEYS,
    _coverage_opacity,
    _unified_tier_stats,
    render_nofib_scaling_html,
)


def _flat_summary(geomean, passed, total, speed="fast",
                  p50=None, p90=None):
    summary = {"geomean_ratio": geomean, "passed": passed,
               "total": total, "speed": speed}
    if p50 is not None:
        summary["p50_ratio"] = p50
    if p90 is not None:
        summary["p90_ratio"] = p90
    return summary


def _tiered_summary(fast, norm, slow):
    """Per-tier nested canonical summary ``{tier: flat}``."""
    return {
        "fast": _flat_summary(*fast, speed="fast"),
        "norm": _flat_summary(*norm, speed="norm"),
        "slow": _flat_summary(*slow, speed="slow"),
    }


def _full_snapshot():
    """Snapshot with all 5 backends carrying canonical tier data."""
    return {
        "id": "synthetic-unified-triadi",
        "nofib_summary": _flat_summary(18.5, 112, 118, "fast",
                                       p50=22.1, p90=32.9),
        "nofib_norm_summary": _flat_summary(9.8, 110, 118, "norm",
                                            p50=12.3, p90=19.1),
        "nofib_slow_summary": _flat_summary(6.4, 108, 118, "slow",
                                            p50=8.1, p90=13.7),
        "graal_nofib_summary": _flat_summary(21.2, 112, 118, "fast",
                                             p50=25.0, p90=38.4),
        "graal_nofib_norm_summary": _flat_summary(12.2, 110, 118, "norm",
                                                  p50=15.9, p90=24.9),
        "graal_nofib_slow_summary": _flat_summary(7.9, 109, 118, "slow",
                                                  p50=10.2, p90=16.8),
        # Short canonical aliases for the non-JVM backends.
        "llvm_nofib_summary": _tiered_summary(
            (3.1, 12, 12), (2.4, 12, 12), (1.9, 11, 12)),
        "wasmgc_nofib_summary": _tiered_summary(
            (5.6, 12, 12), (4.2, 12, 12), (3.3, 10, 12)),
        "clr_nofib_summary": _tiered_summary(
            (4.4, 12, 12), (3.6, 12, 12), (2.8, 12, 12)),
    }


def _geomean_view(html):
    """HTML of the default-visible geomean view only."""
    match = re.search(
        r'<div data-nofib-view="geomean">(.*?)</div>\s*'
        r'<div data-nofib-view="programs"',
        html, re.DOTALL)
    assert match is not None, "geomean view container missing"
    return match.group(1)


class UnifiedGraphRegressionTest(unittest.TestCase):
    def test_single_default_visible_svg(self):
        html = render_nofib_scaling_html(_full_snapshot(), {})
        self.assertIn('<section id="nofib-scaling">', html)
        self.assertEqual(html.count("<svg"), 2,
                         "expected unified + (hidden) per-program SVGs only")
        geomean = _geomean_view(html)
        self.assertIn("<svg", geomean)
        self.assertIn('viewBox="0 0 980 340"', geomean)
        programs = html.split('data-nofib-view="programs"')[1]
        self.assertIn('style="display:none"', programs.split("<svg")[0])

    def test_all_backends_represented_in_legend(self):
        live = render_nofib_scaling_html(_full_snapshot(), {})
        for label in ("Temurin 25", "GraalVM 25", "LLVM BC", "WasmGC",
                      "CLR .NET 10"):
            self.assertIn(label, live)
        self.assertNotIn("no canonical NoFib yet", live)
        # Without non-JVM canonical data the backends stay visible
        # as muted badges explaining why they are not plotted.
        sparse = render_nofib_scaling_html(
            {"nofib_summary": _flat_summary(18.5, 112, 118, "fast")}, {})
        for badge in ("LLVM BC (no canonical NoFib yet)",
                      "WasmGC (no canonical NoFib yet)",
                      "CLR .NET 10 (no canonical NoFib yet)"):
            self.assertIn(badge, sparse)

    def test_view_toggle_buttons(self):
        html = render_nofib_scaling_html(_full_snapshot(), {})
        self.assertIn('data-nofib-view-btn="geomean"', html)
        self.assertIn('data-nofib-view-btn="programs"', html)
        self.assertIn("Geomean Scaling", html)
        self.assertIn("Per-Program", html)


class UnifiedGraphPositiveTest(unittest.TestCase):
    def test_all_five_polylines_render(self):
        html = render_nofib_scaling_html(_full_snapshot(), {})
        geomean = _geomean_view(html)
        for backend in UNIFIED_KEYS:
            group = re.search(
                r'<g data-backend="%s".*?</g>' % backend, geomean,
                re.DOTALL)
            self.assertIsNotNone(group, f"missing series {backend}")
            body = group.group(0)
            info = UNIFIED_INFO[backend]
            self.assertIn(f'data-family="{info["family"]}"', body)
            self.assertEqual(body.count("<circle"), 3,
                             f"{backend} should plot fast/norm/slow")
            # Two consecutive-tier segments per full polyline.
            self.assertEqual(body.count("<line"), 2,
                             f"{backend} should connect fast->norm->slow")

    def test_opacity_weighting_and_tooltips(self):
        snapshot = _full_snapshot()
        html = render_nofib_scaling_html(snapshot, {})
        geomean = _geomean_view(html)
        # Temurin fast is 112/118: 0.15 + 0.85 * (112/118).
        expected = _coverage_opacity(112, 118)
        self.assertIn(f'fill-opacity="{expected:.2f}"', geomean)
        # Full-coverage LLVM fast tier renders at full opacity.
        self.assertIn('fill-opacity="1.00"', geomean)
        titles = re.findall(r"<title>(.*?)</title>", geomean)
        self.assertGreaterEqual(len(titles), 15)
        for title in titles:
            self.assertIn("geomean", title)
            self.assertRegex(title, r"\(\d+/\d+\)")
        # Median/p90 ride along when the summary carries them.
        self.assertTrue(any("median" in t and "p90" in t for t in titles))

    def test_tier_stats_cover_all_backends(self):
        stats = _unified_tier_stats(_full_snapshot(), {})
        self.assertEqual(set(stats), set(UNIFIED_KEYS))
        for backend, per_tier in stats.items():
            self.assertEqual(set(per_tier), {"fast", "norm", "slow"},
                             backend)


class UnifiedGraphNegativeTest(unittest.TestCase):
    def test_empty_inputs_degrade_cleanly(self):
        for snapshot, scaling in [({}, {}), (None, None),
                                  ({"id": "x"}, {"programs": []}),
                                  ({}, {"cells": {}, "programs": []})]:
            html = render_nofib_scaling_html(snapshot, scaling)
            self.assertIn('<section id="nofib-scaling">', html)
            self.assertIn("<svg", html)
            self.assertIn("LLVM BC (no canonical NoFib yet)", html)

    def test_zero_coverage_never_plots_or_crashes(self):
        snapshot = {
            "nofib_summary": {"geomean_ratio": 5.0, "passed": 0,
                              "total": 0, "speed": "fast"},
            "graal_nofib_norm_summary": {"geomean_ratio": 0.0,
                                         "passed": 10, "total": 118,
                                         "speed": "norm"},
            "llvm_nofib_summary": {"geomean_ratio": float("inf"),
                                   "passed": 12, "total": 12},
            "wasmgc_nofib_summary": {"geomean_ratio": -3.0,
                                     "passed": 12, "total": 12},
            "clr_nofib_summary": {"geomean_ratio": 4.0, "passed": 5,
                                  "total": 0, "speed": "fast"},
        }
        stats = _unified_tier_stats(snapshot, {})
        self.assertEqual(stats, {})
        html = render_nofib_scaling_html(snapshot, {})
        self.assertIn("No canonical NoFib data yet", html)

    def test_malformed_cells_degrade_cleanly(self):
        scaling = {
            "programs": ["tak", 42, None],
            "cells": {"tak": {"fast": {"jvm_temurin": {"ratio": "bad"}}}},
        }
        html = render_nofib_scaling_html(_full_snapshot(), scaling)
        self.assertIn("<svg", html)


if __name__ == "__main__":
    unittest.main()
