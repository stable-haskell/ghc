#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 74 INV-QUAL-007 triad: Executive KPI sparklines + Ecosystem Readiness.

Regression: the ``INV-QUAL-001 Island Consolidation`` card no longer appears
in the top Executive KPI Strip HTML, while ``qual-consolidation`` remains a
regular track in the 26-track table (and ``ctx["consolidation"]`` /
``collect_consolidation`` keep working for JSON consumers).

Positive (+): the rendered Executive KPI Strip contains inline SVG
sparklines (``<svg class="spark">``, theme-aware ``currentColor`` stroke,
endpoint dot, ``<title>`` hover summary) in ``JVM Warm Geomean``,
``Upstream GHC 9.14 Testsuite``, ``Flag Sprawl``, ``Roadmap Closure`` AND
``Ecosystem Readiness`` (with real Stackage + Flagship counts), and
``render_project_dashboard.py --check`` passes deterministically.

Negative (-): sparkline helpers handle empty ``[]``, 1-point ``[50.0]``,
constant ``[42.0, 42.0, 42.0]``, and ``NaN``/non-finite inputs cleanly
without crashing or emitting ``NaN`` in SVG ``points="..."``.
"""

from __future__ import annotations

import importlib.util
import math
import re
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


render = _load("render_project_dashboard")

KPI_LABELS = (
    "JVM Warm Geomean (Temurin 25)",
    "Upstream GHC 9.14 Testsuite",
    "Ecosystem Readiness",
    "Flag Sprawl and Roadmap Closure",
    "Live Fleet and 24h Velocity",
)


def _strip_section(html_text: str) -> str:
    start = html_text.find("Executive KPI Strip")
    if start < 0:
        return ""
    end = html_text.find("</section>", start)
    if end < 0:
        return html_text[start:]
    return html_text[start:end]


class KpiStripRegressionTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ctx = render.build_context(REPO, probe=False)
        cls.html = render.render_html(cls.ctx)
        cls.strip = _strip_section(cls.html)
        cls.kpi = render.render_kpi_strip(cls.ctx)

    def test_island_card_gone_from_executive_strip(self):
        self.assertIn("Executive KPI Strip", self.html)
        self.assertNotIn("INV-QUAL-001 Island Consolidation", self.strip)
        self.assertNotIn("INV-QUAL-001 Island Consolidation", self.kpi)
        self.assertNotIn("INV-QUAL-001", self.strip)

    def test_qual_consolidation_track_survives(self):
        ids = [t.get("id") for t in self.ctx["tracks"]]
        self.assertIn("qual-consolidation", ids)
        self.assertIn("qual-consolidation", self.html)

    def test_consolidation_signal_kept_for_json_consumers(self):
        self.assertEqual(render.collect_consolidation(REPO),
                         render.collect_islands(REPO))
        self.assertIn("consolidation", self.ctx)
        self.assertEqual(self.ctx["consolidation"], self.ctx["islands"])
        snapshot = render.render_snapshot(self.ctx)
        self.assertIn("consolidation", snapshot)
        self.assertEqual(snapshot["consolidation"], snapshot["islands"])


class KpiSparklinePositiveTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ctx = render.build_context(REPO, probe=False)
        cls.kpi = render.render_kpi_strip(cls.ctx)

    def test_all_five_cards_present(self):
        for label in KPI_LABELS:
            self.assertIn(label, self.kpi)

    def test_every_card_has_theme_aware_sparkline(self):
        sparks = re.findall(r'<svg class="spark[^"]*"', self.kpi)
        self.assertGreaterEqual(len(sparks), 5)
        self.assertIn('<svg class="spark', self.kpi)
        self.assertIn("currentColor", self.kpi)
        self.assertIn("<title>", self.kpi)
        # Crisp endpoint dot on every sparkline.
        dots = re.findall(r"<circle [^>]*r=\"2\"", self.kpi)
        self.assertGreaterEqual(len(dots), 5)
        for label in ("warm geomean log10 trend",
                      "testsuite pass rate trend",
                      "flag sprawl trend",
                      "roadmap closure trend",
                      "ecosystem readiness trend"):
            self.assertIn(label, self.kpi)

    def test_testsuite_spark_has_history_and_honest_title(self):
        series = self.ctx["pixel_series"]
        self.assertGreaterEqual(series["points"], 4)
        self.assertIn("PASS/executed-tests per run", self.kpi)
        self.assertIn("timestamped runs", self.kpi)

    def test_flag_and_roadmap_sparks_have_history(self):
        self.assertGreaterEqual(self.ctx["flag_series"]["points"], 2)
        self.assertGreaterEqual(self.ctx["todo_series"]["points"], 2)
        self.assertIn("sampled commits", self.kpi)

    def test_ecosystem_card_has_real_counts_and_links(self):
        eco = self.ctx["ecosystem"]
        self.assertGreater(eco["stackage_total"], 0)
        self.assertGreater(eco["flagship_total"], 0)
        self.assertIn(f"{eco['stackage_passing']}/{eco['stackage_total']} pkgs",
                      self.kpi)
        self.assertIn(f"{eco['flagship_passing']}/{eco['flagship_total']} apps",
                      self.kpi)
        self.assertIn('href="stackage-dashboard.html"', self.kpi)
        self.assertIn('href="flagship-dashboard.html"', self.kpi)

    def test_strip_renders_deterministically(self):
        self.assertEqual(render.render_kpi_strip(self.ctx),
                         render.render_kpi_strip(self.ctx))

    def test_check_passes(self):
        rc = render.main(["--repo-root", str(REPO), "--check"])
        self.assertEqual(rc, 0)


class KpiSparklineNegativeTest(unittest.TestCase):
    def _assert_clean_svg(self, svg: str):
        self.assertIn('<svg class="spark', svg)
        self.assertIn("<title>", svg)
        low = svg.lower()
        self.assertNotIn("nan", low)
        self.assertNotIn("inf", low.replace("info", " "))
        match = re.search(r'points="([^"]*)"', svg)
        if match:
            pts = match.group(1)
            for token in pts.split():
                for coord in token.split(","):
                    self.assertTrue(math.isfinite(float(coord)), token)

    def test_empty_series_renders_titled_placeholder(self):
        svg = render.kpi_spark([], "empty probe", direction="up",
                               label="probe")
        self._assert_clean_svg(svg)
        self.assertNotIn("<polyline", svg)
        self.assertIn("(no data)", svg)

    def test_single_point_series(self):
        self._assert_clean_svg(render.kpi_spark([50.0], "one", label="probe"))

    def test_constant_series_is_flat_not_nan(self):
        svg = render.kpi_spark([42.0, 42.0, 42.0], "flat", label="probe")
        self._assert_clean_svg(svg)
        ys = [p.split(",")[1] for p in
              re.search(r'points="([^"]*)"', svg).group(1).split()]  # type: ignore[union-attr]
        self.assertEqual(len(set(ys)), 1)

    def test_nan_and_non_finite_inputs_filtered(self):
        for bad in ([float("nan"), float("inf"), float("-inf")],
                    ["x", None, object()],
                    float("nan")):
            svg = render.kpi_spark(bad, "hostile", direction="down",
                                   label="probe")
            self._assert_clean_svg(svg)

    def test_sanitize_drops_garbage(self):
        self.assertEqual(render._sanitize_kpi_values([]), [])
        self.assertEqual(render._sanitize_kpi_values([50.0]), [50.0])
        self.assertEqual(
            render._sanitize_kpi_values(
                [float("nan"), "x", None, 10, float("inf")]), [10.0])
        self.assertEqual(render._sanitize_kpi_values("not-a-list"), [])

    def test_strip_survives_missing_series_keys(self):
        minimal = {
            "perf": {"warm_geomean": None, "paired_cells": 0, "lt1": 0,
                     "lt2": 0, "series": [], "snapshot_id": None},
            "pixel": {"stock_pass": 0, "jvm_pass": 0, "jvm_fail": 0,
                      "jvm_blocked": 0, "jvm_skipped": 0, "total": 0,
                      "parity_pct": None},
            "todo": {"done": 0, "total": 0, "pct": None},
            "flags": {"keep": 0, "retire": 0, "total": 0},
            "commits": {"commits_24h": 0}, "worktrees": [],
            "remotes": {"hosts": []},
        }
        html = render.render_kpi_strip(minimal)
        for label in KPI_LABELS:
            self.assertIn(label, html)
        self.assertNotIn("nan", html.lower())


if __name__ == "__main__":
    unittest.main()
