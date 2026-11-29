#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 63 INV-QUAL-007 triad: Gantt idle-gap compression, DEP_GATED wait
connectors, and estimation-accuracy stars.

Positive (+): ``est_stars`` scoring table; first-fit past-lane packing;
all-lane idle gaps (>90 min) collapse with a hatch ``// Nh idle //``
marker while bars keep exact timestamps; DEP_GATED slices starting after
a wait gap get a dashed connector; completed bars carry inline SVG star
polygons plus tooltip/legend coverage.

Negative (-): zero/negative/missing ``est_min``/``actual_min`` scores 0
with no ``ZeroDivisionError``/``NaN``; zero idle gaps render without
markers; no U+2605 star or emoji character anywhere; no banned CSS.

Regression: rendering is deterministic; ``check_all_dashboards.py``,
``check_dashboard_js.py`` and the chrome triad stay green.
"""

from __future__ import annotations

import datetime
import importlib.util
import re
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


render = _load("render_project_dashboard")

ANCHOR = datetime.datetime(2026, 11, 29, 10, 0, tzinfo=datetime.timezone.utc)
ANCHOR_EPOCH = int(ANCHOR.timestamp())


def _rec(sid: str, tid: str, est: int, actual: int, end_offset_min: int,
         rc: str = "M") -> dict:
    """Calibration record completing ``end_offset_min`` before the anchor."""
    completed = ANCHOR_EPOCH + end_offset_min * 60
    dt = datetime.datetime.fromtimestamp(
        completed, tz=datetime.timezone.utc)
    return {"slice_id": sid, "track_id": tid, "resource_class": rc,
            "est_min": est, "actual_min": actual,
            "completed_at": dt.isoformat()}


def _past_bars(records: list[dict]) -> list[dict]:
    bars = render.collect_past_work_items(records, ANCHOR_EPOCH)
    assert bars, "synthetic records must yield past bars"
    return bars


def _svg(items: list[dict], rows: list[tuple[str, str]],
         gaps: list[tuple[int, int]] | None = None) -> str:
    for it in items:
        it["_row"] = it["lane"]
    return render._gantt_bars_svg(items, rows, ANCHOR_EPOCH, prefix="gt",
                                  lookback_min=None, gaps=gaps)


class PositiveStarsGapsAndConnectorsTest(unittest.TestCase):
    """Positive (+): scoring, dense packing, compression, connectors."""

    def test_est_stars_scoring_table(self):
        cases = {(20, 22): (3, 1.1), (22, 20): (3, 1.1),
                 (20, 24): (3, 1.2), (20, 28): (2, 1.4),
                 (20, 30): (2, 1.5), (20, 38): (1, 1.9),
                 (20, 40): (1, 2.0), (20, 41): (0, 2.05),
                 (20, 60): (0, 3.0), (60, 20): (0, 3.0)}
        for (est, actual), (stars, ratio) in cases.items():
            with self.subTest(est=est, actual=actual):
                self.assertEqual(render._est_stars(est, actual),
                                 (stars, ratio))

    def test_first_fit_packs_dense_on_lane_one(self):
        recs = [_rec(f"s{i}", "t", 10, 10, end)
                for i, end in enumerate((0, -30, -60))]
        lanes = [b["lane"] for b in _past_bars(recs)]
        self.assertEqual(lanes, ["Local-1"] * 3)
        overlap = [_rec("a", "t", 30, 30, 0), _rec("b", "t", 30, 30, -10)]
        lanes = sorted(b["lane"] for b in _past_bars(overlap))
        self.assertEqual(lanes, ["Local-1", "Local-2"])

    def test_idle_gap_detected_and_compressed_with_marker(self):
        bars = _past_bars([_rec("early", "t", 60, 60, -340),
                           _rec("late", "t", 60, 60, -40)])
        gaps = render._gantt_idle_gaps(bars)
        self.assertEqual(len(gaps), 1)
        gs, ge = gaps[0]
        self.assertGreater(ge - gs, 90)
        rows = [("Local-1", "Local-1")]
        html = _svg(bars, rows, gaps)
        self.assertIn("// 4h idle //", html)
        self.assertIn("gantt-idle", html)
        self.assertIn("gidle", html)
        self.assertIn(render._fmt_past_offset(gs),
                        html.split("Idle gap")[1].split("</title>")[0])
        self.assertIn(render._fmt_past_offset(ge),
                      html.split("Idle gap")[1].split("</title>")[0])
        plain = render._gantt_pack_layout(
            bars, rows, label_w=176,
            min_min=min(b["start_min"] for b in bars))
        packed = render._gantt_pack_layout(
            bars, rows, label_w=176,
            min_min=min(b["start_min"] for b in bars), gaps=gaps)
        late_idx = next(i for i, b in enumerate(bars) if b["id"] == "late")
        self.assertLess(packed["pos"][late_idx][0],
                        plain["pos"][late_idx][0])

    def test_dep_gated_wait_connector_drawn_dashed(self):
        past_bar = {"track_id": "up", "id": "done-slice",
                    "start_min": -200, "end_min": -140, "lane": "Local-1",
                    "state": "DONE", "priority": "DONE",
                    "resource_class": "M", "est_min": 60, "actual_min": 60,
                    "is_past": True, "window": "-3h20m -> -2h20m",
                    "title": "done-slice"}
        future_bar = {"track_id": "down", "id": "w", "state": "DEP_GATED",
                      "priority": "P0", "resource_class": "M",
                      "est_min": 30, "start_min": 100, "end_min": 130,
                      "lane": "Local-1", "is_critical": True,
                      "window": "+1h40m -> +2h10m", "title": "w"}
        edges = render._gantt_wait_edges([future_bar], [past_bar], {},
                                         {"down": ["up"]})
        self.assertEqual(len(edges), 1)
        self.assertIs(edges[0][0], past_bar)
        self.assertIs(edges[0][1], future_bar)
        combo = [future_bar, past_bar]
        for it in combo:
            it["_row"] = it["track_id"]
        layout = render._gantt_pack_layout(
            combo, [("up", "up"), ("down", "down")])
        paths = render._gantt_wait_edge_paths(edges, layout["by_obj"])
        self.assertIn("gantt-wait", paths)
        self.assertIn('stroke-dasharray="4 3"', paths)
        self.assertIn("dependency wait 240m", paths)

    def test_star_polygons_tooltip_and_legend(self):
        bars = _past_bars([_rec("bullseye", "t", 40, 44, 0)])
        bar = next(b for b in bars if b["id"] == "bullseye")
        self.assertEqual(bar["est_stars"], 3)
        self.assertEqual(bar["est_ratio"], 1.1)
        html = _svg(bars, [("Local-1", "Local-1")])
        self.assertIn('<polygon class="est-star"', html)
        self.assertIn('data-stars="3"', html)
        self.assertIn("3/3 stars", html)
        self.assertIn("Est accuracy ", render.JS)
        legend = render._est_stars_legend_svg()
        self.assertIn('<polygon class="est-star"', legend)
        self.assertNotIn("\u2605", legend)

    def test_json_carries_stars_and_exact_gap_timestamps(self):
        g = render.compute_gantt_schedule(
            [], now=ANCHOR,
            past_records=[_rec("early", "t", 60, 60, -340),
                          _rec("late", "t", 20, 22, -40)])
        for p in g["past_items"]:
            self.assertIn("est_stars", p)
            self.assertIn("est_ratio", p)
        late = next(p for p in g["past_items"] if p["id"] == "late")
        self.assertEqual((late["est_stars"], late["est_ratio"]), (3, 1.1))
        self.assertEqual(len(g["idle_gaps"]), 1)
        gap = g["idle_gaps"][0]
        early = next(p for p in g["past_items"] if p["id"] == "early")
        self.assertEqual(gap["start_min"], early["end_min"])
        self.assertEqual(gap["end_min"], late["start_min"])
        self.assertEqual(early["start_min"], -400)
        self.assertEqual(late["end_min"], -40)


class NegativeStarsGapsAndConnectorsTest(unittest.TestCase):
    """Negative (-): unscorable input, empty gaps, and hygiene fail closed."""

    def test_unscorable_estimates_yield_zero_stars(self):
        for est, actual in ((0, 5), (5, 0), (-3, 5), (5, -3), (None, 5),
                            (5, None), ("x", 5), (5, "y"), (True, 5),
                            (5, False), (float("nan"), 5),
                            (5, float("inf"))):
            with self.subTest(est=est, actual=actual):
                self.assertEqual(render._est_stars(est, actual), (0, None))

    def test_invalid_records_skipped_without_crash(self):
        recs = [{"slice_id": "zero", "track_id": "t", "resource_class": "M",
                 "est_min": 0, "actual_min": 5,
                 "completed_at": ANCHOR.isoformat()},
                {"slice_id": "bad-ts", "track_id": "t",
                 "resource_class": "M", "est_min": 5, "actual_min": 5,
                 "completed_at": "not-a-timestamp"},
                {"slice_id": "future", "track_id": "t",
                 "resource_class": "M", "est_min": 5, "actual_min": 5,
                 "completed_at": "2999-01-01T00:00:00+00:00"}]
        self.assertEqual(render.collect_past_work_items(recs, ANCHOR_EPOCH),
                         [])

    def test_zero_gaps_render_cleanly(self):
        self.assertEqual(render._gantt_idle_gaps([]), [])
        self.assertEqual(render._gantt_idle_gaps(None), [])
        single = _past_bars([_rec("only", "t", 10, 10, 0)])
        self.assertEqual(render._gantt_idle_gaps(single), [])
        self.assertEqual(render._gantt_comp(-37.5, []), -37.5)
        self.assertEqual(render._gantt_comp(-37.5, None), -37.5)
        html = _svg(single, [("Local-1", "Local-1")], [])
        self.assertNotIn("gantt-idle", html)
        self.assertNotIn("// ", html)
        tight = _past_bars([_rec("a", "t", 30, 30, -60),
                            _rec("b", "t", 30, 30, -10)])
        self.assertEqual(render._gantt_idle_gaps(tight), [])

    def test_no_star_character_emoji_or_banned_css(self):
        bars = _past_bars([_rec("bullseye", "t", 20, 22, -400),
                           _rec("late", "t", 60, 60, -40)])
        html = _svg(bars, [("Local-1", "Local-1")],
                    render._gantt_idle_gaps(bars))
        for text in (html, render.JS, render.CSS, render._est_stars_legend_svg()):
            self.assertNotIn("\u2605", text)
            self.assertIsNone(render._EMOJI_RE.search(text))
        for token in ("backdrop-filter", "linear-gradient",
                      "radial-gradient", "conic-gradient"):
            self.assertNotIn(token, html)
            self.assertNotIn(token, render.CSS)

    def test_no_connector_without_a_wait(self):
        past = [{"track_id": "up", "id": "done-slice",
                 "start_min": -200, "end_min": -140}]
        back_to_back = [{"track_id": "down", "id": "w", "state": "DEP_GATED",
                         "start_min": -140, "end_min": -110}]
        self.assertEqual(render._gantt_wait_edges(back_to_back, past, {},
                                                 {"down": ["up"]}), [])
        orphan = [{"track_id": "down", "id": "w", "state": "DEP_GATED",
                   "start_min": 100, "end_min": 130}]
        self.assertEqual(render._gantt_wait_edges(orphan, [], {}, {}), [])
        malformed: list = [{"track_id": "down"}, {"id": "w"}, "nope", None]
        self.assertEqual(render._gantt_wait_edges(malformed, past, {},
                                                 {"down": ["up"]}), [])


class RegressionStarsGapsAndConnectorsTest(unittest.TestCase):
    """Regression: determinism plus the release gate scripts."""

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

    def test_gantt_render_is_deterministic(self):
        g1 = render.compute_gantt_schedule(
            [], now=ANCHOR,
            past_records=[_rec("early", "t", 60, 60, -340),
                          _rec("late", "t", 20, 22, -40)])
        g2 = render.compute_gantt_schedule(
            [], now=ANCHOR,
            past_records=[_rec("early", "t", 60, 60, -340),
                          _rec("late", "t", 20, 22, -40)])
        self.assertEqual(g1, g2)
        ctx = {"tracks": [], "gantt": g1, "calibration": {}}
        self.assertEqual(render.render_gantt_section(ctx),
                         render.render_gantt_section(ctx))

    def test_chrome_triad_focused_classes_green(self):
        self._run_suite("tests.foundation.test_dashboard_chrome_triad",
                        "CockpitChromePositiveTest")
        self._run_suite("tests.foundation.test_dashboard_chrome_triad",
                        "CockpitChromeNegativeTest")
        self._run_suite("tests.foundation.test_project_dashboard",
                        "GanttAndCommitHoverTest")

    def test_release_gate_scripts_pass(self):
        for script in ("scripts/check_all_dashboards.py",
                       "scripts/check_dashboard_js.py"):
            with self.subTest(script=script):
                proc = subprocess.run(
                    [sys.executable, script], cwd=REPO, capture_output=True,
                    text=True, timeout=600)
                self.assertEqual(
                    proc.returncode, 0,
                    "%s failed:\n%s\n%s" % (script, proc.stdout[-2000:],
                                            proc.stderr[-2000:]))


if __name__ == "__main__":
    unittest.main()
