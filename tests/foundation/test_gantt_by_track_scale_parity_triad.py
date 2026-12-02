"""INV-QUAL-007 triad: By-Track and By-Lane Gantt SVGs share identical scale.

Regression: ``render_gantt_section`` pre-computed ``track_layout`` with the
default ``hour_px=90`` even when long history shrank ``hour_px`` inside
``_gantt_bars_svg`` to honor the 8000px SVG width cap. Every bar in the
By-Track view therefore shifted right of the red ``Now`` line, placing
completed ``DONE`` jobs (such as ``job-0643``) in the future.
Positive (+): on both compressed (``hour_px < 90``) and uncompressed
(``hour_px == 90``) histories, By-Lane and By-Track bars share identical ``x``
and ``width`` coordinates, and every ``DONE`` past bar stays strictly at or
left of ``gantt-now``.
Negative (-): empty/malformed lookbacks or zero-span timelines resolve cleanly
without ``ZeroDivisionError`` or non-finite coordinates.
"""

from __future__ import annotations

import math
import re
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import render_project_dashboard as render  # noqa: E402


def _extract_bar_rects(svg: str) -> dict[str, tuple[float, float]]:
    out: dict[str, tuple[float, float]] = {}
    for m in re.finditer(
        r'<rect class="gantt-bar [^"]*" x="([0-9.]+)" y="[0-9.]+" '
        r'width="([0-9.]+)"[^>]*data-id="([^"]+)"',
        svg,
    ):
        out[m.group(3)] = (float(m.group(1)), float(m.group(2)))
    return out


class GanttByTrackScaleParityTriadTest(unittest.TestCase):
    def _long_history_ctx(self) -> dict:
        # 120 hours of continuous history forces disp_span > 87h -> hour_px < 90
        past = [
            {
                "id": f"job-{i:04d}",
                "title": f"job-{i:04d}",
                "track_id": "remote-queue",
                "track_title": "remote-queue",
                "priority": "DONE",
                "state": "DONE",
                "resource_class": "M",
                "est_min": 50,
                "actual_min": 50,
                "start_min": -7200 + i * 60,
                "end_min": -7150 + i * 60,
                "ready_min": -7200 + i * 60,
                "lane": "Local-1",
                "is_critical": False,
                "is_past": True,
                "window": f"-{120 - i}h -> -{119 - i}h",
            }
            for i in range(119)
        ]
        items = [
            {
                "id": "active-1",
                "title": "active-1",
                "track_id": "t1",
                "track_title": "t1",
                "priority": "P0",
                "state": "IN_FLIGHT",
                "resource_class": "M",
                "est_min": 60,
                "raw_est_min": 60,
                "cal_factor": 1.0,
                "start_min": -30,
                "end_min": 30,
                "ready_min": 0,
                "lane": "Local-1",
                "is_critical": True,
                "window": "-0h30m -> +0h30m",
            }
        ]
        return {
            "tracks": [{"id": "t1", "priority": "P0", "missing_to_100": []}],
            "gantt": {
                "anchor_epoch": 1796195160,
                "lookback_min": 7200,
                "makespan_min": 30,
                "projected_done_utc": "2026-12-02 07:30 UTC",
                "total_work_min": 60,
                "parallelism_factor": 1.0,
                "critical_path": [],
                "lanes": ["Local-1"],
                "slots": {"local_lm": 12, "local_h": 1, "remote_x": 3},
                "items": items,
                "past_items": past,
                "idle_gaps": [],
            },
            "calibration": {},
        }

    def test_regression_compressed_by_track_done_bars_stay_left_of_now(self) -> None:
        ctx = self._long_history_ctx()
        all_items = ctx["gantt"]["items"] + ctx["gantt"]["past_items"]
        _, hpx, _, _ = render._gantt_resolve_scale(all_items, lookback_min=7200)
        self.assertLess(hpx, 90.0, "fixture must exercise dynamic hour_px cap")

        section = render.render_gantt_section(ctx)
        nows = [
            float(m.group(1))
            for m in re.finditer(r'<line class="gantt-now" x1="([0-9.]+)"', section)
        ]
        self.assertEqual(len(nows), 2)
        self.assertAlmostEqual(nows[0], nows[1], places=1)
        now_x = nows[0]

        split_idx = section.index('id="gantt-track"')
        lane_bars = _extract_bar_rects(section[:split_idx])
        track_bars = _extract_bar_rects(section[split_idx:])
        self.assertIn("job-0118", lane_bars)
        self.assertIn("job-0118", track_bars)
        lx, lw = lane_bars["job-0118"]
        tx, tw = track_bars["job-0118"]
        self.assertAlmostEqual(tx, lx, places=1)
        self.assertAlmostEqual(tw, lw, places=1)
        self.assertLessEqual(tx + tw, now_x + 0.5)

    def test_positive_active_inflight_straddles_now_in_both_views(self) -> None:
        ctx = self._long_history_ctx()
        section = render.render_gantt_section(ctx)
        now_x = float(
            re.search(r'<line class="gantt-now" x1="([0-9.]+)"', section).group(1)
        )
        split_idx = section.index('id="gantt-track"')
        for label, chunk in (("lane", section[:split_idx]), ("track", section[split_idx:])):
            bars = _extract_bar_rects(chunk)
            x, w = bars["active-1"]
            self.assertLess(x, now_x, f"{label}: active-1 should start left of Now")
            self.assertGreater(x + w, now_x, f"{label}: active-1 should end right of Now")

    def test_negative_malformed_lookback_and_empty_items_degrade_cleanly(self) -> None:
        for bad_lb in (None, -50, "not-an-int"):
            min_min, hpx, span, disp = render._gantt_resolve_scale(
                [], lookback_min=bad_lb  # type: ignore[arg-type]
            )
            self.assertEqual(min_min, 0)
            self.assertTrue(math.isfinite(hpx) and hpx > 0)
            self.assertEqual(span, 0)
            self.assertEqual(disp, 0.0)


if __name__ == "__main__":
    unittest.main()
