#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 70 INV-QUAL-007 triad: Gantt visual polish (split panes, ticks, crown).

Regression: the Gantt no longer embeds row titles inside the X-scaled
timeline SVG (separate pinned ``.gantt-labels-svg`` vs zoomable
``.gantt-timeline-svg``); no ``#F59E0B`` amber-orange stars anywhere in
star markup; the accuracy stars crown the card corner in an inline
``.gantt-star-crown`` SVG (``overflow: visible``), not flat in the body.

Positive (+): the rendered ``docs/reports/project-dashboard.html`` carries
both panes, tilted ``rotate(-30`` x-axis ticks with ``data-x`` thinning JS,
golden-yellow ``#FACC15`` / ``#FDE047`` stars with 4-point sparkle glints
along a quarter-circle arc, and zero emoji.

Negative (-): the shipped x-tick thinning JS survives extreme zoom-out
(``scale = 0.25``, NaN ``data-x``) without crashing; zero uninterpolated
``{name}`` placeholders appear in the rendered Gantt SVG.
"""

from __future__ import annotations

import importlib.util
import math
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
REPORTS = REPO / "docs" / "reports"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


render = _load("render_project_dashboard")

_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_PLACEHOLDER_RE = re.compile(r"\{[A-Za-z_][A-Za-z0-9_]*\}")


def _bars(suffix: str = ""):
    import datetime
    anchor = datetime.datetime(2026, 11, 29, 10, 0,
                               tzinfo=datetime.timezone.utc)
    epoch = int(anchor.timestamp())
    recs = [
        {"slice_id": f"wide{suffix}", "track_id": "t",
         "resource_class": "M", "est_min": 20, "actual_min": 22,
         "completed_at": (anchor - datetime.timedelta(minutes=300)
                          ).isoformat()},
        {"slice_id": f"late{suffix}", "track_id": "t",
         "resource_class": "M", "est_min": 60, "actual_min": 60,
         "completed_at": (anchor - datetime.timedelta(minutes=30)
                          ).isoformat()},
    ]
    items = render.collect_past_work_items(recs, epoch)
    assert items, "synthetic records must yield past bars"
    for it in items:
        it["_row"] = it["lane"]
    return items, epoch


def _svg():
    items, epoch = _bars()
    return render._gantt_bars_svg(items, [("Local-1", "Local-1")], epoch,
                                  prefix="gt", lookback_min=None)


def _timeline_seg(svg: str) -> str:
    i = svg.index('class="gantt-timeline-svg"')
    return svg[i:]


def _labels_seg(svg: str) -> str:
    i = svg.index('class="gantt-labels-svg"')
    j = svg.index("</svg>", i)
    return svg[i:j]


def _read_dashboard() -> str:
    return (REPORTS / "project-dashboard.html").read_text(encoding="utf-8")


class RegressionSplitPaneAndCrownTest(unittest.TestCase):
    """Regression: titles leave the scaled SVG; golden crown, no amber."""

    def test_row_titles_not_inside_scaled_timeline_svg(self):
        svg = _svg()
        labels = _labels_seg(svg)
        timeline = _timeline_seg(svg)
        self.assertIn('class="gantt-labels-svg"', svg)
        self.assertIn('class="gantt-timeline-svg"', svg)
        self.assertIn("gantt-lane-label", labels)
        self.assertNotIn("gantt-lane-label", timeline)
        # Pinned pane: fixed width, never scaled.
        self.assertIn('width="176"', labels)
        self.assertIn("flex: 0 0 176px", labels)
        # Timeline pane: X-only zoom contract.
        self.assertIn('preserveAspectRatio="none"', timeline)
        self.assertIn('class="gantt-scroll-viewport"', svg)

    def test_no_amber_orange_stars(self):
        flat = render.CSS.replace(" ", "")
        est_rules = re.findall(r"\.est-star[^{]*\{[^}]*\}", flat)
        self.assertTrue(est_rules)
        for rule in est_rules:
            self.assertNotIn("f59e0b", rule.lower())
        self.assertIn("#FACC15", render.CSS)
        self.assertIn("#CA8A04", render.CSS)
        crown = render._gantt_star_crown(
            {"calibration": {"samples": 12, "median_ratio": 0.73}}, [])
        self.assertIn("#FACC15", crown)
        self.assertIn("#FDE047", crown)
        self.assertIn("#CA8A04", crown)
        self.assertNotIn("f59e0b", crown.lower())

    def test_crown_crowns_corner_not_flat_in_body(self):
        svg = _svg()
        self.assertNotIn("gantt-star-crown", svg)
        ctx = {"tracks": [], "calibration": {"samples": 4,
                                             "median_ratio": 1.1}}
        section = render.render_gantt_section(
            {"tracks": [], "gantt": render.compute_gantt_schedule([]),
             "calibration": ctx["calibration"]})
        card_i = section.index('class="card gantt-card"')
        crown_i = section.index('class="gantt-star-crown"')
        self.assertGreater(crown_i, card_i)
        # Crown is the first element inside the card, ahead of the pills.
        self.assertLess(crown_i, section.index("hm-pills", card_i))
        flat = render.CSS.replace(" ", "")
        self.assertIn(".gantt-star-crown{position:absolute;", flat)
        self.assertIn("top:-22px", flat)
        self.assertIn("right:-22px", flat)
        self.assertIn("overflow:visible", flat)
        self.assertIn(".gantt-card{margin-top:0;position:relative;"
                      "overflow:visible;", flat)

    def test_rendered_dashboard_uses_split_panes(self):
        html = _read_dashboard()
        self.assertIn('class="gantt-labels-svg"', html)
        self.assertIn('class="gantt-timeline-svg"', html)
        self.assertIn('class="gantt-scroll-viewport"', html)
        self.assertIn('class="gantt-star-crown"', html)


class PositiveGanttPolishTest(unittest.TestCase):
    """Positive (+): tilted adaptive ticks, golden arc stars, zero emoji."""

    def test_rendered_tilted_ticks_with_data_x(self):
        html = _read_dashboard()
        self.assertIn('class="gantt-xtick"', html)
        self.assertIn('data-x="', html)
        self.assertIn("rotate(-30", html)
        self.assertIn('text-anchor="end"', html)
        m = re.search(r"<style>(.*?)</style>", html, re.DOTALL)
        self.assertIsNotNone(m)
        # Counter-scale BEFORE rotation in the shipped tick style.
        for tick in re.findall(r"<g class=\"gantt-xtick\".*?</g>", html,
                               re.DOTALL)[:3]:
            self.assertIn("scale(var(--gantt-inv-x, 1), 1)", tick)
            self.assertLess(tick.index("scale(var(--gantt-inv-x, 1), 1)"),
                            tick.index("rotate(-30"))

    def test_thinning_js_contract(self):
        js = render.JS
        self.assertIn("function ganttThinTicks()", js)
        self.assertIn("function applyScale(", js)
        self.assertIn(">=56", js)
        self.assertIn("gantt-xtick", js)
        self.assertIn("data-x", js)
        self.assertIn("isFinite", js)
        # First tick always kept; Now tick kept unless colliding; hide/show.
        self.assertIn("i===0", js)
        self.assertIn(".gantt-now", js)
        self.assertIn("display", js)

    def test_crown_quarter_circle_arc_with_sparkles(self):
        html = _read_dashboard()
        i = html.index('class="gantt-star-crown"')
        crown = html[i:html.index("</svg>", i) + len("</svg>")]
        stars = re.findall(
            r'<g class="crown-star" transform="translate\(([\d.]+) ([\d.]+)\)"',
            crown)
        self.assertEqual(len(stars), 5)
        cx, cy = render._GANTT_CROWN_CX, render._GANTT_CROWN_CY
        radii, degs = [], []
        for x_raw, y_raw in stars:
            x, y = float(x_raw), float(y_raw)
            radii.append(math.hypot(x - cx, y - cy))
            degs.append(math.degrees(math.atan2(cy - y, x - cx)))
        for r in radii:
            self.assertAlmostEqual(r, render._GANTT_CROWN_R, delta=1.5)
        self.assertAlmostEqual(degs[0], -10.0, delta=3.0)
        self.assertAlmostEqual(degs[-1], 82.0, delta=3.0)
        for earlier, later in zip(degs, degs[1:]):
            self.assertGreater(later, earlier)
        self.assertAlmostEqual(degs[-1] - degs[0], 92.0, delta=6.0)
        # Sparkle glints: 4-point polygons in pale/white with twinkle.
        glints = re.findall(r'<polygon class="gantt-sparkle"[^>]*>', crown)
        self.assertGreaterEqual(len(glints), 4)
        fills = "".join(glints)
        self.assertIn("#FEF9C3", fills)
        self.assertIn("#FFFFFF", fills)
        self.assertIn("@keyframes gantt-sparkle", render.CSS)
        self.assertIn("prefers-reduced-motion", render.CSS)
        self.assertIn("<title>Estimation accuracy", crown)

    def test_zero_emoji_zero_external(self):
        html = _read_dashboard()
        for text in (html, render.CSS, render.JS,
                     render._gantt_star_crown({"calibration": {}}, [])):
            self.assertIsNone(_EMOJI_RE.search(text))
        self.assertNotIn("http://", html)
        self.assertNotIn("https://", html.replace(
            "http://www.w3.org", "").replace("https://www.w3.org", ""))


class NegativeGanttPolishTest(unittest.TestCase):
    """Negative (-): thinning survives zoom-out; no placeholders leak."""

    def test_thinning_js_survives_extreme_zoom_out(self):
        js = render.JS
        start = js.index("function ganttThinTicks()")
        end = js.index("function ganttZoomAt")
        thin_src = js[start:end]
        start2 = js.index("function applyScale(")
        end2 = js.index("function ganttZoomAt")
        apply_src = js[start2:end2]
        harness = (
            "var ganttZoomMin=0.25,ganttZoomMax=8.0,ganttZoom=1.0;"
            "function ganttApplyZoom(){ganttThinTicks()}"
            + thin_src + apply_src +
            "function mkTick(x){return{_x:x,style:{display:''},"
            "getAttribute:function(n){return n==='data-x'?this._x:null}}}"
            "var ticks=[mkTick('0.0'),mkTick('46.0'),mkTick('92.0'),"
            "mkTick('abc'),mkTick('230.0'),mkTick('100000.0')];"
            "var nowX='92.5';"
            "var svgEl={querySelectorAll:function(s){"
            "return s==='.gantt-xtick'?ticks:[]},"
            "querySelector:function(s){"
            "return s==='.gantt-now'?{getAttribute:function(){return nowX}}:null}};"
            "var document={querySelectorAll:function(){return[svgEl]}};"
            "var failures=[];"
            "function check(c,m){if(!c)failures.push(m)}"
            "applyScale(0.25);"
            "check(ganttZoom===0.25,'zoom clamps to min 0.25, got '+ganttZoom);"
            "check(ticks[0].style.display==='','first tick visible at 0.25x');"
            "for(var i=0;i<ticks.length;i++){"
            "var d=ticks[i].style.display;"
            "check(d===''||d==='none','tick '+i+' display is \"\" or none, got '+d)}"
            "var shown=0;for(var j=0;j<ticks.length;j++){"
            "if(ticks[j].style.display==='')shown++}"
            "check(shown>=2&&shown<ticks.length,'0.25x thins ticks strictly, got '+shown);"
            "applyScale(8.0);"
            "var shown8=0;for(var k=0;k<ticks.length;k++){"
            "if(ticks[k].style.display==='')shown8++}"
            "check(shown8>=shown,'8x reveals at least as many ticks as 0.25x');"
            "applyScale(400);"
            "check(ganttZoom===8.0,'zoom clamps to max 8.0, got '+ganttZoom);"
            "applyScale('junk');"
            "check(ganttZoom===8.0,'non-numeric scale ignored');"
            "if(failures.length){console.error('FAIL:'+failures.join(';'));process.exit(1)}"
            "console.log('thin-ok first='+ticks[0].style.display"
            "+' shown025='+shown+' shown8='+shown8);"
        )
        with tempfile.NamedTemporaryFile("w", suffix=".js",
                                         delete=False) as tf:
            tf.write(harness)
            tmp = tf.name
        try:
            proc = subprocess.run(["node", tmp], capture_output=True,
                                  text=True, timeout=60)
        finally:
            try:
                Path(tmp).unlink()
            except OSError:
                pass
        self.assertEqual(proc.returncode, 0,
                         "thinning harness failed:\n%s\n%s"
                         % (proc.stdout, proc.stderr))
        self.assertIn("thin-ok", proc.stdout)

    def test_no_uninterpolated_placeholders_in_gantt_svg(self):
        svg = _svg()
        crown = render._gantt_star_crown({"calibration": {"samples": 4,
                                                         "median_ratio": 1.1}},
                                         [])
        for text in (svg, crown):
            self.assertIsNone(_PLACEHOLDER_RE.search(text),
                              _PLACEHOLDER_RE.search(text))
        html = _read_dashboard()
        gi = html.index("Estimated Completion Timeline (Gantt)")
        section = html[gi:html.index("</section>", gi)]
        self.assertIsNone(_PLACEHOLDER_RE.search(section))

    def test_regression_hover_contract_stays_green(self):
        suite = unittest.TestLoader().loadTestsFromName(
            "tests.foundation.test_project_dashboard."
            "GanttInteractiveUxV2Test")
        self.assertGreater(suite.countTestCases(), 0)
        result = unittest.TextTestRunner(verbosity=0).run(suite)
        self.assertTrue(result.wasSuccessful(),
                        "GanttInteractiveUxV2Test: %d failures, %d errors"
                        % (len(result.failures), len(result.errors)))


if __name__ == "__main__":
    unittest.main()
