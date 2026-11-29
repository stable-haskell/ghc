#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 71 INV-QUAL-007 triad: Gantt layout balance, top axis, midnight
markers, and per-bar corner star crowns.

Regression: the rendered ``docs/reports/project-dashboard.html`` has
strictly balanced ``<div>`` tags (``<div`` count == ``</div>`` count outside
``<script>`` blocks) with ``.shell.cockpit-page`` never closing before
``</footer>``; no outer 5-star ``.gantt-star-crown`` exists anywhere; no
amber-orange ``#F59E0B`` stars exist anywhere; row titles live in the pinned
``.gantt-labels-svg``, never inside the X-scaled ``.gantt-timeline-svg``.

Positive (+): every completed bar with an estimation-accuracy rating
carries its own ``.gantt-bar-crown`` -- 1-3 golden-yellow ``#FACC15`` stars
plus ``#FEF9C3``/``#FFFFFF`` sparkle glints on a quarter-circle arc hugging
the bar's top-right corner with ``scale(var(--gantt-inv-x, 1), 1)``
counter-scaling; x-axis ticks sit at the TOP (tilted ``rotate(-28``,
``data-x`` thinning); local ``00:00`` day switchovers render as dashed
``.gantt-midnight-line`` markers with header labels when the timeline spans
midnight.

Negative (-): the shipped x-tick thinning JS survives extreme zoom-out
(``0.25x``..``8.0x``, junk input) without crashing; zero uninterpolated
``{name}`` placeholders appear in the rendered Gantt SVG.
"""

from __future__ import annotations

import datetime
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

ANCHOR = datetime.datetime(2026, 11, 29, 10, 0,
                           tzinfo=datetime.timezone.utc)
ANCHOR_EPOCH = int(ANCHOR.timestamp())


def _rec(sid: str, est: int, actual: int, end_offset_min: int) -> dict:
    completed = ANCHOR_EPOCH + end_offset_min * 60
    dt = datetime.datetime.fromtimestamp(
        completed, tz=datetime.timezone.utc)
    return {"slice_id": sid, "track_id": "t", "resource_class": "M",
            "est_min": est, "actual_min": actual,
            "completed_at": dt.isoformat()}


def _past_bars(records: list[dict]) -> list[dict]:
    bars = render.collect_past_work_items(records, ANCHOR_EPOCH)
    assert bars, "synthetic records must yield past bars"
    return bars


def _svg_for(bars: list[dict], **kw) -> str:
    for it in bars:
        it["_row"] = it["lane"]
    rows = [(lane, lane) for lane in sorted({b["lane"] for b in bars})]
    return render._gantt_bars_svg(bars, rows, ANCHOR_EPOCH,
                                  prefix=kw.get("prefix", "gt"),
                                  lookback_min=None,
                                  gaps=kw.get("gaps"))


def _starred_svg() -> str:
    """Three completed bars rated 3/2/1 stars, all wide enough to crown."""
    bars = _past_bars([_rec("three", 60, 66, -460),
                       _rec("two", 60, 84, -260),
                       _rec("one", 60, 114, -60)])
    by = {b["id"]: b for b in bars}
    assert by["three"]["est_stars"] == 3, by["three"]
    assert by["two"]["est_stars"] == 2, by["two"]
    assert by["one"]["est_stars"] == 1, by["one"]
    return _svg_for(bars)


def _wide_span_svg() -> str:
    """Timeline spanning +-50h, so a local midnight always falls inside."""
    past = [{"id": "m1", "title": "Midnight past", "track_id": "t",
             "priority": "DONE", "state": "DONE", "resource_class": "M",
             "est_min": 60, "actual_min": 60, "is_past": True,
             "start_min": -2900, "end_min": -2840,
             "window": "-48h20m -> -47h20m", "lane": "Local-1",
             "is_critical": False, "deps": [], "unblocks": [],
             "source": "test"}]
    future = [{"id": "f1", "title": "Midnight future", "track_id": "t",
               "priority": "P1", "state": "READY_PARALLEL",
               "resource_class": "M", "est_min": 60,
               "start_min": 100, "end_min": 160, "is_past": False,
               "window": "+1h40m -> +2h40m", "lane": "Local-1",
               "is_critical": False, "deps": [], "unblocks": [],
               "source": "test"}]
    return _svg_for(past + future, prefix="mw")


def _timeline_seg(svg: str) -> str:
    i = svg.index('class="gantt-timeline-svg"')
    return svg[i:]


def _labels_seg(svg: str) -> str:
    i = svg.index('class="gantt-labels-svg"')
    j = svg.index("</svg>", i)
    return svg[i:j]


def _read_dashboard() -> str:
    return (REPORTS / "project-dashboard.html").read_text(encoding="utf-8")


def _strip_scripts(html: str) -> str:
    return re.sub(r"<script.*?</script>", "", html, flags=re.DOTALL)


class RegressionGanttLayoutAndCrownTest(unittest.TestCase):
    """Regression: div balance, no outer crown, no amber stars, split panes."""

    def test_html_div_tags_strictly_balanced(self):
        no_script = _strip_scripts(_read_dashboard())
        opens = len(re.findall(r"<div[\s>]", no_script))
        closes = no_script.count("</div>")
        self.assertEqual(opens, closes,
                         f"<div {opens} != </div> {closes}")

    def test_shell_never_closes_before_footer(self):
        no_script = _strip_scripts(_read_dashboard())
        seg = no_script[no_script.index('<div class="shell cockpit-page"'):
                        no_script.index("<footer")]
        depth = 0
        for m in re.finditer(r"<div[\s>]|</div>", seg):
            depth += -1 if m.group(0) == "</div>" else 1
            self.assertGreater(depth, 0, "shell closed before <footer>")
        self.assertEqual(depth, 1)

    def test_no_outer_star_crown_anywhere(self):
        html = _read_dashboard()
        self.assertNotIn("gantt-star-crown", html)
        self.assertNotIn("crown-star", html)
        section = render.render_gantt_section(
            {"tracks": [], "gantt": render.compute_gantt_schedule([]),
             "calibration": {}})
        self.assertNotIn("gantt-star-crown", section)

    def test_no_amber_orange_stars_anywhere(self):
        html = _read_dashboard()
        for poly in re.findall(r'<polygon class="est-star"[^>]*>', html):
            self.assertNotIn("f59e0b", poly.lower())
        for group in re.findall(
                r'<g class="gantt-bar-crown".*?</g>', html, re.DOTALL):
            self.assertNotIn("f59e0b", group.lower())
            self.assertNotIn("F59E0B", group)
        flat = render.CSS.replace(" ", "")
        for rule in re.findall(r"\.est-star[^{]*\{[^}]*\}", flat):
            self.assertNotIn("f59e0b", rule.lower())
        self.assertIn("#FACC15", render.CSS)
        self.assertIn("#CA8A04", render.CSS)

    def test_row_titles_not_inside_scaled_timeline_svg(self):
        svg = _starred_svg()
        labels = _labels_seg(svg)
        timeline = _timeline_seg(svg)
        self.assertIn('class="gantt-labels-svg"', svg)
        self.assertIn('class="gantt-timeline-svg"', svg)
        self.assertIn("gantt-lane-label", labels)
        self.assertNotIn("gantt-lane-label", timeline)
        self.assertIn('width="176"', labels)
        self.assertIn("flex: 0 0 176px", labels)
        self.assertIn('preserveAspectRatio="none"', timeline)
        self.assertIn('class="gantt-scroll-viewport"', svg)


class PositiveGanttCrownsAxisMidnightTest(unittest.TestCase):
    """Positive (+): per-bar crowns, top axis, midnight switchovers."""

    def test_bar_crown_helper_covers_one_two_three_stars(self):
        for count, degs in ((1, (30.0,)), (2, (-15.0, 75.0)),
                            (3, (-15.0, 30.0, 75.0))):
            crown = render._gantt_bar_crown_svg(200.0, 59.0, count, 1.1)
            self.assertIn('class="gantt-bar-crown"', crown)
            self.assertIn("translate(200.0 59.0)", crown)
            self.assertIn("scale(var(--gantt-inv-x, 1), 1)", crown)
            # CSS var() is invalid inside an SVG XML transform="..." attribute
            # (browsers drop the transform and stars vanish); it must live in
            # CSS style="..." on the inner counter-scaled group.
            self.assertNotRegex(crown, r'transform="[^"]*var\(')
            self.assertIn('class="gantt-bar-crown-inner"', crown)
            self.assertIn(f"{count}/3 stars", crown)
            stars = re.findall(r'<polygon class="est-star"[^>]*>', crown)
            self.assertEqual(len(stars), count)
            for poly in stars:
                self.assertIn("#FACC15", poly)
                self.assertIn("#CA8A04", poly)
                self.assertNotIn("f59e0b", poly.lower())
            glints = re.findall(r'<polygon class="gantt-sparkle"[^>]*>',
                                crown)
            self.assertGreaterEqual(len(glints), 1)
            self.assertLessEqual(len(glints), 2)
            fills = "".join(glints)
            self.assertIn("#FEF9C3", fills)
            self.assertIn("#FFFFFF", fills)
            offs = re.findall(r'translate\(([-\d.]+) ([-\d.]+)\)', crown)
            # First offset is the group anchor; the rest are star offsets.
            for x_raw, y_raw in offs[1:len(degs) + 1]:
                r = math.hypot(float(x_raw), float(y_raw))
                self.assertAlmostEqual(r, render._GANTT_BAR_CROWN_R,
                                       delta=0.2)
                deg = math.degrees(
                    math.atan2(-float(y_raw), float(x_raw)))
                self.assertGreaterEqual(deg, -20.0)
                self.assertLessEqual(deg, 80.0)

    def test_completed_bars_carry_corner_crowns(self):
        svg = _starred_svg()
        timeline = _timeline_seg(svg)
        bars = re.findall(
            r'<rect class="gantt-bar [^"]*" x="([\d.]+)" y="([\d.]+)" '
            r'width="([\d.]+)"[^>]*data-stars="([0-3])"', timeline)
        self.assertTrue(bars)
        crowns = re.findall(
            r'<g class="gantt-bar-crown" '
            r'transform="translate\(([-\d.]+) ([-\d.]+)\)">(.*?)</g></g>',
            timeline, re.DOTALL)
        self.assertTrue(crowns)
        for x_raw, y_raw, w_raw, stars_raw in bars:
            stars = int(stars_raw)
            if stars < 1:
                continue
            x, y, w = float(x_raw), float(y_raw), float(w_raw)
            match = [c for c in crowns
                     if abs(float(c[0]) - (x + w)) < 0.2
                     and abs(float(c[1]) - y) < 0.2]
            self.assertEqual(len(match), 1,
                             f"bar at {(x, y, w)} lacks its corner crown")
            body = match[0][2]
            self.assertEqual(body.count('class="est-star"'), stars)
            self.assertIn("#FACC15", body)
            self.assertIn("#CA8A04", body)
            self.assertNotIn("f59e0b", body.lower())
            glints = re.findall(r'class="gantt-sparkle"', body)
            self.assertGreaterEqual(len(glints), 1)
            self.assertLessEqual(len(glints), 2)
            self.assertIn(f"{stars}/3 stars", body)
        self.assertNotIn("gantt-star-crown", svg)
        self.assertIsNone(_EMOJI_RE.search(timeline))

    def test_x_axis_ticks_at_top_with_tilt_and_data_x(self):
        svg = _starred_svg()
        timeline = _timeline_seg(svg)
        pad_t = render._GANTT_PAD_T
        self.assertGreaterEqual(pad_t, 44)
        bar_ys = [float(v) for v in re.findall(
            r'<rect class="gantt-bar [^"]*" x="[\d.]+" y="([\d.]+)"',
            timeline)]
        self.assertTrue(bar_ys)
        ticks = re.findall(
            r'<g class="gantt-xtick" data-x="([\d.]+)">'
            r'<text class="gantt-axis" x="([\d.]+)" y="(\d+)" '
            r'text-anchor="start" style="([^"]*)">([^<]+)</text></g>',
            timeline)
        self.assertTrue(ticks)
        for _data_x, _tx, ty, style, label in ticks:
            self.assertLess(int(ty), min(bar_ys))
            self.assertEqual(int(ty), pad_t - 8)
            self.assertIn("scale(var(--gantt-inv-x, 1), 1)", style)
            self.assertIn("rotate(-28", style)
            self.assertLess(style.index("scale(var(--gantt-inv-x, 1), 1)"),
                            style.index("rotate(-28"))
            self.assertRegex(label, r"^(\d{2}-\d{2} )?\d{2}:00$")
        # Dynamic pixel-spacing thinning contract survives the move.
        js = render.JS
        self.assertIn("function ganttThinTicks()", js)
        self.assertIn("function applyScale(", js)
        self.assertIn("data-x", js)

    def test_midnight_switchovers_render_when_spanning_midnight(self):
        svg = _wide_span_svg()
        timeline = _timeline_seg(svg)
        marks = re.findall(
            r'<line class="gantt-midnight-line" x1="([\d.]+)" y1="([\d.]+)" '
            r'x2="([\d.]+)" y2="([\d.]+)"[^>]*stroke-dasharray="([^"]+)"',
            timeline)
        self.assertTrue(marks, "expected at least one midnight marker")
        labels = re.findall(
            r'<text class="gantt-midnight-label"[^>]*>([^<]+)</text>',
            timeline)
        self.assertEqual(len(labels), len(marks))
        for label in labels:
            self.assertIn("00:00", label)
        for x1, y1, x2, y2, dash in marks:
            self.assertEqual(x1, x2)
            self.assertEqual(dash, "4 4")
            self.assertLess(float(y1), float(y2))
        # The rendered lines sit exactly where the helper maps them with
        # the SVG's own compressed scale (read off the Now marker).
        now = re.search(
            r'class="gantt-now"[^>]*data-x0="([\d.]+)"[^>]*'
            r'data-hpx="([\d.]+)"', timeline)
        self.assertIsNotNone(now)
        x0, hpx = float(now.group(1)), float(now.group(2))
        c_min = -x0 * 60.0 / hpx
        helper = render._gantt_midnight_marks(
            ANCHOR_EPOCH, -2900, 160, None, render.IDLE_GAP_KEEP_MIN,
            c_min, hpx)
        self.assertTrue(helper)
        helper_xs = sorted(round(x, 1) for x, _ in helper)
        line_xs = sorted(round(float(x1), 1) for x1, *_ in marks)
        self.assertEqual(helper_xs, line_xs)

    def test_midnight_helper_keeps_strict_interior_and_skips_gaps(self):
        wide = render._gantt_midnight_marks(
            ANCHOR_EPOCH, -3000, 3000, None, render.IDLE_GAP_KEEP_MIN,
            render._gantt_comp(-3000.0, None, render.IDLE_GAP_KEEP_MIN),
            90.0)
        self.assertTrue(wide)
        m0 = (wide[0][0] / 90.0) * 60.0 - 3000.0
        # A midnight just outside either window edge stays excluded
        # (strict interior; +/-1min dwarfs the 0.1px x round-trip).
        edge_lo = render._gantt_midnight_marks(
            ANCHOR_EPOCH, m0 + 1.0, 3000, None, render.IDLE_GAP_KEEP_MIN,
            render._gantt_comp(-3000.0, None, render.IDLE_GAP_KEEP_MIN),
            90.0)
        self.assertNotIn(round(wide[0][0], 1),
                         [round(x, 1) for x, _ in edge_lo])
        edge_hi = render._gantt_midnight_marks(
            ANCHOR_EPOCH, -3000, m0 - 1.0, None, render.IDLE_GAP_KEEP_MIN,
            render._gantt_comp(-3000.0, None, render.IDLE_GAP_KEEP_MIN),
            90.0)
        self.assertNotIn(round(wide[0][0], 1),
                         [round(x, 1) for x, _ in edge_hi])
        # A midnight swallowed by an idle gap is skipped.
        swallowed = render._gantt_midnight_marks(
            ANCHOR_EPOCH, -3000, 3000, [(m0 - 30.0, m0 + 30.0)],
            render.IDLE_GAP_KEEP_MIN,
            render._gantt_comp(-3000.0, [(m0 - 30.0, m0 + 30.0)],
                               render.IDLE_GAP_KEEP_MIN),
            90.0)
        self.assertNotIn(round(wide[0][0], 1),
                         [round(x, 1) for x, _ in swallowed])
        self.assertEqual(render._gantt_midnight_marks(
            ANCHOR_EPOCH, 100, 100, None, render.IDLE_GAP_KEEP_MIN,
            0.0, 90.0), [])

    def test_zero_emoji_zero_external(self):
        svg = _starred_svg()
        for text in (svg, render.CSS, render.JS,
                     render._gantt_bar_crown_svg(10.0, 10.0, 3, 1.1)):
            self.assertIsNone(_EMOJI_RE.search(text))
        html = _read_dashboard()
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
        svg = _starred_svg()
        crown = render._gantt_bar_crown_svg(10.0, 20.0, 3, 1.1)
        for text in (svg, crown):
            self.assertIsNone(_PLACEHOLDER_RE.search(text),
                              _PLACEHOLDER_RE.search(text))
        html = _read_dashboard()
        gi = html.index("Estimated Completion Timeline (Gantt)")
        section = html[gi:html.index("</section>", gi)]
        self.assertIsNone(_PLACEHOLDER_RE.search(section))
        self.assertNotIn("gantt-midnight-line\" x1=\"{", section)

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
