# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 + / - / regression triad for Lane 111 (NoFib UX).

Covers the three cockpit feedback items on the perf dashboard:

* regression: the ``118`` NoFib denominator breakdown (15 imaginary +
  35 real + 8 shootout + 60 spectral), the Section 4b log-scale
  spider/radar SVG (``<polygon``, ``1x`` ring, spokes), and the
  multi-speed missing-cell legend/badges all render;
* positive (+): a synthetic multi-speed snapshot renders valid spider
  polygons for ``fast``/``norm``/``slow`` and the rendered page passes
  ``check_dashboard_js`` with 0 errors;
* negative (-): missing ``slow``/``norm`` categories or ``None``/``NaN``
  ratios never crash SVG generation and never emit ``NaN`` coordinates,
  and missing cells never fabricate a specific failure cause.
"""

from __future__ import annotations

import math
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as pd  # noqa: E402

try:
    import check_dashboard_js as js_lint  # noqa: E402
except ImportError:  # pragma: no cover - direct scripts/ execution
    import importlib.util as _ilu

    _spec = _ilu.spec_from_file_location(
        "check_dashboard_js", SCRIPTS / "check_dashboard_js.py")
    js_lint = _ilu.module_from_spec(_spec)
    sys.modules["check_dashboard_js"] = js_lint
    _spec.loader.exec_module(js_lint)


def _bench(ratio: float, native_ms: float = 100.0) -> dict:
    return {
        "category": "real",
        "ratio": ratio,
        "native_ms": native_ms,
        "jvm_ms": native_ms * ratio,
    }


def _summary(speed: str, geomean: float, passed: int = 114,
             total: int = 118, extra: dict | None = None,
             benches: dict | None = None) -> dict:
    summary = {
        "benchmarks": benches if benches is not None else {
            "real/anna": _bench(2.0),
            "spectral/banner": _bench(30.0, native_ms=400.0),
        },
        "speed": speed,
        "passed": passed,
        "total": total,
        "geomean_ratio": geomean,
        "log10_geomean_ratio": math.log10(geomean),
        "category_geomeans": {
            "imaginary": geomean * 0.8,
            "real": geomean,
            "shootout": geomean * 1.5,
            "spectral": geomean * 2.0,
        },
        "p10_ratio": geomean * 0.7,
        "p50_ratio": geomean,
        "p90_ratio": geomean * 2.5,
    }
    if extra:
        summary.update(extra)
    return summary


def _multi_speed_snapshot() -> dict:
    return {
        "id": "2026-12-01-post-lane111",
        "commit": "abc123",
        "nofib_summary": _summary("fast", 6.0),
        "nofib_norm_summary": _summary("norm", 4.0),
        "nofib_slow_summary": _summary(
            "slow", 3.0,
            benches={"real/anna": _bench(1.8)},
        ),
        "graal_nofib_summary": _summary("fast", 8.0),
        "graal_nofib_slow_summary": _summary(
            "slow", 5.0,
            benches={"real/anna": _bench(2.2)},
        ),
    }


class Lane111RegressionTriad(unittest.TestCase):
    """Regression: denominator, spider, and badges render."""

    def test_regression_denominator_breakdown_sums_to_118(self) -> None:
        counts = dict(pd.NOFIB_UPSTREAM_BREAKDOWN)
        self.assertEqual(counts.get("imaginary"), 15)
        self.assertEqual(counts.get("real"), 35)
        self.assertEqual(counts.get("shootout"), 8)
        self.assertEqual(counts.get("spectral"), 60)
        self.assertEqual(pd.NOFIB_UPSTREAM_TOTAL, 118)
        self.assertEqual(sum(counts.values()), 118)
        self.assertIn(
            "118 upstream GHC NoFib programs "
            "(15 imaginary + 35 real + 8 shootout + 60 spectral)",
            pd.NOFIB_DENOMINATOR_NOTE,
        )

    def test_regression_denominator_explained_in_sections(self) -> None:
        snaps = [_multi_speed_snapshot()]
        html_4b = pd.render_nofib_stratified_html(snaps)
        self.assertIn(pd.NOFIB_DENOMINATOR_NOTE, html_4b)
        md_4b = pd.render_nofib_stratified_markdown(snaps)
        self.assertIn("118 upstream GHC NoFib programs", md_4b)
        self.assertIn("15 imaginary + 35 real + 8 shootout + 60 spectral",
                      md_4b)
        html_4 = pd.render_nofib_unified_html(snaps)
        self.assertIn(pd.NOFIB_DENOMINATOR_NOTE, html_4)
        md_4 = pd.render_nofib_unified_markdown(snaps)
        self.assertIn("118 upstream GHC NoFib programs", md_4)
        kpi_html = pd.render_nofib_speed_kpi_html(snaps)
        self.assertIn(pd.NOFIB_DENOMINATOR_NOTE, kpi_html)
        kpi_md = pd.render_nofib_speed_kpi_markdown(snaps)
        self.assertIn("118 upstream GHC NoFib programs", kpi_md)
        page = pd.render_html({"snapshots": snaps})
        self.assertIn("NoFib denominator:", page)
        self.assertIn(pd.NOFIB_DENOMINATOR_NOTE, page)

    def test_regression_spider_diagram_renders(self) -> None:
        snaps = [_multi_speed_snapshot()]
        html = pd.render_nofib_stratified_html(snaps)
        self.assertIn("NoFib speed stratification spider", html)
        self.assertIn("<polygon", html)
        self.assertIn("1x native parity", html)
        for spoke in ("overall", "imaginary", "real", "shootout",
                      "spectral"):
            self.assertIn(f">{spoke}</text>", html)
        for ring in ("2x", "5x", "10x", "30x"):
            self.assertIn(ring, html)
        # Temurin solid + GraalVM dashed overlays share the legend.
        self.assertIn("Temurin solid, GraalVM dashed", html)
        self.assertIn("stroke-dasharray", html)
        # Existing summary KPIs/table survive underneath the spider.
        self.assertIn("Passed/Total", html)
        self.assertIn("All paired multi-speed benchmarks", html)

    def test_regression_missing_cell_legend_and_badges(self) -> None:
        snaps = [_multi_speed_snapshot()]
        html = pd.render_nofib_stratified_html(snaps)
        # One-line legend sits inside the <details>, above the table.
        details = html.split(
            "All paired multi-speed benchmarks")[1].split("</details>")[0]
        self.assertIn("Missing cells:", details)
        self.assertIn("not paired", details)
        self.assertIn("unpaired (blocked/timeout)", details)
        # spectral/banner is absent at slow: no opaque dash in any
        # R_fast / R_norm / R_slow cell, honest badge + tooltip instead.
        row = next(
            line for line in html.splitlines()
            if "spectral/banner" in line)
        self.assertIn("unpaired (blocked/timeout)", row)
        self.assertIn("title=", row)
        ratio_cells = row.split("</td>")[1:4]
        for cell in ratio_cells:
            self.assertNotIn(">—<", cell)
        md = pd.render_nofib_stratified_markdown(snaps)
        self.assertIn("Missing cells:", md)
        self.assertIn("unpaired (blocked/timeout)", md)


class Lane111PositiveTriad(unittest.TestCase):
    """Positive (+): valid spider polygons and clean dashboard JS."""

    def test_positive_spider_polygons_for_all_speeds(self) -> None:
        snap = _multi_speed_snapshot()
        temurin, graal = pd._snapshot_stratified_summaries(snap)
        svg = pd.svg_nofib_speed_spider(temurin, graal)
        # Temurin fast/norm/slow + Graal fast/slow => 5 polygons.
        self.assertGreaterEqual(svg.count("<polygon"), 5)
        for label in ("Temurin fast", "Temurin norm", "Temurin slow",
                      "GraalVM fast", "GraalVM slow"):
            self.assertIn(f"<title>{label}:", svg)
        # Exact ratios ride along in hover tooltips.
        self.assertIn("overall 6.00x", svg)
        self.assertNotIn("NaN", svg)
        import re
        for x, y in re.findall(r'cx="([^"]+)" cy="([^"]+)"', svg):
            self.assertTrue(math.isfinite(float(x)))
            self.assertTrue(math.isfinite(float(y)))

    def test_positive_rendered_page_passes_js_lint(self) -> None:
        if shutil.which("node") is None:
            self.skipTest("node binary unavailable for JS syntax check")
        snaps = [_multi_speed_snapshot()]
        page = pd.render_html({"snapshots": snaps})
        self.assertIn("<polygon", page)
        errors = js_lint.lint_html_js(page, label="lane111-stratified")
        self.assertEqual(errors, [])


class Lane111NegativeTriad(unittest.TestCase):
    """Negative (-): absent speeds and bad ratios fail closed."""

    def test_negative_missing_speeds_and_nan_never_crash(self) -> None:
        temurin = {
            "fast": {
                "geomean_ratio": 6.0,
                "category_geomeans": {"real": 5.0},
                "benchmarks": {"real/anna": _bench(2.0)},
            },
            "norm": {
                "geomean_ratio": None,
                "category_geomeans": {
                    "real": float("nan"),
                    "imaginary": float("inf"),
                    "shootout": -3.0,
                    "spectral": 0.0,
                },
                "benchmarks": {},
            },
        }
        svg = pd.svg_nofib_speed_spider(temurin, {})
        self.assertIsInstance(svg, str)
        self.assertNotIn("NaN", svg)
        self.assertNotIn("inf", svg)
        # Degenerate input (nothing valid) renders "" instead of raising.
        self.assertEqual(
            pd.svg_nofib_speed_spider(
                {"fast": {"geomean_ratio": None,
                          "category_geomeans": {},
                          "benchmarks": {}}}, {}), "")

    def test_negative_missing_reason_never_fabricates(self) -> None:
        historical = {"fast": {
            "benchmarks": {"real/anna": _bench(2.0)}},
            "slow": {"benchmarks": {"real/anna": _bench(1.8)}}}
        label, tooltip = pd._strat_missing_reason(
            "spectral/banner", "slow", historical)
        self.assertEqual(label, "unpaired (blocked/timeout)")
        self.assertIn("INV-TEST-002", tooltip)
        for specific in ("timeout", "compile-failed", "jvm-run-failed"):
            self.assertNotEqual(label, specific)
        # Speed never ingested: honest "not paired", not a failure.
        label, _ = pd._strat_missing_reason(
            "spectral/banner", "slow", {"fast": historical["fast"]})
        self.assertEqual(label, "not paired")
        # ... but a recorded cause is surfaced exactly, with tooltip.
        recorded = {"slow": {
            "benchmarks": {},
            "failures": {"spectral/banner": "compile-failed: exit 1"},
        }}
        label, tooltip = pd._strat_missing_reason(
            "spectral/banner", "slow", recorded)
        self.assertEqual(label, "compile-failed")
        self.assertIn("compile-failed", tooltip)
        recorded["slow"] = {"benchmarks": {},
                            "results": [{"benchmark": "spectral/banner",
                                         "status": "blocked: jvm-run-failed",
                                         "blocker": "jvm-run-failed:status=1"}]}
        label, _ = pd._strat_missing_reason(
            "spectral/banner", "slow", recorded)
        self.assertEqual(label, "jvm-run-failed")
        recorded["slow"] = {"benchmarks": {},
                            "statuses": {"spectral/banner":
                                         "compile-timeout after 600s"}}
        label, _ = pd._strat_missing_reason(
            "spectral/banner", "slow", recorded)
        self.assertEqual(label, "timeout")
        badge = pd._strat_missing_badge_html(label, "tooltip & <detail>")
        self.assertIn("title=", badge)
        self.assertIn("timeout", badge)


if __name__ == "__main__":
    unittest.main()
