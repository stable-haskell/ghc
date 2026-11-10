# SPDX-License-Identifier: Apache-2.0
"""Tests for scripts/perf_dashboard.py: log-scale perf dashboard.

Positive (+): Markdown baseline parsing, log-scale mapping, geometric
means/speedups, nofib ingestion (only byte-identical passes), rendering.
Negative (-): zero/negative runtimes, n/a/unresolved cells, oracle-failed
or blocked benchmarks excluded without math-domain/zero-division errors;
corrupt history raises clear errors.
"""
from __future__ import annotations

import json
import math
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash

BASELINE_MD = ROOT / "lode" / "BENCHMARK-BASELINE-RESULTS-2026-11.md"
NOFIB_JSON = ROOT / "docs" / "reports" / "nofib-baseline.json"


def _two_snapshot_history() -> dict:
    old_cells = {
        "collatz:default": {
            "native_warm_ms": 3.120,
            "jvm_warm_ms": 27.522,
            "warm_ratio": 9.10,
            "log10_warm_ratio": math.log10(9.10),
            "native_cold_ms": 267.661,
            "jvm_cold_ms": None,
            "cold_ratio": None,
        },
        "fib:default": {
            "native_warm_ms": 0.723,
            "jvm_warm_ms": 17.629,
            "warm_ratio": 25.34,
            "log10_warm_ratio": math.log10(25.34),
            "native_cold_ms": 36.525,
            "jvm_cold_ms": 3233.021,
            "cold_ratio": 35.22,
        },
    }
    new_cells = {
        "collatz:default": {
            "native_warm_ms": 3.100,
            "jvm_warm_ms": 15.500,
            "warm_ratio": 5.00,
            "log10_warm_ratio": math.log10(5.00),
            "native_cold_ms": 260.0,
            "jvm_cold_ms": 2600.0,
            "cold_ratio": 10.00,
        },
        "fib:default": {
            "native_warm_ms": 0.720,
            "jvm_warm_ms": 14.400,
            "warm_ratio": 20.00,
            "log10_warm_ratio": math.log10(20.00),
            "native_cold_ms": 36.0,
            "jvm_cold_ms": 3600.0,
            "cold_ratio": 100.00,
        },
    }

    def summary(cells: dict) -> dict:
        warm = [v["warm_ratio"] for v in cells.values()]
        cold = [v["cold_ratio"] for v in cells.values() if v["cold_ratio"]]
        return {
            "paired_cells": len(warm),
            "geomean_warm_ratio": dash.safe_geomean(warm),
            "log10_geomean_warm_ratio": math.log10(dash.safe_geomean(warm)),
            "median_warm_ratio": dash.quantile(sorted(warm), 0.5),
            "min_warm_ratio": min(warm),
            "max_warm_ratio": max(warm),
            "geomean_cold_ratio": dash.safe_geomean(cold),
            "log10_geomean_cold_ratio": (
                math.log10(dash.safe_geomean(cold)) if cold else None
            ),
            "median_cold_ratio": dash.quantile(sorted(cold), 0.5) if cold else None,
            "min_cold_ratio": min(cold) if cold else None,
            "max_cold_ratio": max(cold) if cold else None,
            "paired_cold_cells": len(cold),
        }

    return {
        "schema_version": 1,
        "scale": "log10",
        "snapshots": [
            {
                "id": "2026-11-09-pre-wave1",
                "timestamp": "2026-11-09T00:00:00Z",
                "commit": "d860ad7db",
                "label": "pre",
                "method": {},
                "suite_summary": summary(old_cells),
                "tier_geomeans": {"warm": {}, "cold": {}},
                "cells": old_cells,
            },
            {
                "id": "2026-11-10-post-wave2",
                "timestamp": "2026-11-10T00:00:00Z",
                "commit": "000ccf3c7",
                "label": "post",
                "method": {},
                "suite_summary": summary(new_cells),
                "tier_geomeans": {"warm": {}, "cold": {}},
                "cells": new_cells,
            },
        ],
    }


class ParseBaselineMdTests(unittest.TestCase):
    def test_warm_and_cold_paired_counts(self) -> None:
        parsed = dash.parse_baseline_md(BASELINE_MD)
        self.assertEqual(len(parsed["warm"]), 33)
        self.assertEqual(len(parsed["cold"]), 32)

    def test_exact_medians_and_ratios(self) -> None:
        parsed = dash.parse_baseline_md(BASELINE_MD)
        collatz = parsed["warm"]["collatz:default"]
        self.assertAlmostEqual(collatz["native_ms"], 3.120)
        self.assertAlmostEqual(collatz["jvm_ms"], 27.522)
        self.assertAlmostEqual(collatz["ratio"], 9.10)
        thread_enum = parsed["warm"]["thread-enumerate:default"]
        self.assertAlmostEqual(thread_enum["ratio"], 861.72)
        sentinel_cold = parsed["cold"]["bignum-arith-show:sentinel-t22671"]
        self.assertAlmostEqual(sentinel_cold["ratio"], 12.79)

    def test_unpaired_cells_excluded(self) -> None:
        parsed = dash.parse_baseline_md(BASELINE_MD)
        self.assertNotIn("bignum-arith-show:sentinel-t22671", parsed["warm"])
        self.assertNotIn("mvar-pingpong:default", parsed["warm"])
        self.assertNotIn("thread-ring:default", parsed["warm"])
        self.assertNotIn("mvar-pingpong:default", parsed["cold"])


class LogScaleMappingTests(unittest.TestCase):
    def test_log10_anchor_points(self) -> None:
        self.assertAlmostEqual(math.log10(1.0), 0.0)
        self.assertAlmostEqual(math.log10(10.0), 1.0)
        self.assertAlmostEqual(math.log10(100.0), 2.0)

    def test_svg_x_monotonic(self) -> None:
        xs = [dash._svg_log_x(r, 0.0, 600.0) for r in (1.0, 2.0, 5.0, 10.0, 100.0, 1000.0)]
        self.assertEqual(xs, sorted(xs))
        self.assertAlmostEqual(xs[0], 0.0)
        self.assertAlmostEqual(xs[-1], 600.0)

    def test_tick_sets_cover_decades(self) -> None:
        for tick in (1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0, 500.0, 1000.0):
            self.assertIn(tick, dash.LOG_TICKS_MD)
        for tick in (25.0, 250.0):
            self.assertIn(tick, dash.LOG_TICKS_HTML)


class GeomeanSpeedupTests(unittest.TestCase):
    def test_geomean_basic(self) -> None:
        self.assertAlmostEqual(dash.geomean([10.0, 100.0]), math.sqrt(1000.0))
        self.assertAlmostEqual(dash.geomean([5.0]), 5.0)

    def test_geomean_rejects_empty_and_nonpositive(self) -> None:
        with self.assertRaises(ValueError):
            dash.geomean([])
        with self.assertRaises(ValueError):
            dash.geomean([10.0, 0.0])
        with self.assertRaises(ValueError):
            dash.geomean([10.0, -3.0])

    def test_comparison_rows_speedup_and_log_delta(self) -> None:
        old = {"c:default": {"warm_ratio": 40.0, "native_warm_ms": 1.0, "jvm_warm_ms": 40.0}}
        new = {"c:default": {"warm_ratio": 10.0, "native_warm_ms": 1.0, "jvm_warm_ms": 10.0}}
        (row,) = dash.comparison_rows(old, new)
        self.assertAlmostEqual(row["speedup"], 4.0)
        self.assertAlmostEqual(row["log10_delta"], math.log10(10.0) - math.log10(40.0))

    def test_snapshot_geomean_consistent_with_log10(self) -> None:
        snap = dash.make_snapshot(
            snapshot_id="x",
            timestamp="2026-11-10T00:00:00Z",
            commit="abc",
            label="x",
            warm={"a:v": {"native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0}},
            cold={},
            tier_map={},
        )
        summary = snap["suite_summary"]
        self.assertAlmostEqual(summary["geomean_warm_ratio"], 10.0)
        self.assertAlmostEqual(summary["log10_geomean_warm_ratio"], 1.0)
        self.assertEqual(summary["paired_cells"], 1)


class NofibIngestTests(unittest.TestCase):
    def test_real_nofib_only_ok_averaged(self) -> None:
        data = json.loads(NOFIB_JSON.read_text(encoding="utf-8"))
        snap: dict = {
            "id": "t",
            "timestamp": "t",
            "commit": "c",
            "label": "t",
            "suite_summary": {},
            "cells": {},
        }
        dash.attach_nofib(snap, data)
        nofib = snap["nofib_summary"]
        self.assertEqual(nofib["passed"], 101)
        self.assertEqual(nofib["total"], 118)
        self.assertSetEqual(
            set(nofib["category_geomeans"]), {"imaginary", "spectral", "shootout", "real"}
        )
        # Independent recomputation over ok entries only.
        ratios = [
            float(e["ratio_jvm_native"])
            for e in data["results"]
            if e.get("status") == "ok (byte-identical)" and e.get("ok") is True
        ]
        self.assertEqual(len(ratios), 101)
        self.assertAlmostEqual(nofib["geomean_ratio"], dash.geomean(ratios))
        self.assertAlmostEqual(
            nofib["log10_geomean_ratio"], math.log10(dash.geomean(ratios))
        )

    def test_blocked_and_failed_never_averaged(self) -> None:
        data = {
            "results": [
                {"benchmark": "good", "category": "imaginary", "ok": True,
                 "status": "ok (byte-identical)", "ratio_jvm_native": 10.0},
                {"benchmark": "bad-run", "category": "imaginary", "ok": False,
                 "status": "blocked: jvm-run-failed", "ratio_jvm_native": 100000.0},
                {"benchmark": "bad-compile", "category": "real", "ok": False,
                 "status": "blocked: compile-failed", "ratio_jvm_native": 0.001},
                {"benchmark": "oracle-flip", "category": "real", "ok": False,
                 "status": "mismatch", "ratio_jvm_native": 0.001},
            ]
        }
        snap: dict = {
            "id": "t",
            "timestamp": "t",
            "commit": "c",
            "label": "t",
            "suite_summary": {},
            "cells": {},
        }
        dash.attach_nofib(snap, data)
        nofib = snap["nofib_summary"]
        self.assertEqual(nofib["passed"], 1)
        self.assertEqual(nofib["total"], 4)
        self.assertAlmostEqual(nofib["geomean_ratio"], 10.0)


class NegativeBenchIngestTests(unittest.TestCase):
    def _cell(self, **overrides) -> dict:
        entry = {
            "benchmark": "fib",
            "variant": "default",
            "mode": "warm-jit",
            "runtime": "temurin",
            "opt_level": "O1",
            "blocks": 2,
            "native_blocks": 2,
            "jvm_blocks": 2,
            "native_mean_ns": 723000.0,
            "jvm_mean_ns": 17629000.0,
            "ratio": 25.34,
            "classification": "regression",
        }
        entry.update(overrides)
        return entry

    def test_zero_negative_runtimes_excluded_without_errors(self) -> None:
        cells = [
            self._cell(),
            self._cell(benchmark="zero", native_mean_ns=0.0, ratio=5.0),
            self._cell(benchmark="neg", jvm_mean_ns=-1.0, ratio=5.0),
            self._cell(benchmark="zeroratio", ratio=0.0),
            self._cell(benchmark="negblocks", blocks=1, native_blocks=1, ratio=9.0),
            self._cell(benchmark="unres", classification="unresolved", ratio=None,
                        note="unpaired: jvm side has <2 blocks"),
        ]
        merged = dash.bench_cells_to_map(cells)
        self.assertIn("fib:default", merged)
        for excluded in ("zero:", "neg:", "zeroratio:", "negblocks:", "unres:"):
            self.assertFalse(
                any(key.startswith(excluded) for key in merged),
                f"{excluded} must be excluded",
            )

    def test_parse_opt_float_rejects_garbage(self) -> None:
        for token in ("n/a", "unresolved", "", "—", "-", "0", "-3.5", "abc", None):
            self.assertIsNone(dash.parse_opt_float(token))


class CorruptHistoryTests(unittest.TestCase):
    def _write(self, tmp: Path, payload: object) -> Path:
        target = tmp / "perf-history.json"
        if isinstance(payload, str):
            target.write_text(payload, encoding="utf-8")
        else:
            target.write_text(json.dumps(payload), encoding="utf-8")
        return target

    def test_missing_fields_raise_clear_errors(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            bad_versions = [
                {"schema_version": 2, "scale": "log10", "snapshots": []},
                {"schema_version": 1, "scale": "linear", "snapshots": []},
                {"schema_version": 1, "scale": "log10", "snapshots": {}},
                {"schema_version": 1, "scale": "log10",
                 "snapshots": [{"id": "x"}]},
                {"schema_version": 1, "scale": "log10",
                 "snapshots": [{"id": "x", "timestamp": "t", "commit": "c",
                                "label": "l", "suite_summary": {},
                                "cells": []}]},
            ]
            for payload in bad_versions:
                with self.assertRaises(ValueError, msg=repr(payload)):
                    dash.load_history(self._write(tmp_path, payload))
            with self.assertRaises(ValueError):
                dash.load_history(self._write(tmp_path, "{not json"))

    def test_absent_history_loads_empty(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history = dash.load_history(Path(tmp) / "missing.json")
            self.assertEqual(history["snapshots"], [])
            self.assertEqual(history["schema_version"], 1)


class RenderTests(unittest.TestCase):
    def test_markdown_contains_shas_cells_and_mermaid(self) -> None:
        history = _two_snapshot_history()
        md = dash.render_markdown(history)
        self.assertIn("d860ad7db", md)
        self.assertIn("000ccf3c7", md)
        self.assertIn("collatz:default", md)
        self.assertIn("fib:default", md)
        self.assertIn("xychart-beta", md)
        self.assertIn("log10", md)
        self.assertIn("○", md)
        self.assertIn("●", md)

    def test_html_contains_svg_log_ticks_and_commits(self) -> None:
        history = _two_snapshot_history()
        html = dash.render_html(history)
        self.assertIn("<svg", html)
        self.assertIn("</svg>", html)
        self.assertIn("d860ad7db", html)
        self.assertIn("000ccf3c7", html)
        self.assertIn("collatz:default", html)
        for tick in ("1x", "2x", "5x", "10x"):
            self.assertIn(tick, html)
        self.assertIn("log10", html)

    def test_svg_dumbbell_monotonic_pixel_positions(self) -> None:
        old = {"b:default": {"warm_ratio": 800.0}}
        new = {"b:default": {"warm_ratio": 1.5}}
        svg = dash.svg_dumbbell(old, new, "pre", "post")
        import re

        circles = [
            float(m) for m in re.findall(r'<circle cx="([0-9.]+)"', svg)
        ]
        self.assertEqual(len(circles), 2)
        # Pre (800x) must sit right of post (1.5x) on the log axis.
        self.assertGreater(circles[0], circles[1])

    def test_cli_ingest_and_render_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            md_out = tmp_path / "PERF-DASHBOARD.md"
            html_out = tmp_path / "perf-dashboard.html"
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-baseline-md", str(BASELINE_MD),
                "--id", "2026-11-09-pre-wave1",
                "--commit", "d860ad7db",
                "--label", "pre",
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            self.assertEqual(len(history["snapshots"]), 1)
            self.assertEqual(history["snapshots"][0]["suite_summary"]["paired_cells"], 33)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-nofib-json", str(NOFIB_JSON),
                "--id", "2026-11-09-pre-wave1",
                "--render",
                "--md-out", str(md_out),
                "--html-out", str(html_out),
            ])
            self.assertEqual(rc, 0)
            self.assertTrue(md_out.is_file())
            self.assertTrue(html_out.is_file())
            md_text = md_out.read_text(encoding="utf-8")
            html_text = html_out.read_text(encoding="utf-8")
            self.assertIn("d860ad7db", md_text)
            self.assertIn("xychart-beta", md_text)
            self.assertIn("<svg", html_text)
            self.assertIn("101/118", html_text)


class RegressionTests(unittest.TestCase):
    def test_sentinel_warm_excluded_cold_included(self) -> None:
        parsed = dash.parse_baseline_md(BASELINE_MD)
        self.assertNotIn("bignum-arith-show:sentinel-t22671", parsed["warm"])
        self.assertIn("bignum-arith-show:sentinel-t22671", parsed["cold"])

    def test_upsert_replaces_same_id_keeps_order(self) -> None:
        history: dict = {"schema_version": 1, "scale": "log10", "snapshots": []}
        first = dash.make_snapshot(
            snapshot_id="s", timestamp="2026-11-10T00:00:00Z", commit="a",
            label="s", warm={"a:v": {"native_ms": 1.0, "jvm_ms": 2.0, "ratio": 2.0}},
            cold={}, tier_map={},
        )
        dash.upsert_snapshot(history, first)
        second = dash.make_snapshot(
            snapshot_id="s", timestamp="2026-11-10T00:00:00Z", commit="b",
            label="s", warm={"a:v": {"native_ms": 1.0, "jvm_ms": 3.0, "ratio": 3.0}},
            cold={}, tier_map={},
        )
        dash.upsert_snapshot(history, second)
        self.assertEqual(len(history["snapshots"]), 1)
        self.assertEqual(history["snapshots"][0]["commit"], "b")


if __name__ == "__main__":
    unittest.main()
