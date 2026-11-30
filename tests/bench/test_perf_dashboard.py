# SPDX-License-Identifier: Apache-2.0
"""Tests for scripts/perf_dashboard.py: log-scale perf dashboard.

Positive (+): Markdown baseline parsing, log-scale mapping, geometric
means/speedups, nofib ingestion (only byte-identical passes), rendering.
Negative (-): zero/negative runtimes, n/a/unresolved cells, oracle-failed
or blocked benchmarks excluded without math-domain/zero-division errors;
corrupt history raises clear errors.
"""
from __future__ import annotations

import contextlib
import copy
import io
import json
import math
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

import perf_dashboard as dash
import run_native_vs_jvm_bench as bench_runner
import run_nofib as nofib_runner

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
        ticks = (1.0, 2.0, 5.0, 10.0, 100.0, 1000.0, 2000.0)
        xs = [dash._svg_log_x(r, 0.0, 600.0) for r in ticks]
        self.assertEqual(xs, sorted(xs))
        self.assertAlmostEqual(xs[0], 0.0)
        self.assertAlmostEqual(xs[-1], 600.0)

    def test_no_clamp_above_1000x(self) -> None:
        # 1201.46x must map strictly above 1000x on both axes (no clamping).
        self.assertGreater(
            dash._svg_log_x(1201.46, 0.0, 600.0),
            dash._svg_log_x(1000.0, 0.0, 600.0),
        )
        pos_1000 = dash._ascii_pos(1000.0)
        pos_1201 = dash._ascii_pos(1201.46)
        self.assertIsNotNone(pos_1000)
        self.assertIsNotNone(pos_1201)
        assert pos_1000 is not None and pos_1201 is not None
        self.assertGreater(pos_1201, pos_1000)

    def test_tick_sets_cover_decades(self) -> None:
        for tick in (1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0, 500.0, 1000.0, 2000.0):
            self.assertIn(tick, dash.LOG_TICKS_MD)
        for tick in (25.0, 250.0, 2000.0):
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
        self.assertEqual(nofib["passed"], 114)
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
        self.assertEqual(len(ratios), 114)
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
        for tick in ("0x", "1.00x", "2.00x", "5.00x", "10.0x"):
            self.assertIn(tick, html)
        self.assertIn("0x floor", html)
        self.assertIn("trendline", html)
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
            self.assertIn("114/118", html_text)


class UnresolvedClassificationTests(unittest.TestCase):
    """Cells with a bad classification are rejected even with ratio > 0."""

    def test_unresolved_with_positive_ratio_excluded(self) -> None:
        cells = [
            {
                "benchmark": "fib", "variant": "default", "mode": "warm-jit",
                "runtime": "temurin", "blocks": 3, "native_blocks": 3,
                "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
                "jvm_mean_ns": 42_000_000.0, "ratio": 42.0,
                "classification": "unresolved",
            },
            {
                "benchmark": "ok", "variant": "default", "mode": "warm-jit",
                "runtime": "temurin", "blocks": 3, "native_blocks": 3,
                "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
                "jvm_mean_ns": 10_000_000.0, "ratio": 10.0,
                "classification": "regression",
            },
        ]
        merged = dash.bench_cells_to_map(cells)
        self.assertNotIn("fib:default", merged)
        self.assertIn("ok:default", merged)
        snap = dash.make_snapshot(
            snapshot_id="t", timestamp="2026-11-10T00:00:00Z", commit="c",
            label="t",
            warm={
                cell_id: {
                    "native_ms": entry["native_ms"],
                    "jvm_ms": entry["jvm_ms"],
                    "ratio": entry["ratio"],
                }
                for cell_id, entry in merged.items()
                if "ratio" in entry
            },
            cold={},
            tier_map={},
        )
        self.assertAlmostEqual(snap["suite_summary"]["geomean_warm_ratio"], 10.0)
        self.assertEqual(snap["suite_summary"]["paired_cells"], 1)

    def test_bad_classifications_rejected(self) -> None:
        for bad in ("unresolved", "failed", "error", "missing", "n/a",
                    "blocked: jvm-run-failed", "  Unresolved  "):
            cells = [
                {
                    "benchmark": "b", "variant": "default", "mode": "cold-e2e",
                    "runtime": "temurin", "blocks": 3, "native_blocks": 3,
                    "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
                    "jvm_mean_ns": 5_000_000.0, "ratio": 5.0,
                    "classification": bad,
                },
            ]
            merged = dash.bench_cells_to_map(cells)
            self.assertNotIn("b:default", merged, f"classification {bad!r}")
            failed = dash.bench_failed_cell_ids(cells)
            self.assertIn("b:default", failed["cold"])


class FailedReingestTests(unittest.TestCase):
    """Re-ingesting a failed/unresolved cell clears its stale measurement."""

    def _write_summary(self, tmp: Path, name: str, cells: list[dict]) -> Path:
        target = tmp / name
        target.write_text(json.dumps({"cells": cells}), encoding="utf-8")
        return target

    def _passing(self, benchmark: str, mode: str, ratio: float,
                 native_ms: float = 1.0) -> dict:
        return {
            "benchmark": benchmark, "variant": "default", "mode": mode,
            "runtime": "temurin", "blocks": 3, "native_blocks": 3,
            "jvm_blocks": 3, "native_mean_ns": native_ms * 1e6,
            "jvm_mean_ns": native_ms * ratio * 1e6, "ratio": ratio,
            "classification": "regression",
        }

    def _unresolved(self, benchmark: str, mode: str) -> dict:
        return {
            "benchmark": benchmark, "variant": "default", "mode": mode,
            "runtime": "temurin", "blocks": 1, "native_blocks": 1,
            "jvm_blocks": 0, "native_mean_ns": 1_000_000.0,
            "jvm_mean_ns": None, "ratio": None,
            "classification": "unresolved",
            "note": "unpaired: temurin side has <2 blocks",
        }

    def _history_with_cells(self, tmp: Path, warm: dict, cold: dict) -> Path:
        history_path = tmp / "perf-history.json"
        history: dict = {
            "schema_version": 1, "scale": "log10", "snapshots": []}
        snap = dash.make_snapshot(
            snapshot_id="s", timestamp="2026-11-10T00:00:00Z", commit="a",
            label="s", warm=warm, cold=cold, tier_map={},
        )
        dash.upsert_snapshot(history, snap)
        dash.save_history(history_path, history)
        return history_path

    def test_warm_unresolved_clears_stale_passing_cell(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_cells(
                tmp_path,
                warm={
                    "fib:default": {
                        "native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0},
                    "keep:default": {
                        "native_ms": 1.0, "jvm_ms": 20.0, "ratio": 20.0},
                },
                cold={},
            )
            bench = self._write_summary(tmp_path, "summary.json", [
                self._unresolved("fib", "warm-jit"),
                self._passing("keep", "warm-jit", 20.0),
            ])
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "s",
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"] if s["id"] == "s")
            self.assertNotIn("fib:default", snap["cells"])
            self.assertIn("keep:default", snap["cells"])
            summary = snap["suite_summary"]
            self.assertEqual(summary["paired_cells"], 1)
            self.assertAlmostEqual(summary["geomean_warm_ratio"], 20.0)

    def test_cold_unresolved_clears_stale_passing_cell(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_cells(
                tmp_path,
                warm={"keep:default": {
                    "native_ms": 1.0, "jvm_ms": 20.0, "ratio": 20.0}},
                cold={"fib:default": {
                    "native_ms": 2.0, "jvm_ms": 30.0, "ratio": 15.0}},
            )
            bench = self._write_summary(tmp_path, "summary.json", [
                self._passing("keep", "warm-jit", 20.0),
                self._unresolved("fib", "cold-e2e"),
            ])
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "s",
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"] if s["id"] == "s")
            fib = snap["cells"].get("fib:default")
            self.assertTrue(
                fib is None or fib.get("cold_ratio") is None,
                f"stale cold measurement retained: {fib!r}",
            )
            summary = snap["suite_summary"]
            self.assertIsNone(summary["geomean_cold_ratio"])
            self.assertEqual(summary["paired_cold_cells"], 0)


class RatioGainVsJvmTimeTests(unittest.TestCase):
    """Ratio gain and JVM wall-time speedup are distinct, accurate metrics."""

    def _word_bitops_rows(self) -> dict:
        old = {"word-bitops:direct": {
            "native_warm_ms": 791.4 / 39.31, "jvm_warm_ms": 791.4,
            "warm_ratio": 39.31}}
        new = {"word-bitops:direct": {
            "native_warm_ms": 1346.0 / 23.62, "jvm_warm_ms": 1346.0,
            "warm_ratio": 23.62}}
        (row,) = dash.comparison_rows(old, new)
        return row

    def test_gain_and_jvm_speedup_distinct_and_accurate(self) -> None:
        row = self._word_bitops_rows()
        self.assertAlmostEqual(row["ratio_gain"], 39.31 / 23.62, places=4)
        self.assertAlmostEqual(
            row["jvm_time_speedup"], 791.4 / 1346.0, places=4)
        self.assertLess(row["jvm_time_speedup"], 1.0)
        self.assertGreater(row["ratio_gain"], 1.0)
        self.assertAlmostEqual(row["speedup"], row["ratio_gain"])

    def test_markdown_reports_both_metrics(self) -> None:
        history = _two_snapshot_history()
        md = dash.render_markdown(history)
        self.assertIn("Ratio gain", md)
        self.assertIn("JVM time speedup", md)
        self.assertIn("ratio improvement", md)
        self.assertNotIn("JVM speedup (", md)
        row = next(
            line for line in md.splitlines()
            if line.startswith("| `collatz:default`")
        )
        cells = [c.strip() for c in row.strip().strip("|").split("|")]
        # | Cell | Pre native | Pre JVM | Pre ratio | Post native | Post JVM |
        #   Post ratio | Ratio gain | JVM time speedup | log10 Δ |
        self.assertEqual(len(cells), 10)
        self.assertEqual(cells[7], "%.2fx" % (9.10 / 5.00))
        self.assertEqual(cells[8], "%.2fx" % (27.522 / 15.500))

    def test_html_reports_both_metrics(self) -> None:
        history = _two_snapshot_history()
        html = dash.render_html(history)
        self.assertIn("Ratio gain", html)
        self.assertIn("JVM time speedup", html)
        self.assertIn("ratio improvement", html)


class MermaidNumericTests(unittest.TestCase):
    def test_no_null_tokens_in_mermaid_blocks(self) -> None:
        import re

        history = _two_snapshot_history()
        # Add an unpaired cell present in only one snapshot.
        history["snapshots"][1]["cells"]["new-only:default"] = {
            "native_warm_ms": 1.0, "jvm_warm_ms": 50.0, "warm_ratio": 50.0,
            "log10_warm_ratio": math.log10(50.0),
            "native_cold_ms": None, "jvm_cold_ms": None, "cold_ratio": None,
        }
        md = dash.render_markdown(history)
        blocks = re.findall(r"```mermaid(.*?)```", md, re.S)
        self.assertGreaterEqual(len(blocks), 2)
        for block in blocks:
            self.assertNotRegex(block, r"\bnull\b")
            for line in block.splitlines():
                stripped = line.strip()
                if stripped.startswith(("bar [", "line [")):
                    values = stripped.split("[", 1)[1].rsplit("]", 1)[0]
                    for token in values.split(","):
                        float(token.strip())

    def test_trend_emits_only_complete_series(self) -> None:
        import re

        history = _two_snapshot_history()
        history["snapshots"][1]["suite_summary"]["log10_geomean_cold_ratio"] = None
        history["snapshots"][1]["suite_summary"]["geomean_cold_ratio"] = None
        block = dash.mermaid_trend_chart(history["snapshots"])
        self.assertNotRegex(block, r"\bnull\b")
        line_rows = [
            line for line in block.splitlines()
            if line.strip().startswith("line [")
        ]
        self.assertEqual(len(line_rows), 1)


class DeterminismTests(unittest.TestCase):
    def _render_digests(self, seed: str) -> tuple[str, str]:
        import subprocess

        probe = (
            "import sys, hashlib; sys.path.insert(0, 'scripts');"
            "import perf_dashboard as d;"
            "h = d.load_history('docs/reports/perf-history.json');"
            "md = d.render_markdown(h); html = d.render_html(h);"
            "print(hashlib.sha256(md.encode()).hexdigest());"
            "print(hashlib.sha256(html.encode()).hexdigest())"
        )
        import os

        full_env = dict(os.environ)
        full_env["PYTHONHASHSEED"] = seed
        proc = subprocess.run(
            [sys.executable, "-c", probe], capture_output=True, text=True,
            cwd=str(ROOT), env=full_env, timeout=300,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        first, second = proc.stdout.strip().split()
        return first, second

    def test_render_deterministic_across_hash_seeds(self) -> None:
        md1, html1 = self._render_digests("1")
        md2, html2 = self._render_digests("2")
        self.assertEqual(md1, md2)
        self.assertEqual(html1, html2)


class BatchedBenchIngestTests(unittest.TestCase):
    """Batched --ingest-bench-json applies files sequentially (in-memory).

    Uses unittest.mock for history/cell loading so no disk
    tempfile.TemporaryDirectory is required; the suite passes inside a
    read-only sandbox.
    """

    def _passing(self, benchmark: str, mode: str, ratio: float,
                 native_ms: float = 1.0) -> dict:
        return {
            "benchmark": benchmark, "variant": "default", "mode": mode,
            "runtime": "temurin", "blocks": 3, "native_blocks": 3,
            "jvm_blocks": 3, "native_mean_ns": native_ms * 1e6,
            "jvm_mean_ns": native_ms * ratio * 1e6, "ratio": ratio,
            "classification": "regression",
        }

    def _unresolved(self, benchmark: str, mode: str) -> dict:
        return {
            "benchmark": benchmark, "variant": "default", "mode": mode,
            "runtime": "temurin", "blocks": 1, "native_blocks": 1,
            "jvm_blocks": 0, "native_mean_ns": 1_000_000.0,
            "jvm_mean_ns": None, "ratio": None,
            "classification": "unresolved",
            "note": "unpaired: temurin side has <2 blocks",
        }

    def _run_batch(self, initial: dict | None,
                   file_cells: list[list[dict]]) -> dict:
        history: dict = {
            "schema_version": 1, "scale": "log10", "snapshots": []}
        if initial is not None:
            history["snapshots"] = copy.deepcopy(initial["snapshots"])
        paths = [f"batch{i}.json" for i in range(len(file_cells))]
        mapping = dict(zip(paths, file_cells))

        def fake_load_history(_path):
            return history

        def fake_load_cells(path):
            return mapping[str(path)]

        def fake_save(_path, _history):
            return None

        argv = ["--history", "mem.json"]
        for path in paths:
            argv += ["--ingest-bench-json", path]
        argv += ["--id", "s", "--commit", "abc",
                 "--timestamp", "2026-11-10T00:00:00Z"]
        with mock.patch.object(dash, "load_history",
                               side_effect=fake_load_history), \
             mock.patch.object(dash, "load_bench_cells",
                               side_effect=fake_load_cells), \
             mock.patch.object(dash, "save_history",
                               side_effect=fake_save):
            rc = dash.main(argv)
        self.assertEqual(rc, 0)
        return next(s for s in history["snapshots"] if s["id"] == "s")

    def _snapshot_with_passing_fib(self) -> dict:
        snap = dash.make_snapshot(
            snapshot_id="s", timestamp="2026-11-09T00:00:00Z", commit="a",
            label="s",
            warm={"fib:default": {
                "native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0}},
            cold={"fib:default": {
                "native_ms": 2.0, "jvm_ms": 30.0, "ratio": 15.0}},
            tier_map={},
        )
        return {"schema_version": 1, "scale": "log10", "snapshots": [snap]}

    def test_batch_pass_then_fail_no_existing_clears_warm_and_cold(self) -> None:
        passing = [self._passing("fib", "warm-jit", 10.0),
                   self._passing("fib", "cold-e2e", 15.0, native_ms=2.0)]
        failed = [self._unresolved("fib", "warm-jit"),
                  self._unresolved("fib", "cold-e2e")]
        snap = self._run_batch(None, [passing, failed])
        self.assertNotIn("fib:default", snap["cells"])
        self.assertEqual(snap["suite_summary"]["paired_cells"], 0)
        self.assertEqual(snap["suite_summary"]["paired_cold_cells"], 0)

    def test_batch_pass_then_fail_with_existing_clears_warm_and_cold(self) -> None:
        passing = [self._passing("fib", "warm-jit", 10.0),
                   self._passing("fib", "cold-e2e", 15.0, native_ms=2.0)]
        failed = [self._unresolved("fib", "warm-jit"),
                  self._unresolved("fib", "cold-e2e")]
        snap = self._run_batch(self._snapshot_with_passing_fib(),
                               [passing, failed])
        self.assertNotIn("fib:default", snap["cells"])
        self.assertEqual(snap["suite_summary"]["paired_cells"], 0)
        self.assertEqual(snap["suite_summary"]["paired_cold_cells"], 0)

    def test_batch_fail_then_pass_no_existing_repairs_warm_and_cold(self) -> None:
        failed = [self._unresolved("fib", "warm-jit"),
                  self._unresolved("fib", "cold-e2e")]
        passing = [self._passing("fib", "warm-jit", 10.0),
                   self._passing("fib", "cold-e2e", 15.0, native_ms=2.0)]
        snap = self._run_batch(None, [failed, passing])
        cell = snap["cells"]["fib:default"]
        self.assertAlmostEqual(cell["warm_ratio"], 10.0)
        self.assertAlmostEqual(cell["cold_ratio"], 15.0)
        self.assertEqual(snap["suite_summary"]["paired_cells"], 1)
        self.assertEqual(snap["suite_summary"]["paired_cold_cells"], 1)

    def test_batch_fail_then_pass_with_existing_repairs_warm_and_cold(self) -> None:
        failed = [self._unresolved("fib", "warm-jit"),
                  self._unresolved("fib", "cold-e2e")]
        passing = [self._passing("fib", "warm-jit", 20.0),
                   self._passing("fib", "cold-e2e", 30.0, native_ms=2.0)]
        snap = self._run_batch(self._snapshot_with_passing_fib(),
                               [failed, passing])
        cell = snap["cells"]["fib:default"]
        self.assertAlmostEqual(cell["warm_ratio"], 20.0)
        self.assertAlmostEqual(cell["cold_ratio"], 30.0)
        self.assertEqual(snap["suite_summary"]["paired_cells"], 1)
        self.assertEqual(snap["suite_summary"]["paired_cold_cells"], 1)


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


class HostNoiseIngestTests(unittest.TestCase):
    def _cell(self, **overrides) -> dict:
        entry = {
            "benchmark": "fib", "variant": "default", "mode": "warm-jit",
            "runtime": "temurin", "blocks": 3, "native_blocks": 3,
            "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
            "jvm_mean_ns": 10_000_000.0, "ratio": 10.0,
            "classification": "regression", "ci_lo": 9.0, "ci_hi": 11.0,
            "max_loadavg_1m": 24.5, "noisy_host": True,
        }
        entry.update(overrides)
        return entry

    def test_bench_cells_preserve_ci_and_noise(self) -> None:
        merged = dash.bench_cells_to_map([self._cell()])
        cell = merged["fib:default"]
        self.assertAlmostEqual(cell["ci_lo"], 9.0)
        self.assertAlmostEqual(cell["ci_hi"], 11.0)
        self.assertAlmostEqual(cell["max_loadavg_1m"], 24.5)
        self.assertTrue(cell["noisy_host"])

    def test_bench_cells_drop_non_finite_and_missing(self) -> None:
        merged = dash.bench_cells_to_map([
            self._cell(benchmark="bad", ci_lo=float("inf"),
                       ci_hi=float("nan"), max_loadavg_1m=None),
            self._cell(benchmark="ok"),
        ])
        self.assertNotIn("ci_lo", merged["bad:default"])
        self.assertNotIn("ci_hi", merged["bad:default"])
        self.assertNotIn("max_loadavg_1m", merged["bad:default"])
        self.assertIn("ci_lo", merged["ok:default"])

    def test_summary_host_env_extracts_provenance(self) -> None:
        env = dash.summary_host_env({
            "environment": {
                "host": "bench-box", "ncpu": 8, "max_loadavg_1m": 12.5,
            }
        })
        self.assertEqual(env["host"], "bench-box")
        self.assertEqual(env["ncpu"], 8)
        self.assertAlmostEqual(env["max_loadavg_1m"], 12.5)

    def test_summary_host_env_drops_missing_and_non_finite(self) -> None:
        self.assertEqual(dash.summary_host_env({"cells": []}), {})
        self.assertEqual(dash.summary_host_env({"environment": None}), {})
        env = dash.summary_host_env({
            "environment": {
                "host": "", "ncpu": -1, "max_loadavg_1m": float("inf"),
            }
        })
        self.assertEqual(env, {})

    def test_snapshot_is_noisy_gate(self) -> None:
        self.assertTrue(dash.snapshot_is_noisy(8, 12.5))
        self.assertFalse(dash.snapshot_is_noisy(16, 12.5))
        self.assertFalse(dash.snapshot_is_noisy(None, 12.5))
        self.assertFalse(dash.snapshot_is_noisy(8, None))
        self.assertFalse(dash.snapshot_is_noisy(0, 12.5))
        self.assertFalse(dash.snapshot_is_noisy(True, 12.5))

    def test_ingest_roundtrip_preserves_host_and_cell_noise(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = tmp_path / "summary.json"
            bench.write_text(json.dumps({
                "environment": {
                    "host": "bench-box", "ncpu": 8,
                    "max_loadavg_1m": 12.5, "mean_loadavg_1m": 6.0,
                },
                "cells": [self._cell()],
            }), encoding="utf-8")
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "noisy",
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (snap,) = history["snapshots"]
            self.assertEqual(snap["host"], "bench-box")
            self.assertEqual(snap["ncpu"], 8)
            self.assertAlmostEqual(snap["max_loadavg_1m"], 12.5)
            cell = snap["cells"]["fib:default"]
            self.assertAlmostEqual(cell["ci_lo"], 9.0)
            self.assertAlmostEqual(cell["ci_hi"], 11.0)
            self.assertAlmostEqual(cell["max_loadavg_1m"], 24.5)
            self.assertTrue(cell["noisy_host"])
            md = dash.render_markdown(history)
            self.assertIn("bench-box", md)
            self.assertIn("[NOISY-HOST]", md)
            html = dash.render_html(history)
            self.assertIn("bench-box", html)
            self.assertIn("[NOISY-HOST]", html)

    def test_ingest_without_environment_stays_backward_compatible(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = tmp_path / "summary.json"
            bench.write_text(json.dumps({
                "cells": [self._cell(
                    max_loadavg_1m=None, noisy_host=False,
                    ci_lo=None, ci_hi=None,
                )],
            }), encoding="utf-8")
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "plain",
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (snap,) = history["snapshots"]
            self.assertIsNone(snap["host"])
            self.assertIsNone(snap["ncpu"])
            self.assertIsNone(snap["max_loadavg_1m"])
            md = dash.render_markdown(history)
            self.assertNotIn("[NOISY-HOST]", md)
            self.assertNotIn("Host provenance", md)
            html = dash.render_html(history)
            self.assertNotIn("[NOISY-HOST]", html)
            self.assertNotIn("Host provenance", html)

    def test_quiet_host_renders_without_warning(self) -> None:
        snap = dash.make_snapshot(
            snapshot_id="q", timestamp="2026-11-10T00:00:00Z",
            commit="c", label="q",
            warm={"a:v": {"native_ms": 1.0, "jvm_ms": 2.0, "ratio": 2.0}},
            cold={}, tier_map={}, host="quiet-box", ncpu=64,
            max_loadavg_1m=3.25,
        )
        history = {
            "schema_version": 1, "scale": "log10", "snapshots": [snap],
        }
        md = dash.render_markdown(history)
        self.assertIn("quiet-box", md)
        self.assertNotIn("[NOISY-HOST]", md)
        html = dash.render_html(history)
        self.assertIn("quiet-box", html)
        self.assertNotIn("[NOISY-HOST]", html)

    def test_explicit_quiet_flag_wins_over_recompute_mixed_ncpu(self) -> None:
        snaps = [
            dash.make_snapshot(
                snapshot_id="q4", timestamp="2026-11-10T00:00:00Z",
                commit="c", label="q4",
                warm={"a:v": {
                    "native_ms": 1.0, "jvm_ms": 2.0, "ratio": 2.0}},
                cold={}, tier_map={}, host="quiet-box", ncpu=4,
                max_loadavg_1m=6.0, noisy_host=False,
            ),
            dash.make_snapshot(
                snapshot_id="q32", timestamp="2026-11-10T00:00:00Z",
                commit="c", label="q32",
                warm={"a:v": {
                    "native_ms": 1.0, "jvm_ms": 2.0, "ratio": 2.0}},
                cold={}, tier_map={}, host="quiet-box", ncpu=32,
                max_loadavg_1m=40.0, noisy_host=False,
            ),
        ]
        for snap in snaps:
            self.assertTrue(dash.snapshot_is_noisy(
                snap["ncpu"], snap["max_loadavg_1m"]))
            self.assertFalse(dash._snapshot_noisy(snap))
        history = {
            "schema_version": 1, "scale": "log10", "snapshots": snaps,
        }
        for line in dash.host_provenance_lines(snaps):
            self.assertNotIn("[NOISY-HOST]", line)
        for item in dash.host_provenance_html_items(snaps):
            self.assertNotIn("[NOISY-HOST]", item)
        self.assertNotIn("[NOISY-HOST]", dash.render_markdown(history))
        self.assertNotIn("[NOISY-HOST]", dash.render_html(history))


class WarmColdMergeTests(unittest.TestCase):
    """Warm/cold merges keep mode-specific CIs and aggregate noise.

    A cold cell must never overwrite the warm ``ci_lo``/``ci_hi`` (which
    belong to the warm ratio), and ``max_loadavg_1m``/``noisy_host``
    aggregate via ``max``/``or`` instead of last-write-wins.
    """

    def _cell(self, mode: str, ratio: float, ci_lo: float,
              ci_hi: float, load: float, noisy: bool) -> dict:
        return {
            "benchmark": "fib", "variant": "default", "mode": mode,
            "runtime": "temurin", "blocks": 3, "native_blocks": 3,
            "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
            "jvm_mean_ns": 10_000_000.0 * ratio, "ratio": ratio,
            "classification": "regression", "ci_lo": ci_lo, "ci_hi": ci_hi,
            "max_loadavg_1m": load, "noisy_host": noisy,
        }

    def test_cells_to_map_keeps_warm_ci_and_mode_cis(self) -> None:
        merged = dash.bench_cells_to_map([
            self._cell("warm-jit", 10.0, 9.0, 11.0, 1.0, False),
            self._cell("cold-e2e", 20.0, 1.9, 2.1, 24.0, True),
        ])
        cell = merged["fib:default"]
        self.assertAlmostEqual(cell["ratio"], 10.0)
        self.assertAlmostEqual(cell["cold_ratio"], 20.0)
        self.assertAlmostEqual(cell["ci_lo"], 9.0)
        self.assertAlmostEqual(cell["ci_hi"], 11.0)
        self.assertAlmostEqual(cell["warm_ci_lo"], 9.0)
        self.assertAlmostEqual(cell["warm_ci_hi"], 11.0)
        self.assertAlmostEqual(cell["cold_ci_lo"], 1.9)
        self.assertAlmostEqual(cell["cold_ci_hi"], 2.1)
        self.assertAlmostEqual(cell["max_loadavg_1m"], 24.0)
        self.assertTrue(cell["noisy_host"])

    def test_cold_entry_never_overwrites_warm_ci(self) -> None:
        merged = dash.bench_cells_to_map([
            self._cell("cold-e2e", 20.0, 1.9, 2.1, 24.0, True),
            self._cell("warm-jit", 10.0, 9.0, 11.0, 1.0, False),
        ])
        cell = merged["fib:default"]
        self.assertAlmostEqual(cell["ci_lo"], 9.0)
        self.assertAlmostEqual(cell["ci_hi"], 11.0)
        self.assertAlmostEqual(cell["cold_ci_lo"], 1.9)
        self.assertAlmostEqual(cell["max_loadavg_1m"], 24.0)
        self.assertTrue(cell["noisy_host"])

    def test_cold_only_falls_back_to_cold_ci(self) -> None:
        merged = dash.bench_cells_to_map([
            self._cell("cold-e2e", 20.0, 1.9, 2.1, 24.0, True),
        ])
        cell = merged["fib:default"]
        self.assertAlmostEqual(cell["ci_lo"], 1.9)
        self.assertAlmostEqual(cell["ci_hi"], 2.1)
        self.assertAlmostEqual(cell["cold_ci_lo"], 1.9)
        self.assertNotIn("warm_ci_lo", cell)

    def test_build_cells_merges_legacy_mode_dicts(self) -> None:
        cells = dash.build_cells(
            {"fib:default": {
                "native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0,
                "ci_lo": 9.0, "ci_hi": 11.0,
                "max_loadavg_1m": 1.0, "noisy_host": False,
            }},
            {"fib:default": {
                "native_ms": 1.0, "jvm_ms": 20.0, "ratio": 20.0,
                "ci_lo": 1.9, "ci_hi": 2.1,
                "max_loadavg_1m": 24.0, "noisy_host": True,
            }},
        )
        entry = cells["fib:default"]
        self.assertAlmostEqual(entry["warm_ratio"], 10.0)
        self.assertAlmostEqual(entry["cold_ratio"], 20.0)
        self.assertAlmostEqual(entry["ci_lo"], 9.0)
        self.assertAlmostEqual(entry["ci_hi"], 11.0)
        self.assertAlmostEqual(entry["warm_ci_lo"], 9.0)
        self.assertAlmostEqual(entry["warm_ci_hi"], 11.0)
        self.assertAlmostEqual(entry["cold_ci_lo"], 1.9)
        self.assertAlmostEqual(entry["cold_ci_hi"], 2.1)
        self.assertAlmostEqual(entry["max_loadavg_1m"], 24.0)
        self.assertTrue(entry["noisy_host"])

    def test_snapshot_warm_cold_roundtrip_keeps_missing_cold_ci(self) -> None:
        snap = dash.make_snapshot(
            snapshot_id="rt", timestamp="2026-11-10T00:00:00Z",
            commit="c", label="rt",
            warm={"fib:default": {
                "native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0,
                "ci_lo": 9.0, "ci_hi": 11.0,
            }},
            cold={"fib:default": {
                "native_ms": 1.0, "jvm_ms": 20.0, "ratio": 20.0,
            }},
            tier_map={}, host="h", ncpu=8, max_loadavg_1m=1.0,
            noisy_host=False,
        )
        entry = snap["cells"]["fib:default"]
        self.assertAlmostEqual(entry["ci_lo"], 9.0)
        self.assertIsNone(entry["cold_ci_lo"])
        self.assertIsNone(entry["cold_ci_hi"])
        warm, cold = dash._snapshot_warm_cold(snap)
        self.assertNotIn("ci_lo", cold["fib:default"])
        self.assertNotIn("ci_hi", cold["fib:default"])
        rebuilt = dash.build_cells(warm, cold)["fib:default"]
        self.assertAlmostEqual(rebuilt["ci_lo"], 9.0)
        self.assertAlmostEqual(rebuilt["ci_hi"], 11.0)
        self.assertAlmostEqual(rebuilt["warm_ci_lo"], 9.0)
        self.assertIsNone(rebuilt["cold_ci_lo"])
        self.assertIsNone(rebuilt["cold_ci_hi"])

    def test_snapshot_warm_cold_keeps_cold_only_legacy_fallback(self) -> None:
        snap = {"cells": {"fib:default": {
            "native_cold_ms": 1.0, "jvm_cold_ms": 20.0,
            "cold_ratio": 20.0, "warm_ratio": None,
            "ci_lo": 1.9, "ci_hi": 2.1,
        }}}
        _, cold = dash._snapshot_warm_cold(snap)
        rebuilt = dash.build_cells({}, cold)["fib:default"]
        self.assertAlmostEqual(rebuilt["cold_ci_lo"], 1.9)
        self.assertAlmostEqual(rebuilt["cold_ci_hi"], 2.1)
        self.assertAlmostEqual(rebuilt["ci_lo"], 1.9)

    def test_multi_file_ingest_takes_max_load_and_noisy(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            warm_json = tmp_path / "warm.json"
            warm_json.write_text(json.dumps({
                "environment": {
                    "host": "bench-box", "ncpu": 8, "max_loadavg_1m": 1.0,
                },
                "cells": [self._cell(
                    "warm-jit", 10.0, 9.0, 11.0, 1.0, False)],
            }), encoding="utf-8")
            cold_json = tmp_path / "cold.json"
            cold_json.write_text(json.dumps({
                "environment": {
                    "host": "bench-box", "ncpu": 8, "max_loadavg_1m": 24.0,
                },
                "cells": [self._cell(
                    "cold-e2e", 20.0, 18.0, 22.0, 24.0, True)],
            }), encoding="utf-8")
            for order in ([warm_json, cold_json], [cold_json, warm_json]):
                history_path = tmp_path / "perf-history.json"
                if history_path.exists():
                    history_path.unlink()
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-bench-json", str(order[0]),
                    "--ingest-bench-json", str(order[1]),
                    "--id", "mixed",
                ])
                self.assertEqual(rc, 0)
                history = dash.load_history(history_path)
                (snap,) = history["snapshots"]
                self.assertAlmostEqual(snap["max_loadavg_1m"], 24.0)
                self.assertTrue(snap["noisy_host"])
                cell = snap["cells"]["fib:default"]
                self.assertAlmostEqual(cell["warm_ratio"], 10.0)
                self.assertAlmostEqual(cell["cold_ratio"], 20.0)
                self.assertAlmostEqual(cell["ci_lo"], 9.0)
                self.assertAlmostEqual(cell["warm_ci_lo"], 9.0)
                self.assertAlmostEqual(cell["cold_ci_lo"], 18.0)
                self.assertAlmostEqual(cell["max_loadavg_1m"], 24.0)
                self.assertTrue(cell["noisy_host"])
                md = dash.render_markdown(history)
                self.assertIn("max_loadavg_1m=24.00", md)
                self.assertIn("[NOISY-HOST]", md)


class SvgTrendRotatedLabelTests(unittest.TestCase):
    """Chart 1 X labels share one rotated baseline per snapshot (P2-1/P2-2)."""

    # Test-side conservative metrics, written independently of the
    # implementation tables: wide glyphs up to 11.5px, all other ASCII
    # glyphs 8.0px, non-ASCII codepoints (except "…") 22.0px, with an
    # 11px-ascent / 4px-descent typographic box.
    _WIDE = frozenset("WM@%mwOQCGD&#+")
    _NON_ASCII_ADVANCE = 22.0
    _ASCENT = 11.0
    _DESCENT = 4.0
    # Realistic macOS system-font advances (SF Pro at 11px: "W" ~10.8px,
    # so "W"*32 spans ~343px; digits ~6.1px; most lowercase ~5.5-7.5px),
    # used for the optional Darwin cross-check below.
    _DARWIN_ADVANCE = {
        "W": 10.8, "M": 10.4, "@": 10.3, "m": 9.2, "w": 8.3,
    }
    _DARWIN_DEFAULT_ADVANCE = 7.0
    _LABEL_RE = (
        r'<text transform="rotate\((-?[\d.]+),\s*([\d.]+),\s*([\d.]+)\)"'
        r'[^>]*>(.*?)</text>'
    )

    def _snapshots(
        self, n: int,
        ids: list[str] | None = None,
        commits: list[str] | None = None,
    ) -> list[dict]:
        snaps = []
        for i in range(n):
            snap_id = ids[i] if ids is not None else (
                f"2026-11-12-post-wave{i + 1}-darwin3")
            snaps.append(dash.make_snapshot(
                snapshot_id=snap_id,
                timestamp="2026-11-12T00:00:00Z",
                commit=commits[i] if commits is not None else f"{123316378 + i}",
                label="t",
                warm={"a:v": {
                    "native_ms": 1.0, "jvm_ms": 10.0 + i,
                    "ratio": 10.0 + i,
                }},
                cold={},
                tier_map={},
            ))
        return snaps

    @classmethod
    def _advance(cls, ch: str) -> float:
        if ch == "…":
            return 8.0
        if ord(ch) > 127:
            return cls._NON_ASCII_ADVANCE
        return 11.5 if ch in cls._WIDE else 8.0

    @classmethod
    def _measure(cls, text: str) -> float:
        return sum(cls._advance(c) for c in text)

    def _rotated_labels(self, svg: str) -> list[dict]:
        import re

        labels = []
        for match in re.finditer(self._LABEL_RE, svg):
            inner = re.sub(r"<title>.*?</title>", "", match.group(4))
            visible = re.sub(r"<[^>]+>", "", inner)
            labels.append({
                "angle": float(match.group(1)),
                "ax": float(match.group(2)),
                "ay": float(match.group(3)),
                "visible": visible,
            })
        return labels

    @classmethod
    def _corners(cls, label: dict, width_fn=None) -> list[tuple[float, float]]:
        """All 4 corners of the rotated typographic box.

        text-anchor="end": the run extends back from the anchor along the
        baseline; ascent sticks out on the local-up side, descent below.
        """
        length = (width_fn or cls._measure)(label["visible"])
        rad = math.radians(label["angle"])
        ux, uy = math.cos(rad), math.sin(rad)
        nx, ny = math.sin(rad), -math.cos(rad)
        # Perimeter order (ascent side out, descent side back) so the
        # corners form the rectangle boundary, not a bowtie.
        corners = []
        for t in (0.0, length):
            bx, by = label["ax"] - t * ux, label["ay"] - t * uy
            corners.append((bx + cls._ASCENT * nx, by + cls._ASCENT * ny))
        for t in (length, 0.0):
            bx, by = label["ax"] - t * ux, label["ay"] - t * uy
            corners.append((bx - cls._DESCENT * nx, by - cls._DESCENT * ny))
        return corners

    @staticmethod
    def _rects_overlap(
        first: list[tuple[float, float]],
        second: list[tuple[float, float]],
    ) -> bool:
        """Separating-axis overlap test for two rotated rectangles."""
        axes = []
        for corners in (first, second):
            for i in range(4):
                x0, y0 = corners[i]
                x1, y1 = corners[(i + 1) % 4]
                ex, ey = x1 - x0, y1 - y0
                axes.append((-ey, ex))
        for ax, ay in axes:
            if ax == 0.0 and ay == 0.0:
                continue
            proj_first = [x * ax + y * ay for x, y in first]
            proj_second = [x * ax + y * ay for x, y in second]
            if (max(proj_first) <= min(proj_second)
                    or max(proj_second) <= min(proj_first)):
                return False
        return True

    def _assert_labels_valid(
        self, svg: str, snaps: list[dict],
    ) -> tuple[float, float, list[dict]]:
        import re

        view = re.search(r'<svg viewBox="0 0 ([\d.]+) ([\d.]+)"', svg)
        self.assertIsNotNone(view, "svg_trend must emit a viewBox")
        assert view is not None
        width, height = float(view.group(1)), float(view.group(2))
        self.assertEqual(width, 880.0, "trend viewBox width must stay 880")
        self.assertEqual(height, 460.0, "trend viewBox height must stay 460")
        labels = self._rotated_labels(svg)
        # P2-1: exactly one rotated baseline per snapshot.
        self.assertEqual(len(labels), len(snaps),
                         "one rotated X label per snapshot")
        for label, snap in zip(labels, snaps):
            self.assertAlmostEqual(label["angle"], -55.0)
            # Full untruncated id and commit stay in the SVG (in <title>).
            self.assertIn(str(snap["id"]), svg)
            self.assertIn(str(snap["commit"]), svg)
            self.assertIn(
                f"{snap['id']} @ {snap['commit']}", svg,
                "full id @ commit must ride in the label <title>",
            )
            # P2-2: visible glyph width stays bounded even for "W"*64.
            self.assertLessEqual(
                self._measure(label["visible"]), 210.0 + 1e-6,
                f"visible label {label['visible']!r} exceeds 210px budget",
            )
            corners = self._corners(label)
            for px, py in corners:
                self.assertGreaterEqual(px, 0.0)
                self.assertLessEqual(px, width)
                self.assertGreaterEqual(py, 0.0)
                self.assertLessEqual(py, height)
            if sys.platform == "darwin":
                realistic = lambda text: sum(  # noqa: E731
                    self._DARWIN_ADVANCE.get(c, self._DARWIN_DEFAULT_ADVANCE)
                    for c in text)
                for px, py in self._corners(label, width_fn=realistic):
                    self.assertGreaterEqual(px, 0.0)
                    self.assertLessEqual(px, width)
                    self.assertGreaterEqual(py, 0.0)
                    self.assertLessEqual(py, height)
        boxes = [self._corners(label) for label in labels]
        for i in range(len(boxes)):
            for j in range(i + 1, len(boxes)):
                self.assertFalse(
                    self._rects_overlap(boxes[i], boxes[j]),
                    f"rotated labels {i} and {j} overlap",
                )
        return width, height, labels

    def test_x_labels_are_rotated_with_ticks(self) -> None:
        history = _two_snapshot_history()
        svg = dash.svg_trend(history["snapshots"])
        self.assertIn('transform="rotate(-55,', svg)
        self.assertIn('text-anchor="end"', svg)
        self.assertIn("2026-11-09-pre-wave1", svg)
        self.assertIn("2026-11-10-post-wave2", svg)
        self.assertIn("d860ad7db", svg)
        self.assertIn("000ccf3c7", svg)
        self.assertIn("2026-11-09-pre-wave1 @ d860ad7db", svg)
        self.assertIn("2026-11-10-post-wave2 @ 000ccf3c7", svg)
        # One tick per snapshot plus the x-axis baseline.
        self.assertGreaterEqual(
            svg.count('stroke="#9ca3af"'), len(history["snapshots"]) + 1)
        # One rotated baseline per snapshot (P2-1: no stacked commit line).
        self.assertEqual(
            svg.count('transform="rotate(-55,'), len(history["snapshots"]))
        # Existing content invariants survive the rotation.
        self.assertIn("aria-label=\"Longitudinal geomean trend", svg)
        self.assertIn("<circle", svg)
        self.assertIn("<title>", svg)

    def test_all_snapshot_counts_keep_baselines_disjoint(self) -> None:
        for n in range(1, 26):
            with self.subTest(n=n):
                snaps = self._snapshots(n)
                svg = dash.svg_trend(snaps)
                _, _, labels = self._assert_labels_valid(svg, snaps)
                self.assertEqual(len(labels), n)

    def test_wide_glyph_ids_stay_inside_viewbox(self) -> None:
        for wide_id in ("W" * 32, "W" * 64):
            for n in (1, 2, 15, 25):
                with self.subTest(id_len=len(wide_id), n=n):
                    snaps = self._snapshots(n, ids=[wide_id] * n)
                    svg = dash.svg_trend(snaps)
                    self._assert_labels_valid(svg, snaps)

    def test_non_ascii_ids_stay_inside_viewbox(self) -> None:
        """Emoji/CJK ids+commits truncate before leaving the viewBox (P2).

        Before the fix every non-ASCII codepoint was charged 8.0px, so
        "😀" * 13 (13 * 8.0 = 104px <= 122px id budget) passed through
        untruncated and its rotated box escaped the 460px-high viewBox.
        Each case is checked twice: against the conservative 22.0px test
        geometry via _assert_labels_valid, and against true rendered
        widths (21.0px/emoji, 13.0px/CJK) for the in-viewBox and
        non-overlap invariants across n=1..25.
        """
        cases = (
            ("😀" * 13, 21.0),
            ("😀" * 30, 21.0),
            ("漢字テスト" * 8, 13.0),
        )
        for text, true_advance in cases:
            for n in range(1, 26):
                with self.subTest(text=text[:4], len=len(text), n=n):
                    snaps = self._snapshots(
                        n, ids=[text] * n, commits=[text] * n)
                    svg = dash.svg_trend(snaps)
                    width, height, labels = self._assert_labels_valid(
                        svg, snaps)

                    def true_width(
                        s: str, _adv: float = true_advance,
                    ) -> float:
                        total = 0.0
                        for c in s:
                            if c != "…" and ord(c) > 127:
                                total += _adv
                            else:
                                total += self._advance(c)
                        return total

                    for label in labels:
                        for px, py in self._corners(
                            label, width_fn=true_width,
                        ):
                            self.assertGreaterEqual(px, 0.0)
                            self.assertLessEqual(px, width)
                            self.assertGreaterEqual(py, 0.0)
                            self.assertLessEqual(py, height)
                    boxes = [
                        self._corners(label, width_fn=true_width)
                        for label in labels
                    ]
                    for i in range(len(boxes)):
                        for j in range(i + 1, len(boxes)):
                            self.assertFalse(
                                self._rects_overlap(boxes[i], boxes[j]),
                                f"true-width labels {i} and {j} overlap",
                            )

    def test_single_snapshot_centered(self) -> None:
        (snap,) = self._snapshots(1)
        svg = dash.svg_trend([snap])
        self.assertIn('transform="rotate(-55,', svg)
        self.assertIn(snap["id"], svg)
        self.assertIn(snap["commit"], svg)
        self._assert_labels_valid(svg, [snap])

    def test_empty_and_unpaired_fallback(self) -> None:
        self.assertIn("No paired data", dash.svg_trend([]))
        dead = [{
            "id": "2026-11-12-post-wave9-darwin3",
            "commit": "123316378",
            "suite_summary": {
                "geomean_warm_ratio": 0.0,
                "geomean_cold_ratio": None,
            },
        }]
        self.assertIn("No paired data", dash.svg_trend(dead))


class ShortWaveLabelTests(unittest.TestCase):
    def test_baseline_and_wave_numbers(self) -> None:
        self.assertEqual(
            dash.short_wave_label("2026-11-09-pre-wave1"), "baseline")
        self.assertEqual(
            dash.short_wave_label("2026-11-10-post-wave2"), "wave-2")
        self.assertEqual(
            dash.short_wave_label("2026-11-12-post-wave5-darwin3"), "wave-5")
        self.assertEqual(
            dash.short_wave_label("2026-11-13-post-wave12-darwin3"),
            "wave-12")

    def test_fallback_returns_snap_id_unchanged(self) -> None:
        for weird in ("W" * 64, "W" * 32, "😀" * 13, "漢字テスト" * 8, "plain-id"):
            self.assertEqual(dash.short_wave_label(weird), weird)

    def test_duplicate_wave5_disambiguated_ultra_short(self) -> None:
        seen: dict[str, int] = {}
        first = dash.short_wave_label(
            "2026-11-11-post-wave5", seen_counts=seen)
        second = dash.short_wave_label(
            "2026-11-12-post-wave5-darwin3", seen_counts=seen)
        self.assertEqual(first, "wave-5")
        self.assertNotEqual(second, first)
        self.assertLessEqual(len(second), len("wave-5") + 1)
        # Distinct and still ultra-short (e.g. "wave-5b").
        self.assertTrue(second.startswith("wave-5"))
        third = dash.short_wave_label(
            "2026-11-12-post-wave5-darwin3", seen_counts=seen)
        self.assertNotIn(third, (first, second))

    def test_snapshot_short_labels_share_counts(self) -> None:
        snaps = [
            {"id": "2026-11-09-pre-wave1"},
            {"id": "2026-11-11-post-wave5"},
            {"id": "2026-11-12-post-wave5-darwin3"},
            {"id": "2026-11-13-post-wave12-darwin3"},
        ]
        self.assertEqual(
            dash.snapshot_short_labels(snaps),
            ["baseline", "wave-5", "wave-5b", "wave-12"])

    def test_fallback_duplicates_do_not_consume_counts(self) -> None:
        seen: dict[str, int] = {}
        self.assertEqual(
            dash.short_wave_label("W" * 64, seen_counts=seen), "W" * 64)
        self.assertEqual(
            dash.short_wave_label("W" * 64, seen_counts=seen), "W" * 64)
        self.assertEqual(seen, {})

    def test_svg_trend_visible_short_title_full(self) -> None:
        history = _two_snapshot_history()
        svg = dash.svg_trend(history["snapshots"])
        # Visible short labels render; full ids stay in <title> tooltips.
        self.assertIn("baseline", svg)
        self.assertIn("wave-2", svg)
        self.assertIn("2026-11-09-pre-wave1 @ d860ad7db", svg)
        self.assertIn("2026-11-10-post-wave2 @ 000ccf3c7", svg)

    def test_mermaid_trend_uses_short_labels(self) -> None:
        history = _two_snapshot_history()
        block = dash.mermaid_trend_chart(history["snapshots"])
        self.assertIn('"baseline"', block)
        self.assertIn('"wave-2"', block)

    def test_mermaid_cell_and_dumbbell_use_short_labels(self) -> None:
        history = _two_snapshot_history()
        old = history["snapshots"][0]["cells"]
        new = history["snapshots"][1]["cells"]
        block = dash.mermaid_cell_chart(
            old, new, "2026-11-09-pre-wave1", "2026-11-10-post-wave2")
        self.assertIn("baseline vs wave-2", block)
        svg = dash.svg_dumbbell(
            old, new, "2026-11-09-pre-wave1", "2026-11-10-post-wave2")
        self.assertIn("baseline", svg)
        self.assertIn("wave-2", svg)
        self.assertIn("2026-11-09-pre-wave1", svg)
        self.assertIn("2026-11-10-post-wave2", svg)


class PerWaveOptimizationsTests(unittest.TestCase):
    def _history(self) -> dict:
        history = _two_snapshot_history()
        # Give the second snapshot a nofib geomean so the per-wave row
        # exercises all three geomean columns.
        history["snapshots"][1]["nofib_summary"] = {
            "benchmarks": {},
            "passed": 1,
            "total": 2,
            "geomean_ratio": 5.0,
            "category_geomeans": {},
        }
        return history

    def test_curated_summaries_cover_baseline_through_wave15(self) -> None:
        for key in ["baseline", "wave-2", "wave-3", "wave-4", "wave-5",
                    "wave-6", "wave-7", "wave-8", "wave-9", "wave-10",
                    "wave-11", "wave-12", "wave-13", "wave-14",
                    "wave-15"]:
            self.assertIn(key, dash.WAVE_OPTIMIZATIONS, f"missing {key}")
            self.assertTrue(
                dash.WAVE_OPTIMIZATIONS[key].strip(), f"empty {key}")
        # Spot-check anchored content (commit-linked waves + futures).
        self.assertIn("boxing closures", dash.WAVE_OPTIMIZATIONS["baseline"])
        self.assertIn("C2 cliff", dash.WAVE_OPTIMIZATIONS["wave-3"])
        self.assertIn("Montgomery", dash.WAVE_OPTIMIZATIONS["wave-12"])
        self.assertIn("RtsSwitchPoints", dash.WAVE_OPTIMIZATIONS["wave-13"])
        self.assertIn("SP_NO_PROMPTS", dash.WAVE_OPTIMIZATIONS["wave-14"])
        self.assertIn("PapSpecializer", dash.WAVE_OPTIMIZATIONS["wave-15"])

    def test_wave_summary_lookup_with_suffix_and_fallback(self) -> None:
        self.assertEqual(
            dash.wave_summary_for_label("wave-5b", fallback_label="x"),
            dash.WAVE_OPTIMIZATIONS["wave-5"])
        self.assertEqual(
            dash.wave_summary_for_label(
                "wave-99", fallback_label="future label"), "future label")

    def test_per_wave_rows_carry_geomeans_and_summaries(self) -> None:
        history = self._history()
        rows = dash.per_wave_rows(history["snapshots"])
        self.assertEqual([r["wave"] for r in rows], ["baseline", "wave-2"])
        self.assertEqual(rows[0]["commit"], "d860ad7db")
        self.assertIsNotNone(rows[0]["warm_geomean"])
        self.assertIsNotNone(rows[0]["cold_geomean"])
        self.assertEqual(rows[1]["nofib_geomean"], 5.0)
        self.assertIn("boxing closures", rows[0]["summary"])

    def test_markdown_per_wave_section(self) -> None:
        md = dash.render_markdown(self._history())
        self.assertIn("## Per-wave optimizations", md)
        self.assertIn("`baseline`", md)
        self.assertIn("`wave-2`", md)
        self.assertIn("`d860ad7db`", md)
        self.assertIn("`000ccf3c7`", md)

    def test_html_per_wave_section(self) -> None:
        html = dash.render_html(self._history())
        self.assertIn("Per-wave optimizations", html)
        self.assertIn("baseline", html)
        self.assertIn("wave-2", html)
        self.assertIn("d860ad7db", html)


def _nofib_snap(snap_id: str, ratios: dict[str, tuple[str, float]],
                passed: int = 4, total: int = 4) -> dict:
    benchmarks = {
        name: {"category": cat, "ratio": ratio}
        for name, (cat, ratio) in ratios.items()
    }
    by_cat: dict[str, list[float]] = {}
    for _name, (cat, ratio) in ratios.items():
        by_cat.setdefault(cat, []).append(ratio)
    return {
        "id": snap_id,
        "timestamp": "2026-11-10T00:00:00Z",
        "commit": "c",
        "label": snap_id,
        "suite_summary": {},
        "cells": {},
        "nofib_summary": {
            "benchmarks": benchmarks,
            "passed": passed,
            "total": total,
            "geomean_ratio": dash.safe_geomean(
                [r for _, r in ratios.values()]),
            "p10_ratio": 1.5,
            "p50_ratio": 2.5,
            "p90_ratio": 9.0,
            "category_geomeans": {
                cat: dash.safe_geomean(vals)
                for cat, vals in by_cat.items()
            },
        },
    }


class MergedNofibTests(unittest.TestCase):
    def _history(self) -> dict:
        ratios_a = {
            "a1": ("imaginary", 8.0), "a2": ("spectral", 6.0),
            "a3": ("shootout", 4.0), "a4": ("real", 3.0),
        }
        ratios_b = {
            "a1": ("imaginary", 4.0), "a2": ("spectral", 3.0),
            "a3": ("shootout", 2.0), "a4": ("real", 1.5),
        }
        return {
            "schema_version": 1, "scale": "log10",
            "snapshots": [
                _nofib_snap("2026-11-09-pre-wave1", ratios_a),
                _nofib_snap("2026-11-10-post-wave3", ratios_b),
            ],
        }

    def test_svg_nofib_kept_for_direct_callers(self) -> None:
        history = self._history()
        nofib = history["snapshots"][0]["nofib_summary"]
        svg = dash.svg_nofib(nofib)
        self.assertIn("<svg", svg)
        self.assertIn("imaginary", svg)

    def test_svg_nofib_merged_sublanes_and_geomean_ticks(self) -> None:
        history = self._history()
        svg = dash.svg_nofib_merged(history["snapshots"])
        self.assertIn("<svg", svg)
        # One sub-lane wave color per snapshot + short labels in tooltips.
        self.assertIn("baseline", svg)
        self.assertIn("wave-3", svg)
        # No dark-teal last-wave override: every wave (including the last)
        # renders a light, airy hue-rotated dot color.
        self.assertNotIn("#0f766e", svg)
        self.assertIn("geomean", svg)
        # Latest wave renders r="4"; earlier waves r="3.5".
        self.assertIn('r="4"', svg)
        self.assertIn('r="3.5"', svg)
        # Dimmer earlier waves + row-per-category labels.
        self.assertIn('opacity="0.55"', svg)
        self.assertIn('opacity="0.70"', svg)
        for cat in ("imaginary", "spectral", "shootout", "real"):
            self.assertIn(cat, svg)
        # Dark high-contrast geomean bars with white halo under-strokes.
        self.assertIn('class="geomean-tick"', svg)
        self.assertIn('stroke="#ffffff"', svg)

    def test_unified_markdown_single_section_with_table(self) -> None:
        md = dash.render_markdown(self._history())
        self.assertEqual(
            md.count("## 4 · nofib distribution across waves"), 1)
        self.assertNotIn("nofib log-scale summary", md)
        self.assertIn("`baseline`", md)
        self.assertIn("`wave-3`", md)
        self.assertIn("Passed/Total", md)
        self.assertIn("imaginary", md)
        self.assertIn("4/4", md)

    def test_unified_html_single_section_with_legend_and_table(self) -> None:
        html = dash.render_html(self._history())
        self.assertEqual(
            html.count("<h2>4 · nofib distribution across waves</h2>"), 1)
        self.assertNotIn("nofib distribution (", html)
        self.assertIn("baseline", html)
        self.assertIn("wave-3", html)
        self.assertIn('<span class="swatch"', html)
        self.assertIn("Passed/Total", html)
        self.assertIn("imaginary", html)
        self.assertIn("4/4", html)


class InlineFormattingTests(unittest.TestCase):
    """Optimizations column: code spans and $...$ math render inline."""

    def _wave_snapshots(self) -> list[dict]:
        waves = [
            "baseline", "wave-2", "wave-3", "wave-4", "wave-5",
            "wave-6", "wave-7", "wave-8", "wave-9", "wave-10",
            "wave-11", "wave-12", "wave-13", "wave-14", "wave-15",
        ]
        snaps: list[dict] = []
        for i, wave in enumerate(waves):
            if wave == "baseline":
                sid = "2026-11-09-pre-wave1"
            else:
                sid = "2026-11-10-post-wave" + wave.split("-")[1]
            snaps.append({
                "id": sid,
                "timestamp": f"2026-11-{10 + i:02d}T00:00:00Z",
                "commit": f"c{i:07d}",
                "label": wave,
                "suite_summary": {},
                "cells": {},
            })
        return snaps

    def test_format_inline_html_edge_cases(self) -> None:
        self.assertEqual(
            dash.format_inline_html("$O(1)$ `ThrowToWaitIndex`"),
            "<i>O</i>(1) <code>ThrowToWaitIndex</code>",
        )
        self.assertEqual(
            dash.format_inline_html("$10^{19}$"), "10<sup>19</sup>"
        )
        self.assertEqual(
            dash.format_inline_html("$10^{19 \\cdot 2^k}$"),
            "10<sup>19 \u00b7 2<sup>k</sup></sup>",
        )
        self.assertEqual(
            dash.format_inline_html("Scalar `b<N>$direct` entrypoints"),
            "Scalar <code>b&lt;N&gt;$direct</code> entrypoints",
        )
        self.assertEqual(
            dash.format_inline_html("`$direct` and `$pure`"),
            "<code>$direct</code> and <code>$pure</code>",
        )
        self.assertEqual(dash.format_inline_html("a `` b"), "a  b")
        self.assertNotIn("`", dash.format_inline_html("a `` b"))
        # Stray delimiters in malformed input never leak.
        self.assertNotIn("`", dash.format_inline_html("`unclosed"))
        self.assertNotIn("$", dash.format_inline_html("$O(1"))
        # Subscripts and leading big-O with operators.
        self.assertIn(
            "<sub>", dash.format_inline_html("$x_i$ and $x_{ij}$"))
        self.assertNotIn("$", dash.format_inline_html("$x_i$"))
        self.assertIn(
            "<i>O</i>(1)", dash.format_inline_html("$O(1)$"))

    def test_format_inline_markdown_edge_cases(self) -> None:
        self.assertEqual(
            dash.format_inline_markdown("$O(1)$ `ThrowToWaitIndex`"),
            "O(1) `ThrowToWaitIndex`",
        )
        self.assertEqual(
            dash.format_inline_markdown("$10^{19}$"), "10\u00b9\u2079"
        )
        md = dash.format_inline_markdown("$10^{19 \\cdot 2^k}$")
        self.assertNotIn("$", md)
        self.assertIn("\u00b7", md)
        self.assertEqual(
            dash.format_inline_markdown("Scalar `b<N>$direct` x `$pure`"),
            "Scalar `b<N>$direct` x `$pure`",
        )
        self.assertNotIn("$O(", dash.format_inline_markdown("$O(1)$"))
        self.assertNotIn(
            "$10^{", dash.format_inline_markdown("$10^{19}$"))

    def test_per_wave_html_has_no_raw_code_or_math(self) -> None:
        html = dash.render_per_wave_html(self._wave_snapshots())
        self.assertNotIn("`", html)
        self.assertNotIn("$O(", html)
        self.assertNotIn("$10", html)
        for token in (
            "<code>BigInteger</code>",
            "<code>b&lt;N&gt;$direct</code>",
            "<code>$pure</code>",
            "<i>O</i>(1)",
            "10<sup>19</sup>",
        ):
            self.assertIn(token, html)

    def test_per_wave_markdown_has_no_raw_math(self) -> None:
        md = dash.render_per_wave_markdown(self._wave_snapshots())
        self.assertNotIn("$O(", md)
        self.assertNotIn("$10^{", md)
        for token in ("`b<N>$direct`", "`$pure`"):
            self.assertIn(token, md)

    def test_all_wave_summaries_format_cleanly(self) -> None:
        for summary in dash.WAVE_OPTIMIZATIONS.values():
            html = dash.format_inline_html(summary)
            self.assertNotIn("`", html)
            self.assertNotIn("$O(", html)
            self.assertNotIn("$10", html)
            md = dash.format_inline_markdown(summary)
            self.assertNotIn("$O(", md)
            self.assertNotIn("$10^{", md)


class DumbbellSubParityTests(unittest.TestCase):
    """Sub-parity cells stay inside the plot region, right of row titles."""

    def _positions(self, svg: str) -> tuple[list[float], list[float]]:
        import re

        circles = [
            float(m) for m in re.findall(r'<circle cx="([0-9.]+)"', svg)
        ]
        texts = [
            float(m)
            for m in re.findall(r'<text x="([0-9.]+)"[^>]*>', svg)
        ]
        return circles, texts

    def test_sub_parity_geometry_and_ordering(self) -> None:
        import re

        for new_ratio in (0.61, 0.15):
            old = {"collatz:default": {"warm_ratio": 9.10}}
            new = {"collatz:default": {"warm_ratio": new_ratio}}
            svg = dash.svg_dumbbell(old, new, "pre", "post")
            circles = [
                float(m)
                for m in re.findall(r'<circle cx="([0-9.]+)"', svg)
            ]
            self.assertGreaterEqual(len(circles), 2)
            for cx in circles:
                self.assertGreaterEqual(
                    cx, 250.0, f"circle at {cx} overlaps row titles")
            # Value labels (per-cell ratio text) also stay right of titles.
            labels = [
                float(m) for m in re.findall(
                    r'<text x="([0-9.]+)"[^>]*>[0-9.]+x</text>', svg)
            ]
            self.assertTrue(labels)
            for x in labels:
                self.assertGreaterEqual(
                    x, 250.0, f"value label at {x} overlaps row titles")
            lo = dash._svg_log_lo(old, new)
            hi = dash._svg_log_hi(old, new)
            x_sub = dash._svg_log_x(new_ratio, 250.0, 540.0, lo=lo, hi=hi)
            x_par = dash._svg_log_x(1.0, 250.0, 540.0, lo=lo, hi=hi)
            x_big = dash._svg_log_x(9.10, 250.0, 540.0, lo=lo, hi=hi)
            self.assertLess(x_sub, x_par)
            self.assertLess(x_par, x_big)

    def test_parity_line_emphasized_and_lo_below_parity(self) -> None:
        old = {"collatz:default": {"warm_ratio": 9.10}}
        new = {"collatz:default": {"warm_ratio": 0.61}}
        self.assertLess(dash._svg_log_lo(old, new), 0.0)
        svg = dash.svg_dumbbell(old, new, "pre", "post")
        self.assertIn('stroke="#9ca3af" stroke-dasharray="3,3"', svg)
        self.assertIn("parity", svg)
        self.assertIn("dashed", svg)

    def test_multiplier_label_centered_under_post_circle(self) -> None:
        import re

        old = {"collatz:default": {"warm_ratio": 9.10}}
        new = {"collatz:default": {"warm_ratio": 0.63}}
        svg = dash.svg_dumbbell(old, new, "pre", "post")
        post_circle = re.search(
            r'<circle cx="([0-9.]+)" cy="([0-9.]+)" r="([0-9.]+)" fill="#0f766e"',
            svg,
        )
        self.assertIsNotNone(post_circle)
        cx = float(post_circle.group(1))
        cy = float(post_circle.group(2))
        cr = float(post_circle.group(3))
        val_text = re.search(
            r'<text x="([0-9.]+)" y="([0-9.]+)" text-anchor="middle"[^>]*>0\.63x</text>',
            svg,
        )
        self.assertIsNotNone(val_text)
        tx = float(val_text.group(1))
        ty = float(val_text.group(2))
        self.assertAlmostEqual(tx, cx, places=1)
        self.assertGreater(ty, cy + cr + 6.0)


class AbWarmMetricTests(unittest.TestCase):
    """Paired warm A/B metrics: geomeans and per-cell deltas."""

    def test_pct_change_sign_convention(self) -> None:
        self.assertAlmostEqual(dash.ab_pct_change(10.0, 9.57), -4.3, places=1)
        self.assertAlmostEqual(dash.ab_pct_change(10.0, 11.0), 10.0)

    def test_paired_geomean_and_cell_deltas(self) -> None:
        base = {
            "a:default": {"ratio": 10.0},
            "b:default": {"ratio": 40.0},
            "base-only:default": {"ratio": 5.0},
        }
        exp = {
            "a:default": {"ratio": 5.0},
            "b:default": {"ratio": 20.0},
            "exp-only:default": {"ratio": 7.0},
        }
        metric = dash.ab_warm_metric(base, exp)
        self.assertEqual(metric["paired"], 2)
        self.assertNotIn("base-only:default", metric["cells"])
        self.assertNotIn("exp-only:default", metric["cells"])
        self.assertAlmostEqual(
            metric["base_geomean"], dash.geomean([10.0, 40.0]))
        self.assertAlmostEqual(
            metric["exp_geomean"], dash.geomean([5.0, 20.0]))
        self.assertAlmostEqual(metric["pct_change"], -50.0)
        self.assertAlmostEqual(
            metric["cells"]["a:default"]["pct_change"], -50.0)
        self.assertAlmostEqual(
            metric["cells"]["b:default"]["pct_change"], -50.0)

    def test_unpaired_and_nonpositive_ratios_ignored(self) -> None:
        metric = dash.ab_warm_metric(
            {"a:default": {"ratio": 10.0}, "zero:default": {"ratio": 0.0}},
            {"a:default": {"ratio": 20.0}, "zero:default": {"ratio": 5.0}},
        )
        self.assertEqual(metric["paired"], 1)
        self.assertIn("a:default", metric["cells"])
        self.assertNotIn("zero:default", metric["cells"])

    def test_empty_pairing_has_none_geomeans(self) -> None:
        metric = dash.ab_warm_metric(
            {"a:default": {"ratio": 10.0}},
            {"b:default": {"ratio": 10.0}},
        )
        self.assertEqual(metric["paired"], 0)
        self.assertIsNone(metric["base_geomean"])
        self.assertIsNone(metric["exp_geomean"])
        self.assertIsNone(metric["pct_change"])
        self.assertEqual(metric["cells"], {})

    def test_graalvm_runtime_pairs_graal_cells(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base_path = tmp_path / "base.json"
            exp_path = tmp_path / "exp.json"

            def cell(ratio: float) -> dict:
                return {
                    "benchmark": "fib", "variant": "default",
                    "mode": "warm-jit", "runtime": "graalvm",
                    "blocks": 3, "native_blocks": 3, "jvm_blocks": 3,
                    "native_mean_ns": 1_000_000.0,
                    "jvm_mean_ns": 1_000_000.0 * ratio,
                    "ratio": ratio, "classification": "regression",
                }

            base_path.write_text(
                json.dumps({"cells": [cell(10.0)]}), encoding="utf-8")
            exp_path.write_text(
                json.dumps({"cells": [cell(9.0)]}), encoding="utf-8")
            metric = dash.ab_compute_warm_metric(
                base_path, exp_path, "graalvm")
            self.assertEqual(metric["paired"], 1)
            self.assertAlmostEqual(metric["pct_change"], -10.0)
            temurin_metric = dash.ab_compute_warm_metric(
                base_path, exp_path, "temurin")
            self.assertEqual(temurin_metric["paired"], 0)


class AbNofibMetricTests(unittest.TestCase):
    """Paired NoFib A/B metrics over common byte-identical benchmarks."""

    def _result(self, benchmark: str, ratio: float,
                ok: bool = True) -> dict:
        return {
            "benchmark": benchmark, "category": "shootout", "ok": ok,
            "status": (
                "ok (byte-identical)" if ok else "blocked: jvm-run-failed"),
            "ratio_jvm_native": ratio,
        }

    def test_pairs_on_common_benchmarks_only(self) -> None:
        base = {"results": [
            self._result("fasta", 6.0),
            self._result("k-nucleotide", 30.0),
            self._result("base-only", 5.0),
        ]}
        exp = {"results": [
            self._result("fasta", 5.4),
            self._result("k-nucleotide", 30.0),
            self._result("exp-only", 7.0),
        ]}
        metric = dash.ab_nofib_metric(base, exp)
        self.assertEqual(metric["paired"], 2)
        self.assertIn("fasta", metric["benchmarks"])
        self.assertIn("k-nucleotide", metric["benchmarks"])
        self.assertNotIn("base-only", metric["benchmarks"])
        self.assertNotIn("exp-only", metric["benchmarks"])
        self.assertAlmostEqual(
            metric["benchmarks"]["fasta"]["pct_change"], -10.0)
        self.assertAlmostEqual(
            metric["base_geomean"], dash.geomean([6.0, 30.0]))
        self.assertAlmostEqual(
            metric["pct_change"],
            (dash.geomean([5.4, 30.0]) / dash.geomean([6.0, 30.0]) - 1.0)
            * 100.0,
        )

    def test_oracle_failed_results_never_paired(self) -> None:
        base = {"results": [self._result("fasta", 6.0)]}
        exp = {"results": [self._result("fasta", 0.5, ok=False)]}
        metric = dash.ab_nofib_metric(base, exp)
        self.assertEqual(metric["paired"], 0)
        self.assertIsNone(metric["pct_change"])


class AbUpsertTests(unittest.TestCase):
    """A/B upsert: id-keyed replacement with id ordering."""

    def _entry(self, exp_id: str, **overrides) -> dict:
        entry = {
            "id": exp_id, "label": exp_id, "commit": "abc1234",
            "timestamp": "2026-11-14T00:00:00Z",
            "verdict": "opt-in", "notes": "n",
        }
        entry.update(overrides)
        return entry

    def test_upsert_orders_by_id(self) -> None:
        history: dict = {
            "schema_version": 1, "scale": "log10", "snapshots": []}
        dash.upsert_ab_experiment(history, self._entry("iso-02b-x"))
        dash.upsert_ab_experiment(history, self._entry("iso-01-x"))
        self.assertEqual(
            [e["id"] for e in history["ab_experiments"]],
            ["iso-01-x", "iso-02b-x"],
        )

    def test_upsert_replaces_same_id_keeping_single_row(self) -> None:
        history: dict = {
            "schema_version": 1, "scale": "log10", "snapshots": []}
        dash.upsert_ab_experiment(history, self._entry("iso-01-x"))
        dash.upsert_ab_experiment(
            history, self._entry("iso-01-x", verdict="promote"))
        self.assertEqual(len(history["ab_experiments"]), 1)
        self.assertEqual(
            history["ab_experiments"][0]["verdict"], "promote")

    def test_upsert_rejects_bad_verdict(self) -> None:
        history: dict = {
            "schema_version": 1, "scale": "log10", "snapshots": []}
        with self.assertRaises(ValueError):
            dash.upsert_ab_experiment(
                history, self._entry("iso-01-x", verdict="maybe"))

    def test_key_deltas_pick_winner_and_loser(self) -> None:
        entry = {
            "temurin_warm": {"cells": {
                "win:default": {
                    "base_ratio": 10.0, "exp_ratio": 8.0,
                    "pct_change": -20.0},
                "lose:default": {
                    "base_ratio": 10.0, "exp_ratio": 12.0,
                    "pct_change": 20.0},
            }},
        }
        deltas = dash.ab_key_deltas(entry)
        assert deltas is not None
        (winner, winner_pct), (loser, loser_pct) = deltas
        self.assertEqual(winner, "win:default")
        self.assertAlmostEqual(winner_pct, -20.0)
        self.assertEqual(loser, "lose:default")
        self.assertAlmostEqual(loser_pct, 20.0)
        self.assertIsNone(dash.ab_key_deltas({}))


class AbCliIngestTests(unittest.TestCase):
    """--ingest-ab end to end: metrics, idempotence, snapshots untouched."""

    def _write_warm(self, path: Path, ratio: float) -> None:
        path.write_text(json.dumps({"cells": [{
            "benchmark": "fib", "variant": "default", "mode": "warm-jit",
            "runtime": "temurin", "blocks": 3, "native_blocks": 3,
            "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
            "jvm_mean_ns": 1_000_000.0 * ratio, "ratio": ratio,
            "classification": "regression",
        }]}), encoding="utf-8")

    def test_ingest_ab_roundtrip_and_idempotent_reingest(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            base_path = tmp_path / "base.json"
            exp_path = tmp_path / "exp.json"
            self._write_warm(base_path, 10.0)
            self._write_warm(exp_path, 9.0)
            argv = [
                "--history", str(history_path),
                "--ingest-ab", "iso-99-demo",
                "--ab-label", "demo",
                "--ab-commit", "deadbee",
                "--ab-verdict", "promote",
                "--ab-notes", "demo notes",
                "--ab-timestamp", "2026-11-14T00:00:00Z",
                "--ab-base-temurin-warm", str(base_path),
                "--ab-exp-temurin-warm", str(exp_path),
            ]
            self.assertEqual(dash.main(argv), 0)
            self.assertEqual(dash.main(argv), 0)
            history = dash.load_history(history_path)
            self.assertEqual(history["snapshots"], [])
            (entry,) = history["ab_experiments"]
            self.assertEqual(entry["id"], "iso-99-demo")
            self.assertEqual(entry["verdict"], "promote")
            self.assertEqual(entry["temurin_warm"]["paired"], 1)
            self.assertAlmostEqual(
                entry["temurin_warm"]["pct_change"], -10.0)
            self.assertNotIn("graal_warm", entry)

    def test_ingest_ab_rejects_half_metric_pair(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base_path = tmp_path / "base.json"
            self._write_warm(base_path, 10.0)
            rc = dash.main([
                "--history", str(tmp_path / "perf-history.json"),
                "--ingest-ab", "iso-99-demo",
                "--ab-base-temurin-warm", str(base_path),
            ])
            self.assertEqual(rc, 2)

    def test_ingest_ab_rejects_bad_verdict(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            with self.assertRaises(SystemExit) as ctx:
                dash.main([
                    "--history", str(tmp_path / "perf-history.json"),
                    "--ingest-ab", "iso-99-demo",
                    "--ab-verdict", "maybe",
                ])
            self.assertNotEqual(ctx.exception.code, 0)

    def test_load_history_validates_ab_verdicts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            bad = tmp_path / "bad.json"
            bad.write_text(json.dumps({
                "schema_version": 1, "scale": "log10", "snapshots": [],
                "ab_experiments": [{"id": "x", "verdict": "maybe"}],
            }), encoding="utf-8")
            with self.assertRaises(ValueError):
                dash.load_history(bad)


class AbRenderTests(unittest.TestCase):
    """A/B Markdown + HTML rendering, and silence when absent."""

    def _history(self) -> dict:
        history = _two_snapshot_history()
        dash.upsert_ab_experiment(history, {
            "id": "iso-99-demo", "label": "demo `flag`",
            "commit": "deadbee", "timestamp": "2026-11-14T00:00:00Z",
            "verdict": "promote", "notes": "speeds up `fib:default`",
            "temurin_warm": {
                "paired": 1, "base_geomean": 10.0, "exp_geomean": 9.0,
                "pct_change": -10.0,
                "cells": {"fib:default": {
                    "base_ratio": 10.0, "exp_ratio": 9.0,
                    "pct_change": -10.0}},
            },
            "temurin_nofib": {
                "paired": 1, "base_geomean": 6.0, "exp_geomean": 5.4,
                "pct_change": -10.0,
                "benchmarks": {"fasta": {
                    "base_ratio": 6.0, "exp_ratio": 5.4,
                    "pct_change": -10.0}},
            },
        })
        return history

    def test_markdown_section_columns_and_verdict(self) -> None:
        md = dash.render_markdown(self._history())
        self.assertIn("## Isolated & Feature-Toggle A/B Experiments", md)
        for column in (
            "Temurin Warm (Base -> Exp, Δ%)",
            "GraalVM Warm (Base -> Exp, Δ%)",
            "Temurin NoFib (Base -> Exp, Δ%)",
            "GraalVM NoFib (Base -> Exp, Δ%)",
            "Verdict",
            "Reconsider when",
            "Key Cell Deltas / Notes",
        ):
            self.assertIn(column, md)
        self.assertIn("`iso-99-demo`", md)
        self.assertIn("**PROMOTE**", md)
        self.assertIn("`fib:default` -10.0%", md)
        self.assertIn("speeds up `fib:default`", md)

    def test_html_section_badges_chart_and_code(self) -> None:
        html = dash.render_html(self._history())
        self.assertIn("Isolated &amp; Feature-Toggle A/B Experiments", html)
        self.assertIn("PROMOTE", html)
        self.assertIn("background:#dcfce7", html)
        self.assertIn("<code>flag</code>", html)
        self.assertIn("<code>fib:default</code>", html)
        self.assertIn("A/B percent change diverging chart", html)
        self.assertIn("-10.0%", html)
        svg = dash.svg_ab_diverging(
            self._history()["ab_experiments"])
        self.assertIn("<svg", svg)
        self.assertIn("<rect", svg)
        # Speedup bar sits left of the 0% center line.
        rect_x = float(__import__("re").search(
            r'<rect x="([0-9.]+)"', svg).group(1))  # type: ignore[union-attr]
        center = float(__import__("re").search(
            r'<line x1="([0-9.]+)"[^>]*stroke-dasharray', svg).group(1))  # type: ignore[union-attr]
        self.assertLess(rect_x, center)

    def test_reject_and_opt_in_badges(self) -> None:
        for verdict, color in (
            ("reject", "#fee2e2"), ("opt-in", "#fef3c7")):
            badge = dash._ab_verdict_badge_html(verdict)
            self.assertIn(verdict.upper(), badge)
            self.assertIn(color, badge)

    def test_no_ab_section_when_absent_or_empty(self) -> None:
        plain = _two_snapshot_history()
        self.assertNotIn("ab_experiments", plain)
        for history in (plain, {**plain, "ab_experiments": []}):
            self.assertNotIn(
                "Isolated & Feature-Toggle A/B",
                dash.render_markdown(history),
            )
            self.assertNotIn(
                "Isolated &amp; Feature-Toggle A/B",
                dash.render_html(history),
            )
            self.assertEqual(dash.render_ab_markdown([]), "")
            self.assertEqual(
                dash.render_ab_html([]), "")

    def test_cli_render_flag_emits_ab_section(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            base_path = tmp_path / "base.json"
            exp_path = tmp_path / "exp.json"
            base_path.write_text(json.dumps({"cells": [{
                "benchmark": "fib", "variant": "default",
                "mode": "warm-jit", "runtime": "graalvm",
                "blocks": 3, "native_blocks": 3, "jvm_blocks": 3,
                "native_mean_ns": 1_000_000.0,
                "jvm_mean_ns": 25_000_000.0, "ratio": 25.0,
                "classification": "regression",
            }]}), encoding="utf-8")
            exp_path.write_text(json.dumps({"cells": [{
                "benchmark": "fib", "variant": "default",
                "mode": "warm-jit", "runtime": "graalvm",
                "blocks": 3, "native_blocks": 3, "jvm_blocks": 3,
                "native_mean_ns": 1_000_000.0,
                "jvm_mean_ns": 20_000_000.0, "ratio": 20.0,
                "classification": "regression",
            }]}), encoding="utf-8")
            md_out = tmp_path / "PERF-DASHBOARD.md"
            html_out = tmp_path / "perf-dashboard.html"
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-ab", "iso-99-graal",
                "--ab-verdict", "reject",
                "--ab-base-graal-warm", str(base_path),
                "--ab-exp-graal-warm", str(exp_path),
                "--render",
                "--md-out", str(md_out),
                "--html-out", str(html_out),
            ])
            self.assertEqual(rc, 0)
            md_text = md_out.read_text(encoding="utf-8")
            html_text = html_out.read_text(encoding="utf-8")
            self.assertIn(
                "## Isolated & Feature-Toggle A/B Experiments", md_text)
            self.assertIn("**REJECT**", md_text)
            self.assertIn("Isolated &amp; Feature-Toggle A/B", html_text)
            self.assertIn("Reconsider when", md_text)
            self.assertIn("Reconsider when", html_text)

    def test_reconsider_when_column_cli_override_and_centered_wide_table(
        self,
    ) -> None:
        # 1. Every recorded experiment in docs/reports/perf-history.json has a
        #    curated architectural reconsideration trigger.
        real_history = dash.load_history(dash.DEFAULT_HISTORY)
        ab_entries = real_history.get("ab_experiments", [])
        self.assertGreaterEqual(len(ab_entries), 19)
        for entry in ab_entries:
            exp_id = entry["id"]
            self.assertIn(
                exp_id,
                dash.AB_RECONSIDER_TRIGGERS,
                f"missing curated AB_RECONSIDER_TRIGGERS entry for {exp_id}",
            )
            trigger = dash.ab_reconsider_when(entry)
            self.assertTrue(trigger.strip())

        # 2. HTML renders centered wide wrapper + table class + code formatting.
        history = self._history()
        history["ab_experiments"][0]["reconsider_when"] = (
            "Reconsider after `JstgOpt` `TmcLoop` pass"
        )
        md = dash.render_markdown(history)
        html = dash.render_html(history)
        self.assertIn("Reconsider after `JstgOpt` `TmcLoop` pass", md)
        self.assertIn(
            "Reconsider after <code>JstgOpt</code> <code>TmcLoop</code> pass",
            html,
        )
        self.assertIn('<div class="ab-table-wrap"><table class="ab-table">', html)
        self.assertIn(".ab-table-wrap { max-width: 1760px;", html)
        self.assertIn("margin: 16px auto;", html)
        self.assertIn("table.ab-table { width: 100%; margin: 0 auto; }", html)
        self.assertIn("<tbody class='ab-entry' data-ab-id='", html)
        self.assertIn("class='ab-exp' colspan='2' title='ID: ", html)
        self.assertIn("<span class='ab-field-label'>Temurin Warm</span>", html)
        self.assertIn("<span class='ab-field-label'>GraalVM Warm</span>", html)
        self.assertIn("<span class='ab-field-label'>Temurin NoFib</span>", html)
        self.assertIn("<span class='ab-field-label'>GraalVM NoFib</span>", html)
        self.assertIn("class='ab-reconsider' colspan='4'", html)
        self.assertIn("class='ab-notes' colspan='4'", html)
        self.assertIn(".ab-drift-popover", html)

        # 3. CLI --ab-reconsider-when round-trips and survives subsequent
        #    re-ingest when --ab-reconsider-when is omitted; non-string fails.
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            rc1 = dash.main([
                "--history", str(history_path),
                "--ingest-ab", "iso-88-custom",
                "--ab-verdict", "opt-in",
                "--ab-reconsider-when", "After `Wave 30` cross-JAR unfoldings",
            ])
            self.assertEqual(rc1, 0)
            loaded = dash.load_history(history_path)
            self.assertEqual(
                loaded["ab_experiments"][0]["reconsider_when"],
                "After `Wave 30` cross-JAR unfoldings",
            )
            rc2 = dash.main([
                "--history", str(history_path),
                "--ingest-ab", "iso-88-custom",
                "--ab-verdict", "opt-in",
                "--ab-notes", "updated note",
            ])
            self.assertEqual(rc2, 0)
            loaded2 = dash.load_history(history_path)
            self.assertEqual(
                loaded2["ab_experiments"][0]["reconsider_when"],
                "After `Wave 30` cross-JAR unfoldings",
            )
            with self.assertRaises(ValueError):
                dash.upsert_ab_experiment(
                    loaded2,
                    {
                        "id": "iso-bad",
                        "timestamp": "2026-11-16T00:00:00Z",
                        "commit": "abc",
                        "label": "bad",
                        "verdict": "opt-in",
                        "notes": "",
                        "reconsider_when": 123,  # type: ignore[dict-item]
                    },
                )


class WaveMetadataTests(unittest.TestCase):
    """Wave 22-gate/22c registration and topological wave order."""

    def test_metadata_covers_all_waves_in_topological_order(self) -> None:
        for wave in ["baseline", "wave-1", "wave-22-gate", "wave-22",
                     "wave-22a", "wave-22b", "wave-22c",
                     "wave-23", "wave-33"]:
            self.assertIn(wave, dash.WAVE_METADATA, f"missing {wave}")
        for wave in [f"wave-{n}" for n in range(2, 34)]:
            self.assertIn(wave, dash.WAVE_METADATA, f"missing {wave}")
        self.assertEqual(sorted(dash.WAVE_METADATA), sorted(dash.WAVE_ORDER))
        self.assertEqual(len(set(dash.WAVE_ORDER)), len(dash.WAVE_ORDER))
        orders = [dash.WAVE_METADATA[w]["order"] for w in dash.WAVE_ORDER]
        self.assertEqual(orders, list(range(len(orders))))
        self.assertLess(
            dash.WAVE_METADATA["wave-22-gate"]["order"],
            dash.WAVE_METADATA["wave-22a"]["order"])
        self.assertLess(
            dash.WAVE_METADATA["wave-22a"]["order"],
            dash.WAVE_METADATA["wave-22b"]["order"])
        self.assertLess(
            dash.WAVE_METADATA["wave-22b"]["order"],
            dash.WAVE_METADATA["wave-22c"]["order"])
        self.assertLess(
            dash.WAVE_METADATA["wave-22c"]["order"],
            dash.WAVE_METADATA["wave-23"]["order"])

    def test_short_labels_map_wave22_variants(self) -> None:
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave22-gate"),
            "wave-22-gate")
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave22c"), "wave-22c")
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave22a"), "wave-22a")
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave22b"), "wave-22b")
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave22"), "wave-22")
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave23"), "wave-23")
        self.assertEqual(
            dash.short_wave_label("2026-11-14-post-wave33"), "wave-33")
        seen: dict[str, int] = {}
        self.assertEqual(
            dash.short_wave_label(
                "2026-11-14-post-wave22c-darwin3", seen_counts=seen),
            "wave-22c")
        self.assertEqual(
            dash.short_wave_label("2026-11-09-pre-wave1"), "baseline")
        self.assertEqual(
            dash.short_wave_label("2026-11-10-post-wave2"), "wave-2")

    def test_new_wave_summaries_registered(self) -> None:
        for wave in ("wave-22-gate", "wave-22a", "wave-22b", "wave-22c"):
            self.assertTrue(dash.WAVE_OPTIMIZATIONS[wave].strip())
            self.assertEqual(
                dash.wave_summary_for_label(wave),
                dash.WAVE_OPTIMIZATIONS[wave])
        self.assertIn("falsification",
                      dash.WAVE_OPTIMIZATIONS["wave-22-gate"])
        self.assertIn("harness", dash.WAVE_OPTIMIZATIONS["wave-22c"])
        self.assertEqual(
            dash.wave_summary_for_label("wave-5b", fallback_label="x"),
            dash.WAVE_OPTIMIZATIONS["wave-5"])
        self.assertEqual(
            dash.wave_summary_for_label("wave-99", fallback_label="fb"), "fb")


def _warm_raw_cell(benchmark: str, *, ratio: float | None = None,
                   jvm_ms: float | None = None,
                   native_ms: float | None = None,
                   blocks: int = 3, jvm_blocks: int = 3,
                   native_blocks: int = 3,
                   classification: str = "regression",
                   runtime: str = "temurin",
                   mode: str = "warm-jit") -> dict:
    entry: dict = {
        "benchmark": benchmark, "variant": "default", "mode": mode,
        "runtime": runtime, "blocks": blocks,
        "native_blocks": native_blocks, "jvm_blocks": jvm_blocks,
        "classification": classification,
    }
    entry["ratio"] = ratio
    entry["jvm_mean_ns"] = jvm_ms * 1e6 if jvm_ms is not None else None
    entry["native_mean_ns"] = (
        native_ms * 1e6 if native_ms is not None else None)
    return entry


def _write_cells(path: Path, cells: list[dict]) -> Path:
    path.write_text(json.dumps({"cells": cells}), encoding="utf-8")
    return path


class AbCrashDetectionTests(unittest.TestCase):
    """Unilaterally crashed/dropped cells are recorded, never dropped."""

    def _iso08_files(self, tmp: Path) -> tuple[Path, Path]:
        base = _write_cells(tmp / "base.json", [
            _warm_raw_cell("nqueens", ratio=9.35, jvm_ms=27.0,
                           native_ms=2.887),
            _warm_raw_cell("collatz", ratio=0.62, jvm_ms=1.9,
                           native_ms=3.06),
        ])
        exp = _write_cells(tmp / "exp.json", [
            _warm_raw_cell("nqueens", ratio=None, jvm_ms=None,
                           native_ms=2.900, blocks=1, jvm_blocks=0,
                           classification="unresolved",
                           native_blocks=3),
            _warm_raw_cell("collatz", ratio=0.60, jvm_ms=1.84,
                           native_ms=3.06),
        ])
        return base, exp

    def test_crashed_cell_recorded_not_silently_dropped(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base, exp = self._iso08_files(Path(tmp))
            metric = dash.ab_compute_warm_metric(base, exp, "temurin")
            self.assertEqual(metric["paired"], 1)
            self.assertIn("collatz:default", metric["cells"])
            self.assertNotIn("nqueens:default", metric["cells"])
            self.assertEqual(metric["crashed_or_dropped_cells"],
                             ["nqueens:default"])
            self.assertTrue(metric["has_crashes"])

    def test_subset_cells_never_attempted_are_not_crashes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base = _write_cells(tmp_path / "base.json", [
                _warm_raw_cell("collatz", ratio=0.62, jvm_ms=1.9,
                               native_ms=3.06),
                _warm_raw_cell("base-only", ratio=5.0, jvm_ms=5.0,
                               native_ms=1.0),
            ])
            exp = _write_cells(tmp_path / "exp.json", [
                _warm_raw_cell("collatz", ratio=0.60, jvm_ms=1.84,
                               native_ms=3.06),
            ])
            metric = dash.ab_compute_warm_metric(base, exp, "temurin")
            self.assertEqual(metric["paired"], 1)
            self.assertEqual(metric["crashed_or_dropped_cells"], [])
            self.assertFalse(metric["has_crashes"])

    def _nofib_result(self, benchmark: str, ratio: float | None,
                      ok: bool = True,
                      native_ms: float | None = None,
                      jvm_ms: float | None = None) -> dict:
        return {
            "benchmark": benchmark, "category": "real", "ok": ok,
            "status": ("ok (byte-identical)" if ok
                       else "blocked: jvm-run-failed"),
            "ratio_jvm_native": ratio,
            "native_ms_median": native_ms,
            "jvm_ms_median": jvm_ms,
        }

    def test_nofib_crash_recorded_with_native_present(self) -> None:
        base = {"results": [
            self._nofib_result("fasta", 6.0, native_ms=100.0, jvm_ms=600.0),
            self._nofib_result("rewrite", 5.0, native_ms=60.0, jvm_ms=300.0),
            self._nofib_result("veritas", 8.0, native_ms=90.0, jvm_ms=720.0),
        ]}
        exp = {"results": [
            self._nofib_result("fasta", 5.4, native_ms=100.0, jvm_ms=540.0),
            self._nofib_result("rewrite", None, ok=False, native_ms=338.0,
                               jvm_ms=None),
        ]}
        metric = dash.ab_nofib_metric(base, exp)
        self.assertEqual(metric["paired"], 1)
        self.assertIn("fasta", metric["benchmarks"])
        self.assertEqual(metric["crashed_or_dropped_cells"], ["rewrite"])
        self.assertTrue(metric["has_crashes"])


class AbJvmDeltaDriftTests(unittest.TestCase):
    """Direct JVM deltas and >2% native drift flagging (audit section 2.1)."""

    def _thunk_sieve(self) -> tuple[dict, dict]:
        base = {"thunk-sieve:default": {
            "native_ms": 1.615, "jvm_ms": 24.390,
            "ratio": 24.390 / 1.615}}
        exp = {"thunk-sieve:default": {
            "native_ms": 1.338, "jvm_ms": 24.201,
            "ratio": 24.201 / 1.338}}
        return base, exp

    def test_thunk_sieve_synthetic_reproducer(self) -> None:
        base, exp = self._thunk_sieve()
        metric = dash.ab_warm_metric(base, exp)
        self.assertEqual(metric["paired"], 1)
        cell = metric["cells"]["thunk-sieve:default"]
        self.assertAlmostEqual(cell["jvm_pct_change"], -0.78, places=1)
        self.assertAlmostEqual(metric["jvm_ms_delta_pct"], -0.78, places=1)
        self.assertAlmostEqual(metric["jvm_ms_geomean_base"], 24.390)
        self.assertAlmostEqual(metric["jvm_ms_geomean_exp"], 24.201)
        self.assertAlmostEqual(cell["native_drift_pct"], -17.2, places=1)
        self.assertEqual(metric["native_drift_cells"],
                         ["thunk-sieve:default"])
        self.assertAlmostEqual(
            metric["native_ms_max_abs_drift_pct"], 17.15, places=1)
        self.assertFalse(metric["shared_native"])
        self.assertGreater(metric["pct_change"], 0)

    def test_small_drift_not_flagged(self) -> None:
        metric = dash.ab_warm_metric(
            {"a:default": {"native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0}},
            {"a:default": {"native_ms": 1.01, "jvm_ms": 9.0, "ratio": 8.91}})
        self.assertEqual(metric["native_drift_cells"], [])
        self.assertAlmostEqual(metric["native_ms_max_abs_drift_pct"], 1.0)

    def test_shared_native_auto_detect_and_override(self) -> None:
        cell = {"native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0}
        same = dash.ab_warm_metric(
            {"a:default": dict(cell)}, {"a:default": dict(cell)})
        self.assertTrue(same["shared_native"])
        other = dict(cell, jvm_ms=9.0, ratio=9.0, native_ms=1.01)
        drifted = dash.ab_warm_metric(
            {"a:default": dict(cell)}, {"a:default": other})
        self.assertFalse(drifted["shared_native"])
        forced = dash.ab_warm_metric(
            {"a:default": dict(cell)}, {"a:default": other},
            shared_native=True)
        self.assertTrue(forced["shared_native"])

    def test_nofib_direct_jvm_delta_and_drift(self) -> None:
        base = {"results": [{
            "benchmark": "fasta", "category": "shootout", "ok": True,
            "status": "ok (byte-identical)", "ratio_jvm_native": 6.0,
            "native_ms_median": 100.0, "jvm_ms_median": 600.0,
        }]}
        exp = {"results": [{
            "benchmark": "fasta", "category": "shootout", "ok": True,
            "status": "ok (byte-identical)", "ratio_jvm_native": 5.4,
            "native_ms_median": 90.0, "jvm_ms_median": 486.0,
        }]}
        metric = dash.ab_nofib_metric(base, exp)
        self.assertAlmostEqual(metric["jvm_ms_delta_pct"], -19.0)
        self.assertEqual(metric["native_drift_cells"], ["fasta"])
        self.assertFalse(metric["shared_native"])


class AbFailClosedTests(unittest.TestCase):
    """--ab-verdict promote refuses crash-carrying experiments (exit 2)."""

    def _files(self, tmp: Path) -> tuple[Path, Path]:
        base = _write_cells(tmp / "base.json", [
            _warm_raw_cell("nqueens", ratio=9.35, jvm_ms=27.0,
                           native_ms=2.887),
            _warm_raw_cell("collatz", ratio=0.62, jvm_ms=1.9,
                           native_ms=3.06),
        ])
        exp = _write_cells(tmp / "exp.json", [
            _warm_raw_cell("nqueens", ratio=None, jvm_ms=None,
                           native_ms=2.900, blocks=1, jvm_blocks=0,
                           classification="unresolved",
                           native_blocks=3),
            _warm_raw_cell("collatz", ratio=0.60, jvm_ms=1.84,
                           native_ms=3.06),
        ])
        return base, exp

    def _ingest(self, tmp: Path, verdict: str,
                extra: list[str] | None = None) -> tuple[int, str, Path]:
        base, exp = self._files(tmp)
        history_path = tmp / "perf-history.json"
        argv = [
            "--history", str(history_path),
            "--ingest-ab", "iso-08-synth",
            "--ab-verdict", verdict,
            "--ab-base-temurin-warm", str(base),
            "--ab-exp-temurin-warm", str(exp),
        ]
        if extra:
            argv += extra
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = dash.main(argv)
        return rc, err.getvalue(), history_path

    def test_promote_refused_with_exit_2_and_diagnostic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rc, err, history_path = self._ingest(Path(tmp), "promote")
            self.assertEqual(rc, 2)
            self.assertIn("CRASHED / INVALID", err)
            self.assertIn("nqueens:default", err)
            history = dash.load_history(history_path)
            self.assertNotIn("ab_experiments", history)

    def test_reject_allowed_with_crash_badge_visible(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rc, _err, history_path = self._ingest(Path(tmp), "reject")
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (entry,) = history["ab_experiments"]
            self.assertEqual(entry["verdict"], "reject")
            self.assertEqual(entry["crashed_or_dropped_cells"],
                             ["nqueens:default"])
            self.assertTrue(entry["has_crashes"])
            md = dash.render_markdown(history)
            self.assertIn("CRASHED / INVALID (`nqueens:default`)", md)
            html = dash.render_html(history)
            self.assertIn("CRASHED / INVALID", html)
            self.assertIn("<code>nqueens:default</code>", html)

    def test_opt_in_allowed_with_crash_recorded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rc, _err, history_path = self._ingest(Path(tmp), "opt-in")
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (entry,) = history["ab_experiments"]
            self.assertTrue(entry["has_crashes"])

    def test_clean_promote_still_ingestible(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base = _write_cells(tmp_path / "base.json", [
                _warm_raw_cell("collatz", ratio=0.62, jvm_ms=1.9,
                               native_ms=3.06),
            ])
            exp = _write_cells(tmp_path / "exp.json", [
                _warm_raw_cell("collatz", ratio=0.60, jvm_ms=1.84,
                               native_ms=3.06),
            ])
            history_path = tmp_path / "perf-history.json"
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-ab", "iso-clean",
                "--ab-verdict", "promote",
                "--ab-base-temurin-warm", str(base),
                "--ab-exp-temurin-warm", str(exp),
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (entry,) = history["ab_experiments"]
            self.assertFalse(entry["has_crashes"])
            self.assertEqual(entry["crashed_or_dropped_cells"], [])

    def test_shared_native_flag_recorded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base = _write_cells(tmp_path / "base.json", [
                _warm_raw_cell("collatz", ratio=0.62, jvm_ms=1.9,
                               native_ms=3.06),
            ])
            exp = _write_cells(tmp_path / "exp.json", [
                _warm_raw_cell("collatz", ratio=0.60, jvm_ms=1.84,
                               native_ms=3.10),
            ])
            history_path = tmp_path / "perf-history.json"
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-ab", "iso-shared",
                "--ab-verdict", "opt-in",
                "--ab-shared-native",
                "--ab-base-temurin-warm", str(base),
                "--ab-exp-temurin-warm", str(exp),
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (entry,) = history["ab_experiments"]
            self.assertTrue(entry["ab_shared_native"])
            self.assertTrue(entry["temurin_warm"]["shared_native"])
            md = dash.render_markdown(history)
            self.assertIn("shared native", md)


class AbRenderBadgesTests(unittest.TestCase):
    """CRASHED / JVM delta / drift badges render in MD and HTML."""

    def _entry(self) -> dict:
        return {
            "id": "iso-08-synth", "label": "synth",
            "commit": "deadbee", "timestamp": "2026-11-14T00:00:00Z",
            "verdict": "reject", "notes": "synthetic ISO-08",
            "temurin_warm": {
                "paired": 1, "base_geomean": 0.62, "exp_geomean": 0.60,
                "pct_change": -3.2,
                "jvm_ms_geomean_base": 1.9, "jvm_ms_geomean_exp": 1.84,
                "jvm_ms_delta_pct": -3.16,
                "native_ms_max_abs_drift_pct": 17.15,
                "native_drift_cells": ["thunk-sieve:default"],
                "shared_native": False,
                "crashed_or_dropped_cells": ["nqueens:default"],
                "has_crashes": True,
                "cells": {
                    "collatz:default": {
                        "base_ratio": 0.62, "exp_ratio": 0.60,
                        "pct_change": -3.2,
                        "base_jvm_ms": 1.9, "exp_jvm_ms": 1.84,
                        "jvm_pct_change": -3.16,
                        "base_native_ms": 3.06, "exp_native_ms": 3.06,
                        "native_drift_pct": 0.0,
                    },
                },
            },
        }

    def test_markdown_badges(self) -> None:
        history = _two_snapshot_history()
        dash.upsert_ab_experiment(history, self._entry())
        md = dash.render_markdown(history)
        self.assertIn("CRASHED / INVALID (`nqueens:default`)", md)
        self.assertIn("JVM", md)
        self.assertIn("native drift >2% (`thunk-sieve:default`)", md)

    def test_html_badges(self) -> None:
        history = _two_snapshot_history()
        dash.upsert_ab_experiment(history, self._entry())
        html = dash.render_html(history)
        self.assertIn("CRASHED / INVALID", html)
        self.assertIn("<code>nqueens:default</code>", html)
        self.assertIn("native drift &gt;2%", html)
        self.assertIn("JVM", html)

    def test_legacy_entries_render_without_badges(self) -> None:
        history = _two_snapshot_history()
        dash.upsert_ab_experiment(history, {
            "id": "iso-legacy", "label": "legacy `flag`",
            "commit": "deadbee", "timestamp": "2026-11-14T00:00:00Z",
            "verdict": "promote", "notes": "old",
            "temurin_warm": {
                "paired": 1, "base_geomean": 10.0, "exp_geomean": 9.0,
                "pct_change": -10.0,
                "cells": {"fib:default": {
                    "base_ratio": 10.0, "exp_ratio": 9.0,
                    "pct_change": -10.0}},
            },
        })
        md = dash.render_markdown(history)
        self.assertIn("10.0x → 9.00x (-10.0%)", md)
        self.assertNotIn("CRASHED / INVALID (", md)
        self.assertNotIn("native drift >2% (`", md)
        html = dash.render_html(history)
        self.assertNotIn("CRASHED / INVALID (", html)
        self.assertNotIn("&gt;2%</strong> (", html)


class ExistingHistoryCompatTests(unittest.TestCase):
    """Re-rendering the checked-in ledger stays green and crash-free."""

    def test_real_history_renders_without_new_badges(self) -> None:
        history_path = ROOT / "docs" / "reports" / "perf-history.json"
        history = dash.load_history(history_path)
        self.assertGreaterEqual(len(history["snapshots"]), 1)
        md = dash.render_markdown(history)
        html = dash.render_html(history)
        self.assertIn("Isolated & Feature-Toggle A/B Experiments", md)
        self.assertIn("Isolated &amp; Feature-Toggle A/B Experiments", html)
        for entry in history.get("ab_experiments", []):
            if entry.get("verdict") != "reject":
                self.assertEqual(dash._ab_entry_crashed_cells(entry), [])
        # Legacy entries (without native_drift_cells) render without new
        # crash/drift badges; post-W22C entries carry native_drift_cells
        # when measured on independent runs without --reuse-native-from.
        legacy_only = dict(history)
        legacy_only["ab_experiments"] = [
            e for e in history.get("ab_experiments", [])
            if not any(
                isinstance(e.get(k), dict) and "native_drift_cells" in e[k]
                for k in ("temurin_warm", "graal_warm",
                          "temurin_nofib", "graal_nofib")
            )
        ]
        legacy_md = dash.render_markdown(legacy_only)
        legacy_html = dash.render_html(legacy_only)
        self.assertNotIn("CRASHED / INVALID (", legacy_md)
        self.assertNotIn("CRASHED / INVALID (", legacy_html)
        self.assertNotIn("native drift >2% (`", legacy_md)
        self.assertNotIn("&gt;2%</strong> (", legacy_html)

    def test_subtick_degeneracy_and_preexisting_nofib_fail_not_crashes(
        self,
    ) -> None:
        base_warm = [
            _warm_raw_cell("collatz", ratio=0.62, jvm_ms=1.9, native_ms=3.06,
                           runtime="graalvm"),
            {
                **_warm_raw_cell(
                    "bignum-arith-show", ratio=113.0,
                    jvm_ms=0.0095, native_ms=0.000088, runtime="graalvm",
                ),
                "variant": "sentinel-t22671",
            },
        ]
        exp_warm = [
            _warm_raw_cell("collatz", ratio=0.60, jvm_ms=1.84, native_ms=3.06,
                           runtime="graalvm"),
            {
                **_warm_raw_cell(
                    "bignum-arith-show", ratio=None,
                    jvm_ms=0.010, native_ms=0.000044,
                    blocks=3, jvm_blocks=3, native_blocks=3,
                    classification="unresolved", runtime="graalvm",
                ),
                "variant": "sentinel-t22671",
                "censored_blocks": 0,
                "note": (
                    "degenerate fork statistics: paired_ratios: "
                    "nonpositive fork statistic"
                ),
            },
        ]
        warm_metric = dash.ab_warm_metric(
            dash.bench_cells_to_map(base_warm, runtime="graalvm"),
            dash.bench_cells_to_map(exp_warm, runtime="graalvm"),
            base_raw_cells=base_warm,
            exp_raw_cells=exp_warm,
            runtime="graalvm",
        )
        self.assertEqual(warm_metric["crashed_or_dropped_cells"], [])
        self.assertFalse(warm_metric["has_crashes"])

        base_nofib = {"results": [
            {"benchmark": "fasta", "category": "shootout", "ok": True,
             "status": "ok (byte-identical)", "ratio_jvm_native": 6.0,
             "native_ms_median": 100.0, "jvm_ms_median": 600.0},
            {"benchmark": "fannkuch-redux", "category": "shootout",
             "ok": False, "status": "blocked: jvm-run-failed",
             "native_ms_median": 484.6, "jvm_ms_median": None},
        ]}
        exp_nofib = {"results": [
            {"benchmark": "fasta", "category": "shootout", "ok": True,
             "status": "ok (byte-identical)", "ratio_jvm_native": 5.8,
             "native_ms_median": 100.0, "jvm_ms_median": 580.0},
            {"benchmark": "fannkuch-redux", "category": "shootout",
             "ok": False, "status": "blocked: jvm-run-failed",
             "native_ms_median": 488.4, "jvm_ms_median": None},
        ]}
        nofib_metric = dash.ab_nofib_metric(base_nofib, exp_nofib)
        self.assertEqual(nofib_metric["crashed_or_dropped_cells"], [])
        self.assertFalse(nofib_metric["has_crashes"])


class HarnessProvenanceTests(unittest.TestCase):
    """Provenance helpers: git, -Dghcjvm.* sysprops, boot-archive SHA."""

    def test_ghcjvm_sysprops_from_java_tool_options(self) -> None:
        env = {
            "JAVA_TOOL_OPTIONS": (
                "-Dghcjvm.codegen.tmc=true -Xmx1g "
                "-Dother.flag=1 -Dghcjvm.rts.traceJit=false"
            )
        }
        with mock.patch.dict(os.environ, env, clear=False):
            self.assertEqual(
                bench_runner.ghcjvm_sysprops([]),
                ["-Dghcjvm.codegen.tmc=true",
                 "-Dghcjvm.rts.traceJit=false"])
            self.assertEqual(
                nofib_runner.ghcjvm_sysprops([]),
                ["-Dghcjvm.codegen.tmc=true",
                 "-Dghcjvm.rts.traceJit=false"])

    def test_ghcjvm_sysprops_include_extra_flags_sorted_unique(self) -> None:
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop("JAVA_TOOL_OPTIONS", None)
            self.assertEqual(
                bench_runner.ghcjvm_sysprops(
                    ["-Xmx1g", "-Dghcjvm.b=2", "-Dghcjvm.a=1",
                     "-Dghcjvm.a=1"]),
                ["-Dghcjvm.a=1", "-Dghcjvm.b=2"])

    def test_ghcjvm_sysprops_absent_env_is_empty(self) -> None:
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop("JAVA_TOOL_OPTIONS", None)
            self.assertEqual(bench_runner.ghcjvm_sysprops(None), [])
            self.assertEqual(nofib_runner.ghcjvm_sysprops(None), [])

    def test_git_provenance_shape(self) -> None:
        for provenance in (bench_runner.git_provenance(),
                           nofib_runner.git_provenance()):
            self.assertIn("git_commit", provenance)
            self.assertIn("git_branch", provenance)
            for value in provenance.values():
                self.assertTrue(value is None or isinstance(value, str))

    def test_boot_archive_sha256_never_raises(self) -> None:
        for digest in (bench_runner.boot_archive_sha256(),
                       nofib_runner.boot_archive_sha256()):
            self.assertTrue(digest is None or isinstance(digest, str))


class ReuseNativeTests(unittest.TestCase):
    """--reuse-native-from: loader validation and fail-closed errors."""

    def _summary(self, cells: list[dict],
                 seed: int | None = 0) -> dict:
        env: dict = {}
        if seed is not None:
            env["seed"] = seed
        return {"environment": env, "cells": cells}

    def _recorded_cell(self, **overrides) -> dict:
        cell = {
            "benchmark": "fib", "variant": "default", "mode": "warm-jit",
            "runtime": "temurin", "opt_level": "O1",
            "native_mean_ns": 100_000_000.0, "native_blocks": 3,
            "jvm_blocks": 3, "blocks": 3, "ratio": 2.0,
            "input_manifest_sha256": "abc123",
        }
        cell.update(overrides)
        return cell

    def test_loader_accepts_summary_and_bare_list(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            summary_path = Path(tmp) / "summary.json"
            summary_path.write_text(
                json.dumps(self._summary([self._recorded_cell()])),
                encoding="utf-8")
            native, meta = bench_runner.load_reuse_native(summary_path)
            self.assertEqual(
                native[("fib", "default", "warm-jit", "O1")]
                ["native_mean_ns"], 100_000_000.0)
            self.assertEqual(meta["seed"], 0)
            bare_path = Path(tmp) / "bare.json"
            bare_path.write_text(
                json.dumps([self._recorded_cell()]), encoding="utf-8")
            native, meta = bench_runner.load_reuse_native(bare_path)
            self.assertIn(("fib", "default", "warm-jit", "O1"), native)
            self.assertIsNone(meta["seed"])

    def test_loader_rejects_missing_and_misshapen_files(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError):
                bench_runner.load_reuse_native(Path(tmp) / "missing.json")
            bad = Path(tmp) / "bad.json"
            bad.write_text(json.dumps({"cells": {}}), encoding="utf-8")
            with self.assertRaises(ValueError):
                bench_runner.load_reuse_native(bad)
            wrong = Path(tmp) / "wrong.json"
            wrong.write_text(json.dumps({"nope": []}), encoding="utf-8")
            with self.assertRaises(ValueError):
                bench_runner.load_reuse_native(wrong)

    def test_loader_skips_unusable_native_cells(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "summary.json"
            path.write_text(json.dumps(self._summary([
                self._recorded_cell(native_blocks=1),
                self._recorded_cell(benchmark="bad", native_mean_ns=-5.0),
                self._recorded_cell(benchmark="ok2",
                                    input_manifest_sha256=None),
            ])), encoding="utf-8")
            native, _meta = bench_runner.load_reuse_native(path)
            self.assertNotIn(("fib", "default", "warm-jit", "O1"), native)
            self.assertNotIn(("bad", "default", "warm-jit", "O1"), native)
            self.assertIn(("ok2", "default", "warm-jit", "O1"), native)

    def test_main_rejects_missing_reuse_file(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = bench_runner.main([
                    "--out", str(Path(tmp) / "out"),
                    "--reuse-native-from", str(Path(tmp) / "missing.json"),
                ])
            self.assertEqual(rc, 2)
            self.assertIn("reuse-native-from", err.getvalue())

    def test_main_rejects_seed_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "summary.json"
            path.write_text(
                json.dumps(self._summary([self._recorded_cell()], seed=99)),
                encoding="utf-8")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = bench_runner.main([
                    "--out", str(Path(tmp) / "out"),
                    "--reuse-native-from", str(path),
                    "--seed", "0",
                ])
            self.assertEqual(rc, 2)
            self.assertIn("seed mismatch", err.getvalue())


class ReuseNativeCampaignTests(unittest.TestCase):
    """End-to-end --reuse-native-from with a mocked toolchain."""

    def _program_for(self, out_dir: str):
        def ensure(cell, **kwargs):
            runtime = kwargs["runtime"]
            program = Path(out_dir) / f"program-{runtime}"
            program.write_bytes(b"prog")
            builder = ("native-ghc" if runtime == "native"
                       else "jvm-full-backend")
            return program, builder, "ok", None
        return ensure

    def _fake_warm(self, native_wall: float):
        def fake_warm(cell, **kwargs):
            wall = (native_wall if kwargs["runtime"] == "native" else 200)
            records = [
                {"wall_ns": wall, "result": 7, "seed": seed}
                for seed in (1, 2)
            ]
            diagnostics = {
                "metrics_ok": True, "metrics_reason": "",
                "exit_kind": "exit", "user_cpu_ns": 10,
                "system_cpu_ns": 5, "peak_rss_bytes": 1024,
            }
            return records, diagnostics
        return fake_warm

    def _run(self, out: Path, argv_extra: list[str],
             ensure, warm) -> tuple:
        argv = [
            "--out", str(out), "--tier", "1", "--only", "fib",
            "--mode", "warm", "--forks", "2", "--jvm", "temurin",
            "--seed", "0",
        ] + argv_extra
        ensure_mock = mock.Mock(side_effect=ensure)
        warm_mock = mock.Mock(side_effect=warm)
        patches = [
            mock.patch.object(
                bench_runner, "ensure_supervisor_binary",
                return_value=None),
            mock.patch.object(
                bench_runner, "ensure_runtime_program", ensure_mock),
            mock.patch.object(
                bench_runner, "run_warm_cell", warm_mock),
        ]
        for patch in patches:
            patch.start()
        try:
            rc = bench_runner.main(argv)
        finally:
            for patch in patches:
                patch.stop()
        summary = json.loads((out / "summary.json").read_text())
        return rc, summary, ensure_mock, warm_mock

    def test_reuse_shares_denominator_and_keeps_oracle(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            out1 = tmp_path / "campaign-out-1"
            rc, summary1, _ensure1, _warm1 = self._run(
                out1, [], self._program_for(str(out1)),
                self._fake_warm(native_wall=100))
            self.assertEqual(rc, 0)
            reuse_path = out1 / "summary.json"
            recorded = {c["cell_key"]: c["native_mean_ns"]
                        for c in summary1["cells"]}
            self.assertTrue(recorded)
            out2 = tmp_path / "campaign-out-2"
            rc, summary2, ensure2, warm2 = self._run(
                out2,
                ["--reuse-native-from", str(reuse_path)],
                self._program_for(str(out2)),
                self._fake_warm(native_wall=1000))
            self.assertEqual(rc, 0)
            for cell in summary2["cells"]:
                self.assertEqual(cell["native_mean_ns"],
                                 recorded[cell["cell_key"]])
                self.assertEqual(cell["native_reused_from"],
                                 str(reuse_path))
                self.assertAlmostEqual(cell["native_live_mean_ns"], 1000.0)
            ensure_runtimes = [c.kwargs["runtime"]
                               for c in ensure2.call_args_list]
            self.assertIn("native", ensure_runtimes)
            warm_runtimes = [c.kwargs["runtime"]
                             for c in warm2.call_args_list]
            self.assertIn("native", warm_runtimes)
            env = summary2["environment"]
            for key in ("git_commit", "git_branch", "jvm_extra_flags",
                        "ghcjvm_sysprops", "native_ghc_flags",
                        "boot_archive_sha256", "seed",
                        "native_reused_from"):
                self.assertIn(key, env)
            self.assertEqual(env["native_reused_from"], str(reuse_path))
            self.assertEqual(env["native_ghc_flags"], ["-O1", "-rtsopts"])

    def test_reuse_rejects_unknown_cell(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reuse_path = tmp_path / "other.json"
            reuse_path.write_text(
                json.dumps({"environment": {"seed": 0}, "cells": []}),
                encoding="utf-8")
            out = tmp_path / "campaign-out"
            argv = [
                "--out", str(out), "--tier", "1", "--only", "fib",
                "--mode", "warm", "--forks", "2", "--jvm", "temurin",
                "--seed", "0",
                "--reuse-native-from", str(reuse_path),
            ]
            with mock.patch.object(
                    bench_runner, "ensure_supervisor_binary",
                    return_value=None):
                err = io.StringIO()
                with contextlib.redirect_stderr(err):
                    rc = bench_runner.main(argv)
            self.assertEqual(rc, 2)
            self.assertIn("no recorded native cell", err.getvalue())

    def test_reuse_native_allows_cold_only_zero_block_cells_but_rejects_crashed_native(self):
        with tempfile.TemporaryDirectory() as td:
            tmp_path = Path(td)
            reuse_path = tmp_path / "warm-all-summary.json"
            reuse_path.write_text(
                json.dumps({
                    "environment": {"seed": 0},
                    "cells": [
                        {
                            "benchmark": "compile-module-graph",
                            "variant": "default",
                            "mode": "warm-jit",
                            "opt_level": "O1",
                            "native_blocks": 0,
                            "jvm_blocks": 0,
                            "native_mean_ns": None,
                            "classification": "unresolved",
                            "input_manifest_sha256": "abc123",
                        },
                        {
                            "benchmark": "fib",
                            "variant": "default",
                            "mode": "warm-jit",
                            "opt_level": "O1",
                            "native_blocks": 0,
                            "jvm_blocks": 3,
                            "native_mean_ns": None,
                            "classification": "unresolved",
                            "input_manifest_sha256": "def456",
                        },
                    ],
                }),
                encoding="utf-8",
            )
            native_by_key, _ = bench_runner.load_reuse_native(reuse_path)
            self.assertIn(
                ("compile-module-graph", "default", "warm-jit", "O1"),
                native_by_key,
            )
            self.assertTrue(
                native_by_key[
                    ("compile-module-graph", "default", "warm-jit", "O1")
                ].get("unpaired_zero_blocks")
            )
            self.assertNotIn(
                ("fib", "default", "warm-jit", "O1"),
                native_by_key,
            )
            manifest = bench_runner.load_manifest()
            t123 = bench_runner.select_cells(manifest, tier="1,2,3", only=[])
            # Tier 1-3 legitimately grew 35 -> 39 cells as the suite
            # manifest added families (Tier 1: 10 + Tier 2: 17 +
            # Tier 3: 12 per benchmarks/suite/manifest.json). The
            # pinned count documents the known-good total while the
            # manifest-derived count below fails loudly on any future
            # Tier drift instead of silently changing campaign coverage.
            want = sum(len(f["variants"]) for f in manifest["families"]
                       if f["tier"] in (1, 2, 3))
            self.assertEqual(len(t123), want)
            self.assertEqual(len(t123), 39)
            self.assertTrue(all(c["tier"] in (1, 2, 3) for c in t123))


class ReuseGeomeanRegressionTests(unittest.TestCase):
    """--reuse-native-from keeps GM(native) exact (Wave 25 post-mortem).

    Bimodal native forks [520ms, 40ms, 40ms] have AM = 200ms but GM =
    ~94.05ms; with JVM = 900ms the true ratio is ~9.57x, while the buggy
    AM substitution gave 900/200 = 4.50x.
    """

    NATIVE_WALLS = [520_000_000.0, 40_000_000.0, 40_000_000.0]
    JVM_WALL = 900_000_000.0

    def _fake_warm(self):
        seen: dict = {}

        def fake_warm(cell, **kwargs):
            seed_base = kwargs["seed_base"]
            if seed_base not in seen:
                seen[seed_base] = len(seen)
            fork_idx = seen[seed_base]
            if kwargs["runtime"] == "native":
                wall = self.NATIVE_WALLS[fork_idx % len(self.NATIVE_WALLS)]
            else:
                wall = self.JVM_WALL
            records = [{"wall_ns": wall, "result": 7, "seed": seed_base}]
            diagnostics = {
                "metrics_ok": True, "metrics_reason": "",
                "exit_kind": "exit", "user_cpu_ns": 10,
                "system_cpu_ns": 5, "peak_rss_bytes": 1024,
            }
            return records, diagnostics

        return fake_warm

    def _program_for(self, out_dir: str):
        def ensure(cell, **kwargs):
            runtime = kwargs["runtime"]
            program = Path(out_dir) / f"program-{runtime}"
            program.write_bytes(b"prog")
            builder = ("native-ghc" if runtime == "native"
                       else "jvm-full-backend")
            return program, builder, "ok", None
        return ensure

    def _run(self, out: Path, argv_extra: list[str], warm) -> tuple:
        argv = [
            "--out", str(out), "--tier", "1", "--only", "fib",
            "--mode", "warm", "--forks", "3", "--jvm", "temurin",
            "--seed", "0",
        ] + argv_extra
        ensure_mock = mock.Mock(side_effect=self._program_for(str(out)))
        warm_mock = mock.Mock(side_effect=warm)
        patches = [
            mock.patch.object(
                bench_runner, "ensure_supervisor_binary",
                return_value=None),
            mock.patch.object(
                bench_runner, "ensure_runtime_program", ensure_mock),
            mock.patch.object(
                bench_runner, "run_warm_cell", warm_mock),
        ]
        for patch in patches:
            patch.start()
        try:
            rc = bench_runner.main(argv)
        finally:
            for patch in patches:
                patch.stop()
        summary = json.loads((out / "summary.json").read_text())
        return rc, summary

    def test_reuse_native_bimodal_forks_preserves_geomean_ratio(self) -> None:
        expected = math.exp(
            (math.log(self.JVM_WALL / self.NATIVE_WALLS[0])
             + math.log(self.JVM_WALL / self.NATIVE_WALLS[1])
             + math.log(self.JVM_WALL / self.NATIVE_WALLS[2])) / 3
        )
        # Sanity: AM substitution would give 900/200 = 4.5x instead.
        arith_mean = sum(self.NATIVE_WALLS) / len(self.NATIVE_WALLS)
        self.assertAlmostEqual(arith_mean, 200_000_000.0)
        self.assertAlmostEqual(expected, 9.566, places=2)
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            out1 = tmp_path / "campaign-out-1"
            rc, summary1 = self._run(out1, [], self._fake_warm())
            self.assertEqual(rc, 0)
            (cell1,) = [c for c in summary1["cells"]
                        if c["runtime"] == "temurin"]
            self.assertAlmostEqual(cell1["ratio"], expected, places=5)
            self.assertGreater(cell1["ratio"], 9.0)
            # Per-fork denominators are now persisted.
            self.assertEqual(cell1["native_fork_ns"], self.NATIVE_WALLS)
            self.assertAlmostEqual(
                cell1["native_geomean_ns"],
                math.exp(sum(math.log(v) for v in self.NATIVE_WALLS)
                         / len(self.NATIVE_WALLS)),
                places=0)
            self.assertAlmostEqual(
                cell1["native_mean_ns"], arith_mean)
            # Replaying via --reuse-native-from keeps the ~9.57x ratio
            # (never the 4.50x AM-substitution artifact).
            out2 = tmp_path / "campaign-out-2"
            rc, summary2 = self._run(
                out2, ["--reuse-native-from", str(out1 / "summary.json")],
                self._fake_warm())
            self.assertEqual(rc, 0)
            (cell2,) = [c for c in summary2["cells"]
                        if c["runtime"] == "temurin"]
            self.assertAlmostEqual(cell2["ratio"], expected, places=5)
            self.assertAlmostEqual(
                cell2["native_mean_ns"], cell1["native_mean_ns"])
            # Legacy summary without native_fork_ns / native_geomean_ns
            # reconstructs GM(native) = GM(jvm) / ratio, not the AM.
            legacy_path = tmp_path / "legacy-summary.json"
            legacy_path.write_text(json.dumps({
                "environment": {"seed": 0},
                "cells": [{
                    "benchmark": "fib", "variant": "default",
                    "mode": "warm-jit", "runtime": "temurin",
                    "opt_level": "O1",
                    "native_mean_ns": arith_mean, "native_blocks": 3,
                    "jvm_mean_ns": self.JVM_WALL, "jvm_blocks": 3,
                    "blocks": 3, "ratio": expected,
                    "classification": "improvement",
                }],
            }), encoding="utf-8")
            out3 = tmp_path / "campaign-out-3"
            rc, summary3 = self._run(
                out3, ["--reuse-native-from", str(legacy_path)],
                self._fake_warm())
            self.assertEqual(rc, 0)
            (cell3,) = [c for c in summary3["cells"]
                        if c["runtime"] == "temurin"]
            self.assertAlmostEqual(cell3["ratio"], expected, places=5)
            self.assertGreater(cell3["ratio"], 9.0)


class ReuseDegenerateRegressionTests(unittest.TestCase):
    """--reuse-native-from keeps sub-tick cells unresolved (Wave 25).

    A reference cell like bignum-arith-show:sentinel-t22671
    (native_blocks=3, ratio=None, classification="unresolved") is
    accepted by --reuse-native-from and replays as degenerate (never a
    fabricated 229x ratio).
    """

    def _program_for(self, out_dir: str):
        def ensure(cell, **kwargs):
            runtime = kwargs["runtime"]
            program = Path(out_dir) / f"program-{runtime}"
            program.write_bytes(b"prog")
            builder = ("native-ghc" if runtime == "native"
                       else "jvm-full-backend")
            return program, builder, "ok", None
        return ensure

    def _fake_warm(self, native_wall: float = 100_000_000.0,
                   jvm_wall: float = 200_000_000.0):
        def fake_warm(cell, **kwargs):
            wall = native_wall if kwargs["runtime"] == "native" else jvm_wall
            records = [
                {"wall_ns": wall, "result": 7, "seed": seed}
                for seed in (1, 2, 3)
            ]
            diagnostics = {
                "metrics_ok": True, "metrics_reason": "",
                "exit_kind": "exit", "user_cpu_ns": 10,
                "system_cpu_ns": 5, "peak_rss_bytes": 1024,
            }
            return records, diagnostics
        return fake_warm

    def _reference_summary(self) -> dict:
        def normal(benchmark: str, variant: str) -> dict:
            return {
                "benchmark": benchmark, "variant": variant,
                "mode": "warm-jit", "runtime": "temurin",
                "opt_level": "O1",
                "native_mean_ns": 100_000_000.0, "native_blocks": 3,
                "jvm_mean_ns": 200_000_000.0, "jvm_blocks": 3,
                "blocks": 3, "ratio": 2.0,
                "classification": "regression",
                "input_manifest_sha256": None,
            }

        return {
            "environment": {"seed": 0},
            "cells": [
                normal("bignum-arith-show", "arith"),
                normal("bignum-arith-show", "show"),
                {
                    "benchmark": "bignum-arith-show",
                    "variant": "sentinel-t22671",
                    "mode": "warm-jit", "runtime": "temurin",
                    "opt_level": "O1",
                    "native_mean_ns": 44.444, "native_blocks": 3,
                    "jvm_mean_ns": 10_180_533.333, "jvm_blocks": 3,
                    "blocks": 3, "ratio": None,
                    "classification": "unresolved",
                    "note": ("degenerate fork statistics: paired_ratios: "
                             "nonpositive fork statistic"),
                    "input_manifest_sha256": None,
                },
            ],
        }

    def test_reuse_native_keeps_subtick_unresolved_cell_unresolved(
            self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reuse_path = tmp_path / "reference-summary.json"
            reuse_path.write_text(
                json.dumps(self._reference_summary()), encoding="utf-8")
            native_by_key, _ = bench_runner.load_reuse_native(reuse_path)
            sentinel_key = ("bignum-arith-show", "sentinel-t22671",
                            "warm-jit", "O1")
            self.assertIn(sentinel_key, native_by_key)
            self.assertTrue(
                native_by_key[sentinel_key].get("unpaired_degenerate"))
            out = tmp_path / "campaign-out"
            argv = [
                "--out", str(out), "--tier", "2",
                "--only", "bignum-arith-show",
                "--mode", "warm", "--forks", "3", "--jvm", "temurin",
                "--seed", "0",
                "--reuse-native-from", str(reuse_path),
            ]
            ensure_mock = mock.Mock(
                side_effect=self._program_for(str(out)))
            warm_mock = mock.Mock(side_effect=self._fake_warm())
            patches = [
                mock.patch.object(
                    bench_runner, "ensure_supervisor_binary",
                    return_value=None),
                mock.patch.object(
                    bench_runner, "ensure_runtime_program", ensure_mock),
                mock.patch.object(
                    bench_runner, "run_warm_cell", warm_mock),
            ]
            for patch in patches:
                patch.start()
            err = io.StringIO()
            try:
                with contextlib.redirect_stderr(err):
                    rc = bench_runner.main(argv)
            finally:
                for patch in patches:
                    patch.stop()
            self.assertEqual(rc, 0, msg=err.getvalue())
            summary = json.loads((out / "summary.json").read_text())
            by_cell = {c["cell_key"]: c for c in summary["cells"]
                       if c["runtime"] == "temurin"}
            sentinel = by_cell[
                "bignum-arith-show:sentinel-t22671:temurin:warm-jit:O1"]
            self.assertIsNone(sentinel["ratio"])
            self.assertEqual(sentinel["classification"], "unresolved")
            for key in ("bignum-arith-show:arith:temurin:warm-jit:O1",
                        "bignum-arith-show:show:temurin:warm-jit:O1"):
                self.assertAlmostEqual(by_cell[key]["ratio"], 2.0)

    def test_reuse_native_replays_healthy_native_even_if_reference_jvm_failed(
            self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            reuse_path = Path(tmp) / "jvm-failed-ref.json"
            reuse_path.write_text(json.dumps({
                "environment": {"seed": 0},
                "cells": [{
                    "benchmark": "fib", "variant": "default",
                    "mode": "warm-jit", "opt_level": "O1",
                    "native_blocks": 3, "jvm_blocks": 0,
                    "native_mean_ns": 100_000_000.0,
                    "native_fork_ns": [100_000_000.0, 100_000_000.0, 100_000_000.0],
                    "native_geomean_ns": 100_000_000.0,
                    "ratio": None, "classification": "unresolved",
                    "input_manifest_sha256": None,
                }],
            }), encoding="utf-8")
            native_by_key, _ = bench_runner.load_reuse_native(reuse_path)
            rec = native_by_key[("fib", "default", "warm-jit", "O1")]
            self.assertFalse(rec.get("unpaired_degenerate", False))
            self.assertEqual(rec["native_fork_ns"], [100_000_000.0] * 3)



class NofibVariantGuardTests(unittest.TestCase):
    """nofib_summary stays Temurin; GraalVM uses graal_nofib_summary."""

    def _results(self, variant: str | None) -> dict:
        payload: dict = {
            "results": [
                {"benchmark": "good-a", "category": "imaginary",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 10.0},
                {"benchmark": "good-b", "category": "real",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 40.0},
            ],
        }
        if variant is not None:
            payload["jvm_variant"] = variant
        return payload

    def _snapshot(self, snap_id: str = "2026-11-15-test") -> dict:
        return dash.make_snapshot(
            snapshot_id=snap_id,
            timestamp="2026-11-15T00:00:00Z", commit="abc",
            label="test",
            warm={"a:v": {"native_ms": 1.0, "jvm_ms": 2.0, "ratio": 2.0}},
            cold={}, tier_map={},
        )

    def test_attach_nofib_rejects_graal_variant(self) -> None:
        snap = self._snapshot()
        with self.assertRaises(ValueError):
            dash.attach_nofib(snap, self._results("graal"))
        self.assertNotIn("nofib_summary", snap)

    def test_attach_nofib_accepts_temurin_and_absent_variants(self) -> None:
        for variant in (None, "temurin", "hotspot", "", "Temurin"):
            snap = self._snapshot()
            dash.attach_nofib(snap, self._results(variant))
            self.assertAlmostEqual(
                snap["nofib_summary"]["geomean_ratio"], 20.0)

    def test_attach_graal_nofib_rejects_temurin(self) -> None:
        snap = self._snapshot()
        with self.assertRaises(ValueError):
            dash.attach_graal_nofib(snap, self._results("temurin"))
        self.assertNotIn("graal_nofib_summary", snap)
        dash.attach_graal_nofib(snap, self._results("graal"))
        self.assertAlmostEqual(
            snap["graal_nofib_summary"]["geomean_ratio"], 20.0)
        self.assertNotIn("nofib_summary", snap)

    def test_ingest_nofib_rejects_graal_variant_and_graal_flag_uses_graal_slot(
            self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            graal_path = tmp_path / "nofib-graal.json"
            graal_path.write_text(
                json.dumps(self._results("graal")), encoding="utf-8")
            snap = self._snapshot()
            snap["nofib_summary"] = {"geomean_ratio": 6.105,
                                     "benchmarks": {"x": {}}}
            history = {"schema_version": 1, "scale": "log10",
                       "snapshots": [snap]}
            dash.save_history(history_path, history)
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-nofib-json", str(graal_path),
                    "--id", snap["id"],
                ])
            self.assertEqual(rc, 2)
            self.assertIn("graal", err.getvalue().lower())
            history = dash.load_history(history_path)
            (kept,) = history["snapshots"]
            # Temurin slot untouched by the rejected Graal payload.
            self.assertAlmostEqual(
                kept["nofib_summary"]["geomean_ratio"], 6.105)
            self.assertNotIn("graal_nofib_summary", kept)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-graal-nofib-json", str(graal_path),
                "--id", snap["id"],
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (kept,) = history["snapshots"]
            self.assertAlmostEqual(
                kept["graal_nofib_summary"]["geomean_ratio"], 20.0)
            # Graal ingest never overwrites the Temurin slot.
            self.assertAlmostEqual(
                kept["nofib_summary"]["geomean_ratio"], 6.105)


class PartialTierGuardTests(unittest.TestCase):
    """Longitudinal --ingest-bench-json refuses partial tiers."""

    def _bench(self, tier: object) -> dict:
        cells = [{
            "benchmark": "fib", "variant": "default", "mode": "warm-jit",
            "runtime": "temurin", "opt_level": "O1", "blocks": 2,
            "native_blocks": 2, "jvm_blocks": 2,
            "native_mean_ns": 723000.0, "jvm_mean_ns": 17629000.0,
            "ratio": 25.34, "classification": "regression",
        }]
        if isinstance(tier, list):
            return cells
        return {"tier": tier, "cells": cells,
                "environment": {"host": "h", "ncpu": 8,
                               "max_loadavg_1m": 1.0}}

    def _ingest(self, tmp_path: Path, tier: object,
                extra: list[str] | None = None) -> int:
        bench_path = tmp_path / "summary.json"
        bench_path.write_text(json.dumps(self._bench(tier)),
                              encoding="utf-8")
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = dash.main([
                "--history", str(tmp_path / "perf-history.json"),
                "--ingest-bench-json", str(bench_path),
                "--id", "partial-tier-probe",
            ] + (extra or []))
        self._last_err = err.getvalue()
        return rc

    def test_ingest_bench_refuses_partial_tier_without_override(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            self.assertEqual(self._ingest(tmp_path, "1,2,3"), 2)
            self.assertIn("partial", self._last_err)
            # Explicit override ingests the partial tier.
            self.assertEqual(
                self._ingest(tmp_path, "1,2,3",
                             ["--allow-partial-tier"]), 0)

    def test_ingest_bench_accepts_all_tier_and_bare_lists(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            self.assertEqual(self._ingest(tmp_path, "all"), 0)
            self.assertEqual(self._ingest(tmp_path, ["bare"]), 0)


class TrendZeroFloorTests(unittest.TestCase):
    """svg_trend anchors at 0x with OLS trendlines."""

    def _snaps(self) -> list[dict]:
        def snap(snap_id: str, commit: str, warm: float,
                 cold: float) -> dict:
            return {
                "id": snap_id, "commit": commit,
                "timestamp": "2026-11-09T00:00:00Z",
                "suite_summary": {
                    "geomean_warm_ratio": warm,
                    "log10_geomean_warm_ratio": math.log10(warm),
                    "geomean_cold_ratio": cold,
                    "log10_geomean_cold_ratio": math.log10(cold),
                },
                "cells": {},
            }

        return [
            snap("2026-11-09-pre-wave1", "d860ad7db", 67.9, 40.0),
            snap("2026-11-10-post-wave2", "000ccf3c7", 20.0, 15.0),
            snap("2026-11-11-post-wave3", "1111111", 9.8, 12.0),
        ]

    def test_trend_log_pos_is_c1_smooth_at_parity(self) -> None:
        self.assertAlmostEqual(dash._trend_log_pos(1.0), 0.0)
        self.assertAlmostEqual(
            dash._trend_log_pos(0.0), -1.0 / math.log(10))
        self.assertAlmostEqual(dash._trend_log_pos(10.0), 1.0)
        # Continuous first derivative at 1.0x parity.
        eps = 1e-6
        above = (dash._trend_log_pos(1.0 + eps)
                 - dash._trend_log_pos(1.0)) / eps
        below = (dash._trend_log_pos(1.0)
                 - dash._trend_log_pos(1.0 - eps)) / eps
        self.assertAlmostEqual(above, below, places=4)
        self.assertAlmostEqual(above, 1.0 / math.log(10), places=4)

    def test_svg_trend_zero_floor_parity_and_trendlines(self) -> None:
        snaps = self._snaps()
        svg = dash.svg_trend(snaps)
        self.assertIn('viewBox="0 0 880 460"', svg)
        self.assertIn(">0x<", svg)
        self.assertIn("1.00x", svg)
        self.assertIn('stroke-dasharray="3,3"', svg)
        self.assertEqual(svg.count('class="trendline"'), 2)
        self.assertIn("Temurin 25 warm trendline:", svg)
        self.assertIn("Temurin 25 cold trendline:", svg)
        self.assertIn("%/wave", svg)

    def test_mermaid_trend_starts_at_zero(self) -> None:
        block = dash.mermaid_trend_chart(self._snaps())
        y_lines = [line for line in block.splitlines()
                   if 'y-axis "log10(Target/Native)"' in line]
        self.assertEqual(len(y_lines), 1)
        lo = float(y_lines[0].split('"')[2].split("-->")[0].strip())
        self.assertLessEqual(lo, 0.0)


class NofibHueRotationTests(unittest.TestCase):
    """Hue-rotated NoFib colors: light dots, dark bars, never dark last."""

    def test_wave_colors_light_distinct_and_last_not_dark(self) -> None:
        import colorsys

        def lightness(hex_color: str) -> float:
            red, green, blue = (
                int(hex_color[i:i + 2], 16) / 255.0 for i in (1, 3, 5))
            return colorsys.rgb_to_hls(red, green, blue)[1]

        total = 18
        dots = [dash.wave_nofib_color(i, total) for i in range(total)]
        self.assertEqual(len(set(dots)), total)
        self.assertNotIn("#0f766e", dots)
        for color in dots:
            self.assertGreaterEqual(lightness(color), 0.60)
        bars = [dash.wave_nofib_tick_color(i, total) for i in range(total)]
        for color in bars:
            self.assertLessEqual(lightness(color), 0.35)
        # Bars share their wave's dot hue.
        for i in range(total):
            dot_hue = dash.wave_nofib_hue(i, total)
            bar_hue = dash.wave_nofib_hue(i, total)
            self.assertAlmostEqual(dot_hue, bar_hue)
            self.assertNotEqual(dots[i], bars[i])

    def test_nofib_legend_previews_dots_and_bars(self) -> None:
        html = dash.nofib_legend_html(["baseline", "wave-3"])
        self.assertIn("border:1.5px solid", html)
        self.assertIn("light dots = per-benchmark ratios", html)
        self.assertIn("dark vertical bars = category geomeans", html)


class WaveClaimGateTests(unittest.TestCase):
    """Longitudinal `post-wave*` target-movement / geomean-drop gates."""

    DARWIN3 = "aarch64-darwin-3"
    DARWIN4 = "aarch64-darwin-4"

    def _warm_map(self, fib_ratio, fib_native=1.0, fib_jvm=None,
                  extra=None):
        warm = {
            "fib:default": {
                "native_ms": fib_native,
                "jvm_ms": (
                    fib_jvm if fib_jvm is not None
                    else fib_native * fib_ratio
                ),
                "ratio": fib_ratio,
            },
        }
        if extra:
            warm.update(extra)
        return warm

    def _history_with_prior(self, tmp_path, prior_id="2026-11-10-post-wave2",
                            fib_ratio=20.0, host=None, extra=None):
        history_path = tmp_path / "perf-history.json"
        history = {"schema_version": 1, "scale": "log10", "snapshots": []}
        snap = dash.make_snapshot(
            snapshot_id=prior_id,
            timestamp="2026-11-10T00:00:00Z", commit="aaa",
            label="prior",
            warm=self._warm_map(fib_ratio, extra=extra),
            cold={}, tier_map={},
            host=host if host is not None else self.DARWIN3,
        )
        dash.upsert_snapshot(history, snap)
        dash.save_history(history_path, history)
        return history_path

    def _bench_cell(self, benchmark, variant, ratio, native_ms=1.0,
                    jvm_ms=None, mode="warm-jit"):
        return {
            "benchmark": benchmark, "variant": variant, "mode": mode,
            "runtime": "temurin", "blocks": 2, "native_blocks": 2,
            "jvm_blocks": 2, "native_mean_ns": native_ms * 1e6,
            "jvm_mean_ns": (
                jvm_ms if jvm_ms is not None else native_ms * ratio
            ) * 1e6,
            "ratio": ratio, "classification": "regression",
        }

    def _write_bench(self, tmp_path, name, cells, host=None, tier="all"):
        target = tmp_path / name
        payload: dict = {"cells": cells}
        if tier != "bare-list":
            payload["tier"] = tier
        if host is not None:
            payload["environment"] = {
                "host": host, "ncpu": 8, "max_loadavg_1m": 1.0}
        target.write_text(json.dumps(payload), encoding="utf-8")
        return target

    def _ingest(self, history_path, bench_path, snap_id, extra=None):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench_path),
                "--id", snap_id,
            ] + list(extra or []))
        return rc, err.getvalue()

    def test_new_post_wave_refused_without_claim(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path)
            before = Path(history_path).read_bytes()
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 16.0),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3")
            self.assertEqual(rc, 2)
            self.assertIn("--claim-target", err)
            self.assertIn("--min-geomean-drop-pct", err)
            self.assertIn("--allow-plumbing-stage", err)
            self.assertEqual(Path(history_path).read_bytes(), before)
            history = dash.load_history(history_path)
            self.assertNotIn(
                "2026-11-15-post-wave29-darwin3",
                [s["id"] for s in history["snapshots"]])

    def test_claim_target_default_15_pass(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path, fib_ratio=20.0)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 16.0),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default"])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-15-post-wave29-darwin3")
            self.assertEqual(
                snap["method"]["baseline_snapshot"], "2026-11-10-post-wave2")
            claimed = {
                c["cell"] for c in snap["method"]["verified_claims"]}
            self.assertIn("fib:default", claimed)

    def test_claim_target_default_15_fail_leaves_history_untouched(
            self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path, fib_ratio=20.0)
            before = Path(history_path).read_bytes()
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 18.0),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default"])
            self.assertEqual(rc, 2)
            self.assertIn("fib:default", err)
            self.assertIn("required 15.0%", err)
            self.assertEqual(Path(history_path).read_bytes(), before)

    def test_claim_target_explicit_25_and_shorthand(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path, fib_ratio=20.0)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 14.0),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29a-darwin3",
                ["--claim-target", "fib:default:25"])
            self.assertEqual(rc, 0)
            bench2 = self._write_bench(tmp_path, "s2.json", [
                self._bench_cell("fib", "default", 16.0),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench2, "2026-11-15-post-wave29b-darwin3",
                ["--claim-target", "fib:20",
                 "--baseline-snapshot", "2026-11-10-post-wave2"])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-15-post-wave29b-darwin3")
            claimed = {
                c["cell"] for c in snap["method"]["verified_claims"]}
            self.assertIn("fib:default", claimed)

    def test_claim_target_jvm_ms_drop_counts(self) -> None:
        # Ratio is flat (native shifted with JVM) but direct JVM ms
        # dropped 50%, satisfying the default 15% via the jvm_ms leg.
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, fib_ratio=20.0)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 20.0, native_ms=0.5,
                                 jvm_ms=10.0),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default"])
            self.assertEqual(rc, 0)

    def test_claim_target_missing_cell(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path, fib_ratio=20.0)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 10.0),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "nosuch:default"])
            self.assertEqual(rc, 2)
            self.assertIn("nosuch:default", err)

    def test_claim_target_cold_mode(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            history = {
                "schema_version": 1, "scale": "log10", "snapshots": []}
            prior = dash.make_snapshot(
                snapshot_id="2026-11-10-post-wave2",
                timestamp="2026-11-10T00:00:00Z", commit="aaa",
                label="prior", warm={},
                cold={"fib:default": {
                    "native_ms": 1.0, "jvm_ms": 20.0, "ratio": 20.0}},
                tier_map={}, host=self.DARWIN3)
            dash.upsert_snapshot(history, prior)
            dash.save_history(history_path, history)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 16.0, mode="cold-e2e"),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default"])
            self.assertEqual(rc, 0)

    def test_min_geomean_drop_pass_and_fail(self) -> None:
        extra = {"collatz:default": {
            "native_ms": 1.0, "jvm_ms": 10.0, "ratio": 10.0}}
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, fib_ratio=40.0, extra=extra)
            # Paired geomean 20.0 -> ~19.4: ~3% drop, passes 3.0.
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 38.8),
                self._bench_cell("collatz", "default", 9.7),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29a-darwin3",
                ["--min-geomean-drop-pct", "3.0"])
            self.assertEqual(rc, 0)
            # ~1% drop fails 3.0 and leaves the ledger untouched.
            before_fail = Path(history_path).read_bytes()
            bench2 = self._write_bench(tmp_path, "s2.json", [
                self._bench_cell("fib", "default", 39.6),
                self._bench_cell("collatz", "default", 9.9),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench2, "2026-11-15-post-wave29b-darwin3",
                ["--min-geomean-drop-pct", "3.0"])
            self.assertEqual(rc, 2)
            self.assertIn("required 3.00%", err)
            history = dash.load_history(history_path)
            self.assertNotIn(
                "2026-11-15-post-wave29b-darwin3",
                [s["id"] for s in history["snapshots"]])
            self.assertEqual(
                Path(history_path).read_bytes(), before_fail)

    def test_allow_plumbing_stage_records_flag(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path, fib_ratio=20.0)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 20.5),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--allow-plumbing-stage"])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-15-post-wave29-darwin3")
            self.assertTrue(snap["method"].get("plumbing_stage"))

    def test_baseline_defaults_to_same_host(self) -> None:
        # darwin-4 prior is newer, but the darwin-3 ingest must verify
        # against the latest darwin-3 prior, not the newer darwin-4 one.
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            history = {
                "schema_version": 1, "scale": "log10", "snapshots": []}
            for snap_id, ratio, host in (
                ("2026-11-10-post-wave2", 20.0, self.DARWIN3),
                ("2026-11-12-post-wave3", 10.0, self.DARWIN4),
            ):
                snap = dash.make_snapshot(
                    snapshot_id=snap_id,
                    timestamp="2026-11-10T00:00:00Z", commit="aaa",
                    label="p",
                    warm=self._warm_map(ratio), cold={}, tier_map={},
                    host=host)
                dash.upsert_snapshot(history, snap)
            dash.save_history(history_path, history)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 16.0),
            ], host=self.DARWIN3)
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default"])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-15-post-wave29-darwin3")
            self.assertEqual(
                snap["method"]["baseline_snapshot"],
                "2026-11-10-post-wave2")

    def test_missing_baseline_snapshot_errors(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(tmp_path, fib_ratio=20.0)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 10.0),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default",
                 "--baseline-snapshot", "no-such-snapshot"])
            self.assertEqual(rc, 2)
            self.assertIn("no-such-snapshot", err)


class WaveHostConsistencyTests(unittest.TestCase):
    """Cross-host longitudinal ingests refuse without override."""

    DARWIN3 = "aarch64-darwin-3"
    DARWIN4 = "aarch64-darwin-4"

    def _bench_cell(self, benchmark="fib", variant="default", ratio=16.0):
        return {
            "benchmark": benchmark, "variant": variant, "mode": "warm-jit",
            "runtime": "temurin", "blocks": 2, "native_blocks": 2,
            "jvm_blocks": 2, "native_mean_ns": 1e6,
            "jvm_mean_ns": ratio * 1e6, "ratio": ratio,
            "classification": "regression",
        }

    def _history_with_wave(self, tmp_path, host=DARWIN3):
        history_path = tmp_path / "perf-history.json"
        history = {"schema_version": 1, "scale": "log10", "snapshots": []}
        snap = dash.make_snapshot(
            snapshot_id="2026-11-10-post-wave28-darwin3",
            timestamp="2026-11-10T00:00:00Z", commit="aaa",
            label="w28",
            warm={"fib:default": {
                "native_ms": 1.0, "jvm_ms": 20.0, "ratio": 20.0}},
            cold={}, tier_map={}, host=host)
        dash.upsert_snapshot(history, snap)
        dash.save_history(history_path, history)
        return history_path

    def _write_bench(self, tmp_path, host):
        target = tmp_path / "summary.json"
        target.write_text(json.dumps({
            "tier": "all",
            "environment": {
                "host": host, "ncpu": 8, "max_loadavg_1m": 1.0},
            "cells": [self._bench_cell()],
        }), encoding="utf-8")
        return target

    def _nofib_payload(self, host, variant=None):
        payload: dict = {
            "environment": {"host": host},
            "results": [
                {"benchmark": "good-a", "category": "imaginary",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 10.0},
                {"benchmark": "good-b", "category": "real",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 40.0},
            ],
        }
        if variant is not None:
            payload["jvm_variant"] = variant
        return payload

    def test_bench_cross_host_refused_then_allowed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_wave(tmp_path)
            bench = self._write_bench(tmp_path, self.DARWIN4)
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-bench-json", str(bench),
                    "--id", "2026-11-15-post-wave29-darwin4",
                ])
            self.assertEqual(rc, 2)
            self.assertIn("cross-host", err.getvalue())
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-bench-json", str(bench),
                    "--id", "2026-11-15-post-wave29-darwin4",
                    "--allow-cross-host", "--allow-plumbing-stage",
                ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-15-post-wave29-darwin4")
            self.assertEqual(snap.get("host"), self.DARWIN4)
            self.assertTrue(snap["method"].get("plumbing_stage"))

    def test_nofib_cross_host_refused_then_allowed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_wave(tmp_path)
            nofib_path = tmp_path / "nofib.json"
            nofib_path.write_text(
                json.dumps(self._nofib_payload(self.DARWIN4)),
                encoding="utf-8")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-nofib-json", str(nofib_path),
                    "--id", "2026-11-10-post-wave28-darwin3",
                ])
            self.assertEqual(rc, 2)
            self.assertIn("cross-host", err.getvalue().lower())
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-nofib-json", str(nofib_path),
                    "--id", "2026-11-10-post-wave28-darwin3",
                    "--allow-cross-host",
                ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-10-post-wave28-darwin3")
            self.assertEqual(snap["nofib_summary"]["host"], self.DARWIN4)

    def test_graal_nofib_cross_host_refused_then_allowed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_wave(tmp_path)
            nofib_path = tmp_path / "nofib-graal.json"
            nofib_path.write_text(
                json.dumps(self._nofib_payload(self.DARWIN4, "graal")),
                encoding="utf-8")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-graal-nofib-json", str(nofib_path),
                    "--id", "2026-11-10-post-wave28-darwin3",
                ])
            self.assertEqual(rc, 2)
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--ingest-graal-nofib-json", str(nofib_path),
                    "--id", "2026-11-10-post-wave28-darwin3",
                    "--allow-cross-host",
                ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-10-post-wave28-darwin3")
            self.assertEqual(
                snap["graal_nofib_summary"]["host"], self.DARWIN4)

    def test_wave_helpers(self) -> None:
        self.assertTrue(dash._is_longitudinal_wave_id(
            "2026-11-15-post-wave29-darwin3"))
        self.assertTrue(dash._is_longitudinal_wave_id("POST-WAVE2"))
        for fixture in (
                "s", "noisy", "plain", "mixed", "partial-tier-probe", None):
            self.assertFalse(dash._is_longitudinal_wave_id(fixture))
        history = {"snapshots": [
            {"id": "2026-11-10-post-wave28-darwin3",
             "host": self.DARWIN3},
        ]}
        self.assertEqual(
            dash._canonical_wave_host(history), self.DARWIN3)


def _warm_cell(ratio: float, jvm_ms: float | None,
               native_ms: float = 1.0) -> dict:
    """Snapshot cell with a warm ratio (``jvm_ms=None`` omits the gauge)."""
    cell: dict = {
        "native_warm_ms": native_ms,
        "warm_ratio": ratio,
        "log10_warm_ratio": math.log10(ratio),
        "native_cold_ms": None,
        "jvm_cold_ms": None,
        "cold_ratio": None,
    }
    cell["jvm_warm_ms"] = jvm_ms
    return cell


def _snap_with_cells(cells: dict, snap_id: str = "s-new") -> dict:
    return {"id": snap_id, "method": {}, "cells": cells}


class CollateralWarmGeomeanTests(unittest.TestCase):
    """Paired warm-geomean collateral cap (default ``+2%``)."""

    def test_rejects_warm_geomean_regression(self) -> None:
        ref = _snap_with_cells({
            "a:default": _warm_cell(20.0, 20.0),
            "b:default": _warm_cell(20.0, 20.0),
        }, "s-ref")
        new = _snap_with_cells({
            "a:default": _warm_cell(20.6, 20.6),
            "b:default": _warm_cell(20.6, 20.6),
        }, "s-new")
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(
                new, ref, max_warm_geomean_regression_pct=2.0)
        message = str(ctx.exception)
        self.assertIn("warm geomean collateral regression", message)
        self.assertIn("+3.00% > max +2.00%", message)

    def test_accepts_improvement_and_small_drift(self) -> None:
        ref = _snap_with_cells({
            "a:default": _warm_cell(20.0, 20.0),
            "b:default": _warm_cell(20.0, 20.0),
        }, "s-ref")
        # +1.5% drift stays under the +2% cap.
        new = _snap_with_cells({
            "a:default": _warm_cell(20.3, 20.3),
            "b:default": _warm_cell(20.3, 20.3),
        }, "s-new")
        dash.verify_wave_claims(
            new, ref, max_warm_geomean_regression_pct=2.0)
        # Improvements never trip the cap.
        better = _snap_with_cells({
            "a:default": _warm_cell(16.0, 16.0),
            "b:default": _warm_cell(16.0, 16.0),
        }, "s-new")
        dash.verify_wave_claims(
            better, ref, max_warm_geomean_regression_pct=2.0)

    def test_unpaired_cells_do_not_trip(self) -> None:
        # No common paired warm cells: nothing to compare, no failure.
        ref = _snap_with_cells(
            {"a:default": _warm_cell(20.0, 20.0)}, "s-ref")
        new = _snap_with_cells(
            {"b:default": _warm_cell(40.0, 40.0)}, "s-new")
        dash.verify_wave_claims(
            new, ref, max_warm_geomean_regression_pct=2.0)

    def test_invalid_caps_rejected(self) -> None:
        ref = _snap_with_cells(
            {"a:default": _warm_cell(20.0, 20.0)}, "s-ref")
        new = _snap_with_cells(
            {"a:default": _warm_cell(20.0, 20.0)}, "s-new")
        for bad in (-1.0, float("nan"), float("inf"), True):
            with self.assertRaises(ValueError, msg=f"cap={bad!r}"):
                dash.verify_wave_claims(
                    new, ref, max_warm_geomean_regression_pct=bad)


class CollateralColdGeomeanTests(unittest.TestCase):
    """Paired cold-geomean collateral cap (default ``+5%``)."""

    def _cold_cell(self, ratio: float, jvm_ms: float) -> dict:
        return {"native_cold_ms": 1.0, "jvm_cold_ms": jvm_ms,
                "cold_ratio": ratio, "warm_ratio": None,
                "native_warm_ms": None, "jvm_warm_ms": None}

    def test_rejects_cold_geomean_regression(self) -> None:
        ref = _snap_with_cells(
            {"tak:default": self._cold_cell(10.0, 100.0)}, "s-ref")
        new = _snap_with_cells(
            {"tak:default": self._cold_cell(10.8, 108.0)}, "s-new")
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(
                new, ref, max_cold_geomean_regression_pct=5.0)
        message = str(ctx.exception)
        self.assertIn("cold geomean collateral regression", message)
        self.assertIn("+8.00% > max +5.00%", message)

    def test_accepts_small_cold_drift(self) -> None:
        ref = _snap_with_cells(
            {"tak:default": self._cold_cell(10.0, 100.0)}, "s-ref")
        new = _snap_with_cells(
            {"tak:default": self._cold_cell(10.3, 103.0)}, "s-new")
        dash.verify_wave_claims(
            new, ref, max_cold_geomean_regression_pct=5.0)

    def test_no_paired_cold_cells_skips(self) -> None:
        ref = _snap_with_cells(
            {"tak:default": self._cold_cell(10.0, 100.0)}, "s-ref")
        new = _snap_with_cells(
            {"other:default": self._cold_cell(99.0, 990.0)}, "s-new")
        dash.verify_wave_claims(
            new, ref, max_cold_geomean_regression_pct=5.0)


class CollateralCellCapTests(unittest.TestCase):
    """Per-cell warm collateral cap (default ``+25%``, ``>= 5ms``)."""

    def _cells(self, ratio: float, jvm_ms: float | None) -> dict:
        return {"id": "s", "method": {}, "cells": {
            "tak:default": _warm_cell(ratio, jvm_ms, native_ms=1.0),
        }}

    def test_rejects_cell_regression(self) -> None:
        ref = self._cells(20.0, 10.0)
        new = self._cells(28.0, 14.0)  # +40% ratio, +40% jvm_ms
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(
                new, ref, max_cell_regression_pct=25.0)
        message = str(ctx.exception)
        self.assertIn("per-cell warm collateral regression", message)
        self.assertIn("tak:default", message)
        self.assertIn("--allow-cell-regression", message)

    def test_native_denominator_noise_does_not_trip(self) -> None:
        # Ratio up 40% but direct JVM ms flat: the native side moved,
        # not the JVM under test. Both legs must exceed the cap.
        ref = self._cells(20.0, 10.0)
        new = self._cells(28.0, 10.0)
        dash.verify_wave_claims(
            new, ref, max_cell_regression_pct=25.0)

    def test_sub_5ms_baseline_skipped(self) -> None:
        ref = self._cells(20.0, 4.0)
        new = self._cells(28.0, 5.6)
        dash.verify_wave_claims(
            new, ref, max_cell_regression_pct=25.0)

    def test_absent_baseline_jvm_ms_skipped(self) -> None:
        ref = self._cells(20.0, None)
        new = self._cells(28.0, 14.0)
        dash.verify_wave_claims(
            new, ref, max_cell_regression_pct=25.0)

    def test_allow_cell_regression_exact_and_bare(self) -> None:
        ref = self._cells(20.0, 10.0)
        new = self._cells(28.0, 14.0)
        dash.verify_wave_claims(
            new, ref, max_cell_regression_pct=25.0,
            allowed_cell_regressions=["tak:default"])
        dash.verify_wave_claims(
            new, ref, max_cell_regression_pct=25.0,
            allowed_cell_regressions=["tak"])
        # An unrelated exemption does not cover the regressed cell.
        with self.assertRaises(ValueError):
            dash.verify_wave_claims(
                new, ref, max_cell_regression_pct=25.0,
                allowed_cell_regressions=["fib:default"])

    def test_boundary_is_exclusive(self) -> None:
        # Exactly +25.00% is not a violation (strict ``>`` + eps).
        ref = self._cells(20.0, 10.0)
        new = self._cells(25.0, 12.5)
        dash.verify_wave_claims(
            new, ref, max_cell_regression_pct=25.0)


class SidecarGuardTests(unittest.TestCase):
    """Abort-storm / allocation-spike propagation in ``verify_wave_claims``."""

    def _cells(self, extra: dict, ref_extra: dict | None = None) -> tuple:
        ref_cell = {"native_warm_ms": 1.0, "jvm_warm_ms": 10.0,
                    "warm_ratio": 10.0}
        ref_cell.update(ref_extra or {})
        new_cell = {"native_warm_ms": 1.0, "jvm_warm_ms": 10.0,
                    "warm_ratio": 10.0}
        new_cell.update(extra)
        ref = {"id": "s-ref", "method": {},
               "cells": {"tak:default": ref_cell}}
        new = {"id": "s-new", "method": {},
               "cells": {"tak:default": new_cell}}
        return new, ref

    def test_speculation_abort_storm_rejects(self) -> None:
        # Wave-24 shape: ~20M enters, ~2 commits.
        new, ref = self._cells({"spec_attempts": 19980000,
                                "spec_successes": 2,
                                "spec_aborts": 19979998})
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(new, ref)
        self.assertIn("SPECULATION_ABORT_STORM", str(ctx.exception))
        self.assertIn("tak:default", str(ctx.exception))

    def test_storm_boundary_and_mass(self) -> None:
        # Exactly 50% aborts is not a storm (strict ``>``).
        new, ref = self._cells({"spec_attempts": 20000,
                                "spec_aborts": 10000})
        dash.verify_wave_claims(new, ref)
        # Under 10k attempts never trips, however abort-heavy.
        new, ref = self._cells({"spec_attempts": 9999,
                                "spec_aborts": 9999})
        dash.verify_wave_claims(new, ref)
        # Just over both bars trips.
        new, ref = self._cells({"spec_attempts": 10001,
                                "spec_aborts": 5001})
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(new, ref)
        self.assertIn("SPECULATION_ABORT_STORM", str(ctx.exception))

    def test_storm_exempted_by_allow_list(self) -> None:
        new, ref = self._cells({"spec_attempts": 20000,
                                "spec_aborts": 15000})
        dash.verify_wave_claims(
            new, ref, allowed_cell_regressions=["tak"])

    def test_allocation_spike_rejects(self) -> None:
        new, ref = self._cells({"alloc_bytes": 130000},
                               {"alloc_bytes": 100000})
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(new, ref)
        message = str(ctx.exception)
        self.assertIn("ALLOCATION_SPIKE", message)
        self.assertIn("tak:default", message)

    def test_allocation_spike_boundaries(self) -> None:
        # Small baselines (< 64KiB) never trip.
        new, ref = self._cells({"alloc_bytes": 120000},
                               {"alloc_bytes": 60000})
        dash.verify_wave_claims(new, ref)
        # Exactly +25.00% is not a violation (strict ``>`` + eps).
        new, ref = self._cells({"alloc_bytes": 125000},
                               {"alloc_bytes": 100000})
        dash.verify_wave_claims(new, ref)
        # Spikes exempt cleanly, and missing telemetry never trips.
        new, ref = self._cells({"alloc_bytes": 200000},
                               {"alloc_bytes": 100000})
        dash.verify_wave_claims(
            new, ref, allowed_cell_regressions=["tak:default"])
        plain_new, plain_ref = self._cells({}, {})
        dash.verify_wave_claims(plain_new, plain_ref)

    def test_bench_cells_to_map_preserves_sidecar(self) -> None:
        entry = {
            "benchmark": "tak", "variant": "default",
            "mode": "warm-jit", "runtime": "temurin",
            "blocks": 2, "native_mean_ns": 1e6,
            "jvm_mean_ns": 10e6, "ratio": 10.0,
            "classification": "regression",
            "carrier_alloc_delta_bytes": 1384800,
            "spec_attempts": 20000, "spec_successes": 5000,
            "spec_aborts": 15000,
            "sp_single_fiber_unbounded": True,
        }
        merged = dash.bench_cells_to_map([entry])
        cell = merged["tak:default"]
        self.assertEqual(cell["alloc_bytes"], 1384800)
        self.assertEqual(cell["spec_attempts"], 20000)
        self.assertEqual(cell["spec_aborts"], 15000)
        self.assertIs(cell["sp_single_fiber_unbounded"], True)
        # ``alloc_bytes`` spelling is accepted as a fallback.
        fallback = dict(entry)
        del fallback["carrier_alloc_delta_bytes"]
        fallback["alloc_bytes"] = 42
        merged = dash.bench_cells_to_map([fallback])
        self.assertEqual(merged["tak:default"]["alloc_bytes"], 42)


class SidecarAnomalyHelperTests(unittest.TestCase):
    """``detect_sidecar_anomalies`` / discovery helpers in the runner."""

    def test_storm_and_boundaries(self) -> None:
        storms = bench_runner.detect_sidecar_anomalies(
            {"spec_attempts": 20000, "spec_aborts": 15000})
        self.assertTrue(
            any("SPECULATION_ABORT_STORM" in a for a in storms))
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies(
                {"spec_attempts": 20000, "spec_aborts": 10000}), [])
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies(
                {"spec_attempts": 9999, "spec_aborts": 9999}), [])
        self.assertEqual(bench_runner.detect_sidecar_anomalies({}), [])
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies("nope"), [])

    def test_switchpoint_invalidation(self) -> None:
        metrics = {"switch_points": {"single_fiber_unbounded": False}}
        flagged = bench_runner.detect_sidecar_anomalies(
            metrics, expect_single_fiber=True)
        self.assertTrue(
            any("SWITCHPOINT_SINGLE_FIBER_INVALIDATED" in a
                for a in flagged))
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies(
                {"switch_points": {"single_fiber_unbounded": True}},
                expect_single_fiber=True), [])
        # No expectation, no finding.
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies(metrics), [])

    def test_allocation_spike(self) -> None:
        flagged = bench_runner.detect_sidecar_anomalies(
            {"carrier_alloc_delta_bytes": 130000},
            baseline_alloc_bytes=100000)
        self.assertTrue(
            any("ALLOCATION_SPIKE" in a for a in flagged))
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies(
                {"carrier_alloc_delta_bytes": 125000},
                baseline_alloc_bytes=100000), [])
        self.assertEqual(
            bench_runner.detect_sidecar_anomalies(
                {"carrier_alloc_delta_bytes": 200000},
                baseline_alloc_bytes=60000), [])
        # ``alloc_bytes`` spelling works too.
        flagged = bench_runner.detect_sidecar_anomalies(
            {"alloc_bytes": 130000}, baseline_alloc_bytes=100000)
        self.assertTrue(
            any("ALLOCATION_SPIKE" in a for a in flagged))

    def test_parse_sidecar_last_record_wins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "m.jsonl"
            path.write_text(
                '{"carrier_alloc_delta_bytes": 10}\n'
                'not json\n'
                '{"carrier_alloc_delta_bytes": 20, '
                '"spec_attempts": 5}\n',
                encoding="utf-8")
            record = bench_runner.parse_bench_metrics_sidecar(path)
            self.assertEqual(
                record.get("carrier_alloc_delta_bytes"), 20)
            self.assertEqual(record.get("spec_attempts"), 5)
            self.assertEqual(
                bench_runner.parse_bench_metrics_sidecar(
                    Path(tmp) / "absent.jsonl"), {})

    def test_aggregate_sidecar_metrics(self) -> None:
        agg = bench_runner.aggregate_sidecar_metrics([
            {"carrier_alloc_delta_bytes": 100,
             "spec_attempts": 12000, "spec_aborts": 9000,
             "switch_points": {"single_fiber_unbounded": True}},
            {"carrier_alloc_delta_bytes": 300,
             "spec_attempts": 12000, "spec_aborts": 9000,
             "switch_points": {"single_fiber_unbounded": True}},
        ])
        self.assertEqual(agg["alloc_bytes"], 200.0)
        self.assertEqual(agg["spec_attempts"], 24000)
        self.assertEqual(agg["spec_aborts"], 18000)
        self.assertIs(agg["sp_single_fiber_unbounded"], True)
        # 75% aborts at 24k attempts: the campaign total storms.
        self.assertTrue(
            any("SPECULATION_ABORT_STORM" in a
                for a in agg["anomalies"]))
        # One invalidated fork poisons the conjunction.
        agg = bench_runner.aggregate_sidecar_metrics([
            {"switch_points": {"single_fiber_unbounded": True}},
            {"switch_points": {"single_fiber_unbounded": False}},
        ])
        self.assertIs(agg["sp_single_fiber_unbounded"], False)
        self.assertIsNone(agg["alloc_bytes"])
        # Empty input aggregates to Nones, never zeroes.
        agg = bench_runner.aggregate_sidecar_metrics([{}, {}])
        self.assertIsNone(agg["alloc_bytes"])
        self.assertIsNone(agg["spec_attempts"])
        self.assertIsNone(agg["spec_aborts"])
        self.assertIsNone(agg["sp_single_fiber_unbounded"])
        self.assertEqual(agg["anomalies"], [])


class CollateralCliTests(unittest.TestCase):
    """End-to-end collateral gates on ``--ingest-bench-json``."""

    DARWIN3 = "aarch64-darwin-3"

    def _history_with_prior(self, tmp_path, prior_id,
                            warm, cold=None, host=None):
        history_path = tmp_path / "perf-history.json"
        history = {"schema_version": 1, "scale": "log10",
                   "snapshots": []}
        snap = dash.make_snapshot(
            snapshot_id=prior_id,
            timestamp="2026-11-10T00:00:00Z", commit="aaa",
            label="prior", warm=warm, cold=cold or {}, tier_map={},
            host=host if host is not None else self.DARWIN3)
        dash.upsert_snapshot(history, snap)
        dash.save_history(history_path, history)
        return history_path

    def _bench_cell(self, benchmark, variant, ratio, native_ms=1.0,
                    jvm_ms=None, mode="warm-jit"):
        return {
            "benchmark": benchmark, "variant": variant, "mode": mode,
            "runtime": "temurin", "blocks": 2, "native_blocks": 2,
            "jvm_blocks": 2, "native_mean_ns": native_ms * 1e6,
            "jvm_mean_ns": (
                jvm_ms if jvm_ms is not None else native_ms * ratio
            ) * 1e6,
            "ratio": ratio, "classification": "regression",
        }

    def _write_bench(self, tmp_path, name, cells, host=None):
        target = tmp_path / name
        payload: dict = {"cells": cells, "tier": "all"}
        if host is not None:
            payload["environment"] = {
                "host": host, "ncpu": 8, "max_loadavg_1m": 1.0}
        target.write_text(json.dumps(payload), encoding="utf-8")
        return target

    def _ingest(self, history_path, bench_path, snap_id, extra=None):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench_path),
                "--id", snap_id,
            ] + list(extra or []))
        return rc, err.getvalue()

    def _warm_map(self, entries):
        return {cell: {"native_ms": native, "jvm_ms": jvm, "ratio": r}
                for cell, (native, jvm, r) in entries.items()}

    def test_longitudinal_defaults_reject_cell_regression(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, "2026-11-10-post-wave2",
                self._warm_map({
                    "fib:default": (1.0, 20.0, 20.0),
                    "tak:default": (1.0, 10.0, 10.0),
                }))
            before = history_path.read_bytes()
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 16.0, jvm_ms=16.0),
                self._bench_cell("tak", "default", 14.0, jvm_ms=14.0),
            ], host=self.DARWIN3)
            # fib improves 20% (claim passes); tak regresses +40% on
            # both legs; warm/cold geomean caps are parked at 100%.
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default",
                 "--max-warm-geomean-regression-pct", "100",
                 "--max-cold-geomean-regression-pct", "100"])
            self.assertEqual(rc, 2)
            self.assertIn("per-cell warm collateral regression", err)
            self.assertIn("tak:default", err)
            self.assertIn("--allow-cell-regression", err)
            self.assertEqual(history_path.read_bytes(), before)
            # Bare-benchmark exemption records and lets the ingest pass.
            rc, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default",
                 "--max-warm-geomean-regression-pct", "100",
                 "--max-cold-geomean-regression-pct", "100",
                 "--allow-cell-regression", "tak"])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(
                s for s in history["snapshots"]
                if s["id"] == "2026-11-15-post-wave29-darwin3")
            self.assertEqual(
                snap["method"].get("allowed_cell_regressions"), ["tak"])

    def test_longitudinal_defaults_reject_cold_regression(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, "2026-11-10-post-wave2",
                self._warm_map({"fib:default": (1.0, 20.0, 20.0)}),
                cold={"tak:default": {
                    "native_ms": 1.0, "jvm_ms": 100.0, "ratio": 10.0}})
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 16.0, jvm_ms=16.0),
                self._bench_cell("tak", "default", 10.8, native_ms=10.0,
                                 jvm_ms=108.0, mode="cold-e2e"),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default"])
            self.assertEqual(rc, 2)
            self.assertIn("cold geomean collateral regression", err)

    def test_explicit_flag_on_non_longitudinal_id(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, "s1",
                self._warm_map({"fib:default": (1.0, 20.0, 20.0)}),
                host=None)
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 28.0, jvm_ms=28.0),
            ])
            # No flags on a non-longitudinal id: unchanged behavior.
            rc, _ = self._ingest(history_path, bench, "s2")
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            history["snapshots"] = [
                s for s in history["snapshots"] if s["id"] != "s2"]
            dash.save_history(history_path, history)
            # An explicit per-cell cap fails closed on the same ingest.
            rc, err = self._ingest(
                history_path, bench, "s2",
                ["--max-cell-regression-pct", "25.0"])
            self.assertEqual(rc, 2)
            self.assertIn("per-cell warm collateral regression", err)

    def test_old_synthetic_ids_unchanged_without_flags(self) -> None:
        # Direct unit-test style snapshots with no caps: even a +50%
        # regression passes, preserving the pre-trap contract.
        ref = _snap_with_cells(
            {"fib:default": _warm_cell(20.0, 20.0)}, "s-ref")
        new = _snap_with_cells(
            {"fib:default": _warm_cell(30.0, 30.0)}, "s-new")
        dash.verify_wave_claims(new, ref)

    def test_phantom_42pct_cold_breakthrough_from_native_skew_rejected(self) -> None:
        # Exact Wave 25 post-mortem scenario: jvm_cold_ms worsened +0.28%
        # (122.4 -> 122.74 ms) while native_cold_ms inflated +71%
        # (10.0 -> 17.10 ms), manufacturing a -41.5% cold_ratio drop
        # (12.24x -> 7.18x). Must fail closed unless --allow-native-rebaseline.
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, "2026-11-10-post-wave2",
                self._warm_map({"fib:default": (1.0, 20.0, 20.0)}),
                cold={"tak:default": {"native_ms": 10.0, "jvm_ms": 122.4,
                                      "ratio": 12.24}})
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 15.0, native_ms=1.0,
                                 jvm_ms=15.0),
                self._bench_cell("tak", "default", 7.18, native_ms=17.10,
                                 jvm_ms=122.74, mode="cold-e2e"),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default:20"])
            self.assertEqual(rc, 2)
            self.assertIn("PHANTOM_BREAKTHROUGH_DENOMINATOR_SHIFT", err)

            # Intentional native refresh override succeeds explicitly.
            rc_ok, _ = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default:20",
                 "--allow-native-rebaseline"])
            self.assertEqual(rc_ok, 0)

    def test_claim_target_rejects_ratio_drop_when_jvm_ms_flat(self) -> None:
        # Claimed target's ratio dropped -42% only because native_ms
        # inflated +72% while jvm_ms actually rose +0.25%.
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = self._history_with_prior(
                tmp_path, "2026-11-10-post-wave2",
                self._warm_map({"fib:default": (1.0, 20.0, 20.0)}))
            bench = self._write_bench(tmp_path, "s.json", [
                self._bench_cell("fib", "default", 11.65, native_ms=1.72,
                                 jvm_ms=20.05),
            ], host=self.DARWIN3)
            rc, err = self._ingest(
                history_path, bench, "2026-11-15-post-wave29-darwin3",
                ["--claim-target", "fib:default:20"])
            self.assertEqual(rc, 2)
            self.assertIn("did not move", err)

    def test_survivor_bias_dropped_slow_cells_rejected(self) -> None:
        # Losing a 90x cell from a >=30-cell baseline artificially lowers
        # the geomean; verify_wave_claims must fail closed unless exempted.
        ref_map = {f"c{i}:default": (1.0, 10.0, 10.0) for i in range(34)}
        ref_map["slow90:default"] = (1.0, 90.0, 90.0)
        new_map = {f"c{i}:default": (1.0, 9.5, 9.5) for i in range(34)}
        ref = dash.make_snapshot(
            snapshot_id="ref", timestamp="2026-11-16T00:00:00Z", commit="a",
            label="ref", warm=self._warm_map(ref_map), cold={}, tier_map={})
        new = dash.make_snapshot(
            snapshot_id="new", timestamp="2026-11-16T01:00:00Z", commit="b",
            label="new", warm=self._warm_map(new_map), cold={}, tier_map={})
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(
                new, ref, max_warm_geomean_regression_pct=2.0)
        self.assertIn("SURVIVOR_BIAS_CELL_LOSS", str(ctx.exception))
        self.assertIn("slow90:default", str(ctx.exception))
        # Explicit --allow-cell-regression exemption allows it.
        dash.verify_wave_claims(
            new, ref, max_warm_geomean_regression_pct=2.0,
            allowed_cell_regressions=["slow90:default"])


class NofibSpeedStratificationTests(unittest.TestCase):
    """Stratified fast/norm/slow NoFib slots, guards, and rendering."""

    def _entry(self, name: str, ratio: float, **overrides: object) -> dict:
        entry: dict = {
            "benchmark": name, "category": "real", "ok": True,
            "status": "ok (byte-identical)", "ratio_jvm_native": ratio,
            "native_ms_median": 100.0, "jvm_ms_median": 100.0 * ratio,
        }
        entry.update(overrides)
        return entry

    def _payload(self, speed: object = None,
                 variant: object = None) -> dict:
        payload: dict = {
            "results": [
                self._entry("sub", 50.0,
                            native_ms_median=100.0, jvm_ms_median=5000.0),
                self._entry("sup", 2.0,
                            native_ms_median=100.0, jvm_ms_median=200.0),
            ],
        }
        if speed is not None:
            payload["speed"] = speed
        if variant is not None:
            payload["jvm_variant"] = variant
        return payload

    def _snapshot(self, snap_id: str = "2026-11-15-test") -> dict:
        return dash.make_snapshot(
            snapshot_id=snap_id,
            timestamp="2026-11-15T00:00:00Z", commit="abc",
            label="test",
            warm={"a:v": {"native_ms": 1.0, "jvm_ms": 2.0, "ratio": 2.0}},
            cold={}, tier_map={},
        )

    def _summary(self, speed: str, geo: float,
                 benches: dict | None = None) -> dict:
        return {
            "speed": speed,
            "benchmarks": benches if benches is not None else {},
            "passed": 2, "total": 2,
            "geomean_ratio": geo,
            "log10_geomean_ratio": math.log10(geo),
            "category_geomeans": {
                "imaginary": geo * 1.1, "real": geo * 0.9,
                "shootout": geo, "spectral": geo * 1.2,
            },
            "p10_ratio": 1.5, "p50_ratio": geo, "p90_ratio": 9.0,
        }

    def _strat_history(self) -> dict:
        sub_f = {"category": "real", "ratio": 50.0,
                 "native_ms": 100.0, "jvm_ms": 5000.0}
        sup_f = {"category": "real", "ratio": 2.0,
                 "native_ms": 100.0, "jvm_ms": 200.0}
        # Marginal 0.50x (sub-native) and 6.44x / Amp 3.00x (superlinear).
        sub_s = {"category": "real", "ratio": 5.45,
                 "native_ms": 1000.0, "jvm_ms": 5450.0}
        sup_s = {"category": "real", "ratio": 6.0,
                 "native_ms": 1000.0, "jvm_ms": 6000.0}
        return {
            "schema_version": 1, "scale": "log10",
            "snapshots": [
                {
                    "id": "2026-11-09-pre-wave1",
                    "timestamp": "2026-11-09T00:00:00Z",
                    "commit": "d860ad7db", "label": "pre",
                    "suite_summary": {}, "cells": {},
                    "nofib_summary": self._summary("fast", 6.0, {}),
                },
                {
                    "id": "2026-11-15-post-wave99",
                    "timestamp": "2026-11-15T00:00:00Z",
                    "commit": "abc", "label": "strat",
                    "suite_summary": {}, "cells": {},
                    "nofib_summary": self._summary(
                        "fast", 6.0, {"sub": sub_f, "sup": sup_f}),
                    "nofib_slow_summary": self._summary(
                        "slow", 5.0, {"sub": sub_s, "sup": sup_s}),
                    "graal_nofib_norm_summary": self._summary(
                        "norm", 4.0, {}),
                },
            ],
        }

    def test_build_summary_records_speed_and_ms(self) -> None:
        data = {
            "speed": "slow",
            "results": [
                self._entry("full", 10.0),
                {"benchmark": "alt-spell", "category": "imaginary",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 20.0,
                 "native_median_ms": 50.0, "jvm_median_ms": 1000.0},
                {"benchmark": "no-ms", "category": "real",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 30.0},
                {"benchmark": "zero-ms", "category": "real",
                 "ok": True, "status": "ok (byte-identical)",
                 "ratio_jvm_native": 40.0,
                 "native_ms_median": 0.0, "jvm_ms_median": 5.0},
            ],
        }
        summary = dash._build_nofib_summary(data)
        self.assertEqual(summary["speed"], "slow")
        # All legacy fields keep identical semantics.
        for key in ("benchmarks", "passed", "total", "geomean_ratio",
                    "log10_geomean_ratio", "category_geomeans",
                    "p10_ratio", "p50_ratio", "p90_ratio", "min_ratio",
                    "max_ratio", "slowest", "fastest"):
            self.assertIn(key, summary)
        self.assertEqual(summary["passed"], 4)
        self.assertAlmostEqual(
            summary["geomean_ratio"], dash.safe_geomean(
                [10.0, 20.0, 30.0, 40.0]))
        benches = summary["benchmarks"]
        self.assertEqual(
            benches["full"], {"category": "real", "ratio": 10.0,
                              "native_ms": 100.0, "jvm_ms": 1000.0})
        self.assertEqual(benches["alt-spell"]["native_ms"], 50.0)
        self.assertEqual(benches["alt-spell"]["jvm_ms"], 1000.0)
        self.assertNotIn("native_ms", benches["no-ms"])
        self.assertNotIn("jvm_ms", benches["no-ms"])
        self.assertNotIn("native_ms", benches["zero-ms"])

    def test_build_summary_speed_defaults_fast(self) -> None:
        summary = dash._build_nofib_summary(self._payload())
        self.assertEqual(summary["speed"], "fast")
        for speed in ("", "fast", "FAST"):
            payload = self._payload(speed=speed)
            self.assertEqual(
                dash._build_nofib_summary(payload)["speed"], "fast")
        with self.assertRaises(ValueError):
            dash._build_nofib_summary(self._payload(speed="warp"))

    def test_real_baseline_summary_is_fast_with_ms(self) -> None:
        data = json.loads(NOFIB_JSON.read_text(encoding="utf-8"))
        snap = self._snapshot()
        dash.attach_nofib(snap, data)
        summary = snap["nofib_summary"]
        self.assertEqual(summary["speed"], "fast")
        self.assertEqual(summary["passed"], 114)
        for record in summary["benchmarks"].values():
            self.assertGreater(record["native_ms"], 0)
            self.assertGreater(record["jvm_ms"], 0)

    def test_fast_slots_reject_norm_and_slow(self) -> None:
        for speed in ("norm", "slow"):
            with self.assertRaises(ValueError) as ctx:
                dash.attach_nofib(self._snapshot(),
                                  self._payload(speed=speed))
            self.assertIn("fast", str(ctx.exception).lower())
            snap = self._snapshot()
            with self.assertRaises(ValueError):
                dash.attach_nofib(snap, self._payload(speed=speed))
            self.assertNotIn("nofib_summary", snap)
            graal_snap = self._snapshot()
            with self.assertRaises(ValueError):
                dash.attach_graal_nofib(
                    graal_snap,
                    self._payload(speed=speed, variant="graal"))
            self.assertNotIn("graal_nofib_summary", graal_snap)

    def test_attach_nofib_speed_slots_and_guards(self) -> None:
        cases = [
            ("norm", "temurin", None, "nofib_norm_summary"),
            ("slow", "temurin", None, "nofib_slow_summary"),
            ("norm", "graal", "graal", "graal_nofib_norm_summary"),
            ("slow", "graal", "graal", "graal_nofib_slow_summary"),
        ]
        for speed, variant, payload_variant, slot in cases:
            snap = self._snapshot()
            dash.attach_nofib_speed(
                snap, self._payload(speed=speed,
                                    variant=payload_variant),
                speed=speed, variant=variant)
            self.assertEqual(snap[slot]["speed"], speed)
            self.assertIn("sub", snap[slot]["benchmarks"])
            # Stratified ingest never touches the canonical fast slots.
            self.assertNotIn("nofib_summary", snap)
            self.assertNotIn("graal_nofib_summary", snap)
        # Speed mismatch (including absent speed normalizing to fast).
        for payload_speed in ("fast", None, "slow"):
            with self.assertRaises(ValueError):
                dash.attach_nofib_speed(
                    self._snapshot(),
                    self._payload(speed=payload_speed),
                    speed="norm")
        # Variant mismatch.
        with self.assertRaises(ValueError):
            dash.attach_nofib_speed(
                self._snapshot(),
                self._payload(speed="norm", variant="graal"),
                speed="norm", variant="temurin")
        with self.assertRaises(ValueError):
            dash.attach_nofib_speed(
                self._snapshot(),
                self._payload(speed="norm", variant="temurin"),
                speed="norm", variant="graal")
        # Cross-host guard, then explicit override.
        snap = self._snapshot()
        snap["host"] = "host-a"
        payload = self._payload(speed="norm")
        payload["host"] = "host-b"
        with self.assertRaises(ValueError):
            dash.attach_nofib_speed(snap, payload, speed="norm")
        dash.attach_nofib_speed(snap, payload, speed="norm",
                               allow_cross_host=True)
        self.assertEqual(snap["nofib_norm_summary"]["speed"], "norm")

    def test_cli_stratified_ingest_fresh_and_nofib_into(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            dash.save_history(
                history_path,
                {"schema_version": 1, "scale": "log10", "snapshots": []})
            bench_path = _write_cells(tmp_path / "bench.json", [
                _warm_raw_cell("fib", ratio=20.0, jvm_ms=20.0,
                               native_ms=1.0),
            ])
            norm_path = tmp_path / "norm.json"
            norm_path.write_text(
                json.dumps(self._payload(speed="norm")), encoding="utf-8")
            slow_path = tmp_path / "slow.json"
            slow_path.write_text(
                json.dumps(self._payload(speed="slow")), encoding="utf-8")
            snap_id = "2026-11-15-test-strat"
            # Fresh snapshot creation: bench ingest + norm/slow in one call.
            rc = dash.main([
                "--history", str(history_path),
                "--id", snap_id,
                "--ingest-bench-json", str(bench_path),
                "--ingest-nofib-norm-json", str(norm_path),
                "--ingest-nofib-slow-json", str(slow_path),
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (snap,) = history["snapshots"]
            self.assertEqual(snap["nofib_norm_summary"]["speed"], "norm")
            self.assertEqual(snap["nofib_slow_summary"]["speed"], "slow")
            self.assertIn("native_ms",
                          snap["nofib_norm_summary"]["benchmarks"]["sub"])
            self.assertNotIn("nofib_summary", snap)
            # --nofib-into adds a Graal norm slot to the same snapshot.
            graal_norm_path = tmp_path / "graal-norm.json"
            graal_norm_path.write_text(
                json.dumps(self._payload(speed="norm", variant="graal")),
                encoding="utf-8")
            rc = dash.main([
                "--history", str(history_path),
                "--nofib-into", snap_id,
                "--ingest-graal-nofib-norm-json", str(graal_norm_path),
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            (snap,) = history["snapshots"]
            self.assertEqual(
                snap["graal_nofib_norm_summary"]["speed"], "norm")
            # Earlier stratified slots survive the second ingest.
            self.assertEqual(snap["nofib_norm_summary"]["speed"], "norm")
            self.assertEqual(snap["nofib_slow_summary"]["speed"], "slow")
            # A mismatched payload is rejected without touching the slot.
            bad_path = tmp_path / "bad.json"
            bad_path.write_text(
                json.dumps(self._payload(speed="slow")), encoding="utf-8")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--nofib-into", snap_id,
                    "--ingest-nofib-norm-json", str(bad_path),
                ])
            self.assertEqual(rc, 2)
            history = dash.load_history(history_path)
            (snap,) = history["snapshots"]
            self.assertEqual(snap["nofib_norm_summary"]["speed"], "norm")

    def test_cli_fast_flag_rejects_norm_payload(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            snap = self._snapshot()
            dash.save_history(
                history_path,
                {"schema_version": 1, "scale": "log10",
                 "snapshots": [snap]})
            norm_path = tmp_path / "norm.json"
            norm_path.write_text(
                json.dumps(self._payload(speed="norm")), encoding="utf-8")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = dash.main([
                    "--history", str(history_path),
                    "--id", snap["id"],
                    "--ingest-nofib-json", str(norm_path),
                ])
            self.assertEqual(rc, 2)
            self.assertIn("norm", err.getvalue().lower())
            history = dash.load_history(history_path)
            self.assertNotIn("nofib_summary", history["snapshots"][0])

    def test_render_markdown_stratified_tables_and_scaling(self) -> None:
        md = dash.render_markdown(self._strat_history())
        self.assertIn(
            "## 4b · NoFib speed stratification (`fast` / `norm` / `slow`)",
            md)
        self.assertIn(
            "| Speed | Runtime | Passed / Total | Geomean | log10 |", md)
        self.assertIn("| `fast` | Temurin | 2/2 | 6.00x |", md)
        self.assertIn("| `slow` | Temurin | 2/2 | 5.00x |", md)
        self.assertIn("| `norm` | GraalVM | 2/2 | 4.00x |", md)
        self.assertIn("Longitudinal speed-stratified history", md)
        self.assertIn(
            "| Snapshot | Commit | fast Geomean | norm Geomean |", md)
        self.assertIn("`2026-11-15-post-wave99`", md)
        # Sub-native highlight (marginal < 1.0x) and superlinear outlier.
        self.assertIn("marginal `0.50x`", md)
        self.assertIn("Amp `3.00x`", md)
        self.assertIn(
            "| Benchmark | fast (nat/jvm/ratio) | norm (nat/jvm/ratio) |",
            md)
        self.assertIn("Marginal ΔJVM/ΔNat", md)

    def test_render_html_stratified_card_and_badges(self) -> None:
        html = dash.render_html(self._strat_history())
        self.assertIn(
            "<h2>4b · NoFib speed stratification (fast / norm / slow)</h2>",
            html)
        self.assertIn("Temurin slow: 5.00x", html)
        self.assertIn("GraalVM norm: 4.00x", html)
        self.assertIn("<svg", html)
        self.assertIn("R_fast", html)
        self.assertIn("Marginal", html)
        # Green sub-native badge and amber superlinear badge.
        self.assertIn("background:#dcfce7", html)
        self.assertIn("background:#fef3c7", html)
        self.assertIn("Sub-native", html)
        self.assertIn("Superlinear", html)
        self.assertIn("spectral", html)

    def test_stratified_empty_state_fast_only(self) -> None:
        history = {
            "schema_version": 1, "scale": "log10",
            "snapshots": [
                _nofib_snap("2026-11-09-pre-wave1", {
                    "a1": ("imaginary", 8.0),
                }),
            ],
        }
        self.assertEqual(
            dash.render_nofib_stratified_markdown(
                history["snapshots"]), "")
        self.assertEqual(
            dash.render_nofib_stratified_html(history["snapshots"]), "")
        md = dash.render_markdown(history)
        html = dash.render_html(history)
        self.assertNotIn("4b ·", md)
        self.assertNotIn("4b ·", html)


def _speed_snap(
    snap_id: str,
    speeds: dict[str, float],
    commit: str = "c",
) -> dict:
    """Snapshot carrying NoFib speed slots with bare geomean summaries."""
    snap: dict = {
        "id": snap_id,
        "timestamp": "2026-11-10T00:00:00Z",
        "commit": commit,
        "label": snap_id,
        "suite_summary": {},
        "cells": {},
    }
    for slot, geo in speeds.items():
        snap[slot] = {
            "benchmarks": {},
            "passed": 2,
            "total": 2,
            "geomean_ratio": geo,
            "log10_geomean_ratio": math.log10(geo),
            "category_geomeans": {},
            "p10_ratio": 1.5,
            "p50_ratio": geo,
            "p90_ratio": 9.0,
        }
    return snap


class NofibSpeedFallbackTests(unittest.TestCase):
    """NoFib (fast/norm/slow) first-class surfacing with fallbacks."""

    def _history(self) -> dict:
        return {
            "schema_version": 1,
            "scale": "log10",
            "snapshots": [
                _speed_snap(
                    "2026-11-09-pre-wave1",
                    {"nofib_summary": 6.0,
                     "nofib_slow_summary": 7.2},
                    commit="aaa"),
                _speed_snap(
                    "2026-11-10-post-wave2",
                    {"nofib_summary": 5.5,
                     "nofib_norm_summary": 7.1},
                    commit="bbb"),
            ],
        }

    def test_slot_value_current_fallback_and_never(self) -> None:
        snaps = self._history()["snapshots"]
        value, source, current = dash.nofib_speed_slot_value(
            snaps, 1, "nofib_norm_summary")
        self.assertAlmostEqual(value, 7.1)
        self.assertEqual(source, "2026-11-10-post-wave2")
        self.assertTrue(current)
        # Latest snapshot never ingested slow: falls back to wave-1.
        value, source, current = dash.nofib_speed_slot_value(
            snaps, 1, "nofib_slow_summary")
        self.assertAlmostEqual(value, 7.2)
        self.assertEqual(source, "2026-11-09-pre-wave1")
        self.assertFalse(current)
        # GraalVM slow was never ingested anywhere.
        self.assertEqual(
            dash.nofib_speed_slot_value(
                snaps, 1, "graal_nofib_slow_summary"),
            (None, None, False))
        # Out-of-range index clamps to the latest snapshot.
        value, _, current = dash.nofib_speed_slot_value(
            snaps, 99, "nofib_summary")
        self.assertAlmostEqual(value, 5.5)
        self.assertTrue(current)
        self.assertEqual(
            dash.nofib_speed_slot_value([], 0, "nofib_summary"),
            (None, None, False))

    def test_kpi_rows_surface_all_speeds_side_by_side(self) -> None:
        rows = dash.nofib_speed_kpi_rows(self._history()["snapshots"])
        self.assertEqual(len(rows), 6)
        by_key = {(r["runtime"], r["speed"]): r for r in rows}
        self.assertAlmostEqual(
            by_key[("Temurin", "fast")]["value"], 5.5)
        self.assertTrue(by_key[("Temurin", "fast")]["is_current"])
        slow = by_key[("Temurin", "slow")]
        self.assertAlmostEqual(slow["value"], 7.2)
        self.assertFalse(slow["is_current"])
        self.assertEqual(slow["source_id"], "2026-11-09-pre-wave1")
        never = by_key[("GraalVM", "slow")]
        self.assertIsNone(never["value"])
        self.assertIsNone(never["source_id"])

    def test_kpi_rows_empty_without_nofib(self) -> None:
        snaps = [_speed_snap("2026-11-09-pre-wave1", {})]
        self.assertEqual(dash.nofib_speed_kpi_rows(snaps), [])
        self.assertEqual(dash.render_nofib_speed_kpi_markdown(snaps), "")
        self.assertEqual(dash.render_nofib_speed_kpi_html(snaps), "")

    def test_kpi_markdown_and_html_fallback(self) -> None:
        snaps = self._history()["snapshots"]
        md = dash.render_nofib_speed_kpi_markdown(snaps)
        self.assertIn("## 1b · NoFib speed geomeans", md)
        self.assertIn("| Temurin | `slow` | 7.20x |", md)
        self.assertIn("last:", md)
        self.assertIn("never run", md)
        html = dash.render_nofib_speed_kpi_html(snaps)
        self.assertIn("<h2>1b · NoFib speed geomeans", html)
        self.assertIn("Temurin slow: last 7.20x", html)
        self.assertIn("GraalVM slow:", html)
        self.assertIn("never run", html)
        # Full renderers surface the KPI strip near the top.
        full_md = dash.render_markdown(self._history())
        self.assertIn("## 1b · NoFib speed geomeans", full_md)
        full_html = dash.render_html(self._history())
        self.assertIn("1b · NoFib speed geomeans", full_html)

    def test_per_wave_rows_carry_norm_slow_with_fallback(self) -> None:
        rows = dash.per_wave_rows(self._history()["snapshots"])
        self.assertAlmostEqual(rows[0]["nofib_slow_geomean"], 7.2)
        self.assertTrue(rows[0]["nofib_slow_current"])
        self.assertAlmostEqual(rows[1]["nofib_slow_geomean"], 7.2)
        self.assertFalse(rows[1]["nofib_slow_current"])
        self.assertEqual(
            rows[1]["nofib_slow_source"], "2026-11-09-pre-wave1")
        self.assertAlmostEqual(rows[1]["nofib_norm_geomean"], 7.1)
        self.assertTrue(rows[1]["nofib_norm_current"])
        self.assertIsNone(rows[0]["nofib_norm_geomean"])
        md = dash.render_per_wave_markdown(self._history()["snapshots"])
        self.assertIn("NoFib norm", md)
        self.assertIn("NoFib slow", md)
        self.assertIn("7.20x (last:", md)
        html = dash.render_per_wave_html(self._history()["snapshots"])
        self.assertIn("NoFib norm", html)
        self.assertIn("NoFib slow", html)
        self.assertIn("(last:", html)

    def test_chart1_plots_nofib_speeds_with_legend(self) -> None:
        snaps = self._history()["snapshots"]
        svg = dash.svg_trend(snaps)
        self.assertIn("NoFib slow (Temurin)", svg)
        self.assertIn("NoFib norm (Temurin)", svg)
        self.assertIn("NoFib fast (Temurin)", svg)
        self.assertIn('data-family="nofib"', svg)
        # Fast-only histories render no NoFib series at all.
        bare = [_speed_snap("2026-11-09-pre-wave1",
                            {"nofib_summary": 6.0})]
        bare_svg = dash.svg_trend(bare)
        # Only the fast series exists; norm/slow stay out of the chart.
        self.assertIn("NoFib fast (Temurin)", bare_svg)
        self.assertNotIn("NoFib slow", bare_svg)
        self.assertNotIn("NoFib norm", bare_svg)
        no_nofib = [_speed_snap("2026-11-09-pre-wave1", {})]
        self.assertNotIn("NoFib", dash.svg_trend(no_nofib))
        self.assertEqual(
            dash._nofib_trend_legend_swatches_html(no_nofib), "")

    def test_stratified_summary_falls_back_to_last_seen(self) -> None:
        snaps = self._history()["snapshots"]
        md = dash.render_nofib_stratified_markdown(snaps)
        # Latest snapshot lacks slow: summary shows the earlier value.
        self.assertIn("| `slow` | Temurin | — | last: 7.20x @", md)
        self.assertIn("never run", md)
        self.assertIn("latest snapshot: `2026-11-10-post-wave2`", md)
        # Longitudinal history covers every snapshot, not just stratified.
        self.assertIn("`2026-11-09-pre-wave1`", md)
        self.assertIn("`2026-11-10-post-wave2`", md)
        html = dash.render_nofib_stratified_html(snaps)
        self.assertIn("Temurin slow: last 7.20x", html)
        self.assertIn("never run", html)
        self.assertIn("R_fast", html)


class PerfHollowDotsTriadTests(unittest.TestCase):
    """Lane 66 triad: ``backend_failures`` ingest + merged coverage dots.

    Positive (+): ``--ingest-llvm/clr/wasm-bench-json`` record why-not
    reasons for non-passing cells while preserving passing ratios, and
    Section 2 renders every ``(cell, backend)`` in the single left-hand
    ``T G C A W L`` dot grid: filled for measured, hollow backend-colored
    for failed/blocked (exact why-not tooltip), faint for not yet run.
    Negative (-): zero ``"not yet qualified"`` strings anywhere, malformed
    / HTML-special failure strings escaped cleanly, zero ``None``/``NaN``.
    Regression: the real longitudinal history re-renders cleanly through
    the dashboard hygiene and JS gates.
    """

    def _bench_passing(self, benchmark: str, runtime: str,
                       ratio: float = 9.5) -> dict:
        return {
            "benchmark": benchmark, "variant": "default", "mode": "warm-jit",
            "runtime": runtime, "blocks": 3, "native_blocks": 3,
            "target_blocks": 3, "native_mean_ns": 1_000_000.0,
            "target_mean_ns": 1_000_000.0 * ratio, "ratio": ratio,
            "classification": "ok",
        }

    def _bench_failing(self, benchmark: str, runtime: str, note: object,
                       classification: str = "target-execute-failed") -> dict:
        return {
            "benchmark": benchmark, "variant": "default", "mode": "warm-jit",
            "runtime": runtime, "blocks": 3, "native_blocks": 3,
            "target_blocks": 0, "native_mean_ns": 1_000_000.0,
            "target_mean_ns": None, "ratio": None,
            "classification": classification, "note": note,
        }

    def _canonical_receipt(self, benchmark: str, target: str,
                           status: str, **extra: object) -> dict:
        record: dict = {
            "benchmark": benchmark, "variant": "default",
            "tier": "t1", "target": target, "status": status,
        }
        record.update(extra)
        return record

    def _write_cells(self, tmp: Path, name: str, cells: list) -> Path:
        target = tmp / name
        target.write_text(json.dumps({"cells": cells}), encoding="utf-8")
        return target

    def _ingest(self, history_path: Path, args: list) -> dict:
        rc = dash.main([
            "--history", str(history_path),
            "--id", "2026-11-10-post-wave99",
            "--allow-partial-backend-cells",
            *args,
        ])
        self.assertEqual(rc, 0)
        history = dash.load_history(history_path)
        return next(
            s for s in history["snapshots"]
            if s["id"] == "2026-11-10-post-wave99")

    def test_bench_shape_failures_recorded_passing_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            history_path.write_text(json.dumps(
                {"schema_version": 1, "scale": "log10", "snapshots": []}),
                encoding="utf-8")
            bench = self._write_cells(tmp_path, "multi.json", [
                self._bench_passing("fib", "llvm", ratio=9.5),
                self._bench_failing(
                    "collatz", "llvm",
                    "target compile failed: clang exit 1 (boom)"),
                self._bench_passing("fib", "clr", ratio=4.25),
                self._bench_failing(
                    "collatz", "clr", "blocked: runtime-unavailable",
                    classification="blocked:runtime"),
                self._bench_failing(
                    "collatz", "wasmgc", "execute-timeout after 60s"),
            ])
            snap = self._ingest(history_path, [
                "--ingest-llvm-bench-json", str(bench),
                "--ingest-clr-bench-json", str(bench),
                "--ingest-wasm-bench-json", str(bench),
            ])
            cells = snap["cells"]
            # Passing ratios preserved exactly.
            self.assertAlmostEqual(
                cells["fib:default"]["llvm_phaseb_warm_ratio"], 9.5)
            self.assertAlmostEqual(
                cells["fib:default"]["clr_net10_warm_ratio"], 4.25)
            # Non-passing cells carry exact why-not records.
            llvm_fail = cells["collatz:default"]["backend_failures"][
                "llvm_phaseb"]
            self.assertEqual(
                llvm_fail,
                {"status": "target-execute-failed",
                 "reason": "target compile failed: clang exit 1 (boom)"})
            clr_fail = cells["collatz:default"]["backend_failures"][
                "clr_net10"]
            self.assertEqual(clr_fail["status"], "blocked:runtime")
            self.assertIn("runtime-unavailable", clr_fail["reason"])
            wasm_fail = cells["collatz:default"]["backend_failures"][
                "wasmgc_wasmtime47"]
            self.assertEqual(wasm_fail["status"], "target-execute-failed")
            self.assertIn("execute-timeout", wasm_fail["reason"])
            # Passing cells stay untouched: no failure slot.
            self.assertNotIn("backend_failures", cells["fib:default"])
            # Repair path: re-ingesting the fixed cell drops its record.
            bench2 = self._write_cells(tmp_path, "multi2.json", [
                self._bench_passing("fib", "llvm", ratio=9.5),
                self._bench_passing("collatz", "llvm", ratio=5.0),
            ])
            snap2 = self._ingest(history_path, [
                "--ingest-llvm-bench-json", str(bench2)])
            repaired = snap2["cells"]["collatz:default"]
            self.assertAlmostEqual(
                repaired["llvm_phaseb_warm_ratio"], 5.0)
            failures = repaired.get("backend_failures", {})
            self.assertNotIn("llvm_phaseb", failures)
            # Unrelated backend records survive the repair.
            self.assertIn("clr_net10", failures)

    def test_canonical_receipt_shape_ingest(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            history_path.write_text(json.dumps(
                {"schema_version": 1, "scale": "log10", "snapshots": []}),
                encoding="utf-8")
            bench = self._write_cells(tmp_path, "receipt.json", [
                self._canonical_receipt(
                    "fib", "llvm-pb", "paired",
                    native_ms=1.0, target_ms=9.5,
                    ratio_target_over_native=9.5),
                self._canonical_receipt(
                    "collatz", "llvm-pb", "target-execute-failed",
                    note="target execution failed: signal 9", exit_code=137),
                self._canonical_receipt(
                    "mvar-pingpong", "llvm-pb",
                    "unsupported-canonical-gap",
                    note="honest compiler gap: missing primop"),
            ])
            snap = self._ingest(history_path, [
                "--ingest-llvm-bench-json", str(bench)])
            cells = snap["cells"]
            self.assertAlmostEqual(
                cells["fib:default"]["llvm_phaseb_warm_ratio"], 9.5)
            exec_fail = cells["collatz:default"]["backend_failures"][
                "llvm_phaseb"]
            self.assertEqual(exec_fail["status"], "target-execute-failed")
            self.assertEqual(
                exec_fail["reason"],
                "target execution failed: signal 9 (exit_code=137)")
            gap_fail = cells["mvar-pingpong:default"]["backend_failures"][
                "llvm_phaseb"]
            self.assertEqual(gap_fail["status"], "unsupported-canonical-gap")
            self.assertNotIn("backend_failures", cells["fib:default"])

    def test_section2_single_coverage_column_with_merged_dots(self) -> None:
        old = {"fib:default": {"warm_ratio": 20.0},
               "collatz:default": {"warm_ratio": 10.0}}
        new = {
            "fib:default": {
                "warm_ratio": 9.5,
                "graalvm_warm_ratio": 11.0,
                "llvm_phaseb_warm_ratio": 9.5,
                "llvm_phaseb_warm_ms": 9.5,
                "llvm_phaseb_warm_native_ms": 1.0,
                "clr_net10_warm_ratio": 4.25,
                "clr_nativeaot_warm_ratio": 3.0,
                "wasmgc_wasmtime47_warm_ratio": 2.0,
            },
            "collatz:default": {
                "warm_ratio": 5.0,
                "graalvm_warm_ratio": 6.0,
                "backend_failures": {
                    "llvm_phaseb": {
                        "status": "target-execute-failed",
                        "reason": "target compile failed: clang exit 1",
                    },
                },
            },
        }
        svg = dash.svg_dumbbell(old, new, "pre", "post")
        # No right-hand rail: the log axis keeps its full width.
        self.assertNotIn("N/A / Fail", svg)
        self.assertNotIn('stroke-dasharray="4,3"', svg)
        # Single left-hand T G C A W L dot grid headers.
        for code in (">T</text>", ">G</text>", ">C</text>", ">A</text>",
                      ">W</text>", ">L</text>"):
            self.assertIn(code, svg)
        # Filled dot for a measured (cell, backend).
        self.assertIn("fib:default: 9.50x</title>", svg)
        # Hollow-dot styling contract.
        self.assertIn('class="dot-hollow"', svg)
        self.assertIn('fill="var(--bg-surface)"', svg)
        self.assertIn('r="4.2"', svg)
        self.assertIn('stroke-width="1.8"', svg)
        # Backend-colored strokes: LLVM green present on a hollow dot.
        self.assertIn('stroke="#009e73"', svg)
        # Exact why-not tooltip for the recorded failure.
        self.assertIn(
            "<title>LLVM Phase B \u00b7 collatz:default: "
            "target-execute-failed \u2014 "
            "target compile failed: clang exit 1</title>",
            svg,
        )
        self.assertIn(
            "<title>CoreCLR 10 \u00b7 collatz:default: "
            "not yet run on this snapshot</title>",
            svg,
        )
        # Faint dot for backends not yet run on this snapshot.
        self.assertIn('class="dot-unrun"', svg)
        self.assertIn("not yet run on this snapshot", svg)
        self.assertNotIn("not yet qualified", svg)
        self.assertNotIn(">None<", svg)
        self.assertNotIn("NaN", svg)
        # Passing backends keep their filled dots: exactly one hollow LLVM
        # dot (the collatz row) across both rows.
        hollow_cells = [
            line for line in svg.split("<circle") if 'dot-hollow' in line]
        self.assertTrue(hollow_cells)
        # Merged dots never overlap: every hollow (cy, cx) pair is unique.
        seen: set[str] = set()
        for chunk in svg.split("<circle"):
            if "dot-hollow" not in chunk:
                continue
            cx = chunk.split('cx="', 1)[1].split('"', 1)[0]
            cy = chunk.split('cy="', 1)[1].split('"', 1)[0]
            self.assertNotIn((cy, cx), seen)
            seen.add((cy, cx))
        # Legend entry rides on the rendered page.
        history = _two_snapshot_history()
        history["snapshots"][-1]["cells"] = new
        html = dash.render_html(history)
        self.assertIn("\u25cf measured", html)
        self.assertIn(
            "\u25cb failed/blocked (hover for why-not)", html)
        self.assertIn("\u00b7 not yet run", html)
        self.assertNotIn("N/A / Fail", html)
        self.assertNotIn("not yet qualified", html)
        self.assertNotIn(">None<", html)
        self.assertNotIn("NaN", html)

    def test_failure_strings_escaped_and_malformed_safe(self) -> None:
        old = {"fib:default": {"warm_ratio": 20.0}}
        evil = '<script>alert("x")</script> & "quotes"'
        new = {
            "fib:default": {
                "warm_ratio": 10.0,
                "backend_failures": {
                    "llvm_phaseb": {"status": "failed", "reason": evil},
                    "clr_net10": {"status": "", "reason": None},
                    "wasmgc_wasmtime47": {"status": "failed", "reason": 12345},
                },
            },
        }
        svg = dash.svg_dumbbell(old, new, "pre", "post")
        self.assertNotIn("<script>", svg)
        self.assertIn("&lt;script&gt;", svg)
        self.assertIn("&amp;", svg)
        self.assertNotIn(">None<", svg)
        self.assertIn(
            "LLVM Phase B \u00b7 fib:default: failed \u2014 "
            "&lt;script&gt;alert(\"x\")&lt;/script&gt; &amp; \"quotes\"",
            svg,
        )
        # Empty status/reason degrade gracefully, never "None".
        self.assertIn("CoreCLR 10 \u00b7 fib:default: failed", svg)
        self.assertIn(
            "Wasmtime 47 \u00b7 fib:default: failed \u2014 12345", svg)
        record = dash.backend_failure_records(
            [{"benchmark": "fib", "variant": "default", "target": "llvm-pb",
              "status": "target-execute-failed",
              "note": ["not", "a", "string"], "exit_code": None}],
            "llvm_phaseb")
        self.assertEqual(
            record["warm"]["fib:default"]["reason"], "['not', 'a', 'string']")

    def test_regression_real_history_renders_through_gates(self) -> None:
        import check_all_dashboards
        import check_dashboard_js

        history = dash.load_history(dash.DEFAULT_HISTORY)
        self.assertGreaterEqual(len(history.get("snapshots", [])), 2)
        html = dash.render_html(history)
        self.assertIn("<h2>2 \u00b7 Per-cell warm ratios", html)
        problems = check_all_dashboards.check_html_hygiene(
            "perf-dashboard.html", html)
        self.assertEqual(problems, [])
        js_problems = check_dashboard_js.lint_html_js(
            html, label="perf-dashboard.html")
        self.assertEqual(js_problems, [])


if __name__ == "__main__":
    unittest.main()
