#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: NoFib AOT-training / compute separation (Lane 105).

AOT cache training/preparation must be measured and listed SEPARATELY from
perf timings: ``scripts/run_nofib.py`` emits per-benchmark
``inner_ratio_jvm_native`` / ``jvm_startup_ms`` / ``native_startup_ms`` plus
a top-level ``"aot"`` block, and ``scripts/perf_dashboard.py`` ingests
``inner_geomean_ratio`` / ``median_jvm_startup_ms`` / ``aot`` as values
beside — never inside — the wall-clock geomean.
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
import run_nofib as nofib_mod  # noqa: E402
import run_native_vs_jvm_bench as bench_mod  # noqa: E402
from check_dashboard_js import lint_html_js  # noqa: E402


def _ok_entry(
    benchmark: str,
    category: str,
    ratio: float,
    native_wall: float,
    jvm_wall: float,
    inner_ratio: float | None = None,
    jvm_startup: float | None = None,
    native_startup: float | None = None,
) -> dict:
    entry: dict = {
        "benchmark": benchmark,
        "category": category,
        "status": "ok (byte-identical)",
        "ok": True,
        "ratio_jvm_native": ratio,
        "native_ms_median": native_wall,
        "jvm_ms_median": jvm_wall,
    }
    if inner_ratio is not None:
        entry["inner_ratio_jvm_native"] = inner_ratio
    if jvm_startup is not None:
        entry["jvm_startup_ms"] = jvm_startup
    if native_startup is not None:
        entry["native_startup_ms"] = native_startup
    return entry


def _split_payload() -> dict:
    return {
        "speed": "fast",
        "results": [
            _ok_entry("alpha", "imaginary", 2.0, 100.0, 200.0,
                      inner_ratio=1.5, jvm_startup=50.0, native_startup=10.0),
            _ok_entry("beta", "spectral", 8.0, 100.0, 800.0,
                      inner_ratio=6.0, jvm_startup=70.0, native_startup=20.0),
        ],
        "aot": {
            "aot_train_ms": 1234.5,
            "aot_cache_bytes": 999,
            "aot_cache_hit": True,
            "aot_mode": "full",
        },
    }


def _snapshot_for(payload: dict, snap_id: str = "2026-01-01-post-wave99") -> dict:
    return {
        "id": snap_id,
        "timestamp": "2026-01-01T00:00:00Z",
        "commit": "abc123",
        "label": "lane105",
        "host": "h",
        "suite_summary": {},
        "cells": {},
        "nofib_summary": pd._build_nofib_summary(payload),
    }


class PerfAotSeparationTriad(unittest.TestCase):
    """Regression / positive / negative triad for the AOT split."""

    def test_regression_split_preserved_without_altering_wall_geomean(
        self,
    ) -> None:
        """Regression: split fields ingest separately; wall geomean intact."""
        wall_only = {
            "speed": "fast",
            "results": [
                _ok_entry("alpha", "imaginary", 2.0, 100.0, 200.0),
                _ok_entry("beta", "spectral", 8.0, 100.0, 800.0),
            ],
        }
        base = pd._build_nofib_summary(wall_only)
        # Pre-split payloads carry no compute/AOT values at all (honest
        # absence, never fabricated).
        self.assertIsNone(base["inner_geomean_ratio"])
        self.assertIsNone(base["median_jvm_startup_ms"])
        self.assertNotIn("aot", base)

        split = pd._build_nofib_summary(_split_payload())
        # Wall-clock geomean is byte-identical with and without the split.
        self.assertEqual(split["geomean_ratio"], base["geomean_ratio"])
        self.assertAlmostEqual(split["geomean_ratio"], 4.0, places=9)
        # ...while the three separated values are now preserved.
        self.assertAlmostEqual(
            split["inner_geomean_ratio"], math.sqrt(1.5 * 6.0), places=9
        )
        self.assertAlmostEqual(split["median_jvm_startup_ms"], 60.0, places=9)
        self.assertEqual(
            split["aot"],
            {
                "aot_train_ms": 1234.5,
                "aot_cache_bytes": 999,
                "aot_cache_hit": True,
                "aot_mode": "full",
            },
        )
        # Per-benchmark records carry the separated fields too.
        alpha = split["benchmarks"]["alpha"]
        self.assertEqual(alpha["inner_ratio_jvm_native"], 1.5)
        self.assertEqual(alpha["jvm_startup_ms"], 50.0)
        self.assertEqual(alpha["native_startup_ms"], 10.0)

        # Legacy ``inner_ratio`` spelling still ingests (backward compat).
        legacy = {
            "speed": "fast",
            "results": [
                {
                    "benchmark": "alpha",
                    "category": "imaginary",
                    "status": "ok (byte-identical)",
                    "ok": True,
                    "ratio_jvm_native": 2.0,
                    "inner_ratio": 1.5,
                },
            ],
        }
        legacy_summary = pd._build_nofib_summary(legacy)
        self.assertAlmostEqual(
            legacy_summary["inner_geomean_ratio"], 1.5, places=9
        )

        # Producer-side split helpers: startup is max(0, wall - inner).
        self.assertAlmostEqual(
            nofib_mod._startup_ms(200.0, 150.0), 50.0, places=9
        )
        self.assertEqual(nofib_mod._startup_ms(100.0, 120.0), 0.0)
        self.assertIsNone(nofib_mod._startup_ms(100.0, None))
        self.assertIsNone(nofib_mod._startup_ms(None, 50.0))
        block = nofib_mod.build_suite_aot_block(
            None, 12.5, 1700000000.0, mode="disabled"
        )
        self.assertEqual(
            block,
            {
                "aot_train_ms": 12.5,
                "aot_cache_bytes": None,
                "aot_cache_hit": False,
                "aot_mode": "disabled",
            },
        )
        bench_block = bench_mod.build_suite_aot_block(
            None, 7.25, 1700000000.0, mode="disabled"
        )
        self.assertEqual(bench_block["aot_train_ms"], 7.25)
        self.assertFalse(bench_block["aot_cache_hit"])

    def test_positive_split_renders_compute_and_aot_separately(self) -> None:
        """Positive (+): valid split payload renders separate labels."""
        history = {"snapshots": [_snapshot_for(_split_payload())]}
        md = pd.render_markdown(history)
        html = pd.render_html(history)
        for needle in (
            "Compute geomean (inner",
            "AOT training",
            "Median JVM startup",
            "1c · NoFib compute vs AOT training",
        ):
            self.assertIn(needle, md, f"markdown missing {needle!r}")
            self.assertIn(needle, html, f"html missing {needle!r}")
        # Compute and AOT are distinct values, not one merged number.
        self.assertIn("3.00x", md)  # inner geomean sqrt(1.5*6)
        self.assertIn("4.00x", md)  # wall geomean stays authoritative
        # check_dashboard_js passes on the rendered HTML.
        if shutil.which("node") is None:
            self.skipTest("node unavailable for dashboard JS lint")
        errors = lint_html_js(html, label="<lane105-synthetic>")
        self.assertEqual(errors, [])

    def test_negative_malformed_aot_and_missing_inner_degrade_cleanly(
        self,
    ) -> None:
        """Negative (-): malformed split fields never crash/contaminate."""
        payload = {
            "speed": "fast",
            "results": [
                _ok_entry("alpha", "imaginary", 2.0, 100.0, 200.0,
                          inner_ratio=float("nan"), jvm_startup=-3.0),
                _ok_entry("beta", "spectral", 8.0, 100.0, 800.0,
                          inner_ratio=0.0, jvm_startup="soon"),
                _ok_entry("gamma", "real", 4.0, 50.0, 200.0),
            ],
            "aot": {
                "aot_train_ms": float("nan"),
                "aot_cache_bytes": -10,
                "aot_cache_hit": "yes",
                "aot_mode": "",
            },
        }
        summary = pd._build_nofib_summary(payload)  # must not raise
        # Wall geomean over the three valid wall ratios is untouched.
        self.assertAlmostEqual(
            summary["geomean_ratio"], (2.0 * 8.0 * 4.0) ** (1.0 / 3.0),
            places=9,
        )
        # Malformed inner/startup values contaminate nothing.
        self.assertIsNone(summary["inner_geomean_ratio"])
        self.assertIsNone(summary["median_jvm_startup_ms"])
        # Malformed AOT block degrades to honest Nones, never fabricated.
        self.assertEqual(
            summary["aot"],
            {
                "aot_train_ms": None,
                "aot_cache_bytes": None,
                "aot_cache_hit": False,
                "aot_mode": "unknown",
            },
        )
        for record in summary["benchmarks"].values():
            self.assertNotIn("inner_ratio_jvm_native", record)
            self.assertNotIn("jvm_startup_ms", record)
        # Non-dict ``aot`` drops the block entirely, still no crash.
        payload["aot"] = [1, 2, 3]
        self.assertNotIn("aot", pd._build_nofib_summary(payload))
        # Rendering degrades to the honest pre-split note.
        history = {"snapshots": [_snapshot_for(payload)]}
        md = pd.render_markdown(history)
        html = pd.render_html(history)
        self.assertIn("pre-split wall only", md)
        self.assertIn("pre-split wall only", html)


if __name__ == "__main__":
    unittest.main()
