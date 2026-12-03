#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""+ / - / regression triad for perf_dashboard carry-forward & partial coverage."""

from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
REPORTS = ROOT / "docs" / "reports"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as pd  # noqa: E402


class PerfDashboardHonestyTriad(unittest.TestCase):
    """Verify multi-backend carry-forward and N<M partial-coverage indicators."""

    def test_regression_latest_html_carries_forward_multibackends(self) -> None:
        """Regression: LLVM BC, WasmGC, and CLR (.NET 10) stay visible when snapshots[-1] is JVM-only."""
        history = json.loads((REPORTS / "perf-history.json").read_text(encoding="utf-8"))
        snaps = history.get("snapshots", [])
        self.assertGreaterEqual(len(snaps), 2)
        carried = pd.carried_backend_sources(snaps)
        for key in ("llvm_phaseb", "wasmgc_wasmtime47", "clr_net10"):
            self.assertIn(key, carried, f"{key} should carry forward from prior canonical snapshot")
        merged, _ = pd.apply_backend_carryforward(snaps)
        codes = [short for _, short, _ in pd._dumbbell_coverage_cols(merged)]
        for code in ("T", "G", "C", "W", "L"):
            self.assertIn(code, codes, f"Chart 2 coverage strip should include {code} (got {codes})")
        html = (REPORTS / "perf-dashboard.html").read_text(encoding="utf-8")
        for label in ("GraalVM 25", "LLVM BC", "WasmGC", "CLR"):
            self.assertIn(label, html)
        self.assertIn('data-partial="1"', html)
        self.assertIn("Partial coverage", html)

    def test_positive_coverage_markers_segments_and_common_subset(self) -> None:
        """Positive (+): solid vs hollow markers, solid vs dashed segments, common-subset geomean."""
        full_m = pd._coverage_marker_attrs("#2563eb", (38, 38))
        part_m = pd._coverage_marker_attrs("#2563eb", (33, 39))
        thin_m = pd._coverage_marker_attrs("#2563eb", (3, 42))
        self.assertIn('data-partial="0"', full_m)
        self.assertIn('fill-opacity="1.00"', full_m)
        self.assertIn('data-partial="1"', part_m)
        self.assertIn('fill-opacity="0.87"', part_m)
        self.assertIn('fill-opacity="0.21"', thin_m)

        full_seg = pd._coverage_segment_attrs("#2563eb", (38, 38), (38, 38))
        part_seg = pd._coverage_segment_attrs("#2563eb", (38, 38), (3, 42))
        self.assertIn('stroke-opacity="1.00"', full_seg)
        self.assertIn('stroke-opacity="0.21"', part_seg)

        warn = pd._partial_coverage_warning((33, 39))
        self.assertIn("Partial coverage", warn)
        self.assertIn("33/39", warn)
        self.assertEqual(pd._partial_coverage_warning((38, 38)), "")

        cells_a = {"a": {"warm_ratio": 4.0}, "b": {"warm_ratio": 9.0}, "only_a": {"warm_ratio": 100.0}}
        cells_b = {"a": {"warm_ratio": 1.0}, "b": {"warm_ratio": 4.0}, "only_b": {"warm_ratio": 0.1}}
        res = pd.common_subset_geomean(cells_a, cells_b, "warm_ratio")
        self.assertIsNotNone(res)
        k, ga, gb = res
        self.assertEqual(k, 2)
        self.assertAlmostEqual(ga, 6.0, places=5)
        self.assertAlmostEqual(gb, 2.0, places=5)

    def test_negative_degenerate_inputs_fail_closed(self) -> None:
        """Negative (-): empty snapshots, M=0, missing cells, non-canonical provenance."""
        self.assertEqual(pd.carried_backend_sources([]), {})
        self.assertIsNone(pd.common_subset_geomean({}, {"a": {"warm_ratio": 2.0}}))
        self.assertEqual(pd._partial_coverage_warning((0, 0)), "")
        self.assertEqual(pd._partial_coverage_warning(None), "")
        # Unprovenanced non-JVM snapshot must NOT be carried forward (INV-TEST-004).
        fake_snaps = [
            {"id": "fake-1", "cells": {"x": {"llvm_phaseb_warm_ratio": 1.2}}, "llvm_phaseb_warm": {"geomean_ratio": 1.2}},
            {"id": "latest", "cells": {"x": {"warm_ratio": 1.5}}},
        ]
        carried = pd.carried_backend_sources(fake_snaps)
        self.assertNotIn("llvm_phaseb", carried)


if __name__ == "__main__":
    unittest.main()
