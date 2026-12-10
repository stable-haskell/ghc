#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""+ / - / regression triad for perf_dashboard cross-panel geomean parity."""

from __future__ import annotations

import copy
import math
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import perf_dashboard as pd  # noqa: E402

TIERS = {"famA": "tier1", "famB": "tier2"}


def _consistent_history() -> dict:
    """Snapshot whose suite/tier/backend/NoFib panels all recompute."""
    warm = {"famA:c1": {"native_ms": 10.0, "jvm_ms": 40.0, "ratio": 4.0},
            "famB:c2": {"native_ms": 10.0, "jvm_ms": 90.0, "ratio": 9.0}}
    cold = {"famA:c1": {"native_ms": 10.0, "jvm_ms": 160.0, "ratio": 16.0},
            "famB:c2": {"native_ms": 10.0, "jvm_ms": 250.0, "ratio": 25.0}}
    snap = pd.make_snapshot(
        snapshot_id="w278", timestamp="2026-12-11T00:00:00Z",
        commit="deadbeef", label="w278", warm=warm, cold=cold,
        tier_map=TIERS)
    for cell_id, entry in snap["cells"].items():
        entry["graalvm_warm_ratio"] = entry["warm_ratio"] / 2.0
        entry["graalvm_cold_ratio"] = entry["cold_ratio"] / 2.0
    for kind in ("warm", "cold"):
        vals = [e[f"graalvm_{kind}_ratio"] for e in snap["cells"].values()]
        snap[f"graalvm_{kind}"] = pd._summarize_backend_ratios(
            vals, len(vals), len(vals))
    snap["nofib_summary"] = pd._build_nofib_summary({"results": [
        {"benchmark": "b1", "category": "catA", "status": "ok (byte-identical)",
         "ok": True, "ratio_jvm_native": 2.0, "inner_ratio_jvm_native": 1.5},
        {"benchmark": "b2", "category": "catB", "status": "ok (byte-identical)",
         "ok": True, "ratio_jvm_native": 8.0, "inner_ratio_jvm_native": 4.5},
        {"benchmark": "bad", "category": "catB", "status": "blocked:x",
         "ok": False, "ratio_jvm_native": 999.0}]})
    return {"snapshots": [snap]}


class PerfW278DashboardConsistencyTriad(unittest.TestCase):
    def test_positive_consistent_panels_pass(self) -> None:
        """(+) Recomputed suite/tier/backend/NoFib/log10 geomeans agree."""
        hist = _consistent_history()
        out = pd.validate_dashboard_consistency(hist, tier_map=TIERS)
        self.assertEqual(out["snapshots_checked"], 1)
        self.assertGreaterEqual(out["panels_checked"], 8)
        self.assertEqual(out["variants_present"], ["graalvm", "temurin"])
        snap = hist["snapshots"][0]
        self.assertAlmostEqual(snap["suite_summary"]["geomean_warm_ratio"], 6.0)
        self.assertAlmostEqual(
            snap["suite_summary"]["log10_geomean_warm_ratio"],
            math.log10(6.0))
        self.assertAlmostEqual(snap["nofib_summary"]["geomean_ratio"], 4.0)
        self.assertAlmostEqual(
            snap["nofib_summary"]["category_geomeans"]["catA"], 2.0)

    def test_regression_tampered_panel_geomean_refused(self) -> None:
        """Regression: a panel geomean edited away from its cells fails."""
        hist = _consistent_history()
        hist["snapshots"][0]["nofib_summary"]["category_geomeans"]["catB"] = 80.0
        with self.assertRaisesRegex(ValueError, "cross-panel geomean mismatch"):
            pd.validate_dashboard_consistency(hist, tier_map=TIERS)
        hist2 = _consistent_history()
        hist2["snapshots"][0]["suite_summary"]["log10_geomean_warm_ratio"] = 0.0
        with self.assertRaisesRegex(ValueError, "log10 panel"):
            pd.validate_dashboard_consistency(hist2, tier_map=TIERS)
        hist3 = _consistent_history()
        hist3["snapshots"][0]["tier_geomeans"]["warm"]["tier1"] = 40.0
        with self.assertRaisesRegex(ValueError, "tier warm/tier1"):
            pd.validate_dashboard_consistency(hist3, tier_map=TIERS)

    def test_negative_missing_variant_and_stubbed_numbers(self) -> None:
        """(-) Missing canonical variant, stub markers, fabricated sums."""
        hist = _consistent_history()
        snap = hist["snapshots"][0]
        for entry in snap["cells"].values():
            entry.pop("graalvm_warm_ratio", None)
            entry.pop("graalvm_cold_ratio", None)
        snap.pop("graalvm_warm", None)
        snap.pop("graalvm_cold", None)
        with self.assertRaisesRegex(ValueError, "missing canonical variant"):
            pd.validate_dashboard_consistency(hist, tier_map=TIERS)

        stubbed = copy.deepcopy(_consistent_history())
        stubbed["snapshots"][0]["cells"]["famA:c1"]["source"] = "stub-probe"
        with self.assertRaisesRegex(ValueError, "stubbed probe"):
            pd.validate_dashboard_consistency(stubbed, tier_map=TIERS)

        fabricated = copy.deepcopy(_consistent_history())
        fabricated["snapshots"][0]["nofib_summary"]["benchmarks"] = {}
        with self.assertRaisesRegex(ValueError, "fabricated aggregate"):
            pd.validate_dashboard_consistency(fabricated, tier_map=TIERS)

        bad_variant = _consistent_history()
        with self.assertRaisesRegex(ValueError, "unknown canonical variant"):
            pd.validate_dashboard_consistency(
                bad_variant, required_variants=("temurin-jr",))
        with self.assertRaisesRegex(ValueError, "'snapshots' list"):
            pd.validate_dashboard_consistency({"nope": []})  # type: ignore[arg-type]


if __name__ == "__main__":
    unittest.main()
