#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w282-s5c): clean cold vs warm vs stratified
Graal/Temurin/LLVM/NCG geomeans; conflated claims fail closed."""
from __future__ import annotations
import copy
import hashlib
import math
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ingest_linux9_stratified_perf as ing  # noqa: E402
import render_perf_dashboard as ren  # noqa: E402
# Preload harness statistics.py: unittest may already have cached the
# stdlib ``statistics`` package, shadowing the harness module bench needs.
import importlib.util as _ilu  # noqa: E402
_h = ROOT / "benchmarks/harness/statistics.py"
if _h.exists():
    _spec = _ilu.spec_from_file_location("statistics", _h)
    _mod = _ilu.module_from_spec(_spec)  # type: ignore[arg-type]
    sys.modules["statistics"] = _mod
    _spec.loader.exec_module(_mod)  # type: ignore[union-attr]
import run_native_vs_jvm_bench as bench  # noqa: E402

SHA = hashlib.sha256(b"fib-canonical").hexdigest()


def _cell(variant: str, mode: str, ratio: float) -> dict:
    return {"benchmark": "fib", "tier": "tier1", "variant": variant,
            "execution_mode": mode, "canonical_source_sha256": SHA,
            "seeded_canary_passed": True, "native_ms": 100.0,
            "target_ms": 100.0 * ratio, "ratio_target_over_native": ratio,
            "status": "paired"}


def _receipt(cells: list) -> dict:
    return {"schema": ing.RECEIPT_SCHEMA, "commit": "deadbeefcafe",
            "host": "x86_64-linux-9", "platform": "x86_64-linux",
            "timestamp": "2026-12-11T00:00:00+00:00",
            "counts": {"cells": len(cells), "paired": len(cells)},
            "invocation": {"tiers": ["tier1"],
                           "variants": sorted({c["variant"] for c in cells})},
            "cells": cells}


def _cells() -> list:
    return [_cell("temurin-jar", "cold-e2e", 2.0),
            _cell("temurin-jar", "warm-jit", 1.0),
            _cell("graal-jar", "warm-jit", 0.5),
            _cell("ghc-ng-llvm", "cold-e2e", 4.0),
            _cell("ghc-ng-ncg", "warm-jit", 1.25)]


def _built() -> dict:
    verdict, reason = ing.verify_receipt(_receipt(_cells()))
    assert verdict is not None, reason
    return ing.build_snapshot(_receipt(_cells()), verdict)


class Triad(unittest.TestCase):
    def test_positive_cold_warm_stratified_split(self) -> None:
        snap = _built()
        s = snap["suite_summary"]
        # cold: geo(2,4)=2.828; warm: geo(1,0.5,1.25)=0.855
        self.assertAlmostEqual(s["geomean_cold_ratio"], math.sqrt(8))
        self.assertAlmostEqual(s["geomean_warm_ratio"],
                               (1.0 * 0.5 * 1.25) ** (1 / 3))
        self.assertEqual(ren.snapshot_provenance_verdict(snap)["verdict"],
                         ren.VERDICT_VERIFIED)
        p = ren.platform_payload({"snapshots": [snap]})["platforms"][
            "x86_64-linux"]
        self.assertAlmostEqual(p["latest_geomean_cold_ratio"], math.sqrt(8))
        self.assertAlmostEqual(p["trendline"][0]["geomean_cold_ratio"],
                               math.sqrt(8))
        ev = ren.variant_evidence_for_snapshot(snap)
        self.assertIn("cold", ev["temurin-jar"]["detail"])
        self.assertIn("warm", ev["temurin-jar"]["detail"])
        for v in ("graal-jar", "ghc-ng-llvm", "ghc-ng-ncg"):
            self.assertEqual(ev[v]["status"], "measured", (v, ev[v]))

    def test_positive_bench_mode_split_helper(self) -> None:
        cells = [{"mode": "cold-e2e", "runtime": "temurin", "ratio": 2.0},
                 {"mode": "warm-jit", "runtime": "temurin", "ratio": 1.0},
                 {"mode": "warm-jit", "runtime": "graalvm", "ratio": 0.5},
                 {"mode": "phase-split", "runtime": "graalvm",
                  "ratio": 4.0}]
        out = bench.mode_split_geomeans(cells)
        self.assertAlmostEqual(out["cold"], 2.0)
        self.assertAlmostEqual(out["warm"], math.sqrt(0.5))
        self.assertAlmostEqual(out["phase"], 4.0)
        self.assertAlmostEqual(out["by_runtime"]["temurin"]["cold"], 2.0)
        self.assertAlmostEqual(out["by_runtime"]["graalvm"]["warm"], 0.5)
        self.assertIsNone(out["by_runtime"]["temurin"]["phase"])

    def test_regression_conflated_cold_claim_refused(self) -> None:
        snap = _built()
        snap["suite_summary"]["geomean_cold_ratio"] = snap[
            "suite_summary"]["geomean_warm_ratio"]  # warm value as cold
        self.assertEqual(ren.snapshot_provenance_verdict(snap)["verdict"],
                         ren.VERDICT_REFUSED)
        snap2 = _built()
        snap2["suite_summary"]["geomean_warm_ratio"] = snap2[
            "suite_summary"]["geomean_cold_ratio"]  # cold value as warm
        # overall geomean check also passes only if both keys were swapped:
        snap2["suite_summary"]["geomean_ratio"] = snap2["suite_summary"][
            "geomean_warm_ratio"]
        self.assertEqual(ren.snapshot_provenance_verdict(snap2)["verdict"],
                         ren.VERDICT_REFUSED)

    def test_negative_unproven_cold_and_bad_provenance(self) -> None:
        snap = _built()
        for c in snap["cells"].values():  # strip mode tags, keep cold claim
            c.pop("execution_mode", None)
        self.assertEqual(ren.snapshot_provenance_verdict(snap)["verdict"],
                         ren.VERDICT_REFUSED)
        bad = bench.mode_split_geomeans(
            [{"mode": "cold-e2e", "runtime": "temurin", "ratio": True},
             {"mode": "cold-e2e", "runtime": "temurin",
              "ratio": float("nan")},
             {"mode": "bogus", "runtime": "temurin", "ratio": 9.0}])
        self.assertIsNone(bad["cold"])
        self.assertIsNone(bad["overall"])
        cells = _cells()
        del cells[0]["canonical_source_sha256"]
        verdict, _ = ing.verify_receipt(_receipt(cells))
        self.assertIsNone(verdict)
        snap3 = copy.deepcopy(_built())
        snap3["suite_summary"]["geomean_cold_ratio"] = -1.0
        self.assertEqual(ren.snapshot_provenance_verdict(snap3)["verdict"],
                         ren.VERDICT_REFUSED)


if __name__ == "__main__":
    unittest.main()
