#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w279-s5c): partial/foreign/missing-SHA receipts
fail closed in linux9 ingest + render without distorting geomeans."""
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

SHA = hashlib.sha256(b"fib-canonical").hexdigest()


def _cell(**over: object) -> dict:
    cell = {"benchmark": "fib", "tier": "tier1", "variant": "temurin-jar",
            "canonical_source_sha256": SHA, "seeded_canary_passed": True,
            "native_ms": 100.0, "target_ms": 150.0,
            "ratio_target_over_native": 1.5, "status": "paired"}
    cell.update(over)
    return cell


def _receipt(cells: list, **over: object) -> dict:
    r = {"schema": ing.RECEIPT_SCHEMA, "commit": "deadbeefcafe",
         "host": "x86_64-linux-9", "platform": "x86_64-linux",
         "timestamp": "2026-12-11T00:00:00+00:00",
         "counts": {"cells": len(cells), "paired": sum(
             c.get("status") == "paired" for c in cells)},
         "invocation": {"tiers": ["tier1"], "variants": ["temurin-jar"]},
         "cells": cells}
    r.update(over)
    return r


def _snap(**over: object) -> dict:
    snap = {"id": "s1", "timestamp": "2026-12-11T00:00:00+00:00",
            "commit": "deadbeefcafe", "platform": "x86_64-linux",
            "host": "x86_64-linux-9",
            "suite_summary": {"paired_cells": 1, "geomean_warm_ratio": 1.5,
                              "geomean_ratio": 1.5},
            "cells": {"fib:tier1:temurin-jar": {
                "benchmark": "fib", "tier": "tier1",
                "variant": "temurin-jar", "platform": "x86_64-linux",
                "canonical_source_sha256": SHA, "native_ms": 100.0,
                "target_ms": 150.0, "ratio_target_over_native": 1.5}}}
    snap.update(over)
    return snap


class Triad(unittest.TestCase):
    def test_positive_valid_ingest_and_render(self) -> None:
        verdict, _ = ing.verify_receipt(_receipt([_cell()]))
        self.assertIsNotNone(verdict)
        assert verdict is not None
        built = ing.build_snapshot(_receipt([_cell()]), verdict)
        self.assertEqual(built["platform"], "x86_64-linux")
        hist = {"snapshots": [_snap()]}
        self.assertEqual(ren.snapshot_provenance_verdict(
            _snap())["verdict"], ren.VERDICT_VERIFIED)
        payload = ren.platform_payload(hist)
        self.assertAlmostEqual(payload["platforms"]["x86_64-linux"]
                               ["latest_geomean_warm_ratio"], 1.5)

    def test_regression_inflated_claimed_geomean_refused(self) -> None:
        snap = _snap()
        snap["suite_summary"]["geomean_warm_ratio"] = 999.0
        self.assertEqual(ren.snapshot_provenance_verdict(snap)["verdict"],
                         ren.VERDICT_REFUSED)
        snap2 = _snap()
        snap2["suite_summary"]["paired_cells"] = 7
        self.assertEqual(ren.snapshot_provenance_verdict(snap2)["verdict"],
                         ren.VERDICT_REFUSED)

    def test_regression_foreign_host_refused_both_sides(self) -> None:
        verdict, reason = ing.verify_receipt(
            _receipt([_cell()], host="darwin-3"))
        self.assertIsNone(verdict, reason)
        self.assertIn("host", reason)
        self.assertEqual(ren.snapshot_provenance_verdict(
            _snap(host="darwin-3"))["verdict"], ren.VERDICT_REFUSED)
        cell_snap = _snap()
        cell_snap["cells"]["fib:tier1:temurin-jar"]["platform"] = (
            "aarch64-darwin")
        self.assertEqual(ren.snapshot_provenance_verdict(
            cell_snap)["verdict"], ren.VERDICT_REFUSED)

    def test_negative_partial_missing_sha_nonfinite(self) -> None:
        partial = _receipt([_cell()])
        partial["counts"] = {"cells": 1, "paired": 5}
        verdict, reason = ing.verify_receipt(partial)
        self.assertIsNone(verdict, reason)
        for bad in ({"ratio_target_over_native": float("nan")},
                    {"native_ms": float("inf")},
                    {"ratio_target_over_native": True}):
            verdict, reason = ing.verify_receipt(_receipt([_cell(**bad)]))
            self.assertIsNone(verdict, f"{bad}: {reason}")
        no_sha = _snap()
        del no_sha["cells"]["fib:tier1:temurin-jar"][
            "canonical_source_sha256"]
        self.assertEqual(ren.snapshot_provenance_verdict(no_sha)["verdict"],
                         ren.VERDICT_REFUSED)
        ratio_only = _snap()
        entry = ratio_only["cells"]["fib:tier1:temurin-jar"]
        del entry["native_ms"], entry["target_ms"]
        entry["ratio_target_over_native"] = 999.0
        self.assertEqual(ren.snapshot_provenance_verdict(
            ratio_only)["verdict"], ren.VERDICT_REFUSED)
        neg = _snap()
        e2 = neg["cells"]["fib:tier1:temurin-jar"]
        e2.update(native_ms=-100.0, target_ms=-150.0,
                  ratio_target_over_native=1.5)
        self.assertEqual(ren.snapshot_provenance_verdict(neg)["verdict"],
                         ren.VERDICT_REFUSED)
        bad_ingest = _cell()
        del bad_ingest["canonical_source_sha256"]
        verdict, _ = ing.verify_receipt(_receipt([bad_ingest]))
        self.assertIsNone(verdict)
        self.assertTrue(math.isfinite(1.5))  # sanity: no float games above


if __name__ == "__main__":
    unittest.main()
