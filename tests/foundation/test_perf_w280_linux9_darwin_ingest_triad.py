# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w280): Linux9 + Darwin perf ingest hygiene.
Regression: Linux9 snapshots stamp ``geomean_ratio`` while the renderer
trendline reads only ``geomean_warm_ratio`` (never trends); dict-form
Darwin ``ghc-ng-*``-only waves hit the 0-JVM gate guarding only the
Linux9 top-line. (+): mixed ghc-ng/temurin/graal waves trend per
platform. (-): Linux9 native-only overwrite, bad canary, divergent
SHA, fabricated ratio, off-platform receipts refuse fail-closed.
"""
from __future__ import annotations
import hashlib, math, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ingest_linux9_stratified_perf as ing  # noqa: E402
import render_perf_dashboard as rend  # noqa: E402
SHA = hashlib.sha256(b"fib-canonical").hexdigest()
SHA_B = hashlib.sha256(b"fib-adapted").hexdigest()

def _cell(variant, ratio=1.5, sha=SHA, **kw):
    c = {"benchmark": "fib", "tier": "tier1", "variant": variant, "status": "paired",
         "canonical_source_sha256": sha, "seeded_canary_passed": True,
         "native_ms": 100.0, "target_ms": 100.0 * ratio, "ratio_target_over_native": ratio}
    c.update(kw); return c

def _receipt(cells, platform="x86_64-linux", host="x86_64-linux-9", **kw):
    r = {"schema": ing.RECEIPT_SCHEMA, "platform": platform, "host": host, "commit": "abc1234",
         "counts": {"cells": len(cells)}, "cells": cells}
    r.update(kw); return r

def _snap(sid, plat, host, cells):
    dcells = {f"fib:tier1:{v}": {"benchmark": "fib", "tier": "tier1", "variant": v,
              "platform": plat, "native_ms": 100.0, "target_ms": 100.0 * r,
              "ratio_target_over_native": r, "canonical_source_sha256": SHA}
              for v, r in cells}
    geo = math.exp(sum(math.log(r) for _, r in cells) / len(cells))
    return {"id": sid, "host": host, "platform": plat, "commit": "abc1234",
            "suite_summary": {"paired_cells": len(cells), "geomean_ratio": geo}, "cells": dcells}

def _built(stamp, cells):
    receipt = _receipt(cells, timestamp=stamp)
    verdict, reason = ing.verify_receipt(receipt)
    assert verdict is not None, reason
    return ing.build_snapshot(receipt, verdict)

class RegressionTests(unittest.TestCase):
    def test_linux9_built_snapshots_trend_and_delta(self):
        """Regression: geomean_ratio-only snapshots trended as None."""
        mix = [("ghc-ng-ncg", 1.1), ("ghc-ng-llvm", 1.5), ("temurin-jar", 1.2), ("graal-jar", 1.3)]
        s1 = _built("2026-01-01T00:00:00+00:00", [_cell(v, r) for v, r in mix])
        s2 = _built("2026-01-02T00:00:00+00:00", [_cell(v, r * 1.1) for v, r in mix])
        self.assertEqual(s1["suite_summary"]["geomean_warm_ratio"], s1["suite_summary"]["geomean_ratio"])
        plat = rend.platform_payload({"snapshots": [s1, s2]})["platforms"]["x86_64-linux"]
        self.assertAlmostEqual(plat["latest_geomean_warm_ratio"], s2["suite_summary"]["geomean_ratio"])
        self.assertAlmostEqual(plat["delta_pct_vs_previous_same_platform"], 10.0, places=6)
        self.assertTrue(all(p["geomean_warm_ratio"] is not None for p in plat["trendline"]))
    def test_darwin_dict_native_wave_not_refused(self):
        """Regression: Darwin ghc-ng-only dict wave hit 0-JVM refusal."""
        snap = _snap("d1", "aarch64-darwin", "aarch64-darwin-3", [("ghc-ng-ncg", 1.1), ("ghc-ng-llvm", 1.5)])
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_VERIFIED, verdict["reason"])

class PositiveTests(unittest.TestCase):
    def test_mixed_linux_and_darwin_trend_separately(self):
        """Positive (+): mixed-target waves keep per-platform trends."""
        lin = _snap("l1", "x86_64-linux", "x86_64-linux-9", [("ghc-ng-ncg", 1.1), ("temurin-jar", 1.2)])
        dar = _snap("d1", "aarch64-darwin", "aarch64-darwin-3", [("temurin-jar", 2.0), ("graal-jar", 1.8)])
        dar2 = _snap("d2", "aarch64-darwin", "aarch64-darwin-3", [("temurin-jar", 2.2), ("graal-jar", 1.98)])
        hist = {"snapshots": [lin, dar, dar2]}
        plats = rend.platform_payload(hist)["platforms"]
        self.assertAlmostEqual(plats["aarch64-darwin"]["delta_pct_vs_previous_same_platform"], 10.0, places=6)
        self.assertIsNone(plats["x86_64-linux"]["delta_pct_vs_previous_same_platform"])
        matrix = rend.variant_matrix(hist)
        self.assertEqual(matrix["aarch64-darwin"]["graal-jar"]["status"], "measured")
        self.assertEqual(matrix["aarch64-darwin"]["ghc-ng-llvm"]["status"], "gap")
        self.assertEqual(matrix["x86_64-linux"]["ghc-ng-ncg"]["status"], "measured")
    def test_darwin_jvm_wave_verified(self):
        """Positive (+): Darwin temurin/graal pair wave verifies."""
        snap = _snap("d1", "aarch64-darwin", "aarch64-darwin-3", [("temurin-jar", 2.0), ("graal-jar", 1.8)])
        self.assertEqual(rend.snapshot_provenance_verdict(snap)["verdict"], rend.VERDICT_VERIFIED)

class NegativeTests(unittest.TestCase):
    def test_linux_native_only_still_refused(self):
        """Negative (-): 0-JVM gate still protects the Linux9 top-line."""
        snap = _snap("l1", "x86_64-linux", "x86_64-linux-9", [("ghc-ng-ncg", 1.1), ("ghc-ng-llvm", 1.5)])
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_REFUSED)
        self.assertIn("0 paired JVM", verdict["reason"])
    def test_darwin_bad_canary_sha_ratio_refused(self):
        """Negative (-): Darwin exemption keeps SHA/canary/ratio claims."""
        snap = _snap("d1", "aarch64-darwin", "aarch64-darwin-3", [("temurin-jar", 2.0), ("graal-jar", 1.8)])
        key = "fib:tier1:graal-jar"; cell = snap["cells"][key]
        cell["canonical_source_sha256"] = SHA_B
        v = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(v["verdict"], rend.VERDICT_REFUSED); self.assertIn("divergent", v["reason"])
        cell["canonical_source_sha256"] = SHA; cell["seeded_canary_passed"] = True
        v = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(v["verdict"], rend.VERDICT_REFUSED); self.assertIn("canary", v["reason"])
        del cell["seeded_canary_passed"]; cell["ratio_target_over_native"] = 42.0
        v = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(v["verdict"], rend.VERDICT_REFUSED); self.assertIn("ratio", v["reason"])
    def test_linux9_ingest_refuses_off_platform_and_bad_canary(self):
        """Negative (-): Linux9 ingestor stays fail-closed."""
        receipt = _receipt([_cell("temurin-jar")], platform="aarch64-darwin", host="aarch64-darwin-3")
        verdict, reason = ing.verify_receipt(receipt)
        self.assertIsNone(verdict, reason); self.assertIn("platform", reason)
        verdict2, reason2 = ing.verify_receipt(_receipt([_cell("temurin-jar", seeded_canary_passed=False)]))
        self.assertIsNone(verdict2, reason2); self.assertIn("canary", reason2)

if __name__ == "__main__":
    unittest.main()
