# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w278 Phase-2 INV-TEST-004 ingest/render guards.
Both refusal points reject, before touching perf-history.json /
PERF-DASHBOARD.md: commit=unknown (missing at ingest), 0-JVM partial
overwrites, adapted denominators (divergent benchmark/side SHA, bad mode).
Regression: divergent same-benchmark SHAs across variants merged/rendered.
"""
from __future__ import annotations
import hashlib, json, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
import ingest_linux9_stratified_perf as ing  # noqa: E402
import render_perf_dashboard as rend  # noqa: E402
SHA_A = hashlib.sha256(b"fib-canonical").hexdigest()
SHA_B = hashlib.sha256(b"fib-adapted").hexdigest()

def _cell(variant: str, sha: str = SHA_A, **kw: object) -> dict:
    c = {"benchmark": "fib", "tier": "tier1", "variant": variant,
         "canonical_source_sha256": sha, "seeded_canary_passed": True,
         "native_ms": 100.0, "target_ms": 150.0,
         "ratio_target_over_native": 1.5, "status": "paired"}
    c.update(kw)
    return c

def _receipt(cells: list, **kw: object) -> dict:
    r = {"schema": ing.RECEIPT_SCHEMA, "platform": "x86_64-linux",
         "commit": "abc1234", "host": "x86_64-linux-9",
         "counts": {"cells": len(cells)}, "cells": cells}
    r.update(kw)
    return r

def _snap_cell(variant: str, sha: str = SHA_A, **kw: object) -> dict:
    c = {"benchmark": "fib", "tier": "tier1", "variant": variant,
         "native_ms": 100.0, "target_ms": 150.0,
         "ratio_target_over_native": 1.5, "canonical_source_sha256": sha}
    c.update(kw)
    return c

def _snap(cells: dict, **kw: object) -> dict:
    s = {"id": "w278-snap", "commit": "abc1234", "host": "x86_64-linux-9",
         "platform": "x86_64-linux", "cells": cells}
    s.update(kw)
    return s

def _ingest(receipt: dict, tmp: Path, *extra: str) -> tuple:
    rp = tmp / "receipt.json"
    rp.write_text(json.dumps(receipt), encoding="utf-8")
    hist = tmp / "perf-history.json"
    proc = subprocess.run([sys.executable, str(
        SCRIPTS / "ingest_linux9_stratified_perf.py"), "--in", str(rp),
        "--history", str(hist), *extra], capture_output=True, text=True,
        timeout=120, cwd=str(ROOT))
    return proc, hist


class RegressionTests(unittest.TestCase):
    def test_ingest_divergent_benchmark_sha_refused(self) -> None:
        """Regression: adapted denominator stock SHA_A / temurin SHA_B."""
        receipt = _receipt([_cell("stock"), _cell("temurin-jar", SHA_B)])
        verdict, reason = ing.verify_receipt(receipt)
        self.assertIsNone(verdict, reason)
        self.assertIn("diverges", reason)
        with tempfile.TemporaryDirectory(prefix="w278-reg-") as td:
            proc, hist = _ingest(receipt, Path(td))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertFalse(hist.exists())

    def test_render_divergent_variant_sha_refused(self) -> None:
        """Regression: divergent pair SHAs rendered head-to-head before."""
        cells = {"fib:tier1:stock": _snap_cell("stock"),
                 "fib:tier1:temurin-jar": _snap_cell("temurin-jar", SHA_B)}
        verdict = rend.snapshot_provenance_verdict(_snap(cells))
        self.assertEqual(verdict["verdict"], rend.VERDICT_REFUSED,
                         verdict["reason"])
        self.assertIn("divergent", verdict["reason"])


class PositiveTests(unittest.TestCase):
    def test_same_source_jvm_pair_ingests_and_renders(self) -> None:
        """Positive: same-SHA stock+temurin merges and verifies."""
        receipt = _receipt([_cell("stock"), _cell("temurin-jar")])
        with tempfile.TemporaryDirectory(prefix="w278-pos-") as td:
            proc, hist = _ingest(receipt, Path(td))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(hist.exists())
        cells = {"fib:tier1:stock": _snap_cell("stock"),
                 "fib:tier1:temurin-jar": _snap_cell("temurin-jar")}
        self.assertEqual(rend.snapshot_provenance_verdict(
            _snap(cells))["verdict"], rend.VERDICT_VERIFIED)


class NegativeTests(unittest.TestCase):
    def test_ingest_unknown_missing_commit_refused(self) -> None:
        for bad in (_receipt([_cell("temurin-jar")], commit="unknown"),
                    _receipt([_cell("temurin-jar")], commit="")):
            verdict, reason = ing.verify_receipt(bad)
            self.assertIsNone(verdict, reason)
            self.assertIn("commit", reason)
        missing = _receipt([_cell("temurin-jar")])
        del missing["commit"]
        self.assertIsNone(ing.verify_receipt(missing)[0])
        with tempfile.TemporaryDirectory(prefix="w278-neg-") as td:
            proc, hist = _ingest(
                _receipt([_cell("temurin-jar")], commit="unknown"), Path(td))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertFalse(hist.exists())

    def test_ingest_zero_jvm_partial_refused_dry_run(self) -> None:
        """Negative: stock-only must not overwrite top-line, even dry-run."""
        with tempfile.TemporaryDirectory(prefix="w278-neg-") as td:
            proc, hist = _ingest(_receipt([_cell("stock")]), Path(td),
                                 "--dry-run")
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("0 paired JVM", proc.stderr)
            self.assertFalse(hist.exists())

    def test_ingest_adapted_provenance_refused(self) -> None:
        for cell in (_cell("temurin-jar", native_source_sha256=SHA_B),
                     _cell("temurin-jar", provenance_mode="adapted-native")):
            verdict, reason = ing.verify_receipt(_receipt([cell]))
            self.assertIsNone(verdict, reason)
            self.assertIn("adapted", reason)

    def test_render_unknown_commit_zero_jvm_adapted_refused(self) -> None:
        commit_snap = _snap({"fib:tier1:temurin-jar":
                             _snap_cell("temurin-jar")}, commit="unknown")
        v = rend.snapshot_provenance_verdict(commit_snap)
        self.assertEqual(v["verdict"], rend.VERDICT_REFUSED)
        self.assertIn("commit=unknown", v["reason"])
        native_only = _snap({"fib:tier1:stock": _snap_cell("stock")})
        v2 = rend.snapshot_provenance_verdict(native_only)
        self.assertEqual(v2["verdict"], rend.VERDICT_REFUSED)
        self.assertIn("0 paired JVM", v2["reason"])
        adapted = _snap({"fib:tier1:temurin-jar": _snap_cell(
            "temurin-jar", native_source_sha256=SHA_B)})
        self.assertIn("adapted", rend.snapshot_provenance_verdict(
            adapted)["reason"])


if __name__ == "__main__":
    unittest.main()
