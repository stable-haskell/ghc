# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave 260 Linux-9 canonical-pair ingest/render.

Owned scope (exactly these three files, nothing else):

    scripts/ingest_wave_results.py
    scripts/render_perf_dashboard.py
    tests/foundation/test_perf_w260_ingest_canonical_pair_triad.py (this file)

Contract: ``ingest_wave_results.py`` seamlessly ingests Linux-9
stratified ``.hs`` canonical pairs for the variants ``stock``,
``ghc-ng-ncg``, ``ghc-ng-llvm``, ``temurin-jar`` and ``graal-jar`` on
the ``x86_64-linux`` canonical platform, enforcing INV-TEST-004
same-source SHA-256 provenance (native/target digests, any pinned
top-level ``canonical_source_sha256``, ratio-vs-timings consistency,
and receipt platform stratification that never stamps a Linux-9
receipt with the local runner platform). ``render_perf_dashboard.py``
recognizes per-cell canonical-pair provenance in ledger snapshots
(dict cells keyed ``benchmark:tier:variant`` or list cells), verdicts
such snapshots ``verified``, and reports the five variants in the
canonical matrix from ledger-backed pair cells; a pair claim without
a well-formed SHA-256 (or with a fabricated ratio) is ``refused``
fail-closed, never silently ``legacy``/``gap``.

Triad layout (INV-QUAL-007), no ``git log -S`` anywhere:

* regression: fabricated ratio, divergent top-level
  ``canonical_source_sha256``, Linux-9 receipt stamped with the local
  platform, and pair-claim snapshots verdicting ``legacy``/``gap``
  all failed before this slice.
* positive (+): all five Linux-9 variants ingest; the receipt
  platform stamps ``x86_64-linux`` without a CLI flag; the renderer
  verdicts a Linux-9 pair snapshot ``verified`` and renders
  ``measured``/``baseline`` matrix cells for the five variants.
* negative (-): malformed/divergent SHAs, fabricated ratios,
  malformed or conflicting platforms, synthetic-corpus markers, and
  missing-SHA pair claims refuse fail-closed (exit 2 / ``refused``,
  no output written).
"""

from __future__ import annotations

import copy
import hashlib
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ingest_wave_results as ing  # noqa: E402
import render_perf_dashboard as rend  # noqa: E402

LINUX9_VARIANTS = ("stock", "ghc-ng-ncg", "ghc-ng-llvm",
                   "temurin-jar", "graal-jar")
HS_SOURCE = "module Main where\nmain = print (1 :: Int)\n"
SOURCE_SHA = hashlib.sha256(HS_SOURCE.encode()).hexdigest()
OTHER_SHA = hashlib.sha256(b"hand-emitted-kernel").hexdigest()

INGEST = SCRIPTS / "ingest_wave_results.py"
RENDER = SCRIPTS / "render_perf_dashboard.py"


def _suite(root: Path) -> tuple[Path, Path, str]:
    """One-benchmark canonical suite; returns (suite, manifest, source)."""
    suite = root / "suite"
    bench = suite / "fibx"
    bench.mkdir(parents=True)
    (bench / "Main.hs").write_text(HS_SOURCE, encoding="utf-8")
    (bench / "bench.json").write_text(
        json.dumps({"source": "Main.hs", "variants": ["default"]}),
        encoding="utf-8")
    manifest = suite / "manifest.json"
    manifest.write_text(
        json.dumps({"families": [{"id": "fibx", "path": "fibx"}]}),
        encoding="utf-8")
    return suite, manifest, str(bench / "Main.hs")


def _paired_cell(source: str, target: str, sha: str = SOURCE_SHA,
                 native_ms: float = 100.0,
                 target_ms: float = 150.0) -> dict:
    return {
        "benchmark": "fibx",
        "variant": "default",
        "target": target,
        "source": source,
        "status": "paired",
        "native_source_sha256": sha,
        "target_source_sha256": sha,
        "canonical_source_sha256": sha,
        "same_argv": True,
        "stdout_byte_identical": True,
        "seeded_canary_passed": True,
        "seeded_canary_seeds": [7, 99],
        "native_ms": native_ms,
        "target_ms": target_ms,
        "ratio_target_over_native": target_ms / native_ms,
    }


def _receipt(cells: list[dict], **overrides: object) -> dict:
    receipt = {
        "schema": ing.RECEIPT_SCHEMA,
        "platform": "x86_64-linux",
        "host": "x86_64-linux-9",
        "counts": {"cells": len(cells)},
        "cells": cells,
    }
    receipt.update(overrides)
    return receipt


def _linux9_snapshot() -> dict:
    """Ledger snapshot as merged by the Linux-9 stratified ingestor."""
    cells = {}
    for variant, ratio in (("stock", 1.0), ("ghc-ng-ncg", 1.1),
                           ("ghc-ng-llvm", 1.5), ("temurin-jar", 1.2),
                           ("graal-jar", 1.3)):
        cells[f"fibx:tier1:{variant}"] = {
            "benchmark": "fibx", "tier": "tier1", "variant": variant,
            "platform": "x86_64-linux", "native_ms": 100.0,
            "target_ms": 100.0 * ratio,
            "ratio_target_over_native": ratio,
            "canonical_source_sha256": SOURCE_SHA,
        }
    return {"id": "linux9-stratified-w260", "host": "x86_64-linux-9",
            "platform": "x86_64-linux",
            "suite_summary": {"paired_cells": 5, "geomean_ratio": 1.2},
            "cells": cells}


class RegressionTests(unittest.TestCase):
    def test_fabricated_ratio_refused_at_ingest(self) -> None:
        """Regression: ratio != target_ms/native_ms refused failing-first."""
        with tempfile.TemporaryDirectory(prefix="w260-reg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            cell = _paired_cell(source, "ghc-ng-llvm")
            cell["ratio_target_over_native"] = 42.0
            doc, reason = ing.ingest_receipt(
                _receipt([cell]), suite, manifest)
            self.assertIsNone(doc, reason)
            self.assertIn("ratio", reason)

    def test_divergent_top_level_sha_refused_at_ingest(self) -> None:
        """Regression: pinned canonical_source_sha256 must match disk hash."""
        with tempfile.TemporaryDirectory(prefix="w260-reg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            cell = _paired_cell(source, "temurin-jar")
            cell["canonical_source_sha256"] = OTHER_SHA
            doc, reason = ing.ingest_receipt(
                _receipt([cell]), suite, manifest)
            self.assertIsNone(doc, reason)
            self.assertIn("canonical_source_sha256", reason)

    def test_linux9_receipt_not_stamped_with_local_platform(self) -> None:
        """Regression: Linux-9 receipt stamps x86_64-linux, never local."""
        with tempfile.TemporaryDirectory(prefix="w260-reg-") as tmp:
            root = Path(tmp)
            suite, manifest, source = _suite(root)
            receipt_path = root / "receipt.json"
            receipt_path.write_text(
                json.dumps(_receipt([_paired_cell(source, "stock")])),
                encoding="utf-8")
            out = root / "verdict.json"
            proc = subprocess.run(
                [sys.executable, str(INGEST), "--receipt",
                 str(receipt_path), "--out", str(out), "--suite",
                 str(suite), "--manifest", str(manifest)],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            verdict = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(verdict["platform"], "x86_64-linux")

    def test_linux9_snapshot_not_legacy_not_gap(self) -> None:
        """Regression: canonical-pair snapshot renders verified/measured."""
        snap = _linux9_snapshot()
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_VERIFIED,
                         verdict["reason"])
        matrix = rend.variant_matrix({"snapshots": [snap]})["x86_64-linux"]
        self.assertEqual(matrix["ghc-ng-llvm"]["status"], "measured")
        self.assertEqual(matrix["temurin-jar"]["status"], "measured")
        self.assertEqual(matrix["graal-jar"]["status"], "measured")
        self.assertEqual(matrix["stock"]["status"], "baseline")


class PositiveTests(unittest.TestCase):
    def test_all_five_linux9_variants_ingest(self) -> None:
        """Positive (+): stock/ghc-ng-ncg/ghc-ng-llvm/temurin-jar/graal-jar."""
        with tempfile.TemporaryDirectory(prefix="w260-pos-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            cells = [_paired_cell(source, v) for v in LINUX9_VARIANTS]
            doc, reason = ing.ingest_receipt(_receipt(cells), suite, manifest)
            self.assertIsNotNone(doc, reason)
            assert doc is not None
            self.assertEqual(
                doc["counts"]["verdict_counts"][ing.cmb.VERDICT_OK], 5)
            self.assertEqual(doc["platform"], "x86_64-linux")
            for cell in doc["cells"]:
                self.assertEqual(cell["canonical_source_sha256"], SOURCE_SHA)

    def test_list_form_pair_snapshot_verified_and_measured(self) -> None:
        """Positive (+): list cells with target=variant also render."""
        snap = _linux9_snapshot()
        snap["cells"] = [
            {"benchmark": "fibx", "target": "ghc-ng-ncg",
             "native_ms": 100.0, "target_ms": 110.0,
             "ratio_target_over_native": 1.1,
             "canonical_source_sha256": SOURCE_SHA},
        ]
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_VERIFIED,
                         verdict["reason"])
        matrix = rend.variant_matrix({"snapshots": [snap]})["x86_64-linux"]
        self.assertEqual(matrix["ghc-ng-ncg"]["status"], "measured")

    def test_cli_platform_matching_receipt_accepted(self) -> None:
        """Positive (+): explicit --platform agreeing with receipt stamps."""
        with tempfile.TemporaryDirectory(prefix="w260-pos-") as tmp:
            root = Path(tmp)
            suite, manifest, source = _suite(root)
            receipt_path = root / "receipt.json"
            receipt_path.write_text(
                json.dumps(_receipt([_paired_cell(source, "graal-jar")])),
                encoding="utf-8")
            out = root / "verdict.json"
            proc = subprocess.run(
                [sys.executable, str(INGEST), "--receipt",
                 str(receipt_path), "--out", str(out), "--suite",
                 str(suite), "--manifest", str(manifest), "--platform",
                 "x86_64-linux"],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(
                json.loads(out.read_text(encoding="utf-8"))["platform"],
                "x86_64-linux")


class NegativeTests(unittest.TestCase):
    def test_malformed_paired_sha_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            cell = _paired_cell(source, "ghc-ng-ncg")
            cell["target_source_sha256"] = "not-a-sha"
            cell["canonical_source_sha256"] = "not-a-sha"
            doc, reason = ing.ingest_receipt(_receipt([cell]), suite, manifest)
            self.assertIsNone(doc, reason)

    def test_synthetic_marker_receipt_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            receipt = _receipt([_paired_cell(source, "stock")],
                               note="emitted by WasmGcLiveWasiEmitter")
            doc, reason = ing.ingest_receipt(receipt, suite, manifest)
            self.assertIsNone(doc, reason)
            self.assertIn("synthetic", reason)

    def test_malformed_receipt_platform_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            receipt = _receipt([_paired_cell(source, "stock")],
                               platform="linux9-unknown")
            doc, reason = ing.ingest_receipt(receipt, suite, manifest)
            self.assertIsNone(doc, reason)
            self.assertIn("platform", reason)

    def test_receipt_platform_host_conflict_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            receipt = _receipt([_paired_cell(source, "stock")],
                               host="aarch64-darwin-3")
            doc, reason = ing.ingest_receipt(receipt, suite, manifest)
            self.assertIsNone(doc, reason)
            self.assertIn("platform", reason)

    def test_cli_platform_conflict_refused_no_output(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            root = Path(tmp)
            suite, manifest, source = _suite(root)
            receipt_path = root / "receipt.json"
            receipt_path.write_text(
                json.dumps(_receipt([_paired_cell(source, "stock")])),
                encoding="utf-8")
            out = root / "verdict.json"
            proc = subprocess.run(
                [sys.executable, str(INGEST), "--receipt",
                 str(receipt_path), "--out", str(out), "--suite",
                 str(suite), "--manifest", str(manifest), "--platform",
                 "aarch64-darwin"],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertFalse(out.exists())

    def test_zero_native_ms_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            suite, manifest, source = _suite(Path(tmp))
            cell = _paired_cell(source, "stock")
            cell["native_ms"] = 0.0
            cell["target_ms"] = 0.0
            cell["ratio_target_over_native"] = 1.0
            doc, reason = ing.ingest_receipt(_receipt([cell]), suite, manifest)
            self.assertIsNone(doc, reason)
            self.assertIn("native_ms", reason)

    def test_renderer_missing_sha_pair_claim_refused(self) -> None:
        snap = _linux9_snapshot()
        del snap["cells"]["fibx:tier1:ghc-ng-llvm"]["canonical_source_sha256"]
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_REFUSED,
                         verdict["reason"])
        self.assertIn("canonical_source_sha256", verdict["reason"])

    def test_renderer_fabricated_ratio_refused(self) -> None:
        snap = _linux9_snapshot()
        snap["cells"]["fibx:tier1:graal-jar"]["ratio_target_over_native"] = 42.0
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_REFUSED,
                         verdict["reason"])
        self.assertIn("ratio", verdict["reason"])

    def test_renderer_divergent_pair_shas_refused(self) -> None:
        snap = _linux9_snapshot()
        snap["cells"]["fibx:tier2:ghc-ng-llvm"] = copy.deepcopy(
            snap["cells"]["fibx:tier1:ghc-ng-llvm"])
        snap["cells"]["fibx:tier2:ghc-ng-llvm"]["canonical_source_sha256"] = (
            OTHER_SHA)
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_REFUSED,
                         verdict["reason"])

    def test_renderer_hand_emitted_marker_quarantined(self) -> None:
        snap = _linux9_snapshot()
        snap["note"] = "Cloned from ClrLiveKernels corpus"
        verdict = rend.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], rend.VERDICT_QUARANTINED)

    def test_render_cli_refuses_missing_sha_snapshot(self) -> None:
        snap = _linux9_snapshot()
        del snap["cells"]["fibx:tier1:temurin-jar"]["canonical_source_sha256"]
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            root = Path(tmp)
            history = root / "perf-history.json"
            history.write_text(json.dumps({
                "schema_version": 1, "scale": "log10",
                "snapshots": [snap]}), encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(RENDER), "--history", str(history),
                 "--render", "--md-out", str(root / "PERF-DASHBOARD.md"),
                 "--html-out", str(root / "perf-dashboard.html"),
                 "--json-out", str(root / "perf-dashboard.json")],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertFalse((root / "PERF-DASHBOARD.md").exists())


if __name__ == "__main__":
    unittest.main()
