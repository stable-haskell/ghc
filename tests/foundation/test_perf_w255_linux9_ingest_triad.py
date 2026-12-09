# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 255 Linux9 stratified perf ingestor.

Owned scope (exactly these two files, nothing else):

    scripts/ingest_linux9_stratified_perf.py
    tests/foundation/test_perf_w255_linux9_ingest_triad.py (this file)

Contract: ``ingest_linux9_stratified_perf.py`` ingests receipts from
``scripts/run_linux9_stratified_perf.py`` (``--in``, ``--history``,
``--dry-run``), strictly enforcing INV-TEST-004 same-source
provenance: per-cell ``canonical_source_sha256`` SHA-256 parity
between the native baseline and each target (``llvm``, ``clr``,
``wasmgc``, ``temurin-jar``, ``graal-jar``), a passing 2-seed canary
(byte-identical native/target stdout on every seed, seed-varying
output so prebaked constant stdout cannot pass), and a ratio
consistent with the recorded timings. Synthetic/hand-emitted
kernels, missing provenance SHAs, and mismatched outputs refuse
fail-closed (exit 2, ledger untouched); verified paired cells merge
cleanly into the ``perf-history.json`` schema.

Triad layout (INV-QUAL-007):

* regression: a paired cell missing its provenance SHA, and a paired
  cell whose pinned per-side stdout digests diverge, both refuse
  failing-first with the ledger untouched.
* positive (+): a valid receipt (paired cells plus one honest gap)
  verifies under ``--dry-run`` without writing, then merges into a
  fresh ledger whose schema (``schema_version``/``scale``/snapshot
  required fields) validates via ``perf_dashboard.load_history``;
  an all-gap receipt ingests honestly (exit 0) with the ledger
  untouched; duplicate-cell receipts refuse.
* negative (-): wrong schema, synthetic-corpus markers, off-platform
  receipts, zero cells, counts/cells disagreement, unknown
  variant/tier/status, a failing canary masquerading as paired, an
  inconsistent ratio, timings on a gap cell, a ratio on an error
  cell, and an invalid ledger all refuse fail-closed (exit 2, no
  snapshot written).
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

import perf_dashboard as dash  # noqa: E402
import ingest_linux9_stratified_perf as ingestor  # noqa: E402

INGEST = SCRIPTS / "ingest_linux9_stratified_perf.py"

SHA_A = hashlib.sha256(b"fib-canonical-hs").hexdigest()
SHA_B = hashlib.sha256(b"nsum-canonical-hs").hexdigest()


def _paired(benchmark: str, variant: str, sha: str,
            native_ms: float = 100.0, target_ms: float = 150.0) -> dict:
    return {
        "benchmark": benchmark,
        "tier": "tier1",
        "variant": variant,
        "canonical_source_sha256": sha,
        "seeded_canary_passed": True,
        "native_ms": native_ms,
        "target_ms": target_ms,
        "ratio_target_over_native": target_ms / native_ms,
        "status": "paired",
    }


def _gap(benchmark: str, variant: str, sha: str) -> dict:
    return {
        "benchmark": benchmark,
        "tier": "tier1",
        "variant": variant,
        "canonical_source_sha256": sha,
        "seeded_canary_passed": False,
        "native_ms": None,
        "target_ms": None,
        "ratio_target_over_native": None,
        "status": "unsupported-canonical-gap",
        "note": (f"unsupported-canonical-gap: {variant} toolchain "
                 "unavailable (no LINUX9_JAR_COMPILE hook); no "
                 "mini-kernel substituted"),
    }


def _receipt(cells: list[dict], *, commit: str = "deadbeefcafe") -> dict:
    return {
        "schema": "ghcjvm-linux9-stratified-perf-receipt-v1",
        "timestamp": "2026-12-09T00:00:00+00:00",
        "commit": commit,
        "host": "x86_64-linux-9",
        "platform": "x86_64-linux",
        "toolchain": {"ghc": "9.14.1"},
        "invocation": {"tiers": ["tier1"],
                       "variants": ["stock", "temurin-jar"],
                       "seed": 7},
        "counts": {"cells": len(cells)},
        "provenance": {"seeded_canary_passed": True},
        "cells": cells,
    }


def _run_cli(*argv: str) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(INGEST), *argv],
                          capture_output=True, text=True, timeout=120,
                          cwd=str(ROOT))


def _write(path: Path, payload: object) -> Path:
    path.write_text(json.dumps(payload), encoding="utf-8")
    return path


class RegressionTests(unittest.TestCase):
    def test_paired_cell_missing_provenance_sha_refused(self) -> None:
        """Regression: paired claim without a provenance SHA refuses."""
        cell = _paired("fib", "stock", SHA_A)
        del cell["canonical_source_sha256"]
        receipt = _receipt([cell])
        verdict, reason = ingestor.verify_receipt(receipt)
        self.assertIsNone(verdict, reason)
        self.assertIn("canonical_source_sha256", reason)

    def test_paired_cell_missing_sha_refused_end_to_end(self) -> None:
        """Regression: the CLI refuses it fail-closed, ledger untouched."""
        cell = _paired("fib", "stock", SHA_A)
        del cell["canonical_source_sha256"]
        with tempfile.TemporaryDirectory(
                prefix="w255-linux9-reg-") as tmp:
            receipt_path = _write(Path(tmp) / "receipt.json",
                                  _receipt([cell]))
            history = Path(tmp) / "perf-history.json"
            proc = _run_cli("--in", str(receipt_path),
                            "--history", str(history))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertFalse(history.exists(),
                             "refused ingest must not touch the ledger")

    def test_divergent_stdout_digests_refuse_pairing(self) -> None:
        """Regression: pinned per-side digests that differ never pair."""
        cell = _paired("fib", "ghc-ng-llvm", SHA_A)
        cell["native_stdout_sha256"] = hashlib.sha256(b"fib 7\n").hexdigest()
        cell["target_stdout_sha256"] = hashlib.sha256(b"fib 8\n").hexdigest()
        verdict, reason = ingestor.verify_receipt(_receipt([cell]))
        self.assertIsNone(verdict, reason)
        self.assertIn("stdout", reason)

    def test_failed_cell_with_null_ratio_does_not_block_paired_ingest(
            self) -> None:
        """Regression: emitted error cells carry ratio=None and still allow paired cells."""
        err_cell = _gap("fib", "ghc-ng-llvm", SHA_A)
        err_cell["status"] = "target-execute-failed"
        err_cell["note"] = "llvm-targets missing on host"
        receipt = _receipt([_paired("fib", "stock", SHA_A), err_cell])
        verdict, reason = ingestor.verify_receipt(receipt)
        self.assertIsNotNone(verdict, reason)
        self.assertEqual(verdict["verdict_counts"]["ok"], 1)
        self.assertEqual(verdict["verdict_counts"]["compile_error"], 1)

    def test_multi_workload_argv_variants_distinct_and_duplicate_refused(
            self) -> None:
        """Regression: distinct --variant=<w> argv workloads ingest cleanly; duplicates refuse."""
        c1 = _paired("higher-order-pap", "stock", SHA_A, 1.2, 1.2)
        c1["argv"] = ["--warmup=1", "--items=50000", "--variant=opaque-pap"]
        c2 = _paired("higher-order-pap", "stock", SHA_A, 0.35, 0.32)
        c2["argv"] = ["--warmup=1", "--items=50000", "--variant=fusion"]
        verdict, reason = ingestor.verify_receipt(_receipt([c1, c2]))
        self.assertIsNotNone(verdict, reason)
        assert verdict is not None
        self.assertEqual(len(verdict["ok_cells"]), 2)
        dup_verdict, dup_reason = ingestor.verify_receipt(
            _receipt([c1, dict(c1)]))
        self.assertIsNone(dup_verdict, dup_reason)
        self.assertIn("duplicates", dup_reason)

    def test_topline_refuses_unknown_commit_and_zero_jvm_cells(self) -> None:
        """Decision #3: top-line perf-history refuses commit=unknown or 0-JVM receipts."""
        bad_commit = _receipt([_paired("fib", "temurin-jar", SHA_A)], commit="unknown")
        self.assertIsNotNone(ingestor._require_topline_completeness(
            bad_commit, {"ok_cells": bad_commit["cells"]}, ingestor.HISTORY_DEFAULT))
        zero_jvm = _receipt([_paired("fib", "stock", SHA_A)], commit="abc1234")
        self.assertIsNotNone(ingestor._require_topline_completeness(
            zero_jvm, {"ok_cells": zero_jvm["cells"]}, ingestor.HISTORY_DEFAULT))
        good_jvm = _receipt([_paired("fib", "temurin-jar", SHA_A)], commit="abc1234")
        self.assertIsNone(ingestor._require_topline_completeness(
            good_jvm, {"ok_cells": good_jvm["cells"]}, ingestor.HISTORY_DEFAULT))

    def test_matching_stdout_digests_still_pair(self) -> None:
        """Regression guard: agreeing digests keep a valid cell green."""
        digest = hashlib.sha256(b"fib 7\n").hexdigest()
        cell = _paired("fib", "ghc-ng-llvm", SHA_A)
        cell["native_stdout_sha256"] = digest
        cell["target_stdout_sha256"] = digest
        verdict, _reason = ingestor.verify_receipt(_receipt([cell]))
        self.assertIsNotNone(verdict)
        assert verdict is not None
        self.assertEqual(verdict["verdict_counts"]["ok"], 1)


class PositiveTests(unittest.TestCase):
    def test_dry_run_verifies_without_writing(self) -> None:
        """Positive: valid receipt verifies under --dry-run, no ledger."""
        receipt = _receipt([_paired("fib", "stock", SHA_A),
                            _paired("nsum", "temurin-jar", SHA_B),
                            _gap("fib", "graal-jar", SHA_A)])
        with tempfile.TemporaryDirectory(
                prefix="w255-linux9-pos-") as tmp:
            receipt_path = _write(Path(tmp) / "receipt.json", receipt)
            history = Path(tmp) / "perf-history.json"
            proc = _run_cli("--in", str(receipt_path),
                            "--history", str(history), "--dry-run")
            self.assertEqual(proc.returncode, 0,
                             f"stdout={proc.stdout}\nstderr={proc.stderr}")
            self.assertFalse(history.exists(),
                             "dry-run must never write the ledger")

    def test_verified_cells_merge_into_history_schema(self) -> None:
        """Positive: verified cells merge into a valid history ledger."""
        receipt = _receipt([_paired("fib", "stock", SHA_A),
                            _paired("nsum", "temurin-jar", SHA_B),
                            _gap("fib", "graal-jar", SHA_A)])
        with tempfile.TemporaryDirectory(
                prefix="w255-linux9-pos-") as tmp:
            receipt_path = _write(Path(tmp) / "receipt.json", receipt)
            history = Path(tmp) / "perf-history.json"
            proc = _run_cli("--in", str(receipt_path),
                            "--history", str(history))
            self.assertEqual(proc.returncode, 0,
                             f"stdout={proc.stdout}\nstderr={proc.stderr}")
            loaded = dash.load_history(history)
            self.assertEqual(loaded["schema_version"], dash.SCHEMA_VERSION)
            self.assertEqual(loaded["scale"], dash.SCALE)
            self.assertEqual(len(loaded["snapshots"]), 1)
            snap = loaded["snapshots"][0]
            self.assertTrue(snap["id"].startswith("linux9-stratified-"))
            self.assertIn("linux9", snap["label"])
            self.assertEqual(snap["suite_summary"]["paired_cells"], 2)
            self.assertEqual(len(snap["cells"]), 2)
            key = "nsum:tier1:temurin-jar"
            self.assertIn(key, snap["cells"])
            merged = snap["cells"][key]
            self.assertEqual(merged["canonical_source_sha256"], SHA_B)
            self.assertAlmostEqual(
                merged["ratio_target_over_native"],
                merged["target_ms"] / merged["native_ms"])

    def test_all_gap_receipt_ingests_without_ledger_write(self) -> None:
        """Positive: honest all-gap outcome is verified, ledger untouched."""
        receipt = _receipt([_gap("fib", "temurin-jar", SHA_A)])
        verdict, _reason = ingestor.verify_receipt(receipt)
        self.assertIsNotNone(verdict)
        assert verdict is not None
        self.assertEqual(verdict["verdict_counts"]["unsupported"], 1)
        with tempfile.TemporaryDirectory(
                prefix="w255-linux9-pos-") as tmp:
            receipt_path = _write(Path(tmp) / "receipt.json", receipt)
            history = Path(tmp) / "perf-history.json"
            proc = _run_cli("--in", str(receipt_path),
                            "--history", str(history))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertFalse(history.exists(),
                             "gap-only ingest proves nothing to trend")

    def test_duplicate_stratified_cell_refused(self) -> None:
        """Positive: the same benchmark/tier/variant twice refuses."""
        receipt = _receipt([_paired("fib", "stock", SHA_A),
                            _paired("fib", "stock", SHA_A)])
        verdict, reason = ingestor.verify_receipt(receipt)
        self.assertIsNone(verdict, reason)
        self.assertIn("duplicates", reason)


class NegativeTests(unittest.TestCase):
    def _refuses(self, receipt: object) -> str:
        """CLI refuses fail-closed and writes no ledger; returns stderr."""
        with tempfile.TemporaryDirectory(
                prefix="w255-linux9-neg-") as tmp:
            receipt_path = _write(Path(tmp) / "receipt.json", receipt)
            history = Path(tmp) / "perf-history.json"
            proc = _run_cli("--in", str(receipt_path),
                            "--history", str(history))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertFalse(history.exists(),
                             "refused ingest must not touch the ledger")
            return proc.stderr

    def test_wrong_schema_refused(self) -> None:
        receipt = _receipt([_paired("fib", "stock", SHA_A)])
        receipt["schema"] = "ghcjvm-canonical-multibackend-receipt-v1"
        self.assertIn("schema", self._refuses(receipt))

    def test_synthetic_markers_refused(self) -> None:
        receipt = _receipt([_paired("fib", "stock", SHA_A)])
        receipt["note"] = "emitted by WasmGcLiveWasiEmitter corpus"
        self.assertIn("synthetic", self._refuses(receipt))

    def test_off_platform_receipt_refused(self) -> None:
        receipt = _receipt([_paired("fib", "stock", SHA_A)])
        receipt["platform"] = "aarch64-darwin"
        self.assertIn("platform", self._refuses(receipt))

    def test_zero_cells_refused(self) -> None:
        self.assertIn("no cells", self._refuses(_receipt([])))

    def test_counts_disagreement_refused(self) -> None:
        receipt = _receipt([_paired("fib", "stock", SHA_A)])
        receipt["counts"] = {"cells": 99}
        self.assertIn("disagrees", self._refuses(receipt))

    def test_unknown_variant_tier_status_refused(self) -> None:
        bad_variant = _receipt([_paired("fib", "graal-exe", SHA_A)])
        self.assertIn("variant", self._refuses(bad_variant))
        bad_tier = _receipt([_paired("fib", "stock", SHA_A)])
        bad_tier["cells"][0]["tier"] = "tier9"
        self.assertIn("tier", self._refuses(bad_tier))
        bad_status = _receipt([_paired("fib", "stock", SHA_A)])
        bad_status["cells"][0]["status"] = "paired-ish"
        self.assertIn("status", self._refuses(bad_status))

    def test_failing_canary_masquerading_as_paired_refused(self) -> None:
        cell = _paired("fib", "temurin-jar", SHA_A)
        cell["seeded_canary_passed"] = False
        self.assertIn("canary", self._refuses(_receipt([cell])))

    def test_mismatched_stdout_status_never_pairs(self) -> None:
        cell = _paired("fib", "graal-jar", SHA_A)
        cell["status"] = "stdout-mismatch"
        stderr = self._refuses(_receipt([cell]))
        self.assertIn("ratio", stderr)

    def test_inconsistent_ratio_refused(self) -> None:
        cell = _paired("fib", "ghc-ng-llvm", SHA_A)
        cell["ratio_target_over_native"] = 42.0
        self.assertIn("ratio", self._refuses(_receipt([cell])))

    def test_timings_on_gap_cell_refused(self) -> None:
        cell = _gap("fib", "temurin-jar", SHA_A)
        cell["target_ms"] = 150.0
        cell["ratio_target_over_native"] = 1.5
        self.assertIn("gap", self._refuses(_receipt([cell])))

    def test_ratio_on_error_cell_refused(self) -> None:
        cell = _paired("fib", "stock", SHA_A)
        cell["status"] = "execute-timeout"
        self.assertIn("ratio", self._refuses(_receipt([cell])))

    def test_invalid_ledger_refused(self) -> None:
        receipt = _receipt([_paired("fib", "stock", SHA_A)])
        with tempfile.TemporaryDirectory(
                prefix="w255-linux9-neg-") as tmp:
            receipt_path = _write(Path(tmp) / "receipt.json", receipt)
            history = Path(tmp) / "perf-history.json"
            history.write_text("{not json", encoding="utf-8")
            before = history.read_text(encoding="utf-8")
            proc = _run_cli("--in", str(receipt_path),
                            "--history", str(history))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertEqual(history.read_text(encoding="utf-8"), before,
                             "refused ingest must not rewrite the ledger")

    def test_malformed_sha_refused(self) -> None:
        cell = _paired("fib", "stock", SHA_A)
        cell["canonical_source_sha256"] = "not-a-sha"
        self.assertIn("canonical_source_sha256",
                      self._refuses(_receipt([cell])))

    def test_deepcopy_receipt_not_mutated_by_verify(self) -> None:
        receipt = _receipt([_paired("fib", "stock", SHA_A)])
        frozen = copy.deepcopy(receipt)
        verdict, _reason = ingestor.verify_receipt(receipt)
        self.assertIsNotNone(verdict)
        self.assertEqual(receipt, frozen)


if __name__ == "__main__":
    unittest.main()
