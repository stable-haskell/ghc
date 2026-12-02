# SPDX-License-Identifier: Apache-2.0
"""Longitudinal ingest fail-closed gate for unpaired/failed cells (job-0707).

A Wave 22C-era campaign payload (job-0707 shape) carried Temurin cells
that failed codegen/execution ``(jvm_ms None / ratio None, <2 Temurin
blocks, or output-parity / classification mismatch)`` next to a passing
claim cell. ``--ingest-bench-json`` cleared the failed rows and ingested
the survivors with ``rc 0``, manufacturing a fake geomean improvement
(survivor bias). The longitudinal guard in ``scripts/perf_dashboard.py``
(``UNPAIRED_TEMURIN_CELL_LOSS``) now refuses such ingests fail-closed
unless every failed cell is named via ``--allow-cell-regression`` or the
snapshot is explicitly recorded as non-moving via
``--allow-plumbing-stage``.

Test triad (INV-QUAL-007):

* Negative (-): a job-0707-shaped payload (three distinct failure
  shapes) refused with exit 2 on a longitudinal wave id, history
  byte-identical; both explicit overrides still ingest.
* Positive (+): a healthy multi-file partial-tier merge (T1-2 + T3-4
  under ``--allow-partial-tier``, the post-``527db397b`` merge shape)
  ingests cleanly, including a fail-then-repaired batch.
* Regression: pre-change ``perf_dashboard.py`` (parent commit before
  the marker, ``HEAD`` while uncommitted) ingests the same failing
  payload with ``rc 0`` and silently drops the failed cell, while the
  fixed code refuses it.
"""

from __future__ import annotations

import contextlib
import io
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

import perf_dashboard as dash

MARKER = "UNPAIRED_TEMURIN_CELL_LOSS"
DASH_REL = "scripts/perf_dashboard.py"

PRIOR_ID = "2026-11-10-post-wave2"
WAVE_ID = "2026-11-15-post-wave29-merge"
HOST = "aarch64-darwin-3"


def _parent_commit() -> str:
    """Pre-change commit for the marker (never bare HEAD: once committed).

    Resolves the parent of the commit that introduced MARKER; falls back to
    HEAD while the fix is still uncommitted.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--reverse", "--format=%P",
             "-S", MARKER, "--", DASH_REL],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    parent = (proc.stdout or "").strip().split()
    if proc.returncode == 0 and parent and parent[0]:
        return parent[0]
    return "HEAD"


def _passed_cell(benchmark: str, mode: str, ratio: float,
                 native_ms: float = 1.0) -> dict:
    return {
        "benchmark": benchmark, "variant": "default", "mode": mode,
        "runtime": "temurin", "blocks": 3, "native_blocks": 3,
        "jvm_blocks": 3, "native_mean_ns": native_ms * 1e6,
        "jvm_mean_ns": native_ms * ratio * 1e6, "ratio": ratio,
        "classification": "regression",
    }


def _failed_unresolved(benchmark: str, mode: str) -> dict:
    """Codegen/execution failure: jvm_ms None, ratio None, <2 blocks."""
    return {
        "benchmark": benchmark, "variant": "default", "mode": mode,
        "runtime": "temurin", "blocks": 1, "native_blocks": 1,
        "jvm_blocks": 0, "native_mean_ns": 1_000_000.0,
        "jvm_mean_ns": None, "ratio": None,
        "classification": "unresolved",
        "note": "unpaired: temurin side has <2 blocks",
    }


def _failed_parity_mismatch(benchmark: str, mode: str) -> dict:
    """Output-parity failure: measured but stdout mismatched native."""
    return {
        "benchmark": benchmark, "variant": "default", "mode": mode,
        "runtime": "temurin", "blocks": 3, "native_blocks": 3,
        "jvm_blocks": 3, "native_mean_ns": 1_000_000.0,
        "jvm_mean_ns": 5_000_000.0, "ratio": 5.0,
        "classification": "failed",
        "note": "stdout mismatch vs native (byte-identical oracle failed)",
    }


def _failed_null_ratio(benchmark: str, mode: str) -> dict:
    """Execution failure with full block counts but null means."""
    return {
        "benchmark": benchmark, "variant": "default", "mode": mode,
        "runtime": "temurin", "blocks": 3, "native_blocks": 3,
        "jvm_blocks": 3, "native_mean_ns": 2_000_000.0,
        "jvm_mean_ns": None, "ratio": None,
        "classification": "failed",
        "note": "target execution failed: signal 9",
    }


def _write_payload(tmp: Path, name: str, cells: list[dict],
                   tier: str = "all") -> Path:
    target = tmp / name
    target.write_text(
        json.dumps({
            "tier": tier,
            "environment": {"host": HOST, "ncpu": 8,
                            "max_loadavg_1m": 1.0},
            "cells": cells,
        }),
        encoding="utf-8",
    )
    return target


def _history_with_prior(tmp: Path) -> Path:
    history_path = tmp / "perf-history.json"
    snap = dash.make_snapshot(
        snapshot_id=PRIOR_ID, timestamp="2026-11-10T00:00:00Z",
        commit="aaa", label="prior",
        warm={
            "fib:default": {"native_ms": 1.0, "jvm_ms": 20.0,
                            "ratio": 20.0},
            "tak:default": {"native_ms": 1.0, "jvm_ms": 10.0,
                            "ratio": 10.0},
        },
        cold={}, tier_map={}, host=HOST,
    )
    dash.save_history(
        history_path,
        {"schema_version": 1, "scale": "log10", "snapshots": [snap]},
    )
    return history_path


def _ingest(history_path: Path, payloads: list[Path], snap_id: str,
            extra: list[str] | None = None) -> tuple[int, str]:
    argv = ["--history", str(history_path)]
    for payload in payloads:
        argv += ["--ingest-bench-json", str(payload)]
    argv += ["--id", snap_id] + list(extra or [])
    err = io.StringIO()
    with contextlib.redirect_stderr(err):
        rc = dash.main(argv)
    return rc, err.getvalue()


class IngestCanaryNegativeTests(unittest.TestCase):
    """job-0707-shaped payloads refuse fail-closed on wave ids."""

    def test_failed_cells_refuse_and_leave_history_untouched(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = _history_with_prior(tmp_path)
            before = history_path.read_bytes()
            payload = _write_payload(tmp_path, "job-0707.json", [
                _failed_unresolved("fib", "warm-jit"),
                _failed_null_ratio("tak", "cold-e2e"),
                _failed_parity_mismatch("nqueens", "warm-jit"),
                _passed_cell("spectral", "warm-jit", 6.0),
            ])
            rc, err = _ingest(history_path, [payload], WAVE_ID)
            self.assertEqual(rc, 2)
            self.assertIn(MARKER, err)
            self.assertIn("fib:default", err)
            self.assertIn("nqueens:default", err)
            self.assertEqual(history_path.read_bytes(), before)

    def test_explicit_overrides_still_ingest(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            # Case 0: blanket staging override over the full job-0707 shape.
            case_dir = tmp_path / "override-plumbing"
            case_dir.mkdir()
            payload = _write_payload(case_dir, "job-0707.json", [
                _failed_unresolved("fib", "warm-jit"),
                _failed_null_ratio("tak", "cold-e2e"),
                _failed_parity_mismatch("nqueens", "warm-jit"),
                _passed_cell("spectral", "warm-jit", 6.0),
            ])
            rc, _ = _ingest(_history_with_prior(case_dir), [payload],
                            WAVE_ID, ["--allow-plumbing-stage"])
            self.assertEqual(rc, 0, "plumbing override must ingest")
            # Case 1: per-cell exemptions plus a genuine improvement claim
            # on the surviving cell (new-wave gate still applies).
            case_dir = tmp_path / "override-per-cell"
            case_dir.mkdir()
            payload = _write_payload(case_dir, "job-0707.json", [
                _failed_unresolved("fib", "warm-jit"),
                _failed_parity_mismatch("nqueens", "warm-jit"),
                _passed_cell("tak", "warm-jit", 7.0),
            ])
            rc, err = _ingest(
                _history_with_prior(case_dir), [payload], WAVE_ID,
                ["--allow-cell-regression", "fib:default",
                 "--allow-cell-regression", "nqueens:default",
                 "--claim-target", "tak:default:15"])
            self.assertEqual(rc, 0, f"per-cell override must ingest: {err}")

    def test_partial_exemption_still_refuses(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = _history_with_prior(tmp_path)
            payload = _write_payload(tmp_path, "job-0707.json", [
                _failed_unresolved("fib", "warm-jit"),
                _failed_parity_mismatch("nqueens", "warm-jit"),
                _passed_cell("spectral", "warm-jit", 6.0),
            ])
            rc, err = _ingest(history_path, [payload], WAVE_ID,
                              ["--allow-cell-regression", "fib:default"])
            self.assertEqual(rc, 2)
            self.assertIn(MARKER, err)
            self.assertIn("nqueens:default", err)


class IngestCanaryPositiveTests(unittest.TestCase):
    """Healthy partial-tier merges keep ingesting cleanly."""

    def test_partial_tier_merge_ingests(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = _history_with_prior(tmp_path)
            tier12 = _write_payload(tmp_path, "t12.json", [
                _passed_cell("fib", "warm-jit", 18.0),
                _passed_cell("tak", "warm-jit", 9.0),
            ], tier="1,2")
            tier34 = _write_payload(tmp_path, "t34.json", [
                _passed_cell("nqueens", "warm-jit", 4.0),
                _passed_cell("spectral", "warm-jit", 6.0),
            ], tier="3,4")
            rc, err = _ingest(history_path, [tier12, tier34], WAVE_ID,
                              ["--allow-partial-tier",
                               "--allow-plumbing-stage"])
            self.assertEqual(rc, 0, err)
            history = dash.load_history(history_path)
            snap = next(s for s in history["snapshots"]
                        if s["id"] == WAVE_ID)
            for cell_id, ratio in (("fib:default", 18.0),
                                   ("tak:default", 9.0),
                                   ("nqueens:default", 4.0),
                                   ("spectral:default", 6.0)):
                self.assertAlmostEqual(
                    snap["cells"][cell_id]["warm_ratio"], ratio)
            self.assertEqual(snap["suite_summary"]["paired_cells"], 4)

    def test_fail_then_repaired_batch_ingests(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = _history_with_prior(tmp_path)
            failing = _write_payload(tmp_path, "failing.json", [
                _failed_unresolved("fib", "warm-jit"),
                _passed_cell("tak", "warm-jit", 9.0),
            ], tier="1,2")
            repaired = _write_payload(tmp_path, "repaired.json", [
                _passed_cell("fib", "warm-jit", 18.0),
            ], tier="1,2")
            rc, err = _ingest(history_path, [failing, repaired], WAVE_ID,
                              ["--allow-partial-tier",
                               "--allow-plumbing-stage"])
            self.assertEqual(rc, 0, err)
            history = dash.load_history(history_path)
            snap = next(s for s in history["snapshots"]
                        if s["id"] == WAVE_ID)
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]["warm_ratio"], 18.0)


class IngestCanaryRegressionTests(unittest.TestCase):
    """Pre-change code silently ingested the failing payload (rc 0)."""

    def test_pre_change_code_silently_drops_failed_cell(self) -> None:
        parent = _parent_commit()
        proc = subprocess.run(
            ["git", "show", f"{parent}:{DASH_REL}"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
        if proc.returncode != 0 or not proc.stdout:
            self.skipTest(f"pre-change {DASH_REL} unavailable")
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            old_path = tmp_path / "perf_dashboard_prefix.py"
            old_path.write_text(proc.stdout, encoding="utf-8")
            history_path = _history_with_prior(tmp_path)
            payload = _write_payload(tmp_path, "job-0707.json", [
                _failed_unresolved("fib", "warm-jit"),
                _passed_cell("tak", "warm-jit", 7.0),
            ])
            import os

            env = dict(os.environ)
            env["PYTHONPATH"] = str(SCRIPTS)
            old = subprocess.run(
                [sys.executable, str(old_path),
                 "--history", str(history_path),
                 "--ingest-bench-json", str(payload),
                 "--id", WAVE_ID,
                 "--claim-target", "tak:default:15"],
                capture_output=True, text=True, timeout=300,
                cwd=str(ROOT), env=env,
            )
            self.assertEqual(old.returncode, 0,
                             f"pre-change code must show the silent-ingest "
                             f"bug (rc 0): {old.stderr[:300]}")
            history = dash.load_history(history_path)
            old_snap = next(s for s in history["snapshots"]
                            if s["id"] == WAVE_ID)
            self.assertNotIn("fib:default", old_snap["cells"])
            # Fixed code refuses the identical payload.
            second_dir = tmp_path / "second"
            second_dir.mkdir(exist_ok=True)
            history_path2 = _history_with_prior(second_dir)
            rc, err = _ingest(history_path2, [payload], WAVE_ID,
                              ["--claim-target", "tak:default:15"])
            self.assertEqual(rc, 2)
            self.assertIn(MARKER, err)


if __name__ == "__main__":
    unittest.main()
