# SPDX-License-Identifier: Apache-2.0
"""Tests for scripts/canonicalize_multibackend_natives.py.

Positive (+): bench cells take the shared canonical Temurin native per
cell/mode, ratios are recomputed as target/canonical, every rewritten
entry bears the shared-oracle stamp, and the receipt ledgers match.

Negative (-): cells with no canonical native are reported as honest
``unsupported-canonical-gap`` skips (never faked); entries of other
runtimes and non-warm/cold modes are untouched; NoFib stamping never
changes numbers; byte-identical violations are reported, not repaired.
"""
from __future__ import annotations

import copy
import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import canonicalize_multibackend_natives as canon


def _snapshot() -> dict:
    return {
        "id": "test-snap",
        "cells": {
            "fib:default": {"native_warm_ms": 2.0, "native_cold_ms": 40.0},
            "tak:default": {"native_warm_ms": 1.0, "native_cold_ms": 10.0},
        },
    }


def _entry(benchmark: str, mode: str, runtime: str, native_ms: float,
           target_ms: float) -> dict:
    return {
        "benchmark": benchmark, "variant": "default", "mode": mode,
        "runtime": runtime, "blocks": 5,
        "native_mean_ns": native_ms * 1e6,
        "jvm_mean_ns": target_ms * 1e6,
        "ratio": target_ms / native_ms,
        "classification": "paired",
    }


def _write_summary(tmp: Path, name: str, cells: list[dict]) -> Path:
    target = tmp / name
    target.write_text(json.dumps({"cells": cells}), encoding="utf-8")
    return target


class CanonicalizeBenchTest(unittest.TestCase):
    def test_shared_native_and_recomputed_ratio(self) -> None:
        import tempfile
        snap = _snapshot()
        cells = [
            _entry("fib", "warm-jit", "clr_net10", 1.5, 3.0),
            _entry("fib", "cold-e2e", "clr_net10", 30.0, 60.0),
        ]
        with tempfile.TemporaryDirectory() as td:
            path = _write_summary(Path(td), "clr.json", cells)
            info = canon.canonicalize_bench_file(path, "clr_net10", snap, "test-snap")
            self.assertEqual(info["unsupported"], [])
            self.assertEqual(len(info["covered"]), 2)
            rewritten = json.loads(path.read_text(encoding="utf-8"))["cells"]
            warm, cold = rewritten
            self.assertEqual(warm["native_mean_ns"], 2.0 * 1e6)
            self.assertAlmostEqual(warm["ratio"], 3.0 / 2.0)
            self.assertEqual(cold["native_mean_ns"], 40.0 * 1e6)
            self.assertAlmostEqual(cold["ratio"], 60.0 / 40.0)
            for entry in rewritten:
                self.assertEqual(entry["native_reused_from"], canon.STAMP)

    def test_missing_canonical_native_is_honest_skip(self) -> None:
        import tempfile
        snap = _snapshot()
        cells = [_entry("nqueens", "warm-jit", "llvm_phaseb", 5.0, 10.0)]
        with tempfile.TemporaryDirectory() as td:
            path = _write_summary(Path(td), "llvm.json", cells)
            info = canon.canonicalize_bench_file(path, "llvm_phaseb", snap, "test-snap")
            self.assertEqual(info["covered"], [])
            self.assertEqual(info["unsupported"], ["nqueens:default:warm"])
            rewritten = json.loads(path.read_text(encoding="utf-8"))["cells"]
            self.assertEqual(rewritten[0]["classification"], canon.SKIP_CLASSIFICATION)
            self.assertIsNone(rewritten[0]["ratio"])
            self.assertIsNone(rewritten[0]["native_mean_ns"])

    def test_other_runtimes_and_modes_untouched(self) -> None:
        import tempfile
        snap = _snapshot()
        other = _entry("fib", "warm-jit", "temurin", 2.0, 4.0)
        weird = _entry("tak", "calibration", "clr_net10", 9.0, 9.0)
        with tempfile.TemporaryDirectory() as td:
            path = _write_summary(Path(td), "clr.json", [other, weird])
            info = canon.canonicalize_bench_file(path, "clr_net10", snap, "test-snap")
            self.assertEqual(info["covered"], [])
            self.assertEqual(info["unsupported"], [])
            rewritten = json.loads(path.read_text(encoding="utf-8"))["cells"]
            self.assertNotIn("native_reused_from", rewritten[0])
            self.assertNotIn("native_reused_from", rewritten[1])


class StampNofibTest(unittest.TestCase):
    def test_stamp_keeps_numbers_and_reports_violations(self) -> None:
        import tempfile
        payload = {
            "host": "h",
            "results": [
                {"benchmark": "tak", "ok": True,
                 "status": "ok (byte-identical)", "ratio_jvm_native": 1.5,
                 "native_mean_ns": 100.0},
                {"benchmark": "bad", "ok": False,
                 "status": "blocked: compile-failed", "ratio_jvm_native": 9.0},
            ],
        }
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "nofib.json"
            path.write_text(json.dumps(payload), encoding="utf-8")
            info = canon.stamp_nofib_file(path, "clr_net10", "test-snap")
            self.assertEqual(info["entries"], 2)
            self.assertEqual(info["non_identical"], ["bad"])
            stamped = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(stamped["results"][0]["native_mean_ns"], 100.0)
            self.assertIn("canonical_provenance", stamped)


class CloneSnapshotTest(unittest.TestCase):
    def test_clone_rebases_without_touching_source(self) -> None:
        history = {"snapshots": [{"id": "src", "cells": {"a": 1},
                                             "method": {}}]}
        before = copy.deepcopy(history)
        canon.clone_snapshot(history, "src", "dst")
        self.assertEqual(history["snapshots"][0], before["snapshots"][0])
        self.assertEqual(history["snapshots"][1]["id"], "dst")
        self.assertEqual(history["snapshots"][1]["cells"], {"a": 1})
        self.assertEqual(
            history["snapshots"][1]["method"]["canonical_rebase"]["source_snapshot"],
            "src",
        )

    def test_fresh_backends_clears_stale_paired_natives(self) -> None:
        history = {"snapshots": [{
            "id": "src",
            "cells": {"fib:default": {
                "native_warm_ms": 2.0,
                "clr_net10_warm_native_ms": 999.0,
                "clr_net10_warm_ratio": 9.0,
                "llvm_phaseb_warm_native_ms": 888.0,
            }},
            "clr_net10_warm": {"paired_cells": 1},
            "method": {},
        }]}
        canon.clone_snapshot(history, "src", "dst", ("clr_net10",))
        clone = history["snapshots"][1]
        cell = clone["cells"]["fib:default"]
        self.assertNotIn("clr_net10_warm_native_ms", cell)
        self.assertNotIn("clr_net10_warm", clone)
        # Untouched backends and canonical natives survive.
        self.assertEqual(cell["llvm_phaseb_warm_native_ms"], 888.0)
        self.assertEqual(cell["native_warm_ms"], 2.0)


if __name__ == "__main__":
    unittest.main()
