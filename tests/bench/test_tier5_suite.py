# SPDX-License-Identifier: Apache-2.0
"""Unit tests for the Tier 5 suite runner (gate, smoke argv, manifests).

Hermetic: no GHC invocation, no network, no writes to the repository.
Fixtures live in temporary directories; the real manifests and
perf-history are read read-only.
"""
from __future__ import annotations

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts" / "run_tier5_suite.py"
TIER5_MANIFEST = ROOT / "benchmarks" / "suite" / "tier5" / "manifest.json"
TOP_MANIFEST = ROOT / "benchmarks" / "suite" / "manifest.json"


def load_runner():
    spec = importlib.util.spec_from_file_location("run_tier5_suite", RUNNER)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


R = load_runner()


def fixture_history(cells: dict) -> dict:
    return {
        "schema_version": 1,
        "snapshots": [
            {
                "id": "fixture-snap",
                "cells": cells,
            }
        ],
    }


def write_json(tmp: Path, name: str, payload: dict) -> Path:
    path = tmp / name
    path.write_text(json.dumps(payload), encoding="utf-8")
    return path


class MeasureGateTests(unittest.TestCase):
    def test_refuses_when_any_warm_cell_at_or_above_gate(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.5, "cold_ratio": 1.2},
                "b:default": {"warm_ratio": 2.5, "cold_ratio": 1.1},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertTrue(any(v.startswith("b:default warm") for v in violations))

    def test_refuses_when_any_cold_cell_at_or_above_gate(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.1, "cold_ratio": 3.7},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertTrue(any(v.startswith("a:default cold") for v in violations))

    def test_boundary_exactly_2x_refuses(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.9999, "cold_ratio": 2.0},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertEqual(len(violations), 1)
        self.assertIn("cold", violations[0])

    def test_missing_ratio_refuses_fail_closed(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": None, "cold_ratio": 1.1},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertTrue(any("missing data" in v for v in violations))

    def test_admits_when_all_cells_below_gate(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.99, "cold_ratio": 1.5},
                "b:opt": {"warm_ratio": 0.5, "cold_ratio": 1.999},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertEqual(violations, [])

    def test_empty_snapshots_is_usage_error(self) -> None:
        with self.assertRaises(R.UsageError):
            R.check_measure_gate({"snapshots": []})

    def test_main_measure_refuses_fixture(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-test-") as tmp:
            hist = write_json(
                Path(tmp),
                "perf.json",
                fixture_history({"x:default": {"warm_ratio": 2.1, "cold_ratio": 1.0}}),
            )
            code = R.main(["--mode", "measure", "--perf-history", str(hist)])
            self.assertEqual(code, 2)

    def test_main_measure_admits_fixture(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-test-") as tmp:
            hist = write_json(
                Path(tmp),
                "perf.json",
                fixture_history({"x:default": {"warm_ratio": 1.2, "cold_ratio": 1.3}}),
            )
            code = R.main(["--mode", "measure", "--perf-history", str(hist)])
            self.assertEqual(code, 0)

    def test_live_perf_history_parses_and_gate_is_self_consistent(self) -> None:
        history = R.load_perf_history(Path(R.DEFAULT_PERF_HISTORY))
        snapshot_id, violations = R.check_measure_gate(history)
        self.assertTrue(snapshot_id)
        self.assertIsInstance(violations, list)
        cells = history["snapshots"][-1]["cells"]
        recomputed = sum(
            1
            for cell in cells.values()
            for key in ("warm_ratio", "cold_ratio")
            if cell.get(key) is None or cell.get(key) >= 2.0
        )
        self.assertEqual(len(violations), recomputed)


class SmokeArgvTests(unittest.TestCase):
    def test_compile_argv_has_strict_flags(self) -> None:
        argv = R.compile_argv(Path("/ghc"), {"id": "x", "path": "layer1/x"}, Path("/o"), Path("/b"))
        for flag in ("-O1", "-Wall", "-Werror", "-threaded", "-rtsopts"):
            self.assertIn(flag, argv)
        self.assertTrue(any(a.startswith("-i") and a.endswith("harness") for a in argv))

    def test_smoke_argv_small_scale_and_variant(self) -> None:
        bench = {"smoke_parameters": {"records": 1000}, "variants": ["default"]}
        argv = R.smoke_argv(Path("/b"), bench, "default", 11)
        self.assertIn("--smoke", argv)
        self.assertIn("--warmup", argv)
        self.assertIn("--iterations", argv)
        self.assertIn("--records", argv)
        argv2 = R.smoke_argv(Path("/b"), bench, "parsec", 11)
        self.assertIn("--variant", argv2)
        self.assertIn("parsec", argv2)

    def test_validate_smoke_output_extracts_checksum(self) -> None:
        out = "11 42\n12 43\nchecksum 99\n"
        self.assertEqual(R.validate_smoke_output(out), 99)

    def test_validate_smoke_output_rejects_missing_checksum(self) -> None:
        with self.assertRaises(ValueError):
            R.validate_smoke_output("11 42\nno checksum here\n")


class ManifestTests(unittest.TestCase):
    def test_tier5_manifest_loads_with_nine_families(self) -> None:
        manifest = R.load_tier5_manifest()
        self.assertEqual(len(manifest.get("families", [])), 9)

    def test_blocked_family_maps_to_skip(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = dict((f["id"], b) for f, b in R.runnable_families(manifest))
        self.assertIsNone(fams["aeson-megaparsec"])

    def test_runnable_families_have_schema_and_small_smoke(self) -> None:
        manifest = R.load_tier5_manifest()
        runnable = [(f, b) for f, b in R.runnable_families(manifest) if b is not None]
        self.assertEqual(len(runnable), 8)
        for family, bench in runnable:
            for key in ("id", "tier", "variants", "parameters", "smoke_parameters", "dependencies"):
                self.assertIn(key, bench, f"{family['id']} missing {key}")
            self.assertEqual(bench["tier"], 5)
            for key, smoke_val in bench["smoke_parameters"].items():
                full_val = bench["parameters"][key]
                self.assertLess(smoke_val, full_val, f"{family['id']}.{key} smoke not smaller")

    def test_frontend_variants(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        self.assertEqual(fams["alex-happy-parsec-frontends"]["variants"], ["table-driven", "parsec"])

    def test_aeson_bench_marks_blocked(self) -> None:
        payload = json.loads((ROOT / "benchmarks/suite/tier5/layer2/aeson-megaparsec/bench.json").read_text(encoding="utf-8"))
        self.assertEqual(payload.get("status"), "blocked-pending-pin-approval")

    def test_tier5_disjoint_from_top_manifest(self) -> None:
        top = json.loads(TOP_MANIFEST.read_text(encoding="utf-8"))
        top_ids = {f["id"] for f in top["families"]}
        manifest = R.load_tier5_manifest()
        tier5_ids = {f["id"] for f in manifest["families"]}
        self.assertTrue(tier5_ids.isdisjoint(top_ids))
        for family in top["families"]:
            self.assertLessEqual(family["tier"], 4)
            self.assertFalse(family["path"].startswith("tier5"))

    def test_unknown_family_is_usage_error(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.runnable_families(manifest, ["no-such-family"])


class OutDirTests(unittest.TestCase):
    def test_out_inside_repo_refused(self) -> None:
        with self.assertRaises(R.UsageError):
            R.resolve_out(str(ROOT / "some-scratch"))

    def test_out_outside_repo_created(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-test-") as tmp:
            target = Path(tmp) / "nested" / "out"
            resolved = R.resolve_out(str(target))
            self.assertTrue(resolved.is_dir())

    def test_main_smoke_requires_out(self) -> None:
        code = R.main(["--mode", "oracle-smoke"])
        self.assertEqual(code, 2)


if __name__ == "__main__":
    unittest.main()
