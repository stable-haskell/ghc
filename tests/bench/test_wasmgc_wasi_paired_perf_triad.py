# SPDX-License-Identifier: Apache-2.0
"""WasmGC WASI paired-CLI legs: ``paired`` cells end-to-end (INV-QUAL-007 triad).

Batch 76 Slot 5 wires WASI paired-CLI legs for ``wasmgc``: when the linked
module's harness entry is a supported pure-integer driver shape, the compiler
emits a WASI Preview 1 CLI module (``_start`` + linear memory) and the runner
executes it under ``wasmtime`` with the EXACT SAME argv as native, asserting
byte-identical stdout on both canary seeds and pairing both timings plus
``ratio_target_over_native`` with full INV-TEST-004 provenance
(``same_argv=True``, ``stdout_byte_identical=True``, passing 2-seed canary).
Worker-only or unsupported drivers still fall back to the
``wasm-invoke-ok`` worker-entry leg (live proof, no ratio) or an honest gap.

regression: before this slice the runner had no WASI CLI path at all --
``parse_metrics_text`` (stderr ``sample`` lines) and ``wasi_cli_command``
did not exist, so no ``wasmgc`` cell could ever carry a ``paired`` ratio.
These legs fail on the pre-slice tree (``AttributeError``) and pass now.

positive (+): a valid ``paired`` wasmgc receipt (real canonical ``.hs``
sources, matching SHA-256, identical argv, byte-identical stdout, passing
2-seed canary) ingests with ratios, and the same cells ingest through
``perf_dashboard --ingest-wasm-bench-json --allow-partial-backend-cells``
into head-to-head ``wasmgc_wasmtime47`` ratios with an ``accept`` gate
verdict (valid general + boundary inputs across the repaired path).

negative (-): corrupt (unknown status), mismatched (hash divergence),
worker-cell-with-ratio, missing/failed canary, prebaked constant-stdout
(fake-canary), tampered dashboard provenance, and partial-ingest-without-flag
inputs are deterministically refused fail-closed (no ratios, no silent
misrender).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ingest_wave_results as ingest
import perf_dashboard as dash
import run_canonical_multibackend as cmb

SUITE_ROOT = ROOT / "benchmarks" / "suite"
MANIFEST = SUITE_ROOT / "manifest.json"

SOURCES = {
    "fib:default": SUITE_ROOT / "tier1" / "fib" / "Main.hs",
    "tak:default": SUITE_ROOT / "tier1" / "tak" / "Main.hs",
}


def _sha256(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def _paired_cell(key: str, native_ms: float = 10.0,
                 ratio: float = 1.5) -> dict:
    """One valid WASI paired-CLI ``wasmgc`` receipt cell for *key*."""
    benchmark, variant = key.split(":")
    observed = _sha256(SOURCES[key])
    seed1 = 7
    seed2 = cmb.canary_seed(seed1)
    return {
        "benchmark": benchmark,
        "variant": variant,
        "tier": "tier1",
        "target": "wasmgc",
        "source": str(SOURCES[key]),
        "status": cmb.STATUS_PAIRED,
        "verdict": cmb.VERDICT_OK,
        "native_source_sha256": observed,
        "target_source_sha256": observed,
        "canonical_source_sha256": observed,
        "provenance_mode": cmb.PROVENANCE_MODE_CANONICAL,
        "same_argv": True,
        "stdout_byte_identical": True,
        "seeded_canary_passed": True,
        "seeded_canary_seeds": [seed1, seed2],
        "wasi_executor": "wasmtime",
        "native_ms": native_ms,
        "target_ms": native_ms * ratio,
        "ratio_target_over_native": ratio,
    }


def _receipt(cells: list[dict]) -> dict:
    return {
        "schema": ingest.RECEIPT_SCHEMA,
        "cells": cells,
        "provenance": cmb.receipt_provenance(cells),
    }


def _bench_entry(benchmark: str, runtime: str, ratio: float,
                 variant: str = "default",
                 native_ms: float = 10.0) -> dict:
    return {
        "benchmark": benchmark, "variant": variant, "mode": "warm-jit",
        "runtime": runtime, "blocks": 3,
        "native_blocks": 3, "jvm_blocks": 3,
        "native_mean_ns": native_ms * 1e6,
        "jvm_mean_ns": native_ms * ratio * 1e6, "ratio": ratio,
        "classification": "regression",
    }


def _write_payload(tmp: Path, name: str, payload: dict) -> Path:
    target = tmp / name
    target.write_text(json.dumps(payload), encoding="utf-8")
    return target


def _canonical_wasm_payload(cells: list[dict]) -> dict:
    hashes = dash.canonical_source_hashes()
    return {
        "provenance": {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": {
                f"{e['benchmark']}:{e['variant']}":
                    hashes[f"{e['benchmark']}:{e['variant']}"]
                for e in cells
            },
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        },
        "cells": cells,
    }


class RegressionWasiCliPathTests(unittest.TestCase):
    """regression leg: the WASI paired-CLI path exists and is wired."""

    def test_parse_metrics_text_reads_wasi_stderr_samples(self) -> None:
        # Pre-slice there was only ``parse_metrics_sidecar`` (file);
        # WASI target metrics travel on stderr, so the CLI closer had
        # no way to read them. Fails pre-slice with AttributeError.
        text = (
            "sample 0 iter wall_ns=1500000\n"
            "noise line\n"
            "sample 1 iter wall_ns=2500000\n"
        )
        self.assertEqual(cmb.parse_metrics_text(text), [1.5, 2.5])
        self.assertEqual(cmb.parse_metrics_text("no samples\n"), [])

    def test_wasi_cli_command_shapes_wasmtime_run(self) -> None:
        # Pre-slice this helper did not exist: nothing could build the
        # ``wasmtime run <artifact> -- <argv>`` invocation, and the
        # missing-runtime ``None`` (honest ``runtime-unavailable``)
        # path had no producer. ``sys.executable`` stands in for the
        # runtime binary so the shape test stays hermetic (no wasmtime
        # needed); only ``shutil.which`` resolution is exercised.
        cmd = cmb.wasi_cli_command(
            argparse_namespace(wasmtime=sys.executable),
            Path("/tmp/target-cli.wasm"), ["--seed", "7"])
        self.assertEqual(
            cmd, [sys.executable, "run", "/tmp/target-cli.wasm",
                  "--", "--seed", "7"])

    def test_wasi_cli_command_none_without_wasmtime(self) -> None:
        cmd = cmb.wasi_cli_command(
            argparse_namespace(wasmtime="definitely-not-installed-zzz"),
            Path("/tmp/target-cli.wasm"), [])
        self.assertIsNone(cmd)

    def test_paired_verdict_and_provenance_contract(self) -> None:
        # The contract the new CLI legs rely on: ``paired`` is ``ok``,
        # and a paired-only receipt carries exact-True provenance flags
        # covering every paired cell.
        self.assertEqual(cmb.cell_verdict(cmb.STATUS_PAIRED),
                         cmb.VERDICT_OK)
        cells = [_paired_cell("fib:default"), _paired_cell("tak:default")]
        prov = cmb.receipt_provenance(cells)
        self.assertTrue(prov["same_argv"])
        self.assertTrue(prov["stdout_byte_identical"])
        self.assertTrue(prov["seeded_canary_passed"])
        self.assertEqual(set(prov["canonical_source_sha256"]),
                         {"fib:default", "tak:default"})


def argparse_namespace(**kwargs) -> argparse.Namespace:
    """Minimal ``argparse``-shaped namespace for CLI-command tests."""
    return argparse.Namespace(**kwargs)


class PositivePairedIngestTests(unittest.TestCase):
    """positive (+) leg: valid WASI ``paired`` cells ingest with ratios."""

    def test_paired_wasmgc_receipt_ingests_with_ratio(self) -> None:
        cells = [_paired_cell("fib:default", ratio=1.5),
                 _paired_cell("tak:default", ratio=2.0)]
        doc, reason = ingest.ingest_receipt(
            _receipt(cells), SUITE_ROOT, MANIFEST)
        self.assertIsNotNone(doc, msg=reason)
        assert doc is not None
        got = {c["benchmark"]: c for c in doc["cells"]}
        self.assertEqual(got["fib"]["verdict"], "ok")
        self.assertAlmostEqual(
            got["fib"]["ratio_target_over_native"], 1.5)
        self.assertAlmostEqual(
            got["tak"]["ratio_target_over_native"], 2.0)
        self.assertEqual(
            doc["counts"]["verdict_counts"]["ok"], 2)

    def test_wasm_bench_json_ingests_with_partial_flag(self) -> None:
        cells = [_bench_entry("fib", "wasmgc", 1.5),
                 _bench_entry("tak", "wasmgc", 2.0)]
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_payload(
                tmp_path, "wasm.json", _canonical_wasm_payload(cells))
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-wasm-bench-json", str(bench),
                "--id", "s-wasm-paired",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]
                ["wasmgc_wasmtime47_warm_ratio"], 1.5)
            self.assertAlmostEqual(
                snap["cells"]["tak:default"]
                ["wasmgc_wasmtime47_warm_ratio"], 2.0)
            prov = snap.get("backend_provenance", {}).get(
                "wasmgc_wasmtime47", [])
            self.assertTrue(
                any(r.get("verdict") == "accept" for r in prov))

    def test_gate_accepts_valid_wasm_provenance(self) -> None:
        hashes = dash.canonical_source_hashes()
        provenance = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": {
                "fib:default": hashes["fib:default"],
                "tak:default": hashes["tak:default"],
            },
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        verdict, reason = dash.gate_nonjvm_bench_payload(
            {"provenance": provenance, "cells": []},
            ["fib:default", "tak:default"])
        self.assertEqual(verdict, "accept", msg=reason)

    def test_boundary_single_cell_single_seed_pair(self) -> None:
        # Boundary: a one-cell receipt with the smallest valid timing
        # still ingests (no minimum-cell or minimum-timing gate).
        cell = _paired_cell("fib:default", native_ms=0.001, ratio=0.5)
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), SUITE_ROOT, MANIFEST)
        self.assertIsNotNone(doc, msg=reason)
        assert doc is not None
        self.assertAlmostEqual(
            doc["cells"][0]["ratio_target_over_native"], 0.5)


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt / mismatch / fake-canary inputs refuse."""

    def test_corrupt_unknown_status_refused(self) -> None:
        cell = _paired_cell("fib:default")
        cell["status"] = "wasm-cheated-ok"
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), SUITE_ROOT, MANIFEST)
        self.assertIsNone(doc, msg="corrupt status must not ingest")
        self.assertIn("unknown status", reason)

    def test_mismatch_target_hash_refused(self) -> None:
        cell = _paired_cell("fib:default")
        cell["target_source_sha256"] = "0" * 64
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), SUITE_ROOT, MANIFEST)
        self.assertIsNone(doc, msg="mismatched hash must not ingest")
        self.assertIn("target_source_sha256", reason)

    def test_worker_cell_with_ratio_refused(self) -> None:
        # A ``wasm-invoke-ok`` worker leg has no argv/stdout
        # denominator: smuggling a ratio onto it must refuse, never
        # silently pair.
        observed = _sha256(SOURCES["fib:default"])
        cell = {
            "benchmark": "fib",
            "variant": "default",
            "tier": "tier1",
            "target": "wasmgc",
            "source": str(SOURCES["fib:default"]),
            "status": cmb.STATUS_WASM_INVOKE_OK,
            "wasm_invoke_ok": True,
            "same_source": True,
            "target_source_sha256": observed,
            "target_ms": 3.0,
            "ratio_target_over_native": 1.5,
        }
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), SUITE_ROOT, MANIFEST)
        self.assertIsNone(doc, msg="worker cell ratio must not ingest")
        self.assertIn("ratio_target_over_native", reason)

    def test_failed_canary_refused(self) -> None:
        cell = _paired_cell("fib:default")
        cell["seeded_canary_passed"] = False
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), SUITE_ROOT, MANIFEST)
        self.assertIsNone(doc, msg="failed canary must not ingest")
        self.assertIn("seeded_canary_passed", reason)

    def test_identical_canary_seeds_refused(self) -> None:
        cell = _paired_cell("fib:default")
        cell["seeded_canary_seeds"] = [7, 7]
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), SUITE_ROOT, MANIFEST)
        self.assertIsNone(doc, msg="identical seeds must not ingest")
        self.assertIn("two distinct seeds", reason)

    def test_fake_canary_constant_stdout_rejected(self) -> None:
        # The classic prebaked-stdout cheat: identical stdout on both
        # seeds (and a target/native mismatch) fails the canary.
        seed2 = cmb.canary_seed(1)
        passed, reason = cmb.verify_seeded_canary(
            {1: b"s 1\nchecksum 2\n", seed2: b"s 1\nchecksum 2\n"},
            {1: b"s 1\nchecksum 2\n", seed2: b"s 1\nchecksum 2\n"})
        self.assertFalse(passed, msg=reason)
        passed, reason = cmb.verify_seeded_canary(
            {1: b"native-a\n", seed2: b"native-b\n"},
            {1: b"target-a\n", seed2: b"target-b\n"})
        self.assertFalse(passed, msg=reason)

    def test_gate_refuses_tampered_wasm_hash(self) -> None:
        provenance = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": {"fib:default": "f" * 64},
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        verdict, reason = dash.gate_nonjvm_bench_payload(
            {"provenance": provenance, "cells": []}, ["fib:default"])
        self.assertEqual(verdict, "refuse", msg=reason)

    def test_wasm_partial_subset_rejected_without_flag(self) -> None:
        # Partial backend subsets need the explicit opt-in flag; without
        # it the ingest exits non-zero and writes no snapshot.
        cells = [_bench_entry("fib", "wasmgc", 1.5)]
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_payload(
                tmp_path, "wasm.json", _canonical_wasm_payload(cells))
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-wasm-bench-json", str(bench),
                "--id", "s-wasm-partial",
            ])
            self.assertEqual(rc, 2)
            if history_path.exists():
                ids = [s.get("id") for s in
                       dash.load_history(history_path)["snapshots"]]
                self.assertNotIn("s-wasm-partial", ids)

    def test_tampered_wasm_payload_refused_with_flag(self) -> None:
        # Even with the partial-cells opt-in, a tampered provenance
        # claim refuses fail-closed (exit 2, no snapshot).
        cells = [_bench_entry("fib", "wasmgc", 1.5)]
        payload = _canonical_wasm_payload(cells)
        payload["provenance"]["canonical_source_sha256"] = {
            "fib:default": "e" * 64}
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_payload(tmp_path, "wasm.json", payload)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-wasm-bench-json", str(bench),
                "--id", "s-wasm-tampered",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 2)
            if history_path.exists():
                ids = [s.get("id") for s in
                       dash.load_history(history_path)["snapshots"]]
                self.assertNotIn("s-wasm-tampered", ids)


if __name__ == "__main__":
    unittest.main()
