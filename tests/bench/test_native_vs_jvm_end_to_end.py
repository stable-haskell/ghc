# SPDX-License-Identifier: Apache-2.0
"""End-to-end smoke: campaign loop executes real programs (Section 12).

Runs run_native_vs_jvm_bench.py --only tail-sum and verifies real
execution (native GHC program runs, wall-clock samples recorded),
sample generation (schema-valid records with cell_key), and summary
computation (per-runtime statistics, no empty placeholder cells).
JVM runtimes without a JVM toolchain must record missing-prerequisite
for exactly the missing toolchain, never for the available native GHC.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts" / "run_native_vs_jvm_bench.py"


def campaign_mode(*extra: str) -> tuple[dict, list[dict], list[dict]]:
    out = Path(tempfile.mkdtemp(prefix="ghc-jvm-bench-e2e-"))
    cmd = [
        sys.executable, str(RUNNER),
        "--only", "tail-sum",
        "--forks", "2",
        "--warmup", "1",
        "--iterations", "2",
        "--out", str(out),
        *extra,
    ]
    proc = subprocess.run(cmd, capture_output=True, timeout=1200.0)
    assert proc.returncode == 0, (
        "campaign exits zero; "
        f"campaign failed ({proc.returncode}): "
        + proc.stderr.decode("utf-8", "replace")[-2000:]
    )
    summary = json.loads((out / "summary.json").read_text(encoding="utf-8"))
    samples = [
        json.loads(line) for line in
        (out / "samples.jsonl").read_text(encoding="utf-8").splitlines()
        if line.strip()
    ]
    compile_records = [s for s in samples if s.get("type") == "compile"]
    run_records = [s for s in samples if s.get("type") != "compile"]
    return summary, run_records, compile_records


class CampaignExecutionTests(unittest.TestCase):
    @unittest.skipUnless(shutil.which("ghc"), "native GHC required")
    def test_cold_campaign_executes_real_native_programs(self) -> None:
        summary, samples, _ = campaign_mode("--mode", "cold")
        native = [
            s for s in samples
            if s.get("runtime") == "native"
            and s.get("outcome", {}).get("kind") == "exit"
        ]
        self.assertGreater(
            len(native), 0, "native runtime produces real exit samples"
        )
        for sample in native:
            self.assertIsInstance(sample.get("wall_ns"), int)
            self.assertGreater(sample["wall_ns"], 0)
            self.assertTrue(sample.get("measurement_eligible"))
            self.assertIn("cell_key", sample)
            self.assertIsNotNone(sample.get("cell_key"))
        # JVM runtimes either execute via the full Java backend (when the
        # prebuilt toolchain is present) or report missing-prerequisite
        # for exactly the missing toolchain -- never a crash, and native
        # availability never depends on JVM toolchain presence.
        jvm_samples = [
            s for s in samples
            if s.get("runtime") in ("temurin", "graalvm")
        ]
        self.assertGreater(len(jvm_samples), 0, "JVM runtimes are covered")
        for sample in jvm_samples:
            self.assertIn(
                sample.get("outcome", {}).get("kind"),
                ("exit", "missing-prerequisite"),
            )
        jvm_exits = [
            s for s in jvm_samples
            if s.get("outcome", {}).get("kind") == "exit"
        ]
        jvm_missing = [
            s for s in jvm_samples
            if s.get("outcome", {}).get("kind") == "missing-prerequisite"
        ]
        self.assertTrue(
            jvm_exits or jvm_missing,
            "JVM runtimes either execute or report missing-prerequisite",
        )
        for sample in jvm_exits:
            self.assertIsInstance(sample.get("wall_ns"), int)
            self.assertGreater(sample["wall_ns"], 0)
            oracle = sample.get("oracle", {})
            self.assertIn("stdout_equal", oracle)
            self.assertIn("exit_equal", oracle)
            if sample.get("measurement_eligible"):
                self.assertTrue(oracle.get("stdout_equal"), sample)
                self.assertTrue(oracle.get("exit_equal"), sample)
            else:
                # A non-eligible exit must be an explicitly recorded
                # oracle mismatch, never an unchecked wrong-answer crash.
                self.assertFalse(
                    oracle.get("stdout_equal")
                    and oracle.get("exit_equal"),
                    f"non-eligible JVM exit without oracle verdict: {sample}",
                )
        self.assertFalse(
            [
                s for s in samples
                if s.get("runtime") == "native"
                and s.get("outcome", {}).get("kind")
                == "missing-prerequisite"
            ],
            "available native GHC must execute, not report missing",
        )

    @unittest.skipUnless(shutil.which("ghc"), "native GHC required")
    def test_summary_contains_computed_statistics(self) -> None:
        summary, _, _ = campaign_mode("--mode", "cold")
        cells = [
            c for c in summary.get("cells", [])
            if c.get("benchmark") == "tail-sum"
        ]
        self.assertGreater(len(cells), 0, "tail-sum summary cells exist")
        for cell in cells:
            self.assertIn("cell_key", cell)
            parts = cell["cell_key"].split(":")
            self.assertEqual(len(parts), 5, cell["cell_key"])
        native_cells = [c for c in cells if c.get("native_blocks", 0) > 0]
        self.assertGreater(
            len(native_cells), 0, "native blocks were really measured"
        )
        for cell in native_cells:
            self.assertIsNotNone(cell.get("native_mean_ns"))
            self.assertGreater(cell["native_mean_ns"], 0)

    @unittest.skipUnless(shutil.which("ghc"), "native GHC required")
    def test_warm_campaign_computes_iteration_statistics(self) -> None:
        summary, samples, _ = campaign_mode("--mode", "warm")
        native = [
            s for s in samples
            if s.get("runtime") == "native"
            and s.get("outcome", {}).get("kind") == "exit"
        ]
        self.assertGreater(
            len(native), 0, "warm native iterations produce samples"
        )
        seeds = {s.get("seed") for s in native}
        self.assertGreater(len(seeds), 1, "seeds vary across iterations")

    @unittest.skipUnless(shutil.which("ghc"), "native GHC required")
    def test_compare_matches_cells_by_cell_key(self) -> None:
        out = Path(tempfile.mkdtemp(prefix="ghc-jvm-bench-compare-"))
        cmd = [
            sys.executable, str(RUNNER),
            "--only", "tail-sum",
            "--forks", "2",
            "--out", str(out),
        ]
        first = subprocess.run(cmd, capture_output=True, timeout=1200.0)
        self.assertEqual(first.returncode, 0)
        baseline = out / "summary.json"
        out2 = Path(tempfile.mkdtemp(prefix="ghc-jvm-bench-compare2-"))
        cmd2 = [
            sys.executable, str(RUNNER),
            "--only", "tail-sum",
            "--forks", "2",
            "--compare", str(baseline),
            "--out", str(out2),
        ]
        second = subprocess.run(cmd2, capture_output=True, timeout=1200.0)
        self.assertEqual(second.returncode, 0)
        summary = json.loads((out2 / "summary.json").read_text(encoding="utf-8"))
        cells = [
            c for c in summary.get("cells", [])
            if c.get("benchmark") == "tail-sum"
        ]
        self.assertGreater(len(cells), 0)
        notes = [c.get("baseline_note", "") for c in cells]
        self.assertFalse(
            any("no baseline cell" in n for n in notes),
            f"cell_key matching must find baseline cells: {notes}",
        )


if __name__ == "__main__":
    unittest.main()
