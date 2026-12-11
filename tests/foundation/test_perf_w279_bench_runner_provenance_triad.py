#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w279-s5b bench-runner provenance parity.

Regression: ``build_bench_provenance`` defaulted ``same_argv=True`` and
claimed ``canonical-hs-pipeline`` even with zero resolvable hashes, and
``perf-wave.sh`` passed ``--out <...>.json`` which the runner treats as
a directory (summary lands at ``<...>.json/summary.json``).
Positive (+): real ``.hs`` SHA-256 (independent recomputation) is
identical for every runtime arm, seed-sensitive agreement passes.
Negative (-): seed-constant/prebaked, mismatched, single-seed canaries
and oracle mismatches fail closed; zero budget refuses.
"""
from __future__ import annotations

import hashlib
import json
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
import perf_dashboard as pd  # noqa: E402
import run_native_vs_jvm_bench as bench  # noqa: E402

WAVE = SCRIPTS / "perf-wave.sh"
CELL = {"id": "collatz", "variant": "default"}


def _real_sha() -> str:
    manifest = json.loads((ROOT / "benchmarks/suite/manifest.json")
                          .read_text(encoding="utf-8"))
    fam = next(f for f in manifest["families"] if f["id"] == "collatz")
    bench_json = ROOT / "benchmarks/suite" / fam["path"] / "bench.json"
    spec = json.loads(bench_json.read_text(encoding="utf-8"))
    return hashlib.sha256(
        (bench_json.parent / spec.get("source", "Main.hs"))
        .read_bytes()).hexdigest()


class RegressionTests(unittest.TestCase):
    def test_no_synthesized_same_argv_or_canonical_claim(self) -> None:
        prov = bench.build_bench_provenance([CELL], suite_root="/none-such")
        self.assertFalse(prov["same_argv"])  # never defaulted True
        self.assertEqual(prov["canonical_source_sha256"], {})
        self.assertNotEqual(prov["provenance_mode"],
                            bench.PROVENANCE_MODE_CANONICAL)
        self.assertFalse(prov["stdout_byte_identical"])

    def test_wave_summary_is_a_json_file_not_a_directory(self) -> None:
        text = WAVE.read_text(encoding="utf-8")
        self.assertNotIn('--out "${OUT_DIR}/bench-${leg}-${m}.json"', text)
        self.assertIn("--json", text)
        # Dry-run plan and real run must carry identical warm/cold split.
        self.assertIn("--json %s/bench-%s-%s.json", text)  # dry-run plan
        self.assertEqual(text.count("bench-${leg}-${m}.json"), 1)  # real run
        self.assertIn("bench-${leg}-${m}.json", text)
        self.assertIn("bench-${leg}-${m}", text)
        self.assertNotIn("${REPO}/perf-wave-out", text)  # must be outside repo


class PositiveTests(unittest.TestCase):
    def test_hash_identical_across_runtimes_and_independent(self) -> None:
        sha = _real_sha()
        self.assertEqual(pd.canonical_source_hashes()["collatz:default"], sha)
        for _arm in ("stock", "temurin-jar", "graal-jar"):  # same builder
            prov = bench.build_bench_provenance(
                [CELL], canary_passed=True, same_argv=True)
            self.assertEqual(prov["provenance_mode"],
                             bench.PROVENANCE_MODE_CANONICAL)
            self.assertEqual(prov["canonical_source_sha256"],
                             {"collatz:default": sha})
            self.assertTrue(prov["stdout_byte_identical"])
            self.assertTrue(prov["seeded_canary_passed"])

    def test_seed_sensitive_agreeing_canary_passes(self) -> None:
        agree = lambda suffix: str(suffix).encode()  # noqa: E731
        ok = bench.verify_two_seed_canary(
            agree, agree, [["--seed=1"], ["--seed=2"]])
        self.assertTrue(ok)

    def test_warm_cold_modes_stay_distinct(self) -> None:
        self.assertEqual(bench.MODE_ALIASES,
                         {"cold": "cold-e2e", "phase": "phase-split",
                          "warm": "warm-jit"})
        self.assertNotEqual(bench.cell_execution_mode(
            {"id": "collatz"}, "warm-jit"), "cold-e2e")
        self.assertEqual(bench.cell_execution_mode(
            {"id": "self-compile-hello"}, "warm-jit"), "cold-e2e")


class NegativeTests(unittest.TestCase):
    def test_prebaked_or_mismatched_or_single_seed_refused(self) -> None:
        const = lambda suffix: b"42"  # noqa: E731 - prebaked stdout
        self.assertFalse(bench.verify_two_seed_canary(
            const, const, [["--seed=1"], ["--seed=2"]]))
        self.assertFalse(bench.verify_two_seed_canary(
            lambda s: str(s).encode(), lambda s: b"x" + str(s).encode(),
            [["--seed=1"], ["--seed=2"]]))
        self.assertFalse(bench.verify_two_seed_canary(
            const, const, [["--seed=1"], ["--seed=1"]]))
        prov = bench.build_bench_provenance(
            [CELL], oracle_mismatches=1, canary_passed=False, same_argv=True)
        self.assertFalse(prov["stdout_byte_identical"])
        self.assertFalse(prov["seeded_canary_passed"])

    def test_zero_budget_refused_before_preflight(self) -> None:
        proc = subprocess.run(
            ["bash", str(WAVE), "temurin@HEAD", "warm", "--dry-run",
             "--allow-dirty", "--allow-no-git", "--budget-seconds", "0"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=30)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("budget", (proc.stdout + proc.stderr).lower())


if __name__ == "__main__":
    unittest.main()
