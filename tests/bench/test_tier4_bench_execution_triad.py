# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Tier-4 cold-only single-shot cell execution.

Defect (jobs 0009/0032): `--tier all --mode warm` routed the Tier-4
compile families (compile-module-graph, self-compile-hello) through
``run_warm_cell``, which mandates the BenchmarkHarness ``--metrics-out``
protocol. Both families execute bare single-shot ``print`` programs
(the generated module-graph Main.hs, Hello.hs) that exit 0 but never
write the metrics file, so every warm-jit fork on BOTH arms was
ineligible and the cells summarized to
``unpaired: native side has <2 blocks``, ratio=None,
classification="unresolved" -- while harness-speaking
json-parse-render completed cleanly. The campaign now routes these
cold-only cells through cold-e2e even in warm campaigns
(``cell_execution_mode``) and records the honest cold-e2e per-cell
mode; Tier 1-3 cells are untouched.

Regression: a bare exit-0 program yields zero warm records with
metrics_ok=False; Tier-4 ids reroute to cold-e2e under warm-jit only.
Positive (+): the generated graph is a strict DAG with frozen sources,
cold Tier-4-style samples summarize to a real ratio, reuse prefers the
effective-mode entry (legacy warm zero-block entries still validate),
and Hello resolves to its same-source fixture.
Negative (-): unpaired sides stay unresolved (never fabricated),
unknown/legacy-nonzero reuse lookups fail closed, and seed-constant
outputs keep the canary False.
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
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
SUITE = ROOT / "benchmarks" / "suite"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

import run_native_vs_jvm_bench as bench_runner


def _tier4_cell(family: str, variant: str = "default") -> dict:
    return {"id": family, "variant": variant, "parameters": {}}


def _eligible_series(native_ns: list[float],
                     jvm_ns: list[float]) -> dict[str, list[dict]]:
    def forks(values: list[float]) -> list[dict]:
        return [
            {"fork": i, "value": v, "censored": False, "eligible": True,
             "loadavg_1m": None}
            for i, v in enumerate(values)
        ]
    return {"native": forks(native_ns), "temurin": forks(jvm_ns)}


def _cell_meta() -> dict:
    return {
        "input_manifest_sha256": "x",
        "artifact_packaging": "pruned",
        "compiler": "native-ghc",
        "jdk_version": "temurin",
        "platform": "test",
        "ncpu": 4,
    }


class Tier4WarmReproTests(unittest.TestCase):
    """Regression: bare single-shot programs cannot satisfy warm-jit."""

    def test_bare_exit_zero_program_yields_no_warm_records(self) -> None:
        # A bare program (like the generated module-graph Main or
        # Hello) exits 0 but never writes --metrics-out: zero records,
        # metrics invalid -- the exact remote failure signature.
        true_bin = shutil.which("true")
        if true_bin is None:
            self.skipTest("no exit-0 bare binary available")
        with tempfile.TemporaryDirectory(
                prefix="tier4-warm-repro-") as tmp:
            records, diagnostics = bench_runner.run_warm_cell(
                _tier4_cell("compile-module-graph"),
                runtime="native",
                program=Path(true_bin),
                java="java",
                warmup=1,
                iterations=2,
                seed_base=1,
                timeout_s=60.0,
                out_dir=Path(tmp),
                cell_label="repro",
                extra_args=["--modules=16", "--functions_per_module=32"],
            )
        self.assertEqual(records, [])
        self.assertFalse(diagnostics["metrics_ok"])
        self.assertEqual(diagnostics["exit_kind"], "exit")

    def test_execution_mode_reroutes_tier4_under_warm_only(self) -> None:
        for family in ("compile-module-graph", "self-compile-hello"):
            self.assertEqual(
                bench_runner.cell_execution_mode(
                    _tier4_cell(family), "warm-jit"),
                "cold-e2e",
                msg=f"{family} must execute cold-e2e in warm campaigns",
            )
            for campaign in ("cold-e2e", "phase-split"):
                self.assertEqual(
                    bench_runner.cell_execution_mode(
                        _tier4_cell(family), campaign),
                    campaign,
                    msg=f"{family} keeps {campaign} outside warm",
                )
        for family in ("fib", "json-parse-render", "wheel-sieve1"):
            self.assertEqual(
                bench_runner.cell_execution_mode(
                    _tier4_cell(family), "warm-jit"),
                "warm-jit",
                msg=f"Tier 1-3 cell {family} must stay warm-jit",
            )

    def test_warm_branch_never_taken_for_rerouted_cells(self) -> None:
        # The campaign loop branches on the EFFECTIVE mode: rerouted
        # Tier-4 cells take the cold path even when the campaign is
        # warm. (Static contract: exec_mode, not campaign mode, gates
        # the warm branch.)
        source = Path(bench_runner.__file__).read_text(encoding="utf-8")
        self.assertIn("if exec_mode == \"warm-jit\":", source)


class Tier4PositiveTests(unittest.TestCase):
    """Positive (+): valid Tier-4 inputs execute and summarize honestly."""

    def test_generated_graph_is_strict_dag(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="tier4-srcgen-") as tmp:
            build_dir = Path(tmp) / "build"
            build_dir.mkdir(parents=True)
            cell = {"id": "compile-module-graph", "variant": "default",
                    "parameters": {"modules": 4, "functions_per_module": 3}}
            main_hs = bench_runner.materialize_module_graph(
                cell, build_dir)
            self.assertTrue(main_hs.is_file())
            mods = sorted((build_dir / "srcgen").glob("Mod*.hs"))
            self.assertEqual(len(mods), 4)
            main_text = main_hs.read_text(encoding="utf-8")
            for m in range(4):
                self.assertIn(f"import qualified Mod{m} as M{m}",
                              main_text)
            for m, mod in enumerate(mods):
                text = mod.read_text(encoding="utf-8")
                for other in range(4):
                    if other == m - 1:
                        continue
                    self.assertNotIn(f"Mod{other}.f{other}_",
                                     text,
                                     msg=f"Mod{m} must reference only Mod{m-1}")

    def test_cold_tier4_samples_summarize_to_real_ratio(self) -> None:
        key = "compile-module-graph:default:cold-e2e:O1"
        cells = bench_runner.summarize_cells(
            {key: _eligible_series(
                [48_000_000.0, 52_000_000.0, 50_000_000.0],
                [5_800_000_000.0, 6_100_000_000.0, 5_900_000_000.0])},
            {key: _cell_meta()},
            threshold=0.05,
            jfr_threshold=1.0,
            runtimes=("temurin",),
        )
        self.assertEqual(len(cells), 1)
        cell = cells[0]
        self.assertEqual(cell["mode"], "cold-e2e")
        self.assertIsNotNone(cell["ratio"])
        self.assertGreater(cell["ratio"], 1.0)
        self.assertNotEqual(cell["classification"], "unresolved")
        self.assertGreaterEqual(cell["native_blocks"], 2)
        self.assertGreaterEqual(cell["jvm_blocks"], 2)

    def test_reuse_prefers_effective_mode_entry(self) -> None:
        reuse = {
            ("compile-module-graph", "default", "cold-e2e", "O1"): {
                "native_mean_ns": 50_000_000.0, "native_blocks": 3,
                "native_fork_ns": [48_000_000.0, 52_000_000.0,
                                   50_000_000.0],
                "native_geomean_ns": 50_000_000.0,
            },
            ("compile-module-graph", "default", "warm-jit", "O1"): {
                "native_mean_ns": None, "native_blocks": 0,
                "unpaired_zero_blocks": True,
            },
        }
        cell = _tier4_cell("compile-module-graph")
        picked = bench_runner.reuse_record_for(
            reuse, cell, "cold-e2e", "warm-jit", "O1")
        self.assertIsNotNone(picked)
        assert picked is not None
        self.assertEqual(picked["native_blocks"], 3)

    def test_legacy_warm_zero_block_entry_still_validates(self) -> None:
        # Established warm A/B flows recorded Tier-4 cells as zero-block
        # warm-jit entries: preflight/substitution must accept them
        # (substitution itself stays skipped by unpaired_zero_blocks).
        reuse = {
            ("self-compile-hello", "backend", "warm-jit", "O1"): {
                "native_mean_ns": None, "native_blocks": 0,
                "unpaired_zero_blocks": True,
            },
        }
        cell = {"id": "self-compile-hello", "variant": "backend",
                "parameters": {"opt": "O1"}}
        picked = bench_runner.reuse_record_for(
            reuse, cell, "cold-e2e", "warm-jit", "O1")
        self.assertIsNotNone(picked)
        assert picked is not None
        self.assertTrue(picked["unpaired_zero_blocks"])

    def test_hello_resolves_to_same_source_fixture(self) -> None:
        hello = SUITE / "tier4" / "self-compile-hello" / "Hello.hs"
        frozen = SUITE / "tier4" / "self-compile-hello" / "Hello.jstg.json"
        self.assertTrue(hello.is_file())
        self.assertTrue(frozen.is_file())
        descriptor = json.loads(
            (SUITE / "tier4" / "self-compile-hello" / "bench.json")
            .read_text(encoding="utf-8"))
        self.assertEqual(descriptor["source"], "Hello.hs")
        with tempfile.TemporaryDirectory(
                prefix="tier4-hello-src-") as tmp:
            source = bench_runner.resolve_cell_source(
                {"id": "self-compile-hello", "variant": "backend",
                 "path": "tier4/self-compile-hello"},
                Path(tmp))
        self.assertEqual(source, hello)

    def test_hello_live_native_oracle(self) -> None:
        ghc = shutil.which("ghc")
        if ghc is None:
            self.skipTest("live Hello leg needs ghc on PATH")
        with tempfile.TemporaryDirectory(
                prefix="tier4-hello-live-") as tmp:
            work = Path(tmp)
            exe = work / "hello-native"
            proc = subprocess.run(
                [ghc, "-O1",
                 str(SUITE / "tier4" / "self-compile-hello" / "Hello.hs"),
                 "-o", str(exe)],
                capture_output=True, timeout=300)
            self.assertEqual(
                proc.returncode, 0,
                msg=(proc.stderr or b"").decode("utf-8", "replace")[:500])
            rec = bench_runner.run_cold_fork(
                {"id": "self-compile-hello", "variant": "backend"},
                runtime="native", base_argv=[str(exe)], fork=0, seed=1,
                extra_args=[], timeout_s=120.0)
        self.assertEqual(rec["exit_code"], 0)
        self.assertEqual(rec["stdout"], b"Hello, benchmark!\n")


class Tier4RefusalTests(unittest.TestCase):
    """Negative (-): corrupt/mismatching Tier-4 inputs fail closed."""

    def test_unpaired_native_side_stays_unresolved(self) -> None:
        key = "self-compile-hello:backend:cold-e2e:O1"
        cells = bench_runner.summarize_cells(
            {key: _eligible_series([], [5_900_000_000.0, 6_000_000_000.0])},
            {key: _cell_meta()},
            threshold=0.05,
            jfr_threshold=1.0,
            runtimes=("temurin",),
        )
        self.assertEqual(len(cells), 1)
        self.assertIsNone(cells[0]["ratio"])
        self.assertEqual(cells[0]["classification"], "unresolved")
        self.assertIn("native side has <2 blocks",
                      cells[0].get("note", ""))

    def test_unknown_reuse_lookup_fails_closed(self) -> None:
        self.assertIsNone(bench_runner.reuse_record_for(
            {}, _tier4_cell("compile-module-graph"),
            "cold-e2e", "warm-jit", "O1"))

    def test_legacy_nonzero_entry_never_substituted(self) -> None:
        # A legacy campaign-mode entry WITHOUT the zero-block
        # accommodation flag must not serve a rerouted cell: only
        # genuine effective-mode entries (or legacy zero-block
        # markers) validate.
        reuse = {
            ("compile-module-graph", "default", "warm-jit", "O1"): {
                "native_mean_ns": 1.0, "native_blocks": 3,
            },
        }
        self.assertIsNone(bench_runner.reuse_record_for(
            reuse, _tier4_cell("compile-module-graph"),
            "cold-e2e", "warm-jit", "O1"))

    def test_seed_constant_outputs_keep_canary_false(self) -> None:
        # The generated graph Main bakes the seed at generation time:
        # identical stdout across seeds must keep the canary False
        # (never a fabricated pass).
        blob = b"123456\n"

        def run_both(_argv: list[str]) -> bytes | None:
            return blob

        self.assertFalse(
            bench_runner.verify_two_seed_canary(
                run_both, run_both, [["--seed=1"], ["--seed=2"]]))
        self.assertFalse(
            bench_runner.run_bench_two_seed_canary(
                [], {}, mode="cold-e2e", opt="O1", java="java",
                out=None))


if __name__ == "__main__":
    unittest.main()
