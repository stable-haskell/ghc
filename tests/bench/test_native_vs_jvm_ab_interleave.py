# SPDX-License-Identifier: Apache-2.0
"""ABBA fork interleaving, reexec flags, and host-noise telemetry (+/-).

Positive (+): ABBA execution order across runtimes per fork, byte-exact
oracle pairing when a JVM runtime runs before native on odd forks,
-Dghcjvm.reexec.xrs=true in both launch paths, noisy_host flagging.
Negative (-): oracle mismatch on an odd fork marks the JVM runtime
ineligible while native stays eligible with fork slots preserved;
missing host/load data degrades to None/False instead of crashing.
"""
from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import run_native_vs_jvm_bench as runner  # noqa: E402


class ReexecArgvTests(unittest.TestCase):
    def test_jvm_runtime_argv_uses_xrs_marker(self) -> None:
        for profile in ("native", "pure"):
            argv = runner.jvm_runtime_argv(
                "java", Path("/tmp/program.jar"), profile
            )
            self.assertIn("-Dghcjvm.reexec.xrs=true", argv)
            self.assertNotIn("-Dghcjvm.reexec.granted=1", argv)
            self.assertIn("-Xrs", argv)

    def test_jvm_runtime_argv_has_single_allow_user_ffi(self) -> None:
        native = runner.jvm_runtime_argv(
            "java", Path("/tmp/program.jar"), "native"
        )
        pure = runner.jvm_runtime_argv(
            "java", Path("/tmp/program.jar"), "pure"
        )
        self.assertEqual(
            [a for a in native if "allowUserFfi" in a],
            ["-Dghcjvm.allowUserFfi=true"],
        )
        self.assertEqual(
            [a for a in pure if "allowUserFfi" in a],
            ["-Dghcjvm.allowUserFfi=false"],
        )

    def test_jvm_runtime_argv_carries_campaign_flags(self) -> None:
        argv = runner.jvm_runtime_argv(
            "java", Path("/tmp/program.jar"), "native"
        )
        self.assertIn("--enable-native-access=ALL-UNNAMED", argv)
        self.assertIn("-XX:-DontCompileHugeMethods", argv)
        self.assertIn("-Xmx1g", argv)
        self.assertEqual(argv[-2:], ["-jar", "/tmp/program.jar"])

    def test_maybe_jfr_rerun_uses_in_process_argv(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            program = out / "program.jar"
            program.write_bytes(b"jar")
            cell_summary: dict = {
                "benchmark": "fib", "variant": "default",
            }
            captured: dict = {}

            def fake_run(argv, **kwargs):
                if argv[1] == "print":
                    return mock.Mock(
                        returncode=0,
                        stdout=json.dumps({"events": []}).encode(),
                        stderr=b"",
                    )
                captured["argv"] = list(argv)
                recording = out / "jfr" / "fib-default" / "recording.jfr"
                recording.parent.mkdir(parents=True, exist_ok=True)
                recording.write_bytes(b"jfr")
                return mock.Mock(returncode=0, stdout=b"", stderr=b"")

            with mock.patch.object(
                runner.shutil, "which", return_value="/usr/bin/jfr"
            ), mock.patch.object(
                runner, "_run_in_process_group", side_effect=fake_run
            ):
                runner.maybe_jfr_rerun(
                    cell_summary=cell_summary, program=program,
                    benchmark_argv=["--variant=default", "--seed=1"],
                    java="java", out_dir=out, jfr_threshold=5.0,
                    profile="native",
                )
            argv = captured["argv"]
            self.assertEqual(argv[0], "java")
            self.assertIn("-Xrs", argv)
            self.assertIn("-Dghcjvm.reexec.xrs=true", argv)
            self.assertNotIn("-Dghcjvm.reexec.granted=1", argv)
            self.assertIn("-Dghcjvm.profile=native", argv)
            self.assertIn("--enable-native-access=ALL-UNNAMED", argv)
            self.assertIn("-XX:-DontCompileHugeMethods", argv)
            self.assertIn("-Xmx1g", argv)
            sfr = next(
                a for a in argv if a.startswith("-XX:StartFlightRecording=")
            )
            self.assertLess(argv.index(sfr), argv.index("-jar"))
            self.assertEqual(
                argv[argv.index("-jar") + 1], str(program)
            )
            self.assertIn("jfr hot list written", cell_summary["jfr_note"])


class ForkOrderTests(unittest.TestCase):
    def test_even_fork_runs_forward(self) -> None:
        self.assertEqual(
            runner.fork_runtime_order(["native", "temurin"], 0),
            ["native", "temurin"],
        )

    def test_odd_fork_runs_reversed(self) -> None:
        self.assertEqual(
            runner.fork_runtime_order(["native", "temurin"], 1),
            ["temurin", "native"],
        )

    def test_three_runtime_abba(self) -> None:
        runtimes = ["native", "temurin", "graalvm"]
        self.assertEqual(
            runner.fork_runtime_order(runtimes, 2), runtimes
        )
        self.assertEqual(
            runner.fork_runtime_order(runtimes, 3),
            list(reversed(runtimes)),
        )

    def test_does_not_mutate_input(self) -> None:
        runtimes = ["native", "temurin"]
        runner.fork_runtime_order(runtimes, 1)
        self.assertEqual(runtimes, ["native", "temurin"])


class HostLoadavgTests(unittest.TestCase):
    def test_returns_float_or_none(self) -> None:
        load = runner.host_loadavg_1m()
        self.assertTrue(load is None or isinstance(load, float))

    def test_oserror_yields_none(self) -> None:
        with mock.patch.object(
            runner.os, "getloadavg", side_effect=OSError("nope")
        ):
            self.assertIsNone(runner.host_loadavg_1m())


def _fork_series(values: list, loads: list | None = None) -> list[dict]:
    series = []
    for fork, value in enumerate(values):
        entry: dict = {
            "fork": fork, "value": value, "censored": False,
            "eligible": value is not None,
        }
        if loads is not None:
            entry["loadavg_1m"] = loads[fork]
        series.append(entry)
    return series


class SummarizeNoiseTests(unittest.TestCase):
    def _cells(self, flat, meta):
        return runner.summarize_cells(
            flat, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",),
        )

    def test_noisy_host_when_load_exceeds_ncpu(self) -> None:
        flat = {"fib:default:warm-jit:O1": {
            "native": _fork_series([100.0, 110.0], [2.0, 9.5]),
            "temurin": _fork_series([200.0, 220.0], [2.0, 9.5]),
        }}
        (cell,) = self._cells(flat, {"fib:default:warm-jit:O1": {"ncpu": 4}})
        self.assertAlmostEqual(cell["max_loadavg_1m"], 9.5)
        self.assertTrue(cell["noisy_host"])

    def test_quiet_host_when_load_below_ncpu(self) -> None:
        flat = {"fib:default:warm-jit:O1": {
            "native": _fork_series([100.0, 110.0], [2.0, 9.5]),
            "temurin": _fork_series([200.0, 220.0], [2.0, 9.5]),
        }}
        (cell,) = self._cells(flat, {"fib:default:warm-jit:O1": {"ncpu": 64}})
        self.assertAlmostEqual(cell["max_loadavg_1m"], 9.5)
        self.assertFalse(cell["noisy_host"])

    def test_missing_loads_degrade_to_none_and_false(self) -> None:
        flat = {"fib:default:warm-jit:O1": {
            "native": _fork_series([100.0, 110.0]),
            "temurin": _fork_series([200.0, 220.0]),
        }}
        (cell,) = self._cells(flat, {"fib:default:warm-jit:O1": {"ncpu": 4}})
        self.assertIsNone(cell["max_loadavg_1m"])
        self.assertFalse(cell["noisy_host"])

    def test_missing_ncpu_never_noisy(self) -> None:
        flat = {"fib:default:warm-jit:O1": {
            "native": _fork_series([100.0, 110.0], [32.0, 64.0]),
            "temurin": _fork_series([200.0, 220.0], [32.0, 64.0]),
        }}
        (cell,) = self._cells(flat, {"fib:default:warm-jit:O1": {}})
        self.assertAlmostEqual(cell["max_loadavg_1m"], 64.0)
        self.assertFalse(cell["noisy_host"])

    def test_non_finite_loads_ignored(self) -> None:
        flat = {"fib:default:warm-jit:O1": {
            "native": _fork_series(
                [100.0, 110.0, 120.0], [float("inf"), float("nan"), 3.0]),
            "temurin": _fork_series(
                [200.0, 220.0, 240.0], [1.0, 2.0, 3.0]),
        }}
        (cell,) = self._cells(flat, {"fib:default:warm-jit:O1": {"ncpu": 2}})
        self.assertAlmostEqual(cell["max_loadavg_1m"], 3.0)
        self.assertTrue(cell["noisy_host"])

    def test_fork_slot_pairing_not_positional(self) -> None:
        # temurin fork 0 is ineligible (oracle mismatch); forks 1-2 pair
        # by slot, so the ratio must be exactly 1.0 (positional pairing
        # of native fork 0 with a JVM fork would skew it to ~10x).
        flat = {"fib:default:warm-jit:O1": {
            "native": _fork_series([100.0, 1000.0, 1000.0]),
            "temurin": [
                {"fork": 0, "value": None, "censored": False,
                 "eligible": False},
                {"fork": 1, "value": 1000.0, "censored": False,
                 "eligible": True},
                {"fork": 2, "value": 1000.0, "censored": False,
                 "eligible": True},
            ],
        }}
        (cell,) = self._cells(flat, {"fib:default:warm-jit:O1": {}})
        self.assertEqual(cell["blocks"], 2)
        self.assertAlmostEqual(cell["ratio"], 1.0)


def _run_campaign(mode: str, ensure, warm=None, cold=None):
    """Run main() for one fib cell with a mocked toolchain."""
    with tempfile.TemporaryDirectory() as tmp:
        out = Path(tmp) / "campaign-out"
        argv = [
            "--out", str(out), "--tier", "1", "--only", "fib",
            "--mode", mode, "--forks", "2", "--jvm", "temurin",
            "--seed", "0",
        ]
        patches = [
            mock.patch.object(
                runner, "ensure_supervisor_binary", return_value=None
            ),
            mock.patch.object(
                runner, "ensure_runtime_program", side_effect=ensure
            ),
        ]
        if warm is not None:
            patches.append(
                mock.patch.object(
                    runner, "run_warm_cell", side_effect=warm
                )
            )
        if cold is not None:
            patches.append(
                mock.patch.object(
                    runner, "run_cold_fork", side_effect=cold
                )
            )
        for patch in patches:
            patch.start()
        try:
            rc = runner.main(argv)
        finally:
            for patch in patches:
                patch.stop()
        assert rc == 0
        summary = json.loads((out / "summary.json").read_text())
        samples = [
            json.loads(line)
            for line in (out / "samples.jsonl").read_text().splitlines()
            if line.strip()
        ]
        return summary, samples


def _program_for(out_dir: str):
    def ensure(cell, **kwargs):
        runtime = kwargs["runtime"]
        program = Path(out_dir) / f"program-{runtime}"
        program.write_bytes(b"prog")
        builder = (
            "native-ghc" if runtime == "native" else "jvm-full-backend"
        )
        return program, builder, "ok", None
    return ensure


class AbbaWarmOrderTests(unittest.TestCase):
    def test_abba_execution_order_and_byte_exact_oracle(self) -> None:
        calls: list[tuple[str, int]] = []

        def fake_warm(cell, **kwargs):
            calls.append((kwargs["runtime"], kwargs["seed_base"]))
            records = [
                {"wall_ns": 120, "result": 7, "seed": 1},
                {"wall_ns": 140, "result": 7, "seed": 2},
            ]
            diagnostics = {
                "metrics_ok": True, "metrics_reason": "",
                "exit_kind": "exit", "user_cpu_ns": 10,
                "system_cpu_ns": 5, "peak_rss_bytes": 1024,
            }
            return records, diagnostics

        with tempfile.TemporaryDirectory() as tmp:
            summary, samples = _run_campaign(
                "warm", _program_for(tmp), warm=fake_warm
            )
            # Group executions by fork seed in first-appearance order:
            # even fork forward, odd fork reversed.
            by_seed: dict[int, list[str]] = {}
            for runtime, seed in calls:
                by_seed.setdefault(seed, []).append(runtime)
            self.assertEqual(len(by_seed), 2)
            ordered = list(by_seed.values())
            self.assertEqual(len(calls), 4)
            for runtimes in ordered:
                self.assertEqual(sorted(runtimes), ["native", "temurin"])
            self.assertEqual(
                sorted(ordered), [["native", "temurin"],
                                 ["temurin", "native"]]
            )
            # Byte-exact oracle on both forks: both blocks pair.
            temurin_cells = [
                c for c in summary["cells"] if c["runtime"] == "temurin"
            ]
            self.assertTrue(temurin_cells)
            for cell in temurin_cells:
                self.assertEqual(cell["blocks"], 2)
                self.assertEqual(cell["native_blocks"], 2)
                self.assertEqual(cell["jvm_blocks"], 2)
            # Host-noise and CPU telemetry flow into records/summary.
            warm_samples = [
                s for s in samples
                if s.get("mode") == "warm-jit" and s.get("wall_ns")
            ]
            self.assertTrue(warm_samples)
            for sample in warm_samples:
                self.assertIn("loadavg_1m", sample)
                self.assertIn("proc_user_cpu_ns", sample)
                self.assertIn("proc_system_cpu_ns", sample)
            env = summary["environment"]
            self.assertEqual(env["ncpu"], os.cpu_count())
            self.assertIn("max_loadavg_1m", env)
            self.assertIn("mean_loadavg_1m", env)
            for cell in summary["cells"]:
                self.assertIn("max_loadavg_1m", cell)
                self.assertIn("noisy_host", cell)

    def test_odd_fork_mismatch_marks_jvm_ineligible(self) -> None:
        seen_seeds: list[int] = []

        def fake_warm(cell, **kwargs):
            seed = kwargs["seed_base"]
            if seed not in seen_seeds:
                seen_seeds.append(seed)
            fork_index = seen_seeds.index(seed)
            if kwargs["runtime"] == "temurin" and fork_index == 1:
                records = [
                    {"wall_ns": 260, "result": 999, "seed": 1},
                    {"wall_ns": 280, "result": 999, "seed": 2},
                ]
            else:
                records = [
                    {"wall_ns": 120, "result": 7, "seed": 1},
                    {"wall_ns": 140, "result": 7, "seed": 2},
                ]
            diagnostics = {
                "metrics_ok": True, "metrics_reason": "",
                "exit_kind": "exit", "user_cpu_ns": 10,
                "system_cpu_ns": 5, "peak_rss_bytes": 1024,
            }
            return records, diagnostics

        with tempfile.TemporaryDirectory() as tmp:
            summary, _ = _run_campaign(
                "warm", _program_for(tmp), warm=fake_warm
            )
            temurin_cells = [
                c for c in summary["cells"] if c["runtime"] == "temurin"
            ]
            self.assertTrue(temurin_cells)
            for cell in temurin_cells:
                # Only the even fork pairs now.
                self.assertEqual(cell["blocks"], 1)
                self.assertEqual(cell["native_blocks"], 2)
                self.assertEqual(cell["classification"], "unresolved")
                self.assertIn("temurin", cell.get("note", ""))


class AbbaColdOrderTests(unittest.TestCase):
    def test_cold_abba_order_with_shared_fork_seeds(self) -> None:
        # Regression: one untimed page-cache priming run per binary/JAR
        # (Note [Cold-E2E Page-Cache & Geomean Consistency]) flows
        # through run_cold_fork as ("prime", fork=-1) before the timed
        # forks. The campaign must keep priming out of the timed fork
        # slots while timed forks keep ABBA order and shared seeds.
        calls: list[tuple[str, int, int]] = []

        def fake_cold(cell, **kwargs):
            calls.append(
                (kwargs["runtime"], kwargs["fork"], kwargs["seed"])
            )
            return {
                "wall_ns": 500, "user_cpu_ns": 1, "system_cpu_ns": 1,
                "peak_rss_bytes": 64, "outcome": "exit", "exit_code": 0,
                "censored": False,
                "stdout": f"out-fork-{kwargs['fork']}\n".encode(),
                "stderr": b"", "seed": kwargs["seed"],
                "fork": kwargs["fork"],
            }

        with tempfile.TemporaryDirectory() as tmp:
            summary, samples = _run_campaign(
                "cold", _program_for(tmp), cold=fake_cold
            )
            # Priming: one untimed run per runtime, fork -1, reserved
            # seed, strictly before every timed fork. The campaign
            # seed_base comes from calibration (fib: 20264), so the
            # expected prime seed is derived from the timed fork-0
            # seed, never hardcoded.
            prime_calls = [c for c in calls if c[1] == -1]
            timed_calls = [c for c in calls if c[1] >= 0]
            self.assertEqual(len(prime_calls), 2)
            timed_fork0_seeds = {s for (_, f, s) in timed_calls if f == 0}
            self.assertEqual(len(timed_fork0_seeds), 1)
            (fork0_seed,) = timed_fork0_seeds
            prime_seeds = {s for (_, _, s) in prime_calls}
            self.assertEqual(len(prime_seeds), 1)
            (prime_seed,) = prime_seeds
            self.assertEqual(
                prime_seed, runner.cold_prime_seed(fork0_seed - 1)
            )
            for runtime, fork, seed in prime_calls:
                self.assertEqual(runtime, "prime")
            first_timed = min(calls.index(c) for c in timed_calls)
            last_prime = max(calls.index(c) for c in prime_calls)
            self.assertLess(last_prime, first_timed)
            # Timed forks: ABBA order, slots preserved, shared seeds.
            by_fork: dict[int, list[str]] = {}
            seeds: dict[int, set[int]] = {}
            for runtime, fork, seed in timed_calls:
                by_fork.setdefault(fork, []).append(runtime)
                seeds.setdefault(fork, set()).add(seed)
            self.assertEqual(
                sorted(by_fork),
                [0, 1],
                f"fork slots must be preserved: {calls!r}",
            )
            self.assertEqual(by_fork[0], ["native", "temurin"])
            self.assertEqual(by_fork[1], ["temurin", "native"])
            # Both runtimes in a fork share the oracle seed.
            for fork, fork_seeds in seeds.items():
                self.assertEqual(len(fork_seeds), 1, f"fork {fork}")
            # Priming output is discarded: never recorded, never
            # oracle-gated — the timed cells still pair both blocks.
            temurin_cells = [
                c for c in summary["cells"] if c["runtime"] == "temurin"
            ]
            self.assertTrue(temurin_cells)
            for cell in temurin_cells:
                self.assertEqual(cell["blocks"], 2)
            cold_samples = [
                s for s in samples
                if s.get("mode") == "cold-e2e" and s.get("wall_ns")
            ]
            self.assertTrue(cold_samples)
            for sample in cold_samples:
                self.assertIn("loadavg_1m", sample)
                self.assertGreaterEqual(sample["fork"], 0)

    def test_cold_prime_seed_never_collides_with_timed_seeds(self) -> None:
        # Positive (+): the reserved priming seed is outside the timed
        # fork schedule for realistic fork counts and seed bases, so
        # priming output could never pollute the oracle reference even
        # if it were compared.
        for seed_base in (0, 1, 42, 1650119444, 2147483646):
            timed = {
                1 + ((seed_base + 104729 * fork) % 2147483646)
                for fork in range(64)
            }
            self.assertNotIn(
                runner.cold_prime_seed(seed_base), timed,
                f"seed_base {seed_base}",
            )

    def test_cold_priming_failure_still_runs_timed_forks(self) -> None:
        # Negative (-): a priming failure is swallowed and the timed
        # forks still surface real results with ABBA order intact.
        calls: list[tuple[str, int]] = []

        def fake_cold(cell, **kwargs):
            if kwargs["fork"] == -1:
                raise RuntimeError("page cache prime refused")
            calls.append((kwargs["runtime"], kwargs["fork"]))
            return {
                "wall_ns": 500, "user_cpu_ns": 1, "system_cpu_ns": 1,
                "peak_rss_bytes": 64, "outcome": "exit", "exit_code": 0,
                "censored": False,
                "stdout": f"out-fork-{kwargs['fork']}\n".encode(),
                "stderr": b"", "seed": kwargs["seed"],
                "fork": kwargs["fork"],
            }

        with tempfile.TemporaryDirectory() as tmp:
            summary, samples = _run_campaign(
                "cold", _program_for(tmp), cold=fake_cold
            )
            by_fork: dict[int, list[str]] = {}
            for runtime, fork in calls:
                by_fork.setdefault(fork, []).append(runtime)
            self.assertEqual(sorted(by_fork), [0, 1])
            self.assertEqual(by_fork[0], ["native", "temurin"])
            self.assertEqual(by_fork[1], ["temurin", "native"])
            temurin_cells = [
                c for c in summary["cells"] if c["runtime"] == "temurin"
            ]
            self.assertTrue(temurin_cells)
            for cell in temurin_cells:
                self.assertEqual(cell["blocks"], 2)


if __name__ == "__main__":
    unittest.main()
