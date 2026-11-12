# SPDX-License-Identifier: Apache-2.0
"""Perf Wave 8 diagnostics: phase-separated JFR and hotlist repair (+/-).

Positive (+): multi-state aggregation keeps dominant compiled_state,
inclusive keyed by method identity with recursive dedup; compilation
tier/OSR/failure/deopt extraction on flat and JDK25 nested schemas;
diagnostic rerun forwards exact workload args/seed with private tmpdir.
Negative (-): malformed payloads never raise; stale extra values replaced;
explicit --seed in argv wins; long kernels never scale; skips stay clean.
"""
from __future__ import annotations

import csv
import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

HARNESS = Path(__file__).resolve().parents[2] / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

from jfr_hotlist import (  # noqa: E402
    jfr_launch_argv,
    parse_jfr_hot_methods,
    write_hot_lists,
)

import run_native_vs_jvm_bench as runner  # noqa: E402


def flat_frame(cls: str, method: str, compiled: str = "c2",
               desc: str = "()V") -> dict:
    return {
        "method": {"class": cls, "name": method, "descriptor": desc},
        "compilation": compiled,
    }


def nested_frame(cls: str, method: str, compiled: str = "JIT compiled",
                 desc: str = "()V") -> dict:
    return {
        "method": {
            "type": {"name": cls}, "name": method, "descriptor": desc,
        },
        "type": compiled,
    }


def flat_event(frame: dict, others: list[dict] | None = None) -> dict:
    frames = [frame] + list(others or [])
    return {"type": "jdk.ExecutionSample",
            "stackTrace": {"frames": frames}}


def nested_event(frame: dict, others: list[dict] | None = None) -> dict:
    frames = [frame] + list(others or [])
    return {"type": "jdk.ExecutionSample",
            "values": {"stackTrace": {"frames": frames}}}


def read_csv_rows(path: Path) -> list[dict]:
    with path.open(encoding="utf-8") as fh:
        return list(csv.DictReader(fh))


class MultiStateAggregationTests(unittest.TestCase):
    """Bug: 1 Interpreted warmup + 132 JIT samples must not stay Interpreted."""

    def _mixed_payload(self) -> dict:
        events = [
            flat_event(flat_frame("ghcjvm/rts/Dispatcher", "runInner",
                                  "Interpreted")),
        ]
        for _ in range(132):
            events.append(
                flat_event(flat_frame("ghcjvm/rts/Dispatcher", "runInner",
                                      "JIT compiled")))
        return {"events": events}

    def test_dominant_state_and_inclusive_guarantee(self) -> None:
        payload = self._mixed_payload()
        hot = parse_jfr_hot_methods(payload)
        self.assertEqual(len(hot), 1)
        self.assertEqual(hot[0].class_name, "ghcjvm/rts/Dispatcher")
        self.assertEqual(hot[0].method, "runInner")
        self.assertEqual(hot[0].samples, 133)
        # Regression: the first-seen Interpreted state must not stick.
        self.assertEqual(hot[0].compiled_state, "JIT compiled")
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            paths = write_hot_lists(
                out, hot, total_samples=None, jfr_json=payload
            )
            rows = read_csv_rows(paths["hot-methods.csv"])
            self.assertEqual(len(rows), 1)
            self.assertEqual(rows[0]["self_samples"], "133")
            self.assertEqual(rows[0]["compiled_state"], "JIT compiled")
            self.assertGreaterEqual(
                int(rows[0]["inclusive_samples"]), 133
            )

    def test_recursive_frames_count_once(self) -> None:
        top = flat_frame("A", "recur", "JIT compiled")
        inner = flat_frame("A", "recur", "JIT compiled")
        caller = flat_frame("B", "drive", "JIT compiled")
        payload = {"events": [flat_event(top, [inner, caller])]}
        hot = parse_jfr_hot_methods(payload)
        by_name = {h.method: h for h in hot}
        self.assertEqual(by_name["recur"].samples, 1)
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            paths = write_hot_lists(
                out, hot, total_samples=None, jfr_json=payload
            )
            rows = {r["method"]: r
                    for r in read_csv_rows(paths["hot-methods.csv"])}
            self.assertEqual(rows["recur"]["inclusive_samples"], "1")

    def test_recursive_across_states_counts_once(self) -> None:
        # Same method twice in one stack with different states: the
        # method-identity view must still count the stack once.
        top = flat_frame("A", "recur", "Interpreted")
        inner = flat_frame("A", "recur", "JIT compiled")
        payload = {"events": [flat_event(top, [inner])]}
        hot = parse_jfr_hot_methods(payload)
        self.assertEqual(sum(h.samples for h in hot), 1)
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            paths = write_hot_lists(
                out, hot, total_samples=None, jfr_json=payload
            )
            rows = read_csv_rows(paths["hot-methods.csv"])
            for row in rows:
                self.assertGreaterEqual(
                    int(row["inclusive_samples"]),
                    int(row["self_samples"]),
                )

    def test_tie_breaks_toward_higher_tier(self) -> None:
        events = (
            [flat_event(flat_frame("A", "m", "Interpreted"))
             for _ in range(5)]
            + [flat_event(flat_frame("A", "m", "JIT compiled"))
               for _ in range(5)]
        )
        hot = parse_jfr_hot_methods({"events": events})
        self.assertEqual(hot[0].samples, 10)
        self.assertEqual(hot[0].compiled_state, "JIT compiled")

    def test_tier_order_c1_below_c2(self) -> None:
        events = (
            [flat_event(flat_frame("A", "m", "c1")) for _ in range(3)]
            + [flat_event(flat_frame("A", "m", "c2")) for _ in range(3)]
        )
        hot = parse_jfr_hot_methods({"events": events})
        self.assertEqual(hot[0].compiled_state, "c2")

    def test_nested_mixed_states_agree(self) -> None:
        events = (
            [nested_event(nested_frame("K", "k", "Interpreted"))]
            + [nested_event(nested_frame("K", "k", "JIT compiled"))
               for _ in range(4)]
        )
        payload = {"recording": {"events": events}}
        hot = parse_jfr_hot_methods(payload)
        self.assertEqual(hot[0].samples, 5)
        self.assertEqual(hot[0].compiled_state, "JIT compiled")
        with tempfile.TemporaryDirectory() as tmp:
            paths = write_hot_lists(
                Path(tmp), hot, total_samples=None, jfr_json=payload
            )
            rows = read_csv_rows(paths["hot-methods.csv"])
            self.assertGreaterEqual(
                int(rows[0]["inclusive_samples"]),
                int(rows[0]["self_samples"]),
            )


class CompilationSummaryEnrichmentTests(unittest.TestCase):
    def _flat_payload(self) -> dict:
        return {"events": [
            {"type": "jdk.Compilation",
             "method": {"class": "A", "name": "hot",
                        "descriptor": "()V"},
             "compilePhase": "c2", "compiler": "c2",
             "compileLevel": 4, "isOsr": True},
            {"type": "jdk.CompilationFailure",
             "method": {"class": "A", "name": "bail",
                        "descriptor": "()V"},
             "reason": "too big"},
            {"type": "jdk.Deoptimization",
             "method": {"class": "A", "name": "hot",
                        "descriptor": "()V"},
             "reason": "unstable_if"},
        ]}

    def _nested_payload(self) -> dict:
        return {"recording": {"events": [
            {"type": "jdk.Compilation",
             "values": {
                 "method": {"type": {"name": "ghcjvm/rts/Fiber"},
                            "name": "reserve",
                            "descriptor": "(II)Z"},
                 "compilePhase": "c2", "compiler": "c2",
                 "compileLevel": 4, "isOsr": True}},
            {"type": "jdk.CompilationFailure",
             "values": {
                 "method": {"type": {"name": "ghcjvm/rts/Fiber"},
                            "name": "bail", "descriptor": "()V"}}},
            {"type": "jdk.Deoptimization",
             "values": {
                 "method": {"type": {"name": "ghcjvm/rts/Fiber"},
                            "name": "reserve",
                            "descriptor": "(II)Z"},
                 "reason": "unstable_if"}},
        ]}}

    def _check_enriched(self, payload: dict, hot_key: str) -> dict:
        hot = parse_jfr_hot_methods(
            {"events": [e for e in payload.get("events", [])
                        if isinstance(e, dict)]} if "events" in payload
            else payload
        )
        with tempfile.TemporaryDirectory() as tmp:
            paths = write_hot_lists(
                Path(tmp), hot, total_samples=None, jfr_json=payload
            )
            comp = json.loads(
                paths["compilation-summary.json"].read_text(
                    encoding="utf-8"))
        # Backward-compatible keys keep their exact meaning.
        self.assertEqual(comp["events"], 1)
        self.assertEqual(comp["compilations"], 1)
        self.assertIn(hot_key, comp["methods"])
        self.assertEqual(comp["deoptimizations"], 1)
        # Enrichment.
        self.assertEqual(comp["failures"], 1)
        self.assertIn(hot_key, comp["deoptimization_methods"])
        self.assertEqual(comp["osr_compilations"], 1)
        self.assertEqual(comp["compilers"].get("c2"), 1)
        self.assertEqual(comp["levels"].get("4"), 1)
        entry = comp["methods"][hot_key]
        self.assertEqual(entry["samples"], 1)
        self.assertIn("c2", entry["compile_phases"])
        self.assertEqual(entry["compilers"].get("c2"), 1)
        self.assertEqual(entry["levels"].get("4"), 1)
        self.assertEqual(entry["osr"], 1)
        return comp

    def test_flat_tier_osr_failure_deopt(self) -> None:
        comp = self._check_enriched(self._flat_payload(), "A.hot()V")
        self.assertIn("A.bail()V", comp["failure_methods"])
        self.assertIn("A.hot()V", comp["deoptimization_methods"])
        self.assertEqual(
            comp["deoptimization_reasons"].get("unstable_if"), 1
        )

    def test_nested_jdk25_values_shape(self) -> None:
        payload = self._nested_payload()
        with tempfile.TemporaryDirectory() as tmp:
            paths = write_hot_lists(
                Path(tmp), parse_jfr_hot_methods(payload),
                total_samples=None, jfr_json=payload,
            )
            comp = json.loads(
                paths["compilation-summary.json"].read_text(
                    encoding="utf-8"))
        key = "ghcjvm/rts/Fiber.reserve(II)Z"
        self.assertEqual(comp["events"], 1)
        self.assertEqual(comp["compilations"], 1)
        self.assertIn(key, comp["methods"])
        self.assertEqual(comp["failures"], 1)
        self.assertEqual(comp["osr_compilations"], 1)
        self.assertEqual(comp["compilers"].get("c2"), 1)
        self.assertEqual(comp["levels"].get("4"), 1)
        self.assertIn(key, comp["deoptimization_methods"])

    def test_legacy_shape_stays_compatible(self) -> None:
        payload = {"events": [
            {"type": "jdk.Compilation",
             "method": {"class": "A", "name": "hot",
                        "descriptor": "()V"},
             "compilePhase": "emit"},
        ]}
        with tempfile.TemporaryDirectory() as tmp:
            paths = write_hot_lists(
                Path(tmp), parse_jfr_hot_methods(payload),
                total_samples=None, jfr_json=payload,
            )
            comp = json.loads(
                paths["compilation-summary.json"].read_text(
                    encoding="utf-8"))
        self.assertEqual(comp["events"], 1)
        self.assertEqual(comp["compilations"], 1)
        self.assertIn("A.hot()V", comp["methods"])
        self.assertEqual(comp["deoptimizations"], 0)
        self.assertEqual(comp["failures"], 0)

    def test_malformed_compilation_payload_never_raises(self) -> None:
        for payload in (None, {}, {"events": "nope"},
                        {"events": [None, 42, "x"]},
                        {"recording": {"events": "nope"}}):
            with tempfile.TemporaryDirectory() as tmp:
                paths = write_hot_lists(
                    Path(tmp), [], total_samples=None,
                    jfr_json=payload,  # type: ignore[arg-type]
                )
                comp = json.loads(
                    paths["compilation-summary.json"].read_text(
                        encoding="utf-8"))
                self.assertEqual(comp["events"], 0)
                self.assertEqual(comp["deoptimizations"], 0)
                self.assertEqual(comp["failures"], 0)


class JfrLaunchDelayTests(unittest.TestCase):
    def test_delay_flag_opt_in_only(self) -> None:
        base = jfr_launch_argv(
            java="java", settings=Path("/tmp/bench.jfc"),
            recording_path=Path("/tmp/r.jfr"))
        self.assertEqual(len(base), 2)
        self.assertNotIn("delay=", base[1])
        delayed = jfr_launch_argv(
            java="java", settings=Path("/tmp/bench.jfc"),
            recording_path=Path("/tmp/r.jfr"), delay_s=1.5)
        self.assertIn("delay=1.500s", delayed[1])
        self.assertIn("dumponexit=true", delayed[1])


def _run_rerun(*, out_dir: Path, cell_summary: dict,
               benchmark_argv: list[str], payload: dict,
               returncode: int = 0, **kwargs) -> tuple[dict, list[list[str]]]:
    """Run maybe_jfr_rerun with mocked toolchain; return note + launches."""
    program = out_dir / "program.jar"
    program.write_bytes(b"fake-jar")
    launches: list[list[str]] = []

    def fake_run(argv: list[str], **_kw) -> mock.Mock:
        if argv and argv[0] == "jfr":
            return mock.Mock(
                returncode=0,
                stdout=json.dumps(payload).encode("utf-8"),
            )
        launches.append(list(argv))
        recording = (
            out_dir / "jfr"
            / f"{cell_summary['benchmark']}-{cell_summary['variant']}"
            / "recording.jfr"
        )
        recording.parent.mkdir(parents=True, exist_ok=True)
        recording.write_bytes(b"fake-recording")
        return mock.Mock(returncode=returncode, stdout=b"",
                         stderr=b"")

    with (
        mock.patch.object(runner.shutil, "which",
                          return_value="/usr/bin/jfr"),
        mock.patch.object(runner.subprocess, "run",
                          side_effect=fake_run),
    ):
        runner.maybe_jfr_rerun(
            cell_summary=cell_summary, program=program,
            benchmark_argv=benchmark_argv, java="java",
            out_dir=out_dir, jfr_threshold=10.0,
            profile="native", **kwargs,
        )
    return cell_summary, launches


def _sample_payload() -> dict:
    return {"events": [
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [
             flat_frame("ghcjvm/rts/Dispatcher", "runInner",
                        "JIT compiled")]}},
    ]}


class RerunFidelityTests(unittest.TestCase):
    def test_forwards_extra_args_and_seed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = {"benchmark": "fib", "variant": "default"}
            _, launches = _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default", "--warmup=5",
                                "--iterations=15"],
                payload=_sample_payload(),
                extra_args=["--n=100", "--mode=fast"], seed=42,
            )
            self.assertEqual(len(launches), 1)
            argv = launches[0]
            jar_at = argv.index("-jar")
            workload = argv[jar_at + 2:]
            self.assertIn("--n=100", workload)
            self.assertIn("--mode=fast", workload)
            self.assertIn("--seed=42", workload)
            self.assertIn("--variant=default", workload)
            self.assertIn("--warmup=5", workload)
            self.assertIn("--iterations=15", workload)

    def test_explicit_seed_in_argv_wins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = {"benchmark": "fib", "variant": "default"}
            _, launches = _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default", "--seed=7"],
                payload=_sample_payload(),
                extra_args=["--n=100"], seed=42,
            )
            argv = launches[0]
            seeds = [a for a in argv if a.startswith("--seed=")]
            self.assertEqual(seeds, ["--seed=7"])

    def test_stale_extra_value_replaced(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = {"benchmark": "fib", "variant": "default"}
            _, launches = _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default", "--n=1"],
                payload=_sample_payload(),
                extra_args=["--n=200"],
            )
            argv = launches[0]
            self.assertIn("--n=200", argv)
            self.assertNotIn("--n=1", argv)

    def test_private_tmpdir_0700_and_reexec_marker(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = {"benchmark": "fib", "variant": "default"}
            _, launches = _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default"],
                payload=_sample_payload(),
            )
            argv = launches[0]
            self.assertIn("-Dghcjvm.reexec.xrs=true", argv)
            self.assertIn("-Xrs", argv)
            self.assertNotIn("{work}", " ".join(argv))
            tmp_flags = [a for a in argv
                         if a.startswith("-Djava.io.tmpdir=")]
            self.assertEqual(len(tmp_flags), 1)
            claimed = Path(tmp_flags[0].split("=", 1)[1])
            self.assertEqual(claimed, claimed.resolve())
            self.assertTrue(claimed.is_dir())
            self.assertEqual(os.stat(claimed).st_mode & 0o777, 0o700)
            jar_at = argv.index("-jar")
            self.assertLess(argv.index(tmp_flags[0]), jar_at)
            self.assertIn("-XX:-DontCompileHugeMethods", argv[:jar_at])
            self.assertIn("-XX:ActiveProcessorCount=4", argv[:jar_at])

    def test_all_diagnostic_files_produced_cleanly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "fib", "variant": "default"}
            _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default", "--warmup=5",
                                "--iterations=15"],
                payload=_sample_payload(),
                extra_args=["--n=100"], seed=42,
            )
            slug = out / "jfr" / "fib-default"
            for name in ("recording.jfr", "hot-methods.csv",
                         "guest-hot-methods.csv",
                         "allocation-summary.json", "gc-summary.json",
                         "compilation-summary.json", "jfr-meta.json"):
                self.assertTrue((slug / name).is_file(), name)
            self.assertIn("hot list written", cell["jfr_note"])
            meta = json.loads(
                (slug / "jfr-meta.json").read_text(encoding="utf-8"))
            self.assertEqual(meta["benchmark"], "fib")
            self.assertIn("--seed=42", meta["argv"])
            self.assertIn("--n=100", meta["argv"])
            self.assertEqual(meta["warmup_iterations"]["requested"], 5)
            self.assertEqual(
                meta["measured_iterations"]["requested"], 15)

    def test_meta_records_estimated_windows(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "fib", "variant": "default",
                          # 2ms per iteration: measured 15*2ms = 30ms.
                          "jvm_mean_ns": 2_000_000.0}
            _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default", "--warmup=5",
                                "--iterations=15"],
                payload=_sample_payload(),
            )
            meta = json.loads(
                (out / "jfr" / "fib-default" / "jfr-meta.json")
                .read_text(encoding="utf-8"))
            self.assertEqual(
                meta["estimated_warmup_wall_ns"], 5 * 2_000_000)
            # Short kernel: iterations scale, so the measured window is
            # the scaled budget, not the requested 30ms.
            self.assertEqual(meta["measured_iterations"]["scaled"], True)
            self.assertGreater(
                meta["estimated_measured_wall_ns"], 30_000_000)

    def test_short_kernel_scales_iterations_only_diagnostically(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "bignum-arith-show",
                          "variant": "default",
                          "jvm_mean_ns": 1_000_000.0}
            wanted = ["--variant=default", "--warmup=5",
                      "--iterations=15"]
            _, launches = _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=list(wanted),
                payload=_sample_payload(),
            )
            argv = launches[0]
            iters = [a for a in argv if a.startswith("--iterations=")]
            self.assertEqual(len(iters), 1)
            # 1ms * 15 = 15ms < 250ms budget -> 250 iterations.
            self.assertEqual(iters, ["--iterations=250"])
            # The caller's list is never mutated: ABBA timing is untouched.
            self.assertEqual(wanted[2], "--iterations=15")
            meta = json.loads(
                (out / "jfr" / "bignum-arith-show-default"
                 / "jfr-meta.json").read_text(encoding="utf-8"))
            self.assertTrue(
                meta["measured_iterations"]["scaled"])
            self.assertEqual(
                meta["measured_iterations"]["requested"], 15)
            self.assertEqual(
                meta["measured_iterations"]["effective"], 250)

    def test_long_kernel_never_scales(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "fib", "variant": "default",
                          "jvm_mean_ns": 50_000_000.0}
            _, launches = _run_rerun(
                out_dir=out, cell_summary=cell,
                benchmark_argv=["--variant=default", "--warmup=5",
                                "--iterations=15"],
                payload=_sample_payload(),
            )
            argv = launches[0]
            self.assertIn("--iterations=15", argv)
            meta = json.loads(
                (out / "jfr" / "fib-default" / "jfr-meta.json")
                .read_text(encoding="utf-8"))
            self.assertFalse(meta["measured_iterations"]["scaled"])
            self.assertEqual(
                meta["measured_iterations"]["effective"], 15)

    def test_delayed_steady_state_with_safe_fallback(self) -> None:
        # Warmup 30 * 50ms = 1.5s >= 1s threshold -> delay=, but the
        # delayed recording is empty so the rerun falls back undelayed.
        empty: dict = {"events": []}
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "fib", "variant": "default",
                          "jvm_mean_ns": 50_000_000.0}
            program = out / "program.jar"
            program.write_bytes(b"fake-jar")
            launches: list[list[str]] = []
            calls = {"n": 0}

            def fake_run(argv: list[str], **_kw) -> mock.Mock:
                if argv and argv[0] == "jfr":
                    calls["n"] += 1
                    if calls["n"] == 1:
                        return mock.Mock(
                            returncode=0,
                            stdout=json.dumps(empty).encode("utf-8"))
                    return mock.Mock(
                        returncode=0,
                        stdout=json.dumps(
                            _sample_payload()).encode("utf-8"))
                launches.append(list(argv))
                recording = (
                    out / "jfr" / "fib-default" / "recording.jfr"
                )
                recording.parent.mkdir(parents=True, exist_ok=True)
                recording.write_bytes(b"fake-recording")
                return mock.Mock(returncode=0, stdout=b"",
                                 stderr=b"")

            with (
                mock.patch.object(runner.shutil, "which",
                                  return_value="/usr/bin/jfr"),
                mock.patch.object(runner.subprocess, "run",
                                  side_effect=fake_run),
            ):
                runner.maybe_jfr_rerun(
                    cell_summary=cell, program=program,
                    benchmark_argv=["--variant=default", "--warmup=30",
                                    "--iterations=15"],
                    java="java", out_dir=out, jfr_threshold=10.0,
                    profile="native",
                )
            self.assertEqual(len(launches), 2)
            first_sfr = next(
                a for a in launches[0]
                if a.startswith("-XX:StartFlightRecording="))
            second_sfr = next(
                a for a in launches[1]
                if a.startswith("-XX:StartFlightRecording="))
            self.assertIn("delay=", first_sfr)
            self.assertNotIn("delay=", second_sfr)
            meta = json.loads(
                (out / "jfr" / "fib-default" / "jfr-meta.json")
                .read_text(encoding="utf-8"))
            self.assertTrue(meta["jfr_delay_fallback"])
            self.assertIn("hot list written", cell["jfr_note"])

    def test_guest_view_filters_startup_noise(self) -> None:
        payload = {"events": [
            {"type": "jdk.ExecutionSample",
             "stackTrace": {"frames": [
                 flat_frame("jdk.internal.loader.ClassLoaders",
                            "load", "Interpreted"),
                 flat_frame("ghcjvm/rts/Dispatcher", "runInner",
                            "JIT compiled")]}},
            {"type": "jdk.ExecutionSample",
             "stackTrace": {"frames": [
                 flat_frame("java.util.zip.Inflater", "inflate",
                            "Interpreted"),
                 flat_frame("ghcjvm/rts/Dispatcher", "runInner",
                            "JIT compiled")]}},
            {"type": "jdk.ExecutionSample",
             "stackTrace": {"frames": [
                 flat_frame("ghcjvm/rts/Dispatcher", "runInner",
                            "JIT compiled")]}},
        ]}
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "ffi-downcall-upcall",
                          "variant": "default"}
            _run_rerun(out_dir=out, cell_summary=cell,
                       benchmark_argv=["--variant=default"],
                       payload=payload)
            slug = out / "jfr" / "ffi-downcall-upcall-default"
            full = read_csv_rows(slug / "hot-methods.csv")
            guest = read_csv_rows(slug / "guest-hot-methods.csv")
            full_classes = {r["class"] for r in full}
            self.assertIn("jdk.internal.loader.ClassLoaders",
                          full_classes)
            self.assertIn("java.util.zip.Inflater", full_classes)
            guest_classes = {r["class"] for r in guest}
            self.assertNotIn("jdk.internal.loader.ClassLoaders",
                             guest_classes)
            self.assertNotIn("java.util.zip.Inflater", guest_classes)
            self.assertIn("ghcjvm/rts/Dispatcher", guest_classes)

    def test_skipped_cells_stay_clean(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "fib", "variant": "default"}
            runner.maybe_jfr_rerun(
                cell_summary=cell, program=None,
                benchmark_argv=["--variant=default"], java="java",
                out_dir=out, jfr_threshold=10.0, profile="native",
            )
            self.assertEqual(
                cell["jfr_note"],
                "jfr skipped: no JVM program artifact")
            cell2: dict = {"benchmark": "fib", "variant": "default"}
            runner.maybe_jfr_rerun(
                cell_summary=cell2,
                program=out / "program.txt",
                benchmark_argv=["--variant=default"], java="java",
                out_dir=out, jfr_threshold=10.0, profile="native",
            )
            self.assertEqual(
                cell2["jfr_note"],
                "jfr skipped: no JVM program artifact")

    def test_failed_rerun_still_writes_meta(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell: dict = {"benchmark": "fib", "variant": "default"}
            _run_rerun(out_dir=out, cell_summary=cell,
                       benchmark_argv=["--variant=default"],
                       payload=_sample_payload(), returncode=1)
            self.assertEqual(cell["jfr_note"], "jfr rerun failed")
            self.assertTrue(
                (out / "jfr" / "fib-default" / "jfr-meta.json")
                .is_file())


if __name__ == "__main__":
    unittest.main()
