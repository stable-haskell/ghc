# SPDX-License-Identifier: Apache-2.0
"""JFR attribution: self vs inclusive samples, populated summaries."""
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
    jfr_sample_attribution,
    parse_jfr_hot_methods,
    write_hot_lists,
)

import run_native_vs_jvm_bench as runner  # noqa: E402


def frame(cls: str, method: str) -> dict:
    return {
        "method": {
            "class": cls, "name": method, "descriptor": "()V",
        },
        "compilation": "c2",
    }


SAMPLE_JSON = {
    "events": [
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [frame("A", "hot"), frame("B", "caller")]}},
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [frame("A", "hot"), frame("C", "other")]}},
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [frame("B", "caller"), frame("A", "hot")]}},
        {"type": "jdk.Compilation",
         "method": {"class": "A", "name": "hot", "descriptor": "()V"},
         "compilePhase": "emit"},
        {"type": "jdk.GarbageCollection",
         "collector": "G1", "duration": 12.5},
    ]
}


class AttributionTests(unittest.TestCase):
    def test_self_counts_top_frame_only(self) -> None:
        self_counts, inclusive_counts, total = jfr_sample_attribution(
            SAMPLE_JSON
        )
        self.assertEqual(total, 3)
        hot_key = ("A", "hot", "()V", "c2")
        self.assertEqual(self_counts[hot_key], 2)
        # Inclusive counts every distinct method per sample stack.
        self.assertEqual(inclusive_counts[hot_key], 3)
        self.assertEqual(
            inclusive_counts[("B", "caller", "()V", "c2")], 2
        )

    def test_hot_methods_rank_by_self_samples(self) -> None:
        hot = parse_jfr_hot_methods(SAMPLE_JSON)
        self.assertEqual(hot[0].class_name, "A")
        self.assertEqual(hot[0].method, "hot")
        self.assertEqual(hot[0].samples, 2)


class SummaryTests(unittest.TestCase):
    def test_summaries_are_populated_never_empty(self) -> None:
        hot = parse_jfr_hot_methods(SAMPLE_JSON)
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            paths = write_hot_lists(
                out, hot, total_samples=3, jfr_json=SAMPLE_JSON
            )
            with paths["hot-methods.csv"].open(encoding="utf-8") as fh:
                rows = list(csv.DictReader(fh))
            self.assertIn("self_samples", rows[0])
            self.assertIn("inclusive_samples", rows[0])
            by_method = {r["method"]: r for r in rows}
            self.assertEqual(by_method["hot"]["self_samples"], "2")
            self.assertEqual(by_method["hot"]["inclusive_samples"], "3")
            comp = json.loads(
                paths["compilation-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(comp["events"], 1)
            self.assertNotEqual(comp, {})
            alloc = json.loads(
                paths["allocation-summary.json"].read_text(encoding="utf-8"))
            self.assertIn("allocated_bytes", alloc)
            gc = json.loads(
                paths["gc-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(gc["events"], 1)
            self.assertAlmostEqual(gc["total_pause_ms"], 12.5)


def nested_frame(cls: str, method: str, compiled: str = "JIT compiled") -> dict:
    return {
        "method": {
            "type": {"name": cls}, "name": method, "descriptor": "()V",
        },
        "type": compiled,
    }


JDK25_JSON = {
    "recording": {
        "events": [
            {"type": "jdk.ExecutionSample",
             "values": {"stackTrace": {"frames": [
                 nested_frame("ghcjvm/rts/Fiber", "reserve"),
                 nested_frame("ghcjvm/rts/Scheduler", "run"),
             ]}}},
            {"type": "jdk.ExecutionSample",
             "values": {"stackTrace": {"frames": [
                 nested_frame("ghcjvm/rts/Fiber", "reserve"),
                 nested_frame("ghcjvm/rts/Other", "idle"),
             ]}}},
            {"type": "jdk.ExecutionSample",
             "values": {"stackTrace": {"frames": [
                 nested_frame("ghcjvm/rts/Scheduler", "run"),
                 nested_frame("ghcjvm/rts/Fiber", "reserve"),
             ]}}},
            {"type": "jdk.Compilation",
             "values": {
                 "method": {
                     "type": {"name": "ghcjvm/rts/Fiber"},
                     "name": "reserve", "descriptor": "(II)Z",
                 },
                 "compilePhase": "c2",
             }},
            {"type": "jdk.ObjectAllocationSample",
             "values": {
                 "objectClass": {"name": "byte[]"},
                 "allocationSize": 2048,
             }},
            {"type": "jdk.GarbageCollection",
             "values": {"collector": "G1", "duration": "PT0.0125S"}},
        ]
    }
}


class Jdk25NestedTests(unittest.TestCase):
    def test_nested_attribution_counts_top_frame(self) -> None:
        self_counts, inclusive_counts, total = jfr_sample_attribution(
            JDK25_JSON
        )
        self.assertEqual(total, 3)
        fiber = ("ghcjvm/rts/Fiber", "reserve", "()V", "JIT compiled")
        self.assertEqual(self_counts[fiber], 2)
        self.assertEqual(inclusive_counts[fiber], 3)

    def test_nested_hot_methods_rank_and_compiled_state(self) -> None:
        hot = parse_jfr_hot_methods(JDK25_JSON)
        self.assertEqual(hot[0].class_name, "ghcjvm/rts/Fiber")
        self.assertEqual(hot[0].method, "reserve")
        self.assertEqual(hot[0].samples, 2)
        self.assertEqual(hot[0].compiled_state, "JIT compiled")

    def test_nested_summaries_extract_values_fields(self) -> None:
        hot = parse_jfr_hot_methods(JDK25_JSON)
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            paths = write_hot_lists(
                out, hot, total_samples=3, jfr_json=JDK25_JSON
            )
            comp = json.loads(
                paths["compilation-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(comp["events"], 1)
            self.assertIn("ghcjvm/rts/Fiber.reserve(II)Z", comp["methods"])
            alloc = json.loads(
                paths["allocation-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(alloc["events"], 1)
            self.assertEqual(alloc["allocated_bytes"], 2048)
            self.assertEqual(alloc["classes"]["byte[]"]["bytes"], 2048)
            gc = json.loads(
                paths["gc-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(gc["events"], 1)
            self.assertAlmostEqual(gc["total_pause_ms"], 12.5)
            self.assertAlmostEqual(gc["collectors"]["G1"]["pause_ms"], 12.5)

    def test_nested_native_sample_counts_as_sample(self) -> None:
        payload = {"recording": {"events": [
            {"type": "jdk.NativeMethodSample",
             "values": {"stackTrace": {"frames": [
                 nested_frame("A", "hot", "interpreted")]}}},
        ]}}
        _, _, total = jfr_sample_attribution(payload)
        self.assertEqual(total, 1)


class MalformedPayloadTests(unittest.TestCase):
    def test_empty_and_malformed_payloads_yield_zero_counts(self) -> None:
        for payload in (
            {},
            {"events": "nope"},
            {"events": [None, 42, "x"]},
            {"recording": {"events": "nope"}},
            {"recording": None},
            None,
        ):
            self_counts, inclusive_counts, total = jfr_sample_attribution(
                payload  # type: ignore[arg-type]
            )
            self.assertEqual(total, 0)
            self.assertEqual(self_counts, {})
            self.assertEqual(inclusive_counts, {})
            self.assertEqual(parse_jfr_hot_methods(payload), [])  # type: ignore[arg-type]

    def test_summaries_survive_malformed_payloads(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            for payload in ({}, {"events": "nope"}, None):
                paths = write_hot_lists(
                    out, [], total_samples=None, jfr_json=payload
                )
                comp = json.loads(
                    paths["compilation-summary.json"].read_text(
                        encoding="utf-8"))
                self.assertEqual(comp["events"], 0)
                gc = json.loads(
                    paths["gc-summary.json"].read_text(encoding="utf-8"))
                self.assertEqual(gc["events"], 0)
                self.assertEqual(gc["total_pause_ms"], 0.0)

    def test_non_dict_frames_and_stacks_are_skipped(self) -> None:
        payload = {"events": [
            {"type": "jdk.ExecutionSample", "stackTrace": None},
            {"type": "jdk.ExecutionSample",
             "stackTrace": {"frames": [None, "x"]}},
            {"type": "jdk.ExecutionSample"},
        ]}
        _, _, total = jfr_sample_attribution(payload)
        self.assertEqual(total, 0)


class LegacyRegressionTests(unittest.TestCase):
    def test_legacy_flat_format_unchanged(self) -> None:
        self_counts, inclusive_counts, total = jfr_sample_attribution(
            SAMPLE_JSON
        )
        self.assertEqual(total, 3)
        self.assertEqual(self_counts[("A", "hot", "()V", "c2")], 2)
        self.assertEqual(inclusive_counts[("A", "hot", "()V", "c2")], 3)
        hot = parse_jfr_hot_methods(SAMPLE_JSON)
        self.assertEqual(hot[0].class_name, "A")
        self.assertEqual(hot[0].compiled_state, "c2")

    def test_legacy_numeric_gc_duration_stays_milliseconds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            paths = write_hot_lists(
                Path(tmp), parse_jfr_hot_methods(SAMPLE_JSON),
                total_samples=3, jfr_json=SAMPLE_JSON,
            )
            gc = json.loads(
                paths["gc-summary.json"].read_text(encoding="utf-8"))
            self.assertAlmostEqual(gc["total_pause_ms"], 12.5)

    def test_missing_type_defaults_to_execution_sample(self) -> None:
        payload = {"events": [
            {"stackTrace": {"frames": [frame("A", "hot")]}},
        ]}
        _, _, total = jfr_sample_attribution(payload)
        self.assertEqual(total, 1)


class MaybeJfrRerunTests(unittest.TestCase):
    """The JFR diagnostic rerun preserves the Reexec bypass contract.

    It launches via ``subprocess`` directly (never ``jvm_sandbox.launch``,
    so no ``{work}`` substitution), hence pins an explicit resolved
    private ``-Djava.io.tmpdir`` plus the JIT/CPU ergonomics.
    """

    def _run_rerun(self, out_dir: Path) -> tuple[dict, list[str]]:
        program = out_dir / "program.jar"
        program.write_bytes(b"fake-jar")
        recording = (
            out_dir / "jfr" / "fib-default" / "recording.jfr"
        )
        recording.parent.mkdir(parents=True, exist_ok=True)
        recording.write_bytes(b"fake-recording")
        cell_summary: dict = {"benchmark": "fib", "variant": "default"}
        launched: dict[str, list[str]] = {}

        def fake_run(argv: list[str], **kwargs) -> mock.Mock:
            if argv and argv[0] == "jfr":
                return mock.Mock(
                    returncode=0,
                    stdout=json.dumps({"events": []}).encode("utf-8"),
                )
            launched["argv"] = list(argv)
            return mock.Mock(returncode=0, stdout=b"", stderr=b"")

        with (
            mock.patch.object(runner.shutil, "which", return_value="/usr/bin/jfr"),
            mock.patch.object(runner, "_run_in_process_group", side_effect=fake_run),
        ):
            runner.maybe_jfr_rerun(
                cell_summary=cell_summary, program=program,
                benchmark_argv=["--variant=default"],
                java="java", out_dir=out_dir,
                jfr_threshold=10.0, profile="native",
            )
        return cell_summary, launched["argv"]

    def test_jfr_rerun_pins_private_tmpdir_and_ergonomics(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out_dir = Path(tmp)
            cell_summary, argv = self._run_rerun(out_dir)
            self.assertEqual(
                cell_summary["jfr_note"], "jfr hot list written (0 methods)"
            )
            tmp_flags = [
                a for a in argv if a.startswith("-Djava.io.tmpdir=")
            ]
            self.assertEqual(len(tmp_flags), 1)
            claimed = Path(tmp_flags[0].split("=", 1)[1])
            self.assertNotIn("{work}", " ".join(argv))
            self.assertEqual(claimed, claimed.resolve())
            self.assertTrue(claimed.is_dir())
            self.assertEqual(os.stat(claimed).st_mode & 0o777, 0o700)
            jar_at = argv.index("-jar")
            self.assertLess(argv.index(tmp_flags[0]), jar_at)
            self.assertIn("-XX:-DontCompileHugeMethods", argv[:jar_at])
            self.assertIn("-XX:ActiveProcessorCount=4", argv[:jar_at])


if __name__ == "__main__":
    unittest.main()
