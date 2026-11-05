# SPDX-License-Identifier: Apache-2.0
"""Protocol tests: units, oracle gate, metrics, phases, MXBeans, baselines."""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

HARNESS = Path(__file__).resolve().parents[2] / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

from protocol import (  # noqa: E402
    aggregate_phase_images,
    check_baseline_compatible,
    check_metrics_file,
    check_oracle,
    exclusive_from_nested,
    mxbean_or_none,
    new_sample,
    ns_from_sec_nsec,
    ns_to_ms,
    parse_startup_trace,
    validate_sample,
)


class NanosecondConversionTests(unittest.TestCase):
    def test_sec_nsec_to_ns(self) -> None:
        self.assertEqual(ns_from_sec_nsec(1, 500_000_000), 1_500_000_000)
        self.assertEqual(ns_from_sec_nsec(0, 0), 0)

    def test_ns_to_ms(self) -> None:
        self.assertAlmostEqual(ns_to_ms(1_500_000), 1.5)


class OracleGateTests(unittest.TestCase):
    def test_matching_output_is_eligible(self) -> None:
        oracle = check_oracle(b"1 2\nchecksum 3\n", 0, b"1 2\nchecksum 3\n", 0)
        self.assertTrue(oracle.stdout_equal)
        self.assertTrue(oracle.exit_equal)
        self.assertTrue(oracle.measurement_eligible)

    def test_stdout_mismatch_rejects(self) -> None:
        oracle = check_oracle(b"native\n", 0, b"jvm \n", 0)
        self.assertFalse(oracle.stdout_equal)
        self.assertFalse(oracle.measurement_eligible)

    def test_no_whitespace_normalization(self) -> None:
        oracle = check_oracle(b"a\n", 0, b"a", 0)
        self.assertFalse(oracle.stdout_equal)

    def test_exit_mismatch_rejects(self) -> None:
        oracle = check_oracle(b"same\n", 0, b"same\n", 1)
        self.assertFalse(oracle.exit_equal)
        self.assertFalse(oracle.measurement_eligible)

    def test_eligible_sample_validates(self) -> None:
        oracle = check_oracle(b"out\n", 0, b"out\n", 0)
        sample = new_sample(
            benchmark="tail-sum", variant="int64", mode="warm-jit",
            runtime="temurin-c2", block=0, fork=0,
            input_manifest_sha256="abc", artifact_sha256="def",
            wall_ns=100, outcome_kind="exit", oracle=oracle,
        )
        self.assertEqual(validate_sample(sample), [])

    def test_eligible_despite_mismatch_is_rejected(self) -> None:
        oracle = check_oracle(b"a\n", 0, b"b\n", 0)
        sample = new_sample(
            benchmark="tail-sum", variant="int64", mode="warm-jit",
            runtime="temurin-c2", block=0, fork=0,
            input_manifest_sha256="abc", artifact_sha256="def",
            wall_ns=100, outcome_kind="exit", oracle=oracle,
        )
        sample["measurement_eligible"] = True
        errors = validate_sample(sample)
        self.assertTrue(any("measurement_eligible" in e for e in errors))


class MetricsFileTests(unittest.TestCase):
    def test_missing_metrics_detected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            check = check_metrics_file(Path(tmp) / "absent.json", 15)
            self.assertFalse(check.ok)
            self.assertIn("missing", check.reason)

    def test_truncated_metrics_detected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "metrics.json"
            path.write_text(
                "benchmark tail-sum\nsample 0 seed=1 result=2 wall_ns=3\n",
                encoding="utf-8",
            )
            check = check_metrics_file(path, 15)
            self.assertFalse(check.ok)
            self.assertIn("1/15", check.reason)

    def test_complete_metrics_accepted(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "metrics.json"
            path.write_text(
                "".join(
                    f"sample {i} seed={i} result={i} wall_ns=10\n" for i in range(5)
                ),
                encoding="utf-8",
            )
            check = check_metrics_file(path, 5)
            self.assertTrue(check.ok)
            self.assertEqual(check.samples, 5)


class PhaseAccountingTests(unittest.TestCase):
    def test_nested_phases_do_not_double_count(self) -> None:
        spans = [
            ("reachability_linking", 0, 100, ["generated_class_load_init"]),
            ("generated_class_load_init", 10, 60, []),
            ("jar_read", 100, 130, []),
        ]
        exclusive = exclusive_from_nested(spans)
        self.assertEqual(exclusive["generated_class_load_init"], 50)
        self.assertEqual(exclusive["reachability_linking"], 50)
        self.assertEqual(exclusive["jar_read"], 30)

    def test_bad_nesting_rejected(self) -> None:
        spans = [
            ("reachability_linking", 0, 100, ["generated_class_load_init"]),
            ("generated_class_load_init", 50, 160, []),
        ]
        with self.assertRaises(ValueError):
            exclusive_from_nested(spans)

    def test_negative_duration_rejected(self) -> None:
        with self.assertRaises(ValueError):
            exclusive_from_nested([("jar_read", 50, 20, [])])

    def test_reexec_images_summed_not_double_nested(self) -> None:
        records = [
            {
                "image_id": "first",
                "event": "before_exec",
                "t_vm_boot_upper_bound_ns": 60_000_000,
                "phases": [
                    {"name": "jar_read", "inclusive_ns": 30, "exclusive_ns": 30},
                    {"name": "metadata_parse", "inclusive_ns": 10, "exclusive_ns": 10},
                    {"name": "reachability_linking", "inclusive_ns": 100, "exclusive_ns": 50},
                    {"name": "generated_class_load_init", "inclusive_ns": 50, "exclusive_ns": 50},
                ],
            },
            {
                "image_id": "final",
                "event": "image_exit",
                "t_vm_boot_upper_bound_ns": 21_000_000,
                "phases": [
                    {"name": "jar_read", "inclusive_ns": 20, "exclusive_ns": 20},
                    {"name": "metadata_parse", "inclusive_ns": 5, "exclusive_ns": 5},
                    {"name": "reachability_linking", "inclusive_ns": 80, "exclusive_ns": 40},
                    {"name": "generated_class_load_init", "inclusive_ns": 40, "exclusive_ns": 40},
                ],
            },
        ]
        totals = aggregate_phase_images(records)
        self.assertEqual(totals["images"], 2)
        # Exclusive intervals summed across images: 30+10+50+50 + 20+5+40+40.
        self.assertEqual(totals["t_jar_read_and_link"], 245)
        self.assertEqual(totals["generated_class_load_init"], 90)
        self.assertEqual(totals["t_vm_boot_upper_bound_ns"], 81_000_000)
        self.assertIsNone(totals["t_vm_boot_ns"])

    def test_missing_trace_is_not_zero_cost(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            records = parse_startup_trace(Path(tmp) / "absent.jsonl")
            self.assertEqual(records, [])

    def test_malformed_trace_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "startup.jsonl"
            path.write_text('{"ok": true}\nnot json\n', encoding="utf-8")
            with self.assertRaises(ValueError):
                parse_startup_trace(path)


class MxBeanTests(unittest.TestCase):
    def test_unsupported_values_are_null_never_zero(self) -> None:
        self.assertIsNone(mxbean_or_none(None))
        self.assertIsNone(mxbean_or_none(-1))
        self.assertIsNone(mxbean_or_none("unsupported"))

    def test_supported_values_pass_through(self) -> None:
        self.assertEqual(mxbean_or_none(12345), 12345)
        self.assertEqual(mxbean_or_none(0), 0)


class BaselineCompatibilityTests(unittest.TestCase):
    def candidate(self) -> dict:
        return {
            "benchmark": "tail-sum",
            "variant": "int64",
            "mode": "warm-jit",
            "runtime": "temurin-c2",
            "opt_level": "O1",
            "input_manifest_sha256": "aaa",
            "artifact_packaging": "pruned",
        }

    def test_identical_config_is_compatible(self) -> None:
        self.assertEqual(check_baseline_compatible(self.candidate(), self.candidate()), [])

    def test_each_key_rejects(self) -> None:
        for key in (
            "benchmark", "variant", "mode", "runtime", "opt_level",
            "input_manifest_sha256", "artifact_packaging",
        ):
            with self.subTest(key=key):
                other = self.candidate()
                other[key] = "DIFFERENT"
                problems = check_baseline_compatible(self.candidate(), other)
                self.assertTrue(any(key in p for p in problems))


if __name__ == "__main__":
    unittest.main()
