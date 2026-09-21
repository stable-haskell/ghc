# SPDX-License-Identifier: Apache-2.0
"""Smoke: flag-off harness runs do not change BenchProbe functional output."""
from __future__ import annotations

import os
import tempfile
import unittest
from pathlib import Path

from bench.harness import compile_probe, measure_startup, run_probe
from bench.phase_timers import PHASES_ENV
from bench.samples import validate_sample


class HarnessFlagOffSmokeTests(unittest.TestCase):
    def tearDown(self) -> None:
        os.environ.pop(PHASES_ENV, None)

    def test_probe_stdout_stable_with_phases_off(self) -> None:
        os.environ.pop(PHASES_ENV, None)
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-bench-probe-") as tmp:
            class_dir = Path(tmp)
            compile_probe(class_dir)
            a = run_probe(class_dir, "startup")
            b = run_probe(class_dir, "startup")
        self.assertEqual(a["exit_code"], 0)
        self.assertEqual(b["exit_code"], 0)
        self.assertEqual(a["stdout"], b["stdout"])
        self.assertEqual(a["stdout"].strip(), '{"probe":"startup","ok":true}')

    def test_measure_startup_flag_off_has_empty_phases(self) -> None:
        os.environ.pop(PHASES_ENV, None)
        sample = measure_startup(reps=2)
        self.assertEqual(validate_sample(sample), [])
        self.assertFalse(sample["phases_enabled"])
        self.assertEqual(sample["raw"]["phases"], [])
        self.assertEqual(sample["raw"]["exit_codes"], [0, 0])
        self.assertEqual(
            sample["raw"]["stdout_text"],
            ['{"probe":"startup","ok":true}\n'] * 2,
        )


if __name__ == "__main__":
    unittest.main()
