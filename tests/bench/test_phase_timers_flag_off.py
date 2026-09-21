# SPDX-License-Identifier: Apache-2.0
"""Flag-off identity for bench.phase_timers (W0.10)."""
from __future__ import annotations

import os
import unittest

from bench.phase_timers import PHASES_ENV, PhaseTimer, phases_enabled


class PhaseTimersFlagOffTests(unittest.TestCase):
    def tearDown(self) -> None:
        os.environ.pop(PHASES_ENV, None)

    def test_default_env_is_off(self) -> None:
        os.environ.pop(PHASES_ENV, None)
        self.assertFalse(phases_enabled())
        self.assertFalse(phases_enabled({}))
        self.assertFalse(phases_enabled({PHASES_ENV: ""}))
        self.assertFalse(phases_enabled({PHASES_ENV: "0"}))
        self.assertFalse(phases_enabled({PHASES_ENV: "true"}))
        self.assertTrue(phases_enabled({PHASES_ENV: "1"}))

    def test_flag_off_records_nothing_and_preserves_result(self) -> None:
        os.environ.pop(PHASES_ENV, None)
        timer = PhaseTimer()
        self.assertFalse(timer.enabled)
        box = {"n": 0}

        def work() -> str:
            box["n"] += 1
            return "ok"

        with timer.phase("should_be_noop"):
            result = work()

        self.assertEqual(result, "ok")
        self.assertEqual(box["n"], 1)
        self.assertEqual(timer.samples, [])
        self.assertEqual(timer.raw_phases(), [])

    def test_flag_on_records_phases(self) -> None:
        os.environ[PHASES_ENV] = "1"
        timer = PhaseTimer()
        self.assertTrue(timer.enabled)
        with timer.phase("a"):
            pass
        with timer.phase("b"):
            pass
        raw = timer.raw_phases()
        self.assertEqual([p["name"] for p in raw], ["a", "b"])
        for p in raw:
            self.assertGreaterEqual(p["wall_ns"], 0)
            self.assertEqual(p["wall_ns"], p["end_ns"] - p["start_ns"])


if __name__ == "__main__":
    unittest.main()
