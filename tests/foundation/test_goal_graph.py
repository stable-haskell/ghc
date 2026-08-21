#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
STATE = ROOT / "state/goal-state.json"
GOAL_0001 = ROOT / "goals/0001-architecture-falsification-spikes.md"


class GoalGraphTests(unittest.TestCase):
    def test_0020_is_inserted_without_renumbering_0000_0019(self) -> None:
        state = json.loads(STATE.read_text(encoding="utf-8"))
        ids = [g["id"] for g in state["goals"]]
        self.assertEqual(ids, [f"{i:04d}" for i in range(21)])
        g0 = next(g for g in state["goals"] if g["id"] == "0000")
        g1 = next(g for g in state["goals"] if g["id"] == "0001")
        g20 = next(g for g in state["goals"] if g["id"] == "0020")
        self.assertEqual(g0["status"], "complete")
        self.assertEqual(g1["status"], "blocked")
        self.assertEqual(g1["depends_on"], ["0000", "0020"])
        self.assertEqual(g20["status"], "active")
        self.assertEqual(g20["depends_on"], ["0000"])
        self.assertEqual(state["active_goal"], "0020")
        self.assertTrue((ROOT / g20["goal_file"]).is_file())
        self.assertTrue((ROOT / g20["prompt_file"]).is_file())

    def test_0001_acceptance_criteria_not_weakened(self) -> None:
        text = GOAL_0001.read_text(encoding="utf-8")
        self.assertIn("Cyclic key↔value and chained ephemeron cases", text)
        self.assertIn("Do not waive a failed criterion merely to continue the roadmap.", text)
        self.assertNotIn("timing_dependent_programs", text)

    def test_0020_review_146_reserved_at_45(self) -> None:
        goal = (ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md").read_text(
            encoding="utf-8"
        )
        self.assertIn("review-146", goal)
        self.assertIn("50-commit gate (reserved at 45)", goal)
        self.assertIn("Feature wiring of the live wrap helper", goal)
        status = (ROOT / "scripts/review_status.py").read_text(encoding="utf-8")
        self.assertIn("reserved: review-146", status)


if __name__ == "__main__":
    unittest.main()
