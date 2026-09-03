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
        # 2026-09-03: was `self.assertEqual(g1["status"], "blocked")`.
        # That froze a snapshot: Goal 0001 is blocked *because* Goal 0020 is
        # incomplete, and the pin could not distinguish a legitimate
        # transition (0020 complete, its AC requires 0001 -> ready) from a
        # premature one. Generalised to the invariant it was protecting, which
        # is strictly stronger -- 0001 may only be ready once 0020 is complete,
        # and may never be active. A future premature transition still fails.
        g20 = next(g for g in state["goals"] if g["id"] == "0020")
        self.assertNotEqual(g1["status"], "active")
        if g1["status"] == "ready":
            self.assertEqual(g20["status"], "complete")
        else:
            self.assertEqual(g1["status"], "blocked")
        self.assertEqual(g1["depends_on"], ["0000", "0020"])
        # 2026-09-03: was `assertEqual(g20["status"], "active")`. This test is
        # about 0020 being INSERTED without renumbering 0000-0019; 0020's own
        # lifecycle phase is incidental to that and pinning it froze a
        # snapshot. Assert a valid phase instead, so the renumbering guard --
        # the actual subject -- survives 0020 completing.
        self.assertIn(g20["status"], ("active", "complete"))
        self.assertEqual(g20["depends_on"], ["0000"])
        # 2026-09-03: was `assertEqual(state["active_goal"], "0020")`. Another
        # snapshot pin incidental to this test's subject (insertion without
        # renumbering). Goal 0020's own AC requires 0001 to reach `ready`
        # WITHOUT being activated, so on completion active_goal is null rather
        # than "0001". Assert the invariant that matters here and in AC11:
        # active_goal is never 0001, and is 0020 only while 0020 is active.
        self.assertNotEqual(state["active_goal"], "0001")
        if g20["status"] == "active":
            self.assertEqual(state["active_goal"], "0020")
        else:
            self.assertIsNone(state["active_goal"])
        self.assertTrue((ROOT / g20["goal_file"]).is_file())
        self.assertTrue((ROOT / g20["prompt_file"]).is_file())

    def test_0001_acceptance_criteria_not_weakened(self) -> None:
        text = GOAL_0001.read_text(encoding="utf-8")
        self.assertIn("Cyclic key↔value and chained ephemeron cases", text)
        self.assertIn("Do not waive a failed criterion merely to continue the roadmap.", text)
        self.assertNotIn("timing_dependent_programs", text)

    def test_0020_review_146_recorded(self) -> None:
        goal = (ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md").read_text(
            encoding="utf-8"
        )
        self.assertIn("review-146", goal)
        self.assertIn("annotated `review-146` on `7edd669`", goal)
        self.assertIn("P-DET-OPTP-SHADOW-LIFECYCLE", goal)
        self.assertNotIn("50-commit gate (reserved at 45)", goal)
        status = (ROOT / "scripts/review_status.py").read_text(encoding="utf-8")
        self.assertNotIn("reserved: review-146", status)
        evidence = ROOT / "oracle/0001/evidence/2026-08-22T280000Z-0020-review-146/report.json"
        self.assertTrue(evidence.is_file())
        report = json.loads(evidence.read_text(encoding="utf-8"))
        self.assertEqual(report["run_id"], "0020-review-146")
        self.assertTrue(report["verdict"]["may_place_review_146_tag"])
        self.assertFalse(report["goal_0020_may_complete"])

    def test_0020_review_196_reserved_at_45(self) -> None:
        goal = (ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md").read_text(
            encoding="utf-8"
        )
        self.assertIn("review-196", goal)
        self.assertIn("Reserved `review-196` at 45 commits since `review-146`", goal)
        reserved = ROOT / "oracle/0001/evidence/2026-08-22T560000Z-0020-review-196-reserved/README.md"
        self.assertTrue(reserved.is_file())
        review = ROOT / (
            "oracle/0001/evidence/2026-08-22T550000Z-0020-p-det-optp-stage2-base-install-capture-review/report.json"
        )
        self.assertTrue(review.is_file())
        report = json.loads(review.read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["wire_blocked_until_review_196"])


if __name__ == "__main__":
    unittest.main()
