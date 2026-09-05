# SPDX-License-Identifier: Apache-2.0
"""Goal status must agree across state, goal files, and INDEX.

`state/goal-state.json` is machine-readable truth; `goals/NNNN-*.md` headers
and `goals/INDEX.md` are what a human reads. Nothing kept them in sync, so
on 2026-09-03 Goal 0020 was `complete` in state while its own header and the
INDEX still said `active`, and Goal 0001 was `ready` in state while INDEX
said `blocked` -- the two sources of truth disagreed about whether the goal
just closed was closed. Found by adversarial review, not by a gate.
"""
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
STATE = ROOT / "state" / "goal-state.json"
INDEX = ROOT / "goals" / "INDEX.md"
HEADER = re.compile(r"^- \*\*Status:\*\*\s*(\S+)", re.M)
HANDOFF = ROOT / "handoff"

#: A handoff document asserting what a goal's state IS.
#:
#: 2026-09-06 periodic whole-tree review. This module checked state against the
#: goal headers and INDEX, and nothing under handoff/. So
#: handoff/goal-0001/PENDING-OPERATOR-DECISION.md asserted "state/goal-state.json
#: is UNTOUCHED. Goal 0001 is still `active`" long after state recorded it
#: `complete` with active_goal 0002 -- the SAME defect this file was written
#: for, in a directory it did not read.
#:
#: The instance was marked stale by hand. This is the class.
HANDOFF_CLAIM = re.compile(
    r"Goal\s+(\d{4})\s+is\s+still\s+`?(\w+)`?", re.I)
#: An assertion the author has explicitly retired stays legal.
STALE_MARK = re.compile(r"STALE AS OF|SUPERSEDED|no longer true", re.I)


class GoalStatusConsistencyTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.state = json.loads(STATE.read_text(encoding="utf-8"))
        cls.index = INDEX.read_text(encoding="utf-8")

    def test_handoff_claims_match_state_or_are_marked_stale(self) -> None:
        """A handoff doc may not silently contradict goal-state.json.

        Either its claim agrees with state, or the document carries an explicit
        stale marker. A handoff that asserts the opposite of state, with
        nothing reading it, is how the 0001 decision document came to say
        "still active" while state said complete.
        """
        if not HANDOFF.is_dir():
            self.skipTest("no handoff/ tree")
        by_id = {g["id"]: g.get("status") for g in self.state["goals"]}
        offenders = []
        for doc in sorted(HANDOFF.rglob("*.md")):
            text = doc.read_text(encoding="utf-8")
            for m in HANDOFF_CLAIM.finditer(text):
                goal, claimed = m.group(1), m.group(2).lower()
                actual = (by_id.get(goal) or "").lower()
                if actual and claimed != actual and not STALE_MARK.search(text):
                    offenders.append(
                        f"{doc.relative_to(ROOT)}: claims goal {goal} is "
                        f"{claimed!r}, state says {actual!r}, no stale marker")
        self.assertEqual(offenders, [], "\n".join(offenders))

    def test_goal_file_headers_match_state(self) -> None:
        mismatches = []
        for g in self.state["goals"]:
            gf = ROOT / g["goal_file"]
            if not gf.is_file():
                mismatches.append(f"{g['id']}: missing {g['goal_file']}")
                continue
            m = HEADER.search(gf.read_text(encoding="utf-8"))
            if not m:
                mismatches.append(f"{g['id']}: no Status header")
            elif m.group(1) != g["status"]:
                mismatches.append(
                    f"{g['id']}: header {m.group(1)!r} != state {g['status']!r}"
                )
        self.assertEqual(mismatches, [], "goal file headers disagree with state")

    def test_index_rows_match_state(self) -> None:
        mismatches = []
        for g in self.state["goals"]:
            stem = Path(g["goal_file"]).name
            row = next(
                (ln for ln in self.index.splitlines() if f"({stem})" in ln or f"./{stem}" in ln),
                None,
            )
            if row is None:
                mismatches.append(f"{g['id']}: no INDEX row")
                continue
            cells = [c.strip() for c in row.split("|")]
            if g["status"] not in cells:
                mismatches.append(f"{g['id']}: INDEX row lacks state status {g['status']!r}")
        self.assertEqual(mismatches, [], "INDEX rows disagree with state")


if __name__ == "__main__":
    unittest.main()
