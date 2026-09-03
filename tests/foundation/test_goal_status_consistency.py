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


class GoalStatusConsistencyTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.state = json.loads(STATE.read_text(encoding="utf-8"))
        cls.index = INDEX.read_text(encoding="utf-8")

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
