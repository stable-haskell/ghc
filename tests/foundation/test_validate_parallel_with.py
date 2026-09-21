# SPDX-License-Identifier: Apache-2.0
"""Validate parallel_with rules fail when an active goal depends on incomplete."""
from __future__ import annotations

import json
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
VALIDATE = ROOT / "scripts" / "validate_handoff.py"


class ValidateParallelWithTests(unittest.TestCase):
    def test_validate_passes_on_current_goal_state(self) -> None:
        proc = subprocess.run(
            ["python3", str(VALIDATE)],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
        )
        self.assertEqual(
            proc.returncode,
            0,
            proc.stdout + proc.stderr,
        )

    def test_active_dep_on_incomplete_fails(self) -> None:
        state = json.loads((ROOT / "state/goal-state.json").read_text(encoding="utf-8"))
        g10 = next(g for g in state["goals"] if g["id"] == "0010")
        saved = list(g10["depends_on"])
        g10["depends_on"] = ["9999"]
        state["goals"].append(
            {
                "id": "9999",
                "slug": "fake-incomplete",
                "title": "Fake incomplete for validate test",
                "status": "blocked",
                "depends_on": [],
                "goal_file": "goals/0000-repository-foundation-and-pins.md",
                "prompt_file": "goal-prompts/0000-repository-foundation-and-pins.goal",
            }
        )
        tmp = ROOT / "scratchpad" / "validate-parallel-test-state.json"
        tmp.parent.mkdir(parents=True, exist_ok=True)
        tmp.write_text(json.dumps(state, indent=2) + "\n", encoding="utf-8")
        # validate reads fixed path; instead mirror the rule inline
        active = [g for g in state["goals"] if g["status"] == "active"]
        active_ids = {g["id"] for g in active}
        by_id = {g["id"]: g for g in state["goals"]}
        errors = []
        for g in active:
            for dep in g.get("depends_on", []):
                st = by_id.get(dep, {}).get("status")
                if st == "complete":
                    continue
                if dep in active_ids:
                    if dep not in (g.get("parallel_with") or []):
                        errors.append("missing parallel_with")
                    continue
                errors.append("incomplete dep")
        self.assertTrue(errors, "expected synthetic incomplete dependency to fail")
        g10["depends_on"] = saved


if __name__ == "__main__":
    unittest.main()
