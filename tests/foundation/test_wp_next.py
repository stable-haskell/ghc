#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W0.3: make wp-next lists unblocked work packages (W0.1 schema)."""
from __future__ import annotations

import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "wp_next.py"
PY = os.environ.get("PYTHON", "python3")
# B3R-8: NEXT assertions use a fixture, never the live state/goal-state.json.
FIXTURE_STATE = (
    ROOT
    / "tests"
    / "foundation"
    / "fixtures"
    / "wp_next_goal_state.json"
)


def _run(args: list[str], *, env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    e = os.environ.copy()
    if env:
        e.update(env)
    return subprocess.run(
        [PY, str(SCRIPT), *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        env=e,
    )


class WpNextTests(unittest.TestCase):
    def test_script_exists(self) -> None:
        self.assertTrue(SCRIPT.is_file())

    def test_real_goal_state_exits_zero(self) -> None:
        """B3-4: master's schema must exit 0 on state/goal-state.json."""
        r = _run([])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        # Do not assert "NEXT": Wave 0 completion correctly prints
        # "No unblocked work packages." (B3R-8).
        self.assertIn("---", r.stdout)

    def test_fixture_state_lists_next(self) -> None:
        """B3R-8: NEXT path is pinned to a fixture, not live state."""
        self.assertTrue(FIXTURE_STATE.is_file(), FIXTURE_STATE)
        r = _run([], env={"GHC_JVM_GOAL_STATE": str(FIXTURE_STATE)})
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("NEXT", r.stdout)
        self.assertIn("W0.4", r.stdout.split("NEXT", 1)[1])
        self.assertIn("W0.5", r.stdout.split("NEXT", 1)[1])

    def test_absent_work_packages_prints_clear_stub(self) -> None:
        """Do not invent goal status when work_packages is missing."""
        with tempfile.TemporaryDirectory(prefix="w0.3-wp-") as td:
            state = Path(td) / "goal-state.json"
            state.write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "canonical_branch": "master",
                        "active_goal": "0011",
                        "goals": [],
                    }
                )
                + "\n",
                encoding="utf-8",
            )
            r = _run([], env={"GHC_JVM_GOAL_STATE": str(state)})
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            out = (r.stdout + r.stderr).lower()
            self.assertIn("work_packages", out)
            self.assertNotIn("next w0.", out)

    def test_lists_unblocked_when_graph_present(self) -> None:
        """W0.1 schema: packages[].state / packages[].blocks."""
        with tempfile.TemporaryDirectory(prefix="w0.3-wp-graph-") as td:
            state = Path(td) / "goal-state.json"
            state.write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "work_packages": {
                            "packages": [
                                {
                                    "id": "W0.3",
                                    "state": "done",
                                    "blocks": [],
                                },
                                {
                                    "id": "W0.4",
                                    "state": "blocked",
                                    "blocks": ["W0.3"],
                                },
                                {
                                    "id": "W0.5",
                                    "state": "ready",
                                    "blocks": [],
                                },
                                {
                                    "id": "W1.1",
                                    "state": "blocked",
                                    "blocks": ["W0.7"],
                                },
                                {
                                    "id": "W0.7",
                                    "state": "running",
                                    "blocks": [],
                                },
                            ]
                        },
                    }
                )
                + "\n",
                encoding="utf-8",
            )
            r = _run([], env={"GHC_JVM_GOAL_STATE": str(state)})
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            # W0.3 done clears W0.4's block; W0.5 ready with no deps; W1.1 waits.
            self.assertIn("NEXT", r.stdout)
            self.assertIn("W0.4", r.stdout.split("NEXT", 1)[1])
            self.assertIn("W0.5", r.stdout.split("NEXT", 1)[1])
            self.assertNotIn("W1.1", r.stdout.split("NEXT", 1)[1])

    def test_makefile_wires_wp_next(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertRegex(text, r"(?m)^wp-next:.*##")
        body = ""
        lines = text.splitlines()
        for i, line in enumerate(lines):
            if line.startswith("wp-next:"):
                for rest in lines[i + 1 :]:
                    if not rest.startswith("\t"):
                        break
                    body += rest
                break
        self.assertIn("wp_next.py", body)


if __name__ == "__main__":
    unittest.main()
