#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
import uuid
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts/run_agent.py"
FAKES = ROOT / "tests/foundation/fakes"


def git_head() -> str:
    return subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip()


def task_doc(run_id: str, worktree: str, branch: str, allow: list[str]) -> dict:
    return {
        "schema_version": 1,
        "run_id": run_id,
        "goal_id": "0000",
        "role": "bounded-implementer",
        "base_commit": git_head(),
        "branch": branch,
        "worktree": worktree,
        "objective": "exercise the supervised agent runner with a fake agent",
        "required_reading": ["AGENTS.md"],
        "allow_paths": allow,
        "deny_paths": ["goals/", "docs/adr/", "oracle/expected/"],
        "immutable_interfaces": ["AGENTS.md"],
        "non_goals": ["do not implement the compiler"],
        "acceptance_criteria": ["scope is enforced"],
        "required_tests": ["tests/foundation/test_runner.py"],
        "resource_budget": {
            "wall_seconds": 60,
            "no_output_seconds": 60,
            "max_processes": 8,
            "max_log_bytes": 1048576,
            "max_worktree_bytes": 1048576,
            "retry_count": 1,
        },
        "network_policy": "disabled",
        "stop_conditions": ["scope violation"],
        "report_path": "report.json",
    }


class RunnerTests(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.leases = Path(self.tmp.name) / "leases.json"
        self.leases.write_text(json.dumps({"schema_version": 1, "leases": []}), encoding="utf-8")
        self.env = os.environ.copy()
        self.env["GHC_JVM_LEASES"] = str(self.leases)
        self.env["GHC_JVM_AGENT_CLEANUP"] = "1"
        self.env["GITHUB_TOKEN"] = "should-not-leak"
        self.env["OPENAI_API_KEY"] = "should-not-leak"
        self.run_ids: list[str] = []

    def tearDown(self) -> None:
        for rid in self.run_ids:
            subprocess.run(["git", "branch", "-D", f"agent/grok/{rid}"], cwd=ROOT, check=False, capture_output=True)
            subprocess.run(["git", "worktree", "prune"], cwd=ROOT, check=False, capture_output=True)
        self.tmp.cleanup()

    def _run(self, task: dict, fake: str) -> subprocess.CompletedProcess:
        run_id = task["run_id"]
        self.run_ids.append(run_id)
        task_path = Path(self.tmp.name) / f"{run_id}.json"
        task_path.write_text(json.dumps(task), encoding="utf-8")
        return subprocess.run(
            [sys.executable, str(RUNNER), "run", "--task", str(task_path), sys.executable, str(FAKES / fake)],
            cwd=ROOT,
            env=self.env,
            capture_output=True,
            text=True,
        )

    def test_success_fake_agent(self) -> None:
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "success.py")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        report = json.loads((ROOT / ".agent-runs" / rid / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["status"], "completed")

    def test_denylist_edit_is_invalid_scope(self) -> None:
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "denylist.py")
        self.assertNotEqual(proc.returncode, 0)
        report = json.loads((ROOT / ".agent-runs" / rid / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["status"], "invalid-scope")
        self.assertFalse(report["scope_check"]["denylist_untouched"])

    def test_credentials_unavailable_in_child(self) -> None:
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "env_probe.py")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = json.loads((ROOT / ".agent-runs" / rid / "env.json").read_text(encoding="utf-8"))
        self.assertFalse(probe["GITHUB_TOKEN"])
        self.assertFalse(probe["OPENAI_API_KEY"])
        self.assertFalse(probe["SSH_AUTH_SOCK"])

    def test_malformed_report_fails(self) -> None:
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "malformed.py")
        self.assertNotEqual(proc.returncode, 0)
        report = json.loads((ROOT / ".agent-runs" / rid / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["status"], "failed")
        self.assertIn("malformed", report["summary"])

    # --- R01/R03/R08 repair coverage, Goal 0021 -------------------------------

    def test_every_schema_status_is_ranked(self) -> None:
        """H3: the rank must be GENERATED against the schema, not hand-copied.

        _STATUS_RANK is a hand-written enumeration of a set the schema owns.
        This binds them, so adding a status to the contract without ranking it
        fails here instead of silently resolving to success.
        """
        sys.path.insert(0, str(ROOT / "scripts"))
        from run_agent import _STATUS_RANK  # noqa: WPS433

        schema = json.loads(
            (ROOT / "schemas/subagent-report.schema.json").read_text(encoding="utf-8")
        )
        self.assertEqual(
            sorted(_STATUS_RANK), sorted(schema["properties"]["status"]["enum"]),
            "_STATUS_RANK and the schema's status enum have drifted",
        )

    def test_an_unrankable_status_resolves_to_failed_not_completed(self) -> None:
        """H3 negative control: the fail-open direction."""
        sys.path.insert(0, str(ROOT / "scripts"))
        from run_agent import least_successful  # noqa: WPS433

        self.assertEqual(least_successful("completed", "a-status-added-later"), "failed")

    def test_zero_exit_child_reporting_failed_is_not_saved_as_completed(self) -> None:
        """R03 negative control. The child's OWN status must survive.

        The runner derives a status from process exit and scope, then writes it
        over whatever the child reported. A child that exits 0 while reporting
        `failed` therefore had its failure erased and was recorded `completed`,
        with the failure summary still sitting beside the wrong verdict.
        """
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "self_failed.py")
        report = json.loads((ROOT / ".agent-runs" / rid / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(
            report["status"], "failed",
            "the child reported failed and exited 0; the runner must preserve the "
            "less-successful outcome, not derive success from the exit code",
        )
        # M2, review round 1. `status == "failed"` alone has a SECOND sufficient
        # cause: any rejection of the report -- malformed, identity mismatch, or
        # base_commit if it is ever enforced -- also yields "failed", so this
        # control would stay green with the child's verdict erased and replaced
        # by a default report. Assert the child's OWN report survived.
        self.assertIn(
            "could not finish", report["summary"],
            "the status is failed but the child's own report was discarded; this "
            "control must red for preservation, not merely for failure",
        )
        self.assertEqual(
            report["observations"][0]["text"], "scratch written",
            "the surviving report is not the child's",
        )
        self.assertNotEqual(proc.returncode, 0, "a failed run must not exit 0")

    def test_report_for_another_run_is_not_treated_as_this_runs_evidence(self) -> None:
        """R03 negative control, identity half.

        A schema-valid report proves nothing about THIS run unless its identity
        matches. Validation checked the shape and never the subject.
        """
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "wrong_identity.py")
        report = json.loads((ROOT / ".agent-runs" / rid / "report.json").read_text(encoding="utf-8"))
        self.assertNotEqual(
            report["status"], "completed",
            "a report carrying another run's run_id was accepted as this run's evidence",
        )
        self.assertNotEqual(proc.returncode, 0)

    def test_network_compliance_is_not_claimed_without_enforcement(self) -> None:
        """R08 negative control.

        `network_policy` is read from the task schema and never consumed when
        launching the child, while the default report asserts
        `network_compliant: True`. Environment filtering is not network
        isolation. An unobserved property may not be reported as satisfied.
        """
        rid = "t-" + uuid.uuid4().hex[:10]
        task = task_doc(rid, f".worktrees/{rid}", f"agent/grok/{rid}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "success.py")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        report = json.loads((ROOT / ".agent-runs" / rid / "report.json").read_text(encoding="utf-8"))
        notes = report["scope_check"].get("notes", "")
        self.assertFalse(
            report["scope_check"]["network_compliant"] and "unverified" not in notes.lower(),
            "network_compliant is asserted true with no enforcement behind it; "
            "record it as unverified instead",
        )

    def test_overlapping_lease_rejected(self) -> None:
        rid1 = "t-" + uuid.uuid4().hex[:10]
        rid2 = "t-" + uuid.uuid4().hex[:10]
        sys.path.insert(0, str(ROOT / "scripts"))
        from agent_leases import acquire  # noqa: WPS433

        acquire(
            rid1,
            "0000",
            f"agent/grok/{rid1}",
            f".worktrees/{rid1}",
            ["tests/foundation/agent-scratch/"],
            ["goals/"],
            "2099-01-01T00:00:00+00:00",
            path=self.leases,
        )
        task = task_doc(rid2, f".worktrees/{rid2}", f"agent/grok/{rid2}", ["tests/foundation/agent-scratch/"])
        proc = self._run(task, "success.py")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("lease rejected", proc.stderr)


if __name__ == "__main__":
    unittest.main()
