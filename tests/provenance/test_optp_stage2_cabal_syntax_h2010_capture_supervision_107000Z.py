#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""107000Z capture supervision: historical defect + repaired H2010 supervise path."""
from __future__ import annotations

import json
import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T107000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-wire"
)
REVIEW_108 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T108000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-capture-supervision-review"
)
REVIEW_109 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T109000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-capture-supervision-repair-review"
)
AGENT_SUPERVISOR = ROOT / "scripts/agent_supervisor.py"
FIXED = EV / "supervise_nix_build.py"
BROKEN = EV / "supervise_nix_build.attempt1-broken.py"
sys.path.insert(0, str(ROOT / "scripts"))
from agent_supervisor import (  # noqa: E402
    run_supervised,
    terminate_process_group,
    wait_process_group_gone,
)


class CaptureSupervision107000ZTests(unittest.TestCase):
    def test_measurements_record_supervision_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["supervision_failure"])
        self.assertEqual(
            m["supervision_failure_class"],
            "blocking_readline_no_output_cap_bypass",
        )
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertEqual(m["attempt1"]["silence_after_last_heartbeat_s"], 2634)
        self.assertEqual(m["no_output_cap_s"], 1200)
        a1 = m["attempt1"]
        self.assertEqual(a1["supervisor_python_pid"], 31207)
        self.assertEqual(a1["nix_build_child_pid"], 31218)
        self.assertEqual(a1["operator_sigterm_target_pid"], 31207)
        self.assertEqual(a1["orphaned_nix_child_pid"], 31218)
        self.assertEqual(a1["orphan_reparented_to_pid"], 1)
        self.assertIn("did_not_prevent_orphan", a1["killpg_outcome"])
        a2 = m["attempt2_unauthorized"]
        self.assertEqual(a2["supervisor_python_pid"], 47855)
        self.assertEqual(a2["nix_build_child_pid"], 47861)
        self.assertFalse(a2["capture_realization"])

    def test_attempt1_broken_script_preserved_with_readline_defect(self) -> None:
        text = BROKEN.read_text(encoding="utf-8")
        self.assertIn("proc.stdout.readline()", text)
        self.assertIn("NO_OUTPUT = 1200", text)

    def test_retry_gate_supervise_must_delegate_to_agent_supervisor(self) -> None:
        text = FIXED.read_text(encoding="utf-8")
        self.assertTrue(AGENT_SUPERVISOR.is_file())
        self.assertIn("run_supervised", text)
        self.assertNotIn("readline()", text)
        self.assertIn("terminate_process_group", text)
        self.assertIn("wait_process_group_gone", text)

    def test_h2010_capture_supervise_sparse_output_hits_no_output_cap(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "120"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=1,
                max_processes=24,
                max_log_bytes=2 * 1024 * 1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "no-output")
            self.assertTrue(wait_process_group_gone(result.child_pid or 0, timeout=2))

    def test_h2010_capture_supervise_sigterm_reaps_descendants(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            pid_file = tmp_path / "child.pid"
            runner = tmp_path / "runner.py"
            runner.write_text(
                f"""\
import signal
import sys
from pathlib import Path
sys.path.insert(0, {str(ROOT / "scripts")!r})
from agent_supervisor import run_supervised, terminate_process_group, wait_process_group_gone
child_pid = None
pid_file = Path({str(pid_file)!r})

def on_sig(signum, _frame):
    if child_pid is not None:
        terminate_process_group(child_pid)
        wait_process_group_gone(child_pid)
    raise SystemExit(128 + signum)

signal.signal(signal.SIGTERM, on_sig)
signal.signal(signal.SIGINT, on_sig)

def record(pid):
    global child_pid
    child_pid = pid
    pid_file.write_text(str(pid), encoding="utf-8")

run_supervised(
    argv=["/bin/sh", "-c", "/bin/sleep 300 & wait"],
    cwd=Path({str(tmp_path)!r}),
    env={{"PATH": "/bin:/usr/bin"}},
    stdout_path=Path({str(tmp_path / "out.log")!r}),
    stderr_path=Path({str(tmp_path / "err.log")!r}),
    wall_seconds=120,
    no_output_seconds=60,
    max_processes=24,
    max_log_bytes=1024 * 1024,
    poll_seconds=0.1,
    on_child_started=record,
)
""",
                encoding="utf-8",
            )
            proc = subprocess.Popen(
                [sys.executable, str(runner)],
                start_new_session=True,
            )
            child = None
            for _ in range(50):
                if pid_file.is_file():
                    child = int(pid_file.read_text(encoding="utf-8"))
                    break
                time.sleep(0.1)
            self.assertIsNotNone(child)
            os.kill(proc.pid, signal.SIGTERM)
            self.assertEqual(proc.wait(timeout=10), 143)
            assert child is not None
            self.assertTrue(wait_process_group_gone(child, timeout=5))

    def test_108000Z_review_blocks_retry_until_supervisor_fixed(self) -> None:
        report = json.loads((REVIEW_108 / "report.json").read_text(encoding="utf-8"))
        self.assertFalse(report["may_retry_capture"])
        self.assertFalse(report["may_wire_semantic"])

    def test_109000Z_review_resolves_f108_h1_h2(self) -> None:
        report = json.loads((REVIEW_109 / "report.json").read_text(encoding="utf-8"))
        by_id = {f["id"]: f for f in report["findings"]}
        self.assertEqual(by_id["F109-H1"]["resolution"], "resolved")
        self.assertEqual(by_id["F109-H2"]["resolution"], "resolved")
        self.assertTrue(report["may_retry_capture"])
        self.assertFalse(report["may_wire_semantic"])


if __name__ == "__main__":
    unittest.main()
