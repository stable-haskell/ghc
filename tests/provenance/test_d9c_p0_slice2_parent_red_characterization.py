#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Parent f8798c9 failing-first characterization for P0 slice 2 (stable D9c path).

Imports only modules present on parent integration commit f8798c9. Fails on parent
legacy D9c wiring; passes after slice2 stable supervisor integration.
"""
from __future__ import annotations

import ast
import os
import signal
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

PARENT_INTEGRATION_COMMIT = "f8798c9ce90df699822d9ccaf61655f85644caad"
LEADER_GROUP_TEST_WALL_SECONDS = 1.0


def _leader_exit_with_descendant_script(pid_path: str) -> str:
    return (
        "import os, sys, time, signal\n"
        "pid = os.fork()\n"
        "if pid == 0:\n"
        "    signal.signal(signal.SIGHUP, signal.SIG_IGN)\n"
        "    signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
        f"    open({pid_path!r}, 'w').write(str(os.getpid()))\n"
        "    time.sleep(60)\n"
        "    sys.exit(0)\n"
        # The leader used to os._exit(0) immediately, which raced the
        # grandchild's write against the supervisor's group reap: the reap
        # begins the moment the leader exits, the grandchild ignores SIGTERM so
        # reaping it means SIGKILL, and under load the kill landed before the
        # write. Measured at 25% in isolation, surfacing as int('') in one test
        # and "pid marker never written" in another after a 2 s poll.
        # The leader now waits for the marker it is the precondition for.
        f"_d = time.time() + 10.0\n"
        f"while time.time() < _d:\n"
        f"    try:\n"
        f"        if open({pid_path!r}).read().strip():\n"
        f"            break\n"
        f"    except OSError:\n"
        f"        pass\n"
        f"    time.sleep(0.01)\n"
        "os._exit(0)\n"
    )


def _function_node(module_path: Path, name: str) -> ast.FunctionDef:
    tree = ast.parse(module_path.read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == name:
            return node
    raise AssertionError(f"{name} not found in {module_path}")


def _collect_proc_reap_call_sites(func_node: ast.FunctionDef) -> list[str]:
    offenders: list[str] = []
    for node in ast.walk(func_node):
        if not isinstance(node, ast.Call):
            continue
        func = node.func
        if isinstance(func, ast.Attribute) and isinstance(func.value, ast.Name):
            if func.value.id == "proc" and func.attr in ("poll", "wait", "communicate"):
                offenders.append(f"proc.{func.attr}")
    return offenders


def _collect_forbidden_lease_calls(path: Path) -> list[str]:
    tree = ast.parse(path.read_text(encoding="utf-8"))
    offenders: list[str] = []
    for node in ast.walk(tree):
        if not isinstance(node, ast.Call):
            continue
        func = node.func
        if isinstance(func, ast.Attribute) and isinstance(func.value, ast.Name):
            base = func.value.id
            attr = func.attr
            if base == "subprocess" and attr == "check_output":
                offenders.append("subprocess.check_output")
            if base == "os" and attr == "kill":
                offenders.append("os.kill")
            if base == "time" and attr == "sleep":
                offenders.append("time.sleep")
    return offenders


class ParentLegacyD9cStructuralRedTests(unittest.TestCase):
    """AST/structural red: legacy D9c path defects on parent f8798c9."""

    def test_d9c_check_wires_stable_owned_client_supervisor(self) -> None:
        source = (ROOT / "scripts/d9c_supervision_contract.py").read_text(encoding="utf-8")
        supervisor_source = (ROOT / "scripts/agent_supervisor.py").read_text(encoding="utf-8")
        self.assertIn("STABLE_OWNED_CLIENT_CLEANUP_POLICY", source)
        self.assertIn("cleanup_policy", source)
        self.assertIn("return run_supervised(", source)
        self.assertIn("run_supervised_d9c_stable", supervisor_source)

    def test_stable_supervisor_module_present(self) -> None:
        self.assertTrue((ROOT / "scripts/owned_process_group_lease.py").is_file())
        from agent_supervisor import run_supervised_d9c_stable  # noqa: F401

    def test_run_supervised_d9c_stable_ast_has_no_proc_poll_wait_communicate(self) -> None:
        func = _function_node(ROOT / "scripts/agent_supervisor.py", "run_supervised_d9c_stable")
        offenders = _collect_proc_reap_call_sites(func)
        self.assertEqual(offenders, [])

    def test_owned_process_group_lease_has_no_pid_fallback_or_raw_ps(self) -> None:
        path = ROOT / "scripts/owned_process_group_lease.py"
        self.assertTrue(
            path.is_file(),
            "owned_process_group_lease.py required for stable owned-client teardown",
        )
        self.assertEqual(_collect_forbidden_lease_calls(path), [])


class ParentLegacyD9cBehavioralRedTests(unittest.TestCase):
    """Runtime behavioral red: leader-only completion leaves same-group descendant live."""

    def test_d9c_check_leader_exit_reaps_group_before_return(self) -> None:
        from agent_supervisor import ProcessCapSample
        from d9c_supervision_contract import run_supervised_d9c_check

        def descendant_cap_observer(_pid: int) -> ProcessCapSample:
            return ProcessCapSample(count=2)

        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        script = _leader_exit_with_descendant_script(gc_pid_path)
        try:
            started = time.monotonic()
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                result = run_supervised_d9c_check(
                    argv=[sys.executable, "-c", script],
                    cwd=tmp_path,
                    env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    wall_seconds=int(LEADER_GROUP_TEST_WALL_SECONDS),
                    no_output_seconds=30,
                    max_processes=8,
                    poll_seconds=0.05,
                    process_cap_observer=descendant_cap_observer,
                )
            elapsed = time.monotonic() - started
            self.assertLessEqual(elapsed, LEADER_GROUP_TEST_WALL_SECONDS + 5.0)
            leader_pid = result.child_pid
            self.assertIsNotNone(leader_pid)
            deadline = time.monotonic() + 2.0
            while time.monotonic() < deadline:
                text = Path(gc_pid_path).read_text(encoding="utf-8").strip()
                if text:
                    break
                time.sleep(0.01)
            else:
                self.fail(f"grandchild pid marker never written at {gc_pid_path}")
            grandchild_pid = int(text)
            self.assertNotEqual(grandchild_pid, leader_pid)
            with self.assertRaises(ProcessLookupError):
                os.kill(grandchild_pid, 0)
            owned_pgid = getattr(result, "owned_pgid", None)
            self.assertIsNotNone(owned_pgid)
            with self.assertRaises(ProcessLookupError):
                os.killpg(owned_pgid, 0)
            self.assertIs(getattr(result, "client_cleanup", None), True)
        finally:
            try:
                grandchild_pid = int(Path(gc_pid_path).read_text(encoding="utf-8").strip())
                os.kill(grandchild_pid, signal.SIGKILL)
            except (ProcessLookupError, ValueError, FileNotFoundError):
                pass
            Path(gc_pid_path).unlink(missing_ok=True)


class ParentRedCharacterizationCommitTests(unittest.TestCase):
    def test_parent_integration_commit_recorded(self) -> None:
        self.assertEqual(PARENT_INTEGRATION_COMMIT, "f8798c9ce90df699822d9ccaf61655f85644caad")


if __name__ == "__main__":
    unittest.main()
