#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervised subagent adapter: worktree, lease, sanitized env, process caps."""
from __future__ import annotations

import argparse
import json
import os
import shutil
import subprocess
import sys
from datetime import datetime, timedelta, timezone
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_env import sanitize_env  # noqa: E402
from agent_leases import (  # noqa: E402
    PROTECTED_PREFIXES,
    LeaseError,
    acquire,
    load_leases,
    path_in_prefixes,
    release,
)
from agent_supervisor import run_supervised  # noqa: E402

TASK_SCHEMA = ROOT / "schemas/subagent-task.schema.json"
REPORT_SCHEMA = ROOT / "schemas/subagent-report.schema.json"


def load_json(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def validate_schema(instance: dict, schema_path: Path) -> None:
    schema = load_json(schema_path)
    try:
        import jsonschema  # type: ignore
    except ImportError:
        required = schema.get("required", [])
        missing = [k for k in required if k not in instance]
        if missing:
            raise ValueError(f"missing fields {missing} for {schema_path.name}")
        if schema_path.name.endswith("report.schema.json"):
            if instance.get("children_active") is not False:
                raise ValueError("children_active must be false")
            status = instance.get("status")
            if status not in {
                "completed",
                "failed",
                "blocked",
                "invalid-scope",
                "infrastructure-failure",
                "resource-stop",
            }:
                raise ValueError(f"invalid report status {status!r}")
            scope = instance.get("scope_check") or {}
            for key in (
                "within_allowlist",
                "denylist_untouched",
                "credentials_unavailable",
                "network_compliant",
            ):
                if key not in scope:
                    raise ValueError(f"scope_check missing {key}")
        return
    jsonschema.validate(instance=instance, schema=schema)


def git(*args: str, cwd: Path = ROOT) -> str:
    proc = subprocess.run(
        ["git", *args],
        cwd=str(cwd),
        check=True,
        capture_output=True,
        text=True,
    )
    return proc.stdout.strip()


def changed_files(worktree: Path, base: str) -> list[str]:
    out = subprocess.run(
        ["git", "diff", "--name-only", base],
        cwd=str(worktree),
        capture_output=True,
        text=True,
        check=False,
    )
    names = [line.strip() for line in out.stdout.splitlines() if line.strip()]
    untracked = subprocess.run(
        ["git", "ls-files", "--others", "--exclude-standard"],
        cwd=str(worktree),
        capture_output=True,
        text=True,
        check=False,
    )
    names.extend(line.strip() for line in untracked.stdout.splitlines() if line.strip())
    return sorted(set(names))


def classify_scope(files: list[str], allow: list[str], deny: list[str]) -> tuple[bool, bool, list[str]]:
    denylist_hit = []
    allow_miss = []
    for rel in files:
        if path_in_prefixes(rel, deny):
            denylist_hit.append(rel)
        if allow and not path_in_prefixes(rel, allow):
            allow_miss.append(rel)
    return (not allow_miss, not denylist_hit, denylist_hit + allow_miss)


def default_report(task: dict, status: str, summary: str, files: list[str], result) -> dict:
    return {
        "schema_version": 1,
        "run_id": task["run_id"],
        "goal_id": task["goal_id"],
        "role": task["role"],
        "base_commit": task["base_commit"],
        "final_commit": None,
        "status": status,
        "summary": summary,
        "observations": [],
        "hypotheses": [],
        "files_changed": files,
        "commands": [
            {
                "argv": ["supervised-agent"],
                "exit_code": None if result is None else result.exit_code,
                "duration_seconds": None if result is None else result.wall_seconds,
                "stdout_log": None if result is None else str(result.stdout_path),
                "stderr_log": None if result is None else str(result.stderr_path),
            }
        ],
        "tests": [],
        "artifacts": [],
        "resources": {
            "wall_seconds": 0 if result is None else result.wall_seconds,
            "peak_rss_bytes": None,
            "disk_delta_bytes": None,
            "max_processes": None if result is None else result.max_processes,
            "log_bytes": None if result is None else result.log_bytes,
            "model_tokens": None,
        },
        "scope_check": {
            "within_allowlist": True,
            "denylist_untouched": True,
            "credentials_unavailable": True,
            "network_compliant": True,
        },
        "known_defects": [],
        "uncertainty": [],
        "review_points": [],
        "children_active": False,
    }


def run_once(task_path: Path, command: list[str]) -> int:
    task = load_json(task_path)
    validate_schema(task, TASK_SCHEMA)
    run_id = task["run_id"]
    worktree = (ROOT / task["worktree"]).resolve()
    branch = task["branch"]
    base = task["base_commit"]
    run_dir = ROOT / ".agent-runs" / run_id
    run_dir.mkdir(parents=True, exist_ok=True)
    shutil.copy(task_path, run_dir / "task.json")
    home = run_dir / "home"
    home.mkdir(exist_ok=True)
    expires = (datetime.now(timezone.utc) + timedelta(hours=4)).replace(microsecond=0).isoformat()
    try:
        acquire(
            run_id=run_id,
            goal_id=task["goal_id"],
            branch=branch,
            worktree=str(worktree),
            allow_paths=task["allow_paths"],
            deny_paths=task["deny_paths"],
            expires_at=expires,
        )
    except LeaseError as exc:
        report = default_report(task, "invalid-scope", f"lease rejected: {exc}", [], None)
        (run_dir / "report.json").write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
        print(f"lease rejected: {exc}", file=sys.stderr)
        return 2

    created_worktree = False
    try:
        if not worktree.exists():
            worktree.parent.mkdir(parents=True, exist_ok=True)
            git("worktree", "add", "-b", branch, str(worktree), base)
            created_worktree = True
        env = sanitize_env(extra_deny=task.get("environment_deny_patterns") or [], home=str(home))
        env["GHC_JVM_AGENT_RUN_ID"] = run_id
        env["GHC_JVM_AGENT_REPORT"] = str(run_dir / "report.json")
        budget = task["resource_budget"]
        result = run_supervised(
            argv=command,
            cwd=worktree,
            env=env,
            stdout_path=run_dir / "stdout.log",
            stderr_path=run_dir / "stderr.log",
            wall_seconds=budget["wall_seconds"],
            no_output_seconds=budget["no_output_seconds"],
            max_processes=budget["max_processes"],
            max_log_bytes=budget["max_log_bytes"],
        )
        files = changed_files(worktree, base)
        deny = list(task["deny_paths"]) + list(PROTECTED_PREFIXES)
        within, deny_ok, scope_files = classify_scope(files, task["allow_paths"], deny)
        if not deny_ok:
            subprocess.run(["git", "checkout", "--", "."], cwd=str(worktree), check=False)
            subprocess.run(
                ["git", "clean", "-fd", "--", *[p.rstrip("/") for p in deny]],
                cwd=str(worktree),
                check=False,
            )
        report_path = Path(task["report_path"])
        if not report_path.is_absolute():
            report_path = worktree / report_path
        status = "completed"
        summary = "supervised agent command finished within budget and scope."
        if result.stop_reason == "timeout":
            status, summary = "resource-stop", "wall-clock timeout; process tree terminated."
        elif result.stop_reason == "no-output":
            status, summary = "infrastructure-failure", "no observable output before the silence cap."
        elif result.stop_reason == "process-cap":
            status, summary = "resource-stop", "process descendant cap exceeded; tree terminated."
        elif result.stop_reason == "log-cap":
            status, summary = "resource-stop", "log size cap exceeded; tree terminated."
        elif not within or not deny_ok:
            status, summary = "invalid-scope", f"path scope violation: {scope_files}"
        elif result.exit_code not in (0, None) and status == "completed":
            status, summary = "failed", f"agent command exited {result.exit_code}."
        candidate_reports = []
        env_report = run_dir / "report.json"
        if env_report.is_file():
            candidate_reports.append(env_report)
        if report_path.is_file() and report_path != env_report:
            candidate_reports.append(report_path)
        report = None
        if candidate_reports and status == "completed":
            try:
                report = load_json(candidate_reports[0])
                validate_schema(report, REPORT_SCHEMA)
            except Exception as exc:
                report = default_report(
                    task, "failed", f"malformed report.json: {exc}", files, result
                )
                status = "failed"
        if report is None:
            report = default_report(task, status, summary, files, result)
        report["files_changed"] = files
        report["scope_check"]["within_allowlist"] = within
        report["scope_check"]["denylist_untouched"] = deny_ok
        report["status"] = status
        if len(report.get("summary", "")) < 20:
            report["summary"] = summary
        (run_dir / "report.json").write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
        if report_path.parent.exists() and report_path != run_dir / "report.json":
            report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
        release(run_id, "rejected" if status == "invalid-scope" else "completed")
        print(f"run {run_id} status={status}")
        return 0 if status == "completed" else 1
    except Exception:
        try:
            release(run_id, "rejected")
        except LeaseError:
            pass
        raise
    finally:
        # Keep the worktree for review; tests pass --cleanup.
        if os.environ.get("GHC_JVM_AGENT_CLEANUP") == "1" and created_worktree and worktree.exists():
            subprocess.run(
                ["git", "worktree", "remove", "--force", str(worktree)],
                cwd=str(ROOT),
                check=False,
            )
            subprocess.run(["git", "branch", "-D", branch], cwd=str(ROOT), check=False)


def cmd_status() -> int:
    data = load_leases()
    active = [x for x in data["leases"] if x.get("status") == "active"]
    print(f"leases: {len(data['leases'])} total, {len(active)} active")
    for lease in active:
        print(f"  {lease['run_id']} {lease['branch']} {lease['allow_paths']}")
    runs = ROOT / ".agent-runs"
    if runs.is_dir():
        print(f"run dirs: {len(list(runs.iterdir()))}")
    return 0


def main() -> int:
    parser = argparse.ArgumentParser()
    sub = parser.add_subparsers(dest="cmd", required=True)
    run_p = sub.add_parser("run", help="run a bounded task")
    run_p.add_argument("--task", required=True, type=Path)
    run_p.add_argument("command", nargs="+", help="argv for the fake or real agent")
    sub.add_parser("status", help="show leases and run dirs")
    args = parser.parse_args()
    if args.cmd == "status":
        return cmd_status()
    return run_once(args.task.resolve(), args.command)


if __name__ == "__main__":
    raise SystemExit(main())
