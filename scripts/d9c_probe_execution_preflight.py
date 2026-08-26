#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed default execution preflight hooks for D9c live attribution probe."""
from __future__ import annotations

import os
import re
import shutil
import subprocess
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Mapping, Sequence

from agent_env import DEFAULT_DENY_PATTERNS, matches_deny, sanitize_env

ROOT = Path(__file__).resolve().parents[1]
EXECUTION_PREFLIGHT_HOOKS = (
    "check_probe_resources",
    "check_probe_closed_closure",
    "check_probe_sandbox_config",
    "check_probe_no_concurrent_heavy_job",
    "check_probe_stripped_env",
)
EXECUTION_PREFLIGHT_MODULE = "scripts/d9c_probe_execution_preflight.py"
MEMORY_STOP_FRACTION = 0.80
MEMORY_HARD_FRACTION = 0.88
DISK_FREE_SOFT_BYTES = 20 * 1024 * 1024 * 1024
REQUIRED_VM_STAT_COUNTERS = (
    "Pages active",
    "Pages wired down",
    "Pages occupied by compressor",
)
REQUIRED_ENV_KEYS = ("PATH",)

SubprocessRunner = Callable[..., subprocess.CompletedProcess[str]]


@dataclass(frozen=True)
class ProcessSample:
    pid: int
    comm: str
    args: str


def sanitize_probe_launch_env(env: Mapping[str, str] | None = None) -> dict[str, str]:
    return sanitize_env(env)


def resolve_subprocess_env(env: Mapping[str, str] | None) -> dict[str, str]:
    if env is None:
        return sanitize_probe_launch_env(None)
    return dict(env)


def _invoke_subprocess_runner(
    runner: SubprocessRunner,
    cmd: Sequence[str],
    *,
    env: Mapping[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    argv = list(cmd)
    kwargs: dict[str, object] = {
        "capture_output": True,
        "text": True,
        "env": resolve_subprocess_env(env),
    }
    return runner(argv, **kwargs)


def _subprocess_runner(
    cmd: Sequence[str],
    *,
    env: Mapping[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        list(cmd),
        capture_output=True,
        text=True,
        env=resolve_subprocess_env(env),
    )


def physical_memory_used_fraction(
    *,
    launch_env: Mapping[str, str] | None = None,
) -> float | None:
    """Return fraction of physical memory under pressure, or None if unknown."""
    try:
        total_pages = os.sysconf("SC_PHYS_PAGES")
        page_size = os.sysconf("SC_PAGE_SIZE")
        total = float(total_pages * page_size)
    except (ValueError, OSError, AttributeError):
        return None
    if total <= 0:
        return None
    vm_kwargs: dict[str, object] = {
        "text": True,
        "stderr": subprocess.DEVNULL,
        "env": resolve_subprocess_env(launch_env),
    }
    try:
        out = subprocess.check_output(["vm_stat"], **vm_kwargs)
    except (OSError, subprocess.CalledProcessError):
        return None
    page_line = re.search(r"page size of (\d+) bytes", out)
    if page_line:
        page_size = int(page_line.group(1))

    def page_count(label: str) -> float | None:
        match = re.search(rf"^{re.escape(label)}:\s+([0-9.]+)", out, re.MULTILINE)
        if not match:
            return None
        return float(match.group(1))

    counts: dict[str, float] = {}
    for label in REQUIRED_VM_STAT_COUNTERS:
        value = page_count(label)
        if value is None:
            return None
        counts[label] = value

    used_pages = sum(counts.values())
    return min(1.0, max(0.0, used_pages * page_size / total))


def check_probe_resources(
    *,
    memory_stop_fraction: float = MEMORY_STOP_FRACTION,
    memory_hard_fraction: float = MEMORY_HARD_FRACTION,
    disk_free_soft_bytes: int = DISK_FREE_SOFT_BYTES,
    root: Path | None = None,
    launch_env: Mapping[str, str] | None = None,
) -> tuple[bool, str]:
    used = physical_memory_used_fraction(launch_env=launch_env)
    if used is None:
        return False, "memory usage unavailable"
    if used >= memory_hard_fraction:
        return False, f"memory hard cap exceeded ({used:.1%} >= {memory_hard_fraction:.0%})"
    if used >= memory_stop_fraction:
        return False, f"memory stop threshold exceeded ({used:.1%} >= {memory_stop_fraction:.0%})"
    usage = shutil.disk_usage(root or ROOT)
    if usage.free < disk_free_soft_bytes:
        return False, f"disk free below soft threshold ({usage.free} < {disk_free_soft_bytes})"
    return True, ""


def check_probe_closed_closure(
    drv_path: str,
    runner: SubprocessRunner | None = None,
    *,
    env: Mapping[str, str] | None = None,
) -> tuple[bool, str]:
    run = runner or _subprocess_runner
    try:
        proc = _invoke_subprocess_runner(
            run,
            ["nix", "path-info", "--recursive", "--offline", drv_path],
            env=env,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        return False, f"closed closure query failed: {exc}"
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "path-info recursive failed").strip()
        return False, detail
    if not (proc.stdout or "").strip():
        return False, "closed closure empty"
    return True, ""


def check_probe_sandbox_config(
    runner: SubprocessRunner | None = None,
    *,
    env: Mapping[str, str] | None = None,
) -> tuple[bool, str]:
    run = runner or _subprocess_runner
    try:
        proc = _invoke_subprocess_runner(run, ["nix", "show-config"], env=env)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, f"nix show-config unavailable: {exc}"
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "nix show-config failed").strip()
        return False, f"effective sandbox config unavailable: {detail}"
    for line in (proc.stdout or "").splitlines():
        if line.strip().startswith("sandbox ="):
            value = line.split("=", 1)[1].strip().lower()
            if value in ("true", "1", "yes"):
                return True, ""
            return False, f"sandbox not true in effective nix show-config ({value!r})"
    return False, "sandbox setting missing from effective nix show-config"


def _pid_alive(pid: int) -> bool:
    if pid <= 0:
        return False
    try:
        os.kill(pid, 0)
    except OSError:
        return False
    return True


def verify_execution_preflight_contract(contract: Mapping[str, object]) -> tuple[bool, str]:
    preflight = contract.get("preflight")
    if not isinstance(preflight, dict):
        return False, "missing preflight in contract"
    module = preflight.get("execution_preflight_hooks_module")
    if module != EXECUTION_PREFLIGHT_MODULE:
        return False, "execution_preflight_hooks_module mismatch"
    hooks = preflight.get("execution_preflight_hooks")
    if not isinstance(hooks, list):
        return False, "execution_preflight_hooks must be a list"
    if list(hooks) != list(EXECUTION_PREFLIGHT_HOOKS):
        return False, "execution_preflight_hooks mismatch"
    return True, ""


def _parse_ps_sample(line: str) -> ProcessSample | None:
    stripped = line.strip()
    if not stripped:
        return None
    match = re.match(r"(\d+)\s+(\S+)(?:\s+(.*))?$", stripped)
    if not match:
        return None
    return ProcessSample(int(match.group(1)), match.group(2), match.group(3) or "")


def _is_nix_build_client(comm: str, args: str) -> bool:
    comm_base = Path(comm).name
    if comm_base == "nix-build":
        return True
    if comm_base == "hadrian":
        return True
    text = args.strip() or comm
    tokens = text.split()
    if not tokens:
        return False
    for index, token in enumerate(tokens):
        if Path(token).name != "nix":
            continue
        for sub in tokens[index + 1 :]:
            if sub == "--":
                break
            if sub == "build":
                return True
        return False
    return False


def _live_heavy_build_processes(
    *,
    ps_runner: Callable[[list[str]], str] | None = None,
    launch_env: Mapping[str, str] | None = None,
) -> tuple[list[ProcessSample] | None, str]:
    def default_ps(argv: list[str]) -> str:
        return subprocess.check_output(
            argv,
            text=True,
            stderr=subprocess.DEVNULL,
            env=resolve_subprocess_env(launch_env),
        )

    ps = ps_runner or default_ps
    try:
        out = ps(["ps", "-ax", "-o", "pid=,comm=,args="])
    except (OSError, subprocess.CalledProcessError) as exc:
        return None, f"process enumeration unavailable: {exc}"
    live: list[ProcessSample] = []
    for line in out.splitlines():
        sample = _parse_ps_sample(line)
        if sample is None:
            continue
        if not _pid_alive(sample.pid):
            continue
        if _is_nix_build_client(sample.comm, sample.args):
            live.append(sample)
    return live, ""


def _live_supervised_heavy_jobs(
    *,
    evidence_root: Path | None = None,
) -> list[tuple[Path, int]]:
    root = evidence_root or (ROOT / "oracle/0001/evidence")
    if not root.is_dir():
        return []
    live: list[tuple[Path, int]] = []
    for pid_file in root.glob("*/supervise.pid"):
        try:
            pid = int(pid_file.read_text(encoding="utf-8").strip())
        except (OSError, ValueError):
            continue
        if _pid_alive(pid):
            live.append((pid_file, pid))
    return live


def check_probe_no_concurrent_heavy_job(
    *,
    leases_path: Path | None = None,
    evidence_root: Path | None = None,
    ps_runner: Callable[[list[str]], str] | None = None,
    allow_pids: frozenset[int] | None = None,
    launch_env: Mapping[str, str] | None = None,
) -> tuple[bool, str]:
    allowed = allow_pids or frozenset()
    live_processes, ps_detail = _live_heavy_build_processes(
        ps_runner=ps_runner,
        launch_env=launch_env,
    )
    if live_processes is None:
        return False, ps_detail
    live = [sample for sample in live_processes if sample.pid not in allowed]
    if live:
        detail = ", ".join(
            f"{sample.pid}:{sample.comm}:{sample.args[:80]}" for sample in live[:5]
        )
        return False, f"concurrent heavy build processes: {detail}"
    supervised = [
        (path, pid)
        for path, pid in _live_supervised_heavy_jobs(evidence_root=evidence_root)
        if pid not in allowed
    ]
    if supervised:
        detail = ", ".join(f"{path.parent.name}:{pid}" for path, pid in supervised[:5])
        return False, f"concurrent supervised heavy jobs: {detail}"
    path = leases_path or (ROOT / "state/leases.json")
    if path.is_file():
        import json

        try:
            data = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError) as exc:
            return False, f"leases unreadable: {exc}"
        for lease in data.get("leases", []):
            if lease.get("status") != "active":
                continue
            goal = str(lease.get("goal_id", ""))
            if goal.startswith("0020") and "probe" not in goal.lower():
                return False, f"active lease {lease.get('run_id')} for {goal}"
    return True, ""


def check_probe_stripped_env(env: Mapping[str, str]) -> tuple[bool, str]:
    expected = sanitize_probe_launch_env(env)
    if dict(env) != expected:
        return False, "env is not the sanitized launch mapping"
    for key in env:
        if matches_deny(key, DEFAULT_DENY_PATTERNS):
            return False, f"unsanitized env key present: {key}"
    for key in ("SSH_AUTH_SOCK", "SSH_AGENT_PID"):
        if key in env:
            return False, f"forbidden env key present: {key}"
    for key in REQUIRED_ENV_KEYS:
        value = env.get(key, "")
        if not isinstance(value, str) or not value.strip():
            return False, f"missing usable {key}"
        if key == "PATH":
            parts = [part for part in value.split(os.pathsep) if part]
            if not parts:
                return False, "PATH has no entries"
            if not any(Path(part).exists() for part in parts):
                return False, "PATH has no existing entries"
    for key, value in env.items():
        if not isinstance(value, str):
            return False, f"env value for {key} is not a string"
    return True, ""


def build_default_execution_preflight_deps(
    *,
    runner: SubprocessRunner | None = None,
    launch_env: Mapping[str, str] | None = None,
    leases_path: Path | None = None,
    ps_runner: Callable[[list[str]], str] | None = None,
    allow_pids: frozenset[int] | None = None,
) -> "ExecutionPreflightDeps":
    from d9c_live_attribution_probe import ExecutionPreflightDeps

    run = runner or _subprocess_runner
    if launch_env is None:
        env = sanitize_probe_launch_env(None)
    else:
        env = dict(launch_env)

    def closure(drv_path: str, closure_runner: object) -> tuple[bool, str]:
        effective = closure_runner if callable(closure_runner) else run
        return check_probe_closed_closure(drv_path, effective, env=env)  # type: ignore[arg-type]

    return ExecutionPreflightDeps(
        check_resources=lambda: check_probe_resources(launch_env=env),
        check_closed_closure=closure,
        check_sandbox_config=lambda: check_probe_sandbox_config(runner=run, env=env),
        check_no_concurrent_heavy_job=lambda: check_probe_no_concurrent_heavy_job(
            leases_path=leases_path,
            evidence_root=ROOT / "oracle/0001/evidence",
            ps_runner=ps_runner,
            allow_pids=allow_pids,
            launch_env=env,
        ),
        check_stripped_env=lambda candidate: check_probe_stripped_env(candidate),
    )
