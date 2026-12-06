#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed default execution preflight hooks for D9c live attribution probe."""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Mapping, Sequence

from agent_env import DEFAULT_DENY_PATTERNS, matches_deny, sanitize_env
from d9c_subprocess_budget import (
    BoundedSubprocessResult,
    ObserverBudgetExceeded,
    PreflightDeadline,
    PreflightDeadlineExceeded,
    bounded_ps_output_for_deadline,
)

ROOT = Path(__file__).resolve().parents[1]


def _preflight_hold_if_expired(
    preflight_deadline: PreflightDeadline,
    *,
    stage: str,
    monotonic_now: Callable[[], float],
) -> tuple[bool, str] | None:
    if preflight_deadline.expired(monotonic_now()):
        return False, f"preflight deadline exceeded during {stage}"
    return None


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
# Precompiled once at import: per-call `re.search(rf"...")` became a dict
# lookup + precompiled match, with byte-identical patterns and flags.
_VM_PAGE_SIZE_RE = re.compile(r"page size of (\d+) bytes")
_VM_COUNTER_RES = {
    label: re.compile(rf"^{re.escape(label)}:\s+([0-9.]+)", re.MULTILINE)
    for label in REQUIRED_VM_STAT_COUNTERS
}
_PS_SAMPLE_RE = re.compile(r"(\d+)\s+(\S+)(?:\s+(.*))?$")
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
    cmd: Sequence[str],
    *,
    env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] | None = None,
) -> object:
    from d9c_subprocess_budget import run_preflight_subprocess

    return run_preflight_subprocess(
        cmd,
        deadline=preflight_deadline,
        env=resolve_subprocess_env(env),
        monotonic_now=monotonic_now or time.monotonic,
    )


def physical_memory_used_fraction(
    *,
    launch_env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> float | None:
    """Return fraction of physical memory under pressure, or None if unknown."""
    if preflight_deadline.expired(monotonic_now()):
        return None
    try:
        total_pages = os.sysconf("SC_PHYS_PAGES")
        page_size = os.sysconf("SC_PAGE_SIZE")
        total = float(total_pages * page_size)
    except (ValueError, OSError, AttributeError):
        return None
    if total <= 0:
        return None
    try:
        from d9c_subprocess_budget import run_preflight_subprocess

        proc = run_preflight_subprocess(
            ["vm_stat"],
            deadline=preflight_deadline,
            env=resolve_subprocess_env(launch_env),
            monotonic_now=monotonic_now,
        )
        out = proc.stdout or ""
    except (OSError, subprocess.SubprocessError, PreflightDeadlineExceeded):
        return None
    page_line = _VM_PAGE_SIZE_RE.search(out)
    if page_line:
        page_size = int(page_line.group(1))

    def page_count(label: str) -> float | None:
        match = _VM_COUNTER_RES[label].search(out)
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
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    if preflight_deadline.expired(monotonic_now()):
        return False, "preflight deadline exceeded before resource check"
    used = physical_memory_used_fraction(
        launch_env=launch_env,
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )
    if used is None:
        return False, "memory usage unavailable"
    if used >= memory_hard_fraction:
        return False, f"memory hard cap exceeded ({used:.1%} >= {memory_hard_fraction:.0%})"
    if used >= memory_stop_fraction:
        return False, f"memory stop threshold exceeded ({used:.1%} >= {memory_stop_fraction:.0%})"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="disk_usage", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    usage = shutil.disk_usage(root or ROOT)
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="disk_usage", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if usage.free < disk_free_soft_bytes:
        return False, f"disk free below soft threshold ({usage.free} < {disk_free_soft_bytes})"
    return True, ""


def check_probe_closed_closure(
    drv_path: str,
    *,
    env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    if preflight_deadline.expired(monotonic_now()):
        return False, "preflight deadline exceeded before closed closure"
    try:
        proc = _invoke_subprocess_runner(
            ["nix", "path-info", "--recursive", "--offline", drv_path],
            env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
    except (OSError, subprocess.SubprocessError, PreflightDeadlineExceeded) as exc:
        return False, f"closed closure query failed: {exc}"
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "path-info recursive failed").strip()
        return False, detail
    if not (proc.stdout or "").strip():
        return False, "closed closure empty"
    return True, ""


# Pinned argv tokens that make sandbox=true effective for the supervised capture
# without mutating host-wide Nix configuration.
NIX_SANDBOX_TRUE_OPTION_ARGV: tuple[str, ...] = ("--option", "sandbox", "true")


def argv_includes_nix_sandbox_true(client_argv: Sequence[str] | None) -> bool:
    if not client_argv:
        return False
    argv = list(client_argv)
    # Slice-free adjacent-triple scan: identical adjacency semantics with no
    # per-index 3-element list allocation.
    for index in range(len(argv) - 2):
        if (
            argv[index] == NIX_SANDBOX_TRUE_OPTION_ARGV[0]
            and argv[index + 1] == NIX_SANDBOX_TRUE_OPTION_ARGV[1]
            and argv[index + 2] == NIX_SANDBOX_TRUE_OPTION_ARGV[2]
        ):
            return True
    return False


def show_config_argv_for_client(client_argv: Sequence[str] | None) -> list[str]:
    """Build ``nix show-config`` argv matching the launch's effective sandbox options."""
    cmd = ["nix", "show-config"]
    if argv_includes_nix_sandbox_true(client_argv):
        cmd.extend(NIX_SANDBOX_TRUE_OPTION_ARGV)
    return cmd


def check_probe_sandbox_config(
    *,
    env: Mapping[str, str] | None = None,
    client_argv: Sequence[str] | None = None,
    require_sandbox_true_option: bool = False,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    if preflight_deadline.expired(monotonic_now()):
        return False, "preflight deadline exceeded before sandbox config"
    if require_sandbox_true_option and not argv_includes_nix_sandbox_true(client_argv):
        return (
            False,
            "client argv missing adjacent --option sandbox true "
            "(required for effective sandbox without host-wide nix config change)",
        )
    cmd = show_config_argv_for_client(client_argv)
    try:
        proc = _invoke_subprocess_runner(
            cmd,
            env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
    except (OSError, subprocess.SubprocessError, PreflightDeadlineExceeded) as exc:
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


# Evidence supervise.pid files are long-lived historical artifacts. A recycled
# host PID (e.g. macOS helpers) must not count as a concurrent supervised job.
_SUPERVISED_PID_MARKERS = (
    "nix-build",
    "nix build",
    "hadrian",
    "supervise_nix_build",
    "supervise.py",
    "d9c_live_attribution_probe",
)


def _supervised_evidence_pid_is_active(
    pid: int,
    *,
    launch_env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> bool:
    """True only when pid is alive AND looks like our supervised heavy job.

    Historical ``supervise.pid`` files commonly retain PIDs that the host later
    recycles to unrelated helpers. Prefer false negatives here: a real
    supervised build still surfaces via ``_live_heavy_build_processes``.
    """
    if not _pid_alive(pid):
        return False
    if preflight_deadline.expired(monotonic_now()):
        return False
    try:
        # Local identity check — do not consume the shared preflight subprocess
        # budget (short tests/deadlines otherwise fail-closed into false holds).
        proc = subprocess.run(
            ["ps", "-p", str(pid), "-o", "comm=,args="],
            capture_output=True,
            text=True,
            timeout=2.0,
            check=False,
            env=resolve_subprocess_env(launch_env) if launch_env is not None else None,
        )
    except (OSError, subprocess.TimeoutExpired):
        return False
    if proc.returncode != 0:
        return False
    text = ((proc.stdout or "") + " " + (proc.stderr or "")).lower()
    if not text.strip():
        return False
    return any(marker in text for marker in _SUPERVISED_PID_MARKERS)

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
    match = _PS_SAMPLE_RE.match(stripped)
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
    # First `nix`-named token decides (as before): index-based forward scan
    # with no per-index list slicing.
    first_nix = -1
    for index, token in enumerate(tokens):
        if Path(token).name == "nix":
            first_nix = index
            break
    if first_nix < 0:
        return False
    for ahead in range(first_nix + 1, len(tokens)):
        sub = tokens[ahead]
        if sub == "--":
            break
        if sub == "build":
            return True
    return False


def classify_preflight_ps_output(
    output: str,
    *,
    parse_deadline_monotonic: float,
    monotonic_now: Callable[[], float] = time.monotonic,
    parse_sample: Callable[[str], ProcessSample | None],
    pid_alive: Callable[[int], bool],
    is_heavy_client: Callable[[str, str], bool],
) -> tuple[list[ProcessSample] | None, str]:
    if monotonic_now() >= parse_deadline_monotonic:
        return None, "preflight deadline exceeded before ps classification"
    if not output.strip():
        return None, "process enumeration ps returned empty output"
    try:
        bounded_ps_output_for_deadline(
            output,
            parse_deadline_monotonic=parse_deadline_monotonic,
            monotonic_now=monotonic_now,
        )
    except ObserverBudgetExceeded as exc:
        return None, f"process enumeration ps output bounds exceeded: {exc}"
    live: list[ProcessSample] = []
    for line in output.splitlines():
        if monotonic_now() >= parse_deadline_monotonic:
            return None, "preflight deadline exceeded during ps classification"
        if not line.strip():
            continue
        sample = parse_sample(line)
        if sample is None:
            return None, "process enumeration ps output malformed row"
        if not pid_alive(sample.pid):
            continue
        if is_heavy_client(sample.comm, sample.args):
            live.append(sample)
    if monotonic_now() >= parse_deadline_monotonic:
        return None, "preflight deadline exceeded before ps classification success"
    return live, ""


def _live_heavy_build_processes(
    *,
    launch_env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[list[ProcessSample] | None, str]:
    if preflight_deadline.expired(monotonic_now()):
        return None, "preflight deadline exceeded before process enumeration"

    from d9c_subprocess_budget import ObserverBudgetExceeded, run_preflight_subprocess

    try:
        proc = run_preflight_subprocess(
            ["ps", "-ax", "-o", "pid=,comm=,args="],
            deadline=preflight_deadline,
            env=resolve_subprocess_env(launch_env),
            monotonic_now=monotonic_now,
        )
        out = proc.stdout or ""
    except (OSError, subprocess.SubprocessError, PreflightDeadlineExceeded) as exc:
        detail = f"process enumeration unavailable: {exc}"
        result = getattr(exc, "executor_result", None)
        if isinstance(result, BoundedSubprocessResult):
            detail = f"{detail}; executor_telemetry={result.executor_telemetry()}"
        return None, detail
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "").strip()
        return None, f"process enumeration ps failed: returncode={proc.returncode} {detail}".strip()
    if not out.strip():
        return None, "process enumeration ps returned empty output"
    return classify_preflight_ps_output(
        out,
        parse_deadline_monotonic=preflight_deadline.deadline_monotonic,
        monotonic_now=monotonic_now,
        parse_sample=_parse_ps_sample,
        pid_alive=_pid_alive,
        is_heavy_client=_is_nix_build_client,
    )


def _live_supervised_heavy_jobs(
    *,
    evidence_root: Path | None = None,
    launch_env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> list[tuple[Path, int]]:
    if preflight_deadline.expired(monotonic_now()):
        return []
    root = evidence_root or (ROOT / "oracle/0001/evidence")
    is_dir = root.is_dir()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="supervised_jobs", monotonic_now=monotonic_now
    )
    if hold is not None:
        return []
    if not is_dir:
        return []
    live: list[tuple[Path, int]] = []
    for pid_file in root.glob("*/supervise.pid"):
        hold = _preflight_hold_if_expired(
            preflight_deadline, stage="supervised_jobs", monotonic_now=monotonic_now
        )
        if hold is not None:
            break
        try:
            hold = _preflight_hold_if_expired(
                preflight_deadline, stage="supervised_jobs", monotonic_now=monotonic_now
            )
            if hold is not None:
                break
            pid = int(pid_file.read_text(encoding="utf-8").strip())
        except (OSError, ValueError):
            continue
        hold = _preflight_hold_if_expired(
            preflight_deadline, stage="supervised_jobs", monotonic_now=monotonic_now
        )
        if hold is not None:
            break
        if _supervised_evidence_pid_is_active(
            pid,
            launch_env=launch_env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        ):
            live.append((pid_file, pid))
    return live


def check_probe_no_concurrent_heavy_job(
    *,
    leases_path: Path | None = None,
    evidence_root: Path | None = None,
    allow_pids: frozenset[int] | None = None,
    launch_env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    allowed = allow_pids or frozenset()
    supervised = [
        (path, pid)
        for path, pid in _live_supervised_heavy_jobs(
            evidence_root=evidence_root,
            launch_env=launch_env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
        if pid not in allowed
    ]
    if supervised:
        detail = ", ".join(f"{path.parent.name}:{pid}" for path, pid in supervised[:5])
        return False, f"concurrent supervised heavy jobs: {detail}"
    live_processes, ps_detail = _live_heavy_build_processes(
        launch_env=launch_env,
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )
    if live_processes is None:
        return False, ps_detail
    live = [sample for sample in live_processes if sample.pid not in allowed]
    if live:
        detail = ", ".join(
            f"{sample.pid}:{sample.comm}:{sample.args[:80]}" for sample in live[:5]
        )
        return False, f"concurrent heavy build processes: {detail}"
    path = leases_path or (ROOT / "state/leases.json")
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="leases", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    leases_is_file = path.is_file()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="leases", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if leases_is_file:
        import json

        try:
            hold = _preflight_hold_if_expired(
                preflight_deadline, stage="leases", monotonic_now=monotonic_now
            )
            if hold is not None:
                return hold
            data = json.loads(path.read_text(encoding="utf-8"))
            hold = _preflight_hold_if_expired(
                preflight_deadline, stage="leases_parse", monotonic_now=monotonic_now
            )
            if hold is not None:
                return hold
        except (OSError, json.JSONDecodeError) as exc:
            return False, f"leases unreadable: {exc}"
        for lease in data.get("leases", []):
            hold = _preflight_hold_if_expired(
                preflight_deadline, stage="leases", monotonic_now=monotonic_now
            )
            if hold is not None:
                return hold
            if lease.get("status") != "active":
                continue
            goal = str(lease.get("goal_id", ""))
            if goal.startswith("0020") and "probe" not in goal.lower():
                return False, f"active lease {lease.get('run_id')} for {goal}"
    return True, ""


def check_probe_stripped_env(
    env: Mapping[str, str],
    *,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    expected = sanitize_probe_launch_env(env)
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if dict(env) != expected:
        return False, "env is not the sanitized launch mapping"
    for key in env:
        hold = _preflight_hold_if_expired(
            preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
        )
        if hold is not None:
            return hold
        if matches_deny(key, DEFAULT_DENY_PATTERNS):
            return False, f"unsanitized env key present: {key}"
    for key in ("SSH_AUTH_SOCK", "SSH_AGENT_PID"):
        hold = _preflight_hold_if_expired(
            preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
        )
        if hold is not None:
            return hold
        if key in env:
            return False, f"forbidden env key present: {key}"
    for key in REQUIRED_ENV_KEYS:
        hold = _preflight_hold_if_expired(
            preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
        )
        if hold is not None:
            return hold
        value = env.get(key, "")
        if not isinstance(value, str) or not value.strip():
            return False, f"missing usable {key}"
        if key == "PATH":
            parts = [part for part in value.split(os.pathsep) if part]
            if not parts:
                return False, "PATH has no entries"
            for part in parts:
                hold = _preflight_hold_if_expired(
                    preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
                )
                if hold is not None:
                    return hold
                if Path(part).exists():
                    break
            else:
                return False, "PATH has no existing entries"
    for key, value in env.items():
        hold = _preflight_hold_if_expired(
            preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
        )
        if hold is not None:
            return hold
        if not isinstance(value, str):
            return False, f"env value for {key} is not a string"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="stripped_env", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    return True, ""


def build_default_execution_preflight_deps(
    *,
    launch_env: Mapping[str, str] | None = None,
    leases_path: Path | None = None,
    allow_pids: frozenset[int] | None = None,
    client_argv: Sequence[str] | None = None,
    require_sandbox_true_option: bool = False,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> "ExecutionPreflightDeps":
    from d9c_live_attribution_probe import ExecutionPreflightDeps

    if launch_env is None:
        env = sanitize_probe_launch_env(None)
    else:
        env = dict(launch_env)

    def closure(drv_path: str, _closure_runner: object = None) -> tuple[bool, str]:
        return check_probe_closed_closure(
            drv_path,
            env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )

    return ExecutionPreflightDeps(
        check_resources=lambda: check_probe_resources(
            launch_env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        ),
        check_closed_closure=closure,
        check_sandbox_config=lambda: check_probe_sandbox_config(
            env=env,
            client_argv=client_argv,
            require_sandbox_true_option=require_sandbox_true_option,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        ),
        check_no_concurrent_heavy_job=lambda: check_probe_no_concurrent_heavy_job(
            leases_path=leases_path,
            evidence_root=ROOT / "oracle/0001/evidence",
            allow_pids=allow_pids,
            launch_env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        ),
        check_stripped_env=lambda candidate: check_probe_stripped_env(
            candidate,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        ),
    )
