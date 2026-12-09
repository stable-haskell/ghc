#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Continuous sliding-window fleet wave runner with auto provider cascade.

Reads tasks from a JSONL backlog and keeps ``--max-slots`` concurrent
workers busy in isolated sparse worktrees: the instant any slot finishes,
the next non-conflicting backlog task is launched (no wave barrier).

Provider cascade on quota/rate-limit signatures::

    muse (muse-spark-1.3) -> claude (sonnet-5.5) -> grok (grok-4.7)

The active provider and failover timestamp persist in
``.build/fleet/provider_state.json``; an hourly probe window fails back
to ``muse-spark-1.3`` once quota resets.

Usage::

    python3 scripts/fleet_wave_runner.py
    python3 scripts/fleet_wave_runner.py --max-slots 14 --dry-run
    python3 scripts/fleet_wave_runner.py --backlog .build/fleet/backlog.jsonl

Backlog format (one JSON object per line)::

    {"id": "t1", "branch": "feat/x", "sparse_dirs": ["src"],
     "prompt_file": "/tmp/p1.md", "verify_cmd": "make check",
     "owned_paths": ["src/foo"], "priority": 5}
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import os
import shutil
import signal
import subprocess
import sys
import time
from pathlib import Path
from typing import Any, Callable, Dict, List, Optional, Tuple

REPO_ROOT = Path(__file__).resolve().parents[1]
if str(REPO_ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "scripts"))

DEFAULT_BACKLOG = ".build/fleet/backlog.jsonl"
DEFAULT_GOLDEN_BUILD = ".build/fleet/golden-build"
DEFAULT_PROVIDER_STATE = ".build/fleet/provider_state.json"
DEFAULT_WORKTREE_ROOT = ".build/fleet/worktrees"
DEFAULT_POOL_ROOT = ".build/fleet/pool"
DEFAULT_STATUS_JSON = ".build/fleet/status.json"
DEFAULT_DAEMON_LOG = ".build/fleet/wave_runner.log"
HARVEST_SCRIPT = "scripts/fleet_harvest.py"
COORDINATOR_ROLE = "jvm-ghc-hydrogen-coordinator"

PROVIDER_ORDER: Tuple[str, ...] = ("muse", "claude", "grok")
PROVIDER_MODELS: Dict[str, str] = {
    "muse": "muse-ember-1.1",
    "claude": "sonnet-5.5",
    "grok": "grok-4.7",
}
DEFAULT_MUSE_REASONING_EFFORT = "medium"
VALID_MUSE_EFFORTS: Tuple[str, ...] = (
    "none", "minimal", "low", "medium", "high", "xhigh", "max", "ultra",
)

# Substrings matched case-insensitively against combined worker output (on rc != 0).
QUOTA_SIGNATURES: Tuple[str, ...] = (
    "quota",
    "quota exhausted",
    "429",
    "rate limit",
    "rate_limit",
    "ratelimit",
    "too many requests",
    "insufficient credits",
)

FAILBACK_PROBE_SECONDS = 3600.0
DEFAULT_SLOT_TIMEOUT_S = 3600
DEFAULT_POLL_INTERVAL_S = 5.0
SUBPROCESS_TIMEOUT_S = 240.0


class BacklogError(ValueError):
    """Raised when the backlog file or a task entry is malformed."""


# Note [Owned-path overlap]: owned paths conflict on equality or on
# directory-prefix containment (``src/a`` owns ``src/a/b``), because two
# workers in nested directories still share files. A plain equality
# check would wrongly admit nested overlaps.


def normalize_path(p: str) -> str:
    """Normalize an owned path for overlap comparison (fail-closed)."""
    raw = str(p or "").strip()
    if not raw:
        return ""
    norm = os.path.normpath(raw)
    if norm == "." or norm.startswith(".."):
        return ""
    return norm


def paths_overlap(a: List[str], b: List[str]) -> bool:
    """Return True when any path in *a* overlaps any path in *b*."""
    na = [normalize_path(p) for p in a]
    nb = [normalize_path(p) for p in b]
    na = [p for p in na if p]
    nb = [p for p in nb if p]
    for x in na:
        for y in nb:
            if x == y or x.startswith(y + "/") or y.startswith(x + "/"):
                return True
    return False


def validate_task(obj: Any, lineno: int) -> Dict[str, Any]:
    """Validate one backlog entry; raise BacklogError when malformed."""
    if not isinstance(obj, dict):
        raise BacklogError("line %d: task must be a JSON object" % lineno)
    task_id = obj.get("id")
    branch = obj.get("branch")
    if not isinstance(task_id, str) or not task_id.strip():
        raise BacklogError("line %d: task 'id' must be a non-empty string" % lineno)
    if not isinstance(branch, str) or not branch.strip():
        raise BacklogError("line %d: task 'branch' must be a non-empty string" % lineno)
    prompt_file = obj.get("prompt_file")
    prompt = obj.get("prompt")
    if prompt_file is not None and (not isinstance(prompt_file, str) or not prompt_file.strip()):
        raise BacklogError("line %d: 'prompt_file' must be a non-empty string" % lineno)
    if prompt is not None and not isinstance(prompt, str):
        raise BacklogError("line %d: 'prompt' must be a string" % lineno)
    if prompt_file is None and (prompt is None or not prompt.strip()):
        raise BacklogError("line %d: task needs 'prompt_file' or non-empty 'prompt'" % lineno)
    sparse_dirs = obj.get("sparse_dirs", [])
    if not isinstance(sparse_dirs, list) or not all(isinstance(d, str) for d in sparse_dirs):
        raise BacklogError("line %d: 'sparse_dirs' must be a list of strings" % lineno)
    owned_paths = obj.get("owned_paths", [])
    if not isinstance(owned_paths, list) or not all(isinstance(d, str) for d in owned_paths):
        raise BacklogError("line %d: 'owned_paths' must be a list of strings" % lineno)
    if not [p for p in owned_paths if normalize_path(p)]:
        raise BacklogError("line %d: 'owned_paths' must hold at least one valid path" % lineno)
    priority = obj.get("priority", 0)
    if isinstance(priority, bool) or not isinstance(priority, (int, float)):
        raise BacklogError("line %d: 'priority' must be a number" % lineno)
    verify_cmd = obj.get("verify_cmd", "")
    if verify_cmd is not None and not isinstance(verify_cmd, str):
        raise BacklogError("line %d: 'verify_cmd' must be a string" % lineno)
    task_model = obj.get("model")
    if task_model is not None and (not isinstance(task_model, str) or not task_model.strip()):
        raise BacklogError("line %d: 'model' must be a non-empty string" % lineno)
    effort = obj.get("reasoning_effort")
    if effort is not None:
        if not isinstance(effort, str) or effort.strip() not in VALID_MUSE_EFFORTS:
            raise BacklogError("line %d: invalid 'reasoning_effort' %r" % (lineno, effort))
    out: Dict[str, Any] = {
        "id": task_id.strip(),
        "branch": branch.strip(),
        "sparse_dirs": [d.strip() for d in sparse_dirs if d.strip()],
        "prompt_file": prompt_file.strip() if isinstance(prompt_file, str) else None,
        "prompt": prompt,
        "verify_cmd": verify_cmd or "",
        "owned_paths": [p.strip() for p in owned_paths if isinstance(p, str) and p.strip()],
        "priority": priority,
    }
    if isinstance(task_model, str):
        out["model"] = task_model.strip()
    if isinstance(effort, str):
        out["reasoning_effort"] = effort.strip()
    return out


def load_backlog(path: str | Path) -> List[Dict[str, Any]]:
    """Load and priority-sort backlog tasks; fail closed on malformed input."""
    bp = Path(path)
    if not bp.is_file():
        raise BacklogError("backlog not found: %s" % path)
    tasks: List[Dict[str, Any]] = []
    seen: set = set()
    with open(bp, "r", encoding="utf-8") as fh:
        for lineno, line in enumerate(fh, start=1):
            if not line.strip():
                continue
            try:
                obj = json.loads(line)
            except ValueError as exc:
                raise BacklogError("line %d: invalid JSON: %s" % (lineno, exc))
            task = validate_task(obj, lineno)
            if task["id"] in seen:
                raise BacklogError("line %d: duplicate task id %r" % (lineno, task["id"]))
            seen.add(task["id"])
            tasks.append(task)
    tasks.sort(key=lambda t: (-float(t["priority"]), t["id"]))
    return tasks


def task_conflicts(task: Dict[str, Any], active: List[Dict[str, Any]]) -> bool:
    """Return True when *task* overlaps any active task's owned paths."""
    owned = task.get("owned_paths", [])
    for other in active:
        if paths_overlap(owned, other.get("owned_paths", [])):
            return True
    return False


def find_launchable_index(
    pending: List[Dict[str, Any]], active: List[Dict[str, Any]]
) -> Optional[int]:
    """Return the first pending index launchable under the disjoint guard."""
    for i, task in enumerate(pending):
        if not task_conflicts(task, active):
            return i
    return None


def is_quota_failure(output: str) -> bool:
    """Detect quota/rate-limit signatures (case-insensitive)."""
    low = str(output or "").lower()
    for sig in QUOTA_SIGNATURES:
        if sig in low:
            return True
    return False


def cascade_next(failed_provider: str) -> Optional[str]:
    """Return the next fallback provider after *failed_provider*, if any."""
    try:
        idx = PROVIDER_ORDER.index(failed_provider)
    except ValueError:
        return None
    if idx + 1 < len(PROVIDER_ORDER):
        return PROVIDER_ORDER[idx + 1]
    return None


def build_provider_command(
    provider: str, task: Dict[str, Any], slot_timeout_s: int
) -> List[str]:
    """Build the worker argv for *provider* (wrapped in ``timeout``)."""
    if provider not in PROVIDER_MODELS:
        raise ValueError("unknown provider: %r" % provider)
    model = PROVIDER_MODELS[provider]
    timeout_s = str(int(slot_timeout_s))
    prompt_file = task.get("prompt_file")
    if prompt_file:
        prompt_args = ["--prompt-file", str(prompt_file)]
    else:
        prompt_args = ["--prompt", str(task.get("prompt") or "")]
    if provider == "muse":
        task_model = str(task.get("model") or "").strip() or model
        effort = str(
            task.get("reasoning_effort") or DEFAULT_MUSE_REASONING_EFFORT
        ).strip()
        if effort not in VALID_MUSE_EFFORTS:
            raise ValueError("invalid reasoning_effort: %r" % effort)
        return [
            "timeout", timeout_s, "muse", "exec", "--yolo",
            "--parallel-tool-calls", "--model", task_model,
            "--contributor-mode", "on", "--reasoning-effort", effort,
        ] + prompt_args
    if provider == "claude":
        return ["timeout", timeout_s, "claude", "--model", model] + prompt_args
    return ["timeout", timeout_s, "grok", "--model", model] + prompt_args


def load_provider_state(path: str | Path) -> Dict[str, Any]:
    """Load provider state; fail closed to primary ``muse`` on any error."""
    try:
        raw = Path(path).read_text(encoding="utf-8")
        obj = json.loads(raw)
    except (OSError, ValueError):
        return {"active_provider": "muse", "failover_ts": 0.0}
    if not isinstance(obj, dict):
        return {"active_provider": "muse", "failover_ts": 0.0}
    provider = obj.get("active_provider", "muse")
    if provider not in PROVIDER_MODELS:
        provider = "muse"
    try:
        ts = float(obj.get("failover_ts", 0.0))
    except (TypeError, ValueError):
        ts = 0.0
    return {"active_provider": provider, "failover_ts": ts}


def save_provider_state(path: str | Path, provider: str, failover_ts: float) -> None:
    """Persist provider state (best effort; never raises)."""
    try:
        parent = Path(path).parent
        parent.mkdir(parents=True, exist_ok=True)
        tmp = Path(str(path) + ".tmp")
        tmp.write_text(
            json.dumps({"active_provider": provider, "failover_ts": float(failover_ts)}),
            encoding="utf-8",
        )
        os.replace(str(tmp), str(path))
    except OSError:
        pass


def resolve_active_provider(
    state_path: str | Path, now: float | None = None
) -> str:
    """Return the provider to try first, failing back hourly to ``muse``."""
    moment = time.time() if now is None else float(now)
    state = load_provider_state(state_path)
    active = state["active_provider"]
    if active != "muse" and moment - float(state["failover_ts"]) >= FAILBACK_PROBE_SECONDS:
        save_provider_state(state_path, "muse", 0.0)
        return "muse"
    return active


def record_failover(state_path: str | Path, provider: str, now: float | None = None) -> None:
    """Persist a failover event to *provider* at *now*."""
    moment = time.time() if now is None else float(now)
    save_provider_state(state_path, provider, moment)


def sanitize_name(name: str) -> str:
    """Sanitize a branch/task id into a safe worktree directory name."""
    out: List[str] = []
    for ch in str(name or "").strip():
        if ch.isalnum() or ch in ("-", "_", "."):
            out.append(ch)
        else:
            out.append("-")
    text = "".join(out).strip(".-") or "task"
    return text[:80]


def create_worktree(
    repo_root: str | Path,
    branch: str,
    worktree_path: str | Path,
    sparse_dirs: List[str],
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
) -> bool:
    """Create an isolated sparse worktree; return False on any failure."""
    if not branch.strip():
        return False
    wt = str(worktree_path)
    try:
        has_branch = subprocess.run(
            ["git", "show-ref", "--verify", "--quiet", f"refs/heads/{branch}"],
            capture_output=True, text=True,
            timeout=timeout_s, check=False, cwd=str(repo_root),
        ).returncode == 0
    except (OSError, subprocess.TimeoutExpired, ValueError):
        has_branch = False
    if Path(wt).exists():
        remove_worktree(repo_root, wt, timeout_s=timeout_s)
    add_cmd = (
        ["git", "worktree", "add", "--no-checkout", wt, branch]
        if has_branch
        else ["git", "worktree", "add", "--no-checkout", "-b", branch, wt, "HEAD"]
    )
    cmds = [add_cmd]
    if sparse_dirs:
        cmds.append(["git", "-C", wt, "sparse-checkout", "init", "--cone"])
        cmds.append(["git", "-C", wt, "sparse-checkout", "set"] + list(sparse_dirs))
    cmds.append(["git", "-C", wt, "checkout", "--quiet", branch])
    try:
        for cmd in cmds:
            proc = subprocess.run(
                cmd, capture_output=True, text=True,
                timeout=timeout_s, check=False, cwd=str(repo_root),
            )
            if proc.returncode != 0:
                return False
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False
    return True


def remove_worktree(
    repo_root: str | Path,
    worktree_path: str | Path,
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
) -> bool:
    """Remove a worktree (best effort; never raises)."""
    try:
        proc = subprocess.run(
            ["git", "worktree", "remove", "--force", str(worktree_path)],
            capture_output=True, text=True,
            timeout=timeout_s, check=False, cwd=str(repo_root),
        )
        return proc.returncode == 0
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


# Note [Warm pool slots (Speed S2)]: persistent reusable worktrees under
# ``.build/fleet/pool/slot-NN`` eliminate the sequential ``git worktree
# add`` + ``git checkout`` startup cost. A valid slot is recycled in
# ``< 1s`` via ``checkout -f -B`` + ``clean -fdx -e .build`` +
# ``sparse-checkout set``; missing slots are initialized in parallel.
# Pool worktrees are never deleted after a task finishes.


def pool_slot_path(pool_root: str | Path, index: int) -> Path:
    """Return the path for pool slot *index* (0-based -> slot-NN)."""
    return Path(pool_root) / ("slot-%02d" % (int(index) + 1))


def is_pool_slot_valid(
    slot_path: str | Path,
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
    _run: Callable[..., Any] | None = None,
) -> bool:
    """Return True when *slot_path* is a usable git worktree directory."""
    p = Path(slot_path)
    # Note [Corrupt slot refusal]: a non-directory at a slot path (file,
    # symlink-to-file, broken link) is never a worktree -> refuse closed.
    if not p.exists() or not p.is_dir():
        return False
    run = _run or subprocess.run
    try:
        proc = run(
            ["git", "-C", str(p), "rev-parse", "--is-inside-work-tree"],
            capture_output=True, text=True,
            timeout=timeout_s, check=False,
        )
        return bool(proc is not None and getattr(proc, "returncode", 1) == 0)
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


def recycle_pool_slot(
    repo_root: str | Path,
    slot_path: str | Path,
    branch: str,
    sparse_dirs: List[str],
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
    _run: Callable[..., Any] | None = None,
) -> bool:
    """Recycle an existing pool slot for *branch*; False on any failure."""
    if not str(branch or "").strip():
        return False
    p = Path(slot_path)
    if p.exists() and not p.is_dir():
        return False
    if not is_pool_slot_valid(p, timeout_s=timeout_s, _run=_run):
        return False
    run = _run or subprocess.run
    base_ref = "HEAD"
    if _run is None:
        try:
            chk = run(
                ["git", "-C", str(repo_root), "show-ref", "--verify", "--quiet", "refs/heads/master"],
                capture_output=True, text=True, timeout=timeout_s, check=False,
            )
            if chk is not None and getattr(chk, "returncode", 1) == 0:
                base_ref = "master"
        except (OSError, subprocess.TimeoutExpired, ValueError):
            pass
    cmds: List[List[str]] = [
        ["git", "-C", str(p), "checkout", "-f", "-B", branch.strip(), base_ref],
        ["git", "-C", str(p), "clean", "-fdx", "-e", ".build"],
    ]
    cone_dirs = [
        str(d).strip()
        for d in sparse_dirs
        if str(d or "").strip() and not (Path(repo_root) / str(d).strip()).is_file()
    ]
    if cone_dirs:
        cmds.append(
            ["git", "-C", str(p), "sparse-checkout", "set", "--cone"] + cone_dirs
        )
    try:
        for cmd in cmds:
            proc = run(
                cmd, capture_output=True, text=True,
                timeout=timeout_s, check=False, cwd=str(repo_root),
            )
            if proc is None or getattr(proc, "returncode", 1) != 0:
                return False
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False
    return True


def init_pool_slot(
    repo_root: str | Path,
    slot_path: str | Path,
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
    _run: Callable[..., Any] | None = None,
) -> bool:
    """Initialize one missing pool slot; False on any failure."""
    run = _run or subprocess.run
    cmds = [
        ["git", "worktree", "add", "--no-checkout", str(slot_path), "HEAD"],
        ["git", "-C", str(slot_path), "sparse-checkout", "init", "--cone"],
    ]
    try:
        for cmd in cmds:
            proc = run(
                cmd, capture_output=True, text=True,
                timeout=timeout_s, check=False, cwd=str(repo_root),
            )
            if proc is None or getattr(proc, "returncode", 1) != 0:
                return False
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False
    return True


def ensure_pool_slots(
    repo_root: str | Path,
    pool_root: str | Path,
    slots: int,
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
    _run: Callable[..., Any] | None = None,
    _init: Callable[..., bool] | None = None,
) -> bool:
    """Initialize every missing pool slot in parallel; True when all ready."""
    total = int(slots)
    if total < 1:
        return False
    init = _init or (lambda rr, wt: init_pool_slot(rr, wt, timeout_s, _run))
    missing = [
        i for i in range(total)
        if not Path(pool_slot_path(pool_root, i)).is_dir()
    ]
    if not missing:
        return True
    try:
        Path(pool_root).mkdir(parents=True, exist_ok=True)
    except OSError:
        return False
    ok = True
    workers = max(1, min(4, total))
    with concurrent.futures.ThreadPoolExecutor(max_workers=workers) as ex:
        futs = {
            ex.submit(init, repo_root, pool_slot_path(pool_root, i)): i
            for i in missing
        }
        for fut in concurrent.futures.as_completed(futs):
            try:
                if not fut.result():
                    ok = False
            except (OSError, ValueError, RuntimeError):
                ok = False
    return ok


def warm_clone_build(
    golden_dir: str | Path,
    worktree_path: str | Path,
    timeout_s: float = SUBPROCESS_TIMEOUT_S,
) -> bool:
    """CoW-clone the golden ``.build`` dir into the worktree (APFS fast path).

    Returns True when warm, False when skipped (golden dir absent) or when
    the clone failed (caller falls back to a cold start).
    """
    golden = Path(golden_dir)
    if not golden.is_dir():
        return False
    dest = Path(worktree_path) / ".build"
    try:
        if dest.exists():
            return True
        dest.parent.mkdir(parents=True, exist_ok=True)
        cp = Path("/bin/cp")
        if cp.is_file() and os.access(str(cp), os.X_OK):
            proc = subprocess.run(
                [str(cp), "-Rc", str(golden), str(dest)],
                capture_output=True, text=True,
                timeout=timeout_s, check=False,
            )
            if proc.returncode == 0 and dest.exists():
                return True
            # Fall through to shutil fallback when /bin/cp is missing,
            # unsupported, or failed.
            try:
                if dest.exists():
                    shutil.rmtree(str(dest), ignore_errors=True)
            except OSError:
                pass
        shutil.copytree(str(golden), str(dest), symlinks=True)
        return dest.exists()
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


def resolve_coordinator_pane(timeout_s: float = 5.0) -> Optional[str]:
    """Resolve the Hydrogen coordinator pane (None when unavailable)."""
    try:
        from scripts import tmux_roles as roles  # type: ignore[import]
    except ImportError:
        try:
            import tmux_roles as roles  # type: ignore[no-redef,import]
        except ImportError:
            return None
    try:
        return roles.resolve_pane(COORDINATOR_ROLE, fallback=None, timeout_s=timeout_s)
    except Exception:
        return None


def resolve_worker_nix_env(
    repo_root: str | Path,
    base_env: Dict[str, str] | None = None,
    timeout_s: float = 60.0,
    _run: Callable[..., Any] | None = None,
) -> Dict[str, str]:
    """Resolve Nix devShell JAVA_HOME/PATH once so workers skip nested ``nix develop``."""
    env = dict(base_env if base_env is not None else os.environ)
    java_home = env.get("JAVA_HOME", "").strip()
    if java_home and (Path(java_home) / "bin" / "javac").is_file() and shutil.which("javac", path=env.get("PATH")):
        return env
    run = _run or subprocess.run
    probe_cmd = [
        "nix", "develop", "--offline", str(repo_root), "--command",
        sys.executable, "-c",
        "import json,os; keys=('JAVA_HOME','PATH','NIX_PROFILES','IN_NIX_SHELL','LD_LIBRARY_PATH'); "
        "print(json.dumps({k:os.environ[k] for k in keys if k in os.environ}))",
    ]
    try:
        proc = run(probe_cmd, capture_output=True, text=True, timeout=timeout_s, check=False)
        if proc is not None and getattr(proc, "returncode", 1) == 0:
            parsed = json.loads(str(getattr(proc, "stdout", "") or "{}"))
            if isinstance(parsed, dict):
                for k, v in parsed.items():
                    if isinstance(v, str) and v:
                        env[k] = v
    except (OSError, subprocess.TimeoutExpired, ValueError):
        pass
    return env


def notify_coordinator(
    message: str,
    timeout_s: float = 5.0,
    _resolve: Callable[[], Optional[str]] | None = None,
    _run: Callable[..., Any] | None = None,
    queue: str = "muse",
    slot: str | None = None,
    rc: int = 0,
) -> bool:
    """Emit one coalesced wakeup event via ``scripts/wake_coordinator.py emit``."""
    text = str(message or "").strip()
    if not text:
        return False
    if _resolve is not None:
        try:
            pane = _resolve()
        except Exception:
            return False
        if not pane:
            return False
    wake_script = REPO_ROOT / "scripts" / "wake_coordinator.py"
    run = _run or subprocess.run
    try:
        proc = run(
            [
                sys.executable, str(wake_script), "emit",
                "--queue", str(queue),
                "--slot", str(slot or text),
                "--rc", str(int(rc)),
            ],
            capture_output=True, text=True, timeout=timeout_s, check=False,
        )
        return bool(proc is not None and getattr(proc, "returncode", 1) == 0)
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return False


def harvest_output_needs_triage(output: str) -> bool:
    """Return True when harvest output asks for manual triage."""
    low = str(output or "").lower()
    return "triage" in low or "manual" in low or "failed" in low


def run_harvest(
    harvest_script: str | Path = HARVEST_SCRIPT,
    timeout_s: float = 300.0,
    _run: Callable[..., Any] | None = None,
    branches: List[str] | None = None,
    repo_root: str | Path | None = None,
) -> Tuple[bool, str]:
    """Invoke fleet_harvest.py; (ok, combined_output). Missing script -> (False, '')."""
    script = Path(harvest_script)
    if not script.is_file():
        anchor = REPO_ROOT / str(harvest_script)
        if not anchor.is_file():
            return (False, "")
        script = anchor
    run = _run or subprocess.run
    cmd = [sys.executable, str(script)]
    if repo_root is not None:
        cmd.extend(["--repo", str(repo_root)])
    for b in (branches or []):
        cmd.extend(["--branch", str(b)])
    try:
        proc = run(
            cmd,
            capture_output=True, text=True, timeout=timeout_s, check=False,
        )
        out = str(getattr(proc, "stdout", "") or "")
        err = str(getattr(proc, "stderr", "") or "")
        combined = (out + "\n" + err).strip()
        return (getattr(proc, "returncode", 1) == 0, combined)
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return (False, "")


class ActiveSlot:
    """One busy worker slot."""

    def __init__(
        self,
        task: Dict[str, Any],
        provider: str,
        worktree: Path,
        process: Any,
        log_path: Path | None = None,
        log_fh: Any = None,
    ) -> None:
        self.task = task
        self.provider = provider
        self.worktree = worktree
        self.process = process
        self.log_path = log_path
        self.log_fh = log_fh


class FleetWaveRunner:
    """Sliding-window queue: refill instantly, serialize overlapping paths."""

    def __init__(
        self,
        *,
        backlog_path: str | Path,
        worktree_root: str | Path,
        golden_build: str | Path,
        provider_state: str | Path,
        max_slots: int = 20,
        low_watermark: int = 6,
        harvest_batch: int = 4,
        auto_harvest: bool = False,
        slot_timeout_s: int = DEFAULT_SLOT_TIMEOUT_S,
        poll_interval_s: float = DEFAULT_POLL_INTERVAL_S,
        dry_run: bool = False,
        repo_root: str | Path = REPO_ROOT,
        pool_mode: bool = True,
        pool_root: str | Path | None = None,
        status_path: str | Path | None = None,
    ) -> None:
        if not 1 <= int(max_slots) <= 24:
            raise ValueError("--max-slots must be in 1..24")
        self.backlog_path = Path(backlog_path)
        self.worktree_root = Path(worktree_root)
        self.golden_build = Path(golden_build)
        self.provider_state = Path(provider_state)
        self.max_slots = int(max_slots)
        self.low_watermark = int(low_watermark)
        self.harvest_batch = int(harvest_batch)
        self.auto_harvest = bool(auto_harvest)
        self.slot_timeout_s = int(slot_timeout_s)
        self.poll_interval_s = float(poll_interval_s)
        self.dry_run = bool(dry_run)
        self.repo_root = Path(repo_root)
        self.pool_mode = bool(pool_mode)
        if pool_root is None:
            pool_root = self.worktree_root.parent / "pool"
        self.pool_root = Path(pool_root)
        if status_path is None:
            status_path = self.worktree_root.parent / "status.json"
        self.status_path = Path(status_path)
        self.pending: List[Dict[str, Any]] = []
        self.active: Dict[str, ActiveSlot] = {}
        self.finished_total = 0
        self.completed_total = 0
        self.failed_total = 0
        self.finished_since_harvest = 0
        self.finished_branches: List[str] = []
        self.low_notified = False
        self._stop = False
        # Note [Warm pool free-list]: indices into pool/slot-NN. A slot is
        # popped on launch and pushed back on reap; pool worktrees persist.
        self._free_slots: List[int] = list(range(self.max_slots))
        self._slot_by_task: Dict[str, int] = {}
        self._seen_task_ids: set[str] = set()
        self._backlog_sig: tuple[int, int] | None = None
        self._worker_env: Dict[str, str] | None = None
        # Note [Injectable spawn]: tests pass a fake ``_spawn`` to
        # ``launch_task``; it is remembered so quota-cascade relaunches
        # inside ``reap_finished`` reuse it instead of forking a real
        # worker. Production always falls back to ``subprocess.Popen``.
        self._default_spawn: Callable[..., Any] | None = None

    def request_stop(self) -> None:
        """Ask the run loop to shut down cleanly after this cycle."""
        self._stop = True

    def load(self) -> List[Dict[str, Any]]:
        """Load backlog into the pending queue."""
        tasks = load_backlog(self.backlog_path)
        self.pending = tasks
        self._seen_task_ids = {t["id"] for t in tasks}
        try:
            st = self.backlog_path.stat()
            self._backlog_sig = (int(st.st_mtime_ns), int(st.st_size))
        except OSError:
            self._backlog_sig = None
        return self.pending

    def reload_backlog_if_changed(self) -> int:
        """Hot-reload newly appended tasks from ``self.backlog_path``."""
        try:
            st = self.backlog_path.stat()
        except OSError:
            return 0
        sig = (int(st.st_mtime_ns), int(st.st_size))
        if sig == self._backlog_sig:
            return 0
        try:
            latest = load_backlog(self.backlog_path)
        except (BacklogError, OSError):
            return 0
        self._backlog_sig = sig
        added = 0
        for task in latest:
            tid = task["id"]
            if tid in self._seen_task_ids or tid in self.active:
                continue
            self._seen_task_ids.add(tid)
            self.pending.append(task)
            added += 1
        if added:
            self.pending.sort(key=lambda t: (-float(t["priority"]), t["id"]))
            self.low_notified = False
        return added

    def active_tasks(self) -> List[Dict[str, Any]]:
        """Return the task dicts of currently busy slots."""
        return [slot.task for slot in self.active.values()]

    def pool_slot(self, index: int) -> Path:
        """Return the persistent worktree path for pool slot *index*."""
        return pool_slot_path(self.pool_root, index)

    def ensure_pool(self) -> bool:
        """Initialize missing pool slots in parallel (pool-mode only)."""
        if not self.pool_mode:
            return True
        return ensure_pool_slots(
            self.repo_root, self.pool_root, self.max_slots,
            timeout_s=SUBPROCESS_TIMEOUT_S,
        )

    def _alloc_slot(self) -> Optional[int]:
        """Pop a free pool slot index, or None when all busy."""
        if not self._free_slots:
            return None
        return self._free_slots.pop(0)

    def _release_slot(self, task_id: str) -> None:
        """Return a task's pool slot to the free list (pool persists)."""
        idx = self._slot_by_task.pop(task_id, None)
        if idx is not None and idx not in self._free_slots:
            self._free_slots.append(idx)
            self._free_slots.sort()

    def worktree_for(self, task: Dict[str, Any]) -> Path:
        """Compute the worktree path for *task* (pool slot when assigned)."""
        if self.pool_mode:
            idx = self._slot_by_task.get(task.get("id", ""))
            if idx is not None:
                return self.pool_slot(idx)
        base = sanitize_name(task["id"]) + "--" + sanitize_name(task["branch"])
        return self.worktree_root / base

    def write_status(self) -> bool:
        """Atomically write live fleet status JSON (best effort)."""
        try:
            state = load_provider_state(self.provider_state)
            provider = str(state.get("active_provider", "muse"))
        except (OSError, ValueError, AttributeError):
            provider = "muse"
        pids: Dict[str, int] = {}
        for tid, slot in self.active.items():
            proc = slot.process
            pid = getattr(proc, "pid", None)
            if isinstance(pid, int) and pid > 0:
                pids[tid] = pid
        payload = {
            "active_slots": sorted(self.active.keys()),
            "pids": pids,
            "completed": int(self.completed_total),
            "failed": int(self.failed_total),
            "finished_total": int(self.finished_total),
            "provider": provider,
            "updated_at": time.time(),
        }
        try:
            self.status_path.parent.mkdir(parents=True, exist_ok=True)
            tmp = Path(str(self.status_path) + ".tmp")
            tmp.write_text(json.dumps(payload, indent=2, sort_keys=True),
                           encoding="utf-8")
            os.replace(str(tmp), str(self.status_path))
            return True
        except (OSError, ValueError, TypeError):
            return False

    def _prepare_worktree(self, task: Dict[str, Any]) -> Tuple[bool, Path, Optional[int]]:
        """Prepare the worktree for *task*; (ok, path, pool_idx or None)."""
        if not self.pool_mode:
            try:
                self.worktree_root.mkdir(parents=True, exist_ok=True)
            except OSError:
                return (False, Path(""), None)
            worktree = self.worktree_root / (
                sanitize_name(task["id"]) + "--" + sanitize_name(task["branch"]))
            if not create_worktree(
                self.repo_root, task["branch"], worktree, task["sparse_dirs"]
            ):
                return (False, worktree, None)
            return (True, worktree, None)
        try:
            self.pool_root.mkdir(parents=True, exist_ok=True)
        except OSError:
            return (False, Path(""), None)
        idx = self._alloc_slot()
        if idx is None:
            return (False, Path(""), None)
        worktree = self.pool_slot(idx)
        if worktree.is_dir():
            ok = recycle_pool_slot(
                self.repo_root, worktree, task["branch"],
                list(task.get("sparse_dirs", [])),
            )
        elif worktree.exists():
            # Note [Corrupt slot refusal]: a file at the slot path is
            # never recycled; free the index and fail closed.
            self._free_slots.append(idx)
            self._free_slots.sort()
            return (False, worktree, None)
        else:
            ok = init_pool_slot(self.repo_root, worktree)
            if ok and [d for d in task.get("sparse_dirs", []) if str(d or "").strip()]:
                ok = recycle_pool_slot(
                    self.repo_root, worktree, task["branch"],
                    list(task.get("sparse_dirs", [])),
                ) if is_pool_slot_valid(worktree) else ok
        if not ok:
            if idx not in self._free_slots:
                self._free_slots.append(idx)
                self._free_slots.sort()
            return (False, worktree, None)
        self._slot_by_task[task["id"]] = idx
        return (True, worktree, idx)

    def _spawn_prepared(
        self,
        task: Dict[str, Any],
        provider: str,
        worktree: Path,
        pool_idx: Optional[int],
        _spawn: Callable[..., Any] | None = None,
    ) -> bool:
        """Spawn *task* inside an already-prepared *worktree*."""
        try:
            cmd = build_provider_command(provider, task, self.slot_timeout_s)
        except ValueError:
            if pool_idx is not None:
                self._release_slot(task["id"])
            return False
        if _spawn is not None:
            self._default_spawn = _spawn
        spawn = _spawn or self._default_spawn or subprocess.Popen
        log_path: Path | None = None
        log_fh: Any = None
        spawn_kw: Dict[str, Any] = {}
        if self._worker_env is not None:
            spawn_kw["env"] = self._worker_env
        try:
            if spawn is subprocess.Popen:
                logs_dir = self.worktree_root / "_logs"
                logs_dir.mkdir(parents=True, exist_ok=True)
                log_path = logs_dir / f"{sanitize_name(task['id'])}.log"
                log_fh = open(log_path, "w", encoding="utf-8")
                # Note [SIGTERM isolation]: start_new_session detaches the
                # worker so a parent-shell SIGTERM never kills live workers.
                proc = spawn(
                    cmd, cwd=str(worktree),
                    stdout=log_fh, stderr=subprocess.STDOUT, text=True,
                    start_new_session=True, **spawn_kw,
                )
            else:
                proc = spawn(
                    cmd, cwd=str(worktree),
                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                    start_new_session=True, **spawn_kw,
                )
        except (OSError, ValueError, TypeError):
            # A fake _spawn in tests may not accept start_new_session/env;
            # retry once without them so injected doubles keep working.
            try:
                if spawn is subprocess.Popen or _spawn is None:
                    raise
                proc = _spawn(
                    cmd, cwd=str(worktree),
                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                )
            except (OSError, ValueError, TypeError):
                if log_fh is not None:
                    try:
                        log_fh.close()
                    except OSError:
                        pass
                if pool_idx is not None:
                    self._release_slot(task["id"])
                return False
            if log_fh is not None:
                try:
                    log_fh.close()
                except OSError:
                    pass
                log_path = None
                log_fh = None
        self.active[task["id"]] = ActiveSlot(
            task, provider, worktree, proc, log_path=log_path, log_fh=log_fh,
        )
        self.write_status()
        return True

    def launch_task(
        self,
        task: Dict[str, Any],
        provider: str,
        _spawn: Callable[..., Any] | None = None,
    ) -> bool:
        """Launch one worker; on dry-run record a placeholder slot."""
        if task["id"] in self.active:
            return False
        if self.dry_run:
            worktree = self.worktree_for(task)
            self.active[task["id"]] = ActiveSlot(task, provider, worktree, None)
            self.write_status()
            return True
        if not self.pool_mode:
            try:
                self.worktree_root.mkdir(parents=True, exist_ok=True)
            except OSError:
                return False
        ok, worktree, pool_idx = self._prepare_worktree(task)
        if not ok:
            return False
        warm_clone_build(self.golden_build, worktree)
        return self._spawn_prepared(task, provider, worktree, pool_idx, _spawn=_spawn)

    def _prepare_and_warm_slot(
        self, task: Dict[str, Any], idx: Optional[int]
    ) -> Tuple[bool, Path, Optional[int]]:
        """Thread-safe worktree checkout + warm CoW clone for a preallocated slot."""
        if not self.pool_mode:
            worktree = self.worktree_root / (
                sanitize_name(task["id"]) + "--" + sanitize_name(task["branch"]))
            if not create_worktree(
                self.repo_root, task["branch"], worktree, task["sparse_dirs"]
            ):
                return (False, worktree, None)
            warm_clone_build(self.golden_build, worktree)
            return (True, worktree, None)
        assert idx is not None
        worktree = self.pool_slot(idx)
        if worktree.is_dir():
            ok = recycle_pool_slot(
                self.repo_root, worktree, task["branch"],
                list(task.get("sparse_dirs", [])),
            )
        elif worktree.exists():
            ok = False
        else:
            ok = init_pool_slot(self.repo_root, worktree)
            if ok and [d for d in task.get("sparse_dirs", []) if str(d or "").strip()]:
                ok = recycle_pool_slot(
                    self.repo_root, worktree, task["branch"],
                    list(task.get("sparse_dirs", [])),
                ) if is_pool_slot_valid(worktree) else ok
        if not ok:
            return (False, worktree, idx)
        warm_clone_build(self.golden_build, worktree)
        return (True, worktree, idx)

    def try_refill(
        self, provider: str, _spawn: Callable[..., Any] | None = None
    ) -> int:
        """Launch launchable tasks until slots are full (parallel worktree prep)."""
        batch: List[Tuple[int, Dict[str, Any]]] = []
        staged_active: List[Dict[str, Any]] = list(self.active_tasks())
        max_add = max(0, self.max_slots - len(self.active))
        if max_add <= 0 or not self.pending:
            return 0
        remaining: List[Dict[str, Any]] = list(self.pending)
        picked_orig: List[Tuple[int, Dict[str, Any]]] = []
        # Identify non-conflicting batch without popping until committed.
        idx_map = list(range(len(self.pending)))
        while len(picked_orig) < max_add:
            idx = find_launchable_index(remaining, staged_active)
            if idx is None:
                break
            orig_i = idx_map.pop(idx)
            task = remaining.pop(idx)
            staged_active.append(task)
            picked_orig.append((orig_i, task))
        if not picked_orig:
            return 0
        # Pop selected items from self.pending cleanly.
        picked_ids = {t["id"] for _, t in picked_orig}
        self.pending = [t for t in self.pending if t["id"] not in picked_ids]

        # Single-task or overridden launch_task (unit tests) falls back cleanly.
        if (
            len(picked_orig) <= 1
            or self.dry_run
            or type(self).launch_task is not FleetWaveRunner.launch_task
            or getattr(self.launch_task, "__func__", None) is not FleetWaveRunner.launch_task
        ):
            launched = 0
            failed_this_pass: List[Tuple[int, Dict[str, Any]]] = []
            for orig_i, task in picked_orig:
                if not self.launch_task(task, provider, _spawn=_spawn):
                    failed_this_pass.append((orig_i, task))
                    continue
                launched += 1
            for orig_i, task in reversed(failed_this_pass):
                self.pending.insert(min(orig_i, len(self.pending)), task)
            return launched

        # Multi-task parallel worktree prep in pool/worktree mode.
        if self.pool_mode:
            try:
                self.pool_root.mkdir(parents=True, exist_ok=True)
            except OSError:
                for orig_i, task in reversed(picked_orig):
                    self.pending.insert(min(orig_i, len(self.pending)), task)
                return 0
        else:
            try:
                self.worktree_root.mkdir(parents=True, exist_ok=True)
            except OSError:
                for orig_i, task in reversed(picked_orig):
                    self.pending.insert(min(orig_i, len(self.pending)), task)
                return 0

        allocated: List[Tuple[int, Dict[str, Any], Optional[int]]] = []
        failed_pre: List[Tuple[int, Dict[str, Any]]] = []
        for orig_i, task in picked_orig:
            if self.pool_mode:
                s_idx = self._alloc_slot()
                if s_idx is None:
                    failed_pre.append((orig_i, task))
                    continue
                allocated.append((orig_i, task, s_idx))
            else:
                allocated.append((orig_i, task, None))

        results: Dict[str, Tuple[bool, Path, Optional[int]]] = {}
        with concurrent.futures.ThreadPoolExecutor(
            max_workers=max(1, min(8, len(allocated)))
        ) as ex:
            fut_map = {
                ex.submit(self._prepare_and_warm_slot, task, s_idx): (orig_i, task, s_idx)
                for orig_i, task, s_idx in allocated
            }
            for fut, (orig_i, task, s_idx) in fut_map.items():
                try:
                    results[task["id"]] = fut.result()
                except (OSError, ValueError, RuntimeError):
                    results[task["id"]] = (False, Path(""), s_idx)

        launched = 0
        for orig_i, task, s_idx in allocated:
            ok, wt, p_idx = results[task["id"]]
            if not ok:
                if p_idx is not None and p_idx not in self._free_slots:
                    self._free_slots.append(p_idx)
                    self._free_slots.sort()
                failed_pre.append((orig_i, task))
                continue
            if p_idx is not None:
                self._slot_by_task[task["id"]] = p_idx
            if not self._spawn_prepared(task, provider, wt, p_idx, _spawn=_spawn):
                failed_pre.append((orig_i, task))
                continue
            launched += 1
        for orig_i, task in reversed(failed_pre):
            self.pending.insert(min(orig_i, len(self.pending)), task)
        return launched

    def _collect_output(self, slot: ActiveSlot) -> str:
        if slot.log_fh is not None:
            try:
                slot.log_fh.flush()
                slot.log_fh.close()
            except OSError:
                pass
            slot.log_fh = None
        if slot.log_path is not None and slot.log_path.is_file():
            try:
                data = slot.log_path.read_text(encoding="utf-8", errors="replace")
                return data[-16384:]
            except OSError:
                return ""
        proc = slot.process
        if proc is None:
            return ""
        try:
            out, _ = proc.communicate(timeout=10)
            return str(out or "")
        except (OSError, subprocess.TimeoutExpired, ValueError):
            return ""

    def handle_finished_slot(self, task_id: str, output: str, returncode: int) -> str:
        """Apply cascade policy to a finished slot; return the action taken."""
        slot = self.active.get(task_id)
        if slot is None:
            return "unknown"
        if returncode != 0 and is_quota_failure(output):
            nxt = cascade_next(slot.provider)
            if nxt is not None:
                record_failover(self.provider_state, nxt)
                return "cascade:%s" % nxt
            return "exhausted"
        if returncode == 0:
            return "done"
        return "failed"

    def reap_finished(self) -> List[Tuple[str, str]]:
        """Reap exited workers; cascade quota failures; return (id, action)."""
        done: List[Tuple[str, str]] = []
        for task_id in list(self.active.keys()):
            slot = self.active[task_id]
            proc = slot.process
            if proc is None:
                continue
            try:
                rc = proc.poll()
            except (OSError, ValueError):
                rc = 1
            if rc is None:
                continue
            output = self._collect_output(slot)
            action = self.handle_finished_slot(task_id, output, int(rc))
            if action.startswith("cascade:"):
                nxt = action.split(":", 1)[1]
                # Free the pool slot before the immediate fallback retry
                # so the relaunched worker can reuse it instantly.
                worktree = slot.worktree
                del self.active[task_id]
                if self.pool_mode:
                    self._release_slot(task_id)
                # Immediate retry of the interrupted task on fallback.
                relaunched = self.launch_task(slot.task, nxt)
                done.append((task_id, "cascade:%s relaunched=%s" % (nxt, relaunched)))
            else:
                worktree = slot.worktree
                del self.active[task_id]
                self.finished_total += 1
                self.finished_since_harvest += 1
                if action == "done":
                    self.completed_total += 1
                    self.finished_branches.append(slot.task["branch"])
                else:
                    self.failed_total += 1
                if self.pool_mode:
                    # Persistent pool worktrees are never deleted; the
                    # slot is simply marked free for instant reuse.
                    self._release_slot(task_id)
                else:
                    remove_worktree(self.repo_root, worktree)
                done.append((task_id, action))
        if done:
            self.write_status()
        return done

    def maybe_notify_or_harvest(self) -> str:
        """Fire low-watermark wakeups and harvest-batch triggers (debounced)."""
        events: List[str] = []
        if len(self.pending) < self.low_watermark and not self.low_notified:
            self.low_notified = True
            if notify_coordinator(
                "fleet: backlog low (%d ready)" % len(self.pending)
            ):
                events.append("notify-low")
            else:
                events.append("notify-low-attempted")
        if self.finished_since_harvest >= max(1, self.harvest_batch):
            self.finished_since_harvest = 0
            branches = list(self.finished_branches)
            self.finished_branches.clear()
            harvest_path = REPO_ROOT / HARVEST_SCRIPT
            if self.auto_harvest and harvest_path.is_file():
                ok, out = (
                    run_harvest(harvest_path, branches=branches, repo_root=self.repo_root)
                    if branches else run_harvest(harvest_path)
                )
                if ok and not harvest_output_needs_triage(out):
                    events.append("harvested")
                else:
                    notify_coordinator("fleet: harvest batch needs triage")
                    events.append("notify-triage")
            else:
                notify_coordinator(
                    "fleet: harvest batch ready (%d finished)" % self.harvest_batch
                )
                events.append("notify-batch")
        return ",".join(events)

    def run(self, max_cycles: int | None = None) -> int:
        """Run until backlog and slots drain (or stop requested)."""
        self.load()
        if self._worker_env is None and not self.dry_run:
            self._worker_env = resolve_worker_nix_env(self.repo_root)
        if self.pool_mode:
            self.ensure_pool()
        self.write_status()
        provider = resolve_active_provider(self.provider_state)
        cycles = 0
        while not self._stop:
            self.reload_backlog_if_changed()
            provider = resolve_active_provider(self.provider_state)
            self.try_refill(provider)
            self.reap_finished()
            # Instant refill: a slot freed above is reused immediately.
            self.try_refill(provider)
            self.maybe_notify_or_harvest()
            self.write_status()
            if not self.pending and not self.active:
                return 0
            cycles += 1
            if max_cycles is not None and cycles >= max_cycles:
                return 0
            time.sleep(self.poll_interval_s)
        return 0

    def shutdown(self) -> None:
        """Terminate live workers (best effort) for clean signal shutdown."""
        for slot in list(self.active.values()):
            proc = slot.process
            if proc is None:
                continue
            try:
                proc.terminate()
            except (OSError, ValueError):
                continue
        deadline = time.time() + 10.0
        for slot in list(self.active.values()):
            proc = slot.process
            if proc is None:
                continue
            try:
                remaining = max(0.0, deadline - time.time())
                proc.wait(timeout=remaining if remaining > 0 else 0)
            except (OSError, subprocess.TimeoutExpired, ValueError):
                try:
                    proc.kill()
                except (OSError, ValueError):
                    pass


def daemonize_runner(
    argv: List[str],
    log_path: str | Path,
    _popen: Callable[..., Any] | None = None,
) -> int:
    """Detach the runner into its own session; print daemon PID, return 0.

    The child re-executes this script without ``--daemon`` in a new
    session (``start_new_session=True``) with stdio redirected to
    *log_path*, so a parent-shell ``SIGTERM`` or timeout never reaches
    it or its workers. Returns the child PID via stdout.
    """
    popen = _popen or subprocess.Popen
    log = Path(log_path)
    try:
        log.parent.mkdir(parents=True, exist_ok=True)
    except OSError:
        pass
    child_argv = [a for a in argv if a != "--daemon"]
    cmd = [sys.executable, str(Path(__file__).resolve())] + child_argv
    try:
        log_fh = open(str(log), "a", encoding="utf-8")
    except OSError:
        return 2
    try:
        proc = popen(
            cmd,
            stdin=subprocess.DEVNULL,
            stdout=log_fh,
            stderr=subprocess.STDOUT,
            close_fds=True,
            start_new_session=True,
        )
        pid = getattr(proc, "pid", 0)
    except (OSError, ValueError):
        try:
            log_fh.close()
        except OSError:
            pass
        return 2
    try:
        log_fh.close()
    except OSError:
        pass
    print("fleet-wave-runner daemon pid=%s log=%s" % (pid, log))
    return 0


def parse_args(argv: List[str] | None = None) -> argparse.Namespace:
    """Parse CLI flags (fail-closed on invalid values)."""
    ap = argparse.ArgumentParser(description="Sliding-window fleet wave runner.")
    ap.add_argument("--backlog", default=DEFAULT_BACKLOG)
    ap.add_argument("--max-slots", "--slots", dest="max_slots", type=int, default=20)
    ap.add_argument("--golden-build", default=DEFAULT_GOLDEN_BUILD)
    ap.add_argument("--provider-state", default=DEFAULT_PROVIDER_STATE)
    ap.add_argument("--worktree-root", default=DEFAULT_WORKTREE_ROOT)
    ap.add_argument("--pool-root", default=DEFAULT_POOL_ROOT)
    ap.add_argument("--status-file", default=DEFAULT_STATUS_JSON)
    ap.add_argument("--daemon-log", default=DEFAULT_DAEMON_LOG)
    ap.add_argument("--pool-mode", dest="pool_mode", action="store_true",
                    default=True,
                    help="Reuse persistent pool/slot-NN worktrees (default ON).")
    ap.add_argument("--no-pool-mode", dest="pool_mode", action="store_false",
                    help="Create one fresh worktree per task (legacy).")
    ap.add_argument("--daemon", action="store_true",
                    help="Detach into a new session and return immediately.")
    ap.add_argument("--low-watermark", type=int, default=6)
    ap.add_argument("--harvest-batch", type=int, default=4)
    ap.add_argument("--auto-harvest", action="store_true")
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--slot-timeout", type=int, default=DEFAULT_SLOT_TIMEOUT_S)
    ap.add_argument("--poll-interval", type=float, default=DEFAULT_POLL_INTERVAL_S)
    args = ap.parse_args(argv)
    if not 1 <= int(args.max_slots) <= 24:
        ap.error("--max-slots must be in 1..24")
    if int(args.low_watermark) < 0:
        ap.error("--low-watermark must be >= 0")
    if int(args.harvest_batch) < 1:
        ap.error("--harvest-batch must be >= 1")
    if int(args.slot_timeout) < 1:
        ap.error("--slot-timeout must be >= 1")
    return args


def main(argv: List[str] | None = None) -> int:
    """CLI entry point."""
    args = parse_args(argv)
    if args.daemon and not args.dry_run:
        return daemonize_runner(list(argv) if argv is not None else sys.argv[1:],
                                args.daemon_log)
    runner = FleetWaveRunner(
        backlog_path=args.backlog,
        worktree_root=args.worktree_root,
        golden_build=args.golden_build,
        provider_state=args.provider_state,
        max_slots=args.max_slots,
        low_watermark=args.low_watermark,
        harvest_batch=args.harvest_batch,
        auto_harvest=args.auto_harvest,
        slot_timeout_s=args.slot_timeout,
        poll_interval_s=args.poll_interval,
        dry_run=args.dry_run,
        pool_mode=args.pool_mode,
        pool_root=args.pool_root,
        status_path=args.status_file,
    )

    def on_signal(signum: int, frame: Any) -> None:
        runner.request_stop()

    try:
        signal.signal(signal.SIGINT, on_signal)
        signal.signal(signal.SIGTERM, on_signal)
    except (OSError, ValueError):
        pass

    if args.dry_run:
        try:
            tasks = runner.load()
        except BacklogError as exc:
            print("error: %s" % exc, file=sys.stderr)
            return 2
        print("dry-run: %d tasks, max-slots=%d" % (len(tasks), runner.max_slots))
        staged = list(tasks)
        fake_active: List[Dict[str, Any]] = []
        order: List[str] = []
        while staged and len(fake_active) < runner.max_slots:
            idx = find_launchable_index(staged, fake_active)
            if idx is None:
                break
            task = staged.pop(idx)
            fake_active.append(task)
            order.append(task["id"])
        print("would-launch: %s" % ", ".join(order))
        if staged:
            rest = ", ".join(t["id"] for t in staged)
            print("deferred: %s" % rest)
        return 0

    try:
        return runner.run()
    except BacklogError as exc:
        print("error: %s" % exc, file=sys.stderr)
        return 2
    finally:
        runner.shutdown()


if __name__ == "__main__":
    raise SystemExit(main())
