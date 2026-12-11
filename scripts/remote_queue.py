#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Persistent server-owned Remote Build & Test Queue (Lane 76).

Stdlib-only, ``fcntl.flock``-atomic job queue that lets the live cockpit
server (``scripts/cockpit_server.py``) feed idle ``aarch64-darwin-*.lan``
build Macs without LLM polling. Default state file::

    /tmp/jvm-ghc-events/remote-queue.json

(override with ``--state-file`` or ``JVM_GHC_REMOTE_QUEUE_FILE``).

Schema (``schema_version: 1``)::

    {"schema_version": 1, "updated_at": ..., "jobs": [
      {"id": "job-0001", "label": ..., "cmd": ...,
       "host_affinity": "any|<host>", "priority": "P0|P1|P2",
       "status": "queued|running|done|done_with_failures|failed|cancelled",
       "assigned_host": null, "remote_log": null,
       "enqueued_at": ..., "started_at": null, "finished_at": null,
       "rc": null, "timeout_s": 3600}]}

Subcommands::

    enqueue --label <name> --cmd <shell_cmd> [--host any|...]
        [--priority P0|P1|P2] [--timeout-s 3600] [--skip-preflight]
    cancel --id <job_id>
    list [--json]
    status [--json]
    dispatch-once --remotes-json <path> [--dry-run]
    complete --id <job_id> --rc <int>

Note [Dispatch launch]: ``dispatch-once`` marks the chosen job ``running``
under the queue lock, then launches it detached via
``scripts/remote_ssh.sh --bg <remote_log> <host> <wrapped_cmd>`` where the
wrapped command applies ``timeout <timeout_s>`` and appends a
``REMOTE_QUEUE_DONE rc=<rc>`` trailer to the remote log. A lightweight
detached local supervisor (``remote_queue.py _supervise ...``, started with
``setsid``/``nohup`` semantics via ``start_new_session=True``) polls the
remote log tail, then records ``complete --id <id> --rc <rc>`` locally and
emits ``scripts/wake_coordinator.py emit --queue builders --slot <host>
--rc <rc> --job <label> --pane %37`` so the coordinator wakes exactly once
per finished builder job.
"""

from __future__ import annotations

import argparse
import contextlib
import fcntl
import json
import math
import os
import re
import shlex
import subprocess
import sys
import tempfile
import time
from pathlib import Path

try:
    from scripts import remote_preflight as _preflight
except ImportError:  # direct-script execution: scripts/ is sys.path[0]
    try:
        import remote_preflight as _preflight  # type: ignore[no-redef]
    except ImportError:
        _preflight = None  # type: ignore[assignment]

REPO = Path(__file__).resolve().parents[1]

REMOTE_HOSTS = (
    "aarch64-darwin-1.lan",
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
    "x86_64-linux-9",
)

# Note [x86_64-linux-9 builder wiring]: the Hetzner NixOS builder joins
# the remote fleet as a directly addressable host (``--host
# x86_64-linux-9``) and as its own single-host dynamic pool
# (``--host linux-pool`` / ``--host any-linux``). ``MAC_POOL_HOSTS``
# stays strictly the Darwin builders so a ``mac-pool``/``any-mac`` job
# can never land on Linux (and ``linux-pool``/``any-linux`` never on a
# Mac): pool eligibility is resolved per affinity family, never shared.
# Note [Mac pool membership (darwin-3/4/5 only)]: ``aarch64-darwin-1.lan``
# is saturated by an Apple VirtualMachine and must remain excluded from
# ``MAC_POOL_HOSTS`` / ``MAC_POOL_DEFAULT``; sharded Pixel campaigns
# (``--shard k/3``) run 3-way across ``aarch64-darwin-{3,4,5}.lan``.
# ``REMOTE_MAC_POOL`` can still narrow per campaign.
MAC_POOL_HOSTS = (
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)
LINUX_POOL_HOSTS = (
    "x86_64-linux-9",
)

PRIORITIES = ("P0", "P1", "P2")
PRIORITY_RANK = {"P0": 0, "P1": 1, "P2": 2}
STATUSES = ("queued", "running", "done", "done_with_failures", "failed",
            "cancelled")
TERMINAL = ("done", "done_with_failures", "failed", "cancelled")

# Note [Dynamic Mac pool (Slice A1)]: jobs enqueued with
# ``host_affinity`` in ``POOL_ALIASES`` ("mac-pool"/"any-mac") stay queued
# under that affinity until dispatch resolves them onto a concrete pool
# host. The default pool is darwin-3/4/5; ``REMOTE_MAC_POOL``
# (comma-separated) overrides it. Dispatch never double-books a host that
# already runs a job, and every candidate must pass the
# ``DEFAULT_MIN_FREE_DISK_GB`` free-disk floor.
MAC_POOL_DEFAULT = MAC_POOL_HOSTS
MAC_POOL_ALIASES = ("mac-pool", "any-mac")
LINUX_POOL_ALIASES = ("linux-pool", "any-linux")
POOL_ALIASES = MAC_POOL_ALIASES + LINUX_POOL_ALIASES
_POOL_ALIASES_SET = frozenset(POOL_ALIASES)
_MAC_POOL_ALIASES_SET = frozenset(MAC_POOL_ALIASES)
_LINUX_POOL_ALIASES_SET = frozenset(LINUX_POOL_ALIASES)

# Note [Smart watchdog liveness (Slice A1)]: a running job older than
# ``STUCK_JOB_THRESHOLD_S`` (120m) is only a ``[STUCK JOB WATCHDOG]``
# candidate after ``probe_job_liveness`` checks TWO independent signals --
# local log mtime growth within ``WATCHDOG_STALL_THRESHOLD_S`` (15m) and a
# bounded remote ``ps`` probe for worker processes. Alert only when both
# agree the job is stalled (or the host is unreachable).
STUCK_JOB_THRESHOLD_S = 7200
WATCHDOG_STALL_THRESHOLD_S = 900
REMOTE_PS_MARKERS = ("runtests", "jvm-unknown", "ghc", "java", "make", "nix")

# Note [Pixel rc=1 auto-ingest (Slice A1)]: a pixel job (label contains
# "pixel" or ``job["pixel_junit"]`` set) exiting ``rc == 1`` with a produced
# ``junit.xml`` path is test failures, NOT an infra crash -- outcome
# ``completed_with_test_failures`` (job ``status`` ``done_with_failures``),
# no ``[SENIOR RCA ESCALATION]``.
# Note [done_with_failures (w254-03)]: Pixel ``rc == 1`` with a produced
# ``junit.xml`` completes as the explicit terminal state
# ``done_with_failures`` (a member of ``TERMINAL``, retained by
# ``_prune_completed`` and counted by ``snapshot``): green ``done`` stays
# reserved for ``rc == 0``, so viewers never mistake a red pixel run for
# a clean build. Non-pixel ``rc != 0`` still completes ``failed``.
PIXEL_JUNIT_JOB_KEYS = ("pixel_junit", "remote_junit", "junit_xml", "junit")

# Note [B3 membership sets]: ``TERMINAL``/``PRIORITIES``/``REMOTE_HOSTS``
# stay tuples because refusal messages render them with ``list(...)`` in a
# fixed order, but every hot ``in`` test below consults the O(1) frozenset
# companions instead of scanning the tuples per job.
_TERMINAL_SET = frozenset(TERMINAL)
_PRIORITIES_SET = frozenset(PRIORITIES)
_REMOTE_HOSTS_SET = frozenset(REMOTE_HOSTS)

SCHEMA_VERSION = 1
DEFAULT_STATE_FILE = "/tmp/jvm-ghc-events/remote-queue.json"
STATE_ENV_VAR = "JVM_GHC_REMOTE_QUEUE_FILE"
MAX_TIMEOUT_S = 21600
# Completed (done/done_with_failures/failed/cancelled) jobs retained for
# cockpit history.
KEEP_COMPLETED = 20
# Coordinator tmux pane woken when a builder job finishes.
WAKE_PANE = "jvm-ghc-hydrogen-coordinator"
# Local dir caching finished-job log tails for instant cockpit viewing.
BUILDER_LOGS_ENV = "JVM_GHC_BUILDER_LOGS"
DEFAULT_BUILDER_LOGS_DIR = "/tmp/jvm-ghc-events/builders/logs"


def builder_logs_dir() -> str:
    """Local dir caching finished-job log tails (env-overridable)."""
    return os.environ.get(BUILDER_LOGS_ENV, DEFAULT_BUILDER_LOGS_DIR)


def cache_remote_log_tail(host: str, remote_log: str, job_id: str,
                          lines: int = 400, timeout_s: int = 10,
                          log_dir: str | None = None) -> str | None:
    """Fetch a remote log tail and cache it locally (never raises).

    Returns the local cache path on success, ``None`` when the fetch or
    write fails. ``job_id`` is basename sanitized so a hostile id can
    never escape *log_dir*.
    """
    import re as _re
    safe_id = _re.sub(r"[^A-Za-z0-9._-]", "_", str(job_id))[:80] or "job"
    dest_dir = log_dir or builder_logs_dir()
    try:
        os.makedirs(dest_dir, exist_ok=True)
        dest = os.path.join(dest_dir, f"{safe_id}.log")
        ssh_script = REPO / "scripts" / "remote_ssh.sh"
        proc = subprocess.run(
            ["timeout", str(timeout_s), str(ssh_script), host,
             f"tail -n {int(lines)} {shlex.quote(remote_log)}"
             " 2>/dev/null || true"],
            cwd=str(REPO), capture_output=True, text=True,
            timeout=timeout_s + 20)
        blob = proc.stdout or ""
        if not blob:
            return None
        tail = blob[-65536:]
        with open(dest, "w", encoding="utf-8", errors="replace") as fh:
            fh.write(tail if tail.endswith("\n") else tail + "\n")
        return dest
    except (OSError, subprocess.SubprocessError, ValueError):
        return None


def resolve_state_file(explicit: str | None = None) -> Path:
    """Resolve the queue state file (explicit > env > default)."""
    if explicit:
        return Path(explicit)
    env = os.environ.get(STATE_ENV_VAR)
    if env:
        return Path(env)
    return Path(DEFAULT_STATE_FILE)


def _empty_state() -> dict:
    return {"schema_version": SCHEMA_VERSION, "updated_at": time.time(),
            "jobs": []}


# Note [Instant cockpit wake push]: ``enqueue``/``complete`` POST a wake
# reason to the cockpit (``POST /api/wake``) so ``remote_daemon``
# dispatches in <2s instead of waiting out its 45s poll fallback. This
# is strictly best-effort: any failure (cockpit down, bad URL, unknown
# scheme) returns ``False`` and never raises, so queue commands never
# slow down or fail because the cockpit is unreachable. Disabled with
# ``GHC_JVM_NO_COCKPIT_WAKE=1``; the target URL override is
# ``GHC_JVM_COCKPIT_WAKE_URL`` (default ``http://127.0.0.1:8787/api/wake``).
def _notify_cockpit_wake(reason: str, url: str | None = None,
                         timeout_s: float = 0.5) -> bool:
    """POST ``{"reason": reason}`` to the cockpit wake endpoint.

    Returns True only when the cockpit answers 2xx; False when wake
    pushes are disabled, the cockpit is down, or anything at all goes
    wrong. Never raises.
    """
    try:
        if os.environ.get("GHC_JVM_NO_COCKPIT_WAKE") == "1":
            return False
        target = (url or os.environ.get("GHC_JVM_COCKPIT_WAKE_URL")
                  or "http://127.0.0.1:8787/api/wake")
        try:
            timeout = float(timeout_s)
        except (TypeError, ValueError):
            timeout = 0.5
        import urllib.request
        data = json.dumps({"reason": str(reason)}).encode("utf-8")
        req = urllib.request.Request(
            target, data=data,
            headers={"Content-Type": "application/json"}, method="POST")
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            try:
                status = int(getattr(resp, "status", 200))
            except (TypeError, ValueError):
                return False
            return 200 <= status < 300
    except Exception:
        return False


class _CorruptState(ValueError):
    """Internal: the state file holds corrupt JSON or an unknown schema.

    Writers translate this into a fail-closed refusal (never a rewrite);
    readers translate it into an empty queue view.
    """


def _lock_path_for(path: Path) -> Path:
    """Sidecar lock file for *path* (the flock lives here, never raises).

    The ``flock`` guards the queue on this sidecar so the data file itself
    can be replaced atomically (temp file + ``os.replace``): truncating
    the live file in place would leave a torn empty/partial file when the
    writer crashes mid-rewrite.  Locking the data-file descriptor instead
    would not exclude a writer that opens the replaced path afterwards,
    so every locked writer and reader below goes through this sidecar.
    """
    return Path(str(path) + ".lock")


def _fsync_dir(directory: str) -> None:
    """Persist a directory entry after a rename (best effort)."""
    try:
        fd = os.open(directory or ".", os.O_RDONLY)
    except OSError:
        return
    try:
        os.fsync(fd)
    except OSError:
        pass
    finally:
        os.close(fd)


def _atomic_write_json(path: Path, state: dict) -> None:
    """Write *state* to *path* atomically (temp file + rename, both fsynced).

    The live path is never truncated, so a crash at any point leaves either
    the previous complete state or the new complete state -- never a torn
    file.  Raises :exc:`OSError` when the temp file, rename, or sync fails.
    """
    directory = str(path.parent) or "."
    os.makedirs(directory, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=directory, prefix=".rq-",
                               suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(json.dumps(state, indent=2, sort_keys=True) + "\n")
            fh.flush()
            os.fsync(fh.fileno())
        os.replace(tmp, path)
        _fsync_dir(directory)
    except Exception:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise


@contextlib.contextmanager
def _locked_state(path: Path, exclusive: bool):
    """Hold the sidecar lock and yield a read-modify-write guard.

    On entry the current state is loaded: a missing file reads as an
    empty queue, while corrupt JSON (or an unknown schema) raises
    :exc:`_CorruptState`.  Call ``guard.commit(state)`` to persist via an
    atomic rename; exiting without ``commit`` leaves the file
    byte-identical.  Raises :exc:`OSError` when the lock or directory is
    unusable (callers fail closed).
    """
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    lock_path = _lock_path_for(path)

    class _Guard:
        def __init__(self) -> None:
            self.state: dict = _empty_state()

        def commit(self, state: dict) -> None:
            state["schema_version"] = SCHEMA_VERSION
            state["updated_at"] = time.time()
            _atomic_write_json(path, state)

    guard = _Guard()
    with open(lock_path, "a+", encoding="utf-8") as lf:
        fcntl.flock(lf, fcntl.LOCK_EX if exclusive else fcntl.LOCK_SH)
        try:
            if path.exists():
                try:
                    with open(path, "r", encoding="utf-8") as fh:
                        data = json.load(fh)
                except (OSError, ValueError) as exc:
                    raise _CorruptState(
                        f"state file {path} holds corrupt JSON") from exc
                if not isinstance(data, dict) or \
                        not isinstance(data.get("jobs"), list):
                    raise _CorruptState(
                        f"state file {path} has an unknown schema")
                guard.state = data
            yield guard
        finally:
            fcntl.flock(lf, fcntl.LOCK_UN)


def _read_state_locked(path: Path) -> dict:
    """Read state under a shared lock; missing/corrupt -> empty queue.

    Corrupt JSON fails closed to an empty queue in memory but is never
    written back by a read-only caller (writers re-validate first and
    refuse to append).
    """
    try:
        with _locked_state(path, exclusive=False) as guard:
            return guard.state
    except (OSError, _CorruptState):
        # Lock file unusable or state corrupt: fail closed to an empty
        # queue view without touching the file.
        return _empty_state()


def _write_state_locked(path: Path, state: dict) -> None:
    """Atomically rewrite state under an exclusive lock."""
    with _locked_state(Path(path), exclusive=True) as guard:
        guard.commit(state)


def _fail(msg: str) -> int:
    print(f"remote_queue: {msg}", file=sys.stderr)
    return 2


def _next_id(jobs: list[dict]) -> str:
    best = 0
    for job in jobs:
        jid = str(job.get("id", ""))
        if jid.startswith("job-"):
            try:
                best = max(best, int(jid[len("job-"):]))
            except ValueError:
                continue
    return f"job-{best + 1:04d}"


def _validate_enqueue(label: str, cmd: str, host: str, priority: str,
                      timeout_s: float) -> str | None:
    if not label or not label.strip():
        return "refusing empty --label"
    if not cmd or not cmd.strip():
        return "refusing empty --cmd"
    if priority not in _PRIORITIES_SET:
        return (f"invalid --priority {priority!r}; "
                f"want one of {list(PRIORITIES)}")
    if host != "any" and host not in _REMOTE_HOSTS_SET \
            and host not in _POOL_ALIASES_SET:
        return (f"invalid --host {host!r}; "
                f"want 'any', one of {list(POOL_ALIASES)}, "
                f"or one of {list(REMOTE_HOSTS)}")
    if not isinstance(timeout_s, (int, float)) or isinstance(timeout_s, bool) \
            or not timeout_s > 0 or timeout_s > MAX_TIMEOUT_S:
        return (f"invalid --timeout-s {timeout_s!r}; "
                f"want a positive number <= {MAX_TIMEOUT_S}")
    return None


def cmd_enqueue(args: argparse.Namespace) -> int:
    """Validate inputs fail-closed, then atomically append one queued job."""
    try:
        timeout_s: float = float(args.timeout_s)
    except (TypeError, ValueError):
        return _fail(f"invalid --timeout-s {args.timeout_s!r}")
    problem = _validate_enqueue(args.label, args.cmd, args.host,
                                args.priority, timeout_s)
    if problem is not None:
        return _fail(problem)
    # Note [Layer 1 preflight (Speed S4)]: every enqueue lints the shell
    # command via scripts/remote_preflight.py (bash -n + the job-anchored
    # refusal rules) and fails closed with exit 2 unless --skip-preflight.
    if not getattr(args, "skip_preflight", False):
        if _preflight is None:
            return _fail("preflight module unavailable; refusing enqueue "
                         "(use --skip-preflight to override)")
        violations = _preflight.lint_remote_command(args.cmd, args.label)
        if violations:
            return _fail("preflight refused --cmd ("
                         + "; ".join(violations) + ")")
    path = resolve_state_file(args.state_file)
    try:
        with _locked_state(path, exclusive=True) as guard:
            state = guard.state
            job = {
                "id": _next_id(state["jobs"]),
                "label": args.label.strip(),
                "cmd": args.cmd,
                "host_affinity": args.host,
                "priority": args.priority,
                "status": "queued",
                "assigned_host": None,
                "remote_log": None,
                "enqueued_at": time.time(),
                "started_at": None,
                "finished_at": None,
                "rc": None,
                "timeout_s": int(timeout_s),
                "quiet_on_success": bool(
                    getattr(args, "quiet_on_success", False)),
            }
            state["jobs"].append(job)
            guard.commit(state)
    except _CorruptState as exc:
        return _fail(f"{exc}; refusing to append")
    except OSError as exc:
        return _fail(f"cannot write state file {path}: {exc}")
    print(json.dumps({"id": job["id"], "status": "queued",
                      "label": job["label"],
                      "host_affinity": job["host_affinity"],
                      "priority": job["priority"]}, sort_keys=True))
    _notify_cockpit_wake("enqueue")
    return 0


def _find(state: dict, job_id: str) -> dict | None:
    for job in state["jobs"]:
        if isinstance(job, dict) and job.get("id") == job_id:
            return job
    return None


def _prune_completed(state: dict) -> None:
    """Keep queued/running unbounded; retain the last 20 completed jobs."""
    # Note [B3 single prune partition]: live/completed used to be selected
    # by two full comprehensions over ``state["jobs"]``. One pass routes
    # each entry to its bucket with the same predicates and order; the
    # sort and the ``[-20:]`` retention are unchanged.
    live: list = []
    done: list = []
    for j in state["jobs"]:
        if isinstance(j, dict) and j.get("status") in _TERMINAL_SET:
            done.append(j)
        else:
            live.append(j)
    done.sort(key=lambda j: (float(j.get("finished_at") or 0), str(j.get("id"))))
    state["jobs"] = live + done[-KEEP_COMPLETED:]


def cmd_cancel(args: argparse.Namespace) -> int:
    """Cancel a queued job; refuse unknown or non-queued jobs cleanly."""
    path = resolve_state_file(args.state_file)
    if not path.exists():
        return _fail(f"unknown job id {args.id!r} (no queue state yet)")
    try:
        with _locked_state(path, exclusive=True) as guard:
            state = guard.state
            job = _find(state, args.id)
            if job is None:
                return _fail(f"unknown job id {args.id!r}")
            if job.get("status") != "queued":
                return _fail(f"job {args.id} is {job.get('status')!r}, "
                             "not queued; refusing to cancel")
            job["status"] = "cancelled"
            job["finished_at"] = time.time()
            _prune_completed(state)
            guard.commit(state)
    except _CorruptState as exc:
        return _fail(f"{exc}; refusing to cancel")
    except OSError as exc:
        return _fail(f"cannot write state file {path}: {exc}")
    print(json.dumps({"id": args.id, "status": "cancelled"}, sort_keys=True))
    return 0


def cmd_complete(args: argparse.Namespace) -> int:
    """Mark a running job done (rc 0), done_with_failures (pixel rc 1 with
    junit.xml), or failed (any other rc != 0)."""
    try:
        rc = int(args.rc)
    except (TypeError, ValueError):
        return _fail(f"invalid --rc {args.rc!r}; want an integer")
    path = resolve_state_file(args.state_file)
    if not path.exists():
        return _fail(f"unknown job id {args.id!r} (no queue state yet)")
    try:
        with _locked_state(path, exclusive=True) as guard:
            state = guard.state
            job = _find(state, args.id)
            if job is None:
                return _fail(f"unknown job id {args.id!r}")
            if job.get("status") != "running":
                return _fail(f"job {args.id} is {job.get('status')!r}, "
                             "not running; refusing to complete")
            # Note [Pixel rc=1 completion (Slice A1)]: a pixel job with
            # rc==1 and a produced junit.xml is test failures, not an
            # infra crash -- record done_with_failures + pixel_outcome
            # instead of failed so it never escalates to
            # [SENIOR RCA ESCALATION] and never reads as a clean done.
            pixel_kind: str | None = None
            pixel_junit_hit: str | None = None
            try:
                pixel_res = detect_pixel_junit_completion(
                    job, rc, log_text=None, hook_fn=None)
                if pixel_res.get("pixel") and pixel_res.get("outcome") == \
                        "completed_with_test_failures":
                    pixel_kind = "completed_with_test_failures"
                    hit = pixel_res.get("junit_path")
                    pixel_junit_hit = hit if isinstance(hit, str) else None
            except Exception:
                pixel_kind = None
            if pixel_kind is not None:
                job["status"] = "done_with_failures"
                job["pixel_outcome"] = pixel_kind
                if pixel_junit_hit:
                    job["pixel_junit_path"] = pixel_junit_hit
            else:
                job["status"] = "done" if rc == 0 else "failed"
            job["rc"] = rc
            job["finished_at"] = time.time()
            _prune_completed(state)
            guard.commit(state)
            status = job["status"]
    except _CorruptState as exc:
        return _fail(f"{exc}; refusing to complete")
    except OSError as exc:
        return _fail(f"cannot write state file {path}: {exc}")
    print(json.dumps({"id": args.id, "status": status, "rc": rc},
                     sort_keys=True))
    _notify_cockpit_wake("complete")
    # Note [W294 triple trigger]: after the lock is released, a completion
    # that finishes the last shard of a pixel-<variant>-<way>-shard-K-N-
    # <commit> group auto-ingests the whole triple. No-op (and no
    # subprocess) unless a complete un-ingested group now exists.
    try:
        maybe_auto_ingest_completed_shard_triples(path)
    except Exception as exc:  # never break completion reporting
        sys.stderr.write(
            "remote_queue: shard-triple auto-ingest FAILED: %s\n" % (exc,))
    return 0


def _elapsed_s(job: dict, now: float) -> float | None:
    try:
        start = job.get("started_at")
        if start is None:
            return None
        end = job.get("finished_at") or now
        return max(0.0, float(end) - float(start))
    except (TypeError, ValueError):
        return None


def snapshot(state_file: str | Path | None = None) -> dict:
    """JSON-serializable queue view for the cockpit (never raises)."""
    try:
        path = resolve_state_file(
            str(state_file) if state_file is not None else None)
    except Exception:
        path = Path(DEFAULT_STATE_FILE)
    try:
        state = _read_state_locked(path)
    except Exception:
        state = _empty_state()
    now = time.time()
    counts = {"queued": 0, "running": 0, "done": 0,
              "done_with_failures": 0, "failed": 0, "cancelled": 0}
    queued: list[dict] = []
    running: list[dict] = []
    recent: list[dict] = []
    for job in state.get("jobs", []):
        if not isinstance(job, dict):
            continue
        status = job.get("status")
        if status in counts:
            counts[status] += 1
        row = {
            "id": job.get("id"), "label": job.get("label"),
            "priority": job.get("priority"),
            "host": job.get("assigned_host") or job.get("host_affinity"),
            "status": status, "rc": job.get("rc"),
            "elapsed_s": _elapsed_s(job, now),
            "remote_log": job.get("remote_log"),
            "cmd": job.get("cmd"),
        }
        if status == "queued":
            queued.append(row)
        elif status == "running":
            running.append(row)
        elif status in _TERMINAL_SET:
            recent.append(row)
    recent.sort(key=lambda r: str(r.get("id")), reverse=True)
    return {"counts": counts, "running": running, "queued": queued,
            "recent": recent[:KEEP_COMPLETED]}


def _render_rows(jobs: list[dict]) -> list[str]:
    lines = []
    for job in jobs:
        if not isinstance(job, dict):
            continue
        lines.append(
            f"{job.get('id')} [{job.get('priority')}] "
            f"{job.get('label')} host={job.get('host_affinity')} "
            f"status={job.get('status')} "
            f"assigned={job.get('assigned_host')} rc={job.get('rc')}")
    return lines


def cmd_list(args: argparse.Namespace) -> int:
    path = resolve_state_file(args.state_file)
    state = _read_state_locked(path)
    if args.json:
        print(json.dumps(snapshot(args.state_file), indent=2, sort_keys=True))
        return 0
    counts: dict[str, int] = {}
    for job in state.get("jobs", []):
        st = job.get("status") if isinstance(job, dict) else None
        counts[str(st)] = counts.get(str(st), 0) + 1
    print("counts: " + " ".join(f"{k}={v}" for k, v in sorted(counts.items()))
          if counts else "counts: (empty queue)")
    for line in _render_rows(state.get("jobs", [])):
        print(line)
    return 0


def cmd_status(args: argparse.Namespace) -> int:
    return cmd_list(args)


def _load_hosts(remotes_json: str) -> list[dict] | None:
    try:
        data = json.loads(Path(remotes_json).read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    if isinstance(data, dict) and isinstance(data.get("hosts"), list):
        return [h for h in data["hosts"] if isinstance(h, dict)]
    if isinstance(data, list):
        return [h for h in data if isinstance(h, dict)]
    return None


def _enqueued_key(job: dict) -> float:
    """Sort key for ``enqueued_at`` that never raises on corrupt entries.

    A garbage timestamp sorts as epoch (oldest) instead of crashing the
    dispatcher; the job itself stays eligible.
    """
    try:
        return float(job.get("enqueued_at") or 0)
    except (TypeError, ValueError):
        return 0.0


def mac_pool_candidates() -> list[str]:
    """Pool hosts for ``mac-pool``/``any-mac`` affinity (never raises).

    ``REMOTE_MAC_POOL`` (comma-separated hostnames) overrides
    ``MAC_POOL_DEFAULT``; blank entries are dropped and an empty override
    falls back to the default so dispatch always has a deterministic pool.
    """
    try:
        raw = os.environ.get("REMOTE_MAC_POOL", "")
    except Exception:
        return list(MAC_POOL_DEFAULT)
    if raw is None or not str(raw).strip():
        return list(MAC_POOL_DEFAULT)
    cands = [c.strip() for c in str(raw).split(",") if c.strip()]
    return cands or list(MAC_POOL_DEFAULT)


def linux_pool_candidates() -> list[str]:
    """Pool hosts for ``linux-pool``/``any-linux`` affinity (never raises).

    ``REMOTE_LINUX_POOL`` (comma-separated hostnames) overrides
    ``LINUX_POOL_HOSTS``; blank entries are dropped and an empty override
    falls back to the default so dispatch always has a deterministic pool.
    """
    try:
        raw = os.environ.get("REMOTE_LINUX_POOL", "")
    except Exception:
        return list(LINUX_POOL_HOSTS)
    if raw is None or not str(raw).strip():
        return list(LINUX_POOL_HOSTS)
    cands = [c.strip() for c in str(raw).split(",") if c.strip()]
    return cands or list(LINUX_POOL_HOSTS)


def _pool_eligible(job_affinity: object, host: str,
                   pool: list[str] | tuple[str, ...] | None = None) -> bool:
    """True when a pool-affinity job may run on *host*.

    Eligibility resolves per affinity family: ``mac-pool``/``any-mac``
    jobs only match ``mac_pool_candidates()`` (strictly Darwin) and
    ``linux-pool``/``any-linux`` jobs only match
    ``linux_pool_candidates()``. An explicit *pool* overrides the family
    default for that call only.
    """
    if not isinstance(job_affinity, str):
        return False
    if job_affinity in _MAC_POOL_ALIASES_SET:
        members = pool if pool is not None else mac_pool_candidates()
    elif job_affinity in _LINUX_POOL_ALIASES_SET:
        members = pool if pool is not None else linux_pool_candidates()
    else:
        return False
    try:
        return host in set(members)
    except TypeError:
        return False


def _coerce_avail_gb(value: object) -> float | None:
    """Coerce a disk-probe value to GiB; None when missing/invalid."""
    if value is None:
        return None
    if isinstance(value, bool):
        return None
    if isinstance(value, dict):
        return _coerce_avail_gb(value.get("disk_avail_gb"))
    if isinstance(value, (tuple, list)) and len(value) == 2:
        _ok, avail = value
        return _coerce_avail_gb(avail)
    try:
        avail = float(value)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return None
    if not math.isfinite(avail) or avail < 0.0:
        return None
    return avail


def select_pool_host(state: dict,
                     candidates: list[str] | tuple[str, ...] | None = None,
                     disk_probe_fn=None,
                     min_free_gb: float | None = None,
                     job: dict | None = None,
                     caps_probe_fn=None,
                     pool_label: str = "mac") -> tuple[str | None, str]:
    """Choose an idle, disk-healthy pool host (never raises, never dispatches).

    Returns ``(host, reason)``: *host* is the chosen concrete hostname, or
    ``None`` when no candidate qualifies. *reason* is ``""`` on success,
    ``"all pool hosts busy; job remains queued under ..."`` when every
    candidate already runs a job, or a ``"low disk: ... fail-closed"``
    refusal when every idle candidate fails the free-disk floor.

    - Busy means any ``state["jobs"]`` entry with ``status == "running"``
      and ``assigned_host == candidate``.
    - Disk health requires ``disk_probe_fn(candidate)`` to coerce to
      ``>= min_free_gb`` (default ``DEFAULT_MIN_FREE_DISK_GB``); unknown or
      invalid probe values skip that candidate fail-closed.
    - When ``job`` and ``caps_probe_fn`` are both given (Layer 2, Speed S4),
      candidates whose probed capabilities fail
      ``remote_preflight.host_satisfies_job`` are skipped fail-closed
      before the disk ranking, so a pixel job never lands on a host
      without the pinned toolchain, frontend, or boot snapshot.
    - Preference is most free disk; ties break deterministically by
      hostname so repeated calls agree.
    """
    try:
        pool = list(candidates) if candidates is not None \
            else mac_pool_candidates()
    except Exception:
        return None, "invalid pool candidates; refusing dispatch"
    pool = [c for c in pool if isinstance(c, str) and c]
    if not pool:
        return None, f"empty {pool_label} pool; refusing dispatch"
    try:
        floor = _resolve_min_free_disk_gb(min_free_gb)
    except Exception:
        floor = DEFAULT_MIN_FREE_DISK_GB
    try:
        jobs = state.get("jobs", []) if isinstance(state, dict) else []
    except Exception:
        jobs = []
    busy: set[str] = set()
    try:
        for job in jobs:
            if isinstance(job, dict) and job.get("status") == "running":
                assigned = job.get("assigned_host")
                if isinstance(assigned, str) and assigned in pool:
                    busy.add(assigned)
    except Exception:
        pass
    idle = [c for c in pool if c not in busy]
    if not idle:
        return None, (f"all {pool_label} pool hosts busy; job remains "
                      "queued until a pool host frees")
    if job is not None and caps_probe_fn is not None \
            and _preflight is not None:
        capable: list[str] = []
        cap_notes: list[str] = []
        for cand in idle:
            try:
                caps = caps_probe_fn(cand)
            except Exception as exc:
                cap_notes.append(str(cand) + ": capability probe error ("
                                 + str(exc) + ")")
                continue
            try:
                ok, missing = _preflight.host_satisfies_job(
                    caps, job if isinstance(job, dict) else {})
            except Exception:
                ok, missing = False, ["capability check error"]
            if ok:
                capable.append(cand)
            else:
                cap_notes.append(str(cand) + ": missing capabilities ("
                                 + ", ".join(missing) + ")")
        idle = capable
        if not idle:
            detail = ("; ".join(cap_notes) if cap_notes
                      else "no capable candidate")
            return None, (f"{pool_label}-pool dispatch refused "
                          "fail-closed: no idle pool host satisfies the job "
                          "capabilities (" + detail + ")")
    ranked: list[tuple[float, str]] = []
    low_notes: list[str] = []
    for cand in idle:
        try:
            probed = disk_probe_fn(cand) if disk_probe_fn is not None else None
        except Exception as exc:
            low_notes.append(str(cand) + ": probe error (" + str(exc) + ")")
            continue
        avail = _coerce_avail_gb(probed)
        if avail is None:
            low_notes.append(str(cand) + ": unknown free disk; skipped "
                             "fail-closed")
            continue
        if avail < floor:
            avail_s = "{:.1f}".format(avail)
            floor_s = "{:.1f}".format(floor)
            low_notes.append(str(cand) + ": low disk (" + avail_s +
                             " GiB free < " + floor_s + " GiB min)")
            continue
        ranked.append((avail, cand))
    if not ranked:
        detail = "; ".join(low_notes) if low_notes else "no healthy candidate"
        floor_s = "{:.1f}".format(floor)
        return None, (f"{pool_label}-pool dispatch refused fail-closed: "
                      "no idle pool host passes the " + floor_s +
                      " GiB disk floor (" + detail + ")")
    ranked.sort(key=lambda pair: (-pair[0], pair[1]))
    return ranked[0][1], ""


def _pick_job(queued: list[dict], host: str,
              pool: list[str] | tuple[str, ...] | None = None) -> dict | None:
    """Highest-priority (P0 < P1 < P2, FIFO tie-break) queued job for host.

    With ``pool=None`` (the dispatch path) pool eligibility resolves per
    affinity family inside ``_pool_eligible``: a ``linux-pool`` job only
    matches Linux pool hosts and a ``mac-pool`` job only Darwin hosts.
    """
    if pool is None:
        pool_members = None
    else:
        try:
            pool_members: list[str] | None = list(pool)
        except Exception:
            pool_members = None
    cands = [j for j in queued
             if isinstance(j, dict) and (
                 j.get("host_affinity") in ("any", host)
                 or _pool_eligible(j.get("host_affinity"), host,
                                   pool_members))]
    if not cands:
        return None
    cands.sort(key=lambda j: (PRIORITY_RANK.get(j.get("priority"), 99),
                              _enqueued_key(j),
                              str(j.get("id"))))
    return cands[0]


# Note [Nix store PATH precedence over macOS path_helper (d4 job-1638)]:
# ``nix develop --offline . -c bash -lc`` starts a login shell, so on macOS
# ``/etc/profile`` runs ``/usr/libexec/path_helper -s``, which reorders
# ``PATH`` with ``/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin`` in front of
# the devShell's ``/nix/store/*...*/bin`` entries. ``make
# prepare-boot-archive`` then failed closed with ``sha256sum is not the pinned
# Nix coreutils: /sbin/sha256sum``. The guard below runs as the first
# statement of the inner login shell (after ``/etc/profile``), stable-
# partitioning any ``/nix/store/*/bin`` entries already on ``PATH`` back to
# the front. It is a pure no-op when no such entries exist (bare ``bash
# -lc`` fallback), silent, and never masks the inner exit status.
_NIX_STORE_PATH_GUARD = (
    "__rq_nix=''; __rq_rest=''; __rq_rem=\"${PATH-}:\"; "
    "while [ -n \"$__rq_rem\" ]; do "
    "__rq_dir=\"${__rq_rem%%:*}\"; __rq_rem=\"${__rq_rem#*:}\"; "
    "case \"$__rq_dir\" in "
    "/nix/store/*/bin) __rq_nix=\"${__rq_nix:+$__rq_nix:}$__rq_dir\";; "
    "*) __rq_rest=\"${__rq_rest:+$__rq_rest:}$__rq_dir\";; "
    "esac; done; "
    "if [ -n \"$__rq_nix\" ]; then "
    "PATH=\"$__rq_nix${__rq_rest:+:$__rq_rest}\"; export PATH; fi; "
    "unset __rq_nix __rq_rest __rq_rem __rq_dir"
)


def _wrap_remote_cmd(job: dict, state_file: str) -> str:
    """Remote shell: Nix-wrapped run, timeout, DONE trailer.

    The inner command runs inside ``nix develop --offline`` whenever the
    checkout carries ``flake.nix``, ``nix`` is on ``PATH``, and a bounded
    ``nix develop --offline . -c true`` probe succeeds — that shell
    provides ``ghc``, ``javac``, ``java`` and ``python3`` from Nix so
    synced preset jobs never fail in seconds on a bare remote login
    shell. Hosts without a working offline devShell (e.g. no materialized
    devShell / daemon write access, as on ``aarch64-darwin-5.lan`` where
    ``nix develop`` fails with ``/nix/store/tmp-*: Permission denied``)
    fall back to a bare ``bash -lc``.
    (See Note [Nix-wrapped remote execution (Lane 89)] in
    ``scripts/buildqueue.py``; the unified single queue in Lane 97
    funnels every remote job through this one wrapper.)
    """
    timeout_s = int(job.get("timeout_s") or 3600)
    log = str(job.get("remote_log") or "")
    inner = str(job.get("cmd") or "true")
    if job.get("quiet_on_success"):
        # Note [Quiet-on-success wrapping (Lane 109)]: opt-in only; the
        # inner shell command runs under ``bash -lc`` inside
        # ``scripts/quiet_runner.py`` (repo-relative, valid because the
        # wrapper ``cd``s into a checkout carrying ``scripts/`` first), so
        # remote logs stay silent on success and carry a high-context
        # failure packet otherwise. Jobs without the flag byte-keep the
        # legacy unwrapped command.
        qr_label = str(job.get("label") or job.get("id") or "remote-job")
        inner = (f"python3 scripts/quiet_runner.py --label "
                 f"{shlex.quote(qr_label)} -- "
                 f"bash -lc {shlex.quote(inner)}")
    log_dir = posixpath.dirname(log) if "posixpath" in globals() else os.path.dirname(log)
    mkdir_stmt = f"mkdir -p {shlex.quote(log_dir)}; " if log_dir else ""
    # See Note [Nix store PATH precedence over macOS path_helper
    # (d4 job-1638)]: the guard runs first inside the inner login shell so
    # devShell ``/nix/store/*/bin`` entries stay ahead of the system paths
    # ``path_helper`` puts in front. Both the ``$_WRAP`` branch and the
    # no-``timeout`` python3 fallback feed this same command string to
    # ``bash -lc``; on the bare fallback the guard no-ops.
    guarded = f"{_NIX_STORE_PATH_GUARD}; {inner}"
    timeout_exec = (
        "_TO=$(command -v timeout || ls /opt/homebrew/bin/timeout "
        "/nix/store/*coreutils*/bin/timeout 2>/dev/null | head -n1); "
        f'if [ -n "$_TO" ]; then "$_TO" {timeout_s}s $_WRAP {shlex.quote(guarded)}; '
        "else python3 -c \"import os,shutil,subprocess,sys\\n"
        "def _nix_ok():\\n "
        " try:\\n  "
        "import shutil as _sh\\n  "
        "if not (os.path.isfile('flake.nix') and _sh.which('nix')):\\n   "
        "return False\\n  "
        "r=subprocess.run(['nix','develop','--offline','.','-c','true'],"
        "timeout=20,stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL)\\n  "
        "return r.returncode==0\\n "
        "except Exception:\\n  "
        "return False\\n"
        "base=['bash','-lc',sys.argv[1]]\\n"
        "if _nix_ok():\\n "
        "base=['nix','develop','--offline','.',"
        "'-c','bash','-lc',sys.argv[1]]\\ntry:\\n "
        "sys.exit(subprocess.call(base,timeout=int(sys.argv[2])))\\n"
        'except subprocess.TimeoutExpired:\\n sys.exit(124)" '
        f"{shlex.quote(guarded)} {timeout_s}; fi"
    )
    # Note [Live Python log streaming (Lane 85)]: export
    # ``PYTHONUNBUFFERED=1`` so Python benchmark/test logs stream live
    # without stdout buffering.
    # Note [Nix-wrapped remote execution (Lane 89)]: ``$_WRAP`` stays an
    # unquoted split (``nix develop --offline . -c bash -lc`` vs bare
    # ``bash -lc``) while the inner command stays single-quoted, so preset
    # ``$(...)``/``${...}`` substitutions expand only in the inner Nix
    # shell, never in the outer login shell. The guarded inner command
    # additionally leads with the ``path_helper`` PATH-restore prelude (see
    # Note [Nix store PATH precedence over macOS path_helper (d4 job-1638)]).
    # Note [Non-Nix host fallback (darwin-5)]: ``_WRAP`` is chosen only
    # after a bounded ``nix develop --offline . -c true`` probe (``timeout
    # 15s`` when ``timeout`` exists, plain otherwise); a failing offline
    # devShell entry falls back to ``bash -lc`` instead of failing every
    # job with ``/nix/store/tmp-*: Permission denied``. The no-``timeout``
    # python3 fallback mirrors the probe via ``_nix_ok()`` (20s).
    return (
        f"export PYTHONUNBUFFERED=1; "
        f'for _d in /build/jvm-ghc-linux9-clean '
        f'/private/tmp/jvm-ghc-pixel '
        f'/private/tmp/jvm-ghc-d3-clean /private/tmp/jvm-ghc-d4-clean '
        f'/private/tmp/jvm-ghc-d5-clean '
        f'/tmp/jvm-ghc-d3-clean /tmp/jvm-ghc-d4-clean /tmp/jvm-ghc-d5-clean '
        f'"$HOME/jvm-ghc-builder" '
        f'"$HOME/Projects/zw3rk/jvm-ghc"; do '
        f'if [ -d "$_d/scripts" ]; then cd "$_d"; break; fi; done; '
        f'export PATH="/nix/var/nix/profiles/default/bin:'
        f'/opt/homebrew/bin:/usr/local/bin:$PATH"; '
        f'[ -S /nix/var/nix/daemon-socket/socket ] && export NIX_REMOTE=daemon; '
        f"{mkdir_stmt}"
        f'if [ -f flake.nix ] && command -v nix >/dev/null 2>&1; then '
        f'if command -v timeout >/dev/null 2>&1; then '
        f'timeout 15s nix develop --offline . -c true >/dev/null 2>&1 && '
        f'_WRAP="nix develop --offline . -c bash -lc" || _WRAP="bash -lc"; '
        f'elif nix develop --offline . -c true >/dev/null 2>&1; then '
        f'_WRAP="nix develop --offline . -c bash -lc"; '
        f'else _WRAP="bash -lc"; fi; '
        f'else _WRAP="bash -lc"; fi; '
        f"{timeout_exec}; "
        f"rc=$?; printf '\\nREMOTE_QUEUE_DONE id=%s rc=%s\\n' "
        f"{shlex.quote(str(job.get('id')))} \"$rc\" >>{shlex.quote(log)}; exit $rc"
    )


DEFAULT_MIN_FREE_DISK_GB = 30.0


def _resolve_min_free_disk_gb(override: float | None = None) -> float:
    """Resolve minimum required free disk (GiB) before dispatching a job.

    Invalid or negative overrides fail closed to ``DEFAULT_MIN_FREE_DISK_GB``.
    """
    raw = override if override is not None else os.environ.get(
        "JVM_GHC_MIN_FREE_DISK_GB")
    if raw is None or raw == "":
        return DEFAULT_MIN_FREE_DISK_GB
    if isinstance(raw, bool):
        return DEFAULT_MIN_FREE_DISK_GB
    try:
        val = float(raw)
    except (TypeError, ValueError):
        return DEFAULT_MIN_FREE_DISK_GB
    if not math.isfinite(val) or val < 0.0:
        return DEFAULT_MIN_FREE_DISK_GB
    return val


def _host_disk_ok(host_entry: dict, min_free_gb: float) -> tuple[bool, str]:
    """Check whether a probed host entry has enough free disk to dispatch.

    - Missing/None ``disk_avail_gb`` (unprobed caller) defers to the live
      SSH pre-flight in ``_launch()``.
    - Malformed, boolean, NaN/Inf, or negative ``disk_avail_gb`` fails closed.
    - ``disk_avail_gb < min_free_gb`` refuses dispatch to prevent ``ENOSPC``.
    """
    if "disk_avail_gb" not in host_entry or host_entry.get("disk_avail_gb") is None:
        return True, ""
    raw = host_entry.get("disk_avail_gb")
    if isinstance(raw, bool):
        return False, "invalid disk_avail_gb"
    try:
        avail = float(raw)
    except (TypeError, ValueError):
        return False, "invalid disk_avail_gb"
    if not math.isfinite(avail) or avail < 0.0:
        return False, "invalid disk_avail_gb"
    if avail < min_free_gb:
        return (False,
                f"low disk: {avail:.1f} GiB free < {min_free_gb:.1f} GiB min")
    return True, ""


# Note [x86_64-linux-9 builder wiring]: the Linux builder's scratch lives
# on the 1.9 TiB XFS NVMe volume mounted at ``/build`` (``/tmp`` there is a
# small tmpfs), so the live disk pre-flight probes ``/build`` on
# ``x86_64-linux-9`` and ``/tmp`` on the Darwin Macs unchanged.
LINUX_BUILDER_DISK_MOUNT = "/build"


def _disk_mount_for_host(host: str) -> str:
    """Mount probed for free disk: ``/build`` on linux-9, ``/tmp`` on Macs."""
    try:
        if str(host or "").strip() == "x86_64-linux-9":
            return LINUX_BUILDER_DISK_MOUNT
    except Exception:
        pass
    return "/tmp"


def _check_remote_disk_gb(host: str, min_free_gb: float,
                          repo: Path = REPO) -> tuple[bool, float | None]:
    """Live SSH pre-flight ``df -Pk <mount>`` check before launching a job.

    Fails closed (returns ``(False, avail_gb)``) on SSH error, unparseable
    output, or ``avail_gb < min_free_gb``.
    """
    if min_free_gb <= 0.0:
        return True, None
    mount = _disk_mount_for_host(host)
    script = repo / "scripts" / "remote_ssh.sh"
    try:
        proc = subprocess.run(
            [str(script), host,
             "/bin/sh -c \"df -Pk " + mount
             + " 2>/dev/null | awk 'NR==2{print \\$4}'\""],
            cwd=str(repo), capture_output=True, text=True, timeout=15)
    except (OSError, subprocess.TimeoutExpired):
        return False, None
    if proc.returncode != 0:
        return False, None
    raw = (proc.stdout or "").strip().splitlines()
    if not raw:
        return False, None
    try:
        avail_kb = int(raw[-1].strip())
    except ValueError:
        return False, None
    if avail_kb < 0:
        return False, None
    avail_gb = round(avail_kb / (1024.0 * 1024.0), 2)
    return (avail_gb >= min_free_gb), avail_gb


def _default_remote_ps_probe(job: dict, timeout_s: int = 10) -> str | None:
    """Bounded remote ``ps`` probe via ``scripts/remote_ssh.sh``.

    Returns the remote ``ps`` stdout on success, ``None`` when the host is
    unreachable, the probe times out, or output cannot be obtained. Never
    raises; never uses bare interactive ``ssh``.
    """
    try:
        host = str((job or {}).get("assigned_host") or
                   (job or {}).get("host") or
                   (job or {}).get("host_affinity") or "")
    except Exception:
        return None
    if not host or host in _POOL_ALIASES_SET:
        return None
    script = REPO / "scripts" / "remote_ssh.sh"
    try:
        bound = max(1, min(int(timeout_s), 10))
    except (TypeError, ValueError):
        bound = 10
    try:
        proc = subprocess.run(
            ["timeout", str(bound), str(script), host,
             "ps -eo pid,pcpu,etime,command 2>/dev/null | grep -E 'runtests|jvm-unknown|ghc|java|make|nix' | grep -v grep | head -n 20"],
            cwd=str(REPO), capture_output=True, text=True,
            timeout=bound + 20)
    except (OSError, subprocess.SubprocessError, ValueError):
        return None
    if proc.returncode != 0:
        return None
    out = proc.stdout or ""
    return out if out.strip() else ""


def _ps_shows_activity(ps_text: str | None) -> bool:
    """True when remote ``ps`` text names a known worker process."""
    if not ps_text or not isinstance(ps_text, str):
        return False
    lowered = ps_text.lower()
    for marker in REMOTE_PS_MARKERS:
        if marker.lower() in lowered:
            return True
    return False


def _log_grew_recently(log_path: str | None,
                       stall_threshold_s: float = 900) -> bool | None:
    """True when *log_path* mtime is within *stall_threshold_s*.

    Returns ``None`` when the path is missing/unstatable (unknown), so the
    caller records "no evidence of growth" instead of crashing.
    """
    if not log_path or not isinstance(log_path, str):
        return None
    try:
        threshold = float(stall_threshold_s)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(threshold) or threshold < 0:
        return None
    try:
        mtime = os.path.getmtime(log_path)
    except OSError:
        return None
    try:
        return (time.time() - float(mtime)) <= threshold
    except (TypeError, ValueError):
        return None


def probe_job_liveness(job: dict, log_path: str | None = None,
                       remote_ps_fn=None,
                       stall_threshold_s: float = 900) -> dict:
    """Decide whether a long-running job deserves a watchdog alert.

    Call this BEFORE emitting ``[STUCK JOB WATCHDOG]`` for any job older
    than ``STUCK_JOB_THRESHOLD_S`` (120m). Two independent signals:

    - (a) the local/cached log file mtime grew within *stall_threshold_s*;
    - (b) a bounded remote ``ps`` probe shows worker processes
      (``runtests``, ``jvm-unknown``, ``ghc``, ``java``, ``make``, ``nix``).

    Only when BOTH signals indicate a genuine stall -- no log growth AND
    no remote activity -- is ``should_alert`` True. An unreachable remote
    host counts as stall-indicating on the remote side (fail-closed to
    alert when the log is also stale). Any sign of life suppresses the
    alert so healthy long pixel runs never wake Neon. Records
    ``job["last_liveness_check"]`` metadata in place (never raises).
    """
    if not isinstance(job, dict):
        return {"alive": False, "stuck": True, "should_alert": True,
                "log_grew": None, "remote_active": None,
                "remote_unreachable": True,
                "reason": "invalid job; fail-closed to alert"}
    try:
        threshold = float(stall_threshold_s)
        if not math.isfinite(threshold) or threshold < 0:
            threshold = float(WATCHDOG_STALL_THRESHOLD_S)
    except (TypeError, ValueError):
        threshold = float(WATCHDOG_STALL_THRESHOLD_S)
    candidate_log = log_path
    if candidate_log is None:
        try:
            candidate_log = job.get("remote_log") or job.get("log_path")
        except Exception:
            candidate_log = None
    if not isinstance(candidate_log, str):
        candidate_log = None
    log_grew = _log_grew_recently(candidate_log, threshold)
    ps_text: str | None = None
    remote_unreachable = False
    remote_active: bool | None = None
    try:
        if remote_ps_fn is not None:
            try:
                try:
                    ps_text = remote_ps_fn(job)  # type: ignore[operator]
                except TypeError:
                    ps_text = remote_ps_fn()  # type: ignore[operator]
            except Exception:
                ps_text = None
                remote_unreachable = True
        else:
            ps_text = _default_remote_ps_probe(job, timeout_s=10)
            if ps_text is None:
                remote_unreachable = True
    except Exception:
        ps_text = None
        remote_unreachable = True
    if remote_unreachable:
        remote_active = None
    else:
        remote_active = _ps_shows_activity(ps_text) if ps_text else False
        if ps_text is None:
            remote_unreachable = True
            remote_active = None
    log_alive = log_grew is True
    remote_alive = remote_active is True
    alive = bool(log_alive or remote_alive)
    if remote_unreachable:
        should_alert = not log_alive
        if should_alert:
            reason = "stale/missing log and remote host unreachable"
        else:
            reason = "log growing; remote unreachable but local progress seen"
    elif alive:
        should_alert = False
        if log_alive and remote_alive:
            reason = "log growing and remote workers active"
        elif log_alive:
            reason = "log growing within stall window"
        else:
            reason = "remote worker processes active"
    else:
        should_alert = True
        reason = "no log growth and no remote worker activity"
    try:
        now = time.time()
    except Exception:
        now = 0.0
    record = {"at": now, "log_grew": log_grew,
              "remote_active": remote_active,
              "remote_unreachable": remote_unreachable,
              "should_alert": bool(should_alert), "reason": reason}
    try:
        job["last_liveness_check"] = record
    except Exception:
        pass
    return {"alive": alive, "stuck": bool(should_alert),
            "should_alert": bool(should_alert), "log_grew": log_grew,
            "remote_active": remote_active,
            "remote_unreachable": remote_unreachable, "reason": reason,
            "last_liveness_check": dict(record)}


def _extract_pixel_junit_path(job: dict, log_text: str | None) -> str | None:
    """Find the produced ``junit.xml`` path from job metadata or log text."""
    import re as _re
    try:
        for key in PIXEL_JUNIT_JOB_KEYS:
            val = job.get(key) if isinstance(job, dict) else None
            if isinstance(val, str) and val.strip():
                return val.strip()
    except Exception:
        pass
    blob = log_text if isinstance(log_text, str) else ""
    if not blob:
        return None
    patterns = [
        r"junit\s+['\"]?(/[^\s'\"]+\.xml)['\"]?",
        r"(/[^\s'\"]*junit\.xml)",
        r"['\"]([^\s'\"]+\.xml)['\"]",
    ]
    for pat in patterns:
        try:
            match = _re.search(pat, blob, _re.IGNORECASE)
        except _re.error:
            continue
        if match:
            try:
                cand = match.group(1).strip()
            except IndexError:
                continue
            if cand and "junit" in cand.lower():
                return cand
    return None


def _is_pixel_job(job: dict) -> bool:
    """True for pixel jobs: label mentions pixel or junit metadata is set."""
    if not isinstance(job, dict):
        return False
    try:
        for key in PIXEL_JUNIT_JOB_KEYS:
            val = job.get(key)
            if isinstance(val, str) and val.strip():
                return True
    except Exception:
        pass
    try:
        label = str(job.get("label") or "")
    except Exception:
        return False
    return "pixel" in label.lower()


# Note [W294 N/N shard-triple completion]: labels
# ``pixel-<variant>-<way>-shard-K-N-<commit>`` complete a triple only when
# every K in 1..N is present exactly once with status done /
# done_with_failures and a junit path on a concrete host. ``cmd_complete``
# then runs ``pixel_auto_ingest.py --from-queue-state`` (which fetches all
# N shards and ingests/renders/cluster-checks) OUTSIDE the queue lock and
# stamps ``shard_triple_ingested`` on success so re-scans never repeat it.
# Failures log to stderr, wake the coordinator, and stay un-ingested for
# the supervisor's UNINGESTED_SHARDS alert. Mirror of the grouping in
# ``scripts/pixel_auto_ingest.py``; keep the two in step.
SHARD_LABEL_RE = re.compile(
    r"^pixel-(?P<variant>stock-stable-ghc|stock-ghc-oracle|temurin-ncg|temurin-llvm|temurin-jar|graal-jar|ghc-ng-ncg|ghc-ng-llvm|stock|jvm-temurin|jvm-graal|jvm)-(?P<way>threaded2_O2|profthreaded|threaded1|threaded2|optllvm|optasm|profasm|ghci-opt|normal|opt|O2|O1|prof|ghci|-O1|-O)-shard-(?P<k>\d+)-(?P<n>\d+)-"
    r"(?P<commit>[0-9a-fA-F]{7,40})$")
SHARD_VARIANTS = frozenset({
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
    "stock-ghc-oracle", "jvm", "jvm-temurin", "jvm-graal"})
SHARD_WAYS = frozenset({
    "normal", "optasm", "optllvm", "opt", "O1", "O2", "prof", "profasm",
    "profthreaded", "threaded1", "threaded2", "threaded2_O2", "ghci",
    "ghci-opt", "-O", "-O1"})
WAY_ALIASES_QUEUE = {"-O": "opt", "-O1": "opt", "O1": "opt", "opt": "opt"}
COMPLETE_SHARD_STATUSES = frozenset({"done", "done_with_failures"})
TRIPLE_HOOK_TIMEOUT_S = 3600
TRIPLE_AUTO_INGEST_ENV = "JVM_GHC_PIXEL_TRIPLE_AUTO_INGEST"


def parse_shard_label(label: object) -> dict | None:
    """Parse ``pixel-<variant>-<way>-shard-K-N-<commit>`` (None if malformed)."""
    if not isinstance(label, str):
        return None
    match = SHARD_LABEL_RE.match(label.strip())
    if match is None:
        return None
    variant = match.group("variant")
    way = WAY_ALIASES_QUEUE.get(match.group("way"), match.group("way"))
    if variant not in SHARD_VARIANTS or way not in SHARD_WAYS:
        return None
    k, n = int(match.group("k")), int(match.group("n"))
    if n < 1 or not 1 <= k <= n:
        return None
    return {"variant": variant, "way": way, "k": k, "n": n,
            "commit": match.group("commit")}


def _shard_junit_path(job: dict) -> str | None:
    """Produced junit path: job metadata keys, else cmd ``--out-dir``."""
    for key in ("pixel_junit_path",) + PIXEL_JUNIT_JOB_KEYS:
        val = job.get(key)
        if isinstance(val, str) and val.strip():
            return val.strip()
    cmd = job.get("cmd")
    if isinstance(cmd, str):
        match = re.search(r"--out-dir[= ]+['\"]?([^\s'\"]+)", cmd)
        if match:
            return match.group(1).rstrip("/") + "/junit.xml"
    return None


def find_complete_shard_triples(jobs: object) -> list[dict]:
    """Complete N/N shard groups in *jobs* (pure, total, fail-closed)."""
    if not isinstance(jobs, list):
        return []
    groups: dict[tuple, dict] = {}
    for job in jobs:
        if not isinstance(job, dict):
            continue
        parsed = parse_shard_label(job.get("label"))
        if parsed is None:
            continue
        key = (parsed["commit"], parsed["variant"], parsed["way"])
        group = groups.setdefault(
            key, {"n": parsed["n"], "by_k": {}, "bad": False})
        if group["n"] != parsed["n"] or parsed["k"] in group["by_k"]:
            group["bad"] = True
        group["by_k"][parsed["k"]] = job
    complete: list[dict] = []
    for (commit, variant, way), group in sorted(groups.items()):
        if group["bad"]:
            continue
        n = int(group["n"])
        by_k = group["by_k"]
        if set(by_k) != set(range(1, n + 1)):
            continue
        shards: list[dict] = []
        usable = True
        for k in range(1, n + 1):
            job = by_k[k]
            host = job.get("assigned_host") or job.get("host_affinity")
            junit = _shard_junit_path(job)
            if job.get("status") not in COMPLETE_SHARD_STATUSES \
                    or not junit or not isinstance(host, str) \
                    or not host.strip() or host.strip() == "any" \
                    or job.get("shard_triple_ingested"):
                usable = False
                break
            shards.append({"k": k, "job_id": str(job.get("id") or ""),
                           "host": host.strip(), "remote_junit": junit,
                           "label": str(job.get("label") or "")})
        if not usable:
            continue
        complete.append({
            "commit": commit, "variant": variant, "way": way, "n": n,
            "label": "pixel-%s-%s-shard-%d-%d-%s"
                     % (variant, way, 1, n, commit),
            "shards": shards,
            "job_ids": [s["job_id"] for s in shards]})
    return complete


def _wake_coordinator_for_triple(triple: dict, message: str) -> bool:
    """``wake_coordinator.py emit`` for a failed triple (never raises)."""
    script = REPO / "scripts" / "wake_coordinator.py"
    try:
        if not script.is_file():
            return False
        host = str(triple["shards"][0]["host"]) if triple.get("shards") \
            else "pixel"
        proc = subprocess.run(
            [sys.executable, str(script), "emit", "--queue", "builders",
             "--slot", host, "--rc", "1",
             "--job", str(triple.get("label") or "shard-triple"),
             "--pane", WAKE_PANE],
            cwd=str(REPO), capture_output=True, text=True, timeout=60)
        return proc.returncode == 0
    except (OSError, subprocess.SubprocessError, Exception):
        return False


def _default_shard_triple_hook(triple: dict, state_file: str,
                               timeout_s: int = TRIPLE_HOOK_TIMEOUT_S) -> bool:
    """Run ``pixel_auto_ingest.py --from-queue-state`` (never raises)."""
    try:
        script = REPO / "scripts" / "pixel_auto_ingest.py"
        if not script.is_file():
            return False
        bound = max(300, min(int(timeout_s), TRIPLE_HOOK_TIMEOUT_S))
    except (TypeError, ValueError, OSError):
        return False
    try:
        proc = subprocess.run(
            [sys.executable, str(script), "--from-queue-state",
             str(state_file)],
            cwd=str(REPO), capture_output=True, text=True, timeout=bound)
        if proc.returncode != 0:
            tail = ((proc.stderr or proc.stdout or "").strip().splitlines())
            sys.stderr.write(
                "remote_queue: shard-triple %s ingest FAILED: %s\n"
                % (triple.get("label"),
                   tail[-1] if tail else "exit %d" % proc.returncode))
        return proc.returncode == 0
    except (OSError, subprocess.SubprocessError):
        sys.stderr.write(
            "remote_queue: shard-triple %s ingest FAILED to launch\n"
            % (triple.get("label"),))
        return False


def _mark_shard_triple(state_path: Path, job_ids: list, ok: bool,
                       error: str = "") -> bool:
    """Stamp ingest outcome on the triple's jobs under lock (never raises)."""
    try:
        with _locked_state(state_path, exclusive=True) as guard:
            state = guard.state
            wanted = set(job_ids)
            for job in state.get("jobs", []):
                if not isinstance(job, dict) \
                        or str(job.get("id") or "") not in wanted:
                    continue
                if ok:
                    job["shard_triple_ingested"] = True
                    job["shard_triple_ingested_at"] = time.time()
                    job.pop("shard_triple_ingest_error", None)
                else:
                    job["shard_triple_ingest_error"] = str(error)[:300]
                    job["shard_triple_ingest_failed_at"] = time.time()
            guard.commit(state)
        return True
    except Exception:
        return False


def maybe_auto_ingest_completed_shard_triples(
        state_path: str | Path, jobs: object = None,
        hook_fn=None) -> list[dict]:
    """Auto-ingest every complete, not-yet-ingested triple (never raises).

    Called from ``cmd_complete`` after the completion commit lands and
    the queue lock is released. Failures log to stderr, wake the
    coordinator, and leave jobs un-stamped (supervisor alerts on them).
    Set ``JVM_GHC_PIXEL_TRIPLE_AUTO_INGEST=0`` to disable the hook.
    """
    results: list[dict] = []
    try:
        if os.environ.get(TRIPLE_AUTO_INGEST_ENV) == "0":
            return results
        path = Path(state_path)
        if jobs is None:
            try:
                raw = json.loads(path.read_text(encoding="utf-8"))
                jobs = raw.get("jobs") if isinstance(raw, dict) else None
            except (OSError, ValueError):
                return results
        hook = hook_fn or _default_shard_triple_hook
        for triple in find_complete_shard_triples(jobs):
            label = str(triple.get("label") or "?")
            error = ""
            ok = False
            try:
                try:
                    res = hook(triple, str(path))
                except TypeError:
                    res = hook(triple)  # type: ignore[operator]
                if isinstance(res, dict):
                    ok = bool(res.get("ok", True))
                    error = str(res.get("error") or "")
                else:
                    ok = bool(res)
            except Exception as exc:  # a hook bug never breaks completion
                error = str(exc)
            if not ok:
                if not error:
                    error = "shard-triple ingest hook failed"
                sys.stderr.write(
                    "remote_queue: ERROR shard-triple %s FAILED: %s "
                    "(coordinator woken; jobs stay un-ingested)\n"
                    % (label, error))
                _wake_coordinator_for_triple(triple, error)
            _mark_shard_triple(path, list(triple.get("job_ids") or []),
                               ok, error)
            results.append({"label": label, "ok": ok, "error": error})
        return results
    except Exception as exc:  # never break cmd_complete
        sys.stderr.write(
            "remote_queue: shard-triple auto-ingest scan FAILED: %s\n" % (exc,))
        return results


def _default_pixel_ingest_hook(host: str, remote_junit: str, job_id: str,
                               label: str, timeout_s: int = 60) -> bool:
    """Invoke ``scripts/pixel_auto_ingest.py`` when present (never raises).

    No-op ``False`` when the script is absent; bounded ``subprocess.run``
    with an explicit timeout otherwise. Never blocks the completion path.
    """
    try:
        script = REPO / "scripts" / "pixel_auto_ingest.py"
        if not script.is_file():
            return False
        bound = max(1, min(int(timeout_s), 120))
    except (TypeError, ValueError, OSError):
        return False
    try:
        proc = subprocess.run(
            [sys.executable, str(script), "--host", str(host),
             "--remote-junit", str(remote_junit), "--job-id", str(job_id),
             "--label", str(label)],
            cwd=str(REPO), capture_output=True, text=True, timeout=bound)
        return proc.returncode == 0
    except (OSError, subprocess.SubprocessError, ValueError):
        return False


def detect_pixel_junit_completion(job: dict, rc: int,
                                  log_text: str | None = None,
                                  hook_fn=None) -> dict:
    """Classify a finished pixel job; auto-ingest ``junit.xml`` on ``rc==1``.

    - Pixel job (label contains ``pixel`` or ``job["pixel_junit"]`` set)
      with ``rc == 1`` AND a produced ``junit.xml`` path (log line like
      ``junit '/private/tmp/.../junit.xml'`` or ``job["pixel_junit"]``)
      yields ``outcome == "completed_with_test_failures"`` with
      ``should_escalate == False`` (never a ``[SENIOR RCA ESCALATION]``
      crash) and invokes the ingest hook
      (``scripts/pixel_auto_ingest.py`` with ``--host``, ``--remote-junit``,
      ``--job-id``, ``--label``; skipped fail-closed when absent).
    - Genuine crashes (``rc != 0`` without ``junit.xml``, ``rc == 124``
      timeout, ``rc == 2`` build failure) yield
      ``should_escalate == True`` and never invoke the hook.
    """
    if not isinstance(job, dict):
        return {"pixel": False, "outcome": "invalid_job",
                "junit_path": None, "should_escalate": True,
                "hook_invoked": False, "hook_ok": None,
                "reason": "invalid job; fail-closed to escalate"}
    try:
        rc_int = int(rc)
    except (TypeError, ValueError):
        return {"pixel": _is_pixel_job(job), "outcome": "invalid_rc",
                "junit_path": None, "should_escalate": True,
                "hook_invoked": False, "hook_ok": None,
                "reason": "invalid rc; fail-closed to escalate"}
    pixel = _is_pixel_job(job)
    if not pixel:
        return {"pixel": False, "outcome": "done" if rc_int == 0 else "failed",
                "junit_path": None,
                "should_escalate": bool(rc_int != 0),
                "hook_invoked": False, "hook_ok": None,
                "reason": "not a pixel job"}
    if rc_int == 0:
        return {"pixel": True, "outcome": "done", "junit_path": None,
                "should_escalate": False, "hook_invoked": False,
                "hook_ok": None, "reason": "pixel job passed (rc=0)"}
    junit_path = _extract_pixel_junit_path(job, log_text)
    if rc_int == 1 and junit_path:
        try:
            host = str(job.get("assigned_host") or
                       job.get("host_affinity") or "unknown")
        except Exception:
            host = "unknown"
        try:
            job_id = str(job.get("id") or "unknown")
        except Exception:
            job_id = "unknown"
        try:
            label = str(job.get("label") or job_id)
        except Exception:
            label = job_id
        hook = hook_fn if hook_fn is not None else _default_pixel_ingest_hook
        hook_ok: bool | None = None
        hook_invoked = False
        try:
            try:
                res = hook(host, junit_path, job_id, label)
            except TypeError:
                res = hook(job, junit_path)  # type: ignore[operator]
            hook_invoked = True
            hook_ok = None if res is None else bool(res)
        except Exception:
            hook_invoked = True
            hook_ok = False
        return {"pixel": True, "outcome": "completed_with_test_failures",
                "junit_path": junit_path, "should_escalate": False,
                "hook_invoked": hook_invoked, "hook_ok": hook_ok,
                "reason": "rc=1 with junit.xml: test failures, not a crash"}
    if rc_int == 124:
        reason = "timeout (rc=124); escalate to RCA"
    elif rc_int == 2:
        reason = "build failure (rc=2); escalate to RCA"
    elif rc_int == 1:
        reason = "rc=1 without junit.xml; escalate to RCA"
    else:
        reason = "nonzero rc without junit.xml; escalate to RCA"
    return {"pixel": True, "outcome": "failed", "junit_path": junit_path,
            "should_escalate": True, "hook_invoked": False, "hook_ok": None,
            "reason": reason}


def _record_job_refusal(job: dict, reason: str) -> None:
    """Attach the latest refusal reason to *job* in memory (written on revert)."""
    try:
        job["_last_refusal_reason"] = str(reason)
    except Exception:
        pass


def _launch(state_file: str, job: dict, host: str, repo: Path = REPO,
            min_free_disk_gb: float | None = None,
            caps_probe_fn=None, lock_ssh_fn=None) -> bool:
    """Launch one job detached; spawn the local supervisor wait thread."""
    min_gb = _resolve_min_free_disk_gb(min_free_disk_gb)
    disk_ok, avail_gb = _check_remote_disk_gb(host, min_gb, repo=repo)
    if not disk_ok:
        avail_s = f"{avail_gb:.1f} GiB" if avail_gb is not None else "unknown"
        reason = f"low disk ({avail_s} free < {min_gb:.1f} GiB min)"
        _record_job_refusal(job, reason)
        sys.stderr.write(
            f"remote_queue: refusing dispatch of {job.get('id')} to {host}: "
            f"{reason}\n")
        return False
    # Note [Layer 2 preflight (Speed S4)]: capability check plus the stale
    # .git/index.lock guard (job-1460) via scripts/remote_preflight.py. A
    # host that cannot serve this job stays eligible for other jobs; the
    # dispatch loop reverts this one to queued. Injectable
    # ``caps_probe_fn``/``lock_ssh_fn`` keep unit tests hermetic.
    if _preflight is not None:
        try:
            probe = caps_probe_fn or _preflight.probe_host_capabilities
            caps = probe(host)
        except Exception as exc:
            reason = f"capability probe failed ({exc})"
            _record_job_refusal(job, reason)
            sys.stderr.write(
                f"remote_queue: refusing dispatch of {job.get('id')} to "
                f"{host}: {reason}\n")
            return False
        try:
            capable, missing = _preflight.host_satisfies_job(caps, job)
        except Exception:
            capable, missing = False, ["capability check error"]
        if not capable:
            reason = f"host lacks job capabilities ({', '.join(missing)})"
            _record_job_refusal(job, reason)
            sys.stderr.write(
                f"remote_queue: refusing dispatch of {job.get('id')} to "
                f"{host}: {reason}\n")
            return False
        try:
            needs_lock_guard = bool(isinstance(caps, dict)
                                    and caps.get("stale_index_lock")
                                    and caps.get("repo_dir"))
        except Exception:
            needs_lock_guard = False
        if needs_lock_guard:
            try:
                cleared = _preflight.clear_stale_index_lock(
                    host, caps.get("repo_dir"), ssh_fn=lock_ssh_fn)
            except Exception as exc:
                reason = f"index.lock guard failed ({exc})"
                _record_job_refusal(job, reason)
                sys.stderr.write(
                    f"remote_queue: refusing dispatch of {job.get('id')} "
                    f"to {host}: {reason}\n")
                return False
            if not cleared:
                reason = "live git holds .git/index.lock; leaving queued"
                _record_job_refusal(job, reason)
                sys.stderr.write(
                    f"remote_queue: refusing dispatch of {job.get('id')} "
                    f"to {host}: {reason}\n")
                return False
    script = repo / "scripts" / "remote_ssh.sh"
    remote_log = str(job.get("remote_log") or "")
    wrapped = _wrap_remote_cmd(job, state_file)
    try:
        proc = subprocess.run(
            [str(script), "--bg", remote_log, host, wrapped],
            cwd=str(repo), capture_output=True, text=True, timeout=120)
    except (OSError, subprocess.TimeoutExpired) as exc:
        _record_job_refusal(job, f"remote_ssh --bg error: {exc}")
        return False
    if proc.returncode != 0:
        _record_job_refusal(
            job, f"remote_ssh --bg exited {proc.returncode}")
        return False
    # Lightweight detached local supervisor: polls the remote log for the
    # DONE trailer, then records complete + wakes the coordinator once.
    try:
        subprocess.Popen(
            [sys.executable, str(repo / "scripts" / "remote_queue.py"),
             "--state-file", state_file,
             "_supervise", "--id", str(job.get("id")),
             "--host", host, "--remote-log", remote_log,
             "--label", str(job.get("label", "")),
             "--timeout-s", str(int(job.get("timeout_s") or 3600))],
            cwd=str(repo), stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL, stdin=subprocess.DEVNULL,
            start_new_session=True)
    except OSError:
        pass
    return True


def dispatch_once(hosts: list[dict] | None = None,
                  state_file: str | Path | None = None,
                  dry_run: bool = False,
                  launcher=None,
                  min_free_disk_gb: float | None = None,
                  caps_probe_fn=None) -> list[dict]:
    """Assign queued jobs to idle hosts (library entry point, never raises).

    Returns the planned/final assignments
    ``[{id, host, dry_run}]``. Under ``dry_run`` no state changes and no SSH
    is attempted. Otherwise each assignment is first marked ``running``
    under the queue lock, then launched detached. Hosts with probed
    ``disk_avail_gb < min_free_disk_gb`` (default ``10.0`` GiB) are skipped
    so jobs never launch onto a full builder and crash with ``ENOSPC``.
    """
    try:
        path = resolve_state_file(
            str(state_file) if state_file is not None else None)
    except Exception:
        return []
    min_gb = _resolve_min_free_disk_gb(min_free_disk_gb)
    try:
        idle_hosts = []
        for h in (hosts or []):
            if not isinstance(h, dict) or h.get("state") != "idle":
                continue
            hname = str(h.get("host"))
            if hname not in _REMOTE_HOSTS_SET:
                continue
            ok_disk, _reason = _host_disk_ok(h, min_gb)
            if not ok_disk:
                continue
            idle_hosts.append(hname)
    except Exception:
        return []
    if not idle_hosts:
        return []
    launch = launcher or (lambda sf, job, host: _launch(
        sf, job, host, min_free_disk_gb=min_gb,
        caps_probe_fn=caps_probe_fn))
    assignments: list[dict] = []
    try:
        with _locked_state(path, exclusive=True) as guard:
            state = guard.state
            # Note [B3 single dispatch scan]: the busy-host set and the
            # queued-job list used to be built by two full comprehensions
            # over ``state["jobs"]``. One pass classifies each entry with
            # the same predicates into the same containers and order.
            busy: set[str] = set()
            queued: list[dict] = []
            for j in state["jobs"]:
                if not isinstance(j, dict):
                    continue
                if j.get("status") == "running":
                    if j.get("assigned_host"):
                        busy.add(str(j.get("assigned_host")))
                elif j.get("status") == "queued":
                    queued.append(j)
            if not queued:
                return []
            to_launch: list[tuple[dict, str]] = []
            for host in idle_hosts:
                if host in busy:
                    continue  # never double-book an already-assigned host
                pick = _pick_job(queued, host)
                if pick is None:
                    continue
                queued.remove(pick)
                if dry_run:
                    assignments.append({"id": pick.get("id"), "host": host,
                                        "dry_run": True})
                    continue
                pick["status"] = "running"
                pick["assigned_host"] = host
                pick["started_at"] = time.time()
                pick.pop("last_refusal_reason", None)
                pick.pop("last_refusal_at", None)
                pick["remote_log"] = (
                    f"/tmp/jvm-ghc-events/builders/{pick.get('id')}.log")
                to_launch.append((pick, host))
                assignments.append({"id": pick.get("id"), "host": host,
                                    "dry_run": False})
                busy.add(host)
            if not dry_run and to_launch:
                guard.commit(state)
    except (OSError, _CorruptState):
        # Unusable lock dir or corrupt state: fail closed with no
        # assignments and no state change (never raises).
        return []
    if not dry_run:
        for job, host in to_launch:
            try:
                ok = bool(launch(str(path), job, host))
            except Exception as exc:
                _record_job_refusal(job, f"launch exception: {exc}")
                ok = False
            if not ok:
                reason = str(job.get("_last_refusal_reason")
                             or "dispatch refused by preflight or SSH launch")
                # Launch failed: revert to queued so the job is not stuck,
                # and persist last_refusal_reason for cockpit/triage visibility.
                try:
                    with _locked_state(path, exclusive=True) as guard:
                        st = guard.state
                        hit = _find(st, str(job.get("id")))
                        if hit is not None and \
                                hit.get("status") == "running":
                            hit["status"] = "queued"
                            hit["assigned_host"] = None
                            hit["started_at"] = None
                            hit["last_refusal_reason"] = reason
                            hit["last_refusal_at"] = time.time()
                        guard.commit(st)
                except (OSError, _CorruptState):
                    pass
                assignments = [a for a in assignments
                               if a.get("id") != job.get("id")]
    return assignments


def cmd_dispatch_once(args: argparse.Namespace) -> int:
    hosts = _load_hosts(args.remotes_json)
    if hosts is None:
        return _fail(f"cannot load host states from {args.remotes_json!r}")
    path = resolve_state_file(args.state_file)
    if not path.exists() and args.dry_run:
        # Dry-run against an empty queue: still validate the remotes file.
        print(json.dumps({"assignments": [], "dry_run": True},
                         sort_keys=True))
        return 0
    assignments = dispatch_once(hosts, state_file=str(path),
                                dry_run=args.dry_run)
    print(json.dumps({"assignments": assignments,
                      "dry_run": bool(args.dry_run)}, sort_keys=True))
    return 0


def cmd_supervise(args: argparse.Namespace) -> int:
    """Detached wait: poll the remote log, then complete + wake coordinator."""
    job_id = str(args.id)
    host = str(args.host)
    remote_log = str(args.remote_log)
    label = str(args.label or job_id)
    state_file = resolve_state_file(args.state_file)
    try:
        timeout_s = float(args.timeout_s)
    except (TypeError, ValueError):
        timeout_s = 3600.0
    deadline = time.time() + max(60.0, timeout_s + 600.0)
    rc: int | None = None
    ssh_script = REPO / "scripts" / "remote_ssh.sh"
    while time.time() < deadline:
        try:
            proc = subprocess.run(
                [str(ssh_script), host,
                 f"tail -c 2000 {shlex.quote(remote_log)} 2>/dev/null || true"],
                cwd=str(REPO), capture_output=True, text=True, timeout=60)
            tail = proc.stdout or ""
        except (OSError, subprocess.TimeoutExpired):
            tail = ""
        for line in tail.splitlines():
            if "REMOTE_QUEUE_DONE" in line and f"id={job_id}" in line:
                m = line.split(f"id={job_id}", 1)[1]
                for tok in m.replace("=", " ").split():
                    if tok.lstrip("-").isdigit():
                        try:
                            rc = int(tok)
                        except ValueError:
                            continue
                        break
                break
        if rc is not None:
            break
        time.sleep(60)
    if rc is None:
        rc = 124  # supervisor deadline exceeded: fail closed as timeout
    # Note [Full compressed log archival] (Lane 84): archive the FULL
    # remote log locally (zstd/gzip, 7-day TTL) BEFORE marking the job
    # complete so the cockpit ``Log`` viewer serves history instantly
    # with zero SSH. A failed fetch never blocks completion or the
    # coordinator wake.
    try:
        try:
            from scripts import job_log_store as _jls
        except ImportError:  # pragma: no cover - direct-script fallback
            import job_log_store as _jls  # type: ignore[no-redef]
        _jls.archive_remote_log(job_id, host, remote_log, REPO)
    except Exception:
        pass
    # Note [Closed-loop job RCA (Lane 85)]: analyze the cached log tail
    # (false-green ``rc=0`` detection included) and persist the RCA so
    # the cockpit renders a ``warn`` pill + banner. Never blocks
    # completion or the coordinator wake.
    try:
        _rca_text: str | None = None
        try:
            _rca_text, _, _, _ = _jls.read_cached_log(job_id)
        except Exception:
            _rca_text = None
        if _rca_text:
            try:
                from scripts import job_rca as _rca
            except ImportError:  # pragma: no cover - direct-script fallback
                import job_rca as _rca  # type: ignore[no-redef]
            _rca.save_rca(job_id, _rca.analyze_log_text(
                job_id, rc, _rca_text, ""))
    except Exception:
        pass
    try:
        subprocess.run(
            [sys.executable, str(REPO / "scripts" / "remote_queue.py"),
             "--state-file", str(state_file),
             "complete", "--id", job_id, "--rc", str(rc)],
            cwd=str(REPO), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        pass
    try:
        subprocess.run(
            [sys.executable, str(REPO / "scripts" / "wake_coordinator.py"),
             "emit", "--queue", "builders", "--slot", host,
             "--rc", str(rc), "--job", label, "--pane", WAKE_PANE],
            cwd=str(REPO), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        pass
    return 0


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        description="Server-owned Remote Build & Test Queue (stdlib only).")
    p.add_argument("--state-file", default=None,
                   help="queue JSON path (default: $JVM_GHC_REMOTE_QUEUE_FILE "
                        "or /tmp/jvm-ghc-events/remote-queue.json)")
    sub = p.add_subparsers(dest="cmd", required=True)

    e = sub.add_parser("enqueue", help="append one queued job")
    e.add_argument("--label", required=True)
    e.add_argument("--cmd", required=True)
    e.add_argument("--host", default="any",
                   help="'any', 'mac-pool'/'any-mac', "
                        "'linux-pool'/'any-linux', or one of "
                        "aarch64-darwin-{1,3,4,5}.lan, x86_64-linux-9")
    e.add_argument("--priority", default="P1", help="P0|P1|P2")
    e.add_argument("--timeout-s", default=3600,
                   help="positive seconds, <= 21600")
    e.add_argument("--skip-preflight", action="store_true",
                   help="skip the Layer 1 static command lint "
                        "(default: lint and fail closed with exit 2)")
    e.add_argument("--quiet-on-success", action="store_true",
                   help="wrap the remote command in scripts/quiet_runner.py: "
                        "silent on success, high-context packet on failure")
    e.set_defaults(func=cmd_enqueue)

    c = sub.add_parser("cancel", help="cancel a queued job")
    c.add_argument("--id", required=True)
    c.set_defaults(func=cmd_cancel)

    l = sub.add_parser("list", help="print counts and job rows")
    l.add_argument("--json", action="store_true")
    l.set_defaults(func=cmd_list)

    s = sub.add_parser("status", help="print counts and job rows")
    s.add_argument("--json", action="store_true")
    s.set_defaults(func=cmd_status)

    d = sub.add_parser("dispatch-once",
                       help="feed idle hosts once (or plan with --dry-run)")
    d.add_argument("--remotes-json", required=True,
                   help="project-live-remotes.json (or {hosts: [...]}) path")
    d.add_argument("--dry-run", action="store_true")
    d.set_defaults(func=cmd_dispatch_once)

    f = sub.add_parser("complete", help="mark a running job done/failed")
    f.add_argument("--id", required=True)
    f.add_argument("--rc", required=True)
    f.set_defaults(func=cmd_complete)

    sup = sub.add_parser("_supervise",
                         help="detached remote-log wait (internal)")
    sup.add_argument("--id", required=True)
    sup.add_argument("--host", required=True)
    sup.add_argument("--remote-log", required=True)
    sup.add_argument("--label", default="")
    sup.add_argument("--timeout-s", default=3600)
    sup.add_argument("--state-file", default=argparse.SUPPRESS,
                     help=argparse.SUPPRESS)
    sup.set_defaults(func=cmd_supervise)
    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    raise SystemExit(main())
