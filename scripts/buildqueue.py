#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""BUILDQUEUE.md ground-truth parser, mutator, and standing auto-refill.

The build queue is a human-editable Markdown file (repo root ``BUILDQUEUE.md``)
with three managed sections: ``## Queued``, ``## Standing Auto-Refill`` and
``## Completed (Recent)``.  This module parses and mutates only the managed
checkbox lines, preserving all other prose, comments, and headings verbatim.

All mutations take ``fcntl.flock`` (exclusive) on the queue file and rewrite it
atomically (temp file in the same directory + ``os.replace``).

Ephemeral runtime state (currently running jobs: host, PID, remote log path,
``started_at``) lives in ``/tmp/jvm-ghc-events/buildqueue-runtime.json``
(override with ``--runtime-file`` / ``JVM_GHC_BUILDQUEUE_RUNTIME``) and is
never committed to Git.

Stdlib only.
"""

from __future__ import annotations

import argparse
import datetime
import fcntl
import json
import os
import re
import shlex
import subprocess
import sys
import tempfile
import time
from itertools import chain

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_QUEUE = os.path.join(REPO, "BUILDQUEUE.md")
DEFAULT_RUNTIME = os.environ.get(
    "JVM_GHC_BUILDQUEUE_RUNTIME",
    "/tmp/jvm-ghc-events/buildqueue-runtime.json",
)

PRIORITIES = ("P0", "P1", "P2")
PRIORITY_RANK = {"P0": 0, "P1": 1, "P2": 2}
HOSTS = (
    "any",
    "aarch64-darwin-1.lan",
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)
BUILD_HOSTS = [h for h in HOSTS if h != "any"]
MAX_TIMEOUT_S = 14400

# Named safe presets usable via ``[preset:<name>]`` instead of ``[cmd:...]``.
#
# Every preset is a shell command a remote builder can execute verbatim
# (exit 0 on success): script entry points are repo-relative, required
# CLI flags are present (``run_flagship_real_builds.py`` refuses
# without ``--check``; ``run_native_vs_jvm_bench.py`` refuses without
# ``--out``; ``run_stackage_matrix.py`` refuses a bare ``--shard``
# without ``--all``/``--packages``/``--wave``), ``make`` chains order
# ``rts-build-fast`` before ``compiler-build-fast`` (enforced by
# ``scripts/jvm_module_build_fast.py``), and ``stock`` jobs use the
# zero-Hadrian stock runners (``run_upstream_runtests.py`` /
# ``run_upstream_runtests.py --use-test-mk``), never the JVM-harness
# admitted controller (``ghc_testsuite_run.py`` only knows JVM/native-JVM
# targets and requires a leased compiler environment).
PRESETS = {
    "stock-stable-ghc-delta-rca": (
        "python3 scripts/run_upstream_runtests.py"
        " --target stock-stable-ghc --way normal --threads 4"
        ' --hc "$(command -v ghc)"'
        ' --ghc-src "${GHC_SRC:-$GHC_JVM_SRC}"'
    ),
    "stackage-matrix-shard-1-4": (
        "python3 scripts/run_stackage_matrix.py --shard 1/4 --all --jobs 4"
    ),
    "stackage-matrix-shard-2-4": (
        "python3 scripts/run_stackage_matrix.py --shard 2/4 --all --jobs 4"
    ),
    "post-wave44-clean-nofib-suite35": (
        "make rts-build-fast compiler-build-fast && "
        "python3 scripts/run_nofib.py --speed fast --jvm temurin --forks 3"
    ),
    "perf-freshness-snapshot": (
        "make rts-build-fast validator-build-fast compiler-build-fast compiler-test-build-fast && "
        "(test -f .build/boot-archive/bootlib.index.json && test -d .build/boot-archive/licenses"
        " || (make prepare-demo-stage DEMO_SNAPSHOT_FROM=/tmp/d3-boot-snap && make prepare-boot-archive)) && "
        "python3 scripts/refresh_boot_archive.py && "
        "python3 scripts/run_native_vs_jvm_bench.py --tier 1,2,3"
        " --mode warm --opt O1 --jvm temurin --budget-seconds 2400"
        " --out /tmp/bq-perf-freshness"
    ),
    "stackage-next-shard": (
        "python3 scripts/run_stackage_matrix.py --all --jobs 4"
    ),
    "flagship-next-app":
        "python3 scripts/run_flagship_real_builds.py --check",
    "stock-runtests-refresh": (
        "make rts-build-fast compiler-build-fast && "
        "python3 scripts/run_upstream_runtests.py --use-test-mk"
        " --target stock-stable-ghc --way normal --threads 4"
        ' --hc "$(command -v ghc)"'
        ' --ghc-src "${GHC_SRC:-$GHC_JVM_SRC}"'
    ),
}

# Standing rules in evaluation order (must match BUILDQUEUE.md).
STANDING_RULES = (
    "perf-freshness",
    "stackage-next-shard",
    "flagship-next-app",
    "stock-runtests-refresh",
)

TAG_RE = re.compile(r"\[([A-Za-z0-9_.-]+)(?::([^\]]*))?\]")
CHECKBOX_RE = re.compile(r"^(\s*)- \[( |x)\]\s+\*\*(.+?)\*\*\s*(.*)$")
HEADING_RE = re.compile(r"^(#{1,6})\s+(.*?)\s*$")
DURATION_RE = re.compile(r"^(\d+)(s|m|h)?$")
ID_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$")


class QueueError(ValueError):
    """Fail-closed validation error; the queue file is left unmodified."""


def parse_duration_s(raw: str) -> int:
    m = DURATION_RE.match(raw.strip())
    if not m:
        raise QueueError(f"invalid duration {raw!r} (want e.g. 3600s, 60m, 2h)")
    mult = {"s": 1, "m": 60, "h": 3600}
    return int(m.group(1)) * mult[m.group(2) or "s"]


def format_duration_s(seconds: int) -> str:
    return f"{seconds}s"


def parse_tags(text: str) -> tuple[dict[str, str | bool], list[str]]:
    """Parse ``[key:val]`` / ``[P0]`` tags. Returns (tags, errors)."""
    tags: dict[str, str | bool] = {}
    errors: list[str] = []
    for m in TAG_RE.finditer(text):
        key, val = m.group(1), m.group(2)
        if val is None:
            if key in PRIORITIES:
                if "priority" in tags:
                    errors.append(f"duplicate priority tag [{key}]")
                tags["priority"] = key
            else:
                errors.append(f"unknown bare tag [{key}]")
        else:
            if key in tags:
                errors.append(f"duplicate tag [{key}:...]")
            tags[key] = val
    return tags, errors


def _parse_checkbox(line: str, lineno: int) -> dict | None:
    m = CHECKBOX_RE.match(line.rstrip("\n"))
    if not m:
        return None
    title = m.group(3).strip()
    tags, tag_errors = parse_tags(m.group(4))
    return {
        "title": title,
        "done": m.group(2) == "x",
        "tags": tags,
        "tag_errors": tag_errors,
        "lineno": lineno,
        "indent": m.group(1),
    }


def parse_queue_file(path: str = DEFAULT_QUEUE) -> dict:
    """Parse the queue file. Returns sections, jobs, rules, and raw lines.

    Raises :exc:`QueueError` (fail closed, queue left unmodified) when the
    file is missing-as-a-directory, undecodable, or otherwise unreadable.
    """
    try:
        with open(path, "r", encoding="utf-8") as fh:
            lines = fh.readlines()
    except FileNotFoundError:
        raise
    except (OSError, ValueError) as exc:
        raise QueueError(f"cannot read queue file {path}: {exc}") from exc
    queued: list[dict] = []
    completed: list[dict] = []
    rules: list[dict] = []
    section: str | None = None
    headings: set[str] = set()
    for i, line in enumerate(lines):
        hm = HEADING_RE.match(line.strip())
        if hm and hm.group(1) == "##":
            section = hm.group(2).strip()
            headings.add(section)
        cb = _parse_checkbox(line, i + 1)
        if cb is None:
            continue
        # Fold indented continuation lines (wrapped tag prose) into the entry
        # so humans may wrap long machine-tag lines. A continuation line is an
        # indented non-checkbox, non-heading line.
        extra: list[str] = []
        j = i + 1
        while j < len(lines):
            nxt = lines[j]
            if not nxt.startswith((" ", "\t")) or not nxt.strip():
                break
            if HEADING_RE.match(nxt.strip()) or _parse_checkbox(nxt, j + 1):
                break
            extra.append(nxt.strip())
            j += 1
        if extra:
            merged = line.rstrip("\n") + " " + " ".join(extra)
            cb = _parse_checkbox(merged, i + 1) or cb
        if section == "Queued":
            queued.append(cb)
        elif section == "Completed (Recent)":
            completed.append(cb)
        if "rule" in cb["tags"] and isinstance(cb["tags"]["rule"], str):
            rules.append({**cb, "section": section})
    return {
        "path": path,
        "lines": lines,
        "queued": queued,
        "completed": completed,
        "rules": rules,
        "headings": headings,
    }


def _validate_job(cb: dict, seen_ids: set[str]) -> list[str]:
    errors = list(cb["tag_errors"])
    title = cb["title"]
    tags = cb["tags"]
    if not title:
        errors.append(f"line {cb['lineno']}: empty title")
    job_id = tags.get("id")
    if not isinstance(job_id, str) or not job_id or not ID_RE.match(job_id):
        errors.append(f"line {cb['lineno']}: invalid/empty job id [{job_id}]")
    elif job_id in seen_ids:
        errors.append(f"line {cb['lineno']}: duplicate job id [{job_id}]")
    else:
        seen_ids.add(job_id)
    prio = tags.get("priority")
    if prio not in PRIORITIES:
        errors.append(f"line {cb['lineno']}: invalid priority [{prio}] (want P0/P1/P2)")
    host = tags.get("host")
    if host not in HOSTS:
        errors.append(f"line {cb['lineno']}: unknown host [{host}]")
    timeout_raw = tags.get("timeout")
    if not isinstance(timeout_raw, str) or not timeout_raw:
        errors.append(f"line {cb['lineno']}: missing timeout")
    else:
        try:
            secs = parse_duration_s(timeout_raw)
        except QueueError as exc:
            errors.append(f"line {cb['lineno']}: {exc}")
        else:
            if secs <= 0 or secs > MAX_TIMEOUT_S:
                errors.append(
                    f"line {cb['lineno']}: timeout {timeout_raw} out of range"
                    f" (1s..{MAX_TIMEOUT_S}s)"
                )
    cmd = tags.get("cmd")
    preset = tags.get("preset")
    if cmd is not None and preset is not None:
        errors.append(f"line {cb['lineno']}: [cmd:...] and [preset:...] are exclusive")
    elif preset is not None:
        if preset not in PRESETS:
            errors.append(f"line {cb['lineno']}: unknown preset [{preset}]")
    elif not isinstance(cmd, str) or not cmd.strip():
        errors.append(f"line {cb['lineno']}: invalid/empty command")
    rule = tags.get("rule")
    if rule is not None and (
        not isinstance(rule, str) or rule not in STANDING_RULES
    ):
        errors.append(f"line {cb['lineno']}: unknown rule [{rule}]")
    return errors


def validate_queue(path: str = DEFAULT_QUEUE) -> list[str]:
    """Fail-closed validation. Returns a list of error strings (empty = OK)."""
    try:
        parsed = parse_queue_file(path)
    except FileNotFoundError:
        return [f"queue file not found: {path}"]
    except QueueError as exc:
        return [str(exc)]
    except OSError as exc:
        return [f"cannot read queue file {path}: {exc}"]
    errors: list[str] = []
    for need in ("Queued", "Standing Auto-Refill", "Completed (Recent)"):
        if need not in parsed["headings"]:
            errors.append(f"missing section: ## {need}")
    seen_ids: set[str] = set()
    for cb in parsed["queued"]:
        if cb["done"]:
            errors.append(f"line {cb['lineno']}: done entry inside ## Queued")
        errors.extend(_validate_job(cb, seen_ids))
    for cb in parsed["completed"]:
        if not cb["done"]:
            errors.append(f"line {cb['lineno']}: open entry inside ## Completed (Recent)")
        errors.extend(_validate_job(cb, seen_ids))
        tags = cb["tags"]
        try:
            int(str(tags.get("rc", "0")))
        except ValueError:
            errors.append(f"line {cb['lineno']}: invalid [rc:...]")
        try:
            parse_duration_s(str(tags.get("dur", "0s")))
        except QueueError as exc:
            errors.append(f"line {cb['lineno']}: bad [dur:...]: {exc}")
        finished = tags.get("finished")
        if not isinstance(finished, str) or not finished:
            errors.append(f"line {cb['lineno']}: missing [finished:...]")
        else:
            try:
                datetime.datetime.fromisoformat(finished.replace("Z", "+00:00"))
            except ValueError:
                errors.append(f"line {cb['lineno']}: bad [finished:{finished}]")
    if len(parsed["completed"]) > 25:
        errors.append(
            f"## Completed (Recent) holds {len(parsed['completed'])} entries (max 25)"
        )
    return errors


def _lock_and_read(path: str) -> tuple[int, list[str]]:
    fd = os.open(path, os.O_RDWR | os.O_CREAT, 0o644)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        with os.fdopen(os.dup(fd), "r", encoding="utf-8") as fh:
            return fd, fh.readlines()
    except Exception:
        os.close(fd)
        raise


def _atomic_replace_locked(fd: int, path: str, lines: list[str]) -> None:
    directory = os.path.dirname(os.path.abspath(path)) or "."
    tmp_fd, tmp_path = tempfile.mkstemp(
        dir=directory, prefix=".buildqueue.", suffix=".tmp"
    )
    try:
        with os.fdopen(tmp_fd, "w", encoding="utf-8") as fh:
            fh.writelines(lines)
            fh.flush()
            os.fsync(fh.fileno())
        os.replace(tmp_path, path)
        _fsync_dir(directory)
    except Exception:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass
        raise
    finally:
        try:
            fcntl.flock(fd, fcntl.LOCK_UN)
        finally:
            os.close(fd)


def _section_bounds(lines: list[str], name: str) -> tuple[int, int] | None:
    """Return (start, end) line indexes for ``## <name>`` (end exclusive)."""
    start: int | None = None
    for i, line in enumerate(lines):
        hm = HEADING_RE.match(line.strip())
        if hm and hm.group(1) == "##":
            if start is not None:
                return (start, i)
            if hm.group(2).strip() == name:
                start = i + 1
    if start is None:
        return None
    return (start, len(lines))


def _mutate_queue(path: str, mutate) -> None:
    fd, lines = _lock_and_read(path)
    try:
        new_lines = mutate(lines)
        _atomic_replace_locked(fd, path, new_lines)
    except Exception:
        try:
            fcntl.flock(fd, fcntl.LOCK_UN)
            os.close(fd)
        except OSError:
            pass
        raise


def _next_seq_id(existing: set[str], prefix: str) -> str:
    """Smallest free ``PREFIX-NNN`` id in one pass (no quadratic retry loop).

    *prefix* carries its trailing dash (``"bq-"``, ``"bq-auto-"``).
    Collects only ids in the exact form the legacy
    ``while f"bq-{base:03d}" in existing`` scan generates
    (``f"{n:03d}"`` canonical spelling, ``n >= 1``: ``"bq-1"`` never
    blocked ``"bq-001"``) and returns the minimum excluded positive
    integer — byte-identical to the legacy scan.
    """
    used: set[int] = set()
    for job_id in existing:
        if not job_id.startswith(prefix):
            continue
        suffix = job_id[len(prefix):]
        if not suffix.isdigit():
            continue
        number = int(suffix)
        if number >= 1 and suffix == f"{number:03d}":
            used.add(number)
    candidate = 1
    while candidate in used:
        candidate += 1
    return f"{prefix}{candidate:03d}"


def format_job_line(job: dict, done: bool = False) -> str:
    # Single-pass join (was repeated `+=` quadratic concatenation).
    parts = [
        f"[id:{job['id']}]",
        f"[{job['priority']}]",
        f"[host:{job['host']}]",
        f"[timeout:{format_duration_s(job['timeout_s'])}]",
    ]
    if job.get("cmd"):
        parts.append(f"[cmd:{job['cmd']}]")
    else:
        parts.append(f"[preset:{job['preset']}]")
    if job.get("rule"):
        parts.append(f"[rule:{job['rule']}]")
    if done:
        parts.append(f"[rc:{job.get('rc', 0)}]")
        parts.append(f"[dur:{job.get('dur', '0s')}]")
        parts.append(f"[finished:{job.get('finished', '')}]")
    tags = " ".join(parts)
    box = "x" if done else " "
    return f"- [{box}] **{job['title']}** `{tags}`\n"


def _job_from_checkbox(cb: dict) -> dict:
    tags = cb["tags"]
    job = {
        "title": cb["title"],
        "id": tags.get("id"),
        "priority": tags.get("priority", "P1"),
        "host": tags.get("host", "any"),
        "timeout_s": 3600,
        "done": cb["done"],
        "lineno": cb["lineno"],
    }
    try:
        job["timeout_s"] = parse_duration_s(str(tags.get("timeout", "3600s")))
    except QueueError:
        pass
    if isinstance(tags.get("cmd"), str):
        job["cmd"] = tags["cmd"]
    if isinstance(tags.get("preset"), str):
        job["preset"] = tags["preset"]
    if isinstance(tags.get("rule"), str):
        job["rule"] = tags["rule"]
    for extra in ("rc", "dur", "finished"):
        if extra in tags:
            job[extra] = tags[extra]
    return job


def list_state(
    queue_path: str = DEFAULT_QUEUE, runtime_path: str = DEFAULT_RUNTIME
) -> dict:
    parsed = parse_queue_file(queue_path)
    return {
        "queued": [_job_from_checkbox(cb) for cb in parsed["queued"]],
        "completed": [_job_from_checkbox(cb) for cb in parsed["completed"]],
        "standing_rules": standing_rule_specs(queue_path),
        "running": load_runtime(runtime_path).get("running", {}),
    }


# ---------------------------------------------------------------------------
# Runtime state (ephemeral, never in Git)
# ---------------------------------------------------------------------------

def load_runtime(runtime_path: str = DEFAULT_RUNTIME) -> dict:
    try:
        with open(runtime_path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        if isinstance(data, dict):
            data.setdefault("running", {})
            return data
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        pass
    return {"running": {}}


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


def save_runtime(data: dict, runtime_path: str = DEFAULT_RUNTIME) -> None:
    directory = os.path.dirname(os.path.abspath(runtime_path)) or "."
    os.makedirs(directory, exist_ok=True)
    tmp_fd, tmp_path = tempfile.mkstemp(dir=directory, prefix=".bq-rt.", suffix=".tmp")
    try:
        with os.fdopen(tmp_fd, "w", encoding="utf-8") as fh:
            json.dump(data, fh, indent=2, sort_keys=True)
            fh.write("\n")
            fh.flush()
            os.fsync(fh.fileno())
        os.replace(tmp_path, runtime_path)
        _fsync_dir(directory)
    except Exception:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass
        raise


# ---------------------------------------------------------------------------
# Mutations: enqueue / cancel / complete
# ---------------------------------------------------------------------------

def _check_new_job(
    title: str,
    job_id: str,
    priority: str,
    host: str,
    timeout_s: int,
    cmd: str | None,
    preset: str | None,
    existing_ids: set[str],
) -> list[str]:
    errors: list[str] = []
    if not title or not title.strip():
        errors.append("invalid/empty title")
    if not job_id or not ID_RE.match(job_id):
        errors.append(f"invalid/empty job id [{job_id}]")
    elif job_id in existing_ids:
        errors.append(f"duplicate job id [{job_id}]")
    if priority not in PRIORITIES:
        errors.append(f"invalid priority [{priority}] (want P0/P1/P2)")
    if host not in HOSTS:
        errors.append(f"unknown host [{host}]")
    if timeout_s <= 0 or timeout_s > MAX_TIMEOUT_S:
        errors.append(f"timeout {timeout_s}s out of range (1s..{MAX_TIMEOUT_S}s)")
    if cmd is not None and preset is not None:
        errors.append("[cmd:...] and [preset:...] are exclusive")
    elif preset is not None:
        if preset not in PRESETS:
            errors.append(f"unknown preset [{preset}]")
    elif not cmd or not cmd.strip():
        errors.append("invalid/empty command")
    return errors


def enqueue(
    title: str,
    cmd: str | None = None,
    preset: str | None = None,
    priority: str = "P1",
    host: str = "any",
    timeout_s: int = 3600,
    job_id: str | None = None,
    rule: str | None = None,
    queue_path: str = DEFAULT_QUEUE,
    runtime_path: str = DEFAULT_RUNTIME,
) -> dict:
    if isinstance(timeout_s, str):
        timeout_s = parse_duration_s(timeout_s)
    parsed = parse_queue_file(queue_path)
    # Single-pass id set (was a temp concatenated list + set copy).
    existing = {str(cb["tags"].get("id"))
                for cb in chain(parsed["queued"], parsed["completed"])}
    existing |= set(load_runtime(runtime_path).get("running", {}).keys())
    if job_id is None:
        job_id = _next_seq_id(existing, "bq-")
    job = {
        "title": title.strip(),
        "id": job_id,
        "priority": priority,
        "host": host,
        "timeout_s": timeout_s,
    }
    if cmd is not None:
        job["cmd"] = cmd
    if preset is not None:
        job["preset"] = preset
    if rule is not None:
        if rule not in STANDING_RULES:
            raise QueueError(f"unknown rule [{rule}]")
        job["rule"] = rule
    errors = _check_new_job(
        job["title"], job_id, priority, host, timeout_s, cmd, preset, existing
    )
    if errors:
        raise QueueError("; ".join(errors))

    def _mut(lines: list[str]) -> list[str]:
        bounds = _section_bounds(lines, "Queued")
        if bounds is None:
            raise QueueError("missing section: ## Queued")
        _, end = bounds
        insert_at = end
        for i in range(bounds[0], end):
            if i == end - 1 and not lines[i].strip():
                insert_at = i
                break
        return lines[:insert_at] + [format_job_line(job)] + lines[insert_at:]

    _mutate_queue(queue_path, _mut)
    return job


def cancel(
    job_id: str,
    queue_path: str = DEFAULT_QUEUE,
    runtime_path: str = DEFAULT_RUNTIME,  # noqa: ARG001 (symmetric API)
) -> dict:
    parsed = parse_queue_file(queue_path)
    match = [cb for cb in parsed["queued"] if cb["tags"].get("id") == job_id]
    if not match:
        raise QueueError(f"no queued job [{job_id}]")
    removed = _job_from_checkbox(match[0])

    def _mut(lines: list[str]) -> list[str]:
        bounds = _section_bounds(lines, "Queued")
        if bounds is None:
            raise QueueError("missing section: ## Queued")
        out = []
        dropped = False
        for i, line in enumerate(lines):
            if bounds[0] <= i < bounds[1] and not dropped:
                cb = _parse_checkbox(line, i + 1)
                if cb is not None and cb["tags"].get("id") == job_id:
                    dropped = True
                    continue
            out.append(line)
        if not dropped:
            raise QueueError(f"no queued job [{job_id}]")
        return out

    _mutate_queue(queue_path, _mut)
    return removed


def complete(
    job_id: str,
    host: str = "any",
    rc: int = 0,
    dur: str = "0s",
    finished: str | None = None,
    queue_path: str = DEFAULT_QUEUE,
    runtime_path: str = DEFAULT_RUNTIME,
) -> dict:
    parsed = parse_queue_file(queue_path)
    match = [cb for cb in parsed["queued"] if cb["tags"].get("id") == job_id]
    if not match:
        raise QueueError(f"no queued job [{job_id}]")
    job = _job_from_checkbox(match[0])
    if host not in HOSTS:
        raise QueueError(f"unknown host [{host}]")
    job["host"] = host
    try:
        job["rc"] = int(rc)
    except (TypeError, ValueError) as exc:
        raise QueueError(f"invalid [rc:{rc}]: {exc}") from exc
    if isinstance(dur, str):
        dur_s = dur
    else:
        try:
            dur_s = format_duration_s(int(dur))
        except (TypeError, ValueError) as exc:
            raise QueueError(f"invalid [dur:{dur}]: {exc}") from exc
    try:
        parse_duration_s(dur_s)
    except QueueError as exc:
        raise QueueError(f"invalid [dur:{dur_s}]: {exc}") from exc
    job["dur"] = dur_s
    if finished is None:
        finished = (
            datetime.datetime.now(datetime.timezone.utc)
            .replace(microsecond=0)
            .isoformat()
            .replace("+00:00", "Z")
        )
    try:
        datetime.datetime.fromisoformat(finished.replace("Z", "+00:00"))
    except (AttributeError, TypeError, ValueError) as exc:
        raise QueueError(f"bad [finished:{finished}]: {exc}") from exc
    job["finished"] = finished

    def _mut(lines: list[str]) -> list[str]:
        qb = _section_bounds(lines, "Queued")
        cb_ = _section_bounds(lines, "Completed (Recent)")
        if qb is None or cb_ is None:
            raise QueueError("missing ## Queued / ## Completed (Recent) section")
        kept: list[str] = []
        dropped = False
        for i, line in enumerate(lines):
            if qb[0] <= i < qb[1] and not dropped:
                cbx = _parse_checkbox(line, i + 1)
                if cbx is not None and cbx["tags"].get("id") == job_id:
                    dropped = True
                    continue
            kept.append(line)
        if not dropped:
            raise QueueError(f"no queued job [{job_id}]")
        cbounds = _section_bounds(kept, "Completed (Recent)")
        assert cbounds is not None
        _, cend = cbounds
        insert_at = cend
        for i in range(cbounds[0], cend):
            if kept[i].strip().startswith("<!--"):
                insert_at = i
                break
            if i == cend - 1 and not kept[i].strip():
                insert_at = i
                break
        new_completed = format_job_line(job, done=True)
        out = kept[:insert_at] + [new_completed] + kept[insert_at:]
        # Trim to the newest 25 completed entries in one pass (was
        # pop-oldest + full section rescan per excess entry).
        ncb = _section_bounds(out, "Completed (Recent)")
        assert ncb is not None
        idx = [i for i in range(ncb[0], ncb[1]) if _parse_checkbox(out[i], i + 1)]
        if len(idx) > 25:
            drop = set(idx[:len(idx) - 25])
            out = [line for i, line in enumerate(out) if i not in drop]
        return out

    _mutate_queue(queue_path, _mut)
    rt = load_runtime(runtime_path)
    if job_id in rt.get("running", {}):
        del rt["running"][job_id]
        save_runtime(rt, runtime_path)
    return job


# ---------------------------------------------------------------------------
# Standing auto-refill
# ---------------------------------------------------------------------------

def standing_rule_specs(queue_path: str = DEFAULT_QUEUE) -> list[dict]:
    """Parse the ``## Standing Auto-Refill`` rule lines (ordered, human text kept)."""
    try:
        parsed = parse_queue_file(queue_path)
    except OSError:
        return []
    specs: list[dict] = []
    seen_rules: set[str] = set()
    for cb in parsed["rules"]:
        # Only lines under ``## Standing Auto-Refill`` define standing rules;
        # historical ``## Completed (Recent)`` or ``## Queued`` entries also
        # carry ``[rule:...]`` provenance tags and must never overwrite a
        # standing rule's ``[paused:true]`` or cooldown settings.
        if cb.get("section") != "Standing Auto-Refill":
            continue
        tags = cb["tags"]
        rule = tags.get("rule")
        if not isinstance(rule, str) or rule not in STANDING_RULES:
            continue
        if rule in seen_rules:
            continue
        seen_rules.add(rule)
        try:
            cooldown_s = parse_duration_s(str(tags.get("cooldown", "1h")))
        except QueueError:
            cooldown_s = 3600
        try:
            timeout_s = parse_duration_s(str(tags.get("timeout", "14400s")))
        except QueueError:
            timeout_s = MAX_TIMEOUT_S
        host = tags.get("host", "any")
        if host not in HOSTS:
            host = "any"
        priority = tags.get("priority", "P1")
        if priority not in PRIORITIES:
            priority = "P1"
        preset = tags.get("preset") if isinstance(tags.get("preset"), str) else None
        cmd = tags.get("cmd") if isinstance(tags.get("cmd"), str) else None
        paused = str(tags.get("paused", "")).strip().lower() in {"1", "true", "yes"}
        specs.append(
            {
                "rule": rule,
                "title": cb["title"],
                "host": host,
                "cooldown_s": cooldown_s,
                "priority": priority,
                "timeout_s": timeout_s,
                "preset": preset,
                "cmd": cmd,
                "paused": paused,
            }
        )
    order = {name: i for i, name in enumerate(STANDING_RULES)}
    specs.sort(key=lambda s: order.get(s["rule"], 99))
    # Rules documented in prose but missing a machine line still apply with defaults.
    seen = {s["rule"] for s in specs}
    for name in STANDING_RULES:
        if name not in seen:
            specs.append(
                {
                    "rule": name,
                    "title": name,
                    "host": "any" if name != "perf-freshness" else "aarch64-darwin-3.lan",
                    "cooldown_s": 8 * 3600,
                    "priority": "P2",
                    "timeout_s": MAX_TIMEOUT_S,
                    "preset": None,
                    "cmd": None,
                }
            )
    return specs


def _utcnow() -> datetime.datetime:
    return datetime.datetime.now(datetime.timezone.utc)


def _parse_ts(raw: str) -> datetime.datetime | None:
    try:
        dt = datetime.datetime.fromisoformat(str(raw).replace("Z", "+00:00"))
    except (ValueError, TypeError):
        return None
    if dt.tzinfo is None:
        dt = dt.replace(tzinfo=datetime.timezone.utc)
    return dt


def _perf_freshness(repo_root: str) -> tuple[bool, str]:
    path = os.path.join(repo_root, "docs", "reports", "perf-history.json")
    try:
        with open(path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        snaps = data.get("snapshots", []) if isinstance(data, dict) else []
        latest: datetime.datetime | None = None
        for snap in snaps:
            ts = _parse_ts(snap.get("timestamp", "")) if isinstance(snap, dict) else None
            if ts is not None and (latest is None or ts > latest):
                latest = ts
        if latest is None:
            return True, "no perf-history snapshots yet"
        age_h = (_utcnow() - latest).total_seconds() / 3600.0
        if age_h > 8.0:
            return True, f"latest snapshot {age_h:.1f}h old"
        return False, f"latest snapshot {age_h:.1f}h old (fresh)"
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        return True, "perf-history.json missing/unreadable"


def _stackage_next_shard(repo_root: str) -> tuple[bool, str]:
    path = os.path.join(repo_root, "docs", "reports", "stackage-matrix-runs.json")
    try:
        with open(path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        cells = data.get("cells", {}) if isinstance(data, dict) else {}
        pending = sorted(
            str(k).split("\x00")[0]
            for k, v in cells.items()
            if isinstance(v, dict) and v.get("status") == "PENDING"
        )
        if pending:
            return True, f"{len(pending)} cells pending (e.g. {pending[0]})"
        return False, "no PENDING stackage cells"
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        return False, "stackage-matrix-runs.json missing/unreadable"


def _flagship_next_app(repo_root: str) -> tuple[bool, str]:
    path = os.path.join(repo_root, "docs", "reports", "flagship-apps-status.json")
    try:
        with open(path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        apps = data.get("apps", []) if isinstance(data, dict) else []
        done_states = {"pass", "done", "built-ok", "full-pass", "pass-full"}
        pending = [
            str(a.get("name"))
            for a in apps
            if isinstance(a, dict) and str(a.get("status", "")).lower() not in done_states
        ]
        if pending:
            return True, f"next pending app: {pending[0]}"
        return False, "all flagship apps fully built"
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        return False, "flagship-apps-status.json missing/unreadable"


def _stock_runtests_refresh(repo_root: str) -> tuple[bool, str]:
    path = os.path.join(repo_root, "docs", "reports", "ghc-stock-runtests.json")
    try:
        with open(path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        ts = _parse_ts(data.get("generated_at_utc", "")) if isinstance(data, dict) else None
        if ts is None:
            return True, "stock runtests timestamp unknown"
        age_h = (_utcnow() - ts).total_seconds() / 3600.0
        if age_h > 24.0:
            return True, f"stock run {age_h:.1f}h old"
        return False, f"stock run {age_h:.1f}h old (fresh)"
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        return True, "ghc-stock-runtests.json missing/unreadable"


RULE_PROBES = {
    "perf-freshness": _perf_freshness,
    "stackage-next-shard": _stackage_next_shard,
    "flagship-next-app": _flagship_next_app,
    "stock-runtests-refresh": _stock_runtests_refresh,
}

RULE_SYNTH = {
    "perf-freshness": {
        "title": "standing perf-freshness snapshot (auto)",
        "priority": "P1",
        "host": "aarch64-darwin-3.lan",
        "timeout_s": 14400,
        "preset": "perf-freshness-snapshot",
    },
    "stackage-next-shard": {
        "title": "standing stackage-next-shard (auto)",
        "priority": "P1",
        "host": "any",
        "timeout_s": 14400,
        "preset": "stackage-next-shard",
    },
    "flagship-next-app": {
        "title": "standing flagship-next-app (auto)",
        "priority": "P2",
        "host": "any",
        "timeout_s": 14400,
        "preset": "flagship-next-app",
    },
    "stock-runtests-refresh": {
        "title": "standing stock-runtests-refresh (auto)",
        "priority": "P2",
        "host": "any",
        "timeout_s": 14400,
        "preset": "stock-runtests-refresh",
    },
}


def _cooldown_index(
    parsed: dict, running: dict,
) -> tuple[dict[str, object], dict[str, str], dict[str, datetime.datetime]]:
    """Single-pass rule indexes for cooldown checks (one scan total).

    Returns ``(queued_rule, running_rule, latest_done)`` mapping each
    rule to its queued job id, running job id, and latest completed
    ``finished`` timestamp — the same data :func:`_rule_cooldown_blocked`
    rescans per rule, computed once for all ``STANDING_RULES``.
    """
    queued_rule: dict[str, object] = {}
    for cb in parsed.get("queued", []):
        rule = cb["tags"].get("rule")
        if isinstance(rule, str) and rule not in queued_rule:
            queued_rule[rule] = cb["tags"].get("id")
    running_rule: dict[str, str] = {}
    for job_id, info in running.items():
        if isinstance(info, dict):
            rule = info.get("rule")
            if isinstance(rule, str) and rule not in running_rule:
                running_rule[rule] = job_id
    latest_done: dict[str, datetime.datetime] = {}
    for cb in parsed.get("completed", []):
        rule = cb["tags"].get("rule")
        if not isinstance(rule, str):
            continue
        ts = _parse_ts(str(cb["tags"].get("finished", "")))
        if ts is None:
            continue
        if rule not in latest_done or ts > latest_done[rule]:
            latest_done[rule] = ts
    return queued_rule, running_rule, latest_done


def _rule_cooldown_blocked(
    rule: str, cooldown_s: int, parsed: dict, running: dict,
    now: datetime.datetime,
) -> tuple[bool, str]:
    for cb in parsed.get("queued", []):
        if cb["tags"].get("rule") == rule:
            return True, f"rule {rule} already queued as {cb['tags'].get('id')}"
    for job_id, info in running.items():
        if isinstance(info, dict) and info.get("rule") == rule:
            return True, f"rule {rule} already running as {job_id}"
    latest: datetime.datetime | None = None
    for cb in parsed["completed"]:
        if cb["tags"].get("rule") == rule:
            ts = _parse_ts(str(cb["tags"].get("finished", "")))
            if ts is not None and (latest is None or ts > latest):
                latest = ts
    if latest is not None and (now - latest).total_seconds() < cooldown_s:
        return True, f"rule {rule} completed within cooldown"
    return False, ""


def pick_next_for_host(
    host: str,
    loadavg: float | None = None,
    queue_path: str = DEFAULT_QUEUE,
    runtime_path: str = DEFAULT_RUNTIME,
    repo_root: str = REPO,
    persist: bool = True,
    now: datetime.datetime | None = None,
    exclude_ids: set[str] | None = None,
) -> dict | None:
    """Pick the next job for *host* (explicit queue first, then standing rules).

    Returns the job dict, or ``None`` when nothing is eligible.  Synthesized
    standing jobs are appended to ``## Queued`` unless ``persist`` is False.
    """
    if host not in BUILD_HOSTS:
        raise QueueError(f"unknown build host [{host}]")
    if host == "aarch64-darwin-1.lan" and loadavg is not None and loadavg >= 6.0:
        return None  # respect VM host load; never dispatch to a hot darwin-1
    parsed = parse_queue_file(queue_path)
    running = load_runtime(runtime_path).get("running", {})
    for info in running.values():
        if isinstance(info, dict) and info.get("host") == host:
            return None  # host already busy
    excluded = exclude_ids or set()
    eligible = [
        cb
        for cb in parsed["queued"]
        if not cb["done"]
        and cb["tags"].get("host") in (host, "any")
        and cb["tags"].get("id")
        and str(cb["tags"].get("id")) not in excluded
    ]
    if eligible:
        eligible.sort(
            key=lambda cb: (
                PRIORITY_RANK.get(str(cb["tags"].get("priority")), 9),
                cb["lineno"],
            )
        )
        return _job_from_checkbox(eligible[0])
    moment = now or _utcnow()
    specs = {s["rule"]: s for s in standing_rule_specs(queue_path)}
    # One shared cooldown index (was a full queue+runtime rescan per rule).
    queued_rule, running_rule, latest_done = _cooldown_index(parsed, running)
    for rule in STANDING_RULES:
        spec = specs.get(rule, {})
        if spec.get("paused"):
            continue
        cooldown_s = int(spec.get("cooldown_s", 3600))
        if rule in queued_rule or rule in running_rule:
            continue
        latest = latest_done.get(rule)
        if (latest is not None
                and (moment - latest).total_seconds() < cooldown_s):
            continue
        probe = RULE_PROBES[rule]
        applicable, detail = probe(repo_root)
        if not applicable:
            continue
        synth = dict(RULE_SYNTH[rule])
        if spec.get("host") in HOSTS:
            synth["host"] = spec["host"]
        if spec.get("priority") in PRIORITIES:
            synth["priority"] = spec["priority"]
        if spec.get("timeout_s"):
            synth["timeout_s"] = int(spec["timeout_s"])
        if spec.get("preset") in PRESETS:
            synth["preset"] = spec["preset"]
        elif spec.get("cmd"):
            synth["cmd"] = spec["cmd"]
        synth["title"] = f"{synth['title']} [{detail}]"[:200]
        if persist:
            existing = {str(cb["tags"].get("id"))
                        for cb in chain(parsed["queued"], parsed["completed"])}
            job = enqueue(
                synth["title"],
                cmd=synth.get("cmd"),
                preset=synth.get("preset"),
                priority=synth["priority"],
                host=synth["host"],
                timeout_s=synth["timeout_s"],
                job_id=_next_seq_id(existing, "bq-auto-"),
                rule=rule,
                queue_path=queue_path,
                runtime_path=runtime_path,
            )
            return {**job, "detail": detail}
        job_id = "bq-auto-dryrun"
        return {**synth, "id": job_id, "rule": rule, "detail": detail}
    return None


def auto_refill(
    remotes_path: str,
    queue_path: str = DEFAULT_QUEUE,
    runtime_path: str = DEFAULT_RUNTIME,
    repo_root: str = REPO,
    dry_run: bool = False,
) -> dict:
    """Evaluate standing refill policy against idle hosts from a remotes JSON file."""
    try:
        with open(remotes_path, "r", encoding="utf-8") as fh:
            remotes = json.load(fh)
    except (FileNotFoundError, json.JSONDecodeError, OSError) as exc:
        raise QueueError(f"cannot read remotes JSON {remotes_path}: {exc}")
    hosts = remotes.get("hosts", []) if isinstance(remotes, dict) else []
    picks: dict[str, dict | None] = {}
    for entry in hosts:
        if not isinstance(entry, dict):
            continue
        host = entry.get("host")
        state = entry.get("state")
        if host not in BUILD_HOSTS or state != "idle":
            continue
        loadavg = entry.get("loadavg")
        try:
            lavg = float(loadavg) if loadavg is not None else None
        except (TypeError, ValueError):
            lavg = None
        pick = pick_next_for_host(
            host,
            loadavg=lavg,
            queue_path=queue_path,
            runtime_path=runtime_path,
            repo_root=repo_root,
            persist=not dry_run,
        )
        picks[host] = pick
    return {"dry_run": dry_run, "picks": picks}


# ---------------------------------------------------------------------------
# Idle-host dispatch onto ## Queued (Lane 81)
# ---------------------------------------------------------------------------
#
# Note [BUILDQUEUE idle dispatch]: ``probe_remotes()`` in
# ``scripts/cockpit_server.py`` calls ``auto_refill()`` (which only
# synthesizes standing rules into ``## Queued``) and then
# ``dispatch_idle_hosts()`` here, which actually claims ``## Queued``
# entries onto idle Macs via ``remote_ssh.sh --bg`` plus a detached
# ``_supervise`` waiter — mirroring the ``remote_queue.py`` launch /
# supervise pattern (See Note [Dispatch launch] there). Ephemeral
# ``running`` claims live in ``buildqueue-runtime.json`` (never Git);
# ``complete()`` moves the entry to ``## Completed (Recent)``.
# Coordinator wake uses the same ``builders`` queue / ``%37`` pane.

BUILD_LOG_DIR_ENV = "JVM_GHC_BUILDER_LOGS"
DEFAULT_BUILD_LOG_DIR = "/tmp/jvm-ghc-events/builders/logs"
REMOTE_BUILDERS_DIR = "/tmp/jvm-ghc-events/builders"
WAKE_PANE = "jvm-ghc-hydrogen-coordinator"
_DARWIN1_LOAD_GUARD = 6.0


def builder_logs_dir() -> str:
    """Local dir caching finished-job log tails (env-overridable)."""
    return os.environ.get(BUILD_LOG_DIR_ENV, DEFAULT_BUILD_LOG_DIR)


def resolve_job_cmd(job: dict) -> str | None:
    """Shell command for a queued job (``[cmd:...]`` or ``[preset:...]``)."""
    if not isinstance(job, dict):
        return None
    cmd = job.get("cmd")
    if isinstance(cmd, str) and cmd.strip():
        return cmd
    preset = job.get("preset")
    if isinstance(preset, str) and preset in PRESETS:
        return PRESETS[preset]
    return None


def _wrap_bq_cmd(job_id: str, cmd: str, timeout_s: int,
                 remote_log: str) -> str:
    """Remote shell: run inside Nix when present, append trailer.

    Resolves ``timeout`` and appends the ``REMOTE_QUEUE_DONE`` trailer.
    (See Note [Nix-wrapped remote execution (Lane 89)].) The inner
    command runs inside ``nix develop --offline`` whenever the checkout
    carries ``flake.nix`` and ``nix`` is on ``PATH`` — that shell
    provides ``ghc``, ``javac``, ``java`` and ``python3`` from Nix so
    presets never fail in seconds on a bare remote login shell.
    Hosts without ``nix`` (e.g. unit-test shims) fall back to a bare
    ``bash -lc``.
    """
    inner = shlex.quote(cmd)
    # Note [Live Python log streaming (Lane 85)]: ``PYTHONUNBUFFERED=1``
    # so Python benchmark/test logs stream live without stdout buffering.
    # Note [Nix-wrapped remote execution (Lane 89)]: ``$_WRAP`` stays an
    # unquoted split (``nix develop --offline . -c bash -lc`` vs bare
    # ``bash -lc``) while ``inner`` stays single-quoted, so preset
    # ``$(...)``/``${...}`` substitutions expand only in the inner Nix
    # shell, never in the outer login shell.
    return (
        f"export PYTHONUNBUFFERED=1; "
        f'for _d in /private/tmp/jvm-ghc-pixel "$HOME/jvm-ghc-builder" '
        f'"$HOME/Projects/zw3rk/jvm-ghc"; do '
        f'if [ -d "$_d/scripts" ]; then cd "$_d"; break; fi; done; '
        f'export PATH="/nix/var/nix/profiles/default/bin:'
        f'/opt/homebrew/bin:/usr/local/bin:$PATH"; '
        f"mkdir -p {shlex.quote(os.path.dirname(remote_log) or '.')}; "
        f"_TO=$(command -v timeout || ls /opt/homebrew/bin/timeout "
        f"/nix/store/*coreutils*/bin/timeout 2>/dev/null | head -n1); "
        f'if [ -f flake.nix ] && command -v nix >/dev/null 2>&1; then '
        f'_WRAP="nix develop --offline . -c bash -lc"; '
        f'else _WRAP="bash -lc"; fi; '
        f'if [ -n "$_TO" ]; then "$_TO" {timeout_s}s $_WRAP {inner}; '
        f"else python3 -c \"import os,shutil,subprocess,sys\n"
        f"base=['bash','-lc',sys.argv[1]]\n"
        f"if os.path.isfile('flake.nix') and shutil.which('nix'):\n "
        f"base=['nix','develop','--offline','.',"
        f"'-c','bash','-lc',sys.argv[1]]\ntry:\n "
        f"sys.exit(subprocess.call(base,timeout=int(sys.argv[2])))\n"
        f'except subprocess.TimeoutExpired:\n sys.exit(124)" '
        f"{inner} {timeout_s}; fi; "
        f"rc=$?; echo REMOTE_QUEUE_DONE id={shlex.quote(job_id)} "
        f"rc=$rc >>{shlex.quote(remote_log)}; exit $rc"
    )


def cache_remote_log_tail(host: str, remote_log: str, job_id: str,
                          lines: int = 400, timeout_s: int = 10,
                          log_dir: str | None = None) -> str | None:
    """Fetch a remote log tail and cache it locally (never raises).

    Returns the local cache path on success, ``None`` when the fetch or
    write fails (SSH down, unknown host, ...). ``job_id`` is basename
    sanitized so a hostile id can never escape *log_dir*.
    """
    safe_id = re.sub(r"[^A-Za-z0-9._-]", "_", str(job_id))[:80] or "job"
    dest_dir = log_dir or builder_logs_dir()
    try:
        os.makedirs(dest_dir, exist_ok=True)
        dest = os.path.join(dest_dir, f"{safe_id}.log")
        ssh = os.path.join(REPO, "scripts", "remote_ssh.sh")
        proc = subprocess.run(
            ["timeout", str(timeout_s), ssh, host,
             f"tail -n {int(lines)} {shlex.quote(remote_log)}"
             " 2>/dev/null || true"],
            capture_output=True, text=True, timeout=timeout_s + 20)
        blob = proc.stdout or ""
        if not blob:
            return None
        tail = blob[-65536:]
        with open(dest, "w", encoding="utf-8", errors="replace") as fh:
            fh.write(tail if tail.endswith("\n") else tail + "\n")
        return dest
    except (OSError, subprocess.SubprocessError, ValueError):
        return None


def claim(job_id: str, host: str,
          queue_path: str = DEFAULT_QUEUE,
          runtime_path: str = DEFAULT_RUNTIME,
          remote_log: str | None = None,
          repo_root: str = REPO) -> dict:
    """Claim a ``## Queued`` job as running on *host* (fail-closed).

    Records an ephemeral entry in the runtime file (never Git) and
    returns the claimed job dict (with ``host``, ``remote_log``,
    ``started_at``, resolved ``cmd``). Raises :exc:`QueueError` when the
    job is unknown, the host is unknown/busy, affinity mismatches, or no
    runnable command resolves.
    """
    del repo_root  # reserved for future per-host repo-root validation
    if host not in BUILD_HOSTS:
        raise QueueError(f"unknown build host [{host}]")
    parsed = parse_queue_file(queue_path)
    match = [cb for cb in parsed["queued"]
             if cb["tags"].get("id") == job_id]
    if not match:
        raise QueueError(f"no queued job [{job_id}]")
    job = _job_from_checkbox(match[0])
    affinity = job.get("host", "any")
    if affinity not in (host, "any"):
        raise QueueError(f"job [{job_id}] pinned to [{affinity}], "
                         f"not [{host}]")
    cmd = resolve_job_cmd(job)
    if not cmd:
        raise QueueError(f"job [{job_id}] has no runnable [cmd]/[preset]")
    try:
        timeout_s = int(job.get("timeout_s") or 3600)
    except (TypeError, ValueError):
        timeout_s = 3600
    rt = load_runtime(runtime_path)
    running = rt.get("running", {})
    if not isinstance(running, dict):
        running = {}
    for info in running.values():
        if isinstance(info, dict) and info.get("host") == host:
            raise QueueError(f"host [{host}] already runs "
                             f"[{info.get('id', '?')}]")
    if job_id in running:
        raise QueueError(f"job [{job_id}] already claimed")
    log_path = remote_log or f"{REMOTE_BUILDERS_DIR}/{job_id}.log"
    running[job_id] = {
        "id": job_id,
        "host": host,
        "remote_log": log_path,
        "label": job.get("title", job_id),
        "priority": job.get("priority", "P1"),
        "timeout_s": timeout_s,
        "started_at": time.time(),
        "cmd": cmd,
    }
    if isinstance(job.get("rule"), str):
        running[job_id]["rule"] = job["rule"]
    rt["running"] = running
    save_runtime(rt, runtime_path)
    return {**job, "host": host, "remote_log": log_path, "cmd": cmd,
            "started_at": running[job_id]["started_at"]}


def _remote_queue_busy_hosts() -> set[str]:
    """Hosts with a ``running`` job in ``remote-queue.json`` (never raises)."""
    try:
        try:
            from scripts import remote_queue as _rq
        except ImportError:
            import remote_queue as _rq  # type: ignore[no-redef]
        snap = _rq.snapshot()
    except Exception:
        return set()
    busy: set[str] = set()
    try:
        for row in snap.get("running", []) or []:
            if isinstance(row, dict) and row.get("host"):
                busy.add(str(row["host"]))
    except Exception:
        pass
    return busy


def _launch_bq_job(job: dict, host: str, remote_log: str,
                   queue_path: str, runtime_path: str,
                   repo_dir: str) -> bool:
    """Launch one claimed job detached + spawn its supervisor (bool ok)."""
    ssh = os.path.join(repo_dir, "scripts", "remote_ssh.sh")
    try:
        timeout_s = int(job.get("timeout_s") or 3600)
    except (TypeError, ValueError):
        timeout_s = 3600
    wrapped = _wrap_bq_cmd(str(job.get("id")), str(job.get("cmd") or ""),
                           timeout_s, remote_log)
    try:
        proc = subprocess.run(
            [ssh, "--bg", remote_log, host, wrapped],
            cwd=repo_dir, capture_output=True, text=True, timeout=120)
    except (OSError, subprocess.TimeoutExpired):
        return False
    if proc.returncode != 0:
        return False
    try:
        subprocess.Popen(
            [sys.executable, os.path.join(repo_dir, "scripts",
                                          "buildqueue.py"),
             "_supervise", "--queue-file", queue_path,
             "--runtime-file", runtime_path,
             "--id", str(job.get("id")),
             "--host", host, "--remote-log", remote_log,
             "--timeout", str(timeout_s)],
            cwd=repo_dir, stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL, stdin=subprocess.DEVNULL,
            start_new_session=True)
    except OSError:
        pass
    return True


def dispatch_idle_hosts(remotes_hosts: list[dict] | None,
                        queue_file: str = DEFAULT_QUEUE,
                        runtime_file: str = DEFAULT_RUNTIME,
                        repo_dir: str = REPO,
                        dry_run: bool = False,
                        launcher=None) -> list[dict]:
    """Claim ``## Queued`` jobs onto idle hosts (never raises).

    Skips any host already running a job (``remote-queue.json`` or the
    buildqueue runtime file) and skips ``aarch64-darwin-1.lan`` while hot
    (loadavg >= 6.0, reusing the ``pick_next_for_host`` guard). Returns
    the planned/final assignments ``[{id, host, dry_run}]``. Under
    ``dry_run`` no state changes and no SSH is attempted.
    """
    try:
        entries = [h for h in (remotes_hosts or []) if isinstance(h, dict)]
    except Exception:
        return []
    if not entries:
        return []
    try:
        rt_running = load_runtime(runtime_file).get("running", {})
    except Exception:
        rt_running = {}
    if not isinstance(rt_running, dict):
        rt_running = {}
    busy: set[str] = set(_remote_queue_busy_hosts())
    for info in rt_running.values():
        if isinstance(info, dict) and info.get("host"):
            busy.add(str(info["host"]))
    try:
        local_load: float | None = os.getloadavg()[0]
    except (OSError, AttributeError):
        local_load = None
    launch = launcher or (lambda job, host, rlog, qf, rf, rd:
                          _launch_bq_job(job, host, rlog, qf, rf, rd))
    assignments: list[dict] = []
    claimed_ids: set[str] = set(rt_running.keys())
    for entry in entries:
        host = entry.get("host")
        if host not in BUILD_HOSTS or entry.get("state") != "idle":
            continue
        if host in busy:
            continue  # never double-book an already-assigned host
        raw_load = entry.get("loadavg")
        try:
            lavg = (float(raw_load) if raw_load is not None
                    else local_load)
        except (TypeError, ValueError):
            lavg = local_load
        if (host == "aarch64-darwin-1.lan" and lavg is not None
                and lavg >= _DARWIN1_LOAD_GUARD):
            continue  # respect the VM host load guard
        try:
            pick = pick_next_for_host(
                host, loadavg=lavg, queue_path=queue_file,
                runtime_path=runtime_file, repo_root=repo_dir,
                persist=False, exclude_ids=claimed_ids)
        except QueueError:
            continue
        if pick is None:
            continue
        jid = str(pick.get("id") or "")
        if not jid or jid in claimed_ids:
            continue
        cmd = resolve_job_cmd(pick)
        if not cmd:
            continue
        remote_log = f"{REMOTE_BUILDERS_DIR}/{jid}.log"
        if dry_run:
            assignments.append({"id": jid, "host": host,
                                "dry_run": True})
            claimed_ids.add(jid)
            busy.add(host)
            continue
        try:
            claimed = claim(jid, host, queue_file, runtime_file,
                            remote_log=remote_log)
        except QueueError:
            continue
        claimed_ids.add(jid)
        busy.add(host)
        try:
            ok = bool(launch(claimed, host, remote_log, queue_file,
                             runtime_file, repo_dir))
        except Exception:
            ok = False
        if not ok:
            try:
                rt = load_runtime(runtime_file)
                if isinstance(rt.get("running"), dict):
                    rt["running"].pop(jid, None)
                    save_runtime(rt, runtime_file)
            except Exception:
                pass
            busy.discard(host)
            continue
        assignments.append({"id": jid, "host": host, "dry_run": False})
    return assignments


# ---------------------------------------------------------------------------
# Unified single-queue sync (Lane 97)
# ---------------------------------------------------------------------------
#
# Note [Single server-owned remote queue (Lane 97)]: ``remote-queue.json``
# (``scripts/remote_queue.py``) is the ONE canonical runtime queue for
# waiting/running/completed remote jobs. ``BUILDQUEUE.md`` is a declarative
# standing-rules + human-intake layer only: ``sync_into_remote_queue()``
# imports manually-written ``## Queued`` entries and evaluates
# ``## Standing Auto-Refill`` rules for currently-idle hosts, enqueueing the
# resulting jobs directly into ``remote_queue`` (deduplicated, fail-closed,
# never raising). ``scripts/cockpit_server.py probe_remotes()`` calls this
# once per tick, then ``remote_queue.dispatch_once()`` exactly once.
# Legacy ``dispatch_idle_hosts()``/``auto_refill()`` below remain for
# backwards-compatible CLI use; the live server no longer dispatches
# through them.

def _rq_module():
    """Import the ``remote_queue`` module (never raises; None when missing)."""
    try:
        from scripts import remote_queue as _rq
        return _rq
    except ImportError:
        pass
    try:
        import remote_queue as _rq  # type: ignore[no-redef]
        return _rq
    except ImportError:
        return None


def sync_into_remote_queue(
    hosts: list[dict] | None,
    queue_md_path: str = DEFAULT_QUEUE,
    repo_dir: str = REPO,
    state_file: str | None = None,
    runtime_path: str = DEFAULT_RUNTIME,
) -> dict:
    """Import ``BUILDQUEUE.md`` intake + standing rules into ``remote_queue``.

    (a) Every valid ``## Queued`` entry is imported as a ``queued`` remote
    job (preset names resolved to their full shell command via
    :func:`resolve_job_cmd`; unknown presets / empty commands are skipped
    fail-closed). (b) ``## Standing Auto-Refill`` rules are evaluated for
    each currently-idle host (via :func:`pick_next_for_host` with
    ``persist=False`` so ``BUILDQUEUE.md`` itself is never mutated) and the
    first applicable rule per uncovered host is enqueued directly into
    ``remote_queue``.

    Deduplication: an entry is skipped when ``remote_queue`` already holds
    a queued/running job with the same ``BUILDQUEUE.md`` id (``bq_id``),
    the same label, or — for standing jobs — the same ``[rule:...]``.
    Hosts already running a remote job, and a hot ``aarch64-darwin-1.lan``
    (loadavg >= 6.0), never receive standing jobs.

    Never raises: missing/corrupt intake files fail closed leaving
    ``remote-queue.json`` byte-identical. Returns
    ``{"imported": [...], "standing": [...], "skipped": int}`` (remote ids).
    """
    result: dict = {"imported": [], "standing": [], "skipped": 0}
    try:
        entries = [h for h in (hosts or []) if isinstance(h, dict)]
    except Exception:
        return result
    _rq = _rq_module()
    if _rq is None:
        result["error"] = "remote_queue unavailable"
        return result
    try:
        rq_path = _rq.resolve_state_file(state_file)
    except Exception:
        result["error"] = "cannot resolve remote state file"
        return result
    try:
        parsed = parse_queue_file(queue_md_path)
    except (OSError, ValueError):
        result["error"] = f"cannot read queue file {queue_md_path}"
        return result
    except Exception:
        result["error"] = f"cannot read queue file {queue_md_path}"
        return result
    try:
        rq_state = _rq._read_state_locked(rq_path)
    except Exception:
        rq_state = {"schema_version": 1, "updated_at": 0.0, "jobs": []}
    if not isinstance(rq_state, dict) or \
            not isinstance(rq_state.get("jobs"), list):
        rq_state = {"schema_version": 1, "updated_at": 0.0, "jobs": []}

    def _live_sets(jobs: list) -> tuple[set, set, set, set, set]:
        ids, bq_ids, labels, rules, busy = set(), set(), set(), set(), set()
        for job in jobs:
            if not isinstance(job, dict):
                continue
            if job.get("status") not in ("queued", "running"):
                continue
            jid = str(job.get("id") or "")
            if jid:
                ids.add(jid)
            bq = str(job.get("bq_id") or "")
            if bq:
                bq_ids.add(bq)
            lab = str(job.get("label") or "")
            if lab:
                labels.add(lab)
            rule = job.get("rule")
            if isinstance(rule, str) and rule:
                rules.add(rule)
            if job.get("status") == "running" and job.get("assigned_host"):
                busy.add(str(job["assigned_host"]))
        return ids, bq_ids, labels, rules, busy

    try:
        ids, bq_ids, labels, rules_live, busy = _live_sets(
            rq_state.get("jobs", []))
    except Exception:
        return result

    specs: list[dict] = []

    def _note_skip() -> None:
        result["skipped"] = int(result.get("skipped", 0)) + 1

    # (a) Import manually-written ## Queued entries.
    try:
        queued_cbs = list(parsed.get("queued", []) or [])
    except Exception:
        queued_cbs = []
    for cb in queued_cbs:
        try:
            if not isinstance(cb, dict):
                _note_skip()
                continue
            tags = cb.get("tags", {})
            if not isinstance(tags, dict):
                _note_skip()
                continue
            bq_id = str(tags.get("id") or "")
            if not bq_id or not ID_RE.match(bq_id):
                _note_skip()
                continue
            title = str(cb.get("title") or "").strip()
            if not title:
                _note_skip()
                continue
            priority = str(tags.get("priority", "P1"))
            if priority not in PRIORITIES:
                _note_skip()
                continue
            affinity = str(tags.get("host", "any"))
            if affinity != "any" and affinity not in _rq.REMOTE_HOSTS:
                _note_skip()
                continue
            cmd = resolve_job_cmd({"cmd": tags.get("cmd"),
                                   "preset": tags.get("preset")})
            if not cmd or not cmd.strip():
                _note_skip()  # unknown preset / empty command: fail closed
                continue
            try:
                timeout_s = int(parse_duration_s(
                    str(tags.get("timeout", "3600s"))))
            except QueueError:
                _note_skip()
                continue
            if timeout_s <= 0 or timeout_s > min(
                    MAX_TIMEOUT_S, _rq.MAX_TIMEOUT_S):
                _note_skip()
                continue
            if bq_id in ids or bq_id in bq_ids or title in labels:
                _note_skip()
                continue
            rule = tags.get("rule")
            spec = {
                "kind": "imported",
                "bq_id": bq_id,
                "label": title,
                "cmd": cmd,
                "host_affinity": affinity,
                "priority": priority,
                "timeout_s": timeout_s,
            }
            if isinstance(rule, str) and rule in STANDING_RULES:
                if rule in rules_live:
                    _note_skip()
                    continue
                spec["rule"] = rule
            specs.append(spec)
            ids.add(bq_id)
            bq_ids.add(bq_id)
            labels.add(title)
            if "rule" in spec:
                rules_live.add(str(spec["rule"]))
        except Exception:
            _note_skip()
            continue

    # (b) Evaluate standing rules for idle hosts with no eligible queued job.
    try:
        local_load: float | None = os.getloadavg()[0]
    except (OSError, AttributeError):
        local_load = None
    for entry in entries:
        try:
            host = entry.get("host")
            if host not in BUILD_HOSTS or entry.get("state") != "idle":
                continue
            if host not in _rq.REMOTE_HOSTS:
                continue
            if host in busy:
                continue  # never double-book an already-assigned host
            raw_load = entry.get("loadavg")
            try:
                lavg = (float(raw_load) if raw_load is not None
                        else local_load)
            except (TypeError, ValueError):
                lavg = local_load
            if (host == "aarch64-darwin-1.lan" and lavg is not None
                    and lavg >= _DARWIN1_LOAD_GUARD):
                continue
            try:
                live_jobs = rq_state.get("jobs", [])
                eligible = any(
                    isinstance(j, dict) and j.get("status") == "queued"
                    and j.get("host_affinity") in (host, "any")
                    for j in live_jobs)
            except Exception:
                eligible = False
            if eligible:
                continue  # explicit intake already covers this host
            try:
                pick = pick_next_for_host(
                    host, loadavg=lavg, queue_path=queue_md_path,
                    runtime_path=runtime_path, repo_root=repo_dir,
                    persist=False)
            except Exception:
                continue
            if not isinstance(pick, dict) or "rule" not in pick:
                continue  # explicit-only pick or nothing applicable
            rule = str(pick.get("rule") or "")
            if not rule or rule in rules_live:
                _note_skip()
                continue
            title = str(pick.get("title") or "").strip()
            if not title or title in labels:
                _note_skip()
                continue
            cmd = resolve_job_cmd(pick)
            if not cmd or not cmd.strip():
                _note_skip()
                continue
            priority = str(pick.get("priority", "P1"))
            if priority not in PRIORITIES:
                priority = "P1"
            affinity = str(pick.get("host", "any"))
            if affinity != "any" and affinity not in _rq.REMOTE_HOSTS:
                affinity = "any"
            try:
                timeout_s = int(pick.get("timeout_s") or 3600)
            except (TypeError, ValueError):
                timeout_s = 3600
            if timeout_s <= 0 or timeout_s > _rq.MAX_TIMEOUT_S:
                _note_skip()
                continue
            specs.append({
                "kind": "standing",
                "bq_id": f"auto-{rule}",
                "label": title,
                "cmd": cmd,
                "host_affinity": affinity,
                "priority": priority,
                "timeout_s": timeout_s,
                "rule": rule,
            })
            labels.add(title)
            rules_live.add(rule)
            bq_ids.add(f"auto-{rule}")
        except Exception:
            continue

    if not specs:
        return result
    # Single locked read-modify-write so concurrent ticks never fork ids.
    # The sidecar ``remote_queue`` guard keeps the lock while the data file
    # is replaced atomically: a crash can never leave a torn state file.
    try:
        with _rq._locked_state(rq_path, exclusive=True) as guard:
            fresh = guard.state
            f_ids, f_bq, f_labels, f_rules, _ = _live_sets(
                fresh.get("jobs", []))
            now = time.time()
            for spec in specs:
                if (spec["bq_id"] in f_ids or spec["bq_id"] in f_bq
                        or spec["label"] in f_labels):
                    _note_skip()
                    continue
                if ("rule" in spec and spec["kind"] == "standing"
                        and spec["rule"] in f_rules):
                    _note_skip()
                    continue
                problem = _rq._validate_enqueue(
                    spec["label"], spec["cmd"],
                    spec["host_affinity"], spec["priority"],
                    float(spec["timeout_s"]))
                if problem is not None:
                    _note_skip()
                    continue
                job = {
                    "id": _rq._next_id(fresh["jobs"]),
                    "label": spec["label"],
                    "cmd": spec["cmd"],
                    "host_affinity": spec["host_affinity"],
                    "priority": spec["priority"],
                    "status": "queued",
                    "assigned_host": None,
                    "remote_log": None,
                    "enqueued_at": now,
                    "started_at": None,
                    "finished_at": None,
                    "rc": None,
                    "timeout_s": int(spec["timeout_s"]),
                    "bq_id": spec["bq_id"],
                }
                if "rule" in spec:
                    job["rule"] = spec["rule"]
                fresh["jobs"].append(job)
                f_ids.add(str(job["id"]))
                f_bq.add(str(spec["bq_id"]))
                f_labels.add(str(spec["label"]))
                if "rule" in spec:
                    f_rules.add(str(spec["rule"]))
                result[spec["kind"]].append(job["id"])
            _rq._prune_completed(fresh)
            guard.commit(fresh)
    except _rq._CorruptState as exc:
        return {"imported": [], "standing": [],
                "skipped": result.get("skipped", 0),
                "error": f"{exc}; refusing to append"}
    except OSError:
        return {"imported": [], "standing": [],
                "skipped": result.get("skipped", 0),
                "error": f"cannot write remote state file {rq_path}"}
    return result


def _fcntl_flock(fh, exclusive: bool) -> None:
    """``fcntl.flock`` helper (split out for testability)."""
    fcntl.flock(fh, fcntl.LOCK_EX if exclusive else fcntl.LOCK_UN)


def _parse_done_rc(tail: str, job_id: str) -> int | None:
    """Parse the ``REMOTE_QUEUE_DONE`` trailer rc for *job_id* (None if absent)."""
    for line in tail.splitlines():
        if "REMOTE_QUEUE_DONE" in line and f"id={job_id}" in line:
            frag = line.split(f"id={job_id}", 1)[1]
            for tok in frag.replace("=", " ").split():
                if tok.lstrip("-").isdigit():
                    try:
                        return int(tok)
                    except ValueError:
                        continue
    return None


def supervise_job(job_id: str, host: str, remote_log: str,
                  queue_path: str = DEFAULT_QUEUE,
                  runtime_path: str = DEFAULT_RUNTIME,
                  timeout_s: float = 3600.0,
                  repo_dir: str = REPO) -> int:
    """Detached waiter: poll the remote log, cache it, complete, wake."""
    try:
        timeout_f = float(timeout_s)
    except (TypeError, ValueError):
        timeout_f = 3600.0
    deadline = time.time() + max(60.0, timeout_f + 600.0)
    ssh = os.path.join(repo_dir, "scripts", "remote_ssh.sh")
    started_at: float | None = None
    label = job_id
    try:
        info = load_runtime(runtime_path).get("running", {}).get(job_id)
        if isinstance(info, dict):
            started_at = info.get("started_at")
            label = str(info.get("label", job_id))
    except Exception:
        pass
    rc: int | None = None
    while time.time() < deadline:
        try:
            proc = subprocess.run(
                ["timeout", "60", ssh, host,
                 f"tail -c 2000 {shlex.quote(remote_log)}"
                 " 2>/dev/null || true"],
                cwd=repo_dir, capture_output=True, text=True, timeout=90)
            tail = proc.stdout or ""
        except (OSError, subprocess.TimeoutExpired):
            tail = ""
        rc = _parse_done_rc(tail, job_id)
        if rc is not None:
            break
        time.sleep(15)
    if rc is None:
        rc = 124  # supervisor deadline exceeded: fail closed as timeout
    # Note [Full compressed log archival] (Lane 84): full zstd/gzip
    # archive (7-day TTL), never a 400-line truncation.
    try:
        try:
            from scripts import job_log_store as _jls
        except ImportError:  # pragma: no cover - direct-script fallback
            import job_log_store as _jls  # type: ignore[no-redef]
        _jls.archive_remote_log(job_id, host, remote_log, repo_dir)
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
    dur_s = max(0, int(time.time() - started_at)) if started_at else 0
    try:
        complete(job_id, host, rc, f"{dur_s}s", None,
                 queue_path, runtime_path)
    except QueueError:
        pass
    try:
        subprocess.run(
            [sys.executable, os.path.join(repo_dir, "scripts",
                                          "wake_coordinator.py"),
             "emit", "--queue", "builders", "--slot", host,
             "--rc", str(rc), "--job", label, "--pane", WAKE_PANE],
            cwd=repo_dir, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        pass
    return 0


def _cmd_supervise(args: argparse.Namespace) -> int:
    queue_path = args.queue_file or os.environ.get(
        "JVM_GHC_BUILDQUEUE_FILE", DEFAULT_QUEUE)
    runtime_path = args.runtime_file or DEFAULT_RUNTIME
    return supervise_job(str(args.id), str(args.host),
                         str(args.remote_log), queue_path, runtime_path,
                         args.timeout, REPO)


def cmd_dispatch_idle(args: argparse.Namespace) -> int:
    """Feed idle hosts from ``## Queued`` once (or plan with ``--dry-run``)."""
    queue_path = args.queue_file or os.environ.get(
        "JVM_GHC_BUILDQUEUE_FILE", DEFAULT_QUEUE)
    runtime_path = args.runtime_file or DEFAULT_RUNTIME
    try:
        with open(args.remotes_json, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        hosts = data.get("hosts", []) if isinstance(data, dict) else []
    except (OSError, ValueError) as exc:
        print(f"ERROR: cannot read remotes JSON: {exc}", file=sys.stderr)
        return 2
    assignments = dispatch_idle_hosts(hosts, queue_path, runtime_path,
                                      REPO, dry_run=args.dry_run)
    print(json.dumps({"assignments": assignments,
                      "dry_run": bool(args.dry_run)}, sort_keys=True))
    return 0


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------

def _add_common(sp) -> None:
    sp.add_argument("--queue-file", default=None)
    sp.add_argument("--runtime-file", default=None)


def _resolve_paths(args) -> tuple[str, str]:
    queue = args.queue_file or os.environ.get("JVM_GHC_BUILDQUEUE_FILE", DEFAULT_QUEUE)
    runtime = args.runtime_file or DEFAULT_RUNTIME
    return queue, runtime


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(prog="buildqueue.py", description=__doc__)
    sub = ap.add_subparsers(dest="cmd", required=True)

    p = sub.add_parser("list", help="list queue state")
    p.add_argument("--json", action="store_true")
    _add_common(p)

    p = sub.add_parser("enqueue", help="append a job to ## Queued")
    p.add_argument("--title", required=True)
    g = p.add_mutually_exclusive_group(required=True)
    g.add_argument("--cmd", default=None)
    g.add_argument("--preset", default=None)
    p.add_argument("--priority", default="P1")
    p.add_argument("--host", default="any")
    p.add_argument("--timeout", default="3600s")
    p.add_argument("--id", default=None)
    p.add_argument("--rule", default=None)
    _add_common(p)

    p = sub.add_parser("cancel", help="remove a queued job")
    p.add_argument("--id", required=True)
    _add_common(p)

    p = sub.add_parser("complete", help="move a queued job to ## Completed")
    p.add_argument("--id", required=True)
    p.add_argument("--host", default="any")
    p.add_argument("--rc", type=int, default=0)
    p.add_argument("--dur", default="0s")
    p.add_argument("--finished", default=None)
    _add_common(p)

    p = sub.add_parser("auto-refill", help="standing refill for idle hosts")
    p.add_argument("--remotes-json", required=True)
    p.add_argument("--dry-run", action="store_true")
    _add_common(p)

    p = sub.add_parser("validate", help="fail-closed validation of BUILDQUEUE.md")
    _add_common(p)

    p = sub.add_parser("dispatch-idle", help="claim Queued jobs onto idle hosts")
    p.add_argument("--remotes-json", required=True)
    p.add_argument("--dry-run", action="store_true")
    _add_common(p)
    p.set_defaults(func=cmd_dispatch_idle)

    sup = sub.add_parser("_supervise",
                         help="detached remote-log wait (internal)")
    sup.add_argument("--id", required=True)
    sup.add_argument("--host", required=True)
    sup.add_argument("--remote-log", required=True)
    sup.add_argument("--timeout", default=3600)
    _add_common(sup)
    sup.set_defaults(func=_cmd_supervise)
    return ap


def main(argv: list[str] | None = None) -> int:
    ap = build_parser()
    args = ap.parse_args(argv)
    queue_path, runtime_path = _resolve_paths(args)
    try:
        if args.cmd == "list":
            state = list_state(queue_path, runtime_path)
            if args.json:
                print(json.dumps(state, indent=2, sort_keys=True))
            else:
                for job in state["queued"]:
                    src = job.get("cmd") or f"preset:{job.get('preset')}"
                    print(
                        f"- [ ] {job['title']} [id:{job['id']}]"
                        f" [{job['priority']}] [host:{job['host']}] {src}"
                    )
                for job_id, info in state["running"].items():
                    print(f"* running {job_id} on {info.get('host')}")
                for job in state["completed"]:
                    print(f"- [x] {job['title']} [id:{job['id']}] [rc:{job.get('rc')}]")
        elif args.cmd == "enqueue":
            job = enqueue(
                args.title,
                cmd=args.cmd,
                preset=args.preset,
                priority=args.priority,
                host=args.host,
                timeout_s=args.timeout,
                job_id=args.id,
                rule=args.rule,
                queue_path=queue_path,
                runtime_path=runtime_path,
            )
            print(json.dumps(job, indent=2, sort_keys=True))
        elif args.cmd == "cancel":
            print(json.dumps(cancel(args.id, queue_path, runtime_path), indent=2))
        elif args.cmd == "complete":
            print(
                json.dumps(
                    complete(
                        args.id, args.host, args.rc, args.dur, args.finished,
                        queue_path, runtime_path,
                    ),
                    indent=2,
                )
            )
        elif args.cmd == "auto-refill":
            print(
                json.dumps(
                    auto_refill(
                        args.remotes_json, queue_path, runtime_path, REPO,
                        dry_run=args.dry_run,
                    ),
                    indent=2,
                    sort_keys=True,
                    default=str,
                )
            )
        elif args.cmd == "validate":
            errors = validate_queue(queue_path)
            if errors:
                for err in errors:
                    print(f"ERROR: {err}", file=sys.stderr)
                return 1
            print(f"OK: {queue_path}")
        elif args.cmd == "dispatch-idle":
            return cmd_dispatch_idle(args)
        elif args.cmd == "_supervise":
            return _cmd_supervise(args)
        return 0
    except QueueError as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
