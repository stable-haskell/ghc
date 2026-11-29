#!/usr/bin/env python3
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
import sys
import tempfile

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
# ``run_stock_ghc_testsuite.py``), never the JVM-harness admitted
# controller (``ghc_testsuite_run.py`` only knows JVM/native-JVM
# targets and requires a leased compiler environment).
PRESETS = {
    "stock-stable-ghc-delta-rca": (
        "python3 scripts/run_upstream_runtests.py"
        " --target stock-stable-ghc --way normal --threads 4"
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
        "make rts-build-fast compiler-build-fast && "
        "python3 scripts/run_native_vs_jvm_bench.py --tier all"
        " --mode warm --jvm both --out /tmp/bq-perf-freshness"
    ),
    "stackage-next-shard": (
        "python3 scripts/run_stackage_matrix.py --all --jobs 4"
    ),
    "flagship-next-app":
        "python3 scripts/run_flagship_real_builds.py --check",
    "stock-runtests-refresh": (
        "make rts-build-fast compiler-build-fast && "
        "python3 scripts/run_stock_ghc_testsuite.py --run --write"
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
    """Parse the queue file. Returns sections, jobs, rules, and raw lines."""
    with open(path, "r", encoding="utf-8") as fh:
        lines = fh.readlines()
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


def format_job_line(job: dict, done: bool = False) -> str:
    tags = (
        f"[id:{job['id']}] [{job['priority']}] [host:{job['host']}]"
        f" [timeout:{format_duration_s(job['timeout_s'])}]"
    )
    if job.get("cmd"):
        tags += f" [cmd:{job['cmd']}]"
    else:
        tags += f" [preset:{job['preset']}]"
    if job.get("rule"):
        tags += f" [rule:{job['rule']}]"
    if done:
        tags += f" [rc:{job.get('rc', 0)}] [dur:{job.get('dur', '0s')}]"
        tags += f" [finished:{job.get('finished', '')}]"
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


def save_runtime(data: dict, runtime_path: str = DEFAULT_RUNTIME) -> None:
    directory = os.path.dirname(os.path.abspath(runtime_path)) or "."
    os.makedirs(directory, exist_ok=True)
    tmp_fd, tmp_path = tempfile.mkstemp(dir=directory, prefix=".bq-rt.", suffix=".tmp")
    try:
        with os.fdopen(tmp_fd, "w", encoding="utf-8") as fh:
            json.dump(data, fh, indent=2, sort_keys=True)
            fh.write("\n")
        os.replace(tmp_path, runtime_path)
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
    existing = {str(cb["tags"].get("id")) for cb in parsed["queued"] + parsed["completed"]}
    existing |= set(load_runtime(runtime_path).get("running", {}).keys())
    if job_id is None:
        base = 1
        while f"bq-{base:03d}" in existing:
            base += 1
        job_id = f"bq-{base:03d}"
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
    job["rc"] = int(rc)
    job["dur"] = dur if isinstance(dur, str) else format_duration_s(int(dur))
    parse_duration_s(job["dur"])
    if finished is None:
        finished = (
            datetime.datetime.now(datetime.timezone.utc)
            .replace(microsecond=0)
            .isoformat()
            .replace("+00:00", "Z")
        )
    datetime.datetime.fromisoformat(finished.replace("Z", "+00:00"))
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
        # Trim to the newest 25 completed entries.
        ncb = _section_bounds(out, "Completed (Recent)")
        assert ncb is not None
        idx = [i for i in range(ncb[0], ncb[1]) if _parse_checkbox(out[i], i + 1)]
        while len(idx) > 25:
            out.pop(idx.pop(0))
            ncb = _section_bounds(out, "Completed (Recent)")
            assert ncb is not None
            idx = [i for i in range(ncb[0], ncb[1]) if _parse_checkbox(out[i], i + 1)]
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
    for cb in parsed["rules"]:
        tags = cb["tags"]
        rule = tags.get("rule")
        if not isinstance(rule, str) or rule not in STANDING_RULES:
            continue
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


def _rule_cooldown_blocked(
    rule: str, cooldown_s: int, parsed: dict, running: dict,
    now: datetime.datetime,
) -> tuple[bool, str]:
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
    eligible = [
        cb
        for cb in parsed["queued"]
        if not cb["done"]
        and cb["tags"].get("host") in (host, "any")
        and cb["tags"].get("id")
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
    for rule in STANDING_RULES:
        spec = specs.get(rule, {})
        cooldown_s = int(spec.get("cooldown_s", 3600))
        blocked, _reason = _rule_cooldown_blocked(
            rule, cooldown_s, parsed, running, moment
        )
        if blocked:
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
            existing = {
                str(cb["tags"].get("id")) for cb in parsed["queued"] + parsed["completed"]
            }
            base = 1
            while f"bq-auto-{base:03d}" in existing:
                base += 1
            job = enqueue(
                synth["title"],
                cmd=synth.get("cmd"),
                preset=synth.get("preset"),
                priority=synth["priority"],
                host=synth["host"],
                timeout_s=synth["timeout_s"],
                job_id=f"bq-auto-{base:03d}",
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
        return 0
    except QueueError as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
