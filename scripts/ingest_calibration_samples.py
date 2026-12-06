#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Continuous calibration auto-ingestion (Lane 93).

Reads completed remote jobs from ``/tmp/jvm-ghc-events/remote-queue.json``
(override with ``--queue-file`` for tests) and appends deduplicated records
into ``docs/reports/estimate-calibration.json``.

A job is ingested ONLY when ALL of these hold (fail closed otherwise):
- ``status`` is ``"done"`` or ``"warn"`` (failed/cancelled/running refuse),
- ``elapsed_s >= 60`` (from explicit ``elapsed_s`` or
  ``finished_at - started_at``), giving ``actual_min >= 1.0``,
- non-empty ``id`` (dedup key) and non-empty ``label``.

Estimates are NEVER fabricated: the job's recorded ``est_min`` is used when
it is a positive number (``est_source: "recorded"``); otherwise the class
default (``L:20 / M:45 / H:90 / X:120``) is used and explicitly tagged
``est_source: "class-default"``. Jobs without a valid ``resource_class``
default to ``M`` (documented, deterministic).

An optional ``--receipts-file`` (JSON list of ``{id, actual_min, ...}``)
and a best-effort ``--git-log`` scan (exact ``est Nm / actual Mm`` commit
trailers only) feed the same dedup path.

Only the Python standard library is used. Any unreadable input fails
closed with zero mutations: corrupt/missing queue JSON, bad elapsed times,
and failed jobs never touch ``estimate-calibration.json``.

Usage::

    python3 scripts/ingest_calibration_samples.py
    python3 scripts/ingest_calibration_samples.py --queue-file /tmp/q.json
    python3 scripts/render_estimation_dashboard.py --sync-queue
"""

from __future__ import annotations

import argparse
import datetime
import json
import math
import re
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

CALIB_REL = Path("docs/reports/estimate-calibration.json")
DEFAULT_QUEUE = Path("/tmp/jvm-ghc-events/remote-queue.json")

RESOURCE_CLASSES = ("L", "M", "H", "X")

# Note [Class-default estimates (Lane 93)]: when a completed queue job
# carries no recorded estimate, the class default below is used and the
# record is tagged ``est_source: "class-default"`` so downstream readers
# can tell measured estimates from defaults. Recorded job estimates keep
# ``est_source: "recorded"``.
CLASS_DEFAULT_EST_MIN = {"L": 20, "M": 45, "H": 90, "X": 120}

MIN_ELAPSED_S = 60.0

# Best-effort git-log trailer: "<slice> est <N>m / actual <M>m".
_GIT_TRAILER_RE = re.compile(
    r"(?P<slice>[a-z0-9][a-z0-9_-]*)\s+est\s+"
    r"(?P<est>\d+(?:\.\d+)?)m\s*/\s*actual\s+"
    r"(?P<actual>\d+(?:\.\d+)?)m")


def _num(value: object) -> float | None:
    if isinstance(value, bool):
        return None
    try:
        number = float(value)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return None
    if not math.isfinite(number):
        return None
    return number


def _valid_id(value: object) -> str | None:
    if isinstance(value, str) and value.strip():
        return value.strip()
    return None


def _epoch_to_iso(epoch: object) -> str | None:
    number = _num(epoch)
    if number is None or number <= 0:
        return None
    try:
        dt = datetime.datetime.fromtimestamp(number,
                                             tz=datetime.timezone.utc)
    except (OverflowError, OSError, ValueError):
        return None
    return dt.strftime("%Y-%m-%dT%H:%M:%S+00:00")


def _job_elapsed_s(job: dict) -> float | None:
    """Elapsed seconds, preferring explicit ``elapsed_s`` (never raises)."""
    direct = _num(job.get("elapsed_s"))
    if direct is not None and direct > 0:
        return direct
    start = _num(job.get("started_at"))
    finish = _num(job.get("finished_at"))
    if start is None or finish is None:
        return None
    elapsed = finish - start
    if not math.isfinite(elapsed) or elapsed <= 0:
        return None
    return elapsed


def job_to_record(job: object) -> tuple[dict | None, str]:
    """Convert one queue job to a calibration record (fail closed).

    Returns ``(record, reason)``; ``record`` is None when the job must be
    refused (bad status, short/bad elapsed time, missing id/label).
    """
    if not isinstance(job, dict):
        return (None, "not-a-dict")
    status = job.get("status")
    if status not in ("done", "warn"):
        return (None, f"status {status!r} is not done/warn")
    job_id = _valid_id(job.get("id"))
    if job_id is None:
        return (None, "missing id")
    label = _valid_id(job.get("label"))
    if label is None:
        return (None, "missing label")
    elapsed = _job_elapsed_s(job)
    if elapsed is None:
        return (None, "unreadable elapsed time")
    if elapsed < MIN_ELAPSED_S:
        return (None, f"elapsed {elapsed:.1f}s < {MIN_ELAPSED_S:.0f}s floor")
    rclass = job.get("resource_class")
    if rclass not in RESOURCE_CLASSES:
        rclass = "M"
    est = _num(job.get("est_min"))
    if est is not None and est > 0:
        est_min: float = float(est)
        est_source = "recorded"
    else:
        est_min = float(CLASS_DEFAULT_EST_MIN[rclass])
        est_source = "class-default"
    actual_min = elapsed / 60.0
    completed_at = _epoch_to_iso(job.get("finished_at"))
    if completed_at is None:
        # Fall back to explicit ISO stamps carried on the job.
        raw = job.get("completed_at")
        completed_at = raw.strip() if isinstance(raw, str) and raw.strip() \
            else None
    if completed_at is None:
        return (None, "unreadable completed_at")
    started_at = _epoch_to_iso(job.get("started_at"))
    record = {
        "actual_min": round(actual_min, 2),
        "completed_at": completed_at,
        "delta_min": round(actual_min - est_min, 2),
        "est_min": est_min,
        "est_source": est_source,
        "notes": f"ingested from remote-queue {job_id} ({label})",
        "ratio": round(actual_min / est_min, 4) if est_min > 0 else None,
        "resource_class": rclass,
        "slice_id": job_id,
        "started_at": started_at or "",
        "status": "completed",
        "track_id": "remote-queue",
    }
    return (record, "ok")


def receipt_to_record(item: object) -> tuple[dict | None, str]:
    """Convert one ``--receipts-file`` entry (same fail-closed contract)."""
    if not isinstance(item, dict):
        return (None, "not-a-dict")
    job = dict(item)
    if job.get("status") is None:
        job["status"] = "done"
    if job.get("label") is None:
        job["label"] = job.get("slice_id") or job.get("id") or "receipt"
    actual = _num(job.get("actual_min"))
    if actual is not None and actual >= 1.0 and _num(job.get("elapsed_s")) is None:
        job["elapsed_s"] = actual * 60.0
    return job_to_record(job)


def _git_log_candidates(repo: Path, limit: int = 200) -> list[dict]:
    """Best-effort git-log trailer scan (exact regex matches only)."""
    try:
        proc = subprocess.run(
            ["git", "log", f"-n{int(limit)}", "--format=%H%x1f%aI%x1f%s"],
            cwd=str(repo), capture_output=True, text=True, timeout=20)
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return []
    if proc.returncode != 0:
        return []
    out: list[dict] = []
    for line in proc.stdout.splitlines():
        parts = line.split("\x1f")
        if len(parts) != 3:
            continue
        _sha, when, subject = parts
        match = _GIT_TRAILER_RE.search(subject)
        if not match:
            continue
        try:
            est = float(match.group("est"))
            actual = float(match.group("actual"))
        except (TypeError, ValueError):
            continue
        if est <= 0 or actual <= 0:
            continue
        out.append({"id": match.group("slice"), "label": match.group("slice"),
                    "status": "done", "elapsed_s": actual * 60.0,
                    "est_min": est, "completed_at": when.strip() or None,
                    "resource_class": "M"})
    return out


def _load_calib(path: Path) -> dict | None:
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    if not isinstance(data, dict):
        return None
    records = data.get("records")
    if not isinstance(records, list):
        return None
    return data


def _sort_key(rec: dict) -> tuple[str, str]:
    completed = rec.get("completed_at")
    started = rec.get("started_at")
    return (completed if isinstance(completed, str) else "",
            started if isinstance(started, str) else "")


# Note [B3 hoisted fresh-record sort key]: the ``fresh.sort`` key was a
# per-call closure; a module-level function compiles once and sorts
# identically (``completed_at``, then ``slice_id``).
def _fresh_sort_key(r: dict) -> tuple[str, str]:
    return (str(r.get("completed_at") or ""), str(r.get("slice_id") or ""))


def ingest_records(repo: Path, candidates: list[object],
                   calib_rel: Path = CALIB_REL) -> dict:
    """Append deduplicated candidate records (keyed by slice ``id``).

    Returns ``{"added": n, "skipped": m, "reasons": {...}}``; the
    calibration file is rewritten ONLY when at least one new record lands.
    Any unreadable calibration file fails closed with zero mutations.
    """
    # Note [B3 single-lookup reason tally]: ``reasons`` is aliased once so
    # the per-refusal increment is one lookup instead of three attribute
    # + subscript round-trips; counts and keys are unchanged.
    result: dict = {"added": 0, "skipped": 0, "reasons": {}}
    reasons: dict = result["reasons"]
    data = _load_calib(repo / calib_rel)
    if data is None:
        reasons["calibration-unreadable"] = 1
        return result
    seen = {r.get("slice_id") for r in data["records"]
            if isinstance(r, dict) and isinstance(r.get("slice_id"), str)}
    fresh: list[dict] = []
    for item in candidates:
        record, reason = (receipt_to_record(item)
                          if isinstance(item, dict)
                          and item.get("__receipt__") else job_to_record(item))
        if record is None:
            result["skipped"] += 1
            reasons[reason] = reasons.get(reason, 0) + 1
            continue
        if record["slice_id"] in seen:
            result["skipped"] += 1
            reasons["duplicate-id"] = reasons.get("duplicate-id", 0) + 1
            continue
        seen.add(record["slice_id"])
        fresh.append(record)
    if not fresh:
        return result
    fresh.sort(key=_fresh_sort_key)
    data["records"].extend(fresh)
    try:
        (repo / calib_rel).write_text(
            json.dumps(data, indent=2, sort_keys=False) + "\n",
            encoding="utf-8")
    except OSError as exc:
        return {"added": 0, "skipped": len(candidates),
                "reasons": {f"write-failed: {exc}": len(candidates)}}
    result["added"] = len(fresh)
    return result


def load_queue_jobs(path: Path) -> tuple[list[dict], str]:
    """Load queue jobs (fail closed: corrupt input yields ``[]``)."""
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        return ([], f"unreadable queue file: {exc}")
    if isinstance(data, dict) and isinstance(data.get("jobs"), list):
        jobs = data["jobs"]
    elif isinstance(data, list):
        jobs = data
    else:
        return ([], "queue file has no jobs list")
    return ([j for j in jobs if isinstance(j, dict)], "ok")


def sync_queue_into_calibration(repo: Path,
                                queue_path: str | Path | None = None,
                                calib_rel: Path = CALIB_REL,
                                receipts_path: str | Path | None = None,
                                use_git_log: bool = False) -> int:
    """Ingest fresh completed queue jobs; return the added-record count.

    Fail closed throughout: missing/corrupt inputs add zero records and
    never raise for missing files (only calibration write errors raise).
    """
    qpath = Path(queue_path) if queue_path else DEFAULT_QUEUE
    jobs, _reason = load_queue_jobs(qpath)
    candidates: list[object] = list(jobs)
    if receipts_path:
        try:
            receipts = json.loads(Path(receipts_path).read_text(
                encoding="utf-8"))
        except (OSError, ValueError):
            receipts = []
        items = receipts if isinstance(receipts, list) else []
        for item in items:
            if isinstance(item, dict):
                flagged = dict(item)
                flagged["__receipt__"] = True
                candidates.append(flagged)
    if use_git_log:
        candidates.extend(_git_log_candidates(repo))
    return int(ingest_records(repo, candidates,
                              calib_rel=calib_rel)["added"])


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Ingest completed remote-queue jobs into "
                    "estimate-calibration.json")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--queue-file", default=str(DEFAULT_QUEUE))
    ap.add_argument("--calib-json", default=str(CALIB_REL))
    ap.add_argument("--receipts-file", default=None)
    ap.add_argument("--git-log", action="store_true")
    ap.add_argument("--check", action="store_true",
                    help="verify-only: report what would ingest, "
                    "mutate nothing")
    args = ap.parse_args(argv)
    repo = Path(args.repo_root).resolve()
    qpath = Path(args.queue_file)
    jobs, reason = load_queue_jobs(qpath)
    candidates: list[object] = list(jobs)
    if args.receipts_file:
        try:
            receipts = json.loads(Path(args.receipts_file).read_text(
                encoding="utf-8"))
        except (OSError, ValueError):
            receipts = []
        for item in receipts if isinstance(receipts, list) else []:
            if isinstance(item, dict):
                flagged = dict(item)
                flagged["__receipt__"] = True
                candidates.append(flagged)
    if args.git_log:
        candidates.extend(_git_log_candidates(repo))
    if args.check:
        data = _load_calib(repo / Path(args.calib_json))
        seen = set() if data is None else {
            r.get("slice_id") for r in data["records"]
            if isinstance(r, dict)}
        fresh = 0
        for item in candidates:
            record, _why = job_to_record(item)
            if record is not None and record["slice_id"] not in seen:
                seen.add(record["slice_id"])
                fresh += 1
        print(f"ingest --check: {fresh} fresh sample(s) "
              f"({reason}; calibration untouched)")
        return 0
    try:
        result = ingest_records(repo, candidates,
                                calib_rel=Path(args.calib_json))
    except Exception as exc:  # fail closed: never crash the caller
        print(f"ingest FAILED (fail-closed, no mutation): {exc}")
        return 1
    print(f"ingested {result['added']} new sample(s), "
          f"skipped {result['skipped']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
