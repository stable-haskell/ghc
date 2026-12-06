#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Record one estimate-calibration sample (WO-GANTT-SELF-CALIBRATE).

Appends (or upserts) a single completed-slice timing into
``docs/reports/estimate-calibration.json`` so the Gantt model stays
self-calibrating against real completion data. Pure standard library.

Upsert key is ``(slice_id, completed_at)``: re-recording the same slice
with the same timestamp replaces the row instead of duplicating it, and
re-recording a ``slice_id`` already present updates it in place, so
repeat runs are idempotent. Output records stay sorted by
``(completed_at, slice_id)`` for deterministic diffs.

Usage::

    python3 scripts/record_estimate_calibration.py \\
        --slice-id perf-unwind --track-id jvm-performance \\
        --resource-class M --est-min 30 --actual-min 22 \\
        --completed-at 2026-11-27T14:24:00+09:00 \\
        [--started-at 2026-11-27T14:02:00+09:00]
"""

from __future__ import annotations

import argparse
import datetime
import json
from pathlib import Path

SCHEMA = "estimate-calibration.v1"
DEFAULT_FILE = Path("docs/reports/estimate-calibration.json")
RESOURCE_CLASSES = ("L", "M", "H", "X")


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    ap = argparse.ArgumentParser(
        description="Record one estimate-calibration sample.")
    ap.add_argument("--slice-id", required=True)
    ap.add_argument("--track-id", required=True)
    ap.add_argument("--resource-class", required=True,
                    choices=list(RESOURCE_CLASSES))
    ap.add_argument("--est-min", required=True, type=int)
    ap.add_argument("--actual-min", required=True, type=int)
    ap.add_argument("--completed-at", default=None,
                    help="ISO-8601 timestamp; defaults to now (local TZ).")
    ap.add_argument("--started-at", default=None,
                    help=("ISO-8601 timestamp; defaults to "
                          "completed_at - actual_min when completed_at "
                          "is a full timestamp."))
    ap.add_argument("--notes", default="")
    ap.add_argument("--file", default=str(DEFAULT_FILE))
    return ap.parse_args(argv)


def _resolve_completed_at(raw: str | None) -> str:
    if raw is None:
        return datetime.datetime.now().astimezone().isoformat()
    text = raw.strip()
    if not text:
        raise ValueError("--completed-at must not be empty")
    try:
        datetime.datetime.fromisoformat(text.replace("Z", "+00:00"))
    except ValueError:
        raise ValueError(
            f"--completed-at {raw!r} is not ISO-8601") from None
    return text


def _parse_iso(text: object) -> datetime.datetime | None:
    """Parse an ISO-8601 timestamp; None when malformed."""
    if not isinstance(text, str) or not text.strip():
        return None
    try:
        dt = datetime.datetime.fromisoformat(
            text.strip().replace("Z", "+00:00"))
    except ValueError:
        return None
    if dt.tzinfo is None:
        dt = dt.replace(tzinfo=datetime.timezone.utc)
    return dt


def _resolve_started_at(raw: str | None, completed_at: str,
                        actual_min: int) -> str | None:
    """Resolve the started_at stamp: explicit, auto-computed, or None.

    An explicit value must be ISO-8601 and ``<= completed_at`` (fail
    closed with ``ValueError``). When omitted and ``completed_at`` is a
    full ISO-8601 timestamp, auto-compute
    ``completed_dt - timedelta(minutes=actual_min)``. Date-only
    ``completed_at`` values carry no time of day, so nothing is invented:
    the record persists ``started_at`` as ``None``.
    """
    if raw is not None:
        started_dt = _parse_iso(raw)
        if started_dt is None:
            raise ValueError(
                f"--started-at {raw!r} is not ISO-8601")
        completed_dt = _parse_iso(completed_at)
        if completed_dt is None:
            raise ValueError(
                f"--completed-at {completed_at!r} is not ISO-8601")
        # Date-only completed stamps compare at day granularity so a
        # same-day explicit start is not rejected against midnight.
        if "T" not in completed_at:
            if started_dt.date() > completed_dt.date():
                raise ValueError(
                    f"--started-at {raw!r} is after completed_at "
                    f"{completed_at!r}")
        elif started_dt > completed_dt:
            raise ValueError(
                f"--started-at {raw!r} is after completed_at "
                f"{completed_at!r}")
        return started_dt.isoformat()
    if "T" not in completed_at:
        return None
    completed_dt = _parse_iso(completed_at)
    if completed_dt is None:
        return None
    return (completed_dt
            - datetime.timedelta(minutes=actual_min)).isoformat()


def record_sample(path: Path, *, slice_id: str, track_id: str,
                   resource_class: str, est_min: int, actual_min: int,
                   completed_at: str, notes: str = "",
                   started_at: str | None = None) -> dict:
    """Upsert one calibration row into ``path``; return the stored record."""
    if not slice_id or not track_id:
        raise ValueError("slice_id and track_id must be non-empty")
    if resource_class not in RESOURCE_CLASSES:
        raise ValueError(f"resource_class {resource_class!r} not in "
                         f"{list(RESOURCE_CLASSES)}")
    if est_min <= 0:
        raise ValueError(f"est_min {est_min!r} must be a positive integer")
    if actual_min < 0:
        raise ValueError(
            f"actual_min {actual_min!r} must not be negative")
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except FileNotFoundError:
        data = {}
    except (OSError, ValueError) as exc:
        raise ValueError(f"cannot read calibration file {path}: "
                         f"{exc}") from None
    if not isinstance(data, dict):
        raise ValueError(f"calibration file {path} must hold a JSON object")
    records = data.get("records", [])
    if not isinstance(records, list):
        raise ValueError(
            f"calibration file {path} records must be a list")
    resolved_started = _resolve_started_at(started_at, completed_at,
                                              actual_min)
    row = {"slice_id": slice_id, "track_id": track_id,
           "resource_class": resource_class, "est_min": est_min,
           "actual_min": actual_min, "completed_at": completed_at,
           "started_at": resolved_started,
           "delta_min": actual_min - est_min,
           "ratio": round(actual_min / est_min, 2),
           "notes": notes or "", "status": "completed"}
    # Note [B3 single-pass upsert scan]: the old code walked ``records``
    # twice (exact ``slice_id`` + ``completed_at`` match, then
    # ``slice_id``-only fallback). One scan records the first fallback
    # index and stops at the first exact hit, so the replaced index and
    # the append fallback are identical with half the worst-case work.
    exact_idx: int | None = None
    slice_idx: int | None = None
    for i, rec in enumerate(records):
        if not isinstance(rec, dict) or rec.get("slice_id") != slice_id:
            continue
        if slice_idx is None:
            slice_idx = i
        if rec.get("completed_at") == completed_at:
            exact_idx = i
            break
    if exact_idx is not None:
        records[exact_idx] = row
    elif slice_idx is not None:
        records[slice_idx] = row
    else:
        records.append(row)
    records.sort(key=lambda r: (str((r.get("completed_at") or "")),
                                str((r.get("slice_id") or "")))
                 if isinstance(r, dict) else ("", ""))
    data["schema"] = SCHEMA
    data.setdefault("records", records)
    data["records"] = records
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data, indent=2, sort_keys=True) + "\n",
                    encoding="utf-8")
    return row


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    try:
        completed_at = _resolve_completed_at(args.completed_at)
        row = record_sample(Path(args.file), slice_id=args.slice_id,
                            track_id=args.track_id,
                            resource_class=args.resource_class,
                            est_min=args.est_min,
                            actual_min=args.actual_min,
                            completed_at=completed_at,
                            notes=args.notes,
                            started_at=args.started_at)
    except ValueError as exc:
        print(f"record_estimate_calibration: error: {exc}")
        return 1
    print(f"recorded {row['slice_id']} ({row['resource_class']}): "
          f"est {row['est_min']}m actual {row['actual_min']}m "
          f"delta {row['delta_min']:+d}m ratio {row['ratio']:.2f} "
          f"-> {args.file}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
