#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Mechanical ``project-tracks.json -> TODO.md`` sync (Lane 96).

``docs/reports/project-tracks.json`` is the canonical machine source of
truth for Milestones, Tracks, and schedulable Gantt Slices.
``TODO.md`` is the human-readable single document anyone can read. This
script renders one deterministic Markdown block from the JSON and splices
it into ``TODO.md`` between sentinel markers::

    <!-- BEGIN:TRACKS-SYNC -->
    ...
    <!-- END:TRACKS-SYNC -->

Every line outside the sentinels is preserved byte-for-byte untouched;
no fragile Markdown parsing of DAG dependencies or estimates is needed.

Usage::

    python3 scripts/sync_todo_tracks.py --sync
    python3 scripts/sync_todo_tracks.py --check
    python3 scripts/sync_todo_tracks.py --sync --check
    python3 scripts/sync_todo_tracks.py --sync --tracks <json> --todo <md>

Only the Python standard library is used. Rendering is deterministic:
tracks and slices keep their ``project-tracks.json`` file order, every
field is normalized through fixed helpers, and the only varying input
is the tracks file itself.
"""

from __future__ import annotations

import argparse
import difflib
import json
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

DEFAULT_TRACKS = Path("docs/reports/project-tracks.json")
DEFAULT_TODO = Path("TODO.md")

BEGIN = "<!-- BEGIN:TRACKS-SYNC -->"
END = "<!-- END:TRACKS-SYNC -->"


# Note [Sync-block hygiene]: the rendered block is parsed by
# ``render_project_dashboard.collect_todo`` (top-level ``- [ ]`` /
# ``##`` scan). The block therefore MUST NOT contain ``##`` headings
# or top-level checkbox lines, so dashboard TODO counts stay identical
# with and without the block (See scripts/render_project_dashboard.py).
def _cell(value: object) -> str:
    """Render one Markdown table cell: single-line, pipe-escaped."""
    text = "" if value is None else str(value)
    text = " ".join(text.split())
    return text.replace("|", "\\|")


def _pct(value: object) -> str:
    try:
        return str(int(float(value)))  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return "?"


def _est_min(value: object) -> str:
    try:
        return str(int(float(value)))  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return _cell(value) if value not in (None, "") else "?"


def load_tracks(path: Path) -> dict:
    """Load and minimally validate the tracks file; fail closed."""
    try:
        raw = path.read_text(encoding="utf-8")
    except OSError as exc:
        raise ValueError(f"cannot read tracks file {path}: {exc}") from exc
    try:
        data = json.loads(raw)
    except ValueError as exc:
        raise ValueError(f"corrupt tracks JSON {path}: {exc}") from exc
    if not isinstance(data, dict) or not isinstance(data.get("tracks"), list):
        raise ValueError(
            f"corrupt tracks JSON {path}: expected object with 'tracks' list"
        )
    return data


def open_tracks(data: dict) -> tuple[list[dict], int]:
    """Return (open tracks in file order, total track count)."""
    tracks = [t for t in data["tracks"] if isinstance(t, dict)]
    open_ = [t for t in tracks if str(t.get("status", "")) != "DONE"]
    return open_, len(tracks)


# Note [B3 single-pass render]
# ``render_block`` used to walk ``open_`` three times (slice count, track
# rows, slice rows). The loop below builds the track rows, the slice rows,
# and the open-slice count in one pass; row order and bytes are unchanged
# because both row lists still follow ``open_`` file order.
def render_block(data: dict) -> str:
    """Render the full sentinel block (markers included, ``\\n``-joined)."""
    open_, total = open_tracks(data)
    done = total - len(open_)
    track_lines: list[str] = []
    slice_lines: list[str] = []
    open_slices = 0
    for track in open_:
        missing = track.get("missing_to_100") or []
        rows = missing if isinstance(missing, list) else []
        open_slices += len(rows)
        count = len(missing) if isinstance(missing, list) else "?"
        track_lines.append(
            f"| `{_cell(track.get('id'))}` | {_cell(track.get('priority'))} "
            f"| {_cell(track.get('status'))} | {_pct(track.get('engine_pct'))} "
            f"| {_pct(track.get('prod_pct'))} | {count} |"
        )
        for sl in rows:
            if not isinstance(sl, dict):
                continue
            slice_lines.append(
                f"| `{_cell(track.get('id'))}` | `{_cell(sl.get('id'))}` "
                f"| {_cell(sl.get('state'))} | {_cell(sl.get('resource_class'))} "
                f"| {_est_min(sl.get('est_min'))} | {_cell(sl.get('dep'))} "
                f"| {_cell(sl.get('title'))} |"
            )
    lines = [BEGIN, ""]
    lines.append(
        f"Active Tracks: {len(open_)}/{total} open "
        f"({done}/{total} DONE) · Open Slices: {open_slices} "
        f"(canonical source: {DEFAULT_TRACKS})"
    )
    lines.append("")
    lines.append("**Open Tracks** (`status != \"DONE\"`)")
    lines.append("")
    lines.append("| Track | Priority | Status | Eng% | Prod% | Open slices |")
    lines.append("| --- | --- | --- | --- | --- | --- |")
    lines.extend(track_lines)
    lines.append("")
    lines.append("**Open Slices** (`missing_to_100[]`; "
                 "only Slices are scheduled on the Gantt)")
    lines.append("")
    lines.append("| Track | Slice | State | Class | Est(min) | Dep | Title |")
    lines.append("| --- | --- | --- | --- | --- | --- | --- |")
    lines.extend(slice_lines)
    lines.append("")
    lines.append(END)
    return "\n".join(lines) + "\n"


def split_todo(text: str) -> tuple[str, str, str]:
    """Split TODO.md into (head, block, tail); fail closed on bad markers."""
    begin_idx = text.find(BEGIN)
    end_idx = text.find(END)
    if begin_idx == -1 and end_idx == -1:
        raise ValueError("markers missing: no TRACKS-SYNC block in TODO.md")
    if begin_idx == -1 or end_idx == -1:
        raise ValueError("markers malformed: unclosed TRACKS-SYNC sentinel")
    if end_idx < begin_idx:
        raise ValueError("markers malformed: END precedes BEGIN")
    if text.find(BEGIN, begin_idx + len(BEGIN)) != -1:
        raise ValueError("markers malformed: duplicate BEGIN sentinel")
    if text.find(END, end_idx + len(END)) != -1:
        raise ValueError("markers malformed: duplicate END sentinel")
    # Extend the block span to whole lines so outside bytes stay untouched.
    head_end = text.rfind("\n", 0, begin_idx) + 1 if begin_idx > 0 else 0
    tail_start = end_idx + len(END)
    if tail_start < len(text) and text[tail_start] == "\n":
        tail_start += 1
    return text[:head_end], text[head_end:tail_start], text[tail_start:]


def insertion_point(text: str) -> int:
    """Offset right after the top title header for a fresh block insert."""
    lines = text.splitlines(keepends=True)
    if not lines or not lines[0].startswith("#"):
        return 0
    pos = len(lines[0])
    for line in lines[1:]:
        if line.strip() == "":
            pos += len(line)
            continue
        break
    return pos


def sync_todo(tracks_path: Path, todo_path: Path) -> tuple[bool, str]:
    """Write the rendered block into TODO.md; return (changed, block)."""
    data = load_tracks(tracks_path)
    block = render_block(data)
    try:
        text = todo_path.read_text(encoding="utf-8")
    except OSError as exc:
        raise ValueError(f"cannot read TODO file {todo_path}: {exc}") from exc
    try:
        head, old_block, tail = split_todo(text)
    except ValueError as exc:
        if "markers missing" not in str(exc):
            raise
        old_block = ""
        at = insertion_point(text)
        head, tail = text[:at], text[at:]
    if old_block == block:
        return False, block
    todo_path.write_text(head + block + tail, encoding="utf-8")
    return True, block


def check_todo(tracks_path: Path, todo_path: Path) -> list[str]:
    """Return a list of drift problems; [] means in sync."""
    try:
        data = load_tracks(tracks_path)
    except ValueError as exc:
        return [str(exc)]
    try:
        text = todo_path.read_text(encoding="utf-8")
    except OSError as exc:
        return [f"cannot read TODO file {todo_path}: {exc}"]
    try:
        _, old_block, _ = split_todo(text)
    except ValueError as exc:
        return [str(exc)]
    expected = render_block(data)
    if old_block == expected:
        return []
    diff = difflib.unified_diff(
        old_block.splitlines(), expected.splitlines(),
        fromfile="TODO.md (actual)", tofile="rendered (expected)",
        lineterm="",
    )
    return ["TODO.md TRACKS-SYNC block drifted from "
            f"{tracks_path}:"] + list(diff)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Sync project tracks into TODO.md")
    ap.add_argument("--sync", action="store_true",
                    help="write the rendered block into TODO.md")
    ap.add_argument("--check", action="store_true",
                    help="exit 0 when in sync, 1 with a diff otherwise")
    ap.add_argument("--tracks", default=str(DEFAULT_TRACKS),
                    help="tracks JSON path (default: %(default)s)")
    ap.add_argument("--todo", default=str(DEFAULT_TODO),
                    help="TODO.md path (default: %(default)s)")
    ap.add_argument("--repo-root", default=str(REPO),
                    help="resolve relative --tracks/--todo against this root")
    args = ap.parse_args(argv)
    if not args.sync and not args.check:
        ap.print_usage(sys.stderr)
        print("error: one of --sync or --check is required",
              file=sys.stderr)
        return 2
    repo = Path(args.repo_root)
    tracks_path = Path(args.tracks)
    if not tracks_path.is_absolute():
        tracks_path = repo / tracks_path
    todo_path = Path(args.todo)
    if not todo_path.is_absolute():
        todo_path = repo / todo_path
    rc = 0
    if args.sync:
        try:
            changed, _ = sync_todo(tracks_path, todo_path)
        except ValueError as exc:
            print(f"sync_todo_tracks --sync FAILED: {exc}", file=sys.stderr)
            return 1
        print(f"sync_todo_tracks --sync {'updated' if changed else 'unchanged'} "
              f"{todo_path}")
    if args.check:
        problems = check_todo(tracks_path, todo_path)
        if problems:
            print("sync_todo_tracks --check FAILED:", file=sys.stderr)
            for prob in problems:
                print(prob, file=sys.stderr)
            rc = 1
        else:
            print(f"sync_todo_tracks --check OK ({todo_path} in sync)")
    return rc


if __name__ == "__main__":
    raise SystemExit(main())
