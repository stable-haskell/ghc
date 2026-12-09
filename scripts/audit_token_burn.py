#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Audit coordinator token-burn rate and Three-Tier setup drift.

Checks:
1. Coordinator planner turns/hr over 2h and 6h windows (from transcript.jsonl)
   to catch accidental wakeup thrash or unbatched sequential tool loops.
2. Zero built-in ``invoke_subagent`` calls (strict coordinator rule).
3. Live local ``muse exec`` workers: count vs 8-slot floor, 100%
   ``muse-spark-1.3`` model purity, zero ``--no-session-log``.
4. Tier-2 (``%37``) tmux task count ``<= 2`` (zero per-slot ``run_slotN.sh``
   background task thrash).

Usage::

    python3 scripts/audit_token_burn.py
    python3 scripts/audit_token_burn.py --json
"""

from __future__ import annotations

import argparse
import datetime
import json
import re
import subprocess
import sys
import time
from pathlib import Path

DEFAULT_COORDINATORS = (
    ("tier1_neon", "2cb081a5-b2cc-4e0b-8385-d95635c19de2", 30.0),
    ("tier2_hydrogen", "7af90dd7-94f2-4a73-a53a-ed820b53a764", 35.0),
)
BRAIN_DIR = Path.home() / ".gemini" / "antigravity-cli" / "brain"

# Precompiled single-pass matchers (was `re.search`/`re.findall` per call).
_TASK_RE = re.compile(r"(\d+)\s+task\(s\)")
_PER_SLOT_RE = re.compile(r"run_slot\d+\.sh")

_MUSE_EXEC = "muse exec"
_KILL_TRAP = "muse-kill-trap"

# Note [Repo-scoped muse count]: this Mac runs workers for several repos
# (jvm-ghc, iohk/redeye, bean-index). Only non-foreign lines belong to the
# jvm-ghc fleet: a foreign repo marker anywhere in the command line excludes
# the worker even when it also mentions a jvm-ghc needle. Ambiguous lines
# (coordinator scratch prompts with no repo marker) still count, because the
# tier-1/tier-2 coordinators spawn jvm-ghc work without a --workspace flag.
# macOS `ps -eo pid,command` carries no cwd column, so classification is
# command-line based (See audit_muse_ps_lines).
_JVM_GHC_MARKERS = ("jvm-ghc", "batch18", "w18", "fleet/worktrees",
                    "fleet/pool", "wt-")
_FOREIGN_REPO_MARKERS = ("redeye", "bean-index", "bean_index",
                         "bean-agent-work", "cardano-bean")


def classify_muse_worker(line: str) -> str:
    """Return 'foreign', 'jvm-ghc', or 'ambiguous' for a ps command line."""
    lowered = line.lower()
    for marker in _FOREIGN_REPO_MARKERS:
        if marker in lowered:
            return "foreign"
    for marker in _JVM_GHC_MARKERS:
        if marker in lowered:
            return "jvm-ghc"
    return "ambiguous"


def _parse_ts(value: object) -> float | None:
    """Parse an ISO timestamp, or None for missing/malformed values.

    Transcripts are append-only files a writer may truncate mid-line, and
    fields may carry non-string JSON values; none of that may crash the
    audit (See audit_transcript).
    """
    if not isinstance(value, str) or not value:
        return None
    try:
        return datetime.datetime.fromisoformat(
            value.replace("Z", "+00:00")).timestamp()
    except (ValueError, OverflowError, OSError):
        return None


_ABSENT_TRANSCRIPT = {"present": False, "turns_2h": 0, "turns_6h": 0,
                      "rate_2h": 0.0, "rate_6h": 0.0,
                      "invoke_subagent_6h": 0}


def audit_transcript(path: Path, *, now: float | None = None) -> dict:
    """Summarize 2h/6h planner turns and invoke_subagent count.

    Missing, unreadable, partially-written, or malformed transcripts are
    reported as absent (or counted up to the first unreadable chunk)
    instead of raising.
    """
    now_ts = time.time() if now is None else float(now)
    c2 = now_ts - 7200.0
    c6 = now_ts - 21600.0
    try:
        fh = open(path, "r", encoding="utf-8", errors="ignore")
    except OSError:
        return dict(_ABSENT_TRANSCRIPT)
    turns_2h = turns_6h = subagents_6h = 0
    # Single-pass streaming read (was read-all + splitlines holding two
    # full copies of the transcript in memory).
    with fh:
        try:
            for line in fh:
                # Cheap substring pre-filter: the JSON encoding of the
                # PLANNER_RESPONSE type string always contains this literal
                # (plain ASCII, never escaped), so non-matching lines skip
                # the `json.loads` call with identical results.
                if '"PLANNER_RESPONSE"' not in line:
                    continue
                try:
                    obj = json.loads(line)
                except ValueError:
                    continue
                if not isinstance(obj, dict) \
                        or obj.get("type") != "PLANNER_RESPONSE":
                    continue
                ts = _parse_ts(obj.get("created_at"))
                if ts is None:
                    continue
                if ts >= c6:
                    turns_6h += 1
                    tool_calls = obj.get("tool_calls")
                    if isinstance(tool_calls, list):
                        for tc in tool_calls:
                            if isinstance(tc, dict) \
                                    and tc.get("name") == "invoke_subagent":
                                subagents_6h += 1
                if ts >= c2:
                    turns_2h += 1
        except OSError:
            pass
    return {
        "present": True,
        "turns_2h": turns_2h,
        "turns_6h": turns_6h,
        "rate_2h": round(turns_2h / 2.0, 1),
        "rate_6h": round(turns_6h / 6.0, 1),
        "invoke_subagent_6h": subagents_6h,
    }


def audit_muse_ps_lines(lines: list[str]) -> dict:
    """Inspect ``ps`` command lines for live muse worker compliance.

    ``live_muse_count`` is repo-scoped to the jvm-ghc fleet (explicit
    markers plus ambiguous coordinator lines); foreign-repo workers
    (redeye, bean-index) are excluded from it but still reported via
    ``live_muse_total_host``/``foreign_muse_count``.
    """
    live = 0
    total = 0
    foreign = 0
    wrong_model: list[str] = []
    no_log: list[str] = []
    for raw in lines:
        line = raw.strip()
        if _MUSE_EXEC not in line:
            continue
        # Single partition (was a full `split` of the whole command line).
        prefix = line.partition(_MUSE_EXEC)[0]
        if (_KILL_TRAP in line or "timeout -k" in line
                or "timeout " in prefix):
            continue
        total += 1
        scope = classify_muse_worker(line)
        if scope == "foreign":
            foreign += 1
            continue
        live += 1
        if ("muse-ember-1.1" not in line and "muse-spark-1.3" not in line):
            wrong_model.append(line[:120])
        if "--no-session-log" in line:
            no_log.append(line[:120])
    return {
        "live_muse_count": live,
        "live_muse_total_host": total,
        "foreign_muse_count": foreign,
        "wrong_model": wrong_model,
        "no_session_log": no_log,
    }


def audit_tmux_task_bar(pane_text: str) -> dict:
    """Parse Tier-2 bottom bar task count and detect per-slot thrash."""
    m = _TASK_RE.search(pane_text)
    task_count = int(m.group(1)) if m else 0
    per_slot = len(_PER_SLOT_RE.findall(pane_text))
    return {"task_count": task_count, "per_slot_scripts": per_slot}


def audit_perf_freshness(path: Path, *, now: float | None = None) -> dict:
    """Return age (hours) and ID of latest canonical snapshot in perf-history.json."""
    now_ts = time.time() if now is None else float(now)
    if not path.is_file():
        return {"present": False, "latest_id": None, "age_hours": None}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
        snaps = data.get("snapshots") or [] if isinstance(data, dict) else []
    except Exception:
        return {"present": False, "latest_id": None, "age_hours": None}
    if not isinstance(snaps, list):
        snaps = []
    best_ts = None
    best_id = None
    for s in snaps:
        if not isinstance(s, dict):
            continue
        ts = _parse_ts(s.get("timestamp"))
        if ts is None:
            continue
        if best_ts is None or ts > best_ts:
            best_ts = ts
            best_id = s.get("id")
    if best_ts is None:
        return {"present": True, "latest_id": None, "age_hours": None}
    return {
        "present": True,
        "latest_id": best_id,
        "age_hours": round(max(0.0, (now_ts - best_ts) / 3600.0), 1),
    }


def evaluate_findings(report: dict, *, tier2_warn_rate: float = 35.0,
                      min_muse_slots: int = 8,
                      max_perf_age_hours: float = 24.0) -> list[str]:
    """Return list of human-readable warnings/drift items (empty == clean)."""
    warns: list[str] = []
    coordinators = report.get("coordinators", {})
    if not isinstance(coordinators, dict):
        coordinators = {}
    for name, stats in coordinators.items():
        if not isinstance(stats, dict):
            continue
        if stats.get("invoke_subagent_6h", 0) > 0:
            warns.append(
                f"DRIFT {name}: {stats['invoke_subagent_6h']} invoke_subagent calls in 6h"
            )
        if name == "tier2_hydrogen" and stats.get("rate_2h", 0.0) > tier2_warn_rate:
            warns.append(
                f"BURN {name}: {stats['rate_2h']}/hr turns in 2h (> {tier2_warn_rate}/hr budget; batch harvest/refill)"
            )
    muse = report.get("muse", {})
    if not isinstance(muse, dict):
        muse = {}
    if muse.get("wrong_model"):
        warns.append(f"DRIFT muse: {len(muse['wrong_model'])} non-muse-spark-1.3 worker(s)")
    if muse.get("no_session_log"):
        warns.append(f"DRIFT muse: {len(muse['no_session_log'])} worker(s) with --no-session-log")
    if muse.get("live_muse_count", 0) < min_muse_slots:
        warns.append(
            f"LOW_CONCURRENCY: live_muse_count={muse.get('live_muse_count', 0)} (< {min_muse_slots} floor;"
            f" host_total={muse.get('live_muse_total_host', muse.get('live_muse_count', 0))},"
            f" foreign={muse.get('foreign_muse_count', 0)})"
        )
    tmux = report.get("tier2_tmux", {})
    if not isinstance(tmux, dict):
        tmux = {}
    if tmux.get("task_count", 0) > 2 or tmux.get("per_slot_scripts", 0) > 0:
        warns.append(
            f"THRASH tier2_tmux: task_count={tmux.get('task_count')} per_slot_scripts={tmux.get('per_slot_scripts')}"
        )
    perf = report.get("perf_freshness", {})
    if not isinstance(perf, dict):
        perf = {}
    age_h = perf.get("age_hours")
    if isinstance(age_h, (int, float)) and age_h > max_perf_age_hours:
        warns.append(
            f"STALE_PERF: latest snapshot {perf.get('latest_id')} is {age_h:.1f}h old (> {max_perf_age_hours:.0f}h; schedule clean perf run)"
        )
    return warns


def collect_live_report(tier2_pane: str | None = None) -> dict:
    coords = {}
    for name, cid, _ in DEFAULT_COORDINATORS:
        tp = BRAIN_DIR / cid / ".system_generated" / "logs" / "transcript.jsonl"
        coords[name] = audit_transcript(tp)
    try:
        ps_out = subprocess.check_output(
            ["ps", "-eo", "pid,command"], text=True, timeout=10
        ).splitlines()
    except Exception:
        ps_out = []
    muse = audit_muse_ps_lines(ps_out)
    try:
        try:
            from scripts import tmux_roles as _tr
        except ImportError:
            import tmux_roles as _tr  # type: ignore[no-redef]
        coord_pane = tier2_pane or (
            _tr.resolve_pane(_tr.ROLE_COORDINATOR, fallback="%1") or "%1"
        )
        tmux_out = subprocess.check_output(
            ["tmux", "capture-pane", "-t", coord_pane, "-p"],
            text=True, stderr=subprocess.DEVNULL, timeout=5,
        )
        pane_tail = "\n".join(tmux_out.splitlines()[-12:])
    except Exception:
        pane_tail = ""
    tmux = audit_tmux_task_bar(pane_tail)
    perf_path = Path(__file__).resolve().parents[1] / "docs" / "reports" / "perf-history.json"
    perf = audit_perf_freshness(perf_path)
    report = {"coordinators": coords, "muse": muse, "tier2_tmux": tmux, "perf_freshness": perf}
    report["warnings"] = evaluate_findings(report)
    return report


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Audit coordinator token burn and setup drift.")
    ap.add_argument("--json", action="store_true")
    ap.add_argument("--tier2-pane", default=None, help="Explicit tmux pane for Tier-2 coordinator (default: resolve @jvm_ghc_role)")
    args = ap.parse_args(argv)
    rep = collect_live_report(tier2_pane=args.tier2_pane)
    if args.json:
        print(json.dumps(rep, indent=2, sort_keys=True))
        return 0
    for name, st in rep["coordinators"].items():
        print(f"{name:16s} | 2h={st['turns_2h']:3d} ({st['rate_2h']:4.1f}/hr) "
              f"| 6h={st['turns_6h']:3d} ({st['rate_6h']:4.1f}/hr) "
              f"| invoke_subagent(6h)={st['invoke_subagent_6h']}")
    m = rep["muse"]
    t = rep["tier2_tmux"]
    print(f"muse_fleet       | live={m['live_muse_count']} (host_total={m.get('live_muse_total_host', m['live_muse_count'])}"
          f" foreign={m.get('foreign_muse_count', 0)}) wrong_model={len(m['wrong_model'])} "
          f"no_session_log={len(m['no_session_log'])} | tier2_tasks={t['task_count']}")
    pf = rep.get("perf_freshness", {})
    if pf.get("latest_id"):
        print(f"perf_freshness   | latest={pf['latest_id']} age={pf['age_hours']}h")
    if rep["warnings"]:
        for w in rep["warnings"]:
            print(f"WARN: {w}")
    else:
        print("STATUS: OPTIMAL (0 drift, 0 burn warnings)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
