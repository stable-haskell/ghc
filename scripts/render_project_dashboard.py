#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Project progress and live-operations cockpit renderer (WO-PROJECT-PROGRESS-DASHBOARD).

Reads ``docs/reports/project-tracks.json`` plus live repository signals
(``docs/reports/perf-history.json``, ``docs/reports/testsuite-pixel-*.json``,
``docs/reports/flag-sprawl-registry.json``, ``native-hs/*`` directory count,
``TODO.md`` checkboxes, ``git worktree list``, ``git log``) and renders three
deterministic, zero-LLM, fully offline artifacts:

- ``docs/reports/project-dashboard.html`` (self-contained, inline CSS/SVG/JS)
- ``docs/reports/PROJECT-DASHBOARD.md`` (human-readable summary table)
- ``docs/reports/project-dashboard.json`` (machine-readable snapshot)

Only the Python standard library is used. Output is deterministic: every
collection is sorted, every float is formatted to fixed precision, and the
only time-varying field is the explicit ``generated_utc`` stamp.

Usage::

    python3 scripts/render_project_dashboard.py
    python3 scripts/render_project_dashboard.py --check
    python3 scripts/render_project_dashboard.py --probe-remotes
    python3 scripts/render_project_dashboard.py --audit-breakdown
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import html
import json
import math
import re
import subprocess
from collections import Counter
from pathlib import Path

try:
    from scripts.dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )

try:
    from scripts.check_dashboard_js import (
        lint_html_js as _lint_html_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from check_dashboard_js import (
            lint_html_js as _lint_html_js,
        )
    except ImportError:
        _lint_html_js = None  # type: ignore[assignment]


# Note [Dashboard JS lint gate]: every rendered dashboard carries inline
# JavaScript (theme toggle, DAG/Gantt hover, Now-line ticker). A stray
# brace silently kills all of it at runtime, so --check lints the final
# HTML with the external node parser (See scripts/check_dashboard_js.py,
# INV-QUAL-002) and any syntax error fails the gate immediately. A
# missing linter module degrades to no extra problems (the standalone
# `check_dashboard_js.py` run still covers the shipped files).
def check_inline_js(html_text: str,
                    label: str = "project-dashboard.html") -> list[str]:
    """Lint inline ``<script>`` blocks; [] means valid (or no linter)."""
    if _lint_html_js is None:
        return []
    try:
        return list(_lint_html_js(html_text, label=label))
    except Exception as exc:  # fail closed: a crashing lint is a problem
        return [f"{label}: JS lint crashed: {exc}"]

REPO = Path(__file__).resolve().parents[1]

TRACKS_REL = Path("docs/reports/project-tracks.json")
CALIB_REL = Path("docs/reports/estimate-calibration.json")
HTML_REL = Path("docs/reports/project-dashboard.html")
MD_REL = Path("docs/reports/PROJECT-DASHBOARD.md")
JSON_REL = Path("docs/reports/project-dashboard.json")
REMOTES_REL = Path("docs/reports/project-live-remotes.json")
PERF_REL = Path("docs/reports/perf-history.json")
FLAG_REG_REL = Path("docs/reports/flag-sprawl-registry.json")
TODO_REL = Path("TODO.md")
NATIVE_HS_REL = Path("native-hs")

SCHEMA_VERSION = 1
PEAK_NATIVE_HS = 228
BASELINE_NATIVE_HS = 12
REMOTE_HOSTS = (
    "aarch64-darwin-1.lan",
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)
STATUSES = ("ACTIVE", "PROD CUTOVER", "QUALIFYING", "DONE", "ISOLATED", "UNSTARTED")
STATES = ("IN_FLIGHT", "READY_PARALLEL", "DEP_GATED")

# Lane 8 scheduling metadata: critical-path priority per track and
# CPU/RAM burst profile per remaining-work slice.
PRIORITIES = ("P0", "P1", "P2")
RESOURCE_CLASSES = ("L", "M", "H", "X")
RESOURCE_SPECS = {
    "L": "0.5-1c / 0.3 GB",
    "M": "1-2c / 1.0 GB",
    "H": "4-6c / 3.0 GB",
    "X": "8c / 3.0 GB",
}
PRIORITY_TIPS = {
    "P0": "Priority P0 - critical-path unblocker",
    "P1": "Priority P1 - high-value parallel track",
    "P2": "Priority P2 - background qualification",
}
PRIORITY_PILL_CLS = {"P0": "amber", "P1": "blue", "P2": "slate"}

# Emoji / pictograph guard: fail --check when any of these appear in output.
# (Typographic glyphs the spec mandates - chevron ›, arrow ↗, middot · -
# live outside these ranges and are allowed.)
_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_EXTERNAL_TAG_RE = re.compile(
    r"<(?:link[^>]+href|script[^>]+src)\s*=\s*[\"']https?://", re.IGNORECASE
)

_DOMAIN_RULES = (
    ("PERF", ("perf", "wave", "nofib", "bench", "geomean")),
    ("PIXEL", ("pixel", "testsuite", "runtests", "matrix")),
    ("CONSOLIDATION", ("fold", "island", "native-hs", "flag-sprawl", "q5")),
    ("CAS/IR", ("cas", "declscc", "scc", "hash", "content-address")),
    ("MULTIBACKEND", ("clr", "wasmgc", "llvm", "multibackend", "aot", "mach-o", "canon-mb")),
    ("RTS", ("rts", "thunk", "mvar", "stm", "jfr", "ccs")),
    ("STACKAGE", ("stackage", "cabal", "ghcup", "pandoc", "eco")),
)


def _run(cmd: list[str], cwd: Path | None = None, timeout: int = 10) -> str | None:
    try:
        proc = subprocess.run(
            cmd, cwd=str(cwd or REPO), capture_output=True, text=True,
            timeout=timeout,
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def _load_json(path: Path) -> dict | list | None:
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None


def _esc(text: object) -> str:
    return html.escape(str(text), quote=True)


# ---------------------------------------------------------------------------
# Live KPI collectors
# ---------------------------------------------------------------------------

def collect_perf(repo: Path) -> dict:
    """Latest full (>=35-cell) canonical snapshot; partial A/B slices never win."""
    out: dict = {
        "warm_geomean": None, "snapshot_id": None, "paired_cells": 0,
        "lt1": 0, "lt2": 0, "cold_geomean": None, "nofib_geomean": None,
        "series": [],
    }
    data = _load_json(repo / PERF_REL)
    if not isinstance(data, dict):
        return out
    snaps = data.get("snapshots", [])
    if not isinstance(snaps, list):
        return out
    full = [
        s for s in snaps
        if isinstance(s, dict)
        and isinstance(s.get("suite_summary"), dict)
        and (s["suite_summary"].get("paired_cells") or 0) >= 35
    ]
    for s in full:
        try:
            g = float(s["suite_summary"]["geomean_warm_ratio"])
        except (TypeError, ValueError, KeyError):
            continue
        out["series"].append({"id": str(s.get("id", "")), "warm": g})
    if not full:
        return out
    last = full[-1]
    ss = last["suite_summary"]
    out["snapshot_id"] = str(last.get("id", ""))
    out["paired_cells"] = int(ss.get("paired_cells") or 0)
    try:
        out["warm_geomean"] = float(ss["geomean_warm_ratio"])
    except (TypeError, ValueError, KeyError):
        pass
    try:
        out["cold_geomean"] = float(ss.get("geomean_cold_ratio"))
    except (TypeError, ValueError):
        pass
    cells = last.get("cells", {})
    if isinstance(cells, dict):
        ratios = [
            float(v["warm_ratio"]) for v in cells.values()
            if isinstance(v, dict) and v.get("warm_ratio") is not None
        ]
        out["lt1"] = sum(1 for r in ratios if r < 1.0)
        out["lt2"] = sum(1 for r in ratios if r < 2.0)
    nofib = last.get("nofib_summary", {})
    if isinstance(nofib, dict) and nofib.get("geomean_ratio") is not None:
        try:
            out["nofib_geomean"] = float(nofib["geomean_ratio"])
        except (TypeError, ValueError):
            pass
    return out


def collect_pixel(repo: Path) -> dict:
    out: dict = {
        "stock_pass": 0, "jvm_pass": 0, "jvm_fail": 0, "jvm_blocked": 0,
        "jvm_skipped": 0, "total": 0, "parity_pct": None,
        "stock_run": None, "jvm_run": None,
    }
    files = sorted((repo / "docs" / "reports").glob("testsuite-pixel-*.json"))
    outcomes_stock: dict = {}
    outcomes_jvm: dict = {}
    for path in files:
        data = _load_json(path)
        if not isinstance(data, dict):
            continue
        for run in data.get("runs", []):
            if not isinstance(run, dict):
                continue
            rid = str(run.get("run_id", ""))
            outcomes = run.get("outcomes", {})
            if not isinstance(outcomes, dict):
                continue
            target = str(run.get("target", ""))
            way = str(run.get("way", ""))
            if target.startswith("stock") and way == "normal" and not outcomes_stock:
                outcomes_stock = outcomes
                out["stock_run"] = rid
            if target == "jvm-temurin" and way == "normal" and not outcomes_jvm:
                outcomes_jvm = outcomes
                out["jvm_run"] = rid
    if outcomes_stock:
        out["stock_pass"] = sum(1 for v in outcomes_stock.values() if v == "PASS")
    if outcomes_jvm:
        counts = Counter(outcomes_jvm.values())
        out["jvm_pass"] = int(counts.get("PASS", 0))
        out["jvm_fail"] = int(counts.get("FAIL", 0))
        out["jvm_blocked"] = int(counts.get("BLOCKED", 0))
        out["jvm_skipped"] = int(counts.get("SKIPPED", 0))
        out["total"] = len(outcomes_jvm)
    if out["stock_pass"]:
        out["parity_pct"] = 100.0 * out["jvm_pass"] / out["stock_pass"]
    return out


def collect_islands(repo: Path) -> dict:
    native = repo / NATIVE_HS_REL
    try:
        current = sum(1 for p in sorted(native.iterdir()) if p.is_dir())
    except OSError:
        current = 0
    retired = max(0, PEAK_NATIVE_HS - current)
    span = max(1, PEAK_NATIVE_HS - BASELINE_NATIVE_HS)
    return {
        "current": current, "peak": PEAK_NATIVE_HS,
        "retired_pct": 100.0 * retired / span,
    }


def collect_consolidation(repo: Path) -> dict:
    """Lane 74 alias: the consolidation signal is the island fold-down state.

    Kept working for any JSON consumers reading ``ctx["consolidation"]``;
    the top Executive KPI Strip no longer renders it as a card.
    """
    return collect_islands(repo)


# Note [Open TODOs]: every unchecked top-level ``- [ ]`` / ``* [ ]`` line in
# ``TODO.md`` is surfaced on the dashboard as UNSTARTED, grouped by its
# enclosing ``##`` section. Only column-0 (top-level) checkboxes qualify;
# indented sub-items stay out. Titles prefer the first ``**...**`` bold span
# (the author's own headline), else the stripped remainder; over-long titles
# truncate cleanly at a word boundary near 140 chars.
_MD_LINK_RE = re.compile(r"\[([^\]]*)\]\([^)]*\)")
_BARE_URL_RE = re.compile(r"https?://\S+")
# Note [B3 hoisted open-TODO title patterns]: ``_clean_open_title`` runs
# per open TODO line; the bold-span/empty-paren/whitespace patterns
# compile once instead of per title. Patterns are unchanged.
_BOLD_SPAN_RE = re.compile(r"\*\*(.+?)\*\*")
_EMPTY_PARENS_RE = re.compile(r"\(\s*\)")
_WS2_RE = re.compile(r"\s{2,}")
# Note [B3 hoisted TODO line patterns]: ``collect_todo`` and
# ``_todo_counts`` test every TODO.md line; heading/checkbox/open-item
# patterns compile once instead of per line.
_TODO_HEADING_RE = re.compile(r"\s*##\s+(.*)")
_TODO_CHECK_RE = re.compile(r"\s*[-*]\s+\[([ xX])\]")
_TODO_OPEN_RE = re.compile(r"[-*]\s+\[ \]")
# Note [B3 single-test unstarted sections]: the old code scanned the
# section name once per section literal per open TODO line. One
# alternation over the same literals tests membership in a single pass
# with the identical boolean outcome.
_UNSTARTED_SECTIONS = (
    "packaging & multi-platform distribution",
    "upstream issues to file",
    "post-alpha.1 hardening",
    "stable-haskell & toolchain ergonomics",
    "wave 2 extensions",
    "distant goals",
)
_UNSTARTED_SEC_RE = re.compile(
    "|".join(re.escape(s) for s in _UNSTARTED_SECTIONS))


def _clean_open_title(raw: str) -> str:
    text = _MD_LINK_RE.sub(r"\1", raw.strip())
    text = _BARE_URL_RE.sub("", text)
    m = _BOLD_SPAN_RE.search(text)
    title = m.group(1).strip() if m else text
    title = title.replace("*", "")
    title = _EMPTY_PARENS_RE.sub("", title)
    title = _WS2_RE.sub(" ", title).strip()
    title = title.rstrip(":").strip()
    if len(title) > 140:
        cut = title[:140]
        if " " in cut:
            cut = cut.rsplit(" ", 1)[0]
        title = cut.rstrip(":,;") + "..."
    return title


def _infer_open_todo_status(section: str, raw_line: str) -> str:
    low_line = raw_line.lower()
    low_sec = section.lower()
    if "blocked by" in low_line:
        return "BLOCKED"
    if "strictly isolated" in low_line:
        return "ISOLATED"
    if (_UNSTARTED_SEC_RE.search(low_sec) is not None
            or "unstarted" in low_line
            or "wave 33 (" in low_line
            or "benchmarks/suite/tier5" in low_line):
        return "UNSTARTED"
    return "IN PROGRESS"


_MILESTONE_RE = re.compile(r"\[milestone:([a-zA-Z0-9._-]+)\]")


def _infer_open_todo_milestone(section: str, raw_line: str) -> str:
    """Milestone for one open TODO line (pure TODO.md freetext).

    Returns the explicit ``[milestone:...]`` tag when present, else
    ``"undecided"``. No section-name guessing: when the last TODO leaves
    a milestone, that milestone auto-deletes from the ``<datalist>`` and
    the filter bar on the next render (See Lane 78B).
    """
    del section  # untagged items are always "undecided", never guessed
    m = _MILESTONE_RE.search(raw_line)
    if m:
        return m.group(1)
    return "undecided"


def _track_display_key(track: dict) -> tuple[int, float, float, int]:
    st = str(track.get("status", ""))
    if st == "DONE":
        group = 2
    elif st == "ISOLATED":
        group = 1
    else:
        group = 0
    eng = float(track.get("engine_pct", 0))
    prod = float(track.get("prod_pct", 0))
    pri = {"P0": 0, "P1": 1, "P2": 2}.get(str(track.get("priority", "")), 3)
    # Sort incomplete tracks from 99% -> 0% (closest-to-complete first), then DONE (100%) at bottom.
    return (group, -min(eng, prod), -max(eng, prod), pri)


def collect_todo(repo: Path) -> dict:
    done = todo = 0
    open_items: list[dict] = []
    try:
        text = (repo / TODO_REL).read_text(encoding="utf-8")
    except OSError:
        return {"done": 0, "total": 0, "pct": None, "open_items": []}
    section = "General"
    for lineno, line in enumerate(text.splitlines(), start=1):
        heading = _TODO_HEADING_RE.match(line)
        if heading and not line.lstrip().startswith("###"):
            section = heading.group(1).strip() or "General"
            continue
        m = _TODO_CHECK_RE.match(line)
        if not m:
            continue
        todo += 1
        if m.group(1).lower() == "x":
            done += 1
        elif _TODO_OPEN_RE.match(line):
            milestone = _infer_open_todo_milestone(section, line)
            cleaned_raw = _MILESTONE_RE.sub("", line[m.end():]).strip()
            title = _clean_open_title(cleaned_raw)
            status = _infer_open_todo_status(section, line)
            open_items.append({"section": section, "title": title,
                               "status": status, "milestone": milestone,
                               "line": lineno})
    return {"done": done, "total": todo,
            "pct": (100.0 * done / todo) if todo else None,
            "open_items": open_items}


# ---------------------------------------------------------------------------
# Ground-truth reconciliation (Lane 59)
# ---------------------------------------------------------------------------
#
# Note [Ground-truth reconciliation]: a ``TODO.md`` top-level checkbox can sit
# at ``UNSTARTED`` long after real work has landed on ``master`` (a commit) or
# is live in a worktree / an ``IN_FLIGHT`` Gantt slice. The dashboard must
# never silently drift out of sync with that evidence, so every ``UNSTARTED``
# open item is matched against three ground-truth sources — recent ``master``
# commits, active worktree branches, and ``IN_FLIGHT`` Gantt slices — through
# the explicit alias groups below (e.g. ``reproducible -jN`` / ``UniqSupply``,
# ``relocatable ${dbroot}`` / ``dbroot``, ``ncg-armv6`` / ``ARMv6``,
# ``tier5`` / ``Extended Real-World``). A match promotes the *rendered* status
# to ``IN PROGRESS`` and attaches the evidence commit/branch; ``TODO.md``
# itself is never rewritten here (the item stays unchecked in prose, which the
# ``ground_truth_audit`` snapshot section flags as stale prose).

# Canonical ground-truth inputs every derivative dashboard is generated from.
# ``ground_truth_audit["inputs"]`` records the SHA-256 of each file present.
GROUND_TRUTH_INPUTS: tuple[tuple[str, str], ...] = (
    ("perf-history", "docs/reports/perf-history.json"),
    ("testsuite-pixel-normal", "docs/reports/testsuite-pixel-normal.json"),
    ("flagship-apps-status", "docs/reports/flagship-apps-status.json"),
    ("stackage-matrix-runs", "docs/reports/stackage-matrix-runs.json"),
    ("estimate-calibration", "docs/reports/estimate-calibration.json"),
    ("compiler_variants", "scripts/compiler_variants.py"),
    ("todo", "TODO.md"),
)

# Alias groups: (canonical key, distinctive case-insensitive substrings).
# Matching requires a *shared group*: at least one alias of the group in the
# TODO item text (title + section) AND at least one alias of the same group
# in the evidence text (commit subject, worktree branch/task, IN_FLIGHT
# track id/title). Distinctive multi-word keys keep unrelated commits
# (e.g. generic "NoFib 114/118" perf notes) from promoting unrelated items.
GROUND_TRUTH_ALIAS_GROUPS: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("reproducible-jn",
     ("reproducible", "uniqsupply", "bit-for-bit", "-jn", "parallel wave")),
    ("dbroot-relocatable",
     ("dbroot", "relocatable", "unit store", "unit-store",
      "reinstallable boot")),
    ("armv6", ("armv6", "ncg-armv6", "32-bit arm", "arm32")),
    ("tier5", ("tier5", "tier-5", "extended real-world",
               "flagship real-application")),
    ("wave33-graal", ("wave 33", "wave33", "valhalla", "partial escape",
                      "graal")),
    ("packaging", ("multi-platform distribution", "package repositor",
                   "production-grade packaging")),
    ("upstream-nofib-issue", ("upstream/issues", "fannkuch")),
    ("microhs", ("microhs", "slim stage", "boot_ghc", "boot-ghc")),
    ("toolchain-probe", ("system-cxx-std-lib", "ghc-toolchain",
                         "platform-toolchain")),
    ("liblink", ("liblink", "timermanager", "timer manager")),
    ("diagnostics-ux", ("compiler ux", "diagnostics audit")),
    ("platform-abi", ("platform abstraction", "end-user os matrix",
                      "inverse-fragile")),
)


def _group_hits(text: str) -> set[str]:
    """Alias-group keys with at least one alias present in ``text``."""
    low = text.lower()
    return {key for key, aliases in GROUND_TRUTH_ALIAS_GROUPS
            if any(a in low for a in aliases)}


def collect_ground_truth_evidence(
        repo: Path,
        tracks: list[dict] | None = None) -> dict:
    """Gather (commit, worktree, IN_FLIGHT) evidence for reconciliation."""
    commits: list[dict] = []
    raw = _run(["git", "log", "-n", "200", "--format=%h%x1f%s"],
               cwd=repo, timeout=20)
    if raw:
        for line in raw.splitlines():
            if "\x1f" not in line:
                continue
            sha, subject = line.split("\x1f", 1)
            sha, subject = sha.strip(), subject.strip()
            if sha:
                commits.append({"sha": sha, "subject": subject})
    branches: list[str] = []
    praw = _run(["git", "worktree", "list", "--porcelain"],
                cwd=repo, timeout=20)
    if praw:
        for line in praw.splitlines():
            if line.startswith("branch "):
                branches.append(line[len("branch "):].strip().replace(
                    "refs/heads/", ""))
    in_flight: list[dict] = []
    for t in tracks or []:
        if not isinstance(t, dict):
            continue
        states = [m.get("state") for m in t.get("missing_to_100", []) or []
                  if isinstance(m, dict)]
        if "IN_FLIGHT" in states:
            in_flight.append({"id": str(t.get("id", "")),
                              "title": str(t.get("title", ""))})
    return {"commits": commits, "worktree_branches": sorted(set(branches)),
            "in_flight_tracks": in_flight}


def _match_evidence(item_blob: str, evidence: dict) -> list[str]:
    """Human-readable evidence strings sharing an alias group with the item."""
    want = _group_hits(item_blob)
    if not want:
        return []
    found: list[str] = []
    for c in evidence.get("commits", []) or []:
        subj = str(c.get("subject", ""))
        if want & _group_hits(subj):
            found.append(f"commit {c.get('sha', '')} {subj}".strip())
    for b in evidence.get("worktree_branches", []) or []:
        if want & _group_hits(str(b)):
            found.append(f"worktree {b}")
    for t in evidence.get("in_flight_tracks", []) or []:
        blob = f"{t.get('id', '')} {t.get('title', '')}"
        if want & _group_hits(blob):
            found.append(f"IN_FLIGHT {t.get('id', '')}")
    return sorted(set(found))


def reconcile_todo_with_ground_truth(
        open_items: list[dict],
        evidence: dict) -> tuple[list[dict], list[dict]]:
    """Promote evidenced UNSTARTED items; return (items, promoted).

    ``promoted`` lists ``{"title", "section", "evidence"}`` for every item
    whose rendered status moved ``UNSTARTED -> IN PROGRESS``. The input
    ``TODO.md`` prose is untouched: promoted items keep their unchecked box,
    so downstream audits can flag the stale prose.
    """
    promoted: list[dict] = []
    out: list[dict] = []
    for item in open_items:
        item = dict(item)
        if str(item.get("status", "")) == "UNSTARTED":
            blob = (str(item.get("title", "")) + " "
                    + str(item.get("section", "")))
            hits = _match_evidence(blob, evidence)
            if hits:
                item["status"] = "IN PROGRESS"
                item["ground_truth_evidence"] = hits
                promoted.append({"title": item.get("title", ""),
                                 "section": item.get("section", ""),
                                 "evidence": hits})
        out.append(item)
    return out, promoted


def _sha256_file(path: Path) -> dict:
    try:
        data = path.read_bytes()
    except OSError:
        return {"present": False, "sha256": None, "bytes": 0}
    return {"present": True,
            "sha256": hashlib.sha256(data).hexdigest(),
            "bytes": len(data)}


def track_todo_contradictions(tracks: list[dict],
                              open_items: list[dict]) -> list[dict]:
    """DONE tracks whose linked TODO.md item is still unchecked.

    Linked = the track id or its short title appears (case-insensitive)
    in an unchecked item's title + section text.
    """
    out: list[dict] = []
    for t in tracks:
        if not isinstance(t, dict) or t.get("status") != "DONE":
            continue
        keys = [str(t.get("id", "")).lower()]
        short = str(t.get("short_title") or "").lower()
        if len(short) >= 6:
            keys.append(short)
        keys = [k for k in keys if k]
        for item in open_items:
            blob = (str(item.get("title", "")) + " "
                    + str(item.get("section", ""))).lower()
            if any(k in blob for k in keys):
                out.append({"track": t.get("id"),
                            "todo_item": str(item.get("title", ""))[:160]})
                break
    return out


def build_ground_truth_audit(repo: Path, tracks: list[dict],
                             open_items: list[dict],
                             promoted: list[dict]) -> dict:
    """Machine-readable ground-truth consistency audit for the snapshot."""
    full_100_non_done = sorted(
        str(t.get("id", "")) for t in tracks
        if isinstance(t, dict)
        and min(float(t.get("engine_pct", 0)),
                float(t.get("prod_pct", 0))) >= 100
        and str(t.get("priority", "")) != "DONE")
    done_below_100 = sorted(
        str(t.get("id", "")) for t in tracks
        if isinstance(t, dict) and str(t.get("priority", "")) == "DONE"
        and (float(t.get("engine_pct", 0)) < 100
             or float(t.get("prod_pct", 0)) < 100))
    unstarted_evidence = [
        {"title": p.get("title", ""), "section": p.get("section", ""),
         "evidence": p.get("evidence", []),
         "todo_still_unchecked": True}
        for p in promoted
    ]
    inputs = {name: _sha256_file(repo / rel)
              for name, rel in GROUND_TRUTH_INPUTS}
    return {
        "full_100_non_done": full_100_non_done,
        "done_below_100": done_below_100,
        "done_todo_contradictions":
            track_todo_contradictions(tracks, open_items),
        "unstarted_with_live_evidence": unstarted_evidence,
        "inputs": inputs,
    }


def collect_flags(repo: Path) -> dict:
    out = {"keep": 0, "retire": 0, "total": 0}
    data = _load_json(repo / FLAG_REG_REL)
    if not isinstance(data, dict):
        return out
    summary = data.get("summary", {})
    if isinstance(summary, dict):
        out["keep"] = int(summary.get("keep-user", 0)) + int(summary.get("keep-diagnostic", 0))
        out["retire"] = int(summary.get("retire-commit-default", 0)) + int(summary.get("retire-dead", 0))
        out["total"] = int(summary.get("total", out["keep"] + out["retire"]))
    return out


PIXEL_NORMAL_REL = Path("docs/reports/testsuite-pixel-normal.json")
FLAGSHIP_REL = Path("docs/reports/flagship-dashboard.json")
STackage_REL = Path("docs/reports/stackage-dashboard.json")

# Note [Lane 74 KPI history sampling]: the Testsuite/Flag/Roadmap/Ecosystem
# sparklines need chronological series, but the renderer must stay fast and
# 100% deterministic (``render_project_dashboard.py --check`` passes
# byte-identically across consecutive runs). Strategy per series: prefer the
# timestamped data already in the worktree file (zero git cost); only when
# that yields too few points, sample git history with ONE
# ``git log --raw`` (per-file commit lists incl. blob SHAs) followed by ONE
# ``git cat-file --batch`` (all sampled blobs in one process, fixed order).
# At most 12-20 evenly sampled oldest-first commits per file, so overhead
# stays small; any git failure (unavailable binary, shallow history with
# 0-1 commits, unparseable blob) fails soft to a flat/current-only series
# instead of crashing the render.
_HISTORY_MAX = 16
_HISTORY_FLAG_CAP = 12
_HISTORY_ECO_CAP = 12
_PIXEL_HISTORY_MAX = 20


def _history_commit_lists(repo: Path,
                          rels: list[Path]) -> dict[str, list[tuple[str, int]]]:
    """Map each tracked relpath to oldest-first ``(sha, commit_ts)`` touches.

    Single ``git log --raw`` invocation; fail soft to empty lists when git
    is unavailable or the paths have no history.
    """
    wanted = {str(r) for r in rels}
    out: dict[str, list[tuple[str, int]]] = {w: [] for w in wanted}
    raw = _run(["git", "log", "--raw", "--format=COMMIT %H %ct", "--",
                *[str(r) for r in rels]], cwd=repo, timeout=30)
    if not raw:
        return out
    cur_sha: str | None = None
    cur_ts = 0
    for line in raw.splitlines():
        if line.startswith("COMMIT "):
            parts = line.split()
            cur_sha = parts[1] if len(parts) > 1 else None
            try:
                cur_ts = int(parts[2]) if len(parts) > 2 else 0
            except ValueError:
                cur_ts = 0
        elif line.startswith(":") and cur_sha:
            tail = line.split("\t", 1)[-1] if "\t" in line else ""
            for cand in tail.split("\t"):
                cand = cand.strip().strip('"')
                if cand in wanted:
                    out[cand].append((cur_sha, cur_ts))
    for w in wanted:
        out[w] = list(reversed(out[w]))
    return out


def _sample_evenly(items: list, cap: int) -> list:
    """Oldest-first even subsample of at most ``cap`` items (endpoints kept)."""
    if cap < 1:
        return []
    if len(items) <= cap:
        return list(items)
    idx = sorted({round(i * (len(items) - 1) / (cap - 1))
                  for i in range(cap)})
    return [items[i] for i in idx]


def _batch_read(repo: Path, specs: list[str]) -> dict[str, str | None]:
    """Read ``<sha>:<path>`` blobs via one ``git cat-file --batch``.

    Returns ``{spec: text}`` with ``None`` for missing/unreadable blobs;
    fail soft to all-``None`` when git is unavailable.
    """
    out: dict[str, str | None] = {s: None for s in specs}
    if not specs:
        return out
    try:
        proc = subprocess.run(
            ["git", "cat-file", "--batch"],
            input=("\n".join(specs) + "\n").encode("utf-8"),
            capture_output=True, cwd=str(repo), timeout=60,
        )
    except (OSError, subprocess.TimeoutExpired):
        return out
    data = proc.stdout or b""
    pos = 0
    for spec in specs:
        nl = data.find(b"\n", pos)
        if nl < 0:
            break
        header = data[pos:nl].decode("utf-8", "replace")
        pos = nl + 1
        parts = header.split(" ")
        if len(parts) != 3 or parts[1] == "missing":
            continue
        try:
            size = int(parts[2])
        except ValueError:
            continue
        out[spec] = data[pos:pos + size].decode("utf-8", "replace")
        pos += size
        if data[pos:pos + 1] == b"\n":
            pos += 1
    return out


def _todo_counts(text: str) -> tuple[int, int]:
    """Count ``(done, total)`` top-level TODO checkboxes in markdown text."""
    done = todo = 0
    for line in text.splitlines():
        m = _TODO_CHECK_RE.match(line)
        if not m:
            continue
        todo += 1
        if m.group(1).lower() == "x":
            done += 1
    return done, todo


def _flag_total_from_text(text: str) -> float | None:
    """Active flag-sprawl count from a registry blob (None when unparseable)."""
    try:
        data = json.loads(text)
    except ValueError:
        return None
    if not isinstance(data, dict):
        return None
    summary = data.get("summary")
    if isinstance(summary, dict):
        total = summary.get("total")
        try:
            f = float(total)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            f = float("nan")
        if math.isfinite(f):
            return f
    return None


def _run_pass_pct(run: dict) -> float | None:
    """PASS fraction (percent) over a testsuite run's executed outcomes."""
    outcomes = run.get("outcomes", {}) if isinstance(run, dict) else {}
    if not isinstance(outcomes, dict) or not outcomes:
        return None
    total = len(outcomes)
    passing = sum(1 for v in outcomes.values() if v == "PASS")
    return 100.0 * passing / total


def collect_pixel_series(repo: Path) -> dict:
    """Chronological per-run pass rates (PASS / executed tests in run).

    Prefers ``normal``-way runs from the worktree
    ``testsuite-pixel-normal.json`` (zero git cost, capped at 20 evenly
    sampled points); falls back to all timestamped runs, then to git history
    (up to 20 sampled commits) only when fewer than 4 points exist.
    """
    out: dict = {"values": [], "points": 0, "denominator": "executed",
                 "ways": "normal"}
    data = _load_json(repo / PIXEL_NORMAL_REL)
    runs = data.get("runs", []) if isinstance(data, dict) else []
    if not isinstance(runs, list):
        runs = []
    stamped = [(str(r.get("timestamp", "")), r) for r in runs
               if isinstance(r, dict) and r.get("timestamp")]
    stamped.sort(key=lambda t: t[0])
    for way_filter, ways_label in (("normal", "normal"), (None, "all ways")):
        pts = [p for ts, r in stamped
               if (way_filter is None or str(r.get("way", "")) == way_filter)
               for p in [_run_pass_pct(r)] if p is not None]
        if len(pts) >= 4:
            out.update(values=_sample_evenly(pts, _PIXEL_HISTORY_MAX),
                       points=len(pts), ways=ways_label)
            return out
    # Shallow worktree data: sample git history of the pixel file.
    lists = _history_commit_lists(repo, [PIXEL_NORMAL_REL])
    commits = lists.get(str(PIXEL_NORMAL_REL), [])
    specs = [f"{sha}:{PIXEL_NORMAL_REL}" for sha, _ in
             _sample_evenly(commits, _PIXEL_HISTORY_MAX)]
    blobs = _batch_read(repo, specs)
    hist: list[float] = []
    for spec in specs:
        text = blobs.get(spec)
        if not text:
            continue
        try:
            hdata = json.loads(text)
        except ValueError:
            continue
        hruns = hdata.get("runs", []) if isinstance(hdata, dict) else []
        if not isinstance(hruns, list) or not hruns:
            continue
        all_outcomes: dict = {}
        for hr in hruns:
            oc = hr.get("outcomes", {}) if isinstance(hr, dict) else {}
            if isinstance(oc, dict):
                all_outcomes.update(oc)
        if all_outcomes:
            hist.append(100.0 * sum(1 for v in all_outcomes.values()
                                   if v == "PASS") / len(all_outcomes))
    if hist:
        out.update(values=hist, points=len(hist), ways="history-overall")
    return out


def collect_flag_series(repo: Path) -> dict:
    """Chronological active flag-sprawl totals (downward = better).

    Up to 12 evenly sampled commits from registry history plus the current
    worktree total; falls back to a flat 2-point ``[current, current]``
    series when history is shallow.
    """
    current = float(collect_flags(repo)["total"])
    lists = _history_commit_lists(repo, [FLAG_REG_REL])
    commits = lists.get(str(FLAG_REG_REL), [])
    specs = [f"{sha}:{FLAG_REG_REL}" for sha, _ in
             _sample_evenly(commits, _HISTORY_FLAG_CAP)]
    blobs = _batch_read(repo, specs)
    values: list[float] = []
    for spec in specs:
        text = blobs.get(spec)
        if not text:
            continue
        v = _flag_total_from_text(text)
        if v is not None:
            values.append(v)
    if not values or values[-1] != current:
        values.append(current)
    if len(values) < 2:
        values = [current, current]
    return {"values": values, "current": current,
            "peak": max(values), "points": len(values)}


def collect_todo_series(repo: Path) -> dict:
    """Chronological ``TODO.md`` closure percentages (upward = better).

    Up to 16 evenly sampled commits via one ``git log`` + one
    ``git cat-file --batch``; falls back to the current worktree closure
    (flat 2-point series) when git is unavailable or history is shallow.
    """
    try:
        text = (repo / TODO_REL).read_text(encoding="utf-8")
    except OSError:
        text = ""
    done, total = _todo_counts(text)
    current = (100.0 * done / total) if total else None
    lists = _history_commit_lists(repo, [TODO_REL])
    commits = lists.get(str(TODO_REL), [])
    specs = [f"{sha}:{TODO_REL}" for sha, _ in
             _sample_evenly(commits, _HISTORY_MAX)]
    blobs = _batch_read(repo, specs)
    values: list[float] = []
    for spec in specs:
        htext = blobs.get(spec)
        if not htext:
            continue
        hdone, htotal = _todo_counts(htext)
        if htotal:
            values.append(100.0 * hdone / htotal)
    if current is not None and (not values or values[-1] != current):
        values.append(current)
    if len(values) < 2:
        flat = current if current is not None else 0.0
        values = [flat, flat]
    return {"values": values, "current": current, "done": done,
            "total": total, "points": len(values)}


def _flagship_probe_pct_from_text(text: str) -> float | None:
    """Flagship probe pass percent from a dashboard blob (None if unknown)."""
    try:
        data = json.loads(text)
    except ValueError:
        return None
    if not isinstance(data, dict):
        return None
    summary = data.get("summary", {})
    if isinstance(summary, dict):
        for key in ("probe_pass_pct",):
            try:
                f = float(summary.get(key))  # type: ignore[arg-type]
            except (TypeError, ValueError):
                continue
            if math.isfinite(f):
                return f
        try:
            pp = float(summary.get("probe_pass"))  # type: ignore[arg-type]
            pt = float(summary.get("probe_total"))  # type: ignore[arg-type]
        except (TypeError, ValueError):
            pp, pt = float("nan"), float("nan")
        if math.isfinite(pp) and math.isfinite(pt) and pt > 0:
            return 100.0 * pp / pt
        try:
            ap = float(summary.get("apps_passing"))  # type: ignore[arg-type]
            at = float(summary.get("apps_total"))  # type: ignore[arg-type]
        except (TypeError, ValueError):
            return None
        if math.isfinite(ap) and math.isfinite(at) and at > 0:
            return 100.0 * ap / at
    return None


def collect_ecosystem(repo: Path) -> dict:
    """Live Stackage + Flagship readiness (drives the Ecosystem KPI card).

    Headline counts come from the worktree dashboards (Stackage L0 71-pkg
    matrix, Flagship 9-app matrix, honest PASS vs PENDING split); the
    sparkline samples flagship probe pass percent across up to 12 evenly
    sampled commits touching either dashboard file, falling back to a flat
    current-only series when history is shallow.
    """
    out: dict = {
        "stackage_passing": 0, "stackage_total": 0,
        "flagship_passing": 0, "flagship_total": 0,
        "flagship_probe_pass": 0, "flagship_probe_total": 0,
        "stackage_cells_pending": 0, "stackage_cells_total": 0,
        "flagship_pending_apps": 0, "values": [], "points": 0,
    }
    st = _load_json(repo / STackage_REL)
    if isinstance(st, dict):
        pkgs = st.get("packages", [])
        if not isinstance(pkgs, list):
            pkgs = []
        summary = st.get("summary", {}) if isinstance(
            st.get("summary"), dict) else {}
        out["stackage_total"] = int(summary.get("packages_total", 0)
                                   or len(pkgs))
        passing = 0
        for p in pkgs:
            if not isinstance(p, dict):
                continue
            cells = p.get("cells", [])
            if not isinstance(cells, list) or not cells:
                continue
            if all(isinstance(c, dict) and c.get("status") == "PASS"
                   for c in cells):
                passing += 1
        out["stackage_passing"] = passing
        for key, field in (("cells_pending", "stackage_cells_pending"),
                           ("cells_total", "stackage_cells_total")):
            try:
                out[field] = int(summary.get(key, 0))
            except (TypeError, ValueError):
                pass
    fl = _load_json(repo / FLAGSHIP_REL)
    if isinstance(fl, dict):
        apps = fl.get("apps", [])
        if not isinstance(apps, list):
            apps = []
        summary = fl.get("summary", {}) if isinstance(
            fl.get("summary"), dict) else {}
        try:
            out["flagship_total"] = int(summary.get("apps_total", 0)
                                       or len(apps))
            # INV-TEST-005: only count apps with a real full target PASS
            # (never count synthetic probes as built apps).
            def _app_has_real_pass(app: object) -> bool:
                if not isinstance(app, dict):
                    return False
                tgs = app.get("targets")
                if isinstance(tgs, dict):
                    vals = tgs.values()
                elif isinstance(tgs, list):
                    vals = (
                        c.get("status") if isinstance(c, dict) else c
                        for c in tgs
                    )
                else:
                    return False
                return any(str(v).upper() == "PASS" for v in vals)

            out["flagship_passing"] = sum(1 for a in apps
                                          if _app_has_real_pass(a))
            out["flagship_probe_pass"] = int(summary.get("probe_pass", 0))
            out["flagship_probe_total"] = int(summary.get("probe_total", 0))
        except (TypeError, ValueError):
            pass
        pending = sum(1 for a in apps
                      if isinstance(a, dict) and not (a.get("probes_total") or 0))
        out["flagship_pending_apps"] = pending
    current = _flagship_probe_pct_from_text(
        json.dumps(fl) if isinstance(fl, dict) else "")
    if current is None and out["flagship_total"]:
        current = 100.0 * out["flagship_passing"] / out["flagship_total"]
    lists = _history_commit_lists(repo, [FLAGSHIP_REL, STackage_REL])
    union: dict[str, int] = {}
    for rel in (str(FLAGSHIP_REL), str(STackage_REL)):
        for sha, ts in lists.get(rel, []):
            union.setdefault(sha, ts)
    ordered = sorted(union.items(), key=lambda kv: kv[1])
    specs = [f"{sha}:{FLAGSHIP_REL}" for sha in
             _sample_evenly([s for s, _ in ordered], _HISTORY_ECO_CAP)]
    blobs = _batch_read(repo, specs)
    values: list[float] = []
    for spec in specs:
        text = blobs.get(spec)
        if not text:
            continue
        v = _flagship_probe_pct_from_text(text)
        if v is not None:
            values.append(v)
    if current is not None and (not values or values[-1] != current):
        values.append(current)
    if len(values) < 2:
        flat = current if current is not None else 0.0
        values = [flat, flat]
    out["values"] = values
    out["points"] = len(values)
    out["current"] = current
    return out


# Note [Estimate calibration]: actual vs estimated wall-clock minutes for
# completed slices (docs/reports/estimate-calibration.json, schema
# estimate-calibration.v1). Malformed rows fail closed: missing/non-numeric
# fields, unknown resource classes, and non-positive est_min are skipped
# (never ZeroDivisionError), so a corrupt row can only shrink the sample,
# never crash the render or skew a ratio.
#
# Note [Guarded per-class calibration (Lane 93)]: a per-class multiplier
# ``!= 1.0`` is applied ONLY when BOTH (a) the class has at least
# ``GUARDED_MIN_SAMPLES`` samples AND (b) the class calibrated MAE (mean
# ``|actual - est * median|``) is no worse than the raw MAE
# (``cal_mae <= raw_mae``). Otherwise the class falls back to ``1.0`` with
# ``guarded_fallback: True`` plus ``guard_reason``. This is the ONE shared
# rule (mirrored verbatim in ``scripts/render_estimation_dashboard.py``):
# it stops thin, noisy classes (e.g. class X) from halving heavy builds.
# ``_calibration_factor`` still honors legacy ``{"samples",
# "median_ratio"}`` dicts (unit probes) via the old ``>= 3``-sample rule.
GUARDED_MIN_SAMPLES = 15


def _guarded_class_decision(samples: int, raw_mae: float | None,
                            cal_mae: float | None) -> tuple[bool, str]:
    """Shared Lane 93 guard: ``(fallback, reason)`` for one class."""
    try:
        n = int(samples)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return (True, "unreadable sample count; staying at 1.0x")
    if n < GUARDED_MIN_SAMPLES:
        return (True, f"only {n} samples (<{GUARDED_MIN_SAMPLES}); "
                      "needs more history before trusting a multiplier")
    if raw_mae is None or cal_mae is None:
        return (True, "missing MAE; cannot prove calibration helps")
    try:
        raw = float(raw_mae)  # type: ignore[arg-type]
        cal = float(cal_mae)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return (True, "non-numeric MAE; cannot prove calibration helps")
    if not math.isfinite(raw) or not math.isfinite(cal):
        return (True, "non-finite MAE; cannot prove calibration helps")
    if cal <= raw:
        return (False, "")
    return (True, f"cal_mae {cal:.1f}m > raw_mae {raw:.1f}m "
                  "(calibration hurts); staying at 1.0x")


def _calib_percentile(values: list[float], pct: float) -> float | None:
    """Deterministic percentile (linear interpolation, never raises)."""
    if not values:
        return None
    try:
        frac = float(pct)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return None
    if not math.isfinite(frac):
        return None
    ordered = sorted(values)
    if len(ordered) == 1:
        return float(ordered[0])
    frac = max(0.0, min(100.0, frac))
    rank = frac / 100.0 * (len(ordered) - 1)
    lo = int(math.floor(rank))
    hi = int(math.ceil(rank))
    if lo == hi:
        return float(ordered[lo])
    return float(ordered[lo] + (ordered[hi] - ordered[lo]) * (rank - lo))


def _calib_median(values: list[float]) -> float | None:
    if not values:
        return None
    ordered = sorted(values)
    mid = len(ordered) // 2
    if len(ordered) % 2:
        return float(ordered[mid])
    return (ordered[mid - 1] + ordered[mid]) / 2.0


def _calib_number(value: object) -> float | None:
    if isinstance(value, bool):
        return None
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(number):
        return None
    return number


def collect_estimate_calibration(repo: Path,
                                 calib_rel: Path = CALIB_REL) -> dict:
    """Load estimate-calibration records; compute median ratios and MAE.

    Returns per-class (L/M/H/X) and overall median actual/est ratio, mean
    absolute error in minutes, over/under-estimated counts, the biggest
    miscalculations by absolute delta, and the raw sample count. Empty or
    missing input yields zero samples with None medians (fail closed).
    """
    empty = {"samples": 0, "median_ratio": None, "mae_min": None,
             "over_estimated": 0, "under_estimated": 0, "per_class": {},
             "p50_ratio": None, "p80_ratio": None,
             "biggest_over": None, "biggest_under": None}
    try:
        data = json.loads((repo / calib_rel).read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return empty
    records = data.get("records") if isinstance(data, dict) else None
    if not isinstance(records, list):
        return empty
    ratios: list[float] = []
    errors: list[float] = []
    by_class: dict[str, dict[str, list[float]]] = {}
    deltas: list[tuple[float, str, float]] = []
    for rec in records:
        if not isinstance(rec, dict):
            continue
        est = _calib_number(rec.get("est_min"))
        actual = _calib_number(rec.get("actual_min"))
        rclass = rec.get("resource_class")
        if (est is None or actual is None or est <= 0 or actual < 0
                or rclass not in RESOURCE_CLASSES):
            continue
        ratio = actual / est
        delta = actual - est
        ratios.append(ratio)
        errors.append(abs(delta))
        slot = by_class.setdefault(
            rclass, {"ratios": [], "errors": [], "pairs": []})
        slot["ratios"].append(ratio)
        slot["errors"].append(abs(delta))
        slot["pairs"].append((actual, est))
        sid = str(rec.get("slice_id") or "unknown")
        deltas.append((delta, sid, ratio))
    if not ratios:
        return empty
    per_class = {}
    for rclass in RESOURCE_CLASSES:
        slot = by_class.get(rclass)
        if not slot:
            per_class[rclass] = {"samples": 0, "median_ratio": None,
                                 "mae_min": None, "cal_mae_min": None,
                                 "applied_ratio": None,
                                 "guarded_fallback": True,
                                 "guard_reason": "no samples; "
                                 "staying at 1.0x"}
        else:
            median = _calib_median(slot["ratios"])
            raw_mae = sum(slot["errors"]) / len(slot["errors"])
            cal_mae: float | None = None
            if median is not None and median > 0 \
                    and math.isfinite(median):
                cal_mae = sum(abs(a - e * median)
                              for a, e in slot["pairs"]) / len(slot["pairs"])
            fallback, reason = _guarded_class_decision(
                len(slot["ratios"]), raw_mae, cal_mae)
            per_class[rclass] = {
                "samples": len(slot["ratios"]),
                "median_ratio": median,
                "mae_min": raw_mae,
                "cal_mae_min": cal_mae,
                "applied_ratio": None if fallback else median,
                "guarded_fallback": fallback,
                "guard_reason": reason,
            }
    overs = [(d, s, r) for d, s, r in deltas if d < 0]
    unders = [(d, s, r) for d, s, r in deltas if d > 0]
    over = min(overs) if overs else None
    under = max(unders) if unders else None
    overall_median = _calib_median(ratios)
    return {
        "samples": len(ratios),
        "median_ratio": overall_median,
        "mae_min": sum(errors) / len(errors),
        "over_estimated": len(overs),
        "under_estimated": len(unders),
        "per_class": per_class,
        "p50_ratio": overall_median,
        "p80_ratio": _calib_percentile(ratios, 80.0),
        "biggest_over": ({"slice_id": over[1], "ratio": over[2],
                           "delta_min": over[0]} if over else None),
        "biggest_under": ({"slice_id": under[1], "ratio": under[2],
                            "delta_min": under[0]} if under else None),
    }


# Note [Project Day 1]: the dashboard heatmap starts on the exact Day-1
# commit date (2026-08-20, 3b26349e4) and runs through today inclusive.
PROJECT_START_DATE = datetime.date(2026, 8, 20)
PROJECT_START_SHA = "3b26349e4"

_HOURLY_RE = re.compile(r"^(\d{4})-(\d{2})-(\d{2})T(\d{2})$")

# GitHub-style emerald intensity buckets for hourly commit counts.
# Note [Hourly heatmap levels]: thresholds mirror the GitHub contribution
# graph feel (0 / 1-2 / 3-5 / 6-10 / 11+) so sparse side-project days and
# burst landing days stay visually distinct without extra legend tiers.
def hourly_level(count: int) -> int:
    try:
        n = int(count)
    except (TypeError, ValueError):
        return 0
    if n <= 0:
        return 0
    if n <= 2:
        return 1
    if n <= 5:
        return 2
    if n <= 10:
        return 3
    return 4


def _hourly_anchor(now: datetime.datetime | None = None) -> datetime.datetime:
    if now is None:
        now = datetime.datetime.now()
    elif isinstance(now, datetime.datetime) and now.tzinfo is not None:
        now = now.astimezone().replace(tzinfo=None)
    if not isinstance(now, datetime.datetime):
        now = datetime.datetime.now()
    return now.replace(minute=0, second=0, microsecond=0)


def bucket_hourly_commits(lines: list[str] | None,
                          now: datetime.datetime | None = None,
                          start_date: datetime.date | None = None) -> dict:
    """Bucket raw ``YYYY-MM-DDTHH`` lines into Day-1 hourly + 72h strip.

    Covers every day from ``start_date`` (default ``PROJECT_START_DATE``,
    2026-08-20) through today inclusive, oldest day left. Also builds
    per-day totals ``daily_all`` (one entry per day) plus ``commits_7d``,
    ``commits_14d``, ``commits_28d``, ``commits_56d``, ``commits_90d`` and
    ``commits_since_start`` window totals. ``hourly_14d`` / ``hourly_28d`` /
    ``hourly_56d`` / ``hourly_90d`` all alias the full dict (backward
    compatible). Timestamps earlier than ``start_date`` are strictly
    excluded. When ``today < start_date`` (synthetic unit-test anchors),
    falls back cleanly to the trailing 90 days ending today. Malformed
    lines are ignored (fail closed). Never raises on empty input: every
    bucket exists with 0, ``daily_all`` is all zeros, and ``peak_hour``
    is zeroed.
    """
    anchor = _hourly_anchor(now)
    today = anchor.date()
    start = start_date if start_date is not None else PROJECT_START_DATE
    if today >= start:
        span = (today - start).days + 1
        days = [start + datetime.timedelta(days=d) for d in range(span)]
    else:
        days = [today - datetime.timedelta(days=d) for d in range(89, -1, -1)]
        start = days[0]
    hourly: dict[str, int] = {}
    for day in days:
        prefix = day.strftime("%Y-%m-%d")
        for hh in range(24):
            hourly[f"{prefix}T{hh:02d}"] = 0
    start_prefix = start.strftime("%Y-%m-%d")
    try:
        items = list(lines) if lines else []
    except TypeError:
        items = []
    for raw_line in items:
        line = raw_line.strip() if isinstance(raw_line, str) else ""
        if not _HOURLY_RE.match(line):
            continue
        if line[:10] < start_prefix:
            continue
        if line in hourly:
            hourly[line] += 1
    hours_72h = []
    for back in range(71, -1, -1):
        key = (anchor - datetime.timedelta(hours=back)).strftime("%Y-%m-%dT%H")
        hours_72h.append({"hour": key, "count": int(hourly.get(key, 0))})
    commits_72h = sum(h["count"] for h in hours_72h)
    day_strs = [d.strftime("%Y-%m-%d") for d in days]
    daily_all = [
        {"day": ds,
         "count": sum(hourly.get(f"{ds}T{hh:02d}", 0) for hh in range(24))}
        for ds in day_strs
    ]
    daily_90d = daily_all[-90:]
    last7 = set(day_strs[-7:])
    last14 = set(day_strs[-14:])
    last28 = set(day_strs[-28:])
    last56 = set(day_strs[-56:])
    last90 = set(day_strs[-90:])
    commits_7d = sum(v for k, v in hourly.items() if k[:10] in last7)
    commits_14d = sum(v for k, v in hourly.items() if k[:10] in last14)
    commits_28d = sum(v for k, v in hourly.items() if k[:10] in last28)
    commits_56d = sum(v for k, v in hourly.items() if k[:10] in last56)
    commits_90d = sum(v for k, v in hourly.items() if k[:10] in last90)
    commits_since_start = sum(hourly.values())
    peak_key, peak_count = "", 0
    for key in sorted(hourly):
        if hourly[key] > peak_count:
            peak_key, peak_count = key, hourly[key]
    return {
        "hourly_14d": hourly,
        "hourly_28d": hourly,
        "hourly_56d": hourly,
        "hourly_90d": hourly,
        "hours_72h": hours_72h,
        "daily_all": daily_all,
        "daily_56d": daily_all[-56:],
        "daily_90d": daily_90d,
        "peak_hour": {"hour": peak_key, "count": peak_count},
        "commits_72h": commits_72h,
        "commits_7d": commits_7d,
        "commits_14d": commits_14d,
        "commits_28d": commits_28d,
        "commits_56d": commits_56d,
        "commits_90d": commits_90d,
        "commits_since_start": commits_since_start,
        "days_since_start": len(days),
        "start_date": start.strftime("%Y-%m-%d"),
    }


def collect_commits(repo: Path) -> dict:
    # Note [Commit feed metadata]: one `git log` call fetches all 36 rows
    # with full metadata (no per-commit subprocesses). Records are split on
    # \x1e and fields on \x1f; bodies are stripped and capped at 1200 chars.
    recent: list[dict] = []
    raw = _run(
        ["git", "log", "-n", "36",
         "--format=%H%x1f%h%x1f%ad%x1f%an%x1f%s%x1f%b%x1e",
         "--date=format:%Y-%m-%d %H:%M"],
        cwd=repo, timeout=20,
    )
    if raw:
        for record in raw.split("\x1e"):
            parts = record.strip("\n").split("\x1f")
            if len(parts) != 6:
                continue
            full_sha, sha, when, author, subject, body = parts
            subject = subject.strip()
            recent.append({"sha": sha.strip(), "when": when.strip(),
                           "subject": subject,
                           "domain": infer_domain(subject),
                           "full_sha": full_sha.strip(),
                           "author": author.strip(),
                           "body": body.strip()[:1200]})
    day = _run(["git", "log", "--since=24 hours ago", "--oneline"],
               cwd=repo, timeout=20)
    head = _run(["git", "rev-parse", "--short=9", "HEAD"], cwd=repo, timeout=10)
    branch = _run(["git", "rev-parse", "--abbrev-ref", "HEAD"], cwd=repo, timeout=10)
    hourly_raw = _run(
        ["git", "log", "--since=2026-08-20T00:00:00", "--format=%ad",
         "--date=format:%Y-%m-%dT%H"],
        cwd=repo, timeout=20,
    )
    hourly_lines = hourly_raw.splitlines() if hourly_raw else []
    buckets = bucket_hourly_commits(hourly_lines)
    return {
        "recent": recent,
        "commits_24h": len(day.splitlines()) if day and day.strip() else 0,
        "head": (head or "").strip(),
        "branch": (branch or "").strip() or "master",
        "hourly_14d": buckets["hourly_14d"],
        "hourly_buckets": buckets["hourly_14d"],
        "hourly_56d": buckets["hourly_56d"],
        "hourly_90d": buckets["hourly_90d"],
        "hours_72h": buckets["hours_72h"],
        "daily_all": buckets["daily_all"],
        "daily_56d": buckets["daily_56d"],
        "daily_90d": buckets["daily_90d"],
        "peak_hour": buckets["peak_hour"],
        "commits_72h": buckets["commits_72h"],
        "commits_7d": buckets["commits_7d"],
        "commits_14d": buckets["commits_14d"],
        "commits_28d": buckets["commits_28d"],
        "commits_56d": buckets["commits_56d"],
        "commits_90d": buckets["commits_90d"],
        "commits_since_start": buckets["commits_since_start"],
        "days_since_start": buckets["days_since_start"],
        "start_date": buckets["start_date"],
    }


def infer_domain(subject: str) -> str:
    low = subject.lower()
    for domain, keys in _DOMAIN_RULES:
        if any(k in low for k in keys):
            return domain
    return "GEN"


_FLEET_TMP_WT_RE = re.compile(
    r"^/(?:private/)?tmp/(?:w\d+_(?:pool|worktrees)|fleet_[^/]+)/"
)


def _is_fleet_tmp_worktree(path_str: str) -> bool:
    """True for fleet_wave_runner pool/worktree directories under /tmp."""
    return bool(_FLEET_TMP_WT_RE.match(path_str))


def collect_worktrees(repo: Path) -> list[dict]:
    raw = _run(["git", "worktree", "list", "--porcelain"], cwd=repo, timeout=20)
    if not raw:
        return []
    entries: list[dict] = []
    cur: dict = {}
    for line in raw.splitlines():
        if line.startswith("worktree "):
            if cur:
                entries.append(cur)
            cur = {"path": line[len("worktree "):].strip(), "head": "",
                   "branch": "detached"}
        elif line.startswith("HEAD "):
            cur["head"] = line[len("HEAD "):].strip()[:9]
        elif line.startswith("branch "):
            cur["branch"] = line[len("branch "):].strip().replace(
                "refs/heads/", "")
        elif line == "" and cur:
            entries.append(cur)
            cur = {}
    if cur:
        entries.append(cur)
    common_raw = _run(["git", "rev-parse", "--git-common-dir"], cwd=repo, timeout=5)
    common_root = repo.resolve()
    if common_raw and common_raw.strip():
        cpath = Path(common_raw.strip())
        if not cpath.is_absolute():
            cpath = (repo / cpath).resolve()
        if cpath.name == ".git":
            common_root = cpath.parent.resolve()
    root_str = str(common_root)
    kept = []
    for e in entries:
        p_str = e["path"]
        if "/.muse/worktrees/" in p_str:
            continue
        is_fleet_tmp = _is_fleet_tmp_worktree(p_str)
        if p_str.startswith(("/tmp/", "/private/tmp/")) and not is_fleet_tmp:
            continue
        try:
            rp = str(Path(p_str).resolve())
        except OSError:
            continue
        if rp == root_str:
            continue
        if (rp.startswith(root_str + "/.worktrees/")
                or rp.startswith(root_str + "/.build/fleet/")
                or _is_fleet_tmp_worktree(rp)):
            kept.append(e)
    # Detect live muse/build CWDs via lsof + ps (bounded, best-effort).
    ps_full = _run(["ps", "-ax", "-o", "pid=,command="], timeout=10) or ""
    ps = ps_full
    muse_prompt_by_pid: dict[str, str] = {}
    for ln in ps_full.splitlines():
        parts = ln.strip().split(None, 1)
        if len(parts) == 2 and "muse" in parts[1] and "--prompt-file" in parts[1]:
            m = _PROMPT_FILE_RE.search(parts[1])
            if m:
                muse_prompt_by_pid[parts[0]] = Path(m.group(1)).stem
    lsof_cwds = _run(["lsof", "-a", "-d", "cwd", "-c", "muse", "-Fpn"], timeout=5) or ""
    active_cwd_task: dict[str, str] = {}
    cur_pid = ""
    for ln in lsof_cwds.splitlines():
        if ln.startswith("p"):
            cur_pid = ln[1:].strip()
        elif ln.startswith("n/"):
            cwd_p = ln[1:].strip()
            active_cwd_task[cwd_p] = muse_prompt_by_pid.get(cur_pid, "")
    now_ts = int(datetime.datetime.now(datetime.timezone.utc).timestamp())
    master_sha = (_run(["git", "rev-parse", "--short=9", "master"],
                       cwd=repo, timeout=5) or "").strip()
    rev_cache: dict[str, tuple[int | None, int | None, int | None]] = {}
    for e in kept:
        path = e["path"]
        try:
            rpath = str(Path(path).resolve())
        except OSError:
            rpath = path
        cwd_task = ""
        cwd_hit = False
        for c_path, task_name in active_cwd_task.items():
            if c_path == rpath or c_path.startswith(rpath + "/"):
                cwd_hit = True
                if task_name:
                    cwd_task = task_name
                break
        ps_hit = bool(
            path in ps and ("muse" in ps or "make" in ps or "ghc" in ps
                            or "cabal" in ps or "gradle" in ps))
        e["running"] = cwd_hit or ps_hit
        e["task"] = cwd_task
        e["isolated"] = e["branch"] in ("feat/dependent-haskell-slice1",)
        sha = e.get("head", "")
        if sha and master_sha and sha == master_sha:
            behind, ahead, commit_ts = 0, 0, now_ts
        elif sha:
            if sha not in rev_cache:
                cnt = _run(["git", "rev-list", "--left-right", "--count",
                            f"master...{sha}"], cwd=repo, timeout=4)
                b_val = a_val = ts_val = None
                if cnt and "..." not in cnt:
                    try:
                        sides = cnt.strip().split()
                        if len(sides) == 2:
                            b_val, a_val = int(sides[0]), int(sides[1])
                    except ValueError:
                        pass
                ts_raw = _run(["git", "show", "-s", "--format=%ct", sha],
                              cwd=repo, timeout=4)
                if ts_raw and ts_raw.strip().isdigit():
                    ts_val = int(ts_raw.strip())
                rev_cache[sha] = (b_val, a_val, ts_val)
            behind, ahead, commit_ts = rev_cache[sha]
        else:
            behind = ahead = commit_ts = None
        # Stale already-cherry-picked worktrees sit far behind master or >6h old;
        # do not present them as actively ready-to-merge AHEAD (+1).
        is_stale_ahead = bool(
            (ahead or 0) > 0
            and not e["running"]
            and not e["isolated"]
            and ((behind or 0) > 25 or (commit_ts is not None and now_ts - commit_ts > 21600))
        )
        e["stale"] = is_stale_ahead
        dirty = False
        if e["running"]:
            st = _run(["git", "status", "--porcelain", "-uno"],
                      cwd=Path(path), timeout=2)
            if st is not None:
                dirty = bool(st.strip())
        e["ahead"] = ahead
        e["behind"] = behind
        e["dirty"] = dirty
    kept.sort(key=lambda e: (
        0 if e.get("running") else (
            1 if ((e.get("ahead") or 0) > 0 and not e.get("stale")) else (
                2 if e.get("isolated") else (
                    3 if not e.get("stale") else 4))),
        e["path"],
    ))
    return kept


def collect_remotes(repo: Path, probe: bool,
                    cache_rel: Path = REMOTES_REL) -> dict:
    hosts = []
    cache_path = cache_rel if cache_rel.is_absolute() else repo / cache_rel
    cached = _load_json(cache_path)
    cache_map: dict = {}
    if isinstance(cached, dict) and isinstance(cached.get("hosts"), list):
        for h in cached["hosts"]:
            if isinstance(h, dict) and h.get("host"):
                cache_map[str(h["host"])] = h
    for host in REMOTE_HOSTS:
        entry = {"host": host, "state": "not probed", "detail": "",
                 "progress_pct": None, "eta": "",
                 "disk_used_pct": None, "disk_avail_gb": None,
                 "disk_total_gb": None, "disk_used_gb": None}
        if host in cache_map:
            entry.update({k: cache_map[host].get(k, entry.get(k))
                          for k in ("state", "detail", "progress_pct", "eta",
                                    "disk_used_pct", "disk_avail_gb",
                                    "disk_total_gb", "disk_used_gb")})
        if probe:
            probed = probe_remote(repo, host)
            if probed is not None:
                entry.update(probed)
        hosts.append(entry)
    result = {"hosts": hosts, "probed": bool(probe)}
    if probe:
        try:
            cache_path.parent.mkdir(parents=True, exist_ok=True)
            cache_path.write_text(
                json.dumps(result, indent=2, sort_keys=True) + "\n",
                encoding="utf-8",
            )
        except OSError:
            pass
    return result


# Note [Remote linux-9 fleet lanes (w254-12)]: the 16-lane
# ``x86_64-linux-9`` fleet is reconciled out-of-band by
# ``scripts/fleet_remote_reconcile.py status`` into
# ``/tmp/jvm-ghc-events/remote-fleet-linux9.json`` (atomic temp+rename).
# These readers ingest that snapshot read-only and fail closed to an empty
# lane list so a missing/stale/corrupt file never breaks the dashboard.
REMOTE_FLEET_LINUX9_HOST = "x86_64-linux-9"
REMOTE_FLEET_LINUX9_PATH = Path("/tmp/jvm-ghc-events/remote-fleet-linux9.json")
REMOTE_FLEET_MAX_LANES = 16
REMOTE_FLEET_STALE_AFTER_S = 600.0


def collect_remote_fleet_linux9(
    path: Path | None = None,
) -> dict:
    """Read the linux-9 remote-fleet snapshot (never raises).

    Returns ``{"host": ..., "lanes": [...], "updated_at": ...,
    "stale": bool}`` with at most ``REMOTE_FLEET_MAX_LANES`` sanitized
    lane dicts (``slot``, ``task``, ``branch``, ``elapsed_s``,
    ``state``). Missing/corrupt content yields zero lanes.
    """
    src = Path(path) if path is not None else REMOTE_FLEET_LINUX9_PATH
    empty: dict = {"host": REMOTE_FLEET_LINUX9_HOST, "lanes": [],
                   "updated_at": "", "stale": True}
    try:
        raw = src.read_text(encoding="utf-8")
    except OSError:
        return dict(empty)
    try:
        data = json.loads(raw)
    except (ValueError, TypeError):
        return dict(empty)
    if not isinstance(data, dict):
        return dict(empty)
    lanes_raw = data.get("lanes")
    if not isinstance(lanes_raw, list):
        lanes_raw = []
    lanes: list[dict] = []
    for entry in lanes_raw[:REMOTE_FLEET_MAX_LANES]:
        if not isinstance(entry, dict):
            continue
        try:
            slot = int(entry.get("slot", len(lanes)))
        except (TypeError, ValueError):
            continue
        if slot < 0 or slot >= REMOTE_FLEET_MAX_LANES:
            continue
        try:
            elapsed = float(entry.get("elapsed_s", 0.0))
        except (TypeError, ValueError):
            elapsed = 0.0
        lanes.append({
            "slot": slot,
            "task": str(entry.get("task", "") or "")[:160],
            "branch": str(entry.get("branch", "") or "")[:160],
            "elapsed_s": max(0.0, elapsed),
            "state": str(entry.get("state", "") or "")[:32],
        })
    lanes.sort(key=lambda lane: lane["slot"])
    try:
        updated_at = str(data.get("updated_at", "") or "")
    except Exception:
        updated_at = ""
    stale = True
    try:
        mtime = src.stat().st_mtime
        import time as _time
        stale = (_time.time() - mtime) > REMOTE_FLEET_STALE_AFTER_S
    except OSError:
        stale = True
    return {"host": REMOTE_FLEET_LINUX9_HOST, "lanes": lanes,
            "updated_at": updated_at, "stale": stale}


def render_remote_fleet_lanes(fleet: dict | None = None) -> str:
    """Render the linux-9 remote-fleet lane table (never raises)."""
    try:
        snap = fleet if isinstance(fleet, dict) else collect_remote_fleet_linux9()
        lanes = snap.get("lanes") if isinstance(snap, dict) else None
        lanes = lanes if isinstance(lanes, list) else []
        stale = bool(snap.get("stale", True)) if isinstance(snap, dict) else True
        host = str(snap.get("host", REMOTE_FLEET_LINUX9_HOST)
                   ) if isinstance(snap, dict) else REMOTE_FLEET_LINUX9_HOST
        rows = []
        for lane in lanes:
            if not isinstance(lane, dict):
                continue
            state = str(lane.get("state", "") or "")
            dot = {"active": "g", "idle": "s",
                   "offline": "r"}.get(state, "s")
            rows.append(
                "<tr>"
                f'<td class="mono">linux-9/slot-{int(lane.get("slot", 0))}</td>'
                f'<td class="mono">{_esc(lane.get("task", ""))}</td>'
                f'<td class="mono">{_esc(lane.get("branch", ""))}</td>'
                f'<td class="mono">{_esc(_fmt_queue_elapsed(lane.get("elapsed_s")))}</td>'
                f'<td><span class="pill slate"><span class="dot {dot}">'
                f"</span>{_esc(state or 'unknown')}</span></td></tr>")
        if not rows:
            body = ('<p class="k-sub">No active linux-9 fleet lanes reported '
                    '(run <span class="mono">fleet_remote_reconcile.py status</span>).</p>')
        else:
            body = (
                '<table><thead><tr><th>Lane</th><th>Task</th>'
                '<th>Branch</th><th>Elapsed</th><th>State</th></tr></thead>'
                f"<tbody>{''.join(rows)}</tbody></table>")
        badge = ("stale" if stale else "live")
        return (
            '<div id="remote-fleet-linux9-panel">'
            '<h3 class="block">Remote Fleet '
            f'<span class="mono host-badge" title="{_esc(host)}">'
            f'{_esc(host)}</span> '
            f'<span class="pill slate">{_esc(badge)} &middot; '
            f'{len(rows)}/{REMOTE_FLEET_MAX_LANES} lanes</span></h3>'
            f'<div data-remote-fleet="1">{body}</div></div>')
    except Exception:
        return ('<div id="remote-fleet-linux9-panel">'
                '<h3 class="block">Remote Fleet</h3>'
                '<p class="k-sub">Remote fleet status unavailable.</p></div>')


def _parse_disk_kb_line(line: str) -> dict | None:
    """Parse ``DISK_KB:<total_kb>:<used_kb>:<avail_kb>:<cap_pct>`` from ``df -Pk``.

    Returns ``{disk_total_gb, disk_used_gb, disk_avail_gb, disk_used_pct}``
    or ``None`` on malformed/non-positive input.
    """
    if not isinstance(line, str) or not line.startswith("DISK_KB:"):
        return None
    parts = line.split(":")
    if len(parts) < 5:
        return None
    try:
        total_kb = int(parts[1].strip())
        used_kb = int(parts[2].strip())
        avail_kb = int(parts[3].strip())
    except ValueError:
        return None
    if total_kb <= 0 or used_kb < 0 or avail_kb < 0:
        return None
    cap_raw = parts[4].strip().rstrip("%")
    try:
        used_pct = int(round(float(cap_raw)))
    except ValueError:
        denom = used_kb + avail_kb
        used_pct = int(round(100.0 * used_kb / denom)) if denom > 0 else 0
    used_pct = max(0, min(100, used_pct))
    kib_per_gib = 1024.0 * 1024.0
    return {
        "disk_total_gb": round(total_kb / kib_per_gib, 1),
        "disk_used_gb": round(used_kb / kib_per_gib, 1),
        "disk_avail_gb": round(avail_kb / kib_per_gib, 1),
        "disk_used_pct": used_pct,
    }


def probe_remote(repo: Path, host: str) -> dict | None:
    """Bounded read-only remote check; None when unreachable."""
    empty_disk = {"disk_used_pct": None, "disk_avail_gb": None,
                  "disk_total_gb": None, "disk_used_gb": None}
    ssh_script = repo / "scripts" / "remote_ssh.sh"
    if not ssh_script.exists():
        return {"host": host, "state": "offline", "detail": "remote_ssh.sh missing",
                "progress_pct": None, "eta": "", **empty_disk}
    # Important: remote login shell may be zsh (where unmatched globs exit 1)
    # and hosts without /private/tmp/pixel-runs (e.g. darwin-4) must still exit 0
    # so _run() does not misclassify an online host as offline.
    cmd = (
        "/bin/sh -c '"
        "echo HOST_UP; "
        "df -Pk /tmp 2>/dev/null | awk \"NR==2{printf \\\"DISK_KB:%s:%s:%s:%s\\\\n\\\",\\$2,\\$3,\\$4,\\$5}\"; "
        "uptime | sed \"s/.*load averages:/LOAD:/\"; "
        "ps auxww | grep -E \"[r]untests\\.py|[g]hc_testsuite_run|[r]un_canonical_multibackend|[r]un_stackage_matrix|[r]un_full_testsuite_matrix|[r]un_ab_reeval|[r]un_nofib|[r]un_native_vs_jvm|[r]un_flagship|[R]EMOTE_QUEUE_DONE|python3 -m [u]nittest|[c]abal (build|test)|[g]radlew\" | head -n 2; "
        "f=$(ls -t /private/tmp/pixel-runs/*/outcomes.jsonl 2>/dev/null | head -n 1); "
        "if [ -n \"$f\" ] && [ -f \"$f\" ]; then echo PIXEL_OUT:$f:$(wc -l < \"$f\"); fi; "
        "true'"
    )
    out = _run(["timeout", "15", str(ssh_script), host, cmd], cwd=repo, timeout=18)
    if out is None or "HOST_UP" not in out:
        return {"host": host, "state": "offline", "detail": "SSH unreachable (15s timeout)",
                "progress_pct": None, "eta": "", **empty_disk}
    job_lines = []
    px_detail = ""
    load_str = ""
    pct = None
    disk_info = dict(empty_disk)
    for raw_ln in out.splitlines():
        ln = raw_ln.strip()
        if not ln or ln == "HOST_UP":
            continue
        if ln.startswith("DISK_KB:"):
            parsed_disk = _parse_disk_kb_line(ln)
            if parsed_disk is not None:
                disk_info.update(parsed_disk)
            continue
        if ln.startswith("LOAD:"):
            load_str = ln[5:].strip()
            continue
        if ln.startswith("PIXEL_OUT:"):
            parts = ln.split(":")
            if len(parts) >= 3:
                facet = Path(parts[1]).parent.name
                try:
                    n = int(parts[2].strip())
                    pct = round(min(100.0, n * 100.0 / 10796.0), 1)
                    px_detail = f"{facet}: {n:,}/10,796 ({pct:.1f}%)"
                except ValueError:
                    pass
        else:
            short = ln.split("python3 ")[-1] if "python3 " in ln else ln
            job_lines.append(short[:120])
    if not job_lines:
        return {"host": host, "state": "idle", "detail": "reachable, queue idle",
                "progress_pct": None, "eta": "", **disk_info}
    detail = px_detail if ("run_full_testsuite_matrix" in " ".join(job_lines) and px_detail) else job_lines[0]
    return {"host": host, "state": "active", "detail": detail,
            "progress_pct": pct if "run_full_testsuite_matrix" in " ".join(job_lines) else None,
            "eta": "", **disk_info}


# ---------------------------------------------------------------------------
# Tracks: validation + live enrichment
# ---------------------------------------------------------------------------

def load_tracks(repo: Path, tracks_rel: Path = TRACKS_REL) -> list[dict]:
    path = tracks_rel if tracks_rel.is_absolute() else repo / tracks_rel
    data = _load_json(path)
    if not isinstance(data, dict) or not isinstance(data.get("tracks"), list):
        raise ValueError("project-tracks.json must hold {schema_version, tracks[]}")
    if data.get("schema_version") != SCHEMA_VERSION:
        raise ValueError("project-tracks.json schema_version must be 1")
    return data["tracks"]


def validate_tracks(tracks: list[dict]) -> list[str]:
    errors = []
    seen: set[str] = set()
    ids: set[str] = set()
    for t in tracks:
        if isinstance(t, dict) and isinstance(t.get("id"), str):
            ids.add(t["id"])
    depmap: dict[str, list[str]] = {}
    for i, t in enumerate(tracks):
        where = t.get("id", f"index {i}") if isinstance(t, dict) else f"index {i}"
        if not isinstance(t, dict):
            errors.append(f"{where}: track must be an object")
            continue
        for key in ("id", "title", "status", "engine_pct", "prod_pct",
                    "evidence", "blocker", "missing_to_100",
                    "depends_on", "short_title"):
            if key not in t:
                errors.append(f"{where}: missing {key}")
        tid = t.get("id")
        if tid in seen:
            errors.append(f"{tid}: duplicate track id")
        seen.add(tid)
        if t.get("status") not in STATUSES:
            errors.append(f"{where}: unknown status {t.get('status')!r}")
        for key in ("engine_pct", "prod_pct"):
            v = t.get(key)
            if not isinstance(v, (int, float)) or isinstance(v, bool) \
                    or not (0 <= v <= 100):
                errors.append(f"{where}: {key} {v!r} not in 0..100")
        missing = t.get("missing_to_100", [])
        if not isinstance(missing, list):
            errors.append(f"{where}: missing_to_100 must be a list")
            continue
        for m in missing:
            if not isinstance(m, dict):
                errors.append(f"{where}: missing_to_100 entry must be an object")
                continue
            if m.get("state") not in STATES:
                errors.append(f"{where}: unknown slice state {m.get('state')!r}")
            for key in ("id", "title", "state"):
                if key not in m:
                    errors.append(f"{where}: slice missing {key}")
        st = t.get("short_title")
        if st is not None and (not isinstance(st, str) or not st.strip()
                               or len(st) > 28):
            errors.append(f"{where}: short_title must be 1..28 chars")
        deps = t.get("depends_on")
        if deps is None:
            deps = []
        if not isinstance(deps, list) or any(not isinstance(d, str) for d in deps):
            errors.append(f"{where}: depends_on must be a list of track ids")
            deps = []
        for d in deps:
            if d == tid:
                errors.append(f"{where}: depends_on self-dependency {d!r}")
            elif d not in ids:
                errors.append(f"{where}: depends_on dangling track id {d!r}")
        if isinstance(tid, str):
            depmap[tid] = [d for d in deps if isinstance(d, str)]
    # Acyclicity: fail closed on any depends_on cycle.
    visiting: set[str] = set()
    visited: set[str] = set()
    def _visit(node: str, stack: list[str]) -> None:
        if node in visited or node not in depmap:
            return
        if node in visiting:
            errors.append("depends_on cycle: " + " -> ".join(stack + [node]))
            return
        visiting.add(node)
        for dep in depmap.get(node, []):
            _visit(dep, stack + [node])
        visiting.discard(node)
        visited.add(node)
    for tid in sorted(depmap):
        _visit(tid, [])
    return errors


def enrich_tracks(tracks: list[dict], ctx: dict) -> list[dict]:
    enriched = []
    for t in tracks:
        t = dict(t)
        if t.get("compute") == "island-retirement":
            pct = round(ctx["islands"]["retired_pct"], 1)
            t["engine_pct"] = pct
            t["prod_pct"] = pct
            t["evidence"] = (
                f"{PEAK_NATIVE_HS} -> {ctx['islands']['current']} dirs "
                f"({pct:.1f}% retired toward GHC.* hierarchy)")
        if t["id"] == "jvm-performance" and ctx["perf"]["warm_geomean"]:
            p = ctx["perf"]
            t["evidence"] = (
                f"{p['warm_geomean']:.2f}x warm {p['paired_cells']}/"
                f"{p['paired_cells']} Temurin ({p['lt1']}/{p['paired_cells']} "
                f"<1.0x, {p['lt2']}/{p['paired_cells']} <2.0x)")
            if p.get("nofib_geomean"):
                t["evidence"] += f" - NoFib {p['nofib_geomean']:.2f}x"
        if t["id"] == "testsuite-pixel" and ctx["pixel"]["stock_pass"]:
            px = ctx["pixel"]
            t["evidence"] = (
                f"{px['jvm_pass']:,}/{px['stock_pass']:,} stock "
                f"({px['parity_pct']:.1f}%)")
        enriched.append(t)
    return enriched


# ---------------------------------------------------------------------------
# Dependency graph: layers, live working-now linkage, layered SVG, mermaid
# ---------------------------------------------------------------------------

DEP_COL_HEADERS = (
    "L0 \u00b7 FOUNDATION (DONE)",
    "L1 \u00b7 COMPILER CORE",
    "L2 \u00b7 RUNTIME & QUALIFICATION",
    "L3 \u00b7 ECOSYSTEM & FLAGSHIP APPS",
    "L4 \u00b7 RELEASE & DISTRIBUTION",
)
DEP_NODE_W = 250
DEP_NODE_H = 56
DEP_GAP_V = 14
DEP_GAP_H = 70
DEP_TOP = 50
DEP_MARGIN_X = 55
DEP_TOTAL_W = 1640

# Ordered specific-first keyword rules mapping live branch/task text to tracks.
_WORKING_RULES: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("ghcd-daemon", ("ghcd", "greencst", "green-cst", "sidecar", "dapruntime",
                      "dap-runtime", "shadoweval", "--lsp", "--dap", "--mcp")),
    ("ccs-profiling", ("ccs", "costcentre", "cost-centre", "costcenter",
                        "thunkupdate", "prof-way", "profway", "ccs-frontend",
                        "ccs_cli", "ccs-cli")),
    ("pure-th", ("pureth", "pure-th", "iserv", "spliceth", "zero-iserv")),
    ("zero-io-pkg-cas", ("pkg-cas", "pkgcas", "zero-io", "zeroio", "wo_p1",
                          "wo-p1", "p1-cutover", "unlit", "hs-cpp", "hscpp",
                          "dynamic-too", "legacy-hi", "projector")),
    ("cas-declscc", ("declscc", "decl-scc", "coresem", "core-sem", "mstscc",
                      "mstghasher", "h_sem")),
    ("mstg-multibackend", ("multibackend", "multi-backend", "canon-mb",
                            "canon_mb", "wasmgc", "wasm-gc", "llvm", "s390x",
                            "mach-o", "direct-image", "naked-native", "dotnet",
                            "boot.dll", "clr-phase")),
    ("testsuite-pixel", ("pixel", "testsuite", "runtests", "run_upstream",
                          "optasm", "opt-facet", "o2-facet", "graal")),
    ("flagship-apps", ("flagship", "cardano", "simplex", "cabal-install",
                        "ghcup", "pandoc", "shellcheck", "eco-cardano",
                        "eco_cabal", "eco-cardano")),
    ("stackage-conformance", ("stackage", "wave5", "wave-5", "topological",
                               "package-plan", "c-ffi", "cborg", "sqlite")),
    ("jvm-performance", ("jvm-perf", "jvm_perf", "perf-", "perf_", "bench",
                          "bignum", "unwind", "jstgopt", "c2-budget",
                          "c2_budget", "codegen", "hotmethod", "outliner",
                          "geomean", "nofib", "tier-5", "tier5", "mvar",
                          "unsafe-downcall")),
    ("qual-consolidation", ("flag-sprawl", "flagsprawl", "sprawl", "island",
                             "qual-", "qual_", "fold", "unified-ghc",
                             "notes-linter", "flag_sprawl")),
    ("dependent-haskell", ("dependent-haskell", "dependent_haskell")),
)


def match_worktree_track(text: str) -> str | None:
    low = (text or "").lower()
    for tid, keys in _WORKING_RULES:
        if any(k in low for k in keys):
            return tid
    return None


def dep_layers(tracks: list[dict]) -> dict[str, int]:
    depmap = {t["id"]: list(t.get("depends_on") or [])
              for t in tracks if isinstance(t, dict) and t.get("id")}
    memo: dict[str, int] = {}

    def _depth(node: str, stack: tuple[str, ...] = ()) -> int:
        if node in memo:
            return memo[node]
        if node in stack or node not in depmap:
            return 0
        best = 0
        for dep in depmap[node]:
            best = max(best, _depth(dep, stack + (node,)))
        memo[node] = best + (1 if depmap[node] else 0)
        if not depmap[node]:
            memo[node] = 0
        return memo[node]

    for tid in depmap:
        _depth(tid)
    return memo


def dep_column(layer: int) -> int:
    return min(max(int(layer), 0), len(DEP_COL_HEADERS) - 1)


# Note [Sugiyama DAG crossing minimization]: the Track DAG and Remaining
# Work DAG are layered graphs (one column per layer) drawn with straight
# edges. Two edges visibly cross inside a layer gap exactly when their
# endpoint orders invert there, so before layout we run a small
# deterministic Sugiyama pass: 6 alternating forward/backward barycenter
# sweeps (orphan nodes sink to the bottom so they never split connected
# chains) followed by adjacent-transpose hill climbing on the exact
# crossing count. Tie-breaking is a fixed caller-supplied rank (track
# priority P0 < P1 < P2 with DONE before ACTIVE; slice resource class)
# with node id as the final key, so repeated renders are byte-identical.
def count_layer_crossings(layers, edges) -> int:
    """Exact straight-line edge-crossing count for a layered ordering.

    ``layers`` is a sequence of layers, each an ordered list of node ids
    (top to bottom). ``edges`` is an iterable of ``(src, dst)`` pairs.
    Adjacent-layer edges cross when their endpoint orders invert; edges
    spanning several layers are projected by normalized vertical order
    (linear interpolation between endpoint positions) and each layer gap
    they cross in is counted. Self-loops, dangling endpoints, same-layer
    edges, and malformed entries are ignored (fail closed).
    """
    ordered = [list(layer) for layer in (layers or [])]
    pos: dict = {}
    norm: dict = {}
    for li, layer in enumerate(ordered):
        denom = len(layer) - 1 if len(layer) > 1 else 1
        for oi, nid in enumerate(layer):
            if nid not in pos:
                pos[nid] = (li, oi)
                norm[nid] = oi / denom

    def _yat(a, b, la, lb, at):
        na, nb = norm[a], norm[b]
        if lb == la:
            return na
        return na + (nb - na) * ((at - la) / (lb - la))

    pairs = []
    for entry in edges or []:
        try:
            src, dst = entry
        except (TypeError, ValueError):
            continue
        if src == dst or src not in pos or dst not in pos:
            continue
        pairs.append((src, dst))
    total = 0
    for i in range(len(pairs)):
        a1, b1 = pairs[i]
        la1, lb1 = pos[a1][0], pos[b1][0]
        if la1 == lb1:
            continue
        lo1, hi1 = (la1, lb1) if la1 < lb1 else (lb1, la1)
        for j in range(i + 1, len(pairs)):
            a2, b2 = pairs[j]
            la2, lb2 = pos[a2][0], pos[b2][0]
            if la2 == lb2:
                continue
            lo2, hi2 = (la2, lb2) if la2 < lb2 else (lb2, la2)
            glo, ghi = max(lo1, lo2), min(hi1, hi2)
            for gap in range(glo, ghi):
                if ((_yat(a1, b1, la1, lb1, gap)
                        - _yat(a2, b2, la2, lb2, gap))
                        * (_yat(a1, b1, la1, lb1, gap + 1)
                           - _yat(a2, b2, la2, lb2, gap + 1)) < 0):
                    total += 1
    return total


def minimize_dag_crossings(layers, edges, tiebreak=None):
    """Reorder layered node ids to reduce edge crossings (Sugiyama).

    Runs 6 alternating forward (L0 -> L1 -> ...) and backward sweeps
    ordering each layer by the barycenter (mean normalized position) of
    its connected neighbors in the adjacent layer, then up to 4
    adjacent-transpose passes that commit any strictly improving swap.
    ``tiebreak`` maps node id to a rank tuple used before the final
    node-id key. Inputs are never mutated; every input node appears
    exactly once in the returned layers, even for empty, singleton, or
    disconnected graphs.
    """
    cur = [list(layer) for layer in (layers or [])]
    ranks = tiebreak or {}
    members = set()
    for layer in cur:
        members.update(layer)
    adj: dict = {nid: set() for nid in members}
    for entry in edges or []:
        try:
            src, dst = entry
        except (TypeError, ValueError):
            continue
        if src == dst or src not in adj or dst not in adj:
            continue
        adj[src].add(dst)
        adj[dst].add(src)
    for sweep in range(6):
        forward = (sweep % 2 == 0)
        order = range(1, len(cur)) if forward else range(len(cur) - 2, -1, -1)
        for k in order:
            ref = cur[k - 1] if forward else cur[k + 1]
            denom = len(ref) - 1 if len(ref) > 1 else 1
            refpos = {nid: oi / denom for oi, nid in enumerate(ref)}
            scored = []
            for nid in cur[k]:
                vals = [refpos[u] for u in adj.get(nid, ()) if u in refpos]
                if vals:
                    scored.append((0, sum(vals) / len(vals),
                                  ranks.get(nid, ()), str(nid), nid))
                else:
                    scored.append((1, 0.0, ranks.get(nid, ()),
                                  str(nid), nid))
            scored.sort(key=lambda t: (t[0], t[1], t[2], t[3]))
            cur[k] = [t[4] for t in scored]
    for _ in range(4):
        improved = False
        for k in range(len(cur)):
            i = 0
            while i + 1 < len(cur[k]):
                before = count_layer_crossings(cur, edges)
                cur[k][i], cur[k][i + 1] = cur[k][i + 1], cur[k][i]
                if count_layer_crossings(cur, edges) < before:
                    improved = True
                    i += 2
                else:
                    cur[k][i], cur[k][i + 1] = cur[k][i + 1], cur[k][i]
                    i += 1
        if not improved:
            break
    return cur


def _dep_port_offset(idx: int, degree: int) -> float:
    """Vertical port offset spreading parallel edges from one hub node."""
    if degree <= 1:
        return 0.0
    return max(-12.0, min(12.0, 4.0 * (idx - (degree - 1) / 2.0)))


def dep_closure(depmap: dict[str, list[str]]) -> tuple[dict[str, set[str]],
                                                       dict[str, set[str]]]:
    up: dict[str, set[str]] = {k: set() for k in depmap}
    for tid, deps in depmap.items():
        seen: set[str] = set()
        stack = list(deps)
        while stack:
            cur = stack.pop()
            if cur in seen or cur not in depmap:
                continue
            seen.add(cur)
            stack.extend(depmap.get(cur, []))
        up[tid] = seen
    down: dict[str, set[str]] = {k: set() for k in depmap}
    for tid, ups in up.items():
        for a in ups:
            down[a].add(tid)
    return up, down


def live_working_map(ctx: dict) -> dict[str, list[str]]:
    out: dict[str, list[str]] = {}
    for w in ctx.get("worktrees", []) or []:
        if not isinstance(w, dict) or not w.get("running"):
            continue
        blob = f"{w.get('branch', '')} {w.get('task', '')} {w.get('path', '')}"
        tid = match_worktree_track(blob)
        if tid is None:
            continue
        label = Path(str(w.get("path", ""))).name or str(w.get("branch", ""))
        task = str(w.get("task", "") or "").strip()
        out.setdefault(tid, []).append(f"{label}: {task or w.get('branch', '')}")
    for h in (ctx.get("remotes", {}) or {}).get("hosts", []) or []:
        if not isinstance(h, dict) or h.get("state") != "active":
            continue
        detail = f"{h.get('host', '')} {h.get('detail', '')}"
        tid = match_worktree_track(detail)
        if tid is None:
            host = str(h.get("host", ""))
            if "darwin-3" in host:
                tid = "testsuite-pixel"
            elif "darwin-4" in host:
                tid = "jvm-performance"
        if tid is None:
            continue
        out.setdefault(tid, []).append(
            f"{h.get('host', '')}: {h.get('detail', '')}".strip())
    for tid in out:
        out[tid] = sorted(set(out[tid]))
    return out


def dep_working_ids(tracks: list[dict], live: dict[str, list[str]]) -> set[str]:
    working = set(live)
    for t in tracks:
        if not isinstance(t, dict):
            continue
        for m in t.get("missing_to_100", []) or []:
            if isinstance(m, dict) and m.get("state") == "IN_FLIGHT":
                working.add(t["id"])
                break
    return working


def dep_node_kind(t: dict, working: set[str]) -> str:
    status = t.get("status")
    if status == "DONE":
        return "done"
    if status == "ISOLATED":
        return "isolated"
    if t.get("id") in working:
        return "working"
    if status == "PROD CUTOVER":
        return "prod"
    states = [m.get("state") for m in t.get("missing_to_100", []) or []
              if isinstance(m, dict)]
    if "READY_PARALLEL" in states:
        return "ready"
    if "DEP_GATED" in states:
        return "gated"
    return "ready"


_DEP_KIND_ACCENT = {
    "done": "var(--accent-complete)",
    "working": "var(--accent-active)",
    "prod": "var(--accent-prod)",
    "ready": "var(--accent-prod)",
    "gated": "var(--text-muted)",
    "isolated": "var(--accent-isolated)",
}


def _trunc(text: object, limit: int = 28) -> str:
    s = str(text or "")
    return s if len(s) <= limit else s[: max(0, limit - 1)].rstrip() + "\u2026"


def _track_pills(t: dict) -> tuple[tuple[str, str, str, str, str], ...]:
    pri = t.get("priority")
    if pri not in PRIORITIES:
        return ()
    cls = PRIORITY_PILL_CLS[pri]
    return ((pri,
             f"var(--pill-{cls}-bg)", f"var(--pill-{cls}-fg)",
             f"var(--pill-{cls}-bd)", PRIORITY_TIPS[pri]),)


def _slice_pills(m: dict) -> tuple[tuple[str, str, str, str, str], ...]:
    rc = m.get("resource_class")
    if rc not in RESOURCE_CLASSES:
        return ()
    est = m.get("est_min")
    est_ok = (isinstance(est, int) and not isinstance(est, bool) and est > 0)
    label = f"{rc} · {est}m" if est_ok else str(rc)
    tip = f"Resource class {rc} · {RESOURCE_SPECS[rc]}"
    if est_ok:
        tip += f" · ~{est} min"
    return ((label, "var(--pill-slate-bg)", "var(--pill-slate-fg)",
             "var(--pill-slate-bd)", tip),)


def _dep_node_svg(x: int, y: int, nid: str, title: str, meta: str,
                  badge: str, kind: str, tip: str,
                  up: set[str], down: set[str],
                  pills: tuple[tuple[str, str, str, str, str], ...] = ()
                  ) -> str:
    w, h = DEP_NODE_W, DEP_NODE_H
    accent = _DEP_KIND_ACCENT.get(kind, "var(--border-strong)")
    dashed = ' stroke-dasharray="4 3"' if kind in ("gated", "isolated") else ""
    halo = ""
    pill = ""
    if kind == "working":
        halo = (f'<rect x="{x - 2}" y="{y - 2}" width="{w + 4}" height="{h + 4}"'
                ' rx="9" ry="9" fill="none" stroke="var(--accent-active)"'
                ' stroke-width="2"/>')
        pill = (
            f'<g><rect x="{x + w - 104}" y="{y + 4}" width="98" height="15"'
            ' rx="7.5" ry="7.5" fill="var(--pill-amber-bg)"'
            ' stroke="var(--pill-amber-bd)" stroke-width="1"/>'
            f'<circle cx="{x + w - 94}" cy="{y + 11.5}" r="3"'
            ' fill="var(--accent-active)"/>'
            f'<text x="{x + w - 87}" y="{y + 15.5}" font-size="8.5"'
            ' font-weight="700" fill="var(--pill-amber-fg)"'
            ' letter-spacing="0.04em">WORKING NOW</text></g>')
    pills_svg, pills_w = _node_pills_svg(x + 12, y + 27, pills)
    meta_x = x + 12 + (pills_w + 6 if pills else 0)
    return (
        f'<g class="dnode kind-{kind}" data-id="{_esc(nid)}"'
        f' data-up="{_esc(" ".join(sorted(up)))}"'
        f' data-down="{_esc(" ".join(sorted(down)))}" tabindex="0" role="button"'
        f' aria-label="{_esc(tip)}"><title>{_esc(tip)}</title>{halo}'
        f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="7" ry="7"'
        f' fill="var(--bg-surface)" stroke="var(--border-strong)"'
        f' stroke-width="1"{dashed}/>'
        f'<rect x="{x + 1}" y="{y + 1}" width="3" height="{h - 2}" rx="1.5"'
        f' ry="1.5" fill="{accent}" stroke="none"/>'
        f'<text x="{x + 12}" y="{y + 21}" font-size="12" font-weight="700"'
        f' fill="var(--text-primary)">{_esc(_trunc(title))}</text>'
        f'{pills_svg}'
        f'<text x="{meta_x}" y="{y + 40}" font-size="10.5"'
        ' font-family="ui-monospace,SFMono-Regular,Menlo,monospace"'
        f' fill="var(--text-secondary)" style="font-variant-numeric:tabular-nums">'
        f'{_esc(meta)}</text>'
        f'<text x="{x + w - 8}" y="{y + 40}" font-size="9" font-weight="700"'
        ' text-anchor="end"'
        f' fill="var(--text-secondary)">{_esc(badge)}</text>{pill}</g>')


def render_dep_tracks_svg(ctx: dict) -> str:
    tracks = [t for t in ctx["tracks"] if t.get("status") != "ISOLATED"]
    layers = dep_layers(ctx["tracks"])
    ncols = len(DEP_COL_HEADERS)
    cols: dict[int, list[dict]] = {ci: [] for ci in range(ncols)}
    for t in tracks:
        cols[dep_column(layers.get(t["id"], 0))].append(t)
    live = live_working_map(ctx)
    working = dep_working_ids(ctx["tracks"], live)
    by_id = {t["id"]: t for t in ctx["tracks"]}
    depmap = {t["id"]: [d for d in (t.get("depends_on") or [])
                        if d in by_id and by_id[d].get("status") != "ISOLATED"]
              for t in tracks}
    up, down = dep_closure(depmap)
    # See Note [Sugiyama DAG crossing minimization].
    _rank = {}
    for t in tracks:
        _pri = {"P0": 0, "P1": 1, "P2": 2}.get(t.get("priority"), 3)
        _stat = {"DONE": 0, "ACTIVE": 1, "PROD CUTOVER": 2,
                 "QUALIFYING": 3, "UNSTARTED": 4, "ISOLATED": 5}.get(t.get("status"), 6)
        _rank[t["id"]] = (_stat, _pri)
    _edges = [(d, tid) for tid in sorted(depmap) for d in sorted(depmap[tid])]
    _ordered = minimize_dag_crossings(
        [[t["id"] for t in cols[ci]] for ci in range(ncols)], _edges, _rank)
    for ci in range(ncols):
        cols[ci] = [by_id[nid] for nid in _ordered[ci] if nid in by_id]
    _outs: dict[str, list[str]] = {tid: [] for tid in depmap}
    _ins: dict[str, list[str]] = {tid: [] for tid in depmap}
    for _frm, _to in _edges:
        if _frm in _outs and _to in _ins:
            _outs[_frm].append(_to)
            _ins[_to].append(_frm)
    _sy_off = {(f, t): _dep_port_offset(i, len(_outs[f]))
               for f in _outs for i, t in enumerate(_outs[f])}
    _ty_off = {(f, t): _dep_port_offset(i, len(_ins[t]))
               for t in _ins for i, f in enumerate(_ins[t])}
    pos: dict[str, tuple[int, int]] = {}
    for ci in range(ncols):
        for row, t in enumerate(cols[ci]):
            pos[t["id"]] = (DEP_MARGIN_X + ci * (DEP_NODE_W + DEP_GAP_H),
                             DEP_TOP + row * (DEP_NODE_H + DEP_GAP_V))
    max_rows = max(1, max(len(v) for v in cols.values()))
    main_bottom = DEP_TOP + max_rows * (DEP_NODE_H + DEP_GAP_V) + 10
    iso = [t for t in ctx["tracks"] if t.get("status") == "ISOLATED"]
    iso_y = main_bottom + 40
    dyn_h = iso_y + (DEP_NODE_H + 64) + 20 if iso else main_bottom + 10
    parts = [
        f'<svg id="dag-tracks" viewBox="0 0 {DEP_TOTAL_W} {dyn_h}"'
        ' style="width:100%;height:auto" role="img"'
        ' aria-label="Track dependency graph">',
        "<defs>"
        '<marker id="dep-arrow" viewBox="0 0 6 6" refX="5" refY="3"'
        ' markerWidth="6" markerHeight="6" orient="auto-start-reverse">'
        '<path d="M0,0 L6,3 L0,6 z" fill="#94a3b8" stroke="none"/></marker>'
        '<marker id="dep-arrow-active" viewBox="0 0 6 6" refX="5" refY="3"'
        ' markerWidth="6" markerHeight="6" orient="auto-start-reverse">'
        '<path d="M0,0 L6,3 L0,6 z" fill="#d97706" stroke="none"/></marker>'
        "</defs>",
    ]
    for ci, header in enumerate(DEP_COL_HEADERS):
        parts.append(
            f'<text x="{DEP_MARGIN_X + ci * (DEP_NODE_W + DEP_GAP_H)}" y="22"'
            ' font-size="11" font-weight="600" fill="var(--text-muted)"'
            ' letter-spacing="0.05em">'
            f'{_esc(header)} ({len(cols[ci])})</text>')
    for (frm, to) in sorted((d, t["id"]) for t in tracks
                            for d in depmap.get(t["id"], [])):
        if frm not in pos or to not in pos:
            continue
        x1, y1 = pos[frm]
        x2, y2 = pos[to]
        sx = x1 + DEP_NODE_W
        sy = y1 + DEP_NODE_H / 2 + _sy_off.get((frm, to), 0.0)
        tx, ty = x2, y2 + DEP_NODE_H / 2 + _ty_off.get((frm, to), 0.0)
        mx = (sx + tx) / 2
        active = to in working
        parts.append(
            f'<path class="edge{" to-active" if active else ""}"'
            f' data-from="{_esc(frm)}" data-to="{_esc(to)}"'
            f' d="M {sx:.1f},{sy:.1f} C {mx:.1f},{sy:.1f} {mx:.1f},{ty:.1f}'
            f' {tx:.1f},{ty:.1f}" fill="none"'
            f' stroke="{"var(--accent-active)" if active else "var(--border-strong)"}"'
            ' stroke-width="1.3" opacity="0.42"'
            f' marker-end="url(#{ "dep-arrow-active" if active else "dep-arrow"})"/>')
    for t in tracks:
        tid = t["id"]
        x, y = pos[tid]
        kind = dep_node_kind(t, working)
        n_in = sum(1 for m in t.get("missing_to_100", []) or []
                   if isinstance(m, dict) and m.get("state") == "IN_FLIGHT")
        n_ready = sum(1 for m in t.get("missing_to_100", []) or []
                      if isinstance(m, dict) and m.get("state") == "READY_PARALLEL")
        if kind == "done":
            meta, badge = "DONE 100%", "DONE"
        else:
            meta = (f"Eng {float(t.get('engine_pct', 0)):.0f}% \u00b7 "
                    f"Prod {float(t.get('prod_pct', 0)):.0f}%")
            badge = (f"{n_in} IN_FLIGHT" if n_in else
                     (f"{n_ready} READY" if n_ready else "GATED"))
        labels = live.get(tid, [])
        tip = f"{t.get('title', tid)} - {meta} - {badge}"
        if t.get("priority") in PRIORITIES:
            tip += f" - {PRIORITY_TIPS[t['priority']]}"
        if labels:
            tip += " - live: " + "; ".join(labels)
        parts.append(_dep_node_svg(
            x, y, tid, t.get("short_title") or t.get("title", tid),
            meta, badge, kind, tip, up.get(tid, set()), down.get(tid, set()),
            _track_pills(t)))
    if iso:
        bx, bw = DEP_TOTAL_W - DEP_MARGIN_X - 330, 330
        bh = DEP_NODE_H + 64
        parts.append(
            f'<rect x="{bx}" y="{iso_y}" width="{bw}" height="{bh}" rx="8"'
            ' ry="8" fill="none" stroke="var(--accent-isolated)"'
            ' stroke-width="1" stroke-dasharray="6 4"/>')
        parts.append(
            f'<text x="{bx + 16}" y="{iso_y + 20}" font-size="11"'
            ' font-weight="600" fill="var(--text-muted)"'
            ' letter-spacing="0.05em">ISOLATED ADD-ON (NO MASTER MERGE)'
            f" ({len(iso)})</text>")
        for k, t in enumerate(iso):
            x = bx + (bw - DEP_NODE_W) // 2
            y = iso_y + 30 + k * (DEP_NODE_H + DEP_GAP_V)
            tip = f"{t.get('title', t['id'])} - isolated add-on branch"
            parts.append(_dep_node_svg(
                x, y, t["id"], t.get("short_title") or t.get("title", t["id"]),
                f"Eng {float(t.get('engine_pct', 0)):.0f}% \u00b7 "
                f"Prod {float(t.get('prod_pct', 0)):.0f}%", "ISOLATED",
                "isolated", tip, set(), set()))
    parts.append("</svg>")
    return "".join(parts)


def render_dep_slices_svg(ctx: dict) -> str:
    slices: list[dict] = []
    for t in ctx["tracks"]:
        if t.get("status") == "ISOLATED":
            continue
        for m in t.get("missing_to_100", []) or []:
            if isinstance(m, dict):
                slices.append({"track": t["id"], **m})
    by_id = {s["id"]: s for s in slices if s.get("id")}
    live = live_working_map(ctx)
    working_tracks = dep_working_ids(ctx["tracks"], live)
    state_col = {"READY_PARALLEL": 0, "IN_FLIGHT": 1, "DEP_GATED": 2}
    headers = ("S0 \u00b7 READY_PARALLEL (RUN NOW)", "S1 \u00b7 IN_FLIGHT (WORKING)",
               "S2 \u00b7 DEP_GATED (WAITING)")
    cols: dict[int, list[dict]] = {0: [], 1: [], 2: []}
    for s in sorted(slices, key=lambda s: (str(s.get("state", "")),
                                            str(s.get("track", "")),
                                            str(s.get("id", "")))):
        cols[state_col.get(s.get("state"), 2)].append(s)
    total_w = DEP_TOTAL_W
    margin = (total_w - (3 * DEP_NODE_W + 2 * DEP_GAP_H)) // 2
    max_rows = max(1, max(len(v) for v in cols.values()))
    dyn_h = DEP_TOP + max_rows * (DEP_NODE_H + DEP_GAP_V) + 16
    depmap: dict[str, list[str]] = {}
    for s in slices:
        dep = s.get("dep", "none")
        depmap[s["id"]] = [dep] if isinstance(dep, str) and dep in by_id else []
    up, down = dep_closure(depmap)
    # See Note [Sugiyama DAG crossing minimization].
    _rc_rank = {"L": 0, "M": 1, "H": 2, "X": 3}
    _sliced = minimize_dag_crossings(
        [[s["id"] for s in cols[ci]] for ci in range(3)],
        [(d, sid) for sid in sorted(depmap) for d in sorted(depmap[sid])],
        {sid: (_rc_rank.get(by_id[sid].get("resource_class"), 4),)
         for sid in depmap if sid in by_id})
    for ci in range(3):
        cols[ci] = [by_id[nid] for nid in _sliced[ci] if nid in by_id]
    _souts: dict[str, list[str]] = {sid: [] for sid in depmap}
    _sins: dict[str, list[str]] = {sid: [] for sid in depmap}
    for sid in sorted(depmap):
        for dep in sorted(depmap[sid]):
            if dep in _souts:
                _souts[dep].append(sid)
                _sins[sid].append(dep)
    _ssy = {(f, t): _dep_port_offset(i, len(_souts[f]))
            for f in _souts for i, t in enumerate(_souts[f])}
    _sty = {(f, t): _dep_port_offset(i, len(_sins[t]))
            for t in _sins for i, f in enumerate(_sins[t])}
    pos: dict[str, tuple[int, int]] = {}
    for ci in range(3):
        for row, s in enumerate(cols[ci]):
            pos[s["id"]] = (margin + ci * (DEP_NODE_W + DEP_GAP_H),
                             DEP_TOP + row * (DEP_NODE_H + DEP_GAP_V))
    parts = [
        f'<svg id="dag-slices" viewBox="0 0 {total_w} {dyn_h}"'
        ' style="width:100%;height:auto;display:none" role="img"'
        ' aria-label="Remaining slices dependency graph">',
        "<defs>"
        '<marker id="slice-arrow" viewBox="0 0 6 6" refX="5" refY="3"'
        ' markerWidth="6" markerHeight="6" orient="auto-start-reverse">'
        '<path d="M0,0 L6,3 L0,6 z" fill="#94a3b8" stroke="none"/></marker>'
        '<marker id="slice-arrow-active" viewBox="0 0 6 6" refX="5" refY="3"'
        ' markerWidth="6" markerHeight="6" orient="auto-start-reverse">'
        '<path d="M0,0 L6,3 L0,6 z" fill="#d97706" stroke="none"/></marker>'
        "</defs>",
    ]
    for ci, header in enumerate(headers):
        parts.append(
            f'<text x="{margin + ci * (DEP_NODE_W + DEP_GAP_H)}" y="22"'
            ' font-size="11" font-weight="600" fill="var(--text-muted)"'
            f' letter-spacing="0.05em">{_esc(header)} ({len(cols[ci])})</text>')
    for s in slices:
        for dep in depmap.get(s["id"], []):
            if dep not in pos or s["id"] not in pos:
                continue
            x1, y1 = pos[dep]
            x2, y2 = pos[s["id"]]
            sx = x1 + DEP_NODE_W
            sy = y1 + DEP_NODE_H / 2 + _ssy.get((dep, s["id"]), 0.0)
            tx, ty = x2, y2 + DEP_NODE_H / 2 + _sty.get((dep, s["id"]), 0.0)
            mx = (sx + tx) / 2
            active = s.get("state") == "IN_FLIGHT"
            parts.append(
                f'<path class="edge{" to-active" if active else ""}"'
                f' data-from="{_esc(dep)}" data-to="{_esc(s["id"])}"'
                f' d="M {sx:.1f},{sy:.1f} C {mx:.1f},{sy:.1f} {mx:.1f},{ty:.1f}'
                f' {tx:.1f},{ty:.1f}" fill="none"'
                ' stroke="var(--accent-active)"' if active else
                f'<path class="edge" data-from="{_esc(dep)}"'
                f' data-to="{_esc(s["id"])}"'
                f' d="M {sx:.1f},{sy:.1f} C {mx:.1f},{sy:.1f} {mx:.1f},{ty:.1f}'
                f' {tx:.1f},{ty:.1f}" fill="none"'
                ' stroke="var(--border-strong)"')
            parts.append(' stroke-width="1.3" opacity="0.42"'
                         f' marker-end="url(#{ "slice-arrow-active" if active else "slice-arrow"})"/>')
    for s in slices:
        x, y = pos[s["id"]]
        state = s.get("state", "DEP_GATED")
        kind = {"IN_FLIGHT": "working", "READY_PARALLEL": "ready"}.get(
            state, "gated")
        rc = s.get("resource_class")
        est = s.get("est_min")
        rc_suffix = ""
        if rc in RESOURCE_CLASSES:
            rc_suffix = f" \u00b7 {rc}"
            if (isinstance(est, int) and not isinstance(est, bool)
                    and est > 0):
                rc_suffix += f" {est}m"
        tip = f"{s['track']}/{s['id']}: {s.get('title', '')} [{state}]"
        if rc in RESOURCE_CLASSES:
            tip += f" - Resource class {rc} \u00b7 {RESOURCE_SPECS[rc]}"
            if (isinstance(est, int) and not isinstance(est, bool)
                    and est > 0):
                tip += f" \u00b7 ~{est} min"
        if s["track"] in working_tracks and state == "IN_FLIGHT":
            tip += " - WORKING NOW"
        parts.append(_dep_node_svg(
            x, y, s["id"], str(s.get("title", s["id"])),
            f"{s['track']} \u00b7 {state}{rc_suffix}", state.replace("_", " "),
            kind, tip, up.get(s["id"], set()), down.get(s["id"], set()),
            _slice_pills(s)))
    parts.append("</svg>")
    return "".join(parts)


def render_dep_graph_section(ctx: dict) -> str:
    n = sum(1 for t in ctx["tracks"] if t.get("status") != "ISOLATED")
    n_slices = sum(len(t.get("missing_to_100", []) or [])
                   for t in ctx["tracks"]
                   if t.get("status") != "ISOLATED")
    cap = capacity_summary(ctx["tracks"])
    cc = cap["class_counts"]
    cap_strip = (
        '<div class="audit-strip">Capacity &amp; Priority Summary: '
        f'P0 Unblockers: {cap["p0_unblockers"]} slices '
        f'({cap["p0_in_flight"]} IN_FLIGHT &middot; {cap["p0_ready"]} '
        "READY_PARALLEL) &middot; "
        f'Class L {cc["L"]} &middot; M {cc["M"]} &middot; H {cc["H"]} '
        f'&middot; X {cc["X"]} &middot; ~{cap["est_min_total"]} min total '
        "&middot; H/X serialized on build lock</div>")
    return (
        '<section class="dep-section"><h2>Dependency Graph '
        '<span class="side">layered DAG - hover highlights chains, '
        "click jumps to track</span></h2>"
        f"{cap_strip}"
        '<div class="controls dag-toggle">'
        f'<button data-dag="tracks" class="on">Track DAG ({n})</button>'
        f'<button data-dag="slices">Remaining Work DAG ({n_slices} Slices)</button>'
        '<span class="legend"><span><span class="sw" '
        'style="background:var(--accent-complete)"></span>DONE</span><span>'
        '<span class="sw" style="background:var(--accent-active)"></span>'
        "WORKING NOW</span><span>"
        '<span class="sw" style="background:var(--accent-prod)"></span>'
        "READY / CUTOVER</span><span>"
        '<span class="sw" style="background:var(--text-muted)"></span>'
        "DEP_GATED</span>"
        '<span><span class="sw" '
        'style="background:var(--pill-amber-fg)"></span>P0</span><span>'
        '<span class="sw" '
        'style="background:var(--pill-blue-fg)"></span>P1</span><span>'
        '<span class="sw" '
        'style="background:var(--pill-slate-fg)"></span>P2 / L-M-H-X</span>'
        "</span></div>"
        f"{render_dep_tracks_svg(ctx)}{render_dep_slices_svg(ctx)}</section>")


def _gantt_bar_fill(state: str, priority: object) -> str:
    if state == "IN_FLIGHT":
        return "gb-flight"
    return {"P0": "gb-p0", "P1": "gb-p1"}.get(
        priority if isinstance(priority, str) else "", "gb-p2")


# Note [Gantt estimation-accuracy stars]: every completed bar with valid
# ``est_min > 0`` and ``actual_min > 0`` carries a symmetric accuracy ratio
# ``r = max(actual/est, est/actual)`` mapped to ``est_stars`` (3 within 20%,
# 2 within 50%, 1 within 2x, else 0). Stars render as crisp inline SVG
# ``<polygon>`` shapes (never the U+2605 character, which ``_EMOJI_RE``
# forbids) crowning the bar's top-right corner (see Note [Gantt per-bar
# corner crowns]), and always in the tooltip.
def _est_stars(est_min: object, actual_min: object) -> tuple[int, float | None]:
    """Return ``(stars 0..3, symmetric ratio or None when unscorable)``."""
    try:
        est = float(est_min)  # type: ignore[arg-type]
        actual = float(actual_min)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return (0, None)
    if (isinstance(est_min, bool) or isinstance(actual_min, bool)
            or not math.isfinite(est) or not math.isfinite(actual)
            or est <= 0 or actual <= 0):
        return (0, None)
    ratio = max(actual / est, est / actual)
    if ratio <= 1.20:
        stars = 3
    elif ratio <= 1.50:
        stars = 2
    elif ratio <= 2.00:
        stars = 1
    else:
        stars = 0
    return (stars, round(ratio, 3))


def _star_points(cx: float, cy: float, outer: float,
                 inner: float | None = None) -> str:
    """Ten vertices of a 5-point star as an SVG ``points`` string."""
    if inner is None:
        inner = outer * 0.42
    pts = []
    for k in range(10):
        r = outer if k % 2 == 0 else inner
        ang = -math.pi / 2.0 + k * math.pi / 5.0
        pts.append(f"{cx + r * math.cos(ang):.1f},{cy + r * math.sin(ang):.1f}")
    return " ".join(pts)


# (Lane 71: ``_est_stars_svg`` removed; completed bars now crown their
# top-right corner via ``_gantt_bar_crown_svg``.)


# (Lane 71: the outer card-level star crown was removed; completed bars
# carry their own corner crowns, see Note [Gantt per-bar corner crowns].)# Note [Gantt per-bar corner crowns]: every completed (``is_past``) bar
# with an estimation-accuracy rating (``est_stars`` 1..3, see Note [Gantt
# estimation-accuracy stars]) crowns its OWN top-right corner
# ``(bx + bw, by)`` with a small 90-degree quarter-circle arc of 1-3
# bright golden-yellow ``#FACC15`` stars (``#CA8A04`` stroke -- never
# amber-orange ``#F59E0B``) plus 1-2 delicate 4-point sparkle glints
# (``#FEF9C3`` / ``#FFFFFF`` with a ``gantt-sparkle`` twinkle that respects
# ``prefers-reduced-motion``) hugging the *outside* of the corner (theta
# spanning roughly -15deg to 75deg, radius ~9px). The crown group carries
# ``transform="translate(bx+bw by) scale(var(--gantt-inv-x, 1), 1)"`` so
# the mini stars stay perfectly circular at every X-zoom level, and a
# native ``<title>`` carries the exact accuracy score. There is deliberately
# NO outer card-level crown: ``gantt-star-crown`` must not appear anywhere.
_GANTT_BAR_CROWN_R = 13.0
_GANTT_BAR_CROWN_DEG = {1: (45.0,), 2: (15.0, 75.0), 3: (0.0, 45.0, 90.0)}
_GANTT_BAR_CROWN_GLINTS = ((22.5, 17.5, 3.2, "#FEF9C3", 0.0),
                           (67.5, 17.5, 2.6, "#FFFFFF", 1.1))


def _crown_star_points(outer: float, tilt_deg: float = 0.0) -> str:
    """5-point star vertices around the origin, rotated by ``tilt_deg``."""
    inner = outer * 0.42
    pts = []
    for k in range(10):
        r = outer if k % 2 == 0 else inner
        ang = math.radians(-90.0 + tilt_deg + k * 36.0)
        pts.append(f"{r * math.cos(ang):.1f},{r * math.sin(ang):.1f}")
    return " ".join(pts)


def _crown_glint_points(size: float) -> str:
    """Delicate 4-point sparkle glint around the origin (8 vertices)."""
    r = size * 0.22
    s = size
    return (f"0.0,{-s:.1f} {r:.1f},{-r:.1f} {s:.1f},0.0 {r:.1f},{r:.1f} "
            f"0.0,{s:.1f} {-r:.1f},{r:.1f} {-s:.1f},0.0 {-r:.1f},{-r:.1f}")


def _gantt_bar_crown_svg(bx_right: float, by_top: float,
                         stars: int,
                         ratio: float | None) -> str:
    """Per-bar corner crown: 1-3 gold stars on a quarter-circle arc.

    Anchored at the bar's top-right corner ``(bx_right, by_top)``; star
    centers ride ``_GANTT_BAR_CROWN_R`` at the rating's arc degrees (see
    ``_GANTT_BAR_CROWN_DEG``) with 1-2 pale sparkle glints just outside.
    The group counter-scales X (``--gantt-inv-x``) so the minis stay
    circular at every zoom level (See Note [Gantt per-bar corner crowns]).
    """
    try:
        count = max(1, min(3, int(stars)))
    except (TypeError, ValueError):
        return ""
    degs = _GANTT_BAR_CROWN_DEG.get(count, (30.0,))
    try:
        ratio_txt = (f" (ratio {float(ratio):.2f}x)"
                     if ratio is not None and math.isfinite(float(ratio))
                     else "")
    except (TypeError, ValueError):
        ratio_txt = ""
    bits = [
        f'<g class="gantt-bar-crown" '
        f'transform="translate({bx_right:.1f} {by_top:.1f})">'
        f"<title>Estimation accuracy {count}/3 stars{ratio_txt}</title>"
        '<g class="gantt-bar-crown-inner" '
        'style="transform: scale(var(--gantt-inv-x, 1), 1); '
        'transform-origin: 0 0">']
    for deg in degs:
        rad = math.radians(deg)
        sx = _GANTT_BAR_CROWN_R * math.cos(rad)
        sy = -_GANTT_BAR_CROWN_R * math.sin(rad)
        tilt = (deg - 30.0) * 0.4
        pts = _crown_star_points(4.6, tilt)
        bits.append(
            f'<polygon class="est-star" points="{pts}" '
            f'transform="translate({sx:.1f} {sy:.1f})" '
            'fill="#FACC15" stroke="#CA8A04" stroke-width="0.8" '
            'style="pointer-events:none"/>')
    for gdeg, rr, size, fill, delay in _GANTT_BAR_CROWN_GLINTS:
        grad = math.radians(gdeg)
        gx = rr * math.cos(grad)
        gy = -rr * math.sin(grad)
        bits.append(
            f'<polygon class="gantt-sparkle" '
            f'points="{_crown_glint_points(size)}" '
            f'transform="translate({gx:.1f} {gy:.1f})" fill="{fill}" '
            f'style="pointer-events:none;animation-delay:{delay:.2f}s"/>')
    bits.append("</g></g>")
    return "".join(bits)


# (Lane 71: ``_gantt_star_crown`` removed with the outer card crown.)


def _est_stars_legend_svg() -> str:
    """Compact legend swatch: gold SVG stars plus error bands (no emoji)."""
    bits: list[str] = []
    x = 0.0
    for stars, band in ((3, " \u226420% err"), (2, " \u226450%"),
                        (1, " \u22642\u00d7")):
        for i in range(stars):
            bits.append(
                f'<polygon class="est-star" points='
                f'"{_star_points(x + 5.0, 6.0, 4.6)}"/>')
            x += 10.0
        bits.append(
            f'<text x="{x + 2:.0f}" y="9.5" font-size="10"'
            f' fill="var(--text-muted)">{_esc(band)}</text>')
        x += 2 + len(band) * 5.4 + 9
    return (
        f'<svg width="{x:.0f}" height="12" style="vertical-align:-2px"'
        ' role="img" aria-label="Estimation accuracy legend">'
        f'{"".join(bits)}</svg>')


# Note [Gantt idle-gap compression]: past history often holds all-lane dead
# voids (overnight gaps, synthetic day-boundary gaps from date-only
# calibration entries) where ZERO bars are active. Any void longer than
# ``IDLE_GAP_THRESHOLD_MIN`` collapses on the timeline to a fixed
# ``IDLE_GAP_KEEP_MIN`` display slice marked with a diagonal-hatch
# broken-axis ``// Nh idle //`` marker, so active work fills the viewport
# instead of squeezing into slivers. Compression is purely visual: every
# bar keeps its exact ``start_min``/``end_min`` (tooltips and
# ``project-dashboard.json`` are untouched).
IDLE_GAP_THRESHOLD_MIN = 90
IDLE_GAP_KEEP_MIN = 30


def _gantt_idle_gaps(past_items: list[dict] | None,
                     threshold_min: int = IDLE_GAP_THRESHOLD_MIN
                     ) -> list[tuple[int, int]]:
    """All-lane idle spans in ``past_items`` longer than ``threshold_min``.

    Merges every past bar interval, then returns the complement gaps
    ``(gap_start, gap_end)`` where zero bars are active on any lane.
    """
    try:
        thresh = int(threshold_min)
    except (TypeError, ValueError):
        return []
    if thresh < 0:
        return []
    spans: list[tuple[int, int]] = []
    for it in past_items or []:
        if not isinstance(it, dict):
            continue
        try:
            s, e = int(it.get("start_min", 0)), int(it.get("end_min", 0))
        except (TypeError, ValueError):
            continue
        if e > s:
            spans.append((s, e))
    if len(spans) < 2:
        return []
    spans.sort()
    merged: list[list[int]] = [[spans[0][0], spans[0][1]]]
    for s, e in spans[1:]:
        if s <= merged[-1][1]:
            merged[-1][1] = max(merged[-1][1], e)
        else:
            merged.append([s, e])
    return [(merged[i][1], merged[i + 1][0])
            for i in range(len(merged) - 1)
            if merged[i + 1][0] - merged[i][1] > thresh]


def _gantt_comp(t_min: float, gaps: list[tuple[int, int]] | None,
                keep_min: int = IDLE_GAP_KEEP_MIN) -> float:
    """Compressed timeline coordinate: each idle gap collapses to keep_min."""
    t = float(t_min)
    if not gaps:
        return t
    try:
        keep = max(0.0, float(keep_min))
    except (TypeError, ValueError):
        keep = 0.0
    out = t
    for gs, ge in gaps:
        glen = float(ge - gs)
        if glen <= 0:
            continue
        if t >= ge:
            out -= (glen - keep)
        elif t > gs:
            out -= (t - gs) * (1.0 - keep / glen)
    return out


def _gantt_cxw(start_min: int, end_min: int, label_w: int = 176,
               min_min: int = 0, hour_px: float = 90.0,
               gaps: list[tuple[int, int]] | None = None,
               keep_min: int = IDLE_GAP_KEEP_MIN) -> tuple[float, float]:
    """Gap-aware bar geometry: idle voids collapse, bars keep exact data."""
    cs = _gantt_comp(float(start_min), gaps, keep_min)
    ce = _gantt_comp(float(end_min), gaps, keep_min)
    c0 = _gantt_comp(float(min_min), gaps, keep_min)
    x = label_w + (cs - c0) / 60.0 * hour_px
    w = max(max(ce - cs, 0.0) / 60.0 * hour_px, 4.0)
    return x, w


def _fmt_idle_gap(mins: int) -> str:
    """Compact idle-gap label, e.g. ``19h``, ``1h05m``, ``95m``."""
    mins = max(0, int(mins))
    if mins < 120:
        return f"{mins}m"
    if mins % 60 == 0:
        return f"{mins // 60}h"
    return f"{mins // 60}h{mins % 60:02d}m"


def _gantt_midnight_marks(anchor_epoch: int, min_min: int,
                          max_end_min: int,
                          gaps: list[tuple[int, int]] | None,
                          keep_min: int, c_min: float,
                          hour_px: float) -> list[tuple[float, str]]:
    """Local-midnight day switchovers strictly inside the timeline.

    Returns ``[(x, label)]`` for every local ``00:00`` with
    ``min_min < m < max_end_min`` (minutes after the anchor), mapped with
    the exact idle-gap-compressed ``x`` mapper the bars and ticks use;
    midnights swallowed by a compressed idle gap are skipped. Labels read
    e.g. ``00:00 · Nov 29`` (middle dot, never emoji).
    """
    try:
        anchor_ep = float(anchor_epoch)
        lo_min = int(min_min)
        hi_min = int(max_end_min)
    except (TypeError, ValueError):
        return []
    if hi_min <= lo_min:
        return []
    try:
        lo_dt = datetime.datetime.fromtimestamp(
            anchor_ep + lo_min * 60.0).astimezone()
        hi_dt = datetime.datetime.fromtimestamp(
            anchor_ep + hi_min * 60.0).astimezone()
    except (TypeError, ValueError, OverflowError, OSError):
        return []
    try:
        keep = max(0.0, float(keep_min))
    except (TypeError, ValueError):
        keep = 0.0
    marks: list[tuple[float, str]] = []
    seen: set[float] = set()
    day = lo_dt.date() + datetime.timedelta(days=1)
    guard = 0
    while day <= hi_dt.date() + datetime.timedelta(days=1) and guard < 10000:
        guard += 1
        try:
            m_dt = datetime.datetime.combine(
                day, datetime.time.min).astimezone()
            m_ep = m_dt.timestamp()
        except (TypeError, ValueError, OverflowError, OSError):
            day += datetime.timedelta(days=1)
            continue
        m = (m_ep - anchor_ep) / 60.0
        day += datetime.timedelta(days=1)
        if not (lo_min < m < hi_min):
            continue
        if any(gs < m < ge for gs, ge in (gaps or [])):
            continue
        x = ((_gantt_comp(m, gaps, keep, ) - c_min)
             / 60.0) * hour_px
        xr = round(x, 1)
        if xr in seen:
            continue
        seen.add(xr)
        try:
            label = m_dt.strftime("00:00 · %b %d")
        except (TypeError, ValueError):
            label = "00:00"
        marks.append((x, label))
    return marks


_GANTT_SUB_H = 26
_GANTT_GROUP_PAD = 8
_GANTT_BAR_H = 20
# Note [Gantt top axis]: the x-axis date/time ticks live at the TOP of the
# timeline (above the first row) with ``_GANTT_PAD_T`` px of header headroom
# shared by both panes, so tilted labels are never clipped. Midnight
# day-switchover labels sit at the very top (``y ~= 14``) with tick labels
# just below (``y = _GANTT_PAD_T - 8``).
_GANTT_PAD_T = 56


def _gantt_xw(start_min: int, end_min: int, label_w: int = 176,
              min_min: int = 0, hour_px: int = 90) -> tuple[float, float]:
    # Note [Gantt geometry]: single source of truth for bar x/width.
    # min_min is -lookback_min when past items exist, else 0. Width is
    # floored at 4px so zero-duration milestones stay visible (and packed).
    x = label_w + (start_min - min_min) / 60.0 * hour_px
    w = max(max(end_min - start_min, 0) / 60.0 * hour_px, 4.0)
    return x, w


def _gantt_resolve_scale(items: list[dict],
                         lookback_min: int | None = None,
                         gaps: list[tuple[int, int]] | None = None,
                         keep_min: int = IDLE_GAP_KEEP_MIN,
                         label_w: int = 176) -> tuple[int, float, int, float]:
    """Compute canonical ``(min_min, hour_px, span_min, disp_span)`` for Gantt SVGs.

    Shared by ``_gantt_bars_svg`` and the pre-packed By-Track layout so By-Lane
    bars, By-Track bars, connector arrows, axis ticks, and the red ``Now`` line
    always share the exact same ``hour_px`` scale even when long history
    triggers the 8000px SVG width cap.
    """
    hour_px = 90.0
    clean_gaps = [(int(gs), int(ge)) for gs, ge in (gaps or [])
                  if isinstance(gs, int) and isinstance(ge, int) and ge > gs]
    if lookback_min is None:
        try:
            need = max([-int(i.get("start_min", 0))
                        for i in items if isinstance(i, dict)] or [0])
        except (TypeError, ValueError):
            need = 0
        lookback = max(0, need)
    else:
        try:
            lookback = int(lookback_min)
        except (TypeError, ValueError):
            lookback = 0
        if lookback < 0:
            lookback = 0
    has_past = lookback > 0 and any(
        isinstance(i, dict) and i.get("is_past") for i in items)
    try:
        neg_need = max([-int(i.get("start_min", 0)) for i in items
                        if isinstance(i, dict)] or [0])
    except (TypeError, ValueError):
        neg_need = 0
    min_min = -max(lookback if has_past else 0, max(0, neg_need))
    span_min = 0
    disp_span = 0.0
    if items:
        max_end = max(int(i.get("end_min", 0)) for i in items)
        min_start = min(int(i.get("start_min", 0)) for i in items)
        min_start = min(min_start, min_min)
        span_min = max(0, max_end - min_start)
        disp_span = max(0.0, _gantt_comp(float(max_end), clean_gaps, keep_min)
                        - _gantt_comp(float(min_start), clean_gaps, keep_min))
        if disp_span > 0:
            cap_px = (8000.0 - label_w - 16.0) / (disp_span / 60.0)
            if cap_px < hour_px:
                hour_px = max(8.0, cap_px)
    return min_min, hour_px, span_min, disp_span


def _gantt_pack_layout(items: list[dict], rows: list[tuple[str, str]],
                       label_w: int = 176, min_min: int = 0,
                       hour_px: int = 90, top: int = _GANTT_PAD_T,
                       sub_h: int = _GANTT_SUB_H,
                       group_pad: int = _GANTT_GROUP_PAD,
                       gaps: list[tuple[int, int]] | None = None,
                       keep_min: int = IDLE_GAP_KEEP_MIN) -> dict:
    """Greedy sub-row packing with zero bar overlap (Note [Gantt sub-rows]).

    Every row group (a lane in By Lane, a track in By Track -- past AND
    future bars together) sorts its bars by ``(start_min, end_min, id)``
    and places each bar on the first sub-row whose rendered right edge
    (plus a 1px visual breathing gap) sits left of the bar's left edge.
    Overlapping ``[x, x + w]`` intervals therefore never share a ``y``.
    Geometry is gap-aware (See Note [Gantt idle-gap compression]).
    Returns ``pos`` (item index -> ``(x, w, y, cy)``), ``by_obj``
    (``id(item)`` -> same tuple for connector lookup), ``bands``
    (rid -> ``(band_top, band_h, n_sub)``) and ``svg_h``.
    """
    members: dict[str, list[int]] = {rid: [] for rid, _label in rows}
    for idx, it in enumerate(items):
        if not isinstance(it, dict):
            continue
        rid = it.get("_row", it.get("lane"))
        if rid in members:
            members[rid].append(idx)
    pos: dict[int, tuple[float, float, float, float]] = {}
    by_obj: dict[int, tuple[float, float, float, float]] = {}
    bands: dict[str, tuple[float, int, int]] = {}
    band_top = float(top)
    for rid, _label in rows:
        order = sorted(
            members[rid],
            key=lambda i: (items[i]["start_min"], items[i]["end_min"],
                           str(items[i].get("id", ""))))
        ends: list[float] = []
        sub_of: dict[int, int] = {}
        for i in order:
            x, w = _gantt_cxw(items[i]["start_min"], items[i]["end_min"],
                              label_w, min_min, hour_px, gaps, keep_min)
            slot = next((s for s, e in enumerate(ends) if x >= e + 1.0),
                        len(ends))
            if slot == len(ends):
                ends.append(x + w)
            else:
                ends[slot] = x + w
            sub_of[i] = slot
        n_sub = max(1, len(ends))
        band_h = n_sub * sub_h
        bands[rid] = (band_top, band_h, n_sub)
        bar_pad = (sub_h - _GANTT_BAR_H) / 2.0
        for i in order:
            x, w = _gantt_cxw(items[i]["start_min"], items[i]["end_min"],
                              label_w, min_min, hour_px, gaps, keep_min)
            y = band_top + sub_of[i] * sub_h + bar_pad
            cell = (x, w, y, y + _GANTT_BAR_H / 2.0)
            pos[i] = cell
            by_obj[id(items[i])] = cell
        band_top += band_h + group_pad
    svg_h = int(band_top - group_pad + 8) if rows else top + 8
    return {"pos": pos, "by_obj": by_obj, "bands": bands, "svg_h": svg_h,
            "top": top, "sub_h": sub_h, "group_pad": group_pad}


def _gantt_dep_edges(items: list[dict],
                       dep_of_slice: dict[str, str],
                       depends_on: dict[str, list[str]]
                       ) -> list[tuple[dict, dict]]:
    # Note [Gantt dependency edges]: single source of truth for the
    # serial-dependency relation behind both the By Track waterfall
    # connectors and the hover `data-deps` / `data-unblocks` highlighting.
    # Intra-track `dep` edges link slice bars directly; inter-track
    # `depends_on` handoffs link the parent track's latest bar to the child
    # track's earliest bar, and only when no slice-level edge from that
    # parent already covers the handoff. Uncapped and geometry-agnostic;
    # callers apply caps / forward-only drawing filters.
    by_key: dict[tuple[str, str], dict] = {}
    for it in items:
        if not isinstance(it, dict):
            continue
        try:
            by_key.setdefault((it["track_id"], it["id"]), it)
        except KeyError:
            continue
    by_slice: dict[str, list[dict]] = {}
    for (tid, sid), it in by_key.items():
        by_slice.setdefault(sid, []).append(it)
    earliest: dict[str, dict] = {}
    latest: dict[str, dict] = {}
    for it in items:
        if not isinstance(it, dict):
            continue
        try:
            tid = it["track_id"]
        except KeyError:
            continue
        if tid not in earliest or (it["start_min"], it["end_min"]) < (
                earliest[tid]["start_min"], earliest[tid]["end_min"]):
            earliest[tid] = it
        if tid not in latest or (it["end_min"], it["start_min"]) > (
                latest[tid]["end_min"], latest[tid]["start_min"]):
            latest[tid] = it
    edges: list[tuple[dict, dict]] = []
    covered: set[tuple[str, str]] = set()
    for (tid, sid), it in sorted(by_key.items()):
        dep = dep_of_slice.get(f"{tid}\x00{sid}", "")
        if not dep:
            continue
        preds = [by_key[(tid, dep)]] if (tid, dep) in by_key else [
            c for c in by_slice.get(dep, []) if c["track_id"] != tid][:1]
        for pred in preds:
            if pred is it:
                continue
            if pred["track_id"] == tid:
                edges.append((pred, it))
            elif (pred["track_id"], tid) not in covered:
                edges.append((pred, it))
                covered.add((pred["track_id"], tid))
    for tid, parents in sorted(depends_on.items()):
        child = earliest.get(tid)
        if child is None:
            continue
        for parent in sorted(set(parents)):
            if parent == tid or parent not in latest:
                continue
            if (parent, tid) in covered:
                continue
            if latest[parent] is not child:
                edges.append((latest[parent], child))
                covered.add((parent, tid))
    edges.sort(key=lambda e: (e[0]["end_min"], e[1]["start_min"],
                              e[0]["track_id"], e[0]["id"],
                              e[1]["track_id"], e[1]["id"]))
    return edges


def _gantt_dep_maps(items: list[dict],
                    dep_of_slice: dict[str, str],
                    depends_on: dict[str, list[str]]
                    ) -> tuple[dict[str, list[str]], dict[str, list[str]]]:
    # Note [Gantt hover dependencies]: per-bar `Depends on` (predecessors)
    # and `Unblocks` (successors) keyed by "track_id/id", derived from the
    # same edge set as the waterfall connectors so hover highlighting and
    # drawn arrows always agree.
    deps: dict[str, set[str]] = {}
    unblocks: dict[str, set[str]] = {}
    for pred, dep_it in _gantt_dep_edges(items, dep_of_slice, depends_on):
        try:
            pk = f"{pred['track_id']}/{pred['id']}"
            dk = f"{dep_it['track_id']}/{dep_it['id']}"
        except KeyError:
            continue
        if pk == dk:
            continue
        deps.setdefault(dk, set()).add(pk)
        unblocks.setdefault(pk, set()).add(dk)
    return ({k: sorted(v) for k, v in deps.items()},
            {k: sorted(v) for k, v in unblocks.items()})


def _gantt_track_edge_paths(items: list[dict],
                            dep_of_slice: dict[str, str],
                            depends_on: dict[str, list[str]],
                            pos: dict[int, tuple[float, float, float, float]],
                            cap: int = 16) -> str:
    # Note [Gantt waterfall connectors]: subtle forward-only serial-dependency
    # connectors in the By Track view (capped so the chart never turns into
    # spaghetti). Each connector runs from the predecessor bar's packed right
    # edge to the dependent bar's packed left edge at exact sub-row centers;
    # backward arrows are never drawn. `data-from` / `data-to` carry the
    # "track_id/id" endpoint keys for hover dependency highlighting.
    edges = _gantt_dep_edges(items, dep_of_slice, depends_on)
    parts = ['<defs><marker id="gdep-arrow" markerWidth="4" markerHeight="4"'
             ' refX="3" refY="2" orient="auto">'
             '<path d="M0,0 L4,2 L0,4 z" fill="var(--text-muted)"/>'
             "</marker></defs>"]
    for pred, dep_it in edges[:max(0, cap)]:
        pcell = pos.get(id(pred))
        dcell = pos.get(id(dep_it))
        if pcell is None or dcell is None:
            continue
        x_from, w_from, _, y_from = pcell
        x_from += w_from
        x_to, _, _, y_to = dcell
        if x_to < x_from - 1.0:
            continue
        cross = pred["track_id"] != dep_it["track_id"]
        dash = ' stroke-dasharray="3 2"' if cross else ""
        if abs(y_to - y_from) < 2.0:
            d = f"M{x_from:.1f},{y_from:.1f} L{x_to:.1f},{y_to:.1f}"
        elif x_to - x_from < 12.0:
            # S-bend when predecessor ends right as dependent starts (x_to ~= x_from):
            # exit right, drop to mid-row, jog left before x_to, drop to y_to, and
            # enter horizontally so the arrowhead always points right into the next bar.
            rx = x_from + 8.0
            lx = x_to - 8.0
            mid_y = (y_from + y_to) / 2.0
            d = (f"M{x_from:.1f},{y_from:.1f} L{rx:.1f},{y_from:.1f} "
                 f"L{rx:.1f},{mid_y:.1f} L{lx:.1f},{mid_y:.1f} "
                 f"L{lx:.1f},{y_to:.1f} L{x_to:.1f},{y_to:.1f}")
        else:
            mid_x = x_from + min(12.0, (x_to - x_from) / 2.0)
            d = (f"M{x_from:.1f},{y_from:.1f} L{mid_x:.1f},{y_from:.1f} "
                 f"L{mid_x:.1f},{y_to:.1f} L{x_to:.1f},{y_to:.1f}")
        parts.append(
            f'<path class="gantt-dep" d="{d}" stroke-opacity="0.32" '
            f'stroke-width="1.15"{dash} marker-end="url(#gdep-arrow)" '
            f'data-from="{_esc(pred["track_id"])}/{_esc(pred["id"])}" '
            f'data-to="{_esc(dep_it["track_id"])}/{_esc(dep_it["id"])}">'
            f"<title>{_esc(pred['track_id'])}/{_esc(pred['id'])} -&gt; "
            f"{_esc(dep_it['track_id'])}/{_esc(dep_it['id'])}"
            "</title></path>")
    return "".join(parts)


# Note [Gantt DEP_GATED wait connectors]: a DEP_GATED future slice that
# starts after a wait gap gets a subtle dashed connector from the end of
# its gating predecessor to its own start edge, so an intentional
# dependency wait reads as explained rather than accidental. The gate may
# live entirely in the past (e.g. a slice gated on DONE parent tracks has
# no future predecessor bar), so candidates span future AND past bars;
# existing serial-dependency edges (Note [Gantt waterfall connectors]) are
# never duplicated.
def _gantt_wait_edges(items: list[dict], past_items: list[dict] | None,
                      dep_of_slice: dict[str, str],
                      depends_on: dict[str, list[str]],
                      min_gap_min: int = 1) -> list[tuple[dict, dict]]:
    """DEP_GATED wait edges: gating-predecessor end -> dependent start."""
    future = [i for i in items or [] if isinstance(i, dict)]
    past = [p for p in past_items or [] if isinstance(p, dict)]
    combined = future + past
    latest: dict[str, dict] = {}
    for it in combined:
        tid = it.get("track_id")
        if not isinstance(tid, str):
            continue
        try:
            end = int(it.get("end_min", 0))
        except (TypeError, ValueError):
            continue
        cur = latest.get(tid)
        try:
            cur_end = int(cur.get("end_min", 0)) if cur is not None else None
        except (TypeError, ValueError):
            cur_end = None
        if cur is None or cur_end is None or end > cur_end:
            latest[tid] = it
    by_key: dict[tuple[str, str], dict] = {}
    for it in combined:
        if (isinstance(it.get("track_id"), str)
                and isinstance(it.get("id"), str)):
            by_key.setdefault((it["track_id"], it["id"]), it)
    covered: set[tuple[str, str, str, str]] = set()
    for pred, dep_it in _gantt_dep_edges(future, dep_of_slice or {},
                                         depends_on or {}):
        try:
            covered.add((pred["track_id"], pred["id"],
                         dep_it["track_id"], dep_it["id"]))
        except KeyError:
            continue
    try:
        min_gap = max(0, int(min_gap_min))
    except (TypeError, ValueError):
        min_gap = 1
    edges: list[tuple[dict, dict]] = []
    seen: set[tuple[str, str, str, str]] = set()
    for it in future:
        if it.get("state") != "DEP_GATED":
            continue
        try:
            tid, sid = it["track_id"], it["id"]
            dstart = int(it.get("start_min", 0))
        except (KeyError, TypeError, ValueError):
            continue
        if not isinstance(tid, str) or not isinstance(sid, str):
            continue
        cands: list[dict] = []
        dep = (dep_of_slice or {}).get(f"{tid}\x00{sid}", "")
        if isinstance(dep, str) and dep:
            if (tid, dep) in by_key:
                cands.append(by_key[(tid, dep)])
            else:
                for key in sorted(by_key):
                    if key[1] == dep and key[0] != tid:
                        cands.append(by_key[key])
                        break
        if not cands:
            for parent in sorted(set((depends_on or {}).get(tid, []) or [])):
                if parent == tid or parent not in latest:
                    continue
                if latest[parent] is it:
                    continue
                cands.append(latest[parent])
        for pred in cands:
            try:
                pend = int(pred.get("end_min", 0))
            except (TypeError, ValueError):
                continue
            if pend > dstart or dstart - pend < min_gap:
                continue
            key = (str(pred.get("track_id")), str(pred.get("id")),
                   str(tid), str(sid))
            if key in covered or key in seen:
                continue
            seen.add(key)
            edges.append((pred, it))
    edges.sort(key=lambda e: (int(e[0].get("end_min", 0)),
                               int(e[1].get("start_min", 0))))
    return edges


def _gantt_wait_edge_paths(wait_edges: list[tuple[dict, dict]],
                           pos: dict[int, tuple[float, float, float, float]],
                           cap: int = 24) -> str:
    """Render DEP_GATED wait connectors (dashed, subtle, forward-only)."""
    parts: list[str] = []
    for pred, dep_it in wait_edges[:max(0, cap)]:
        pcell = pos.get(id(pred))
        dcell = pos.get(id(dep_it))
        if pcell is None or dcell is None:
            continue
        x_from, w_from, _, y_from = pcell
        x_from += w_from
        x_to, _, _, y_to = dcell
        if x_to < x_from - 1.0:
            continue
        if abs(y_to - y_from) < 2.0:
            d = f"M{x_from:.1f},{y_from:.1f} L{x_to:.1f},{y_to:.1f}"
        elif x_to - x_from < 12.0:
            rx = x_from + 8.0
            lx = x_to - 8.0
            mid_y = (y_from + y_to) / 2.0
            d = (f"M{x_from:.1f},{y_from:.1f} L{rx:.1f},{y_from:.1f} "
                 f"L{rx:.1f},{mid_y:.1f} L{lx:.1f},{mid_y:.1f} "
                 f"L{lx:.1f},{y_to:.1f} L{x_to:.1f},{y_to:.1f}")
        else:
            mid_x = x_from + min(12.0, (x_to - x_from) / 2.0)
            d = (f"M{x_from:.1f},{y_from:.1f} L{mid_x:.1f},{y_from:.1f} "
                 f"L{mid_x:.1f},{y_to:.1f} L{x_to:.1f},{y_to:.1f}")
        try:
            gap_min = (int(dep_it.get("start_min", 0))
                       - int(pred.get("end_min", 0)))
        except (TypeError, ValueError):
            gap_min = 0
        try:
            pred_key = f"{pred['track_id']}/{pred['id']}"
            dep_key = f"{dep_it['track_id']}/{dep_it['id']}"
        except KeyError:
            continue
        parts.append(
            f'<path class="gantt-dep gantt-wait" d="{d}" '
            f'stroke-dasharray="4 3" '
            f'data-from="{_esc(pred_key)}" data-to="{_esc(dep_key)}">'
            f"<title>{_esc(pred_key)} -&gt; {_esc(dep_key)} "
            f"(dependency wait {gap_min}m)</title></path>")
    return "".join(parts)


def _gantt_bars_svg(items: list[dict], rows: list[tuple[str, str]],
                    anchor_epoch: int, label_w: int = 176,
                    prefix: str = "g", extra_svg: str = "",
                    lookback_min: int = 0, layout: dict | None = None,
                    gaps: list[tuple[int, int]] | None = None,
                    keep_min: int = IDLE_GAP_KEEP_MIN) -> str:
    # Note [Gantt SVG]: one shared packed layout serves the by-lane and
    # by-track views (see Note [Gantt sub-rows]). Bars carry schedule facts
    # in data-* attributes for the position:fixed #gantt-tip card; labels
    # are clipped to their bar via clipPath so long titles never overflow.
    # Every bar with w >= 24px shows its human-readable title (cleanly
    # truncated with …); hover temporarily expands the bar to fit the full
    # title (see JS). `data-key` / `data-deps` / `data-unblocks` drive
    # hover dependency highlighting (see Note [Gantt hover dependencies]).
    # IN_FLIGHT bars carry a live bottom progress line (class
    # gantt-progress) advanced by tickNow. extra_svg carries the By Track
    # serial-dependency connectors (By Lane stays clean). lookback_min opens
    # a past window [-lookback_min, 0] left of the soft-red Now line for
    # completed DONE bars (class gb-done); min_min is -lookback_min when
    # past items exist, else 0. lookback_min None derives the window from
    # the oldest past bar (full history, see Note [Gantt full-history]).
    # Note [Gantt full-history scale]: the past window is unbounded (every
    # completed record renders left of Now), so hour_px shrinks
    # dynamically to cap the SVG at ~8000px, and axis ticks switch to
    # day-qualified labels with an adaptive step past one day of span,
    # keeping labels collision-free. Idle voids collapse to keep_min
    # display slices with hatch markers (Note [Gantt idle-gap
    # compression]); completed bars carry data-stars/data-ratio plus
    # top-right SVG star polygons (Note [Gantt estimation-accuracy
    # stars]).
    # Note [Gantt split panes]: the chart renders as two aligned panes in
    # a flex row -- a pinned fixed-width left ``.gantt-labels-svg`` holding
    # ONLY row titles plus matching dividers/backgrounds (never X-scaled,
    # always visible while scrolling) and a scrollable X-zoomable right
    # ``.gantt-timeline-svg`` inside ``.gantt-scroll-viewport`` holding
    # gridlines, bars, connectors, the Now marker, midnight switchovers,
    # and x-axis ticks starting at x = 0. Both panes share the exact height
    # and row ``y`` geometry, plus ``_GANTT_PAD_T`` px of top header
    # headroom (See Note [Gantt top axis]) so tilted tick labels and
    # midnight markers are never clipped. Timeline coordinates are
    # label-free; a caller-supplied ``layout`` must already be
    # timeline-local (built with ``label_w=0``).
    top = _GANTT_PAD_T
    gaps = [(int(gs), int(ge)) for gs, ge in (gaps or [])
            if isinstance(gs, int) and isinstance(ge, int) and ge > gs]
    min_min, hour_px, span_min, disp_span = _gantt_resolve_scale(
        items, lookback_min=lookback_min, gaps=gaps, keep_min=keep_min,
        label_w=label_w)
    has_past = min_min < 0
    c_min = _gantt_comp(float(min_min), gaps, keep_min)
    plot_w = max(180.0, disp_span / 60.0 * hour_px) if items else 180.0
    svg_w = label_w + plot_w + 16
    try:
        pad_l = max(64, int(label_w))
    except (TypeError, ValueError):
        pad_l = 176
    pad_b = 34
    tl_w = max(180.0, svg_w - pad_l)
    # Note [Gantt sub-rows]: each row group (lane or track) owns a vertical
    # band sized by its greedy sub-row count (sub_h 22 per sub-row, 6px pad
    # between bands). Concurrent bars land on distinct sub-rows so no two
    # bars ever share a y with overlapping [x, x + w].
    if layout is None:
        # Timeline-local geometry: bars start at x = 0 (row titles live
        # in the pinned left pane, never in the X-scaled timeline).
        layout = _gantt_pack_layout(items, rows, label_w=0,
                                    min_min=min_min, hour_px=hour_px, top=top,
                                    gaps=gaps, keep_min=keep_min)
    pos = layout["pos"]
    bands = layout["bands"]
    group_pad = layout["group_pad"]
    svg_h = layout["svg_h"] + pad_b
    now_x = (((_gantt_comp(0.0, gaps, keep_min) - c_min)
              / 60.0) * hour_px)
    label_parts = [
        f'<svg class="gantt-labels-svg" viewBox="0 0 {pad_l} {svg_h}" '
        f'width="{pad_l}" height="{svg_h}" '
        f'style="flex: 0 0 {pad_l}px; width: {pad_l}px" role="img" '
        'aria-label="timeline rows">']
    parts = [f'<svg class="gantt-timeline-svg" viewBox="0 0 {tl_w:.0f} {svg_h}" '
             f'width="{tl_w:.0f}" height="{svg_h}" '
             f'data-baseW="{tl_w:.0f}" data-baseH="{svg_h}" '
             'preserveAspectRatio="none" '
             f'style="display:block;min-width:{tl_w:.0f}px" role="img"'
             ' aria-label="estimated completion timeline">',
             f'<defs><pattern id="{prefix}gflight-stripes" width="8" height="8" '
             'patternUnits="userSpaceOnUse" patternTransform="rotate(45)">'
             '<rect x="0" y="0" width="3.5" height="8" fill="#ffffff" '
             'fill-opacity="0.24"/>'
             '<animateTransform attributeName="patternTransform" type="translate" '
             'from="0 0" to="11.31 0" dur="1.1s" repeatCount="indefinite" '
             'additive="sum"/></pattern>'
             f'<pattern id="{prefix}gidle" width="7" height="7" '
             'patternUnits="userSpaceOnUse" patternTransform="rotate(45)">'
             '<rect x="0" y="0" width="2.4" height="7" '
             'fill="var(--text-muted)" fill-opacity="0.55"/>'
             "</pattern></defs>"]
    # Note [Gantt full-hour axis]: gridlines land on exact local
    # top-of-hour :00 marks covering [anchor - lookback, anchor + makespan].
    # The first tick is the first local :00 at/after the window start (or
    # the start's own :00 when within 5 minutes past it); every axis
    # label matches ^\d{2}:00$.
    try:
        anchor_dt = datetime.datetime.fromtimestamp(
            int(anchor_epoch)).astimezone()
    except (TypeError, ValueError, OverflowError, OSError):
        anchor_dt = None
    hour_ticks: list[tuple[float, str]] = []
    if anchor_dt is not None:
        try:
            start_epoch = float(anchor_epoch) + min_min * 60.0
            max_end_f = float(max(int(i.get("end_min", 0)) for i in items)) \
                if items else 0.0
            end_epoch = float(anchor_epoch) + max_end_f * 60.0
        except (TypeError, ValueError):
            start_epoch = float(anchor_epoch)
            end_epoch = float(anchor_epoch)
        try:
            start_dt = datetime.datetime.fromtimestamp(
                start_epoch).astimezone()
        except (TypeError, ValueError, OverflowError, OSError):
            start_dt = None
        if start_dt is not None:
            floor_dt = start_dt.replace(minute=0, second=0, microsecond=0)
            past = (start_dt - floor_dt).total_seconds()
            if past <= 300:
                first_epoch = floor_dt.timestamp()
            else:
                first_epoch = (floor_dt
                               + datetime.timedelta(hours=1)).timestamp()
            # Note [Gantt day+hour ticks]: past one day of span every tick
            # carries its calendar day ("%m-%d %H:00") and the step widens
            # (1/2/3/4/6/8/12/24h) so neighboring labels always clear each
            # other; inside one day plain "%H:00" ticks keep the axis quiet.
            multi_day = span_min > 24 * 60
            gap_need = 78.0 if multi_day else 46.0
            tick_fmt = "%m-%d %H:00" if multi_day else "%H:00"
            step_h = 24
            for _cand in (1, 2, 3, 4, 6, 8, 12, 24):
                if _cand * hour_px >= gap_need:
                    step_h = _cand
                    break
            tick_epoch = first_epoch
            guard = 0
            while tick_epoch <= end_epoch + 0.5 and guard < 10000:
                try:
                    clock_label = datetime.datetime.fromtimestamp(
                        tick_epoch).astimezone().strftime(tick_fmt)
                except (TypeError, ValueError, OverflowError, OSError):
                    clock_label = "--:00"
                hour_ticks.append((tick_epoch, clock_label))
                tick_epoch += step_h * 3600.0
                guard += 1
    for tick_epoch, clock in hour_ticks:
        m = (tick_epoch - float(anchor_epoch)) / 60.0
        if any(gs < m < ge for gs, ge in gaps):
            continue
        x = (((_gantt_comp(m, gaps, keep_min) - c_min)
              / 60.0) * hour_px)
        parts.append(
            f'<line x1="{x:.1f}" y1="{top}" x2="{x:.1f}" '
            f'y2="{svg_h - pad_b}"'
            ' stroke="var(--border-hairline)" stroke-width="1"/>')
        # Note [Gantt tilted adaptive ticks]: every x-axis tick carries its
        # base coordinate in ``data-x`` and a -28deg tilted label anchored
        # at the TOP header (``text-anchor`` start at ``(tx, pad_t - 8)``,
        # see Note [Gantt top axis]). The zoom JS thins ticks by effective
        # pixel gap (see ``ganttThinTicks``); the label is counter-scaled
        # BEFORE the rotation so tilted dates stay crisp at every zoom.
        parts.append(
            f'<g class="gantt-xtick" data-x="{x:.1f}">'
            f'<text class="gantt-axis" x="{x:.1f}" '
            f'y="{top - 8:.0f}" text-anchor="start" '
            'style="transform-box: fill-box; transform-origin: left center; '
            'transform: scale(var(--gantt-inv-x, 1), 1) rotate(-28deg)">'
            f'{_esc(clock)}</text></g>')
    # Note [Gantt midnight switchovers]: every local ``00:00`` strictly
    # inside the timeline gets a light dashed vertical marker plus a crisp
    # day-change label in the top header, so day switchovers read at a
    # glance. Geometry reuses the exact compressed ``x`` mapper, so the
    # lines land on the same coordinates as bars and ticks.
    try:
        _max_end = max(int(i.get("end_min", 0)) for i in items)
    except (TypeError, ValueError):
        _max_end = min_min
    for mx, mlabel in _gantt_midnight_marks(anchor_epoch, min_min,
                                            _max_end, gaps, keep_min,
                                            c_min, hour_px):
        parts.append(
            f'<line class="gantt-midnight-line" x1="{mx:.1f}" y1="{top}" '
            f'x2="{mx:.1f}" y2="{svg_h - pad_b}" '
            'stroke="var(--text-muted)" stroke-width="1" '
            'stroke-dasharray="4 4" opacity="0.5" '
            'style="pointer-events:none"/>')
        parts.append(
            f'<text class="gantt-midnight-label" x="{mx + 4:.1f}" y="14" '
            f'text-anchor="start">{_esc(mlabel)}</text>')
    if has_past:
        parts.append(
            f'<rect x="0.0" y="{top - 8}" '
            f'width="{max(now_x, 0):.1f}" '
            f'height="{svg_h - pad_b - (top - 8) - 4}" '
            'fill="var(--bg-subtle)" '
            'fill-opacity="0.45" style="pointer-events:none"/>')
    for gs, ge in gaps:
        gx = (((_gantt_comp(float(gs), gaps, keep_min) - c_min)
               / 60.0) * hour_px)
        gw = max(keep_min / 60.0 * hour_px, 4.0)
        gap_label = _fmt_idle_gap(ge - gs)
        gap_tip = (f"Idle gap {_fmt_past_offset(gs)} -> "
                   f"{_fmt_past_offset(ge)} ({gap_label}); "
                   "no bars active on any lane - timeline compressed")
        cx = gx + gw / 2.0
        parts.append(
            f'<g class="gantt-idle"><title>{_esc(gap_tip)}</title>'
            f'<rect x="{gx:.1f}" y="{top - 8}" width="{gw:.1f}" '
            f'height="{svg_h - pad_b - (top - 8) - 4}" '
            f'fill="url(#{prefix}gidle)" fill-opacity="0.35" '
            'stroke="var(--text-muted)" stroke-width="1" '
            'vector-effect="non-scaling-stroke" '
            'stroke-dasharray="5 3" style="pointer-events:none"/>'
            f'<text class="gantt-idle-label" x="{cx:.1f}" '
            f'y="{top - 8:.0f}" text-anchor="start" '
            'style="transform-box: fill-box; transform-origin: left center; '
            'transform: scale(var(--gantt-inv-x, 1), 1) rotate(-28deg); '
            'pointer-events:none">'
            f"{_esc(gap_label)} idle</text></g>")
    for r, (rid, label) in enumerate(rows):
        band_top, band_h, _n_sub = bands[rid]
        # Pinned pane: alternating band background plus the row title and
        # the divider at the exact row ``y`` of the timeline pane.
        label_parts.append(
            f'<rect x="0" y="{band_top:.1f}" width="{pad_l}" '
            f'height="{band_h:.1f}" '
            f'fill="{("var(--bg-subtle)" if r % 2 else "none")}" '
            'fill-opacity="0.5" style="pointer-events:none"/>')
        label_parts.append(
            f'<text class="gantt-lane-label" x="{pad_l - 8:.0f}" '
            f'y="{band_top + band_h / 2.0 + 4:.1f}"'
            f' text-anchor="end">{_esc(label)}</text>')
        if r + 1 < len(rows):
            sep_y = band_top + band_h + group_pad / 2.0
            label_parts.append(
                f'<line x1="8" y1="{sep_y:.1f}" x2="{pad_l - 8:.0f}" '
                f'y2="{sep_y:.1f}" stroke="var(--border-hairline)" '
                'stroke-width="1" opacity="0.6" style="pointer-events:none"/>')
            parts.append(
                f'<line x1="0" y1="{sep_y:.1f}" x2="{tl_w:.0f}" '
                f'y2="{sep_y:.1f}" stroke="var(--border-hairline)" '
                'stroke-width="1" opacity="0.6" style="pointer-events:none"/>')
    for b, it in enumerate(items):
        cell = pos.get(b)
        if cell is None:
            continue
        x, w, y, _cy = cell
        is_past = bool(it.get("is_past"))
        fill = "gb-done" if is_past else _gantt_bar_fill(it["state"],
                                                         it["priority"])
        if is_past:
            stroke = 'stroke="var(--accent-complete)" stroke-width="1"'
        else:
            stroke = ('stroke="var(--text-primary)" stroke-width="1.4"'
                      if it["is_critical"] else 'stroke="none"')
        stars, ratio = _est_stars(it.get("est_min"),
                                    it.get("actual_min")) if is_past else (0, None)
        if is_past:
            tip = (f'{it["id"]}: {it["title"]} [{it["track_id"]} '
                   f'DONE \u00b7 actual {int(it.get("actual_min", it["est_min"]))}m '
                   f'(est {int(it["est_min"])}m)] {it["window"]} on {it["lane"]}')
            if ratio is not None:
                tip += (f' [est accuracy {stars}/3 stars, '
                        f'ratio {ratio:.2f}x]')
            if it.get("source") == "git-log-fallback":
                tip += " (from git log; uncalibrated)"
        else:
            tip = (f'{it["id"]}: {it["title"]} [{it["track_id"]} '
                   f'{it["priority"] or "n/a"} {it["resource_class"]} '
                   f'{_gantt_dur_label(it)}] {it["window"]} on {it["lane"]}')
        parts.append(
            f'<clipPath id="{prefix}gclip{b}"><rect x="{x:.1f}" y="{y:.1f}" '
            f'width="{w:.1f}" height="{_GANTT_BAR_H}" rx="4"/></clipPath>')
        bar_key = f"{it['track_id']}/{it['id']}"
        bar_deps = ",".join(it.get("deps") or [])
        bar_unblocks = ",".join(it.get("unblocks") or [])
        parts.append(
            f'<rect class="gantt-bar {fill}" x="{x:.1f}" y="{y:.1f}" '
            f'width="{w:.1f}" height="{_GANTT_BAR_H}" rx="4" {stroke} '
            f'data-key="{_esc(bar_key)}" '
            f'data-deps="{_esc(bar_deps)}" '
            f'data-unblocks="{_esc(bar_unblocks)}" '
            f'data-id="{_esc(it["id"])}" data-t="{_esc(it["title"])}" '
            f'data-tr="{_esc(it["track_id"])}" '
            f'data-p="{_esc(it["priority"] or "n/a")}" '
            f'data-rc="{_esc(it["resource_class"])}" '
            f'data-est="{int(it["est_min"])}" '
            f'data-raw="{int(it.get("raw_est_min", it["est_min"]))}" '
            f'data-cf="{float(it.get("cal_factor", 1.0)):.2f}" '
            f'data-stars="{stars}" '
            f'data-ratio="{"" if ratio is None else f"{ratio:.3f}"}" '
            f'data-win="{_esc(it["window"])}" '
            f'data-lane="{_esc(it["lane"])}" '
            f'data-src="{_esc(it.get("source") or "")}">'
            f'<title>{_esc(tip)}</title></rect>')
        if fill == "gb-flight":
            parts.append(
                f'<rect class="gantt-flight-stripes" x="{x:.1f}" y="{y:.1f}" '
                f'width="{w:.1f}" height="{_GANTT_BAR_H}" rx="4" '
                f'fill="url(#{prefix}gflight-stripes)" '
                'style="pointer-events:none"/>')
            dur = max(int(it["end_min"]) - int(it["start_min"]), 0)
            try:
                frac0 = ((0 - int(it["start_min"])) / dur) if dur > 0 else 1.0
            except (TypeError, ValueError, ZeroDivisionError):
                frac0 = 1.0
            frac0 = min(1.0, max(0.06, frac0))
            start_ep = int(anchor_epoch) + int(it["start_min"]) * 60
            end_ep = int(anchor_epoch) + int(it["end_min"]) * 60
            parts.append(
                f'<rect class="gantt-progress" x="{x:.1f}" y="{y + 15.5:.1f}" '
                f'width="{w * frac0:.1f}" height="2.5" rx="1" '
                'fill="#ffffff" fill-opacity="0.88" '
                f'data-start-epoch="{start_ep}" data-end-epoch="{end_ep}" '
                f'data-full-w="{w:.1f}" style="pointer-events:none"/>')
        if w >= 24:
            title = str(it["title"])
            max_ch = max(4, int((w - 10) / 5.6))
            short = (title if len(title) <= max_ch
                     else title[:max_ch].rstrip() + "\u2026")
            parts.append(
                f'<text class="gantt-bar-label" x="{x + 6:.1f}" y="{y + 13:.1f}"'
                f' clip-path="url(#{prefix}gclip{b})"'
                f' data-short-label="{_esc(short)}"'
                f' data-full-title="{_esc(title)}">{_esc(short)}</text>')
        if is_past and stars >= 1 and w >= 34.0:
            parts.append(_gantt_bar_crown_svg(x + w, y, stars, ratio))
    if extra_svg:
        parts.append(extra_svg)
    # Soft red current-time ("Now") marker at t=0 (slides live via JS as time passes).
    parts.append(
        f'<line class="gantt-now" x1="{now_x:.1f}" y1="{top - 8}" '
        f'x2="{now_x:.1f}" y2="{svg_h - pad_b - 4}" stroke="#ef4444" '
        'stroke-opacity="0.72" stroke-width="1.5" '
        f'data-anchor="{int(anchor_epoch)}" data-x0="{now_x:.1f}" '
        f'data-hpx="{hour_px}" data-xmax="{tl_w - 16:.1f}" '
        'style="pointer-events:none"/>')
    parts.append(
        f'<circle class="gantt-now-dot" cx="{now_x:.1f}" cy="{top - 8}" '
        'r="3" fill="#ef4444" fill-opacity="0.82" style="pointer-events:none"/>')
    parts.append("</svg>")
    label_parts.append("</svg>")
    return ('<div class="gantt-flex">' + "".join(label_parts)
            + '<div class="gantt-scroll-viewport">' + "".join(parts)
            + "</div></div>")


def render_gantt_section(ctx: dict) -> str:
    g = ctx.get("gantt") or compute_gantt_schedule(ctx["tracks"])
    items = [dict(i) for i in g.get("items", [])]
    past_items = [dict(i) for i in g.get("past_items", [])
                  if isinstance(i, dict)]
    try:
        lookback = int(g.get("lookback_min", 0))
    except (TypeError, ValueError):
        lookback = 0
    if not past_items:
        # No completed history, but straddling IN_FLIGHT bars (See Note
        # [Gantt live in-flight span]) still start left of Now: open the
        # past window just enough to show their oldest start.
        try:
            need = max([-int(i.get("start_min", 0)) for i in items]
                       or [0])
        except (TypeError, ValueError):
            need = 0
        lookback = max(0, need)
    all_items = items + past_items
    # Note [Gantt idle-gap compression]: gaps derive from the stored
    # snapshot when present, else recomputed deterministically from the
    # past bars; both views share the same compressed timeline.
    gaps: list[tuple[int, int]] = []
    for ge_ in g.get("idle_gaps", []) or []:
        if isinstance(ge_, dict):
            try:
                gs, gn = int(ge_["start_min"]), int(ge_["end_min"])
            except (KeyError, TypeError, ValueError):
                continue
            if gn > gs:
                gaps.append((gs, gn))
    if not gaps:
        gaps = _gantt_idle_gaps(past_items)
    slots = g.get("slots", {})
    lm_n = slots.get("local_lm", 6)
    h_n = slots.get("local_h", 1)
    x_n = slots.get("remote_x", 2)
    for it in all_items:
        it["_row"] = it["lane"]
    lane_rows = [(lane, lane) for lane in g.get("lanes", [])]
    lane_svg = _gantt_bars_svg(all_items, lane_rows,
                               int(g.get("anchor_epoch", 0)),
                               prefix="gl", lookback_min=lookback,
                               gaps=gaps)
    # By-track view: rows sorted top-to-bottom by (earliest start,
    # earliest end, priority rank, track id) so the timeline reads as a
    # top-left -> bottom-right serial-dependency waterfall. Each track owns
    # one band; greedy sub-row packing inside the band (Note [Gantt
    # sub-rows]) keeps concurrent past AND future bars from painting over
    # each other. Future remaining items drive the default waterfall order;
    # past-only tracks (completed work with no remaining slices) sit at the
    # top-left.
    pri_of = {t["id"]: PRIORITY_RANK.get(t.get("priority"), 3)
              for t in ctx["tracks"] if isinstance(t, dict)}
    span_of: dict[str, tuple[int, int]] = {}
    for it in items:
        tid = it["track_id"]
        span = (it["start_min"], it["end_min"])
        if tid not in span_of or span < span_of[tid]:
            span_of[tid] = span
    future_order = sorted(
        {i["track_id"] for i in items},
        key=lambda tid: (span_of.get(tid, (0, 0))[0],
                         span_of.get(tid, (0, 0))[1],
                         pri_of.get(tid, 3), tid))
    past_only = sorted({p["track_id"] for p in past_items
                        if isinstance(p.get("track_id"), str)}
                       - set(future_order))
    track_order = past_only + future_order
    for it in items:
        it["_row"] = it["track_id"]
    for p in past_items:
        p["_row"] = p["track_id"]
    track_rows = [(tid, tid) for tid in track_order]
    dep_of_slice: dict[str, str] = {}
    depends_on: dict[str, list[str]] = {}
    for t in ctx["tracks"]:
        if not isinstance(t, dict) or not isinstance(t.get("id"), str):
            continue
        tid = t["id"]
        parents = [d for d in t.get("depends_on", []) or []
                   if isinstance(d, str) and d]
        if parents:
            depends_on[tid] = parents
        for m in t.get("missing_to_100", []) or []:
            if isinstance(m, dict) and isinstance(m.get("id"), str):
                dep = m.get("dep")
                if isinstance(dep, str) and dep not in ("", "none"):
                    dep_of_slice[f"{tid}\x00{m['id']}"] = dep
    min_min = -max(lookback, 0)
    dep_map, unblock_map = _gantt_dep_maps(items, dep_of_slice, depends_on)
    for it in all_items:
        if not isinstance(it, dict):
            continue
        key = f"{it.get('track_id')}/{it.get('id')}"
        it["deps"] = dep_map.get(key, [])
        it["unblocks"] = unblock_map.get(key, [])
    # Timeline-local layout: connector coordinates start at x = 0, matching
    # the label-free ``.gantt-timeline-svg`` (See Note [Gantt split panes])
    # and sharing the exact dynamic ``hour_px`` scale of ``_gantt_bars_svg``.
    track_min_min, track_hour_px, _, _ = _gantt_resolve_scale(
        all_items, lookback_min=lookback, gaps=gaps)
    track_layout = _gantt_pack_layout(all_items, track_rows, label_w=0,
                                      min_min=track_min_min,
                                      hour_px=track_hour_px, gaps=gaps)
    track_extra = _gantt_track_edge_paths(items, dep_of_slice, depends_on,
                                          track_layout["by_obj"])
    # Note [Gantt DEP_GATED wait connectors]: intentional dependency waits
    # (DEP_GATED slices starting after their gate ends, including gates on
    # DONE tracks with only past bars) render dashed in the By Track view.
    track_extra += _gantt_wait_edge_paths(
        _gantt_wait_edges(items, past_items, dep_of_slice, depends_on),
        track_layout["by_obj"])
    track_svg = _gantt_bars_svg(all_items, track_rows,
                                int(g.get("anchor_epoch", 0)), prefix="gt",
                                extra_svg=track_extra,
                                lookback_min=lookback, layout=track_layout,
                                gaps=gaps)
    makespan_h = g["makespan_min"] / 60.0
    total_h = g["total_work_min"] / 60.0
    calib = ctx.get("calibration") or {}
    calib_pill = ""
    calib_details = ""
    if calib.get("samples") and calib.get("median_ratio"):
        median = float(calib["median_ratio"])
        cal_eta_h = g["makespan_min"] * median / 60.0
        # Note [P50/P80 ETA range (Lane 93)]: the Gantt makespan is already
        # the guarded-calibrated nominal (P50) schedule; the conservative
        # P80 bound scales it by the empirical 80th-percentile / median
        # actual-vs-est spread so projected completion stays honest.
        p50 = calib.get("p50_ratio")
        p80 = calib.get("p80_ratio")
        try:
            p50f = float(p50)  # type: ignore[arg-type]
            p80f = float(p80)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            p50f, p80f = median, median
        if not math.isfinite(p50f) or p50f <= 0:
            p50f, p80f = median, median
        if not math.isfinite(p80f) or p80f <= 0:
            p80f = p50f
        p50_h = g["makespan_min"] / 60.0
        p80_h = g["makespan_min"] * (p80f / p50f) / 60.0
        calib_pill = (
            f'<span class="pill green" title="Nominal P50 ETA from the '
            f'guarded-calibrated schedule; conservative P80 ETA scales by '
            f'the empirical 80th-percentile ratio ({p80f:.2f}x vs median '
            f'{p50f:.2f}x).">Calibration: {median:.2f}x median '
            f"actual/est &middot; {int(calib['samples'])} samples &middot; "
            f"Calibrated ETA: ~{cal_eta_h:.1f}h</span>"
            f'<span class="pill blue">ETA P50: ~{p50_h:.1f}h (nominal) '
            f"&middot; P80: ~{p80_h:.1f}h (conservative)</span>")
        rows = []
        for rclass in RESOURCE_CLASSES:
            pc = (calib.get("per_class") or {}).get(rclass) or {}
            n = int(pc.get("samples") or 0)
            if not n or pc.get("median_ratio") is None:
                rows.append(f"<li>{rclass}: no samples</li>")
                continue
            bit = (f"<li>{rclass}: {n} samples &middot; "
                   f"{float(pc['median_ratio']):.2f}x median &middot; "
                   f"MAE {float(pc['mae_min']):.1f}m")
            if pc.get("guarded_fallback"):
                bit += (f" &middot; guarded at 1.00x "
                        f"({_esc(str(pc.get('guard_reason') or ''))}; "
                        f"median would be "
                        f"{float(pc.get('median_ratio')):.2f}x)")
            elif pc.get("applied_ratio") is not None:
                bit += (f" &middot; applied "
                        f"{float(pc['applied_ratio']):.2f}x")
            rows.append(bit + "</li>")
        misses = []
        for key in ("biggest_under", "biggest_over"):
            big = calib.get(key) or {}
            if big.get("slice_id"):
                misses.append(
                    f"{_esc(str(big['slice_id']))}: "
                    f"{float(big['delta_min']):+.0f}m "
                    f"({float(big['ratio']):.2f}x)")
        # Note: misses fragments are already escaped above; join raw.
        miss_line = ("Biggest misses: " + " vs ".join(misses)
                     if misses else "No misses recorded.")
        calib_details = (
            '<details class="calib"><summary>Calibration breakdown '
            f"({_esc(str(calib.get('over_estimated', 0)))} over-estimated "
            f"&middot; {_esc(str(calib.get('under_estimated', 0)))} "
            "under-estimated)</summary>"
            f"<ul>{''.join(rows)}</ul><p>{miss_line}</p>"
            '<p><a href="estimation-dashboard.html">Open estimation model '
            "&amp; loss-over-time &#8599;</a></p></details>")
    calibrated = any(isinstance(i, dict)
                     and i.get("cal_factor", 1.0) != 1.0 for i in items)
    self_pill = (
        f'<span class="pill violet">Self-Calibrated Makespan: '
        f'{makespan_h:.1f}h</span>' if calibrated else "")
    pills = (
        '<div class="hm-pills">'
        f'<span class="pill amber">Est. Makespan: {makespan_h:.1f}h</span>'
        f"{self_pill}"
        f"{calib_pill}"
        f'<span class="pill blue">Total Work: {total_h:.1f}h</span>'
        f'<span class="pill green">Effective Parallelism: '
        f'{g["parallelism_factor"]:.1f}x</span>'
        f'<span class="pill slate">Model: {lm_n} Local L/M &#183; {h_n} '
        f'Build Lock &#183; {x_n} Remote -j8</span>'
        f'<span class="pill slate">Done ~{_esc(g["projected_done_utc"])}</span>'
        "</div>")
    body = (f"{pills}"
            f"{calib_details}"
            '<div class="controls gantt-toggle">'
            '<button data-g="lane" aria-pressed="false">By Lane '
            f'({len(g.get("lanes", []))} capacity lanes)</button>'
            '<button data-g="track" class="on" aria-pressed="true">By Track '
            f'({len(track_order)} tracks)</button>'
            '<button id="live-refresh" aria-pressed="false" '
            'title="Reload the page every 60 seconds for live progress">'
            'Auto-refresh</button>'
            '<span class="legend"><span><span class="sw" '
            'style="background:#10b981"></span>IN_FLIGHT</span><span>'
            '<span class="sw" style="background:#f59e0b"></span>P0</span><span>'
            '<span class="sw" style="background:#0ea5e9"></span>P1</span><span>'
            '<span class="sw" style="background:#64748b"></span>P2</span><span>'
            '<span class="sw" style="background:none;border:1px solid '
            'var(--text-primary)"></span>critical</span>'
            '<span class="est-legend" title="Completed-bar estimation accuracy: '
            'gold stars by symmetric actual/est ratio">'
            f'{_est_stars_legend_svg()}'
            "</span></span></div>"
            '<div class="controls gantt-zoom" role="group" '
            'aria-label="Gantt timeline zoom">'
            '<button id="ganttZoomOut" title="Compress timeline (zoom out)">'
            '\u2212</button>'
            '<span id="ganttZoomLabel" title="Timeline zoom level">1.0x</span>'
            '<button id="ganttZoomIn" title="Expand timeline (zoom in)">'
            "+</button>"
            '<button id="ganttZoomFit" class="wide" '
            'title="Fit timeline to window, keeping Now visible">Fit</button>'
            "</div>"
            f'<div id="gantt-lane" class="hm-grid-wrap gantt-scroll" style="display:none">'
            f"{lane_svg}</div>"
            f'<div id="gantt-track" class="hm-grid-wrap gantt-scroll">'
            f"{track_svg}</div>"
            '<div id="gantt-tip" role="tooltip"></div>')
    if not items:
        body = (f"{pills}<p class=\"k-sub\">No remaining slices - "
                "all tracks DONE.</p>"
                '<div id="gantt-tip" role="tooltip"></div>')
    return ('<section><h2>Estimated Completion Timeline (Gantt) '
            '<span class="side">critical-path list schedule - hover a bar, '
            "outline marks critical slices</span></h2>"
            f'<div class="card gantt-card">{body}</div></section>')


def render_dep_mermaid(ctx: dict) -> str:
    live = live_working_map(ctx)
    working = dep_working_ids(ctx["tracks"], live)
    lines = ["```mermaid", "flowchart LR"]
    for t in ctx["tracks"]:
        tid = t["id"]
        short = _trunc(t.get("short_title") or t.get("title", tid))
        pri = f" · {t['priority']}" if t.get("priority") in PRIORITIES else ""
        label = (f"{short} ({float(t.get('engine_pct', 0)):.0f}/"
                 f"{float(t.get('prod_pct', 0)):.0f}{pri})")
        safe = label.replace('"', "'").replace("[", "(").replace("]", ")")
        lines.append(f'    {tid}["{safe}"]')
    for t in ctx["tracks"]:
        for d in t.get("depends_on", []) or []:
            lines.append(f"    {d} --> {t['id']}")
    done_ids = " ".join(t["id"] for t in ctx["tracks"]
                        if t.get("status") == "DONE")
    work_ids = " ".join(sorted(working))
    lines.append("    classDef doneC fill:#dcfce7,stroke:#16a34a,color:#166534")
    lines.append("    classDef workC fill:#fef3c7,stroke:#d97706,color:#92400e")
    if done_ids:
        lines.append(f"    class {done_ids} doneC")
    if work_ids:
        lines.append(f"    class {work_ids} workC")
    lines.append("```")
    return "\n".join(lines)


def breakdown_audit(tracks: list[dict]) -> list[str]:
    """Work-breakdown audit: fail closed on empty slices, unknown priority,
    and unknown/missing slice resource metadata (Lane 8)."""
    problems = []
    for t in tracks:
        if not isinstance(t, dict):
            problems.append("track entry must be an object")
            continue
        tid = t.get("id")
        if t.get("status") != "ISOLATED":
            eng = t.get("engine_pct", 0)
            prod = t.get("prod_pct", 0)
            if (eng < 100 or prod < 100) and not t.get("missing_to_100"):
                problems.append(
                    f"{tid}: incomplete (Engine {eng}% / Prod {prod}%) "
                    "but missing_to_100[] is empty")
        if t.get("status") == "DONE":
            pri = t.get("priority")
            if pri is not None and pri != "DONE":
                problems.append(
                    f"{tid}: DONE track must omit priority or use DONE, "
                    f"got {pri!r}")
            continue
        if t.get("priority") not in PRIORITIES:
            problems.append(
                f"{tid}: unknown or missing priority "
                f"{t.get('priority')!r} (expected one of P0/P1/P2)")
        for m in t.get("missing_to_100", []) or []:
            if not isinstance(m, dict):
                problems.append(f"{tid}: missing_to_100 entry must be an object")
                continue
            sid = m.get("id")
            if m.get("resource_class") not in RESOURCE_CLASSES:
                problems.append(
                    f"{tid}/{sid}: unknown or missing resource_class "
                    f"{m.get('resource_class')!r} (expected one of L/M/H/X)")
            est = m.get("est_min")
            if not isinstance(est, int) or isinstance(est, bool) or est < 1:
                problems.append(
                    f"{tid}/{sid}: est_min {est!r} must be a positive "
                    "integer (minutes)")
    return problems


def capacity_summary(tracks: list[dict]) -> dict:
    """Lane 8 scheduling roll-up: P0 unblocker slices plus per-class
    slice counts and total estimated minutes (non-ISOLATED tracks)."""
    counts = {c: 0 for c in RESOURCE_CLASSES}
    out = {"p0_unblockers": 0, "p0_in_flight": 0, "p0_ready": 0,
           "class_counts": counts, "est_min_total": 0}
    for t in tracks:
        if not isinstance(t, dict) or t.get("status") == "ISOLATED":
            continue
        p0_track = t.get("priority") == "P0"
        for m in t.get("missing_to_100", []) or []:
            if not isinstance(m, dict):
                continue
            if m.get("resource_class") in counts:
                counts[m["resource_class"]] += 1
            est = m.get("est_min")
            if isinstance(est, int) and not isinstance(est, bool) and est > 0:
                out["est_min_total"] += est
            if p0_track and m.get("state") in ("IN_FLIGHT", "READY_PARALLEL"):
                out["p0_unblockers"] += 1
                if m.get("state") == "IN_FLIGHT":
                    out["p0_in_flight"] += 1
                else:
                    out["p0_ready"] += 1
    return out


# ---------------------------------------------------------------------------
# Estimated timeline: critical-path list scheduler (WO-DASHBOARD-GANTT-COMMIT-HOVER)
# ---------------------------------------------------------------------------

# Note [Gantt scheduler]: pure deterministic list scheduler over the
# remaining-work DAG. A slice is blocked ONLY by an explicit slice-level
# `dep` naming a real slice id (same track first, any track as fallback).
# READY_PARALLEL / IN_FLIGHT slices whose `dep` is "", "none" (or missing,
# non-string, or naming no real slice) start unblocked -- they NEVER inherit
# the parent track's `depends_on` barrier. Only a DEP_GATED slice with no
# slice-level dep falls back to waiting on its parent track's non-DONE
# `depends_on` tracks. Each step advances to the earliest time t at which
# BOTH a ready slice exists (earliest-ready time <= t) AND its pool has a
# free lane, then schedules the highest-priority such slice, so a P1/P2
# slice never jumps ahead of an already-ready P0 slice on the same pool.
# Unknown resource classes land on the local pool and invalid `est_min`
# values schedule as zero-duration ticks, so corrupt input degrades the
# estimate instead of raising. Deadlocks (dependency cycles) are broken
# deterministically by waiving the unmet prerequisites of the
# highest-priority blocked slice, so scheduling ALWAYS terminates.
PRIORITY_RANK = {"P0": 0, "P1": 1, "P2": 2}
GANTT_LANES_LM = tuple(f"Local-{i + 1}" for i in range(6))
GANTT_LANES_H = ("BuildLock-1",)
GANTT_LANES_X = ("Remote-1", "Remote-2")
GANTT_POOL_OF = {"L": "lm", "M": "lm", "H": "h", "X": "x"}


def _gantt_est(value: object) -> int:
    if isinstance(value, bool):
        return 0
    if isinstance(value, int) and value > 0:
        return value
    return 0


# Note [Self-calibrating Gantt durations]: when estimate-calibration data
# is passed to compute_gantt_schedule, each future slice's raw estimate is
# scaled by its resource class's median actual/est ratio (clamped to
# 0.40x..2.50x, minimum 5 minutes). Classes with fewer than 3 samples or
# a non-positive/non-finite median stay at 1.0x, and zero/invalid raw
# estimates keep their legacy zero-duration ticks, so corrupt calibration
# input can only shrink the adjustment, never crash the schedule.
def _calibration_factor(calibration: dict | None, rclass: str) -> float:
    """Per-class duration scale factor; 1.0 when unknown or untrusted.

    Guarded entries (See Note [Guarded per-class calibration (Lane 93)])
    use their ``applied_ratio`` (None under fallback); legacy probe dicts
    without guard keys keep the old ``>= 3``-sample median rule.
    """
    try:
        per = (calibration or {}).get("per_class") or {}
        entry = per.get(rclass) or {}
    except (TypeError, ValueError, AttributeError):
        return 1.0
    if "guarded_fallback" in entry or "applied_ratio" in entry:
        if entry.get("guarded_fallback"):
            return 1.0
        try:
            applied = float(entry.get("applied_ratio"))  # type: ignore[arg-type]
        except (TypeError, ValueError):
            return 1.0
        if not math.isfinite(applied) or applied <= 0:
            return 1.0
        return max(0.40, min(2.50, applied))
    try:
        samples = int(entry.get("samples") or 0)
        median = float(entry.get("median_ratio"))
    except (TypeError, ValueError):
        return 1.0
    if samples < 3 or not math.isfinite(median) or median <= 0:
        return 1.0
    return max(0.40, min(2.50, median))


def _gantt_dur_label(item: dict) -> str:
    """Human duration label, e.g. ``24m (raw 45m · M 0.53x)`` when scaled."""
    try:
        est = int(item.get("est_min", 0))
    except (TypeError, ValueError):
        est = 0
    try:
        raw = int(item.get("raw_est_min", est))
    except (TypeError, ValueError):
        raw = est
    try:
        factor = float(item.get("cal_factor", 1.0))
    except (TypeError, ValueError):
        factor = 1.0
    if factor != 1.0 and raw != est:
        return (f"{est}m (raw {raw}m · "
                f"{item.get('resource_class')} {factor:.2f}x)")
    return f"{est}m"


def _fmt_offset(mins: int) -> str:
    mins = max(0, int(mins))
    return f"+{mins // 60}h{mins % 60:02d}m"


# Note [Gantt live in-flight span]: an IN_FLIGHT slice with a known
# start truthfully straddles the red Now line: the bar starts at
# `started_at` (left of Now) and ends at max(now + 5m,
# started_at + est_min). The start comes from an explicit `started_at`
# field on the slice, or from `live_started` (slice id -> started epoch,
# built from live `muse` worker `ps` elapsed times by
# live_in_flight_started); the slice field wins. Starts in the future
# (clock skew) and unknown starts keep the scheduled position right of
# Now. Fail closed throughout: unparsable stamps or map entries are
# ignored, never crash the schedule.
_ETIME_RE = re.compile(r"^(?:(\d+)-)?(?:(\d+):)?(\d{1,2}):(\d{2})$")


def _parse_etime_seconds(text: object) -> int | None:
    """Parse ``ps`` etime ([[dd-]hh:]mm:ss) to seconds; None when bad."""
    if not isinstance(text, str):
        return None
    m = _ETIME_RE.match(text.strip())
    if not m:
        return None
    try:
        days, hours, minutes, seconds = (int(g) if g is not None else 0
                                        for g in m.groups())
    except (TypeError, ValueError):
        return None
    return ((days * 24 + hours) * 60 + minutes) * 60 + seconds


def live_in_flight_started(tracks: list[dict],
                           anchor_epoch: int) -> dict[str, int]:
    """Map IN_FLIGHT slice ids to live `muse` worker start epochs.

    Scans ``ps`` for genuine lane workers (``muse`` processes carrying
    ``--prompt-file``, the retained lane-prompt marker) and maps each
    onto a track via match_worktree_track; every IN_FLIGHT slice of a
    matched track without its own ``started_at`` gets
    ``anchor - elapsed`` (earliest worker wins). Empty when ``ps`` is
    unavailable or nothing matches (fail closed, never raise).
    """
    try:
        anchor = int(anchor_epoch)
    except (TypeError, ValueError):
        return {}
    try:
        by_track: dict[str, list[str]] = {}
        for t in tracks or []:
            if not isinstance(t, dict) or not isinstance(t.get("id"), str):
                continue
            for m in t.get("missing_to_100", []) or []:
                if (isinstance(m, dict)
                        and m.get("state") == "IN_FLIGHT"
                        and isinstance(m.get("id"), str)
                        and not m.get("started_at")):
                    by_track.setdefault(t["id"], []).append(m["id"])
        if not by_track:
            return {}
        raw = _run(["ps", "-ax", "-o", "etime=,command="], timeout=10)
        if not raw:
            return {}
        out: dict[str, int] = {}
        for line in raw.splitlines():
            parts = line.strip().split(None, 1)
            if len(parts) != 2:
                continue
            elapsed_s, cmd = parts
            if "muse" not in cmd or "--prompt-file" not in cmd:
                continue
            prompt = _PROMPT_FILE_RE.search(cmd)
            stem = Path(prompt.group(1)).stem if prompt else ""
            tid = (match_worktree_track(stem)
                   or match_worktree_track(cmd))
            if tid is None or tid not in by_track:
                continue
            elapsed = _parse_etime_seconds(elapsed_s)
            if elapsed is None or elapsed < 0:
                continue
            started = anchor - elapsed
            if started > anchor:
                continue
            for sid in by_track[tid]:
                if sid not in out or started < out[sid]:
                    out[sid] = started
        return out
    except Exception:
        return {}


def compute_gantt_schedule(tracks: list[dict], local_lm_slots: int = 12,
                           local_h_slots: int = 1, remote_x_slots: int = 3,
                           now: datetime.datetime | None = None,
                           past_records: list[dict] | None = None,
                           lookback_min: int | None = None,
                           calibration: dict | None = None,
                           live_started: dict | None = None) -> dict:
    """Schedule non-DONE, non-ISOLATED tracks' remaining slices onto lanes.

    Returns items with ``start_min``/``end_min``/``lane``/``is_critical``
    plus ``makespan_min``, ``total_work_min``, ``parallelism_factor`` and
    ``projected_done_utc`` anchored at ``now`` (generation time).

    Note [Gantt full-history]: when ``past_records`` (raw
    estimate-calibration records) is given, EVERY valid completed entry
    on/before the anchor becomes a ``past_items`` bar with ``state DONE``
    / ``is_past True`` at negative ``[start_min, end_min]`` offsets left
    of Now (records with an exact ``started_at`` land at
    ``[started_at, completed_at]``; otherwise full timestamps land at
    ``completed_at - actual_min`` and date-only stamps pack
    chronologically on their day, so the whole recorded history is
    visible by scrolling left). A positive ``lookback_min`` keeps the
    legacy ``[anchor - lookback, anchor]`` window instead; otherwise
    ``past_items`` is empty and ``lookback_min`` is 0. The returned
    ``lookback_min`` is the explicit window, or the oldest past bar's
    age under full history.

    When ``calibration`` (``collect_estimate_calibration`` output) is
    given, each future slice's estimate is scaled by its resource-class
    median ratio (See Note [Self-calibrating Gantt durations]); every
    item then carries ``raw_est_min`` alongside ``est_min`` and
    ``cal_factor``. Without calibration every factor is 1.0 and ``est_min``
    keeps its legacy raw value.

    IN_FLIGHT slices with a known start (explicit ``started_at`` on the
    slice, or a ``live_started`` slice-id -> started-epoch entry) span
    [started_at, max(now + 5m, started_at + est_min)] so active jobs
    straddle Now (See Note [Gantt live in-flight span]).
    """
    lm_n = max(1, int(local_lm_slots)) if isinstance(local_lm_slots, int) \
        and not isinstance(local_lm_slots, bool) else 12
    h_n = max(1, int(local_h_slots)) if isinstance(local_h_slots, int) \
        and not isinstance(local_h_slots, bool) else 1
    x_n = max(1, int(remote_x_slots)) if isinstance(remote_x_slots, int) \
        and not isinstance(remote_x_slots, bool) else 3
    lanes = {"lm": [f"Local-{i + 1}" for i in range(lm_n)],
             "h": [f"BuildLock-{i + 1}" for i in range(h_n)],
             "x": [f"Remote-{i + 1}" for i in range(x_n)]}
    if now is None:
        now = datetime.datetime.now(datetime.timezone.utc)
    if now.tzinfo is None:
        now = now.replace(tzinfo=datetime.timezone.utc)
    anchor = now.astimezone(datetime.timezone.utc).replace(second=0,
                                                           microsecond=0)
    anchor_epoch = int(anchor.timestamp())

    # Note [Gantt delivery scope]: DONE tracks contribute only past
    # completion bars (via past_records); ISOLATED tracks stay out of the
    # delivery schedule unless they own completed records; UNSTARTED tracks
    # (e.g. release-distribution) schedule right of their upstream
    # dependencies through the track-level barrier below.
    order_tracks = [t for t in tracks
                    if isinstance(t, dict)
                    and t.get("status") not in ("DONE", "ISOLATED")
                    and isinstance(t.get("id"), str)]
    nodes: dict[tuple[str, str], dict] = {}
    for t in order_tracks:
        tid = t["id"]
        pri = t.get("priority") if t.get("priority") in PRIORITIES else None
        for m in t.get("missing_to_100", []) or []:
            if not isinstance(m, dict) or not isinstance(m.get("id"), str):
                continue
            rc = m.get("resource_class")
            rc = rc if rc in RESOURCE_CLASSES else "L"
            raw = _gantt_est(m.get("est_min"))
            factor = _calibration_factor(calibration, rc)
            if raw > 0 and factor != 1.0:
                dur = max(5, int(round(raw * factor)))
            else:
                dur = raw
            nodes[(tid, m["id"])] = {
                "track_id": tid,
                "track_title": str(t.get("short_title") or t.get("title", tid)),
                "id": m["id"], "title": str(m.get("title", m["id"])),
                "state": m.get("state") if m.get("state") in STATES
                else "DEP_GATED",
                "dep": m.get("dep"), "priority": pri,
                "resource_class": rc, "raw_est_min": raw,
                "est_min": dur, "dur": dur,
                "cal_factor": round(factor, 2),
                "started_at": m.get("started_at"),
            }
    by_track: dict[str, list[tuple[str, str]]] = {}
    for key in nodes:
        by_track.setdefault(key[0], []).append(key)
    slice_ids: dict[str, list[tuple[str, str]]] = {}
    for key in nodes:
        slice_ids.setdefault(key[1], []).append(key)

    def _track_done_gate(tid: str) -> bool:
        for t in tracks:
            if isinstance(t, dict) and t.get("id") == tid:
                return t.get("status") == "DONE"
        return True

    # Note [Gantt honest dependencies]: READY_PARALLEL / IN_FLIGHT slices
    # with no slice-level `dep` run in parallel from t = 0; only DEP_GATED
    # slices without a slice-level `dep` inherit the track-level barrier.
    # See Note [Gantt scheduler].
    prereqs: dict[tuple[str, str], set[tuple[str, str]]] = {}
    for key, s in nodes.items():
        pre: set[tuple[str, str]] = set()
        dep = s["dep"]
        matched = False
        if isinstance(dep, str) and dep not in ("", "none"):
            same = (s["track_id"], dep)
            if same in nodes:
                pre.add(same)
                matched = True
            elif dep in slice_ids:
                pre.update(sorted(slice_ids[dep]))
                matched = True
        if not matched and s["state"] == "DEP_GATED":
            for t in order_tracks:
                if t.get("id") != s["track_id"]:
                    continue
                for d in t.get("depends_on", []) or []:
                    if not isinstance(d, str) or _track_done_gate(d):
                        continue
                    pre.update(by_track.get(d, []))
        pre.discard(key)
        prereqs[key] = pre
    succ: dict[tuple[str, str], set[tuple[str, str]]] = {k: set() for k in nodes}
    for key, pre in prereqs.items():
        for p in pre:
            if p in succ:
                succ[p].add(key)

    def _fanout(key: tuple[str, str]) -> int:
        seen: set[tuple[str, str]] = set()
        stack = list(succ.get(key, ()))
        while stack:
            cur = stack.pop()
            if cur in seen or cur not in nodes:
                continue
            seen.add(cur)
            stack.extend(succ.get(cur, ()))
        return len(seen)

    fanout = {k: _fanout(k) for k in nodes}

    def _rank(key: tuple[str, str]) -> tuple:
        s = nodes[key]
        pri = PRIORITY_RANK.get(s["priority"], 3) \
            if s["priority"] in PRIORITIES else 3
        return (0 if s["state"] == "IN_FLIGHT" else 1, pri,
                -fanout[key], -s["dur"], s["id"], s["track_id"])

    # Critical path (CPM) over the enforced edge set: Kahn topological order
    # with sorted-id tie-break; cyclic leftovers append in sorted order so
    # the analysis itself always terminates.
    indeg = {k: len(v) for k, v in prereqs.items()}
    zero = sorted(k for k, d in indeg.items() if d == 0)
    topo: list[tuple[str, str]] = []
    while zero:
        winner = zero.pop(0)
        topo.append(winner)
        for nxt in sorted(succ[winner]):
            indeg[nxt] -= 1
            if indeg[nxt] == 0:
                zero.append(nxt)
        zero.sort()
    for key in sorted(set(nodes) - set(topo)):
        topo.append(key)
    earliest = {k: 0 for k in nodes}
    for key in topo:
        for nxt in succ[key]:
            if earliest[nxt] < earliest[key] + nodes[key]["dur"]:
                earliest[nxt] = earliest[key] + nodes[key]["dur"]
    cpm_span = max([earliest[k] + nodes[k]["dur"] for k in nodes] or [0])
    latest = {k: cpm_span - nodes[k]["dur"] for k in nodes}
    for key in reversed(topo):
        for nxt in succ[key]:
            cand = latest[nxt] - nodes[key]["dur"]
            if latest[key] > cand:
                latest[key] = cand
    critical = {k: (latest[k] - earliest[k] <= 0) for k in nodes}

    # Note [Gantt priority scheduling]: serial schedule-generation scheme.
    # Every step advances to the earliest time t at which BOTH a ready
    # slice exists (earliest-ready time <= t, i.e. all prereqs complete)
    # AND its pool has a free lane, then schedules the highest-priority
    # such slice. IN_FLIGHT outranks READY_PARALLEL outranks DEP_GATED via
    # _rank (See Note [Gantt scheduler]).
    lane_free = {lane: 0 for pool in lanes.values() for lane in pool}
    completed: set[tuple[str, str]] = set()
    unscheduled = set(nodes)
    start_of: dict[tuple[str, str], int] = {}
    end_of: dict[tuple[str, str], int] = {}
    ready_of: dict[tuple[str, str], int] = {}
    lane_of: dict[tuple[str, str], str] = {}
    guard = len(nodes) * (len(nodes) + 2) + 8
    steps = 0
    while unscheduled and steps < guard:
        steps += 1
        ready = [k for k in unscheduled if prereqs[k] <= completed]
        if not ready:
            # Deterministic deadlock waiver: release the highest-priority
            # blocked slice's unmet prerequisites so scheduling ALWAYS
            # terminates (cycle-safe).
            blocked = min(unscheduled, key=_rank)
            prereqs[blocked] &= completed
            continue
        for key in ready:
            ready_of[key] = max([end_of[p] for p in prereqs[key]] or [0])
        slots = {key: max(ready_of[key], min(
            lane_free[lane] for lane in
            lanes[GANTT_POOL_OF[nodes[key]["resource_class"]]]))
            for key in ready}
        cur = min(slots.values())
        key = min((k for k in ready if ready_of[k] <= cur
                   and min(lane_free[lane] for lane in
                           lanes[GANTT_POOL_OF[nodes[k]["resource_class"]]])
                   <= cur), key=_rank)
        pool = GANTT_POOL_OF[nodes[key]["resource_class"]]
        lane = sorted(lane for lane in lanes[pool]
                      if lane_free[lane] <= cur)[0]
        dur = nodes[key]["dur"]
        start_of[key] = cur
        end_of[key] = cur + dur
        ready_of[key] = max([end_of[p] for p in prereqs[key]] or [0])
        lane_of[key] = lane
        lane_free[lane] = cur + dur
        completed.add(key)
        unscheduled.discard(key)

    items = []
    for key in sorted(nodes, key=lambda k: (start_of.get(k, 0),
                                            lane_of.get(k, ""),
                                            nodes[k]["id"])):
        s = nodes[key]
        st, en = start_of.get(key, 0), end_of.get(key, 0)
        items.append({
            "id": s["id"], "title": s["title"], "track_id": s["track_id"],
            "track_title": s["track_title"], "priority": s["priority"],
            "state": s["state"], "resource_class": s["resource_class"],
            "est_min": s["dur"], "raw_est_min": s["raw_est_min"],
            "cal_factor": s["cal_factor"],
            "start_min": st, "end_min": en,
            "ready_min": ready_of.get(key, 0),
            "lane": lane_of.get(key, lanes["lm"][0]),
            "is_critical": bool(critical[key]),
            "window": f"{_fmt_offset(st)} -> {_fmt_offset(en)}",
        })
    # See Note [Gantt live in-flight span]: known-start IN_FLIGHT bars
    # span [started_at, max(now + 5m, started_at + est)] so active jobs
    # straddle the red Now line. The explicit slice `started_at` wins
    # over the `live_started` ps map; future starts and bad map entries
    # keep the scheduled position (fail closed).
    live_map = live_started if isinstance(live_started, dict) else {}
    for it in items:
        if it.get("state") != "IN_FLIGHT":
            continue
        node = nodes.get((it.get("track_id"), it.get("id")), {})
        started = _parse_started_epoch(node.get("started_at"))
        if started is None:
            raw_live = live_map.get(it.get("id"))
            if isinstance(raw_live, bool):
                raw_live = None
            try:
                started = int(raw_live) if raw_live is not None else None
            except (TypeError, ValueError):
                started = None
        if started is None or started > anchor_epoch:
            continue
        s_min = (started - anchor_epoch) // 60
        try:
            dur = int(it.get("est_min", 0))
        except (TypeError, ValueError):
            continue
        e_min = max(5, s_min + max(0, dur))
        if e_min <= s_min:
            continue
        it["start_min"] = int(s_min)
        it["end_min"] = int(e_min)
        it["window"] = (f"{_fmt_past_offset(int(s_min))} -> "
                        f"{_fmt_past_offset(int(e_min))}")
    makespan = max([i["end_min"] for i in items] or [0])
    total = sum(i["est_min"] for i in items)
    parallel = round(total / makespan, 2) if makespan > 0 else 1.0
    done_at = anchor + datetime.timedelta(minutes=makespan)
    if lookback_min is None:
        lookback: int | None = None
    else:
        try:
            lookback = int(lookback_min)
        except (TypeError, ValueError):
            lookback = None
        if lookback is not None and lookback <= 0:
            lookback = 0
    past_items: list[dict] = []
    if isinstance(past_records, list) and past_records and lookback != 0:
        past_items = collect_past_work_items(
            past_records, anchor_epoch, lookback_min=lookback,
            lm_n=lm_n, h_n=h_n, x_n=x_n)
    if past_items and lookback is None:
        try:
            lookback = max(-int(p.get("start_min", 0)) for p in past_items)
        except (TypeError, ValueError):
            lookback = 0
    idle_gaps = [{"start_min": gs, "end_min": ge,
                  "duration_min": ge - gs,
                  "label": _fmt_idle_gap(ge - gs)}
                 for gs, ge in _gantt_idle_gaps(past_items)]
    return {
        "anchor_utc": anchor.strftime("%Y-%m-%d %H:%M UTC"),
        "anchor_epoch": anchor_epoch,
        "projected_done_utc": done_at.strftime("%Y-%m-%d %H:%M UTC"),
        "makespan_min": makespan,
        "total_work_min": total,
        "parallelism_factor": parallel,
        "slots": {"local_lm": lm_n, "local_h": h_n, "remote_x": x_n},
        "lanes": lanes["lm"] + lanes["h"] + lanes["x"],
        "items": items,
        "past_items": past_items,
        "idle_gaps": idle_gaps,
        "lookback_min": (lookback if lookback is not None else 0)
        if past_items else 0,
    }


# Note [Gantt full-history past work]: with lookback_min None (the
# default) EVERY valid estimate-calibration record completed on/before the
# anchor renders as a muted emerald DONE bar left of the soft-red Now
# line. Records carrying an exact ISO-8601 `started_at` land at
# [started_at, completed_at]; otherwise full timestamps land at
# [completed_at - actual_min, completed_at] and date-only "YYYY-MM-DD"
# stamps are packed deterministically in file order on their UTC day
# (past days forward from midnight, the anchor's own day ending exactly
# at Now), so every single record appears cleanly left of Now with zero
# overlap (greedy sub-row packing, Note [Gantt sub-rows]). A positive
# lookback_min keeps the legacy [anchor - lookback, anchor] window
# instead. Empty or malformed `completed_at` values fail closed (skipped,
# never a crash); a malformed `started_at` (or one past `completed_at`)
# falls back to [completed_at - actual_min, completed_at].
PAST_LOOKBACK_MIN = 360


def _parse_completed_epoch(value: object, anchor_epoch: int) -> int | None:
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)):
        try:
            number = float(value)
        except (TypeError, ValueError):
            return None
        if not math.isfinite(number):
            return None
        return int(number)
    if not isinstance(value, str):
        return None
    text = value.strip()
    if not text:
        return None
    if "T" in text:
        iso = text.replace("Z", "+00:00").replace("z", "+00:00")
        try:
            dt = datetime.datetime.fromisoformat(iso)
        except ValueError:
            return None
        if dt.tzinfo is None:
            dt = dt.replace(tzinfo=datetime.timezone.utc)
        try:
            return int(dt.timestamp())
        except (OverflowError, OSError, ValueError):
            return None
    try:
        day = datetime.datetime.strptime(text[:10], "%Y-%m-%d").date()
    except ValueError:
        return None
    try:
        anchor_day = datetime.datetime.fromtimestamp(
            int(anchor_epoch), tz=datetime.timezone.utc).date()
    except (TypeError, ValueError, OverflowError, OSError):
        return None
    if day == anchor_day:
        return int(anchor_epoch)
    try:
        midnight = datetime.datetime(day.year, day.month, day.day,
                                     tzinfo=datetime.timezone.utc)
    except ValueError:
        return None
    try:
        return int(midnight.timestamp())
    except (OverflowError, OSError, ValueError):
        return None


def _parse_started_epoch(value: object) -> int | None:
    """Parse an exact ISO-8601 ``started_at`` stamp to epoch seconds.

    Only full timestamps qualify (a bare ``YYYY-MM-DD`` carries no time
    of day and yields None so the caller falls back to ``actual_min``
    width). Naive stamps are read as UTC. Malformed input fails closed
    with None, never a raise.
    """
    if isinstance(value, bool):
        return None
    if not isinstance(value, str):
        return None
    text = value.strip()
    if not text or "T" not in text:
        return None
    iso = text.replace("Z", "+00:00").replace("z", "+00:00")
    try:
        dt = datetime.datetime.fromisoformat(iso)
    except ValueError:
        return None
    if dt.tzinfo is None:
        dt = dt.replace(tzinfo=datetime.timezone.utc)
    try:
        return int(dt.timestamp())
    except (OverflowError, OSError, ValueError):
        return None


def _fmt_past_offset(mins: int) -> str:
    mins = int(mins)
    if mins >= 0:
        return f"+{mins // 60}h{mins % 60:02d}m"
    back = -mins
    return f"-{back // 60}h{back % 60:02d}m"


def collect_past_work_items(records: list[dict] | None,
                            anchor_epoch: int,
                            lookback_min: int | None = None,
                            lm_n: int = 6, h_n: int = 1,
                            x_n: int = 2) -> list[dict]:
    """Map calibration records completed on/before the anchor to bars.

    With ``lookback_min`` None (the default) every valid record renders
    (full history, Note [Gantt full-history past work]); a positive int
    keeps the legacy ``[anchor - lookback, anchor]`` window with the lower
    clamp ``[-lookback, 0]``. Records with an exact ISO-8601 ``started_at``
    map to ``[started_at, completed_at]``; otherwise full timestamps map
    to ``[completed_at - actual_min, completed_at]`` and date-only stamps
    pack deterministically in file order on their UTC day (see Note).
    L/M pack across Local lanes, H pins to BuildLock-1, X packs across
    Remote lanes (deterministic first-fit). Malformed rows fail closed
    (skipped, never raise); a malformed ``started_at`` (or one past
    ``completed_at``) falls back to ``completed_at - actual_min``.
    """
    if lookback_min is None:
        lookback = None
    else:
        try:
            lookback = int(lookback_min)
        except (TypeError, ValueError):
            return []
        if lookback <= 0:
            return []
    try:
        anchor = int(anchor_epoch)
    except (TypeError, ValueError):
        return []
    try:
        anchor_day = datetime.datetime.fromtimestamp(
            anchor, tz=datetime.timezone.utc).date()
    except (TypeError, ValueError, OverflowError, OSError):
        return []
    try:
        lm_total = max(1, int(lm_n))
    except (TypeError, ValueError):
        lm_total = 6
    try:
        x_total = max(1, int(x_n))
    except (TypeError, ValueError):
        x_total = 2
    lm_lanes = [f"Local-{i + 1}" for i in range(lm_total)]
    x_lanes = [f"Remote-{i + 1}" for i in range(x_total)]
    if not isinstance(records, list):
        return []
    timed: list[dict] = []
    dated: dict[datetime.date, list[dict]] = {}
    for idx, rec in enumerate(records):
        if not isinstance(rec, dict):
            continue
        actual = _calib_number(rec.get("actual_min"))
        est = _calib_number(rec.get("est_min"))
        if actual is None or est is None or actual < 1 or est < 1:
            continue
        rclass = rec.get("resource_class")
        if rclass not in RESOURCE_CLASSES:
            continue
        slice_id = rec.get("slice_id")
        track_id = rec.get("track_id")
        if not isinstance(slice_id, str) or not slice_id:
            continue
        if not isinstance(track_id, str) or not track_id:
            continue
        base = {
            "id": slice_id, "track_id": track_id,
            "resource_class": rclass,
            "actual_min": int(actual), "est_min": int(est),
            "file_idx": idx,
        }
        raw_ts = rec.get("completed_at")
        if isinstance(raw_ts, str) and "T" not in raw_ts.strip():
            try:
                day = datetime.datetime.strptime(
                    raw_ts.strip()[:10], "%Y-%m-%d").date()
            except ValueError:
                continue
            if day > anchor_day:
                continue
            dated.setdefault(day, []).append(dict(base))
            continue
        completed = _parse_completed_epoch(raw_ts, anchor)
        if completed is None or completed > anchor:
            continue
        if lookback is not None and completed < anchor - lookback * 60:
            continue
        base["completed"] = completed
        # Note [Gantt exact started_at]: an exact ISO-8601 `started_at`
        # plots the bar at [started_at, completed_at]; malformed values
        # (or a start past completion) fall back to actual_min width.
        started = _parse_started_epoch(rec.get("started_at"))
        if started is not None and started <= completed:
            base["started"] = started
        timed.append(base)
    # Note [Gantt date-only packing]: date-only records carry no time of
    # day, so each UTC day packs its records (file order = chronological
    # tie-break) back-to-back ending at min(next midnight, anchor): the
    # anchor's own day ends exactly at Now, older days at their midnight.
    # Totals spilling past the day start simply extend left (still past),
    # never right of Now.
    pending: list[dict] = list(timed)
    for day in sorted(dated):
        group = sorted(dated[day], key=lambda p: p["file_idx"])
        try:
            midnight = int(datetime.datetime(
                day.year, day.month, day.day,
                tzinfo=datetime.timezone.utc).timestamp())
        except (OverflowError, OSError, ValueError):
            continue
        day_end = min(midnight + 86400, anchor)
        cursor = day_end - sum(p["actual_min"] for p in group) * 60
        for p in group:
            completed = cursor + p["actual_min"] * 60
            cursor = completed
            if lookback is not None and completed < anchor - lookback * 60:
                continue
            p["completed"] = completed
            pending.append(p)
    bars: list[dict] = []
    for p in pending:
        completed = p["completed"]
        end_min = (completed - anchor) // 60
        if end_min > 0:
            end_min = 0
        if p.get("started") is not None:
            try:
                start_min = (int(p["started"]) - anchor) // 60
            except (TypeError, ValueError):
                start_min = end_min - p["actual_min"]
        else:
            start_min = end_min - p["actual_min"]
        if lookback is not None:
            start_min = max(start_min, -lookback)
        if start_min >= end_min:
            continue
        bars.append({
            "id": p["id"], "track_id": p["track_id"],
            "resource_class": p["resource_class"],
            "actual_min": p["actual_min"], "est_min": p["est_min"],
            "start_min": int(start_min), "end_min": int(end_min),
        })
    bars.sort(key=lambda p: (p["start_min"], p["end_min"], p["id"]))
    lm_free = [-(10 ** 12)] * len(lm_lanes)
    x_free = [-(10 ** 12)] * len(x_lanes)
    out: list[dict] = []
    for p in bars:
        rc = p["resource_class"]
        if rc in ("L", "M"):
            idx = next((i for i, free in enumerate(lm_free)
                        if free <= p["start_min"]),
                       min(range(len(lm_free)),
                           key=lambda i: lm_free[i]))
            lane = lm_lanes[idx]
            lm_free[idx] = p["end_min"]
        elif rc == "H":
            lane = "BuildLock-1"
        else:
            idx = next((i for i, free in enumerate(x_free)
                        if free <= p["start_min"]),
                       min(range(len(x_free)),
                           key=lambda i: x_free[i]))
            lane = x_lanes[idx]
            x_free[idx] = p["end_min"]
        window = (f"{_fmt_past_offset(p['start_min'])} -> "
                  f"{_fmt_past_offset(p['end_min'])}")
        # Note [Gantt first-fit past lanes]: records arrive sorted by
        # (start_min, end_min, id) and each takes the lowest-index lane of
        # its pool whose bar already ended (L/M share Local lanes, H pins
        # BuildLock-1, X shares Remote lanes), so non-overlapping bars stay
        # dense on lane 1 instead of leaving sparse trailing lanes.
        past_stars, past_ratio = _est_stars(p["est_min"], p["actual_min"])
        out.append({
            "id": p["id"], "title": p["id"], "track_id": p["track_id"],
            "track_title": p["track_id"], "priority": "DONE",
            "state": "DONE", "resource_class": rc,
            "est_min": p["est_min"], "actual_min": p["actual_min"],
            "est_stars": past_stars, "est_ratio": past_ratio,
            "start_min": p["start_min"], "end_min": p["end_min"],
            "ready_min": p["start_min"], "lane": lane,
            "is_critical": False, "is_past": True, "window": window,
        })
    return out


# Note [Gantt git-log fallback]: ``estimate-calibration.json`` lags behind
# ``master`` whenever recent Batch/Slot/Lane slices land without a fresh
# calibration row, leaving a blank trailing hole between the last
# calibrated bar and Now. ``collect_git_log_fallback_items`` closes that
# hole honestly: recent ``master`` commits after the latest calibrated
# ``completed_at`` whose subject names real work (``Batch N Slot M`` /
# ``Slot N`` / ``Lane N``) become 15-minute ``git-log-fallback`` past bars
# (``actual_min`` 15, ``est_min`` 0, ``est_stars`` 0, first-fit packed onto
# the Local lanes). Dashboard-only refresh commits are excluded, and every
# fallback tooltip carries "(from git log; uncalibrated)".
_GITLOG_FALLBACK_SUBJECT_RE = re.compile(
    r"Batch \d+ Slot \w+|Slot\s*\w+|Lane \d+|"
    r"^(?:feat|fix|perf|refactor|test|dashboard|data|ui|chore|compiler|rts|llvm|clr|wasmgc)\(|"
    r"^(?:toolchain-|Suite35|W\d+|Wave \d+|cockpit-|variants:|stackage|flagship)",
    re.IGNORECASE)
_GITLOG_FALLBACK_SKIP_RE = re.compile(r"refresh|re-render", re.IGNORECASE)
_GITLOG_FALLBACK_WINDOW_MIN = 15
_GITLOG_FALLBACK_MAX_BARS = 40


def _collect_recent_remote_queue_past_items(
        anchor_epoch: int,
        existing_past: list[dict] | None,
        x_n: int = 2) -> list[dict]:
    """Supplement Gantt past bars with finished ``remote-queue.json`` jobs
    not yet ingested into ``estimate-calibration.json`` (never raises)."""
    qpath = Path("/tmp/jvm-ghc-events/remote-queue.json")
    if not qpath.is_file():
        return []
    try:
        raw = json.loads(qpath.read_text(encoding="utf-8"))
        jobs = raw.get("jobs", []) if isinstance(raw, dict) else []
    except (OSError, ValueError):
        return []
    have_ids = set()
    for it in existing_past or []:
        if isinstance(it, dict):
            for key in ("id", "title"):
                val = it.get(key)
                if val:
                    have_ids.add(str(val))
    x_total = max(1, int(x_n))
    x_lanes = [f"Remote-{i + 1}" for i in range(x_total)]
    out: list[dict] = []
    lane_idx = 0
    for j in jobs:
        if not isinstance(j, dict) or j.get("status") != "done":
            continue
        jid = str(j.get("id") or "").strip()
        if not jid or jid in have_ids:
            continue
        s_ep = j.get("started_at")
        f_ep = j.get("finished_at")
        if not isinstance(s_ep, (int, float)) or not isinstance(f_ep, (int, float)):
            continue
        s_ep_i, f_ep_i = int(s_ep), int(f_ep)
        if f_ep_i > anchor_epoch or f_ep_i < anchor_epoch - 24 * 3600:
            continue
        end_min = min(0, (f_ep_i - anchor_epoch) // 60)
        start_min = min(end_min - 1, (s_ep_i - anchor_epoch) // 60)
        dur = max(1, end_min - start_min)
        label = str(j.get("label") or jid).strip()
        host = str(j.get("host_affinity") or "").split(".")[0]
        lane = x_lanes[lane_idx % len(x_lanes)]
        lane_idx += 1
        out.append({
            "id": jid,
            "title": f"{jid}: {label}" + (f" [{host}]" if host else ""),
            "track_id": "remote-queue-live",
            "track_title": "remote-queue-live",
            "priority": "DONE",
            "resource_class": "X",
            "state": "DONE",
            "raw_est_min": 0,
            "est_min": 0,
            "actual_min": dur,
            "cal_factor": 1.0,
            "est_stars": 0,
            "est_ratio": None,
            "start_min": int(start_min),
            "end_min": int(end_min),
            "ready_min": int(start_min),
            "lane": lane,
            "is_critical": False,
            "is_past": True,
            "window": f"{_fmt_past_offset(int(start_min))} -> {_fmt_past_offset(int(end_min))}",
        })
    return out


def _git_log_fallback_cutoff(records: list[dict] | None,
                             anchor_epoch: int) -> int | None:
    """Latest calibrated ``completed_at`` epoch (None when unknown)."""
    latest: int | None = None
    for rec in records or []:
        if not isinstance(rec, dict):
            continue
        done = _parse_completed_epoch(rec.get("completed_at"), anchor_epoch)
        if done is None or done > anchor_epoch:
            continue
        if latest is None or done > latest:
            latest = done
    return latest


def collect_git_log_fallback_items(
        repo: Path,
        anchor_epoch: int,
        records: list[dict] | None,
        existing_past: list[dict] | None,
        lm_n: int = 6) -> list[dict]:
    """Uncalibrated trailing-gap bars from recent ``master`` commits.

    Returns ``[]`` (never raises) when calibration already covers HEAD, when
    ``git log`` is unavailable, or when no recent commit names real
    Batch/Slot/Lane work. Bars are first-fit packed onto the Local lanes
    considering *existing_past* occupancy so nothing overlaps.
    """
    try:
        anchor = int(anchor_epoch)
    except (TypeError, ValueError):
        return []
    cutoff = _git_log_fallback_cutoff(records, anchor)
    raw = _run(["git", "log", "-n", "80",
                "--format=%H%x1f%ct%x1f%s", "master"],
               cwd=repo, timeout=20)
    if not raw:
        return []
    have_ids = set()
    for it in existing_past or []:
        if isinstance(it, dict) and it.get("id"):
            have_ids.add(str(it["id"]))
    try:
        lm_total = max(1, int(lm_n))
    except (TypeError, ValueError):
        lm_total = 6
    lm_lanes = [f"Local-{i + 1}" for i in range(lm_total)]
    cands: list[dict] = []
    seen_subjects: set[str] = set()
    for line in raw.splitlines():
        parts = line.split("\x1f")
        if len(parts) != 3:
            continue
        full_sha, ct_raw = parts[0].strip(), parts[1].strip()
        subject = parts[2].strip()
        if not full_sha or not subject:
            continue
        try:
            ctime = int(ct_raw)
        except (TypeError, ValueError):
            continue
        if ctime > anchor:
            continue
        # Show commits newer than the latest calibrated timestamp OR within
        # the last 12h so a single recent remote-queue calibration row never
        # hides recent local commits on master (deduped by gitlog-<sha>).
        min_window = anchor - 12 * 3600
        eff_cutoff = min(cutoff, min_window) if cutoff is not None else min_window
        if ctime <= eff_cutoff:
            continue
        if not _GITLOG_FALLBACK_SUBJECT_RE.search(subject):
            continue
        low = subject.lower()
        if (("dashboard" in low and "refresh" in low)
                or low.startswith("dashboards: refresh")):
            continue
        if (_GITLOG_FALLBACK_SKIP_RE.search(subject)
                and "batch" not in low
                and "slot" not in low
                and "lane" not in low):
            continue
        short = full_sha[:9]
        key = f"gitlog-{short}"
        if key in have_ids or subject in seen_subjects:
            continue
        seen_subjects.add(subject)
        end_min = (ctime - anchor) // 60
        if end_min > 0:
            end_min = 0
        start_min = end_min - _GITLOG_FALLBACK_WINDOW_MIN
        if start_min >= end_min:
            continue
        cands.append({"id": key, "title": subject, "sha": short,
                      "start_min": int(start_min), "end_min": int(end_min)})
        if len(cands) >= _GITLOG_FALLBACK_MAX_BARS:
            break
    if not cands:
        return []
    cands.sort(key=lambda p: (p["start_min"], p["end_min"], p["id"]))
    # Note [B3 dict-backed lane index]: the old code tested ``lane not in
    # lm_lanes`` then ``lm_lanes.index(lane)`` per existing item — two O(L)
    # scans per item. One index dict serves both the membership test and
    # the lookup in O(1); lane names are unique by construction.
    lane_index = {lane: i for i, lane in enumerate(lm_lanes)}
    lane_free = [-(10 ** 12)] * len(lm_lanes)
    for it in existing_past or []:
        if not isinstance(it, dict):
            continue
        lane = it.get("lane")
        # ``isinstance`` first: the old ``in``-list test tolerated
        # unhashable lane values (they simply never matched).
        if not isinstance(lane, str) or lane not in lane_index:
            continue
        try:
            end = int(it.get("end_min", 0))
        except (TypeError, ValueError):
            continue
        idx = lane_index[lane]
        if end > lane_free[idx]:
            lane_free[idx] = end
    out: list[dict] = []
    for p in cands:
        idx = next((i for i, free in enumerate(lane_free)
                    if free <= p["start_min"]),
                   min(range(len(lane_free)),
                       key=lambda i: lane_free[i]))
        lane = lm_lanes[idx]
        lane_free[idx] = p["end_min"]
        window = (f"{_fmt_past_offset(p['start_min'])} -> "
                  f"{_fmt_past_offset(p['end_min'])}")
        out.append({
            "id": p["id"], "title": p["title"],
            "track_id": "git-log-fallback",
            "track_title": "git-log-fallback", "priority": "DONE",
            "state": "DONE", "resource_class": "L",
            "est_min": 0, "raw_est_min": 0,
            "actual_min": _GITLOG_FALLBACK_WINDOW_MIN,
            "est_stars": 0, "est_ratio": None,
            "cal_factor": 1.0,
            "start_min": p["start_min"], "end_min": p["end_min"],
            "ready_min": p["start_min"], "lane": lane,
            "is_critical": False, "is_past": True, "window": window,
            "source": "git-log-fallback", "sha": p["sha"],
        })
    return out


def priority_pill(priority: object) -> str:
    cls = PRIORITY_PILL_CLS.get(priority) if isinstance(priority, str) else None
    if cls is None:
        return ""
    tip = PRIORITY_TIPS.get(priority, f"Priority {priority}")
    return (f'<span class="pill {cls}" title="{_esc(tip)}">'
            f"{_esc(priority)}</span>")


def resource_pill(rclass: object, est_min: object) -> str:
    if rclass not in RESOURCE_CLASSES:
        return ""
    spec = RESOURCE_SPECS[rclass]
    est = (est_min if isinstance(est_min, int)
           and not isinstance(est_min, bool) and est_min > 0 else None)
    label = f"{rclass} · {est}m" if est is not None else str(rclass)
    tip = f"Resource class {rclass} · {spec}"
    if est is not None:
        tip += f" · ~{est} min"
    return (f'<span class="pill slate" title="{_esc(tip)}">'
            f"{_esc(label)}</span>")


def _node_pills_svg(x: int, y: int,
                    pills: tuple[tuple[str, str, str, str, str], ...]
                    ) -> tuple[str, int]:
    """Compact SVG pill badges; returns (fragment, total width)."""
    parts = []
    cx = x
    for label, bg, fg, bd, tip in pills:
        w = int(len(label) * 6.2 + 16)
        parts.append(
            f'<g><title>{_esc(tip)}</title>'
            f'<rect x="{cx}" y="{y}" width="{w}" height="15" rx="7.5" ry="7.5"'
            f' fill="{bg}" stroke="{bd}" stroke-width="1"/>'
            f'<text x="{cx + w / 2:.1f}" y="{y + 11}" font-size="8.5"'
            f' font-weight="700" fill="{fg}" text-anchor="middle"'
            f' letter-spacing="0.03em">{_esc(label)}</text></g>')
        cx += w + 5
    return "".join(parts), (cx - x - 5) if pills else 0


def build_context(repo: Path, probe: bool,
                  tracks_rel: Path = TRACKS_REL,
                  remotes_rel: Path = REMOTES_REL) -> dict:
    generated_dt = datetime.datetime.now(datetime.timezone.utc).replace(
        second=0, microsecond=0)
    generated = generated_dt.strftime("%Y-%m-%d %H:%M UTC")
    perf = collect_perf(repo)
    pixel = collect_pixel(repo)
    islands = collect_islands(repo)
    todo = collect_todo(repo)
    flags = collect_flags(repo)
    commits = collect_commits(repo)
    worktrees = collect_worktrees(repo)
    remotes = collect_remotes(repo, probe, cache_rel=remotes_rel)
    tracks = load_tracks(repo, tracks_rel=tracks_rel)
    errors = validate_tracks(tracks)
    if errors:
        raise ValueError("track validation failed:\n- " + "\n- ".join(errors))
    ctx = {
        "generated_utc": generated, "perf": perf, "pixel": pixel,
        "islands": islands, "consolidation": collect_consolidation(repo),
        "todo": todo, "flags": flags,
        "commits": commits, "worktrees": worktrees, "remotes": remotes,
        "remote_fleet_linux9": collect_remote_fleet_linux9(),
        "queue": _queue_snapshot_for_render(repo),
        "activity_signals": collect_activity_signals(),
        "pixel_series": collect_pixel_series(repo),
        "flag_series": collect_flag_series(repo),
        "todo_series": collect_todo_series(repo),
        "ecosystem": collect_ecosystem(repo),
    }
    ctx["tracks"] = enrich_tracks(tracks, ctx)
    # Lane 59: promote UNSTARTED TODO items with live ground-truth evidence
    # (See Note [Ground-truth reconciliation]); TODO.md prose is untouched.
    _evidence = collect_ground_truth_evidence(repo, ctx["tracks"])
    _reconciled, _promoted = reconcile_todo_with_ground_truth(
        ctx["todo"]["open_items"], _evidence)
    ctx["todo"]["open_items"] = _reconciled
    ctx["ground_truth_promoted"] = _promoted
    ctx["ground_truth_audit"] = build_ground_truth_audit(
        repo, ctx["tracks"], ctx["todo"]["open_items"], _promoted)
    ctx["capacity"] = capacity_summary(ctx["tracks"])
    ctx["calibration"] = collect_estimate_calibration(repo)
    try:
        calib_raw = json.loads(
            (repo / CALIB_REL).read_text(encoding="utf-8"))
        past_records = calib_raw.get("records") \
            if isinstance(calib_raw, dict) else None
        if not isinstance(past_records, list):
            past_records = None
    except (OSError, ValueError):
        past_records = None
    anchor_epoch = int(generated_dt.replace(
        tzinfo=datetime.timezone.utc).timestamp())
    ctx["gantt"] = compute_gantt_schedule(
        ctx["tracks"], now=generated_dt, past_records=past_records,
        calibration=ctx["calibration"],
        live_started=live_in_flight_started(ctx["tracks"], anchor_epoch))
    # Lane 69: auto-fill the trailing gap before Now with honest
    # uncalibrated git-log-fallback bars (See Note [Gantt git-log
    # fallback]) so calibration lag never leaves an 8-hour blank hole.
    try:
        _fallback = collect_git_log_fallback_items(
            repo, anchor_epoch, past_records,
            ctx["gantt"].get("past_items"))
    except Exception:
        _fallback = []
    try:
        _rq_past = _collect_recent_remote_queue_past_items(
            anchor_epoch, ctx["gantt"].get("past_items"))
    except Exception:
        _rq_past = []
    if _fallback or _rq_past:
        ctx["gantt"]["past_items"].extend(_fallback)
        ctx["gantt"]["past_items"].extend(_rq_past)
        try:
            ctx["gantt"]["lookback_min"] = max(
                -int(p.get("start_min", 0))
                for p in ctx["gantt"]["past_items"])
        except (TypeError, ValueError):
            pass
        ctx["gantt"]["idle_gaps"] = [
            {"start_min": gs, "end_min": ge,
             "duration_min": ge - gs,
             "label": _fmt_idle_gap(ge - gs)}
            for gs, ge in _gantt_idle_gaps(ctx["gantt"]["past_items"])]
    counts = Counter()
    for t in ctx["tracks"]:
        for m in t.get("missing_to_100", []):
            if t.get("status") != "ISOLATED":
                counts[m.get("state", "")] += 1
    incomplete = sum(
        1 for t in ctx["tracks"]
        if t.get("status") != "ISOLATED"
        and (t.get("engine_pct", 0) < 100 or t.get("prod_pct", 0) < 100))
    ctx["breakdown"] = {
        "in_flight": counts.get("IN_FLIGHT", 0),
        "ready_parallel": counts.get("READY_PARALLEL", 0),
        "dep_gated": counts.get("DEP_GATED", 0),
        "incomplete_tracks": incomplete,
    }
    return ctx


# ---------------------------------------------------------------------------
# HTML rendering
# ---------------------------------------------------------------------------

CSS = """:root {
  --bg-page: #f8fafc;
  --bg-surface: #ffffff;
  --bg-subtle: #f1f5f9;
  --bg-hover: #f8fafc;
  --border-hairline: #e2e8f0;
  --border-strong: #cbd5e1;
  --text-primary: #0f172a;
  --text-secondary: #475569;
  --text-muted: #64748b;
  --accent-engine: #0d9488;
  --accent-prod: #2563eb;
  --accent-complete: #16a34a;
  --accent-active: #d97706;
  --accent-blocked: #dc2626;
  --accent-isolated: #7c3aed;
  --pill-green-bg: #dcfce7; --pill-green-fg: #166534; --pill-green-bd: #bbf7d0;
  --pill-blue-bg: #dbeafe;  --pill-blue-fg: #1e40af;  --pill-blue-bd: #bfdbfe;
  --pill-amber-bg: #fef3c7; --pill-amber-fg: #92400e; --pill-amber-bd: #fde68a;
  --pill-slate-bg: #f1f5f9; --pill-slate-fg: #334155; --pill-slate-bd: #cbd5e1;
  --pill-violet-bg: #ede9fe;--pill-violet-fg: #5b21b6;--pill-violet-bd: #ddd6fe;
  --shadow-card: 0 1px 2px rgba(15, 23, 42, 0.04);
}
[data-theme="dark"] {
  --bg-page: #0b1120;
  --bg-surface: #111827;
  --bg-subtle: #0f172a;
  --bg-hover: #1e293b;
  --border-hairline: #1f2937;
  --border-strong: #334155;
  --text-primary: #f1f5f9;
  --text-secondary: #cbd5e1;
  --text-muted: #94a3b8;
  --accent-engine: #14b8a6;
  --accent-prod: #3b82f6;
  --accent-complete: #22c55e;
  --accent-active: #f59e0b;
  --accent-blocked: #ef4444;
  --accent-isolated: #a78bfa;
  --pill-green-bg: rgba(34,197,94,0.14);  --pill-green-fg: #86efac;  --pill-green-bd: rgba(34,197,94,0.32);
  --pill-blue-bg: rgba(59,130,246,0.14);  --pill-blue-fg: #93c5fd;   --pill-blue-bd: rgba(59,130,246,0.32);
  --pill-amber-bg: rgba(245,158,11,0.14); --pill-amber-fg: #fcd34d;  --pill-amber-bd: rgba(245,158,11,0.32);
  --pill-slate-bg: rgba(148,163,184,0.12);--pill-slate-fg: #cbd5e1;  --pill-slate-bd: rgba(148,163,184,0.26);
  --pill-violet-bg: rgba(167,139,250,0.14);--pill-violet-fg:#ddd6fe; --pill-violet-bd: rgba(167,139,250,0.32);
  --shadow-card: none;
}
* { box-sizing: border-box; }
body { margin: 0; background: var(--bg-page); color: var(--text-primary);
  font-family: system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
  font-size: 14px; line-height: 1.45; }
.mono, .k-val, td.num, .sha, .pct, .ratio { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.shell { max-width: 1440px; margin: 0 auto; padding: 20px 24px 36px; box-sizing: border-box; }
header.topbar { display: flex; justify-content: space-between; align-items: flex-end; gap: 16px;
  border-bottom: 1px solid var(--border-hairline); padding-bottom: 14px; margin-bottom: 18px; flex-wrap: wrap; }
header.topbar h1 { font-size: 22px; font-weight: 700; letter-spacing: -0.015em; margin: 0 0 4px; }
header.topbar .sub { color: var(--text-muted); font-size: 13px; margin: 2px 0 0; }
header.topbar .meta { color: var(--text-muted); font-size: 13px; margin: 4px 0 0;
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.nav { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; flex: 1 1 auto; }
.nav a, .nav button { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 5px 12px; font-size: 12px;
  text-decoration: none; cursor: pointer; font-family: inherit; }
.nav a:hover, .nav button:hover { background: var(--bg-hover); color: var(--text-primary); }
section h2 { font-size: 13px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.05em;
  color: var(--text-secondary); margin: 26px 0 10px; display: flex; justify-content: space-between;
  align-items: baseline; gap: 12px; }
section h2 .side { font-weight: 400; text-transform: none; letter-spacing: 0; font-size: 12px;
  color: var(--text-muted); }
.kpi-grid { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 12px; }
@media (max-width: 960px) { .kpi-grid { grid-template-columns: repeat(2, 1fr); } }
.card { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 14px 16px; box-shadow: var(--shadow-card); }
.k-label { font-size: 11px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin-bottom: 6px; }
.k-val { font-size: 24px; font-weight: 700; line-height: 1.15; font-variant-numeric: tabular-nums; }
.k-sub { font-size: 12px; color: var(--text-secondary); margin-top: 4px; font-variant-numeric: tabular-nums; }
.bar { height: 6px; background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 3px; overflow: hidden; margin-top: 8px; }
.bar > i { display: block; height: 100%; border-radius: 2px; }
.bar.engine > i { background: var(--accent-engine); }
.bar.prod > i { background: var(--accent-prod); }
.bar.prod.complete > i, .bar.retire > i { background: var(--accent-complete); }
.segbar { display: flex; height: 8px; border-radius: 4px; overflow: hidden; margin-top: 8px;
  border: 1px solid var(--border-hairline); }
.segbar > i { display: block; height: 100%; }
/* Note [Executive KPI sparklines]: every top-strip card carries one inline
   ``<svg class="spark">`` (zero external assets, zero emoji). The stroke
   follows ``currentColor`` so light/dark themes recolor it via CSS only;
   ``.up`` (improving) vs ``.down`` (regressing) flips the color. A crisp
   2px endpoint dot marks the latest value; ``<title>`` carries the hover
   summary for accessibility. */
.spark { display: block; margin-top: 8px; }
.spark polyline { fill: none; stroke: currentColor; stroke-width: 1.5;
  stroke-linejoin: round; stroke-linecap: round; }
.spark circle { fill: currentColor; }
.spark.up { color: #16a34a; }
.spark.down { color: #d97706; }
[data-theme="dark"] .spark.up { color: #22c55e; }
[data-theme="dark"] .spark.down { color: #f59e0b; }
.split { display: grid; grid-template-columns: minmax(0, 1.15fr) minmax(0, 0.85fr); gap: 16px; }
.split > .card { min-width: 0; overflow: hidden; }
@media (max-width: 960px) { .split { grid-template-columns: 1fr; } }
h3.block { font-size: 12px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin: 14px 0 8px; }
h3.block:first-child { margin-top: 0; }
table { border-collapse: collapse; width: 100%; font-size: 12.5px; }
th { font-size: 11px; text-transform: uppercase; letter-spacing: 0.04em; color: var(--text-muted);
  text-align: left; padding: 6px 8px; border-bottom: 1px solid var(--border-strong); }
td { padding: 6px 8px; border-bottom: 1px solid var(--border-hairline); vertical-align: top; }
td.num, th.num { text-align: right; font-variant-numeric: tabular-nums; }
tr:last-child td { border-bottom: 0; }
.pill { display: inline-block; font-size: 11px; font-weight: 600; border-radius: 999px;
  padding: 1px 9px; border: 1px solid; white-space: nowrap; }
.pill.green { background: var(--pill-green-bg); color: var(--pill-green-fg); border-color: var(--pill-green-bd); }
.pill.blue { background: var(--pill-blue-bg); color: var(--pill-blue-fg); border-color: var(--pill-blue-bd); }
.pill.amber { background: var(--pill-amber-bg); color: var(--pill-amber-fg); border-color: var(--pill-amber-bd); }
.pill.slate { background: var(--pill-slate-bg); color: var(--pill-slate-fg); border-color: var(--pill-slate-bd); }
.pill.violet { background: var(--pill-violet-bg); color: var(--pill-violet-fg); border-color: var(--pill-violet-bd); }
.dot { display: inline-block; width: 8px; height: 8px; border-radius: 50%; margin-right: 6px;
  vertical-align: baseline; }
.dot.g { background: var(--accent-complete); } .dot.a { background: var(--accent-active); }
.dot.r { background: var(--accent-blocked); } .dot.s { background: var(--text-muted); }
.dot.v { background: var(--accent-isolated); }
/* Note [Remote Build Queue panel]: compact live queue beside the remote-host
   cards. ``.remote-grid`` holds one ``.remote-card`` per host and a status
   table repeats each host as a row (both carrying ``data-remote-host`` so
   the live cockpit client can patch host status and the queue panel in
   place over SSE with zero full-page flicker). The queue pills reuse the
   shared ``.pill`` tokens; no new accent colors. */
.remote-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr));
  gap: 8px; margin: 8px 0 4px; }
.remote-card { border: 1px solid var(--border-hairline); border-radius: 8px;
  padding: 8px 10px; background: var(--bg-subtle); }
.remote-card-row { display: flex; align-items: center; gap: 10px; }
.remote-card-meta { flex: 1 1 auto; min-width: 0; }
.remote-card .host { font-size: 12px; font-weight: 600; display: block; margin-bottom: 4px; }
.remote-disk-wheel { flex: 0 0 auto; display: flex; flex-direction: column; align-items: center;
  min-width: 48px; }
.disk-ring { width: 40px; height: 40px; display: block; }
.disk-ring-bg { fill: none; stroke: var(--border-hairline); stroke-width: 4.5; }
.disk-ring-arc { fill: none; stroke-width: 4.5; stroke-linecap: round;
  transform: rotate(-90deg); transform-origin: 20px 20px; transition: stroke-dashoffset 0.25s ease; }
.remote-disk-wheel[data-disk-level="ok"] .disk-ring-arc { stroke: var(--accent-complete); }
.remote-disk-wheel[data-disk-level="warn"] .disk-ring-arc { stroke: var(--accent-active); }
.remote-disk-wheel[data-disk-level="crit"] .disk-ring-arc { stroke: var(--accent-blocked); }
.remote-disk-wheel[data-disk-level="unknown"] .disk-ring-arc { stroke: var(--border-strong); }
.disk-ring-pct { font-size: 9.5px; font-weight: 700; fill: var(--text-primary);
  font-family: var(--font-mono, monospace); text-anchor: middle; dominant-baseline: central; }
.disk-free-lbl { font-size: 9.5px; color: var(--text-muted); margin-top: 2px; white-space: nowrap; }
.remote-disk-wheel[data-disk-level="crit"] .disk-free-lbl { color: var(--accent-blocked); font-weight: 600; }
.remote-state-pill { display: inline-block; font-size: 11px; font-weight: 600;
  border-radius: 999px; padding: 1px 9px; border: 1px solid; white-space: nowrap; }
.remote-state-pill.green { background: var(--pill-green-bg); color: var(--pill-green-fg);
  border-color: var(--pill-green-bd); }
.remote-state-pill.blue { background: var(--pill-blue-bg); color: var(--pill-blue-fg);
  border-color: var(--pill-blue-bd); }
.remote-state-pill.amber { background: var(--pill-amber-bg); color: var(--pill-amber-fg);
  border-color: var(--pill-amber-bd); }
.remote-state-pill.slate { background: var(--pill-slate-bg); color: var(--pill-slate-fg);
  border-color: var(--pill-slate-bd); }
.remote-detail { font-size: 11.5px; color: var(--text-muted); margin-top: 4px;
  overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
#remote-queue-panel .queue-pills { display: flex; gap: 8px; flex-wrap: wrap; margin: 8px 0; }
/* Note [Job log viewer] (Lane 81): compact Log buttons on Active and
   Last-5-Completed rows open the shared #jobLogModal viewer. */
.q-log-btn, .q-inv-btn, .queue-cancel { border: 1px solid var(--border-strong); background: var(--bg-subtle);
  color: var(--text-secondary); border-radius: 6px; padding: 1px 8px;
  font-size: 11.5px; font-weight: 600; cursor: pointer; font-family: inherit;
  margin-left: 6px; white-space: nowrap; }
.q-log-btn:hover, .q-inv-btn:hover, .queue-cancel:hover { background: var(--bg-hover); color: var(--text-primary); }
#remote-queue-panel th, #remote-queue-panel td { white-space: nowrap; vertical-align: middle; }
#remote-queue-panel td.q-job { max-width: 420px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
#remote-queue-panel td.q-status { white-space: nowrap; }
.feed { list-style: none; margin: 0; padding: 0; }
.feed li { display: flex; gap: 8px; align-items: baseline; padding: 5px 0;
  border-bottom: 1px solid var(--border-hairline); font-size: 12.5px; }
.feed li:last-child { border-bottom: 0; }
.feed .sha { color: var(--text-muted); font-size: 12px; flex: 0 0 auto; }
.feed .when { color: var(--text-muted); font-size: 12px; white-space: nowrap; flex: 0 0 auto; }
.feed .pill { flex: 0 0 auto; }
.feed li.commit-row { min-width: 0; overflow: hidden; }
.feed .subj { flex: 1 1 auto; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
/* Note [Live Activity and Signals Log (Lane 101)]: compact card with
   filter chips (All | Commits | Jobs | Signals) and a scrolling list.
   Crisp CSS kind dots only (commit green, job amber, signal red; no
   emoji). Static rows render for ``file://``; the live cockpit client
   prepends ``/api/activity`` rows and ``event: activity`` diffs by id. */
.activity-filters { display: flex; gap: 6px; flex-wrap: wrap; margin: 8px 0; }
.activity-filters button { border: 1px solid var(--border-strong);
  background: var(--bg-surface); color: var(--text-secondary);
  border-radius: 999px; padding: 3px 12px; font-size: 12px; font-weight: 600;
  cursor: pointer; font-family: inherit; }
.activity-filters button:hover { background: var(--bg-hover);
  color: var(--text-primary); }
.activity-filters button.on { background: var(--text-primary);
  color: var(--bg-page); border-color: var(--text-primary); }
#activity-list { list-style: none; margin: 0; padding: 0; max-height: 340px;
  overflow-y: auto; }
#activity-list li { display: flex; gap: 8px; align-items: baseline;
  padding: 5px 0; border-bottom: 1px solid var(--border-hairline);
  font-size: 12.5px; min-width: 0; }
#activity-list li:last-child { border-bottom: 0; }
#activity-list .act-text { flex: 1 1 auto; min-width: 0; overflow: hidden;
  text-overflow: ellipsis; white-space: nowrap; }
#activity-list .act-when { color: var(--text-muted); font-size: 11.5px;
  white-space: nowrap; flex: 0 0 auto;
  font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
.act-dot { display: inline-block; width: 8px; height: 8px; border-radius: 50%;
  flex: 0 0 auto; background: var(--text-muted); }
.act-dot.commit { background: var(--accent-complete); }
.act-dot.job { background: var(--accent-active); }
.act-dot.signal { background: var(--accent-blocked); }
#commit-tip { position: fixed; display: none; z-index: 50; max-width: 520px;
  background: var(--bg-surface); color: var(--text-primary);
  border: 1px solid var(--border-strong); border-radius: 8px; padding: 10px 12px;
  box-shadow: 0 8px 24px rgba(15, 23, 42, 0.18); font-size: 12px; pointer-events: none; }
#commit-tip .ct-meta { display: flex; gap: 8px; align-items: center; flex-wrap: wrap;
  color: var(--text-muted); font-size: 11px; margin-bottom: 6px;
  font-variant-numeric: tabular-nums; }
#commit-tip .ct-subj { font-weight: 650; margin-bottom: 6px; }
#commit-tip pre { white-space: pre-wrap; font-size: 11.5px; margin: 0; max-width: 520px;
  color: var(--text-secondary);
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace; }
.gantt-card { margin-top: 0; position: relative; overflow: visible; }
.gantt-flex { display: flex; align-items: stretch; }
.gantt-labels-svg { flex: 0 0 auto; }
.gantt-scroll-viewport { overflow-x: auto; overflow-y: hidden; flex: 1 1 auto; min-width: 0; }
.gantt-timeline-svg { display: block; overflow: visible; }
.gantt-xtick text { text-anchor: start; font-size: 11px; fill: var(--text-muted);
  font-variant-numeric: tabular-nums; }
.gantt-midnight-label { font-size: 10px; fill: var(--text-muted);
  font-variant-numeric: tabular-nums; }
@keyframes gantt-sparkle { 0%, 100% { opacity: 0.35; transform: scale(0.7); }
  50% { opacity: 1; transform: scale(1.15); } }
.gantt-sparkle { animation: gantt-sparkle 2.6s ease-in-out infinite;
  transform-box: fill-box; transform-origin: center; }
@media (prefers-reduced-motion: reduce) { .gantt-sparkle { animation: none; } }
.gantt-bar-crown { overflow: visible; }
.gantt-bar { cursor: pointer; vector-effect: non-scaling-stroke; }
.gantt-bar-label { transform-box: fill-box; transform-origin: left center;
  transform: scale(var(--gantt-inv-x, 1), 1); }
.gantt-dep { fill: none; stroke: var(--text-muted); stroke-width: 1; opacity: 0.35;
  vector-effect: non-scaling-stroke; }
.gantt-dep:hover { opacity: 0.9; stroke: var(--text-primary); }
.gantt-wait { fill: none; stroke: var(--accent-active); stroke-width: 1.1; opacity: 0.45;
  vector-effect: non-scaling-stroke; }
.gantt-wait:hover { opacity: 0.9; stroke: var(--accent-active); }
.gantt-now, .gantt-midnight-line { vector-effect: non-scaling-stroke; }
/* Note [Gantt golden estimation stars]: completed-bar accuracy stars are
   bright golden-yellow (#FACC15 fill / #FDE047 pale-gold unfilled) with a
   crisp warm-gold #CA8A04 stroke -- never amber-orange. */
.est-star { fill: #FACC15; stroke: #CA8A04; stroke-width: 0.6; }
[data-theme="dark"] .est-star { fill: #FACC15; stroke: #CA8A04; }
.est-star-unfilled { fill: #FDE047; fill-opacity: 0.28; stroke: #CA8A04;
  stroke-opacity: 0.65; stroke-width: 0.6; }
.gantt-idle-label { font-size: 10.5px; fill: var(--text-muted); font-variant-numeric: tabular-nums; }
.est-legend { display: inline-flex; align-items: center; }
.gb-flight { fill: #10b981; } .gb-p0 { fill: #f59e0b; }
.gb-p1 { fill: #0ea5e9; } .gb-p2 { fill: #64748b; }
.gb-done { fill: var(--accent-complete); fill-opacity: 0.55;
  stroke: var(--accent-complete); stroke-width: 1; }
[data-theme="dark"] .gb-flight { fill: #34d399; }
[data-theme="dark"] .gb-p0 { fill: #fbbf24; }
[data-theme="dark"] .gb-p1 { fill: #38bdf8; }
[data-theme="dark"] .gb-p2 { fill: #94a3b8; }
.gantt-axis { font-size: 11px; fill: var(--text-muted); font-variant-numeric: tabular-nums; }
.gantt-lane-label { font-size: 11.5px; fill: var(--text-secondary); font-variant-numeric: tabular-nums; }
.gantt-bar-label { font-size: 11px; font-weight: 600; fill: #ffffff; pointer-events: none; }
.nav .theme-toggle { margin-left: auto; display: inline-flex; align-items: center;
  justify-content: center; width: 30px; height: 28px; padding: 0; }
.ico-sun { display: none; } [data-theme="dark"] .ico-sun { display: block; }
[data-theme="dark"] .ico-moon { display: none; }
[data-theme="dark"] .gantt-bar-label { fill: #0b1120; }
#gantt-tip { position: fixed; display: none; z-index: 50; max-width: 520px;
  background: var(--bg-surface); color: var(--text-primary);
  border: 1px solid var(--border-strong); border-radius: 8px; padding: 10px 12px;
  box-shadow: 0 8px 24px rgba(15, 23, 42, 0.18); font-size: 12px; pointer-events: none; }
#gantt-tip .ct-meta { display: flex; gap: 8px; align-items: center; flex-wrap: wrap;
  color: var(--text-muted); font-size: 11px; margin: 6px 0;
  font-variant-numeric: tabular-nums; }
#gantt-tip .ct-subj { font-weight: 650; }
#gantt-tip .mono { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.controls { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; margin-bottom: 10px; }
.controls button { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 4px 12px; font-size: 12px;
  cursor: pointer; font-family: inherit; font-variant-numeric: tabular-nums; }
.controls button.on { background: var(--text-primary); color: var(--bg-surface);
  border-color: var(--text-primary); }
.controls input { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-primary); border-radius: 6px; padding: 5px 10px; font-size: 12px;
  font-family: inherit; min-width: 280px; }
.gantt-zoom { gap: 6px; margin: -2px 0 10px; }
.gantt-zoom button { min-width: 32px; padding: 4px 10px; }
.gantt-zoom button.wide { min-width: 44px; }
/* Note [Gantt split panes]: the pinned ``.gantt-labels-svg`` never scales
   (no counter-scale rule touches it); only text/markers inside the X-zoomed
   ``.gantt-timeline-svg`` are counter-scaled back to stay crisp. */
#gantt-lane .gantt-timeline-svg text, #gantt-track .gantt-timeline-svg text,
#gantt-lane .gantt-timeline-svg .est-stars,
#gantt-track .gantt-timeline-svg .est-stars {
  transform-box: fill-box; transform-origin: left center;
  transform: scaleX(var(--gantt-inv-x, 1));
}
#ganttZoomLabel { display: inline-block; min-width: 44px; text-align: center;
  font-size: 12px; color: var(--text-secondary);
  font-variant-numeric: tabular-nums; }
.legend { margin-left: auto; font-size: 12px; color: var(--text-muted); display: flex; gap: 12px; }
.sw { display: inline-block; width: 10px; height: 10px; border-radius: 2px; margin-right: 5px;
  vertical-align: baseline; }
.track-head { display: grid;
  grid-template-columns: minmax(180px,1.5fr) 110px 96px 96px minmax(150px,1.4fr) minmax(160px,1.5fr) 20px;
  gap: 12px; align-items: center; padding: 6px 14px; font-size: 11px; font-weight: 600;
  text-transform: uppercase; letter-spacing: 0.04em; color: var(--text-muted); }
.track-head .r { text-align: right; }
details.track-row { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 8px; margin-bottom: 8px; box-shadow: var(--shadow-card); }
details.track-row > summary { list-style: none; cursor: pointer; display: grid;
  grid-template-columns: minmax(180px,1.5fr) 110px 96px 96px minmax(150px,1.4fr) minmax(160px,1.5fr) 20px;
  gap: 12px; align-items: center; padding: 11px 14px; font-size: 12.5px; }
details.track-row > summary::-webkit-details-marker { display: none; }
details.track-row > summary:hover { background: var(--bg-hover); border-radius: 8px; }
details.track-row[open] > summary { border-radius: 8px 8px 0 0; }
.t-title { font-weight: 600; color: var(--text-primary); }
.t-tags { font-size: 11px; color: var(--text-muted); font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
a.muse-log-btn { color: var(--text-muted); text-decoration: underline dotted var(--border-strong);
  text-underline-offset: 2px; cursor: pointer; }
a.muse-log-btn:hover { color: var(--text-primary); text-decoration: underline solid; }
.t-num { font-variant-numeric: tabular-nums; text-align: right; font-weight: 600; }
.t-ev { font-size: 12px; color: var(--text-secondary); font-variant-numeric: tabular-nums; }
.t-blocker { font-size: 12px; color: var(--text-secondary); }
.chev { color: var(--text-muted); text-align: right; display: inline-block; transition: transform 0.12s ease; }
details.track-row[open] > summary .chev { transform: rotate(90deg); color: var(--text-primary); }
.drawer { display: grid; grid-template-columns: 1fr 1.15fr 0.85fr; gap: 16px; background: var(--bg-subtle);
  border-top: 1px solid var(--border-hairline); padding: 12px 16px; border-radius: 0 0 8px 8px; }
@media (max-width: 960px) { .drawer { grid-template-columns: 1fr; }
  .track-head { display: none; }
  details.track-row > summary { grid-template-columns: 1fr 110px 20px; } }
.drawer h4 { font-size: 11px; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin: 0 0 6px; }
.drawer ul { margin: 0; padding-left: 16px; font-size: 12.5px; }
.drawer li { margin-bottom: 4px; }
.drawer code { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 12px; background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 4px; padding: 0 5px; }
.audit-strip { font-size: 12px; color: var(--text-secondary); background: var(--bg-surface);
  border: 1px solid var(--border-hairline); border-radius: 8px; padding: 8px 14px; margin-bottom: 10px;
  font-variant-numeric: tabular-nums; }
.dep-section .card-wrap { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 12px 14px; box-shadow: var(--shadow-card); }
.dnode { cursor: pointer; }
.dnode .dt, .dnode .dm { pointer-events: none; }
.dnode:focus { outline: none; }
.dnode:focus rect:first-of-type { stroke: var(--accent-prod); stroke-width: 2; }
.edge { opacity: 0.42; }
.edge.to-active { opacity: 0.45; }
.edge.hl { opacity: 1; stroke-width: 1.8; }
.dnode.dim, .edge.dim { opacity: 0.22; }
.dnode.up rect:nth-of-type(2) { stroke: var(--accent-engine); stroke-width: 2; }
.dnode.down rect:nth-of-type(2) { stroke: var(--accent-prod); stroke-width: 2; }
.dag-toggle button { font-variant-numeric: tabular-nums; }
.hm-full { margin-bottom: 16px; }
.hm-pills { display: flex; gap: 8px; flex-wrap: wrap; margin: 8px 0 10px; }
.hm-grid-wrap, .hm-bars-wrap, .gantt-scroll { overflow-x: auto; }
.hm-axis { font-size: 9px; fill: var(--text-muted); font-variant-numeric: tabular-nums; }
.hm-day { font-size: 9.5px; fill: var(--text-muted); font-variant-numeric: tabular-nums; }
.hm-hour { font-size: 8.5px; fill: var(--text-muted);
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.hm-total { font-size: 9.5px; fill: var(--text-secondary); font-variant-numeric: tabular-nums; }
.hm-cell { stroke: var(--bg-surface); stroke-width: 1; }
.hm-l0 { fill: #e2e8f0; } .hm-l1 { fill: #bbf7d0; } .hm-l2 { fill: #4ade80; }
.hm-l3 { fill: #16a34a; } .hm-l4 { fill: #15803d; }
[data-theme="dark"] .hm-l0 { fill: #1e293b; } [data-theme="dark"] .hm-l1 { fill: #0e4429; }
[data-theme="dark"] .hm-l2 { fill: #006d32; } [data-theme="dark"] .hm-l3 { fill: #26a641; }
[data-theme="dark"] .hm-l4 { fill: #39d353; }
.hm-bar { fill: #10b981; }
[data-theme="dark"] .hm-bar { fill: #34d399; }
.hm-div { stroke: var(--border-strong); stroke-width: 1; }
.hm-legend { display: flex; align-items: center; gap: 4px; font-size: 12px;
  color: var(--text-muted); margin: 8px 0 4px; font-variant-numeric: tabular-nums; }
.hm-legend .hm-cell { stroke: var(--border-hairline); }
#hm-tip { position: fixed; display: none; z-index: 60; pointer-events: none;
  background: var(--text-primary); color: var(--bg-surface); font-size: 12px;
  border-radius: 6px; padding: 5px 9px; white-space: nowrap;
  font-variant-numeric: tabular-nums; }
.hm-strip { display: flex; gap: 10px; align-items: start; }
.hm-left { flex: 0 0 140px; min-width: 0; }
.hm-right { flex: 1; min-width: 0; }
@media (max-width: 960px) { .hm-strip { flex-direction: column; }
  .hm-left { flex: none; } }
.hm-sub { font-size: 11px; font-weight: 600; text-transform: uppercase;
  letter-spacing: 0.04em; color: var(--text-muted); margin: 2px 0 6px; }
.hm-stats .pill { font-variant-numeric: tabular-nums; }
.hm-strip .hm-legend { margin: 6px 0 0; font-size: 11px; }
.hm-spark-wrap { margin-top: 6px; }
.hm-head { display: flex; align-items: baseline; gap: 12px; flex-wrap: wrap; }
.hm-head h3.block { margin: 0; }
.hm-head .hm-pills { margin: 0; }
.hm-head .hm-legend { margin: 0 0 0 auto; }
.hm-trend, .hm-trend-halo { pointer-events: none; }
details.calib { font-size: 12px; color: var(--text-secondary);
  background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 8px 12px; margin: 10px 0 4px; }
details.calib > summary { cursor: pointer; font-weight: 600;
  color: var(--text-primary); }
details.calib ul { margin: 6px 0; padding-left: 18px;
  font-variant-numeric: tabular-nums; }
details.calib p { margin: 4px 0 0; font-variant-numeric: tabular-nums; }
footer { margin-top: 26px; color: var(--text-muted); font-size: 12px; }
.todo-ms-filters { display: flex; align-items: center; gap: 6px;
  flex-wrap: wrap; margin: 8px 0 0; }
.todo-ms-filters button { border: 1px solid var(--border-strong);
  background: var(--bg-surface); color: var(--text-secondary);
  border-radius: 999px; padding: 2px 10px; font: inherit; font-size: 12px;
  cursor: pointer; }
.todo-ms-filters button.on { border-color: var(--accent-active);
  color: var(--accent-active); background: var(--bg-subtle); }
.todo-ms-input { display: none; width: 124px; max-width: 100%;
  box-sizing: border-box; font: inherit; font-size: 12px;
  color: var(--text-primary); background: var(--bg-page);
  border: 1px solid var(--border-strong); border-radius: 6px;
  padding: 2px 6px; margin-left: 6px; transition: border-color .15s; }
.todo-ms-input.saving { border-color: var(--accent-active); }
.todo-ms-input.saved { border-color: #16a34a; }
.todo-ms-input.err { border-color: #dc2626; }
.todo-ms-state { display: none; font-size: 11px; margin-left: 5px;
  white-space: nowrap; font-variant-numeric: tabular-nums; }
[data-live="1"] .todo-ms-state.show { display: inline; }
.todo-ms-state.saving { color: var(--text-muted); }
.todo-ms-state.saved { color: #16a34a; }
.todo-ms-state.err { color: #dc2626; }
[data-live="1"] .todo-ms-input { display: inline-block; }
[data-live="1"] .todo-ms-static { display: none; }
"""

JS = """var root=document.documentElement;
function theme(){var s=null;try{s=localStorage.getItem('ghc_jvm_theme')}catch(e){}
if(!s)s=(window.matchMedia&&matchMedia('(prefers-color-scheme: dark)').matches)?'dark':'light';root.setAttribute('data-theme',s==='dark'?'dark':'light')}
function toggle(){var d=root.getAttribute('data-theme')==='dark'?'light':'dark';root.setAttribute('data-theme',d);try{localStorage.setItem('ghc_jvm_theme',d)}catch(e){}}
theme();
var cur='all',q='';
function vis(r){var st=r.getAttribute('data-status'),e=parseFloat(r.getAttribute('data-eng')),
p=parseFloat(r.getAttribute('data-prod')),m=Math.max(e,p);
if(cur==='active'&&st!=='ACTIVE')return false;
if(cur==='cutover'&&st!=='PROD CUTOVER')return false;
if(cur==='near'&&m<80)return false;
if(cur==='done'&&st!=='DONE')return false;
if(cur==='isolated'&&st!=='ISOLATED')return false;
if(q&&r.textContent.toLowerCase().indexOf(q)<0)return false;return true}
function apply(){document.querySelectorAll('details.track-row').forEach(function(r){
r.style.display=vis(r)?'':'none'});
document.querySelectorAll('.controls button[data-f]').forEach(function(b){
b.classList.toggle('on',b.getAttribute('data-f')===cur)})}
document.querySelectorAll('.controls button[data-f]').forEach(function(b){
b.addEventListener('click',function(){cur=b.getAttribute('data-f');apply()})});
var si=document.getElementById('q');if(si){si.addEventListener('input',function(){
q=si.value.toLowerCase();apply()})}apply();
var dagMode='tracks';
function setDag(m){dagMode=m;document.getElementById('dag-tracks').style.display=m==='tracks'?'':'none';document.getElementById('dag-slices').style.display=m==='slices'?'':'none';document.querySelectorAll('.dag-toggle button').forEach(function(b){b.classList.toggle('on',b.getAttribute('data-dag')===m)})}
document.querySelectorAll('.dag-toggle button').forEach(function(b){
b.addEventListener('click',function(){setDag(b.getAttribute('data-dag'))})});
function dagKeep(n){var k={};k[n.getAttribute('data-id')]=1;
(n.getAttribute('data-up')||'').split(' ').filter(Boolean).forEach(function(x){k[x]=1});
(n.getAttribute('data-down')||'').split(' ').filter(Boolean).forEach(function(x){k[x]=1});
return k}
document.querySelectorAll('.dnode').forEach(function(n){
n.addEventListener('mouseenter',function(){var k=dagKeep(n);
var up=(n.getAttribute('data-up')||'').split(' ').filter(Boolean);
var dn=(n.getAttribute('data-down')||'').split(' ').filter(Boolean);
document.querySelectorAll('#dag-'+dagMode+' .dnode').forEach(function(m){
var id=m.getAttribute('data-id');m.classList.toggle('dim',!k[id]);
m.classList.toggle('up',up.indexOf(id)>=0);m.classList.toggle('down',dn.indexOf(id)>=0)});
document.querySelectorAll('#dag-'+dagMode+' .edge').forEach(function(e){
var kept=k[e.getAttribute('data-from')]&&k[e.getAttribute('data-to')];
e.classList.toggle('dim',!kept);e.classList.toggle('hl',!!kept)})});
n.addEventListener('mouseleave',function(){
document.querySelectorAll('#dag-'+dagMode+' .dim').forEach(function(m){m.classList.remove('dim')});
document.querySelectorAll('#dag-'+dagMode+' .hl').forEach(function(m){m.classList.remove('hl')});
document.querySelectorAll('#dag-'+dagMode+' .up').forEach(function(m){m.classList.remove('up')});
document.querySelectorAll('#dag-'+dagMode+' .down').forEach(function(m){m.classList.remove('down')})});
n.addEventListener('click',function(){var t=document.getElementById('track-'+n.getAttribute('data-id'));
if(t){t.open=true;t.scrollIntoView({behavior:'smooth',block:'start'})}})});
var hmTip=document.getElementById('hm-tip');
function hmShow(t,x,y){if(!hmTip||!t)return;hmTip.textContent=t;hmTip.style.display='block';hmTip.style.left=(x+12)+'px';hmTip.style.top=(y+12)+'px'}
function hmHide(){if(hmTip)hmTip.style.display='none'}
document.querySelectorAll('.hm-cell,.hm-bar').forEach(function(el){
el.addEventListener('mouseenter',function(e){hmShow(el.getAttribute('data-tip'),e.clientX,e.clientY)});
el.addEventListener('mousemove',function(e){hmShow(el.getAttribute('data-tip'),e.clientX,e.clientY)});
el.addEventListener('mouseleave',hmHide)});
var cTip=document.getElementById('commit-tip'),gTip=document.getElementById('gantt-tip');
function esc(s){return String(s==null?'':s).replace(/[&<>"]/g,function(c){return c==='&'?'&amp;':c==='<'?'&lt;':c==='>'?'&gt;':'&quot;'})}
function place(el,x,y){if(!el)return;el.style.display='block';var r=el.getBoundingClientRect(),W=document.documentElement.clientWidth,H=document.documentElement.clientHeight;el.style.left=Math.max(8,Math.min(x+12,W-r.width-8))+'px';el.style.top=Math.max(8,Math.min(y+12,H-r.height-8))+'px'}
function hideTip(el){if(el)el.style.display='none'}
document.querySelectorAll('.feed li.commit-row').forEach(function(li){function show(e){var d=li.dataset;cTip.innerHTML='<div class="ct-meta"><span class="mono">'+esc(d.fullSha)+'</span><span>'+esc(d.author)+'</span><span class="mono">'+esc(d.when)+'</span><span class="pill slate">'+esc(d.domain)+'</span></div><div class="ct-subj">'+esc(d.subject)+'</div>'+(d.body?'<pre>'+esc(d.body)+'</pre>':'');place(cTip,e.clientX,e.clientY)}li.addEventListener('mouseenter',show);li.addEventListener('mousemove',show);li.addEventListener('mouseleave',function(){hideTip(cTip)})});
var gMode='track';function setG(m){gMode=m;document.getElementById('gantt-lane').style.display=m==='lane'?'':'none';document.getElementById('gantt-track').style.display=m==='track'?'':'none';document.querySelectorAll('.gantt-toggle button').forEach(function(b){var on=b.getAttribute('data-g')===m;b.classList.toggle('on',on);b.setAttribute('aria-pressed',on?'true':'false')})}
document.querySelectorAll('.gantt-toggle button').forEach(function(b){b.addEventListener('click',function(){setG(b.getAttribute('data-g'))})});
var gAct=null;function gReset(){if(gAct){var a=gAct;gAct=null;[a.b,a.s.c].concat(a.s.o).forEach(function(q){if(q&&q.dataset.ow!==undefined)q.setAttribute('width',(+q.dataset.ow).toFixed(1))});if(a.s.cr&&a.b.dataset.ow!==undefined){var bx0=parseFloat(a.b.getAttribute('x'))||0,by0=parseFloat(a.b.getAttribute('y'))||0;a.s.cr.setAttribute('transform','translate('+(bx0+parseFloat(a.b.dataset.ow)).toFixed(1)+' '+by0.toFixed(1)+')')}if(a.s.l&&a.s.l.dataset.shortLabel!==undefined)a.s.l.textContent=a.s.l.dataset.shortLabel;var svg=a.b.ownerSVGElement;if(svg){svg.querySelectorAll('.gantt-bar').forEach(function(m){m.style.opacity=''});svg.querySelectorAll('.gantt-dep').forEach(function(p){p.style.opacity='';p.style.strokeWidth='';p.style.stroke=''})}}hideTip(gTip)}
document.querySelectorAll('.gantt-bar').forEach(function(b){var d=b.dataset,s={c:null,o:[],l:null,cr:null},n=b.previousElementSibling;if(n&&String(n.tagName).toLowerCase()==='clippath')s.c=n.firstChild;n=b.nextElementSibling;for(var i=0;n&&i<5;n=n.nextElementSibling,i++){if(n.classList.contains('gantt-flight-stripes')||n.classList.contains('gantt-progress'))s.o.push(n);else if(n.classList.contains('gantt-bar-label'))s.l=n;else if(n.classList.contains('gantt-bar-crown')){s.cr=n;break}else if(n.classList.contains('gantt-bar'))break}
function enter(e){if(gAct&&gAct.b===b){place(gTip,e.clientX,e.clientY);return}gReset();gAct={b:b,s:s};var svg=b.ownerSVGElement,vb=svg&&svg.viewBox?svg.viewBox.baseVal.width:0;if(b.dataset.ow===undefined){b.dataset.ow=b.getAttribute('width');if(s.c)s.c.dataset.ow=s.c.getAttribute('width');s.o.forEach(function(q){q.dataset.ow=q.getAttribute('width')})}var full=d.t||'',z=(typeof ganttZoom==='number'&&ganttZoom>0)?ganttZoom:1,nw=Math.max(parseFloat(b.dataset.ow),(full.length*6.0+16)/z);if(vb)nw=Math.min(nw,vb-8-parseFloat(b.getAttribute('x')));[b,s.c].concat(s.o).forEach(function(q){if(q)q.setAttribute('width',nw.toFixed(1))});if(s.cr){var bx1=parseFloat(b.getAttribute('x'))||0,by1=parseFloat(b.getAttribute('y'))||0;s.cr.setAttribute('transform','translate('+(bx1+nw).toFixed(1)+' '+by1.toFixed(1)+')')}if(s.l)s.l.textContent=full;
var dp=(d.deps||'').split(',').filter(Boolean),ub=(d.unblocks||'').split(',').filter(Boolean),k={};k[d.key]=1;dp.concat(ub).forEach(function(x){k[x]=1});svg.querySelectorAll('.gantt-bar').forEach(function(m){m.style.opacity=k[m.dataset.key]?'1':'0.25'});svg.querySelectorAll('.gantt-dep').forEach(function(p){var h=p.dataset.from===d.key||p.dataset.to===d.key;p.style.opacity=h?'1':'0.08';p.style.strokeWidth=h?'1.8':'';p.style.stroke=h?'var(--accent-active)':''});
gTip.innerHTML='<div class="ct-subj">'+esc(d.id)+'</div><div>'+esc(full)+'</div><div class="ct-meta"><span>'+esc(d.tr)+'</span><span>'+esc(d.p)+'</span><span>'+esc(d.rc)+' - '+esc(d.est)+'m'+(((parseFloat(d.cf)||1)!==1)?' (raw '+esc(d.raw)+'m \u00b7 '+esc(d.rc)+' '+esc(d.cf)+'x)':'')+'</span>'+((+d.stars>0)?'<span>Est accuracy '+esc(d.stars)+'/3 stars ('+esc(d.ratio)+'x)</span>':'')+(d.src==='git-log-fallback'?'<span>(from git log; uncalibrated)</span>':'')+'</div><div class="mono">'+esc(d.win)+' on '+esc(d.lane)+'</div><div>Depends on: '+esc(dp.join(', ')||'none')+'</div><div>Unblocks: '+esc(ub.join(', ')||'none')+'</div>';place(gTip,e.clientX,e.clientY)}
b.addEventListener('mouseenter',enter);b.addEventListener('mousemove',function(e){if(!gAct||gAct.b!==b)enter(e);else place(gTip,e.clientX,e.clientY)});b.addEventListener('mouseleave',gReset)});document.querySelectorAll('#gantt-lane svg,#gantt-track svg').forEach(function(sv){sv.addEventListener('mouseleave',gReset)});
function tickNow(){var now=Date.now()/1000;document.querySelectorAll('.gantt-now').forEach(function(el){var a=+el.dataset.anchor,x0=+el.dataset.x0,hp=+el.dataset.hpx,xm=+el.dataset.xmax;if(!a||!hp)return;var x=Math.max(x0,Math.min(x0+(now-a)/3600*hp,xm));el.setAttribute('x1',x.toFixed(1));el.setAttribute('x2',x.toFixed(1));var dot=el.nextElementSibling;if(dot&&dot.classList.contains('gantt-now-dot'))dot.setAttribute('cx',x.toFixed(1))});document.querySelectorAll('.gantt-progress').forEach(function(r){var s=+r.dataset.startEpoch,e=+r.dataset.endEpoch,f=+r.dataset.fullW;if(!(e>s)||!f)return;var q=Math.min(1,Math.max(0.06,(now-s)/(e-s)));r.setAttribute('width',(f*q).toFixed(1))})}tickNow();setInterval(tickNow,15000);
var lr=document.getElementById('live-refresh');
function lrOn(){try{return sessionStorage.getItem('gantt-live')==='1'}catch(e){return false}}
if(lr){if(lrOn()){lr.classList.add('on');lr.setAttribute('aria-pressed','true');setTimeout(function(){location.reload()},60000)}lr.addEventListener('click',function(){var n=!lrOn();try{sessionStorage.setItem('gantt-live',n?'1':'0')}catch(e){}if(n)location.reload();else{lr.classList.remove('on');lr.setAttribute('aria-pressed','false')}})}
function centerNow(){document.querySelectorAll('.gantt-scroll-viewport').forEach(function(s){try{var n=s.querySelector('.gantt-now');if(n&&!s.dataset.sc){s.dataset.sc='1';s.scrollLeft=Math.max(0,parseFloat(n.getAttribute('x1'))-s.clientWidth*0.5)}}catch(e){}})}centerNow();document.addEventListener('DOMContentLoaded',centerNow);
var ganttZoom=1.0,ganttZoomMin=0.25,ganttZoomMax=8.0,ganttLastScale=0;function ganttActiveScroll(){var t=document.getElementById('gantt-track'),l=document.getElementById('gantt-lane');if(t&&t.style.display!=='none')return t.querySelector('.gantt-scroll-viewport');if(l&&l.style.display!=='none')return l.querySelector('.gantt-scroll-viewport');return (t&&t.querySelector('.gantt-scroll-viewport'))||(l&&l.querySelector('.gantt-scroll-viewport'))}function ganttApplyZoom(){var lb=document.getElementById('ganttZoomLabel');if(lb)lb.textContent=ganttZoom.toFixed(1)+'x';document.querySelectorAll('#gantt-lane .gantt-timeline-svg,#gantt-track .gantt-timeline-svg').forEach(function(sv){var b=parseFloat(sv.dataset.baseW||'0'),h=parseFloat(sv.dataset.baseH||'0');if(!(b>0)){b=parseFloat(sv.getAttribute('width'))||0;sv.dataset.baseW=String(b)}if(!(h>0)){h=parseFloat(sv.getAttribute('height'))||0;sv.dataset.baseH=String(h)}if(b>0&&h>0){sv.setAttribute('preserveAspectRatio','none');var w=Math.max(1,Math.round(b*ganttZoom));sv.style.width=w+'px';sv.style.minWidth=w+'px';sv.style.height=h+'px';sv.style.setProperty('--gantt-inv-x',String(1/ganttZoom));sv.querySelectorAll('rect.gantt-bar,rect.gantt-flight-stripes,clipPath rect').forEach(function(rc){var br=parseFloat(rc.dataset.baseRx||'0');if(!(br>0)){br=parseFloat(rc.getAttribute('rx'))||4;rc.dataset.baseRx=String(br)}rc.setAttribute('rx',(br/ganttZoom).toFixed(2));rc.setAttribute('ry',String(br))})}});try{ganttThinTicks()}catch(e){}}function ganttThinTicks(){try{document.querySelectorAll('#gantt-lane .gantt-timeline-svg,#gantt-track .gantt-timeline-svg').forEach(function(sv){var ticks=sv.querySelectorAll('.gantt-xtick');if(!ticks.length)return;var z=ganttZoom;var nowEl=sv.querySelector('.gantt-now');var nowX=nowEl?parseFloat(nowEl.getAttribute('x1')):NaN;var last=-1e15;for(var i=0;i<ticks.length;i++){var t=ticks[i];var x=parseFloat(t.getAttribute('data-x'));if(!isFinite(x))continue;var first=(i===0);var isNow=isFinite(nowX)&&Math.abs(x-nowX)<1.0;var show=first;if(!show){if(isNow){show=((x-last)*z>=8)}else{show=((x-last)*z>=56)}}t.style.display=show?'':'none';if(show)last=x}})}catch(e){}}function applyScale(s){if(typeof s==='number'&&isFinite(s)){ganttZoom=Math.min(ganttZoomMax,Math.max(ganttZoomMin,s));ganttApplyZoom()}}function ganttZoomAt(f,cx,sc){sc=sc||ganttActiveScroll();if(!sc)return;var old=sc.scrollWidth,nz=Math.min(ganttZoomMax,Math.max(ganttZoomMin,ganttZoom*f));if(nz===ganttZoom)return;var r=sc.getBoundingClientRect(),px=(cx==null?r.left+r.width/2:cx),fr=old>0?(px-r.left+sc.scrollLeft)/old:0;ganttZoom=nz;ganttApplyZoom();try{sc.scrollLeft=Math.max(0,fr*sc.scrollWidth-(px-r.left))}catch(e){}}function ganttZoomOut(){ganttZoomAt(1/1.35)}function ganttZoomIn(){ganttZoomAt(1.35)}function ganttZoomFit(){var sc=ganttActiveScroll();if(!sc)return;var sv=sc.querySelector('.gantt-timeline-svg'),b=sv?parseFloat(sv.dataset.baseW||sv.getAttribute('width'))||0:0;if(b>0&&sc.clientWidth>0)ganttZoom=Math.min(ganttZoomMax,Math.max(ganttZoomMin,sc.clientWidth/b));else ganttZoom=1.0;ganttApplyZoom();try{var n=sc.querySelector('.gantt-now');if(n)sc.scrollLeft=Math.max(0,parseFloat(n.getAttribute('x1'))*ganttZoom-sc.clientWidth*0.5)}catch(e){}}var ganttZoomOutEl=document.getElementById('ganttZoomOut'),ganttZoomInEl=document.getElementById('ganttZoomIn'),ganttZoomFitEl=document.getElementById('ganttZoomFit');if(ganttZoomOutEl)ganttZoomOutEl.addEventListener('click',ganttZoomOut);if(ganttZoomInEl)ganttZoomInEl.addEventListener('click',ganttZoomIn);if(ganttZoomFitEl)ganttZoomFitEl.addEventListener('click',ganttZoomFit);document.querySelectorAll('.gantt-scroll-viewport').forEach(function(sc){sc.addEventListener('wheel',function(e){if(!e.ctrlKey)return;e.preventDefault();ganttZoomAt(Math.exp(-e.deltaY*0.008),e.clientX,sc)},{passive:false});sc.addEventListener('gesturestart',function(e){e.preventDefault();ganttLastScale=0},{passive:false});sc.addEventListener('gesturechange',function(e){e.preventDefault();if(e.scale>0){if(ganttLastScale>0)ganttZoomAt(e.scale/ganttLastScale,e.clientX,sc);ganttLastScale=e.scale}},{passive:false});sc.addEventListener('gestureend',function(e){if(e)e.preventDefault();ganttLastScale=0},{passive:false})});ganttApplyZoom();
var todoMsFilter='all';function todoMsApplyFilter(){var tb=document.getElementById('open-todos-body');if(!tb)return;tb.querySelectorAll('tr[data-ms]').forEach(function(r){var ms=r.getAttribute('data-ms');r.style.display=(todoMsFilter==='all'||ms===todoMsFilter)?'':'none'})}
document.querySelectorAll('.todo-ms-filters button[data-ms-filter]').forEach(function(b){b.addEventListener('click',function(){todoMsFilter=b.getAttribute('data-ms-filter');document.querySelectorAll('.todo-ms-filters button').forEach(function(x){x.classList.toggle('on',x===b)});todoMsApplyFilter()})});
document.querySelectorAll('.todo-ms-input').forEach(function(el){var lastSaved=el.value.trim(),inflight=false,tId=0;var st=el.nextElementSibling&&el.nextElementSibling.classList.contains('todo-ms-state')?el.nextElementSibling:null;function setState(cls,txt,autoHide){el.classList.remove('saving','saved','err');if(cls)el.classList.add(cls);if(st){st.className='todo-ms-state'+(cls?' show '+cls:'');st.textContent=txt||''}if(tId){clearTimeout(tId);tId=0}if(autoHide){tId=setTimeout(function(){el.classList.remove('saved');if(st){st.className='todo-ms-state';st.textContent=''}},2500)}}function syncDatalist(list){var dl=document.getElementById('todo-milestones-list');if(!dl||!Array.isArray(list))return;dl.innerHTML='';list.forEach(function(m){var o=document.createElement('option');o.value=m;dl.appendChild(o)})}function send(){try{if(document.documentElement.getAttribute('data-live')!=='1')return;var ms=el.value.trim();if(inflight||ms===lastSaved)return;inflight=true;setState('saving','Saving\\u2026',false);try{window.__cockpitMuteReloadUntil=Date.now()+20000}catch(e0){}var ln=parseInt(el.getAttribute('data-todo-line'),10)||0;fetch('/api/todo/milestone',{method:'POST',headers:{'Content-Type':'application/json'},body:JSON.stringify({line:ln,title:el.getAttribute('data-todo-title')||'',milestone:ms})}).then(function(r){return r.json().catch(function(){return{ok:false,error:'HTTP '+r.status}}).then(function(j){return{ok:r.ok&&j&&j.ok!==false,data:j}})}).then(function(res){inflight=false;if(res.ok){var savedMs=(res.data&&res.data.milestone)||'undecided';var disp=savedMs==='undecided'?'':savedMs;el.value=disp;lastSaved=disp;var tr=el.closest('tr');if(tr){tr.setAttribute('data-ms',savedMs);var sp=tr.querySelector('.todo-ms-static');if(sp)sp.textContent=savedMs}if(res.data&&res.data.milestones)syncDatalist(res.data.milestones);try{window.__cockpitMuteReloadUntil=Date.now()+20000}catch(e1){}setState('saved','\\u2713 Saved',true)}else{setState('err','\\u2717 '+((res.data&&res.data.error)||'Failed'),false)}}).catch(function(){inflight=false;setState('err','\\u2717 Network error',false)})}catch(e){inflight=false}}el.addEventListener('change',send);el.addEventListener('keydown',function(e){if(e&&e.key==='Enter'){e.preventDefault();send();el.blur()}})});
var actFilter='all';function actApply(){var tb=document.getElementById('activity-list');if(!tb)return;tb.querySelectorAll('li[data-kind]').forEach(function(r){var k=r.getAttribute('data-kind');r.style.display=(actFilter==='all'||k===actFilter)?'':'none'})}
document.querySelectorAll('#activity-panel button[data-activity-filter]').forEach(function(b){b.addEventListener('click',function(){actFilter=b.getAttribute('data-activity-filter');document.querySelectorAll('#activity-panel button[data-activity-filter]').forEach(function(x){x.classList.toggle('on',x===b)});actApply()})});"""


def _fmt_float(value: object, digits: int = 2) -> str:
    try:
        return f"{float(value):.{digits}f}"
    except (TypeError, ValueError):
        return "n/a"


def _sanitize_kpi_values(values: object) -> list[float]:
    """Coerce an arbitrary sequence to finite floats; drop NaN/inf/garbage.

    Never raises on empty, 1-point, constant, or hostile input; the result
    is always safe to format into SVG ``points="..."`` (no NaN/inf text).
    """
    clean: list[float] = []
    if not isinstance(values, (list, tuple)):
        return clean
    for v in values:
        try:
            f = float(v)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            continue
        if math.isfinite(f):
            clean.append(f)
    return clean


def kpi_spark(values: object, title: str, direction: str = "up",
              width: int = 120, height: int = 26,
              label: str = "kpi trend") -> str:
    """Inline ``<svg class="spark">`` trend line (See Note [Executive KPI sparklines]).

    ``direction`` is ``"up"`` when higher is better, ``"down"`` when lower
    is better; the ``up``/``down`` CSS class follows the first-to-last move.
    Empty input renders a titled placeholder with no polyline; 1-point and
    constant series render a centered dot / flat line (never NaN).
    """
    vals = _sanitize_kpi_values(values)
    if not vals:
        return (
            f'<svg class="spark" width="{width}" height="{height}" '
            f'viewBox="0 0 {width} {height}" role="img" '
            f'aria-label="{_esc(label)}: no data">'
            f'<title>{_esc(title)} (no data)</title></svg>'
        )
    n = len(vals)
    lo, hi = min(vals), max(vals)
    span = hi - lo
    pts = []
    for i, v in enumerate(vals):
        x = (width / 2.0) if n < 2 else 2.0 + i * (width - 4.0) / (n - 1)
        y = (height / 2.0) if span == 0 else (
            2.0 + (1.0 - (v - lo) / span) * (height - 4.0))
        pts.append(f"{x:.1f},{y:.1f}")
    if direction == "down":
        improving = vals[-1] <= vals[0]
    else:
        improving = vals[-1] >= vals[0]
    cls = "up" if improving else "down"
    lx, ly = pts[-1].split(",")
    return (
        f'<svg class="spark {cls}" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" role="img" aria-label="{_esc(label)}">'
        f'<title>{_esc(title)}</title>'
        f'<polyline points="{" ".join(pts)}" fill="none" stroke="currentColor" '
        'stroke-width="1.5" stroke-linejoin="round" stroke-linecap="round"/>'
        f'<circle cx="{lx}" cy="{ly}" r="2" fill="currentColor"/></svg>'
    )


def sparkline(series: list[dict], width: int = 120, height: int = 26) -> str:
    """JVM warm-geomean log10 trend (lower is better; theme-aware spark style)."""
    raws: list[float] = []
    for s in series or []:
        if not isinstance(s, dict):
            continue
        try:
            f = float(s["warm"])
        except (TypeError, ValueError, KeyError):
            continue
        if math.isfinite(f) and f > 0:
            raws.append(f)
    if not raws:
        return kpi_spark([], "JVM warm geomean trend", direction="down",
                         width=width, height=height,
                         label="warm geomean log10 trend")
    vals = [math.log10(max(r, 1e-9)) for r in raws]
    title = (f"JVM warm geomean per snapshot, lower is better: "
             f"{raws[0]:.2f}x to {raws[-1]:.2f}x "
             f"across {len(raws)} snapshots (log10 scale)")
    return kpi_spark(vals, title, direction="down", width=width,
                     height=height, label="warm geomean log10 trend")


def status_pill(status: str) -> str:
    cls = {"ACTIVE": "amber", "PROD CUTOVER": "blue", "QUALIFYING": "green",
           "DONE": "green", "ISOLATED": "violet"}.get(status, "slate")
    return f'<span class="pill {cls}">{_esc(status)}</span>'


def slice_pill(state: str) -> str:
    cls = {"IN_FLIGHT": "amber", "READY_PARALLEL": "blue",
           "DEP_GATED": "slate"}.get(state, "slate")
    return f'<span class="pill {cls}">{_esc(state)}</span>'


def _mini_bar(pct: float, kind: str) -> str:
    pct = max(0.0, min(100.0, float(pct)))
    eff_kind = "prod complete" if (kind == "prod" and pct >= 100.0) else kind
    return (
        f'<div class="bar {eff_kind}" style="width:100%;margin-top:4px">'
        f'<i style="width:{pct:.1f}%"></i></div>'
    )


def _px_spark(ctx: dict) -> str:
    """Testsuite pass-rate sparkline (upward = better)."""
    pxs = ctx.get("pixel_series") or {}
    vals = pxs.get("values", [])
    if not vals:
        return kpi_spark([], "Upstream GHC 9.14 testsuite pass rate",
                         direction="up",
                         label="testsuite pass rate trend")
    title = (f"Upstream GHC 9.14 testsuite PASS/executed-tests per run "
             f"({pxs.get('ways', 'normal')} way): "
             f"{vals[0]:.1f}% to {vals[-1]:.1f}% "
             f"across {pxs.get('points', len(vals))} timestamped runs")
    return kpi_spark(vals, title, direction="up",
                     label="testsuite pass rate trend")


def _flag_spark(ctx: dict) -> str:
    """Flag-sprawl total sparkline (downward = better)."""
    fls = ctx.get("flag_series") or {}
    vals = fls.get("values", [])
    if not vals:
        return kpi_spark([], "Flag sprawl trend", direction="down",
                         label="flag sprawl trend")
    title = (f"Flag sprawl active total, lower is better: "
             f"{vals[0]:.0f} to {vals[-1]:.0f} across "
             f"{fls.get('points', len(vals))} sampled commits")
    return kpi_spark(vals, title, direction="down",
                     label="flag sprawl trend")


def _todo_spark(ctx: dict) -> str:
    """Roadmap-closure percentage sparkline (upward = better)."""
    tds = ctx.get("todo_series") or {}
    vals = tds.get("values", [])
    if not vals:
        return kpi_spark([], "Roadmap closure trend", direction="up",
                         label="roadmap closure trend")
    title = (f"Roadmap closure TODO done/total, higher is better: "
             f"{vals[0]:.1f}% to {vals[-1]:.1f}% across "
             f"{tds.get('points', len(vals))} sampled commits")
    return kpi_spark(vals, title, direction="up",
                     label="roadmap closure trend")


def render_kpi_strip(ctx: dict) -> str:
    p, px = ctx["perf"], ctx["pixel"]
    warm = _fmt_float(p["warm_geomean"]) + "x" if p["warm_geomean"] else "n/a"
    cells = p["paired_cells"]
    sub1 = (f"{p['lt1']}/{cells} &lt; 1.0x &middot; {p['lt2']}/{cells} &lt; 2.0x"
            + (f" &middot; NoFib {p['nofib_geomean']:.2f}x" if p.get("nofib_geomean") else ""))
    card1 = (
        '<div class="card"><div class="k-label">JVM Warm Geomean (Temurin 25)</div>'
        f'<div class="k-val">{warm}</div><div class="k-sub">vs ghc -O2 &middot; {sub1}</div>'
        f'{sparkline(p["series"])}'
        f'<div class="k-sub mono">{_esc(p["snapshot_id"] or "no snapshot")}</div></div>')
    if px["stock_pass"]:
        head = f"{px['parity_pct']:.1f}%"
        sub2 = (f"{px['jvm_pass']:,} PASS &middot; {px['jvm_fail']:,} FAIL &middot; "
                f"{px['jvm_blocked']:,} BLOCKED ({px['total']:,} total)")
        total = max(1, px["total"])
        seg = (
            '<div class="segbar">'
            f'<i style="width:{100*px["jvm_pass"]/total:.1f}%;background:#22c55e"></i>'
            f'<i style="width:{100*px["jvm_fail"]/total:.1f}%;background:#ef4444"></i>'
            f'<i style="width:{100*px["jvm_blocked"]/total:.1f}%;background:#a855f7"></i>'
            f'<i style="width:{100*px["jvm_skipped"]/total:.1f}%;background:#64748b"></i>'
            "</div>")
    else:
        head, sub2, seg = "n/a", "no pixel data", ""
    card2 = (
        '<div class="card"><div class="k-label">Upstream GHC 9.14 Testsuite</div>'
        f'<div class="k-val">{head}</div>'
        f'<div class="k-sub">{px["jvm_pass"]:,}/{px["stock_pass"]:,} stock-passing '
        "on normal (-O0)</div>"
        f'<div class="k-sub">{sub2}</div>{seg}{_px_spark(ctx)}</div>')
    eco = ctx.get("ecosystem") or {}
    st_p, st_t = int(eco.get("stackage_passing", 0) or 0), int(
        eco.get("stackage_total", 0) or 0)
    fl_p, fl_t = int(eco.get("flagship_passing", 0) or 0), int(
        eco.get("flagship_total", 0) or 0)
    eco_vals = eco.get("values", [])
    if eco_vals:
        eco_title = (f"Ecosystem readiness: flagship probe pass "
                     f"{eco_vals[0]:.1f}% to {eco_vals[-1]:.1f}% across "
                     f"{eco.get('points', len(eco_vals))} sampled commits; "
                     f"Stackage {st_p}/{st_t} pkgs PASS "
                     f"({eco.get('stackage_cells_pending', 0)} cells PENDING)")
        eco_spark = kpi_spark(eco_vals, eco_title, direction="up",
                              label="ecosystem readiness trend")
    else:
        eco_spark = kpi_spark([], "Ecosystem readiness trend",
                              direction="up",
                              label="ecosystem readiness trend")
    pend_apps = int(eco.get("flagship_pending_apps", 0) or 0)
    pend_note = (f" &middot; {pend_apps} apps probe-pending"
                 if pend_apps else "")
    card3 = (
        '<div class="card"><div class="k-label">Ecosystem Readiness</div>'
        f'<div class="k-val">{st_p}/{st_t} curated pkgs &middot; {fl_p}/{fl_t} apps</div>'
        f'<div class="k-sub">Stackage L0: {st_t} core pkgs (L1: 300 &middot; L2: 1k &middot; L3: 3.5k+ full) &middot; Flagship: '
        f'{fl_p}/{fl_t} built ({eco.get("flagship_probe_pass", 0)}/'
        f'{eco.get("flagship_probe_total", 0)} probes{pend_note})</div>'
        f'{eco_spark}'
        '<div class="k-sub"><a href="stackage-dashboard.html">Stackage matrix</a> '
        '&middot; <a href="flagship-dashboard.html">Flagship apps</a></div></div>')
    todo, flags = ctx["todo"], ctx["flags"]
    thead = _fmt_float(todo["pct"], 1) + "%" if todo["pct"] is not None else "n/a"
    card4 = (
        '<div class="card"><div class="k-label">Flag Sprawl and Roadmap Closure</div>'
        f'<div class="k-val">TODO {todo["done"]} / {todo["total"]}</div>'
        f'<div class="k-sub">{thead} [x]</div>'
        f'<div class="k-sub">Flag Sprawl: {flags["keep"]} permanent &middot; '
        f'{flags["retire"]} slated for retirement</div>{_flag_spark(ctx)}'
        f'<div class="k-sub">Roadmap Closure: {thead} done</div>{_todo_spark(ctx)}</div>')
    wt_paths = {w["path"] for w in ctx["worktrees"]}
    wt_active = sum(1 for w in ctx["worktrees"] if w.get("running"))
    remote_active = sum(1 for h in ctx["remotes"]["hosts"] if h["state"] == "active")
    card5 = (
        '<div class="card"><div class="k-label">Live Fleet and 24h Velocity</div>'
        f'<div class="k-val">{ctx["commits"]["commits_24h"]} commits / 24h</div>'
        f'<div class="k-sub">{wt_active} running slots &middot; {remote_active} '
        "remote hosts active</div>"
        f'<div class="k-sub mono">{len(wt_paths)} worktrees tracked</div></div>')
    return f'<div class="kpi-grid">{card1}{card2}{card3}{card4}{card5}</div>'


# Note [Remote Build Queue panel]: the server-owned queue
# (``scripts/remote_queue.py``) is rendered statically into
# ``#remote-queue-panel`` (pills + compact table) and patched in place by the
# live cockpit client when ``/events`` ``live`` messages arrive. Under
# ``file://`` the panel is pure static HTML with zero network calls.
_QUEUE_STATUS_PILL = {
    "running": "green", "queued": "blue", "done": "slate",
    "failed": "amber", "cancelled": "slate",
}
_REMOTE_STATE_PILL = {
    "active": ("green", "g"), "idle": ("slate", "s"),
    "offline": ("amber", "r"),
}


def _queue_snapshot_for_render(repo: Path) -> dict:
    """Best-effort queue snapshot for static rendering (never raises)."""
    empty = {"counts": {"queued": 0, "running": 0, "done": 0,
                        "failed": 0, "cancelled": 0},
             "running": [], "queued": [], "recent": []}
    try:
        try:
            from scripts.remote_queue import snapshot as _snap
        except ImportError:
            from remote_queue import snapshot as _snap  # type: ignore[no-redef]
        snap = _snap()
    except Exception:
        return empty
    if not isinstance(snap, dict):
        return empty
    return snap


def _fmt_queue_elapsed(seconds: object) -> str:
    try:
        s = float(seconds)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return "n/a"
    if s < 0:
        return "n/a"
    if s < 60:
        return f"{int(s)}s"
    if s < 3600:
        return f"{int(s // 60)}m"
    return f"{int(s // 3600)}h {int((s % 3600) // 60)}m"


_QUEUE_PRI_RANK = {"P0": 0, "P1": 1, "P2": 2}


def _row_warn_info(row: dict | None) -> tuple[bool, int]:
    """``(is_warn, fail_count)`` for a queue row (never raises).

    Closed-loop RCA (Lane 85): a completed ``rc=0`` job whose log hides
    failures (``masked_failure`` on the row, an embedded ``rca`` dict,
    or a saved RCA with ``severity == "warn"``) renders an amber
    ``warn`` pill instead of green ``done``.
    """
    try:
        if isinstance(row, dict):
            if row.get("masked_failure") is True:
                try:
                    return True, int(row.get("fail_count") or 1)
                except (TypeError, ValueError):
                    return True, 1
            rca = row.get("rca")
            if isinstance(rca, dict) and (
                    rca.get("masked_failure") is True
                    or rca.get("severity") == "warn"):
                try:
                    return True, int(rca.get("fail_count") or 1)
                except (TypeError, ValueError):
                    return True, 1
            jid = str(row.get("id") or "")
            if row.get("status") in ("done", "failed") and jid:
                try:
                    from scripts import job_rca as _rca
                except ImportError:
                    import job_rca as _rca  # type: ignore[no-redef]
                saved = _rca.load_rca(jid)
                if isinstance(saved, dict) and (
                        saved.get("masked_failure") is True
                        or saved.get("severity") == "warn"):
                    try:
                        return True, int(saved.get("fail_count") or 1)
                    except (TypeError, ValueError):
                        return True, 1
    except Exception:
        pass
    return False, 0


def _queue_status_cell(status: str, rc: object,
                       row: dict | None = None) -> str:
    """Compact status pill; exit code / fail count live in the ``title`` tooltip."""
    rc_s = "n/a" if rc is None else _esc(rc)
    is_warn, fails = _row_warn_info(row)
    if is_warn and (status in ("done", "failed") or rc == 0):
        return (f'<span class="pill amber" title="rc={rc_s} \u00b7 '
                f'{fails} fails">warn</span>')
    if status == "done":
        return f'<span class="pill slate" title="rc={rc_s}">done</span>'
    if status == "failed":
        return f'<span class="pill amber" title="rc={rc_s}">failed</span>'
    if status == "running":
        return f'<span class="pill green">{_esc(status)}</span>'
    if status == "queued":
        return f'<span class="pill blue">{_esc(status)}</span>'
    return f'<span class="pill slate">{_esc(status)}</span>'


def _queue_log_button(row: dict) -> str:
    """Compact ``Log`` button for Active / Last-5-Completed rows (Lane 81).

    ``title`` carries the remote log path as the ``file://`` fallback
    hint; the live viewer is wired by ``dashboard_chrome.live_client_js``.
    """
    jid = row.get("id")
    if not jid:
        return ""
    return (
        f' <button type="button" class="q-log-btn" data-job-id="{_esc(jid)}"'
        f' title="{_esc(row.get("remote_log") or jid)}">Log</button>')


def _queue_investigate_button(row: dict) -> str:
    """Compact ``Investigate`` button (Lane 85).

    Shown on Active (Running) rows and on Failed / Warn completed rows;
    clean ``done`` rows stay quiet. Clicking POSTs
    ``/api/queue/investigate`` (wired by
    ``dashboard_chrome.live_client_js``) and flips to ``✓ Sent``.
    """
    if not isinstance(row, dict) or not row.get("id"):
        return ""
    st = str(row.get("status", ""))
    if st == "running":
        show = True
    elif st == "failed":
        show = True
    else:
        show, _ = _row_warn_info(row)
    if not show:
        return ""
    return (
        f' <button type="button" class="q-inv-btn" data-job-id="{_esc(row["id"])}"'
        f' title="Investigate {_esc(row["id"])}">Investigate</button>')


def render_queue_panel(queue: dict) -> str:
    """Compact ``Remote Build Queue`` panel (static; patched live in place).

    Three bands in fixed order: ``Waiting (Queued)`` (priority-ordered
    ``P0 > P1 > P2``), ``Active (Running)`` in the middle (green dot +
    host + elapsed), then ``Last 5 Completed`` (strictly the 5 most
    recent, ``done (rc=0)`` / ``failed (rc=N)``).
    """
    counts = queue.get("counts", {}) if isinstance(queue, dict) else {}
    running = queue.get("running", []) if isinstance(queue, dict) else []
    queued = queue.get("queued", []) if isinstance(queue, dict) else []
    recent = queue.get("recent", []) if isinstance(queue, dict) else []
    if not isinstance(running, list):
        running = []
    if not isinstance(queued, list):
        queued = []
    if not isinstance(recent, list):
        recent = []
    try:
        n_run = int(counts.get("running", len(running)))
    except (TypeError, ValueError):
        n_run = 0
    try:
        n_queued = int(counts.get("queued", len(queued)))
    except (TypeError, ValueError):
        n_queued = 0
    try:
        n_done = int(counts.get("done", 0))
    except (TypeError, ValueError):
        n_done = 0
    pills = (
        f'<span class="pill green" data-qpill="running">Running ({n_run})</span>'
        f'<span class="pill blue" data-qpill="queued">Queued ({n_queued})</span>'
        f'<span class="pill slate" data-qpill="done">Recent Done ({n_done})</span>')
    waiting = sorted(
        [r for r in queued if isinstance(r, dict)],
        key=lambda r: _QUEUE_PRI_RANK.get(str(r.get("priority", "P1")), 1))
    wrows: list[str] = []
    for row in waiting:
        pri = str(row.get("priority", "P1"))
        pcls = PRIORITY_PILL_CLS.get(pri, "slate")
        st = str(row.get("status", "queued"))
        rc = row.get("rc")
        wait_s = _esc(_fmt_queue_elapsed(row.get("elapsed_s")))
        if rc is not None:
            wait_s += f" &middot; rc={_esc(rc)}"
        lbl = str(row.get("label", ""))
        wrows.append(
            "<tr>"
            f'<td><span class="pill {pcls}">{_esc(pri)}</span></td>'
            f'<td class="mono q-job" title="{_esc(lbl)}">{_esc(lbl)}</td>'
            f'<td class="mono" title="{_esc(row.get("host", ""))}">'
            f'{_esc(_short_host(row.get("host", "")))}</td>'
            f'<td class="q-status">{_queue_status_cell(st, rc, row)}</td>'
            f'<td class="mono">{wait_s}</td></tr>')
    if not wrows:
        wrows.append('<tr><td colspan="5"><p class="k-sub">'
                     'No waiting builds</p></td></tr>')
    waiting_html = (
        "<table><thead><tr><th>Priority</th><th>Job</th><th>Host</th>"
        "<th>Status</th><th>Wait</th></tr></thead><tbody>"
        + "".join(wrows) + "</tbody></table>")
    arows: list[str] = []
    for row in [r for r in running if isinstance(r, dict)]:
        st = str(row.get("status", "running"))
        lbl = str(row.get("label", ""))
        arows.append(
            "<tr>"
            f'<td class="mono q-job" title="{_esc(lbl)}">{_esc(lbl)}</td>'
            f'<td class="mono" title="{_esc(row.get("host", ""))}">'
            f'<span class="dot g"></span>'
            f'{_esc(_short_host(row.get("host", "")))}</td>'
            f'<td class="mono">'
            f'{_esc(_fmt_queue_elapsed(row.get("elapsed_s")))}</td>'
            f'<td class="q-status">{_queue_status_cell(st, row.get("rc"), row)}'
            f'{_queue_log_button(row)}{_queue_investigate_button(row)}</td></tr>')
    if not arows:
        arows.append('<tr><td colspan="4"><p class="k-sub">'
                     'No active builds</p></td></tr>')
    active_html = (
        "<table><thead><tr><th>Job</th><th>Host</th>"
        "<th>Elapsed</th><th>Status</th></tr></thead><tbody>"
        + "".join(arows) + "</tbody></table>")
    drows: list[str] = []
    for row in [r for r in recent[:5] if isinstance(r, dict)]:
        st = str(row.get("status", "done"))
        lbl = str(row.get("label", ""))
        drows.append(
            "<tr>"
            f'<td class="mono q-job" title="{_esc(lbl)}">{_esc(lbl)}</td>'
            f'<td class="mono" title="{_esc(row.get("host", ""))}">'
            f'{_esc(_short_host(row.get("host", "")))}</td>'
            f'<td class="mono">'
            f'{_esc(_fmt_queue_elapsed(row.get("elapsed_s")))}</td>'
            f'<td class="q-status">{_queue_status_cell(st, row.get("rc"), row)}'
            f'{_queue_log_button(row)}{_queue_investigate_button(row)}</td></tr>')
    if not drows:
        drows.append('<tr><td colspan="4"><p class="k-sub">'
                     'No completed builds yet</p></td></tr>')
    done_html = (
        "<table><thead><tr><th>Job</th><th>Host</th>"
        "<th>Duration</th><th>Status</th></tr></thead><tbody>"
        + "".join(drows) + "</tbody></table>")
    body = ('<h4 class="qband">Waiting (Queued)</h4>%s'
            '<h4 class="qband">Active (Running)</h4>%s'
            '<h4 class="qband">Last 5 Completed</h4>%s'
            % (waiting_html, active_html, done_html))
    return (
        '<div id="remote-queue-panel">'
        '<h3 class="block">Remote Build Queue</h3>'
        f'<div class="queue-pills" data-qpills="1" '
        'hx-get="/partials/queue" hx-trigger="every 45s" '
        'hx-target="#remote-queue-panel" hx-swap="innerHTML">'
        f'{pills}</div>'
        f'<div data-qtable="1">{body}</div></div>')


# Note [Header-inline compact Agent Quotas (Lane 87)]: the panel renders
# INSIDE ``<header class="topbar cockpit-header">`` (See :func:`render_html`)
# right-aligned on the same flex row as the title block. Static
# ``file://`` placeholders are ultra-compact ``.quota-chip`` spans (short
# provider name only); under ``cockpit_server.py`` the ``↻`` button
# (visible only with ``[data-live="1"]``) hits ``GET /api/quotas?refresh=1``
# and ``dashboard_chrome.patchQuotas`` replaces the placeholder chips with
# weekly pace-colored chips from ``/api/live`` and ``live`` SSE payloads in
# place. Full detail (5h windows, reset times, pace, stale_reason) lives in
# each chip's ``title`` tooltip. The full provider label stays in the chip
# ``title`` so the face can show the short ``agy`` form.
_QUOTA_STATIC_PROVIDERS = (
    ("muse", "Muse", "Muse"),
    ("antigravity", "Antigravity", "Antigravity"),
    ("claude", "Claude", "Claude"),
    ("codex", "Codex", "Codex"),
    ("grok", "Grok", "Grok"),
)


def render_quotas_panel() -> str:
    """Static compact ``Agent Quotas`` chips (deterministic placeholder)."""
    chips = []
    for prov, short, full in _QUOTA_STATIC_PROVIDERS:
        chips.append(
            f'<span class="quota-chip" data-quota-provider="{_esc(prov)}" '
            f'title="{_esc(full)} — live via cockpit_server.py '
            f'· CodexBarCLI">'
            f'<span class="quota-name">{_esc(short)}</span></span>')
    grid = ('<div class="quota-chips" data-quota-grid="1">'
            + "".join(chips) + "</div>")
    return (
        '<div id="agent-quotas-panel" role="status" '
        'aria-label="Agent quotas">'
        "<!-- live via cockpit_server.py -->"
        f"{grid}"
        '<button type="button" id="quotaRefreshBtn" class="quota-refresh" '
        'title="Refresh agent quotas" aria-label="Refresh agent quotas">'
        "&#8635;</button></div>")


# Note [B3 hoisted remote-detail patterns]: ``_short_host`` and
# ``_summarize_remote_detail`` run per remote row; every previously inline
# pattern (host rewrite, per-flag ``--flag value``/``--flag=value``
# probes, gradlew task, ``--prompt-file`` capture, nix-store/python-flag
# cleanup) compiles once here. Patterns and replacements are unchanged;
# per-flag searches keep their independent leftmost-match semantics.
_SHORT_HOST_RE = re.compile(r"^aarch64-darwin-(\d+)\.lan$")
_OPT_RES = {
    flag: re.compile(rf"{re.escape(flag)}(?:=|\s+)([^\s]+)")
    for flag in ("--way", "-e", "--only", "--tier", "--mode", "--opt",
                 "--jvm", "--suite", "--backend", "--shard")
}
_GRADLEW_TASK_RE = re.compile(r"gradlew\s+([^\s]+)")
_PROMPT_FILE_RE = re.compile(r"--prompt-file\s+(\S+)")
_NIX_STORE_RE = re.compile(r"/nix/store/[a-z0-9]{32}-")
_PY_LEADER_RE = re.compile(r"^(?:python3?|bash|sh)\s+(?:-[A-Za-z]+\s+)*")
_DASH_FLAG_LEADER_RE = re.compile(r"^-[A-Za-z]+\s+(?:-[A-Za-z]+\s+)*")


def _short_host(host: object) -> str:
    """Compact display name for remote Macs: aarch64-darwin-N.lan -> mac-N."""
    s = str(host or "")
    return _SHORT_HOST_RE.sub(r"mac-\1", s)


def _summarize_remote_detail(detail: str) -> str:
    """Turn a raw remote `ps` command line into a concise readable label.

    The full raw string is always preserved in the HTML `title` attribute on
    `.remote-detail` so hovering reveals the exact command line.
    """
    s = " ".join(str(detail or "").split())
    if not s:
        return ""
    low = s.lower()
    if (low.startswith("reachable") or low.startswith("idle")
            or low.startswith("offline") or low.startswith("unreachable")
            or low.startswith("cached") or low.startswith("paused:")
            or low.startswith("load ")):
        return s

    def _opt(flag: str) -> str:
        m = _OPT_RES[flag].search(s)
        return m.group(1) if m else ""

    if "runtests.py" in s:
        parts = ["runtests.py"]
        way = _opt("--way") or _opt("-e")
        only = _opt("--only")
        if only:
            parts.append(only)
        elif way:
            parts.append(way)
        else:
            parts.append("GHC 9.14 testsuite")
        return " · ".join(parts)
    if "run_native_vs_jvm_bench.py" in s:
        bits = [b for b in (
            f"tier={_opt('--tier')}" if _opt("--tier") else "",
            _opt("--mode"),
            _opt("--opt"),
            _opt("--jvm"),
        ) if b]
        return "bench: " + (" ".join(bits) if bits else "native vs jvm")
    if "run_nofib.py" in s:
        bits = [b for b in (_opt("--mode"), _opt("--jvm"), _opt("--suite")) if b]
        return "nofib: " + (" ".join(bits) if bits else "suite")
    if "run_canonical_multibackend" in s:
        bits = [b for b in (_opt("--suite"), _opt("--backend")) if b]
        return "multibackend: " + (" ".join(bits) if bits else "suite")
    if "run_stackage_matrix.py" in s:
        shard = _opt("--shard")
        return f"stackage: shard {shard}" if shard else "stackage matrix"
    if "flagship" in low:
        return "flagship builds"
    if "gradlew" in low:
        m = _GRADLEW_TASK_RE.search(s)
        return f"gradlew {m.group(1)}" if m else "gradlew"

    # Generic cleanup: strip /nix/store/<hash>- prefixes and python flags
    cleaned = _NIX_STORE_RE.sub("", s)
    cleaned = _PY_LEADER_RE.sub("", cleaned)
    cleaned = _DASH_FLAG_LEADER_RE.sub("", cleaned)
    return cleaned if len(cleaned) <= 46 else cleaned[:45].rstrip() + "…"


_DISK_WHEEL_CIRC = 94.2477796  # 2 * pi * 15


def _render_disk_wheel_svg(used_pct: int | float | None,
                           avail_gb: float | None,
                           total_gb: float | None) -> str:
    """Render a compact 40x40px SVG disk-space donut wheel for a builder card."""
    pct_val: float | None = None
    if used_pct is not None and not isinstance(used_pct, bool):
        try:
            v = float(used_pct)
            if v == v:  # not NaN
                pct_val = max(0.0, min(100.0, v))
        except (TypeError, ValueError):
            pct_val = None
    avail_val: float | None = None
    if avail_gb is not None and not isinstance(avail_gb, bool):
        try:
            v = float(avail_gb)
            if v == v and v >= 0.0:
                avail_val = v
        except (TypeError, ValueError):
            avail_val = None
    total_val: float | None = None
    if total_gb is not None and not isinstance(total_gb, bool):
        try:
            v = float(total_gb)
            if v == v and v > 0.0:
                total_val = v
        except (TypeError, ValueError):
            total_val = None

    if pct_val is None:
        level = "unknown"
        dashoffset = _DISK_WHEEL_CIRC
        pct_text = "\u2014"
        free_text = "disk n/a"
        tip = "Disk usage not probed"
    else:
        if pct_val >= 90.0 or (avail_val is not None and avail_val < 30.0):
            level = "crit"
        elif pct_val >= 80.0 or (avail_val is not None and avail_val < 45.0):
            level = "warn"
        else:
            level = "ok"
        dashoffset = _DISK_WHEEL_CIRC * (1.0 - pct_val / 100.0)
        pct_text = f"{int(round(pct_val))}%"
        free_text = (f"{avail_val:.1f}G free" if avail_val is not None
                     else f"{int(round(100.0 - pct_val))}% free")
        if avail_val is not None and total_val is not None:
            tip = (f"Disk: {int(round(pct_val))}% used · "
                   f"{avail_val:.1f} GiB free / {total_val:.1f} GiB")
        elif avail_val is not None:
            tip = f"Disk: {int(round(pct_val))}% used · {avail_val:.1f} GiB free"
        else:
            tip = f"Disk: {int(round(pct_val))}% used"

    tip_esc = _esc(tip)
    return (
        f'<div class="remote-disk-wheel" data-disk-level="{level}" '
        f'title="{tip_esc}" aria-label="{tip_esc}">'
        f'<svg class="disk-ring" viewBox="0 0 40 40" role="img" aria-hidden="true">'
        f'<circle class="disk-ring-bg" cx="20" cy="20" r="15"></circle>'
        f'<circle class="disk-ring-arc" cx="20" cy="20" r="15" '
        f'stroke-dasharray="{_DISK_WHEEL_CIRC:.2f}" '
        f'stroke-dashoffset="{dashoffset:.2f}"></circle>'
        f'<text class="disk-ring-pct" x="20" y="20">{_esc(pct_text)}</text>'
        f'</svg>'
        f'<span class="disk-free-lbl mono">{_esc(free_text)}</span>'
        f'</div>'
    )


def render_remotes_cards(hosts: list[dict]) -> str:
    """Render the ``.remote-grid`` builder status cards with disk wheels."""
    cards = []
    for h in hosts:
        raw_state = str(h.get("state", ""))
        state = _esc(raw_state)
        dot = {"active": "g", "idle": "s", "offline": "r"}.get(raw_state, "s")
        pcls, _dot = _REMOTE_STATE_PILL.get(raw_state, ("slate", "s"))
        prog = ""
        if h.get("progress_pct") is not None:
            try:
                pct = float(h["progress_pct"])
                prog = (f'<div class="bar prod"><i style="width:{pct:.0f}%">'
                        "</i></div>")
            except (TypeError, ValueError):
                prog = ""
        host_esc = _esc(h["host"])
        host_short = _esc(_short_host(h["host"]))
        detail_raw = str(h.get("detail", "") or "")
        detail_short = _esc(_summarize_remote_detail(detail_raw))
        detail_full = _esc(detail_raw)
        wheel = _render_disk_wheel_svg(
            h.get("disk_used_pct"),
            h.get("disk_avail_gb"),
            h.get("disk_total_gb"),
        )
        cards.append(
            f"<div class=\"remote-card\" data-remote-host=\"{host_esc}\">"
            f"<div class=\"remote-card-row\">"
            f"<div class=\"remote-card-meta\">"
            f"<span class=\"host mono\" title=\"{host_esc}\">{host_short}</span>"
            f"<span class=\"remote-state-pill pill {pcls}\">"
            f"<span class=\"dot {dot}\"></span>{state}</span>"
            f"<div class=\"remote-detail mono\" title=\"{detail_full}\">"
            f"{detail_short}{prog}</div></div>"
            f"{wheel}</div></div>")
    return '<div class="remote-grid">' + "".join(cards) + "</div>"


def render_worktrees(ctx: dict) -> str:
    all_wts = ctx["worktrees"]
    interesting = [
        w for w in all_wts
        if w.get("running")
        or ((w.get("ahead") or 0) > 0 and not w.get("stale"))
        or w.get("isolated")
    ]
    idle = [w for w in all_wts if w not in interesting]
    shown = interesting + [w for w in idle if not w.get("stale")][:max(0, 6 - len(interesting))]
    hidden_idle = max(0, len(all_wts) - len(shown))
    rows = []
    for w in shown:
        name = _esc(Path(w["path"]).name or w["path"])
        branch = _esc(w["branch"])
        if w.get("isolated"):
            pill = '<span class="pill violet">ISOLATED</span>'
        elif w.get("running"):
            wt_base = Path(w["path"]).name or w["path"]
            task_label = w.get("task") or "session log"
            task_tag = (
                f' <a href="#" class="t-tags muse-log-btn"'
                f' data-worktree="{_esc(wt_base)}"'
                f' data-task="{_esc(str(w.get("task") or ""))}"'
                f' title="View prettified Muse session log for {_esc(wt_base)}">'
                f'{_esc(task_label)}</a>'
            )
            pill = f'<span class="pill green"><span class="dot g"></span>RUNNING</span>{task_tag}'
        elif (w.get("ahead") or 0) > 0 and not w.get("stale"):
            pill = f'<span class="pill blue">AHEAD (+{w["ahead"]})</span>'
        elif w.get("dirty") is False:
            pill = '<span class="pill slate">CLEAN</span>'
        elif w.get("dirty"):
            pill = '<span class="pill amber">DIRTY</span>'
        else:
            pill = '<span class="pill slate">n/a</span>'
        rows.append(
            f"<tr><td class=\"mono\">{name}</td><td class=\"mono\">{branch}</td>"
            f"<td>{pill}</td><td class=\"mono\">{_esc(w['head'])}</td></tr>")
    extra_note = (
        f'<p class="k-sub">+ {hidden_idle} idle/historical worktrees on disk</p>'
        if hidden_idle else ""
    )
    table = (
        '<table><thead><tr><th>Worktree</th><th>Branch</th><th>Status</th>'
        '<th>HEAD</th></tr></thead><tbody>' + "".join(rows) + "</tbody></table>"
        + extra_note
        if rows else '<p class="k-sub">No worktrees reported.</p>')
    host_cards = render_remotes_cards(ctx["remotes"]["hosts"])
    probed = "live probed" if ctx["remotes"]["probed"] else "cached snapshot"
    queue = ctx.get("queue") if isinstance(ctx, dict) else None
    queue_panel = render_queue_panel(
        queue if isinstance(queue, dict) else {})
    # Note [Header-inline Agent Quotas (Lane 87)]: the quotas strip lives
    # INSIDE the page header (right-aligned on the title row) so quotas
    # are visible on page load; the Remote Hosts section keeps only host
    # cards + the queue panel.
    try:
        fleet_panel = render_remote_fleet_lanes()
    except Exception:
        fleet_panel = ""
    return (
        f'<h3 class="block">Remote Hosts &middot; {probed}</h3>{host_cards}'
        f'{queue_panel}'
        f'{fleet_panel}'
        f'<h3 class="block">Local Worktrees and Rolling Muse Queue</h3>{table}')


def _domain_pill_cls(domain: str) -> str:
    return {
        "PERF": "green",
        "PIXEL": "blue",
        "CONSOLIDATION": "violet",
        "CAS/IR": "amber",
        "MULTIBACKEND": "amber",
        "RTS": "amber",
        "STACKAGE": "blue",
    }.get(domain, "slate")


def render_feed(ctx: dict) -> str:
    # Note [Commit hover card]: each row clips to one line via CSS and
    # carries full metadata in data-* attributes; a single position:fixed
    # #commit-tip card (populated with textContent-safe esc()) shows the
    # full SHA, author, timestamp, domain, subject and body on hover.
    items = []
    for c in ctx["commits"]["recent"][:36]:
        cls = _domain_pill_cls(c["domain"])
        items.append(
            f'<li class="commit-row" data-full-sha="{_esc(c.get("full_sha", c["sha"]))}"'
            f' data-author="{_esc(c.get("author", ""))}"'
            f' data-when="{_esc(c["when"])}" data-domain="{_esc(c["domain"])}"'
            f' data-subject="{_esc(c["subject"])}"'
            f' data-body="{_esc(c.get("body", ""))}">'
            f'<span class="sha mono">{_esc(c["sha"])}'
            f'</span><span class="when mono">{_esc(c["when"])}</span>'
            f'<span class="pill {cls}">{_esc(c["domain"])}</span>'
            f'<span class="subj">{_esc(c["subject"])}</span></li>')
    feed = '<ul class="feed">' + "".join(items) + "</ul>" if items else \
        '<p class="k-sub">No commits found.</p>'
    return feed + '<div id="commit-tip" role="tooltip"></div>'


# Note [Live Activity and Signals Log (Lane 101)]: the activity card shows
# static rows for ``file://`` (recent commits plus queued/running/recent
# jobs plus best-effort RCA/feedback signals, all HTML-escaped) and is
# patched live over HTTP by ``dashboard_chrome.live_client_js``
# (``/api/activity`` merge + ``event: activity`` prepend, deduped by
# ``data-activity-id``). Filter chips are pure DOM toggles so they work on
# ``file://`` too; the live client honors the active chip for new rows.
_ACTIVITY_FILTERS = (("all", "All"), ("commit", "Commits"),
                     ("job", "Jobs"), ("signal", "Signals"))


def collect_activity_signals(limit: int = 8) -> list:
    """Best-effort static RCA/feedback rows (never raises, file:// safe).

    Called ONCE from :func:`build_context` (like the queue snapshot) so
    every render of the same context stays byte-identical even while the
    live RCA/feedback sinks keep changing underneath.
    """
    items: list = []
    try:
        import scripts.job_rca as _rca_mod  # type: ignore[no-redef]
    except ImportError:
        try:
            import job_rca as _rca_mod  # type: ignore[no-redef]
        except ImportError:
            _rca_mod = None  # type: ignore[assignment]
    if _rca_mod is not None:
        try:
            paths = sorted(Path(str(_rca_mod.rca_dir())).glob("*.json"),
                           key=lambda p: p.stat().st_mtime,
                           reverse=True)[:limit]
            for path in paths:
                try:
                    mtime = float(path.stat().st_mtime)
                    data = json.loads(path.read_text(encoding="utf-8"))
                except (OSError, ValueError):
                    continue
                if not isinstance(data, dict):
                    continue
                jid = str(data.get("id") or data.get("job_id")
                          or path.stem)
                if not jid:
                    continue
                items.append({"id": "rca-" + jid + "-" + str(int(mtime)),
                              "when": "",
                              "text": "RCA " + jid + ": "
                              + str(data.get("category") or "rca")})
                if len(items) >= limit:
                    break
        except Exception:
            pass
    if len(items) < limit:
        try:
            from scripts import cockpit_server as _cs
        except ImportError:
            try:
                import cockpit_server as _cs  # type: ignore[no-redef]
            except ImportError:
                _cs = None  # type: ignore[assignment]
        if _cs is not None:
            try:
                lines = _cs.feedback_jsonl_path().read_text(
                    encoding="utf-8").splitlines()[-limit:]
            except (OSError, ValueError):
                lines = []
            for line in lines:
                try:
                    rec = json.loads(line)
                except ValueError:
                    continue
                if not isinstance(rec, dict):
                    continue
                if str(rec.get("kind") or "") == "job-investigate":
                    text = ("Investigate " + str(rec.get("id") or "?")
                            + " [" + str(rec.get("status") or "?") + "]")
                else:
                    note = str(rec.get("note") or "").strip()
                    text = ("Feedback: " + note[:80]) if note else \
                        "Feedback note"
                items.append({"id": "feedback-static-" + str(len(items)),
                              "when": "", "text": text})
                if len(items) >= limit:
                    break
    return items[:limit]


def render_activity_panel(ctx: dict) -> str:
    """Compact ``Live Activity and Signals Log`` card (static + live)."""
    chips = []
    for key, label in _ACTIVITY_FILTERS:
        cls = " on" if key == "all" else ""
        chips.append(
            f'<button type="button" data-activity-filter="{_esc(key)}"'
            f' class="{cls.strip()}">{_esc(label)}</button>'.replace(
                ' class=""', ''))
    rows = []
    commits = ((ctx.get("commits") or {}).get("recent") or [])[:12]
    for c in commits:
        if not isinstance(c, dict):
            continue
        sha = str(c.get("sha") or "")
        if not sha:
            continue
        text = str(c.get("subject") or sha)
        rows.append(
            f'<li data-kind="commit" data-activity-id="{_esc("commit-" + sha)}">'
            f'<span class="act-dot commit" aria-hidden="true"></span>'
            f'<span class="act-when">{_esc(c.get("when", ""))}</span>'
            f'<span class="act-text">{_esc(text)}</span></li>')
    queue = ctx.get("queue") if isinstance(ctx, dict) else None
    if isinstance(queue, dict):
        job_rows = []
        for band in ("running", "recent"):
            band_rows = queue.get(band, [])
            if isinstance(band_rows, list):
                job_rows.extend(band_rows)
        for row in job_rows[:8]:
            if not isinstance(row, dict) or not row.get("id"):
                continue
            jid = str(row.get("id"))
            status = str(row.get("status") or "unknown")
            label = str(row.get("label") or jid)
            rows.append(
                f'<li data-kind="job" data-activity-id="'
                f'{_esc("job-" + jid + "-" + status)}">'
                f'<span class="act-dot job" aria-hidden="true"></span>'
                f'<span class="act-when">{_esc(status)}</span>'
                f'<span class="act-text">{_esc(label)}</span></li>')
    for item in (ctx.get("activity_signals") or []):
        if not isinstance(item, dict):
            continue
        rows.append(
            f'<li data-kind="signal" '
            f'data-activity-id="{_esc(item.get("id", ""))}">'
            f'<span class="act-dot signal" aria-hidden="true"></span>'
            f'<span class="act-text">{_esc(item.get("text", ""))}</span></li>')
    body = ('<ul id="activity-list">' + "".join(rows) + "</ul>") if rows else \
        '<p class="k-sub">No activity yet.</p>'
    return (
        '<div class="card" id="activity-panel">'
        '<h3 class="block">Live Activity and Signals Log</h3>'
        '<p class="k-sub">Recent commits, remote job transitions and '
        "RCA/feedback signals &middot; live via cockpit_server.py</p>"
        '<div class="activity-filters" role="group" '
        'aria-label="Filter activity">' + "".join(chips) + "</div>"
        + body + "</div>")


def _hm_peak_label(peak: dict) -> str:
    hour = (peak or {}).get("hour", "")
    count = (peak or {}).get("count", 0)
    if not hour:
        return "Peak: n/a"
    try:
        label = datetime.datetime.strptime(hour, "%Y-%m-%dT%H").strftime("%m-%d %H:00")
    except ValueError:
        label = hour
    return f"Peak: {int(count)}/hr at {label}"


def _hm_daily_rolling(daily: list[dict]) -> list[float]:
    """Centered 3-day rolling mean of per-day commit counts.

    Malformed entries fail closed to 0.0; edges average the days that
    exist. Returns one float per input day, never raising.
    """
    counts: list[float] = []
    for entry in daily or []:
        try:
            counts.append(float((entry or {}).get("count", 0) or 0))
        except (TypeError, ValueError, AttributeError):
            counts.append(0.0)
    smooth: list[float] = []
    for i in range(len(counts)):
        window = counts[max(0, i - 1): i + 2]
        smooth.append(sum(window) / len(window) if window else 0.0)
    return smooth


def render_hourly_commits(ctx: dict) -> str:
    """Single unified Day-1 micro-heatmap with overlaid daily-pace sparkline.

    One card: N day columns from PROJECT_START_DATE (2026-08-20, oldest
    left -> today right) x 24 hour rows, crisp 4x4px cells (rx=1, 1px
    gap), 00h/06h/12h/18h/23h row labels plus sparse MM-DD ticks (first
    day, ~every 14 days, last day), compact stat pills (24h, 7d, Since
    Day 1, Peak) and the Less/More legend inline in the card header. A
    subtle daily commit-pace trend (3-day rolling average of daily_all,
    normalized into the grid) is overlaid across the grid with
    pointer-events disabled so no 4x4px cell hover is blocked. Hover on
    every cell reuses the existing position:fixed #hm-tip handler.
    """
    c = ctx.get("commits", {})
    hourly = c.get("hourly_90d") or c.get("hourly_56d") \
        or c.get("hourly_14d") or c.get("hourly_buckets") or {}
    daily = c.get("daily_all") or c.get("daily_90d") \
        or c.get("daily_56d") or []
    peak = c.get("peak_hour") or {"hour": "", "count": 0}
    commits_24h = c.get("commits_24h", 0)
    commits_7d = c.get("commits_7d",
                       sum(int(v or 0) for v in hourly.values()))
    since_total = c.get("commits_since_start",
                        sum(int(v or 0) for v in hourly.values()))
    start_label = c.get("start_date") or PROJECT_START_DATE.strftime("%Y-%m-%d")
    dates = [str((d or {}).get("day", "")) for d in daily
             if isinstance(d, dict) and (d or {}).get("day")]
    if not dates:
        dates = sorted({k[:10] for k in hourly
                        if len(k) == 13 and k[10] == "T"})
    if not dates:
        anchor = _hourly_anchor()
        today = anchor.date()
        first_day = min(PROJECT_START_DATE, today)
        span = (today - first_day).days + 1
        dates = [(first_day + datetime.timedelta(days=d)).strftime("%Y-%m-%d")
                 for d in range(span)]
    dates = sorted(dates)
    ncols = len(dates)
    if not daily or len(daily) != ncols:
        by_day: dict[str, int] = {}
        for key, val in hourly.items():
            if len(key) == 13 and key[10] == "T":
                try:
                    by_day[key[:10]] = by_day.get(key[:10], 0) + int(val or 0)
                except (TypeError, ValueError):
                    pass
        daily = [{"day": ds, "count": by_day.get(ds, 0)} for ds in dates]
    cw, chh, gap = 4, 4, 1
    ox, y_top, y_bot, top, bottom = 36, 3, 19, 25, 34
    pitch = cw + gap
    grid_w = ncols * pitch - gap
    grid_h = 24 * pitch - gap
    svg_w = ox + grid_w
    svg_h = top + grid_h + bottom
    cells = []
    # One-line daily commit-pace sparkline cleanly above the Nx24 grid
    # (never overlapping heatmap cells), aligned 1:1 with the day cols.
    trend_vals = _hm_daily_rolling(daily)
    tmax = max(trend_vals + [0.0])
    trend_pts = []
    for i in range(ncols):
        x = ox + i * pitch + cw / 2.0
        v = trend_vals[i] if i < len(trend_vals) else 0.0
        y = y_bot - (v / tmax * (y_bot - y_top)) if tmax > 0 else float(y_bot)
        trend_pts.append(f"{x:.1f},{y:.1f}")
    trend_line = " ".join(trend_pts)
    cells.append(f'<text class="hm-hour" x="0" y="{y_bot - 3}">pace</text>')
    cells.append(
        '<defs><linearGradient id="hm-pace-fade" x1="0%" y1="0%" '
        'x2="100%" y2="0%">'
        '<stop offset="0%" stop-color="#16a34a" stop-opacity="0.32"/>'
        '<stop offset="100%" stop-color="#16a34a" stop-opacity="0.95"/>'
        "</linearGradient></defs>")
    cells.append(
        '<polyline class="hm-trend" points="' + trend_line + '" '
        'fill="none" stroke="url(#hm-pace-fade)" stroke-width="1.35" '
        'stroke-linejoin="round" stroke-linecap="round" '
        'style="pointer-events:none"/>')
    if trend_pts:
        last_x, last_y = trend_pts[-1].split(",")
        cells.append(
            f'<circle class="hm-trend-dot" cx="{last_x}" cy="{last_y}" '
            'r="2" fill="#16a34a" style="pointer-events:none"/>')
    for col, day in enumerate(dates):
        for hh in range(24):
            key = f"{day}T{hh:02d}"
            n = int(hourly.get(key, 0) or 0)
            x = ox + col * pitch
            y = top + hh * pitch
            lvl = hourly_level(n)
            tip = f"{day} {hh:02d}:00-{hh:02d}:59 \u00b7 {n} commits"
            cells.append(
                f'<rect class="hm-cell hm-l{lvl}" x="{x}" y="{y}" '
                f'width="{cw}" height="{chh}" rx="1" '
                f'data-tip="{_esc(tip)}">'
                f"<title>{_esc(tip)}</title></rect>")
    for hh in (0, 6, 12, 18, 23):
        ymid = top + hh * pitch + chh
        cells.append(
            f'<text class="hm-hour" x="0" y="{ymid}">{hh:02d}h</text>')
    ty = top + grid_h + 10
    tick_cols: list[int] = [0]
    tick_cols += [k * 14 for k in range(1, (ncols + 13) // 14)
                  if k * 14 <= ncols - 6]
    if ncols - 1 not in tick_cols:
        tick_cols.append(ncols - 1)
    for col in tick_cols:
        day = dates[col]
        try:
            day_label = datetime.datetime.strptime(day, "%Y-%m-%d").strftime("%m-%d")
        except ValueError:
            day_label = day
        x = ox + col * pitch + cw / 2.0
        cells.append(
            f'<text class="hm-day" x="{x:.1f}" y="{ty}" text-anchor="end" '
            f'transform="rotate(-45 {x:.1f} {ty})">{_esc(day_label)}</text>')
    grid_svg = (
        f'<svg viewBox="0 0 {svg_w} {svg_h}" width="{svg_w}" height="{svg_h}" role="img" '
        'aria-label="hourly commit activity heatmap">'
        + "".join(cells) + "</svg>")
    legend_cells = "".join(
        f'<svg width="9" height="9"><rect class="hm-cell hm-l{i}" '
        f'width="8" height="8" rx="1" data-tip="level {i}"/></svg>'
        for i in range(5))
    peak_label = _hm_peak_label(peak)
    header = (
        '<div class="hm-head">'
        "<h3 class=\"block\">Commit Activity Over Time (Hourly Buckets)</h3>"
        '<div class="hm-pills hm-stats">'
        f'<span class="pill slate">24h: {int(commits_24h)}</span>'
        f'<span class="pill slate">7d: {int(commits_7d)}</span>'
        f'<span class="pill slate">Since {_esc(start_label)}: '
        f'{int(since_total):,}</span>'
        f'<span class="pill green">{_esc(peak_label)}</span></div>'
        f'<div class="hm-legend"><span>Less</span>{legend_cells}<span>More</span></div>'
        "</div>"
        f'<div class="hm-sub">{ncols} days x 24 hours '
        f'(since {_esc(start_label)} \u00b7 {_esc(PROJECT_START_SHA)})</div>')
    return (
        '<div class="card hm-full hm-compact-card">'
        f"{header}"
        f'<div class="hm-grid-wrap">{grid_svg}</div>'
        '<div id="hm-tip" role="tooltip"></div></div>')


def render_tracks(ctx: dict) -> str:
    tracks = ctx["tracks"]
    n = len(tracks)
    n_active = sum(1 for t in tracks if t["status"] == "ACTIVE")
    n_cut = sum(1 for t in tracks if t["status"] == "PROD CUTOVER")
    n_near = sum(1 for t in tracks
                 if max(t["engine_pct"], t["prod_pct"]) >= 80
                 and t["status"] not in ("ISOLATED", "DONE"))
    n_done = sum(1 for t in tracks if t["status"] == "DONE")
    n_iso = sum(1 for t in tracks if t["status"] == "ISOLATED")
    controls = (
        '<div class="controls">'
        f'<button data-f="all" class="on">All ({n})</button>'
        f'<button data-f="active">Active Now ({n_active})</button>'
        f'<button data-f="cutover">Needs Prod Cutover ({n_cut})</button>'
        f'<button data-f="near">Near Complete (&gt;=80%) ({n_near})</button>'
        f'<button data-f="done">Done ({n_done})</button>'
        f'<button data-f="isolated">Isolated ({n_iso})</button>'
        '<input id="q" type="search" placeholder="Filter tracks, invariants, files, or blockers...">'
        '<span class="legend"><span><span class="sw" style="background:var(--accent-engine)">'
        "</span>Core Engine and Verifiers</span><span>"
        '<span class="sw" style="background:var(--accent-prod)"></span>'
        "Production ghc and Real-Corpus Gate (INV-QUAL-001/002)</span></span>"
        "</div>")
    b = ctx["breakdown"]
    strip = (
        '<div class="audit-strip">Parallelism and Work-Breakdown Audit: '
        f'{b["in_flight"]} IN_FLIGHT &middot; {b["ready_parallel"]} READY_PARALLEL '
        f'&middot; {b["dep_gated"]} DEP_GATED across {b["incomplete_tracks"]} '
        "incomplete tracks.</div>")
    rows = []
    for t in sorted(tracks, key=_track_display_key):
        eng = float(t["engine_pct"])
        prod = float(t["prod_pct"])
        pri_pill = priority_pill(t.get("priority"))
        cadence = str(t.get("cadence") or "finite")
        cad_pill = (
            '<span class="pill blue" title="Recurring standing qualification '
            'gate: re-evaluates after commits/batches and only closes once '
            'all implementation tracks are DONE and targets pass">'
            'RECURRING GATE</span>'
            if cadence == "recurring" else ""
        )
        prod_kind = "prod"
        tags = " ".join(_esc(x) for x in t.get("invariants", []))
        delivered = "".join(f"<li>{_esc(d)}</li>" for d in t.get("delivered", []))
        missing = "".join(
            f"<li>{slice_pill(m['state'])} "
            f"{resource_pill(m.get('resource_class'), m.get('est_min'))} "
            f"{_esc(m['title'])}"
            + (f' <span class="t-tags">dep: {_esc(m.get("dep", ""))}</span>'
               if m.get("dep") and m["dep"] != "none" else "")
            + "</li>"
            for m in t.get("missing_to_100", []))
        sources = "".join(f"<li><code>{_esc(s)}</code></li>"
                          for s in t.get("sources", []))
        checks = "".join(f"<li><code>{_esc(c)}</code></li>"
                         for c in t.get("checks", []))
        rows.append(
            f'<details class="track-row" id="track-{_esc(t["id"])}" '
            f'data-status="{_esc(t["status"])}" '
            f'data-cadence="{_esc(cadence)}" '
            f'data-eng="{eng:.1f}" data-prod="{prod:.1f}">'
            "<summary>"
            f'<span><span class="t-title">{_esc(t["title"])}</span><br>'
            f'<span class="t-tags">{tags}</span></span>'
            f"<span>{status_pill(t['status'])}"
            f"{(' ' + pri_pill) if pri_pill else ''}"
            f"{(' ' + cad_pill) if cad_pill else ''}</span>"
            f'<span class="t-num pct">{eng:.0f}%{_mini_bar(eng, "engine")}</span>'
            f'<span class="t-num pct">{prod:.0f}%{_mini_bar(prod, prod_kind)}</span>'
            f'<span class="t-ev">{_esc(t["evidence"])}</span>'
            f'<span class="t-blocker">{_esc(t["blocker"])}</span>'
            '<span class="chev">▸</span>'
            "</summary>"
            '<div class="drawer">'
            f"<div><h4>Delivered Architecture and Proofs</h4><ul>{delivered}</ul></div>"
            f"<div><h4>Remaining Work Breakdown to 100%</h4><ul>{missing or '<li>Complete.</li>'}</ul></div>"
            f"<div><h4>Key Source Paths and Check Targets</h4><ul>{sources}{checks}</ul></div>"
            "</div></details>")
    thead = (
        '<div class="track-head">'
        "<span>Track and Invariants</span>"
        "<span>Status</span>"
        '<span class="r">Core Engine</span>'
        '<span class="r">Prod and Corpus</span>'
        "<span>Verified Evidence</span>"
        "<span>Primary Remaining Blocker</span>"
        "<span></span></div>"
    )
    return controls + strip + thead + "".join(rows)


# Note [Open TODOs section]: compact UNSTARTED card grouped by TODO.md
# ``##`` section. Pure markup: no new JS, no emoji, monochrome slate pills.
# Note [B3 hoisted inline-markdown patterns]: ``_md_inline_html`` runs per
# TODO title; code/bold/italic patterns compile once instead of per title.
_MD_CODE_RE = re.compile(r"`([^`]+)`")
_MD_BOLD_RE = re.compile(r"\*\*([^*]+)\*\*")
_MD_ITALIC_RE = re.compile(r"\*([^*]+)\*")


def _md_inline_html(text: str) -> str:
    """Render minimal XSS-safe inline Markdown (`code`, **bold**, *italic*)."""
    s = _esc(text)
    s = _MD_CODE_RE.sub(r"<code>\1</code>", s)
    s = _MD_BOLD_RE.sub(r"<strong>\1</strong>", s)
    s = _MD_ITALIC_RE.sub(r"<em>\1</em>", s)
    return s


def render_open_todos(ctx: dict) -> str:
    """Open TODO table with a pure-``TODO.md`` freetext milestone combobox.

    The ``<datalist id="todo-milestones-list">`` carries ONLY the distinct
    non-``"undecided"`` milestones present in ``open_items`` (zero hardcoded
    built-ins), so a milestone auto-deletes from both the datalist and the
    filter bar when its last TODO moves off it. Each row renders a static
    ``.todo-ms-static`` pill (the ``file://`` view) plus a live
    ``.todo-ms-input`` combobox shown only under ``[data-live="1"]``; the
    combobox POSTs ``/api/todo/milestone`` on change/Enter (See Lane 78B).
    """
    items = ctx.get("todo", {}).get("open_items", []) or []
    status_rank = {
        "IN PROGRESS": 0,
        "BLOCKED": 1,
        "ISOLATED": 2,
        "PARKED": 2,
        "UNSTARTED": 3,
    }
    milestone_rank = {
        "alpha.1": 0,
        "upstream": 1,
        "post-alpha.1": 2,
    }
    ordered = sorted(
        enumerate(items),
        key=lambda pair: (
            status_rank.get(str(pair[1].get("status") or "UNSTARTED"), 3),
            milestone_rank.get(
                str(pair[1].get("milestone") or "undecided"), 3),
            pair[0],
        ),
    )
    pill_map = {"IN PROGRESS": "blue", "ISOLATED": "violet",
                "PARKED": "violet", "BLOCKED": "amber", "UNSTARTED": "slate"}
    ms_pill = {"alpha.1": "amber", "post-alpha.1": "slate",
               "upstream": "blue"}
    active = sorted({str(i.get("milestone") or "undecided") for i in items
                     if str(i.get("milestone") or "undecided") != "undecided"})
    has_undecided = any(str(i.get("milestone") or "undecided") == "undecided"
                        for i in items)
    options = "".join(
        f'<option value="{_esc(ms)}"></option>' for ms in active)
    pills = ['<button type="button" data-ms-filter="all" '
             'class="on">All</button>']
    pills += [f'<button type="button" data-ms-filter="{_esc(ms)}">'
              f"{_esc(ms)}</button>" for ms in active]
    if has_undecided:
        pills.append('<button type="button" data-ms-filter="undecided">'
                     "undecided</button>")
    rows = []
    for _, item in ordered:
        sec = str(item.get("section", "General") or "General")
        st = str(item.get("status") or "UNSTARTED")
        ms = str(item.get("milestone") or "undecided")
        pcls = pill_map.get(st, "slate")
        mcls = ms_pill.get(ms, "slate")
        cell = _md_inline_html(str(item.get("title", "")))
        ev = item.get("ground_truth_evidence") or []
        if ev:
            shown = "<br>".join(
                _esc(str(e)[:160]) for e in ev[:4])
            cell += (f'<br><span class="k-sub mono">ground truth: '
                     f"{shown}</span>")
        try:
            lineno = int(item.get("line") or 0)
        except (TypeError, ValueError):
            lineno = 0
        title = str(item.get("title", ""))
        ms_value = "" if ms == "undecided" else ms
        rows.append(
            f'<tr data-ms="{_esc(ms)}">'
            f'<td><span class="pill {pcls}">{_esc(st)}</span></td>'
            f'<td><span class="pill {mcls} todo-ms-static">{_esc(ms)}</span>'
            f'<input class="todo-ms-input" list="todo-milestones-list" '
            f'value="{_esc(ms_value)}" placeholder="undecided" '
            f'data-todo-line="{lineno}" '
            f'data-todo-title="{_esc(title)}">'
            f'<span class="todo-ms-state" aria-live="polite"></span></td>'
            f'<td class="t-tags">{_md_inline_html(sec)}</td>'
            f"<td>{cell}</td></tr>")
    body = ("".join(rows) if rows else
            '<tr><td colspan="4" class="k-sub">No open items.</td></tr>')
    return (
        "<section><h2>Open & Distant TODOs "
        f'<span class="side">{len(items)} unchecked items in TODO.md '
        "&middot; live status &amp; milestones from TODO.md</span></h2>"
        f'<datalist id="todo-milestones-list">{options}</datalist>'
        '<div class="todo-ms-filters" role="group" '
        'aria-label="Filter by milestone"><span class="k-sub">Milestone:'
        "</span>" + "".join(pills) + "</div>"
        '<div class="card"><table><thead><tr><th>Status</th>'
        "<th>Milestone</th><th>Section</th>"
        '<th>Item</th></tr></thead><tbody id="open-todos-body">'
        + body + "</tbody></table></div>"
        "</section>")


def render_html(ctx: dict) -> str:
    # Note [Header-inline Agent Quotas (Lane 87)]: ``#agent-quotas-panel``
    # lives INSIDE the header, right-aligned on the same flex row as the
    # title block (``margin-left: auto`` in chrome_css; the header wraps on
    # narrow screens), so quotas are visible on page load without a
    # separate strip.
    c = ctx["commits"]
    topbar = (
        "<header class=\"topbar cockpit-header\"><div>"
        "<h1>GHC-JVM and Multi-Target Compiler</h1>"
        "<p class=\"sub\">Architecture Progress and Live Operations Cockpit</p>"
        f"<p class=\"meta\">HEAD {_esc(c['head'])} &middot; {_esc(c['branch'])} "
        f"&middot; Generated {_esc(ctx['generated_utc'])}</p></div>"
        f"{render_quotas_panel()}</header>")
    kpi = render_kpi_strip(ctx)
    live = (
        '<section><h2>Currently In Progress <span class="side">live worktrees, '
        "worker pool, remote qualification, latest master landings</span></h2>"
        f"{render_hourly_commits(ctx)}"
        '<div class="split">'
        f'<div class="card">{render_worktrees(ctx)}</div>'
        f'<div class="card"><h3 class="block">Recent master Landings (Last 36 '
        f"Commits)</h3>{render_feed(ctx)}</div>"
        "</div>"
        f"{render_activity_panel(ctx)}</section>")
    tracks = (
        f'<section class="tracks-section"><h2>All {len(ctx["tracks"])} Big-Ticket Architecture and '
        'Qualification Tracks <span class="side">click a row to expand</span></h2>'
        f"{render_tracks(ctx)}</section>")
    dep = render_dep_graph_section(ctx)
    gantt = render_gantt_section(ctx)
    open_todos = render_open_todos(ctx)
    foot = (
        "<footer>Deterministic zero-LLM render from project-tracks.json plus live "
        "repo signals. Sibling views: perf-dashboard.html, estimation-dashboard.html, "
        "testsuite-pixel-normal.html, PERF-DASHBOARD.md, FLAG-SPRAWL-AUDIT.md.</footer>")
    return (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        "<title>GHC-JVM Project Dashboard</title>\n<style>\n" + CSS + "\n"
        + _chrome_css() + "\n</style>\n"
        "</head>\n<body>\n<script>try{var s=null;try{s=localStorage.getItem("
        "'ghc_jvm_theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}try{if(location.protocol!=='file:')document.documentElement.setAttribute('data-live','1')}catch(e){}</script>\n"
        + _render_cockpit_nav("project") + "\n"
        f'<div class="shell cockpit-page">{topbar}'
        f'<section><h2>Executive KPI Strip <span class="side">computed live from '
        f"repo state</span></h2>{kpi}</section>{live}{dep}{gantt}{tracks}{open_todos}{foot}</div>\n"
        '<div id="cockpit-toast-stack" aria-live="polite"></div>\n'
        '<button type="button" id="toastMuteBtn" aria-pressed="false" '
        'title="Mute activity popups">Mute</button>\n'
        "<script>\n" + JS + "\n</script>\n"
        "<script>\n" + _theme_toggle_js() + "\n</script>\n"
        "<script>\n" + _redact_toggle_js() + "\n</script>\n"
        "<script>\n" + _live_client_js() + "\n</script>\n"
        "<script>\n" + _annotate_client_js() + "\n</script>\n</body>\n</html>\n")


def render_md(ctx: dict) -> str:
    lines = ["# GHC-JVM Project Dashboard",
             "",
             f"HEAD `{ctx['commits']['head']}` - "
             f"{ctx['commits']['branch']} - Generated {ctx['generated_utc']}.",
             "",
             "Sibling views: `perf-dashboard.html`, `estimation-dashboard.html`, "
             "`testsuite-pixel-normal.html`, `PERF-DASHBOARD.md`, "
             "`FLAG-SPRAWL-AUDIT.md`.",
             "",
             "## Executive KPIs",
             ""]
    p, px = ctx["perf"], ctx["pixel"]
    lines.append(f"- JVM warm geomean (Temurin 25): "
                 f"{_fmt_float(p['warm_geomean'])}x vs ghc -O2 "
                 f"({p['lt1']}/{p['paired_cells']} < 1.0x, "
                 f"{p['lt2']}/{p['paired_cells']} < 2.0x)")
    lines.append(f"- Upstream testsuite: {px['jvm_pass']:,}/{px['stock_pass']:,} "
                 f"stock-passing ({px['parity_pct']:.1f}%) on normal (-O0)")
    eco = ctx.get("ecosystem") or {}
    lines.append(f"- Ecosystem readiness: {eco.get('stackage_passing', 0)}/"
                 f"{eco.get('stackage_total', 0)} pkgs PASS, "
                 f"{eco.get('flagship_passing', 0)}/"
                 f"{eco.get('flagship_total', 0)} apps PASS "
                 f"(flagship {eco.get('flagship_probe_pass', 0)}/"
                 f"{eco.get('flagship_probe_total', 0)} probes pass; "
                 f"stackage {eco.get('stackage_cells_pending', 0)} cells PENDING)")
    todo_pct = ctx["todo"]["pct"]
    todo_pct_s = f"{todo_pct:.1f}%" if todo_pct is not None else "n/a"
    lines.append(f"- TODO: {ctx['todo']['done']} / {ctx['todo']['total']} "
                 f"({todo_pct_s} [x]); flags: "
                 f"{ctx['flags']['keep']} permanent, "
                 f"{ctx['flags']['retire']} slated for retirement")
    lines.append(f"- Fleet: {ctx['commits']['commits_24h']} commits / 24h; "
                 f"{len(ctx['worktrees'])} worktrees tracked")
    cm = ctx["commits"]
    peak = cm.get("peak_hour", {}) or {}
    start_label = cm.get("start_date") or "2026-08-20"
    lines += ["", "## Commit Velocity (Hourly)", "",
              f"Last 24h: {cm.get('commits_24h', 0)} commits; "
              f"7d: {cm.get('commits_7d', 0)}; "
              f"14d: {cm.get('commits_14d', 0)}; "
              f"28d: {cm.get('commits_28d', 0)}; "
              f"56d: {cm.get('commits_56d', 0)}; "
              f"Since {start_label}: "
              f"{int(cm.get('commits_since_start', 0)):,} commits; "
              f"peak {peak.get('count', 0)}/hr at {peak.get('hour', 'n/a')}.",
              ""]
    lines += ["", "## Tracks (Engine % | Prod ghc and Corpus %)", "",
              "| Track | Status | Engine | Prod | Evidence | Blocker |",
              "| --- | --- | ---: | ---: | --- | --- |"]
    for t in sorted(ctx["tracks"], key=_track_display_key):
        lines.append(
            f"| {t['title']} | {t['status']} | {float(t['engine_pct']):.0f}% | "
            f"{float(t['prod_pct']):.0f}% | {t['evidence']} | {t['blocker']} |")
    b = ctx["breakdown"]
    cap = ctx.get("capacity") or capacity_summary(ctx["tracks"])
    cc = cap["class_counts"]
    lines += ["",
              f"Work-breakdown audit: {b['in_flight']} IN_FLIGHT, "
              f"{b['ready_parallel']} READY_PARALLEL, {b['dep_gated']} DEP_GATED "
              f"across {b['incomplete_tracks']} incomplete tracks.",
              "",
              f"Capacity and priority: P0 unblockers: {cap['p0_unblockers']} "
              f"slices ({cap['p0_in_flight']} IN_FLIGHT, {cap['p0_ready']} "
              f"READY_PARALLEL); class L {cc['L']}, M {cc['M']}, H {cc['H']}, "
              f"X {cc['X']}; ~{cap['est_min_total']} min total "
              "(H/X serialized on build lock).",
              ""]
    for t in ctx["tracks"]:
        if t.get("status") == "DONE":
            continue
        rc_bits = []
        for m in t.get("missing_to_100", []) or []:
            if isinstance(m, dict) and m.get("resource_class"):
                est = m.get("est_min")
                rc_bits.append(
                    f"{m['resource_class']}"
                    + (f" {est}m" if isinstance(est, int) else ""))
        lines.append(
            f"- {t['id']}: {t.get('priority', 'n/a')} - {len(rc_bits)} "
            f"slices [{', '.join(rc_bits) if rc_bits else 'complete'}]")
    open_items = ctx.get("todo", {}).get("open_items", []) or []
    lines += ["",
              "## Open & Distant TODOs (UNSTARTED)",
              "",
              f"{len(open_items)} unchecked items in TODO.md, "
              "tracked as UNSTARTED.",
              ""]
    grouped_md: dict[str, list[str]] = {}
    for item in open_items:
        grouped_md.setdefault(
            str(item.get("section", "General") or "General"),
            []).append(str(item.get("title", "")))
    for sec, titles in grouped_md.items():
        lines.append(f"- {sec}:")
        for title in titles:
            lines.append(f"  - [UNSTARTED] {title}")
    lines.append("")
    lines += ["",
              "## Recent master Landings",
              ""]
    for cmt in ctx["commits"]["recent"][:36]:
        lines.append(f"- `{cmt['sha']}` {cmt['when']} [{cmt['domain']}] "
                     f"{cmt['subject']}")
    lines += ["", "## Dependency Graph", ""]
    lines.append("Track `depends_on` DAG with live WORKING NOW highlighting.")
    lines.append("")
    lines.append(render_dep_mermaid(ctx))
    lines.append("")
    g = ctx.get("gantt") or compute_gantt_schedule(ctx["tracks"])
    lines += ["", "## Estimated Timeline (Gantt)", "",
              f"Est. makespan: {g['makespan_min'] / 60:.1f}h "
              f"(done ~{g['projected_done_utc']}); total work: "
              f"{g['total_work_min'] / 60:.1f}h; effective parallelism: "
              f"{g['parallelism_factor']:.1f}x; model: "
              f"{g['slots']['local_lm']} Local L/M, "
              f"{g['slots']['local_h']} Build Lock, "
              f"{g['slots']['remote_x']} Remote -j8.",
              ""]
    calib = ctx.get("calibration") or {}
    if calib.get("samples") and calib.get("median_ratio"):
        median = float(calib["median_ratio"])
        cal_eta_h = g["makespan_min"] * median / 60.0
        p50 = calib.get("p50_ratio", median)
        p80 = calib.get("p80_ratio", median)
        try:
            p50f = float(p50)  # type: ignore[arg-type]
            p80f = float(p80)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            p50f, p80f = median, median
        if not math.isfinite(p50f) or p50f <= 0:
            p50f, p80f = median, median
        if not math.isfinite(p80f) or p80f <= 0:
            p80f = p50f
        p80_eta_h = g["makespan_min"] * (p80f / p50f) / 60.0
        lines.append(
            f"Estimate calibration: {median:.2f}x median actual/est over "
            f"{int(calib['samples'])} samples "
            f"(MAE {float(calib['mae_min']):.1f}m); calibrated ETA "
            f"~{cal_eta_h:.1f}h; P50 (nominal) ETA "
            f"~{g['makespan_min'] / 60.0:.1f}h / P80 (conservative) ETA "
            f"~{p80_eta_h:.1f}h (80th-pct ratio {p80f:.2f}x).")
    else:
        lines.append("Estimate calibration: no completed samples yet.")
    lines.append("")
    for it in g["items"]:
        crit = " [critical]" if it["is_critical"] else ""
        lines.append(
            f"- {it['track_id']}/{it['id']}: {it['window']} on {it['lane']} "
            f"[{it['priority'] or 'n/a'} {it['resource_class']} "
            f"{_gantt_dur_label(it)}]{crit}")
    lines.append("")
    lines += ["## Recent master Landings", ""]
    for cmt in ctx["commits"]["recent"][:36]:
        lines.append(f"- `{cmt['sha']}` {cmt['when']} [{cmt['domain']}] "
                     f"{cmt['subject']}")
    lines += ["", "## Remote Hosts", ""]
    for hst in ctx["remotes"]["hosts"]:
        lines.append(f"- {hst['host']}: {hst['state']}"
                     + (f" - {hst['detail']}" if hst.get("detail") else ""))
    queue = ctx.get("queue") if isinstance(ctx, dict) else None
    if isinstance(queue, dict):
        counts = queue.get("counts", {})
        lines += ["", "## Remote Build Queue", ""]
        lines.append(
            f"Running {counts.get('running', 0)}, "
            f"queued {counts.get('queued', 0)}, "
            f"done {counts.get('done', 0)}, "
            f"failed {counts.get('failed', 0)}, "
            f"cancelled {counts.get('cancelled', 0)}.")
        for row in (list(queue.get("running", []) or [])
                    + list(queue.get("queued", []) or [])):
            if isinstance(row, dict):
                lines.append(
                    f"- {row.get('id')}: [{row.get('priority')}] "
                    f"{row.get('label')} on {row.get('host')}: "
                    f"{row.get('status')}")
        lines.append("")
    lines.append("")
    return "\n".join(lines)


def render_snapshot(ctx: dict) -> dict:
    live = live_working_map(ctx)
    return {
        "schema_version": SCHEMA_VERSION,
        "generated_utc": ctx["generated_utc"],
        "capacity": ctx.get("capacity") or capacity_summary(ctx["tracks"]),
        "calibration": ctx.get("calibration")
        or collect_estimate_calibration(REPO),
        "gantt": ctx.get("gantt") or compute_gantt_schedule(ctx["tracks"]),
        "dep_graph": {
            "layers": dict(sorted(dep_layers(ctx["tracks"]).items())),
            "working_now": dict(sorted(
                ((k, list(v)) for k, v in live.items()))),
            "working_ids": sorted(dep_working_ids(ctx["tracks"], live)),
        },
        "head": ctx["commits"]["head"],
        "branch": ctx["commits"]["branch"],
        "perf": ctx["perf"],
        "pixel": {k: v for k, v in ctx["pixel"].items()},
        "islands": ctx["islands"],
        "consolidation": ctx.get("consolidation", ctx["islands"]),
        "pixel_series": ctx.get("pixel_series", {}),
        "flag_series": ctx.get("flag_series", {}),
        "todo_series": ctx.get("todo_series", {}),
        "ecosystem": ctx.get("ecosystem", {}),
        "todo": ctx["todo"],
        "flags": ctx["flags"],
        "commits_24h": ctx["commits"]["commits_24h"],
        "commits_72h": ctx["commits"].get("commits_72h", 0),
        "commits_7d": ctx["commits"].get("commits_7d", 0),
        "commits_14d": ctx["commits"].get("commits_14d", 0),
        "commits_28d": ctx["commits"].get("commits_28d", 0),
        "commits_56d": ctx["commits"].get("commits_56d", 0),
        "commits_90d": ctx["commits"].get("commits_90d", 0),
        "commits_since_start": ctx["commits"].get("commits_since_start", 0),
        "days_since_start": ctx["commits"].get("days_since_start", 0),
        "start_date": ctx["commits"].get("start_date", "2026-08-20"),
        "peak_hour": ctx["commits"].get("peak_hour", {"hour": "", "count": 0}),
        "hourly_14d": ctx["commits"].get("hourly_14d", {}),
        "hourly_56d": ctx["commits"].get(
            "hourly_56d", ctx["commits"].get("hourly_14d", {})),
        "hourly_90d": ctx["commits"].get(
            "hourly_90d", ctx["commits"].get("hourly_14d", {})),
        "daily_all": ctx["commits"].get("daily_all", []),
        "daily_56d": ctx["commits"].get("daily_56d", []),
        "daily_90d": ctx["commits"].get("daily_90d", []),
        "hours_72h": ctx["commits"].get("hours_72h", []),
        "recent_commits": ctx["commits"]["recent"],
        "worktrees": ctx["worktrees"],
        "remotes": ctx["remotes"],
        "remote_fleet_linux9": ctx.get("remote_fleet_linux9") or {},
        "queue": ctx.get("queue") or {},
        "breakdown": ctx["breakdown"],
        "tracks": ctx["tracks"],
        "ground_truth_audit": ctx.get("ground_truth_audit") or {},
    }


# Note [TODO/TRACKS-SYNC gate (Lane 96)]: ``TODO.md`` carries a
# mechanically synced mirror of ``project-tracks.json`` between
# ``<!-- BEGIN:TRACKS-SYNC -->`` / ``<!-- END:TRACKS-SYNC -->`` (See
# scripts/sync_todo_tracks.py and docs/operations/WORK-TAXONOMY.md).
# The default ``--check`` stays a pure dashboard probe; the opt-in
# ``--check-todo-sync`` flag additionally verifies the mirror is fresh.
# Both paths are read-only file reads, so the gate stays fast.
def check_todo_sync(repo: Path,
                    tracks_rel: Path = TRACKS_REL,
                    todo_rel: Path = TODO_REL) -> list[str]:
    """Verify the ``TODO.md`` TRACKS-SYNC mirror; [] means in sync."""
    try:
        from scripts.sync_todo_tracks import check_todo as _check_todo
    except ImportError:
        try:
            from sync_todo_tracks import check_todo as _check_todo
        except ImportError as exc:
            return [f"todo-sync: cannot import sync_todo_tracks: {exc}"]
    tracks = tracks_rel if tracks_rel.is_absolute() else repo / tracks_rel
    todo = todo_rel if todo_rel.is_absolute() else repo / todo_rel
    try:
        return list(_check_todo(tracks, todo))
    except Exception as exc:  # fail closed: a crashing check is a problem
        return [f"todo-sync: check crashed: {exc}"]


def check_outputs(html_text: str, md_text: str, snapshot: dict) -> list[str]:
    problems = []
    for name, text in (("HTML", html_text), ("Markdown", md_text),
                       ("JSON", json.dumps(snapshot, sort_keys=True))):
        if _EMOJI_RE.search(text):
            problems.append(f"{name}: emoji/pictograph character detected")
    if _EXTERNAL_TAG_RE.search(html_text):
        problems.append("HTML: external <link>/<script> URL detected")
    if "backdrop-filter" in html_text:
        problems.append("HTML: backdrop-filter is banned")
    for token in ("linear-gradient", "radial-gradient", "conic-gradient"):
        if token in html_text:
            problems.append(f"HTML: {token} gradient is banned")
    return problems


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Render project dashboard")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--tracks-json", default=str(TRACKS_REL))
    ap.add_argument("--out-html", default=str(HTML_REL))
    ap.add_argument("--out-md", default=str(MD_REL))
    ap.add_argument("--out-json", default=str(JSON_REL))
    ap.add_argument("--live-remotes-json", default=str(REMOTES_REL))
    ap.add_argument("--probe-remotes", action="store_true")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--check-todo-sync", action="store_true",
                    help="also verify the TODO.md TRACKS-SYNC mirror")
    ap.add_argument("--audit-breakdown", action="store_true")
    args = ap.parse_args(argv)

    repo = Path(args.repo_root).resolve()
    ctx = build_context(repo, probe=args.probe_remotes,
                        tracks_rel=Path(args.tracks_json),
                        remotes_rel=Path(args.live_remotes_json))

    problems = validate_tracks(ctx["tracks"])
    if args.audit_breakdown:
        problems += breakdown_audit(ctx["tracks"])
    html_text = render_html(ctx)
    md_text = render_md(ctx)
    snapshot = render_snapshot(ctx)
    problems += check_outputs(html_text, md_text, snapshot)
    # See Note [Dashboard JS lint gate]: inline JS syntax errors fail
    # --check immediately (and block artifact writes the same way).
    problems += check_inline_js(html_text)
    if args.check_todo_sync:
        problems += check_todo_sync(repo, Path(args.tracks_json))
    # Determinism: identical context must render byte-identical artifacts.
    if render_html(ctx) != html_text or render_md(ctx) != md_text:
        problems.append("render is not deterministic")

    if args.check:
        if problems:
            print("project-dashboard --check FAILED:")
            for prob in problems:
                print(f"- {prob}")
            return 1
        print("project-dashboard --check OK "
              f"({len(ctx['tracks'])} tracks, "
              f"{ctx['commits']['commits_24h']} commits/24h)")
        return 0
    if problems:
        print("project-dashboard FAILED:")
        for prob in problems:
            print(f"- {prob}")
        return 1
    (repo / args.out_html).write_text(html_text, encoding="utf-8")
    (repo / args.out_md).write_text(md_text, encoding="utf-8")
    (repo / args.out_json).write_text(
        json.dumps(snapshot, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"wrote {args.out_html}, {args.out_md}, {args.out_json}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
