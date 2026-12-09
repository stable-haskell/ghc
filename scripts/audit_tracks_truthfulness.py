#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Skeptical ``project-tracks.json`` truthfulness audit (INV-TEST-005).

Reads ``docs/reports/project-tracks.json`` and cross-checks every track
claim against live verification/artifact receipts -- never the other way
round. The audit distinguishes probe-only/scaffold state from end-to-end
shipped state for the five sensitive areas (Flagships, Release, Stackage,
Pixel, Goal 0037) so a ``DONE``/``100/100`` label earned by probes alone
can never silently pose as a shipped product.

Severity contract (``--check`` fails closed only on ``HIGH``):

* ``HIGH`` -- self-contradictory record: ``DONE`` below 100%, ``DONE``
  with non-empty ``missing_to_100``, ``DONE`` depending on a less-than-
  half-done track, or a ``DONE`` track still referenced by an unchecked
  ``TODO.md`` box.
* ``MEDIUM`` -- scope advisories needing a human verdict: raw 100/100
  that is not ``DONE`` (live ``enrich_tracks`` recomputes pcts, so the
  real verdict belongs to ``check_all_dashboards``), probe-scoped
  ``DONE`` tracks whose end-to-end counterpart is still open, ``DONE``
  tracks depending on still-open tracks, weak evidence, missing receipts.
* ``LOW``/``INFO`` -- stale receipts and shipped-state summaries.

This tool NEVER modifies ``project-tracks.json``. It only prints findings
to stdout (default), exits non-zero on ``HIGH`` findings under
``--check``, and writes a machine-readable receipt under ``--write``::

    python3 scripts/audit_tracks_truthfulness.py
    python3 scripts/audit_tracks_truthfulness.py --check
    python3 scripts/audit_tracks_truthfulness.py --write
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
import time
from dataclasses import asdict, dataclass
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
DEFAULT_TRACKS = REPO / "docs" / "reports" / "project-tracks.json"
DEFAULT_RECEIPT = REPO / "docs" / "reports" / "project-tracks-audit.json"
DEFAULT_TODO = REPO / "TODO.md"

SCHEMA_VERSION = 1

SEVERITIES = ("HIGH", "MEDIUM", "LOW", "INFO")

# Probe-scoped DONE track -> end-to-end counterpart still expected to ship.
# flagship-probes (10/10 kernel probes + FFM admission) is DONE *as probes*;
# flagship-apps (full upstream builds + test-suites) is the shipped state.
E2E_COUNTERPARTS = {
    "flagship-probes": "flagship-apps",
}

# The five INV-TEST-005 sensitive areas, in render order.
FOCUS_TRACKS = (
    "flagship-probes",
    "flagship-apps",
    "release-distribution",
    "stackage-conformance",
    "testsuite-pixel",
    "unified-ghc-single-binary",
)

# Live receipts that back (or fail to back) track claims.
RECEIPTS = (
    "flagship-apps-status.json",
    "stackage-matrix-runs.json",
    "testsuite-pixel-normal.json",
    "perf-history.json",
    "project-dashboard.json",
)

PROBE_KEYWORDS = ("probe", "scaffold", "harness", "admission",
                  "triage", "recon", "survey")
E2E_KEYWORDS = ("end-to-end", "live", "qualification", "signoff",
                "differential acceptance", "full upstream")

_OPEN_BOX_RE = re.compile(r"^\s*-\s*\[\s\]", re.MULTILINE)
_STALE_AFTER_H = 24.0


@dataclass
class Finding:
    severity: str
    rule: str
    track: str
    message: str


def load_tracks(path: Path) -> dict:
    raw = path.read_text(encoding="utf-8")
    data = json.loads(raw)
    if data.get("schema_version") != SCHEMA_VERSION:
        raise ValueError(
            f"{path}: schema_version {data.get('schema_version')!r} != "
            f"{SCHEMA_VERSION}")
    if not isinstance(data.get("tracks"), list):
        raise ValueError(f"{path}: 'tracks' is not a list")
    return data


def _pct(track: dict) -> float:
    try:
        return min(float(track.get("engine_pct", -1)),
                   float(track.get("prod_pct", -1)))
    except (TypeError, ValueError):
        return -1.0


def _is_done(track: dict) -> bool:
    return track.get("status") == "DONE" or track.get("priority") == "DONE"


def _open_todo_boxes(todo_path: Path) -> list[str]:
    try:
        text = todo_path.read_text(encoding="utf-8")
    except OSError:
        return []
    return [line.strip()[:160] for line in text.splitlines()
            if _OPEN_BOX_RE.match(line)]


def audit_tracks(data: dict, repo_root: Path,
                 todo_path: Path | None = None) -> list[Finding]:
    """Skeptically audit tracks against live receipts; never writes."""
    findings: list[Finding] = []
    tracks = data["tracks"]
    by_id = {t.get("id"): t for t in tracks if isinstance(t, dict)}

    for track in tracks:
        if not isinstance(track, dict):
            findings.append(Finding(
                "HIGH", "malformed-track", "?",
                "track entry is not an object"))
            continue
        tid = str(track.get("id", "?"))
        done = _is_done(track)
        pct = _pct(track)

        # HIGH H1/H2: the record contradicts itself.
        if done and pct < 100:
            findings.append(Finding(
                "HIGH", "done-below-100", tid,
                f"DONE with engine/prod min {pct} < 100: close the work "
                f"or reopen the track honestly"))
        missing = track.get("missing_to_100") or []
        if done and missing:
            findings.append(Finding(
                "HIGH", "done-with-missing", tid,
                f"DONE but missing_to_100 still lists {len(missing)} "
                f"item(s) (e.g. {str(missing[0])[:80]})"))

        # HIGH/MEDIUM H3: DONE credibility of the dependency slice.
        for dep in track.get("depends_on") or []:
            dep_track = by_id.get(dep)
            if dep_track is None:
                findings.append(Finding(
                    "MEDIUM", "done-depends-unknown", tid,
                    f"DONE depends on unknown track {dep!r}"))
                continue
            if _is_done(dep_track):
                continue
            dep_pct = _pct(dep_track)
            if done and dep_pct < 50:
                findings.append(Finding(
                    "HIGH", "done-depends-open", tid,
                    f"DONE depends on {dep!r} at {dep_pct}% "
                    f"({dep_track.get('status')}); the DONE claim "
                    f"outruns its foundation"))
            else:
                findings.append(Finding(
                    "MEDIUM", "depends-still-open", tid,
                    f"depends on {dep!r} "
                    f"({dep_track.get('status')}/{dep_track.get('priority')}"
                    f" {dep_pct}%): confirm the qualified slice used"))

        # MEDIUM M1: raw 100/100 without DONE -- enrichment decides.
        if pct >= 100 and not done:
            findings.append(Finding(
                "MEDIUM", "full-100-non-done", tid,
                "raw 100/100 but not DONE: either close it or reopen "
                "honestly; live enrich_tracks recomputes pcts so the "
                "binding verdict is check_all_dashboards"))

        # MEDIUM M2: probe-scoped DONE vs open end-to-end counterpart.
        counterpart_id = E2E_COUNTERPARTS.get(tid)
        title_blob = (str(track.get("title", "")) + " "
                      + str(track.get("short_title", ""))).lower()
        probe_scoped = any(k in title_blob for k in
                           ("probe", "scaffold", "harness", "admission"))
        if done and probe_scoped and counterpart_id is not None:
            counterpart = by_id.get(counterpart_id, {})
            if not _is_done(counterpart):
                findings.append(Finding(
                    "MEDIUM", "probe-scope-done", tid,
                    f"DONE is probe/admission-scoped "
                    f"({str(track.get('short_title', ''))!r}); end-to-end "
                    f"shipped state lives in {counterpart_id!r} "
                    f"({counterpart.get('status')}/"
                    f"{counterpart.get('priority')} "
                    f"{_pct(counterpart)}%) -- do not read this DONE as "
                    f"a shipped product"))

        # MEDIUM M3: DONE with nothing to show.
        if done and not track.get("delivered"):
            findings.append(Finding(
                "MEDIUM", "done-weak-evidence", tid,
                "DONE with an empty delivered list: no verifiable scope"))
        if done and not str(track.get("evidence", "")).strip():
            findings.append(Finding(
                "MEDIUM", "done-weak-evidence", tid,
                "DONE with empty evidence: claim is unverifiable"))

    # HIGH H4: DONE track still referenced by unchecked TODO.md boxes.
    boxes = _open_todo_boxes(todo_path or DEFAULT_TODO)
    blobs = [(b.lower(), b) for b in boxes]
    for track in tracks:
        if not isinstance(track, dict) or not _is_done(track):
            continue
        tid = str(track.get("id", ""))
        keys = [k for k in
                (tid.lower(), str(track.get("short_title", "")).lower())
                if len(k) >= 6]
        for blob_lower, snippet in blobs:
            if any(k in blob_lower for k in keys):
                findings.append(Finding(
                    "HIGH", "done-todo-contradiction", tid,
                    f"DONE but unchecked TODO.md item references it: "
                    f"{snippet[:100]!r}"))
                break

    # MEDIUM/LOW: live receipts backing the claims.
    reports = repo_root / "docs" / "reports"
    for name in RECEIPTS:
        path = reports / name
        if not path.is_file():
            findings.append(Finding(
                "MEDIUM", "missing-receipt", "-",
                f"live receipt {name} absent: claims it backs are "
                f"unverifiable right now"))
            continue
        age_h = (time.time() - path.stat().st_mtime) / 3600.0
        if age_h > _STALE_AFTER_H:
            findings.append(Finding(
                "LOW", "stale-receipt", "-",
                f"{name} is {age_h:.1f}h old (> {_STALE_AFTER_H:.0f}h): "
                f"re-probe before quoting its numbers"))

    # INFO: shipped-state summaries for the sensitive areas.
    for tid in FOCUS_TRACKS:
        track = by_id.get(tid)
        if track is None:
            findings.append(Finding(
                "MEDIUM", "focus-track-absent", tid,
                "sensitive-area track missing from project-tracks.json"))
            continue
        delivered = track.get("delivered") or []
        probe_hits = sum(
            1 for d in delivered
            if any(k in str(d).lower() for k in PROBE_KEYWORDS))
        e2e_hits = sum(
            1 for d in delivered
            if any(k in str(d).lower() for k in E2E_KEYWORDS))
        findings.append(Finding(
            "INFO", "shipped-state", tid,
            f"{track.get('status')}/{track.get('priority')} "
            f"engine={track.get('engine_pct')} "
            f"prod={track.get('prod_pct')} "
            f"({probe_hits} probe-scoped vs {e2e_hits} end-to-end "
            f"delivered items)"))
    return findings


def summarize(findings: list[Finding]) -> dict:
    counts = {sev: 0 for sev in SEVERITIES}
    for f in findings:
        counts[f.severity] = counts.get(f.severity, 0) + 1
    return {"counts": counts, "high": counts.get("HIGH", 0)}


def format_report(findings: list[Finding]) -> str:
    lines = ["project-tracks truthfulness audit (INV-TEST-005):"]
    order = {sev: i for i, sev in enumerate(SEVERITIES)}
    for f in sorted(findings,
                    key=lambda x: (order.get(x.severity, 9), x.track, x.rule)):
        lines.append(f"[{f.severity}] {f.track} ({f.rule}): {f.message}")
    summary = summarize(findings)
    lines.append("summary: " + ", ".join(
        f"{sev}={summary['counts'].get(sev, 0)}" for sev in SEVERITIES))
    return "\n".join(lines)


def write_receipt(receipt_path: Path, tracks_path: Path,
                  findings: list[Finding]) -> Path:
    """Write the machine-readable audit receipt (never touches tracks)."""
    digest = hashlib.sha256(
        tracks_path.read_bytes()).hexdigest()
    receipt = {
        "tool": "audit_tracks_truthfulness.py",
        "tracks_path": str(tracks_path),
        "tracks_sha256": digest,
        "summary": summarize(findings),
        "findings": [asdict(f) for f in findings],
    }
    receipt_path.parent.mkdir(parents=True, exist_ok=True)
    receipt_path.write_text(json.dumps(receipt, indent=2) + "\n",
                            encoding="utf-8")
    return receipt_path


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Skeptical INV-TEST-005 audit of project-tracks.json. "
                    "Never modifies the tracks file.")
    parser.add_argument("--tracks", default=str(DEFAULT_TRACKS),
                        help="tracks JSON to audit")
    parser.add_argument("--repo-root", default=str(REPO),
                        help="repo root for live receipts")
    parser.add_argument("--todo", default=str(DEFAULT_TODO),
                        help="TODO.md for the DONE/unchecked-TODO cross-check")
    parser.add_argument("--check", action="store_true",
                        help="exit 1 when any HIGH finding exists")
    parser.add_argument("--write", nargs="?", const=str(DEFAULT_RECEIPT),
                        default=None, metavar="RECEIPT",
                        help="write the JSON audit receipt (default path: "
                             "docs/reports/project-tracks-audit.json)")
    args = parser.parse_args(argv)

    tracks_path = Path(args.tracks)
    try:
        data = load_tracks(tracks_path)
    except (OSError, ValueError) as exc:
        print(f"tracks-audit FAILED: {exc}", file=sys.stderr)
        return 1
    findings = audit_tracks(data, Path(args.repo_root),
                            todo_path=Path(args.todo))
    print(format_report(findings))
    if args.write is not None:
        receipt_path = write_receipt(Path(args.write), tracks_path, findings)
        print(f"tracks-audit receipt: {receipt_path}")
    if args.check:
        high = summarize(findings)["high"]
        if high:
            print(f"tracks-audit FAILED: {high} HIGH finding(s)",
                  file=sys.stderr)
            return 1
        print("tracks-audit --check: no HIGH findings")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
