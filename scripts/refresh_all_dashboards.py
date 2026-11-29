#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Single unified refresh driver for all 6 cockpit dashboards (Lane 59).

Derivative architecture (single source of truth): every cockpit page is
mechanically regenerated from de-duplicated ground-truth data — never edited
by hand — in one clean dependency order, then audited by the fail-closed
``scripts/check_all_dashboards.py`` gate:

1. ``estimation`` — ``render_estimation_dashboard.py`` (from
   ``estimate-calibration.json``)
2. ``flagship`` — ``render_flagship_dashboard.py`` (from
   ``flagship-apps-status.json``)
3. ``stackage`` — ``render_stackage_dashboard.py`` (from
   ``stackage-matrix-runs.json``)
4. ``perf`` — ``perf_dashboard.py --render`` (from ``perf-history.json``)
5. ``testsuite-pixel`` — ``testsuite_pixel_matrix.py render-html`` (from
   ``testsuite-pixel-normal.json`` + ``docs/testing/testsuite-catalog.json``)
6. ``remediation-backlog`` — ``generate_remediation_backlog.py`` (from the
   pixel store + perf history; feeds the project cockpit, not a tab)
7. ``project`` — ``render_project_dashboard.py`` (aggregates everything plus
   ``project-tracks.json``, ``TODO.md``, worktrees, remotes; auto-promotes
   UNSTARTED TODO items with live ground-truth evidence and emits the
   ``ground_truth_audit`` snapshot section)

``--check-only`` skips all renders and runs just the gate plus the summary
table (read-only). Any render or gate failure stops the driver fail-closed
with a non-zero exit; nothing downstream of a failure is trusted.

Usage::

    python3 scripts/refresh_all_dashboards.py
    python3 scripts/refresh_all_dashboards.py --probe-remotes
    python3 scripts/refresh_all_dashboards.py --check-only
    python3 scripts/refresh_all_dashboards.py --strict-freshness
"""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

# (step name, argv relative to the repo root). Only stdlib subprocess calls.
STEPS: tuple[tuple[str, list[str]], ...] = (
    ("estimation",
     ["scripts/render_estimation_dashboard.py"]),
    ("flagship",
     ["scripts/render_flagship_dashboard.py"]),
    ("stackage",
     ["scripts/render_stackage_dashboard.py"]),
    ("perf",
     ["scripts/perf_dashboard.py", "--render"]),
    ("testsuite-pixel",
     ["scripts/testsuite_pixel_matrix.py", "render-html",
      "--catalog", "docs/testing/testsuite-catalog.json",
      "--runs", "docs/reports/testsuite-pixel-normal.json",
      "--out", "docs/reports/testsuite-pixel-normal.html"]),
    ("remediation-backlog",
     ["scripts/generate_remediation_backlog.py"]),
    ("ghc-ng-guide",
     ["scripts/render_ghc_ng_docs.py"]),
    ("project",
     ["scripts/render_project_dashboard.py"]),
)

# (page, html file, json snapshot, metric description) for the summary table.
SUMMARY_PAGES: tuple[tuple[str, str, str, str], ...] = (
    ("project", "project-dashboard.html", "project-dashboard.json",
     "tracks"),
    ("perf", "perf-dashboard.html", "project-dashboard.json", "perf"),
    ("testsuite", "testsuite-pixel-normal.html",
     "testsuite-pixel-normal.json", "runs"),
    ("estimation", "estimation-dashboard.html",
     "estimation-dashboard.json", "rows"),
    ("flagship", "flagship-dashboard.html",
     "flagship-dashboard.json", "apps"),
    ("stackage", "stackage-dashboard.html",
     "stackage-dashboard.json", "packages"),
)


def _run_step(repo: Path, argv: list[str]) -> tuple[int, str]:
    try:
        proc = subprocess.run(
            [sys.executable, *argv], cwd=str(repo),
            capture_output=True, text=True, timeout=1200)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return 1, f"driver: {' '.join(argv)}: failed to run: {exc}"
    tail = (proc.stdout + proc.stderr).strip().splitlines()
    tail = tail[-3:] if tail else []
    return proc.returncode, "\n".join(tail)


def _human_size(nbytes: int) -> str:
    if nbytes >= 1 << 20:
        return f"{nbytes / (1 << 20):.1f} MiB"
    if nbytes >= 1 << 10:
        return f"{nbytes / (1 << 10):.1f} KiB"
    return f"{nbytes} B"


def _metric(repo: Path, json_name: str, kind: str) -> str:
    try:
        snapshot = json.loads(
            (repo / "docs" / "reports" / json_name).read_text(
                encoding="utf-8"))
    except (OSError, ValueError):
        return "unreadable"
    if kind == "tracks":
        return f"{len(snapshot.get('tracks', []))} tracks"
    if kind == "perf":
        perf = snapshot.get("perf", {})
        warm = perf.get("warm_geomean")
        cells = perf.get("paired_cells", "?")
        return f"{warm:.2f}x warm {cells}/{cells}" if warm else "no snapshot"
    if kind == "runs":
        return f"{len(snapshot.get('runs', []))} runs"
    if kind == "rows":
        rows = snapshot.get("rows", snapshot.get("ledger", []))
        return f"{len(rows)} rows"
    if kind == "apps":
        return f"{len(snapshot.get('apps', []))} apps"
    if kind == "packages":
        return f"{len(snapshot.get('packages', []))} pkgs"
    return "?"


def print_summary(repo: Path, gate_errors: list[str]) -> None:
    print("page | size | key metric | status")
    for page, html_name, json_name, kind in SUMMARY_PAGES:
        html_path = repo / "docs" / "reports" / html_name
        try:
            size = _human_size(html_path.stat().st_size)
        except OSError:
            size = "missing"
        metric = _metric(repo, json_name, kind)
        bad = any(html_name in err or json_name in err
                  for err in gate_errors)
        status = "FAIL" if bad or size == "missing" else "OK"
        print(f"{page} | {size} | {metric} | {status}")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Unified refresh driver for all 6 cockpit dashboards.")
    parser.add_argument("--repo-root", default=".")
    parser.add_argument("--probe-remotes", action="store_true",
                        help="forward --probe-remotes to the project render")
    parser.add_argument("--check-only", action="store_true",
                        help="skip renders; run the gate + summary only")
    parser.add_argument("--strict-freshness", action="store_true",
                        help="forward to the gate: freshness advisories "
                             "become errors")
    args = parser.parse_args(argv)
    repo = Path(args.repo_root).resolve()

    if not args.check_only:
        for name, step in STEPS:
            argv_step = list(step)
            if name == "project" and args.probe_remotes:
                argv_step.append("--probe-remotes")
            print(f"refresh: [{name}] {' '.join(argv_step)}")
            code, tail = _run_step(repo, argv_step)
            if tail:
                print(tail)
            if code != 0:
                print(f"refresh FAILED at step {name} "
                      f"(exit {code}); stopping fail-closed")
                return 1

    gate_argv = [sys.executable, "scripts/check_all_dashboards.py",
                 "--repo-root", str(repo)]
    if args.strict_freshness:
        gate_argv.append("--strict-freshness")
    try:
        gate = subprocess.run(gate_argv, cwd=str(repo), capture_output=True,
                              text=True, timeout=300)
    except (OSError, subprocess.TimeoutExpired) as exc:
        print(f"refresh FAILED: gate did not run: {exc}")
        return 1
    print(gate.stdout.strip())
    if gate.stderr.strip():
        print(gate.stderr.strip(), file=sys.stderr)
    gate_errors = [line for line in gate.stdout.splitlines()
                   if line.startswith("- ")]
    print_summary(repo, gate_errors)
    if gate.returncode != 0:
        print("refresh FAILED: gate reports errors; dashboards untrusted")
        return 1
    print("refresh OK: all 6 dashboards + remediation backlog current")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
