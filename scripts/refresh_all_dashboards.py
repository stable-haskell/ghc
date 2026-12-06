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
7. ``ghc-ng-guide`` — ``render_ghc_ng_docs.py`` (from
   ``docs/architecture/ghc-ng-manual/`` + live registries)
8. ``project`` — ``render_project_dashboard.py`` (aggregates everything plus
   ``project-tracks.json``, ``TODO.md``, worktrees, remotes; auto-promotes
   UNSTARTED TODO items with live ground-truth evidence and emits the
   ``ground_truth_audit`` snapshot section)

``--check-only`` skips all renders and runs just the gate plus the summary
table (read-only). Any render or gate failure stops the driver fail-closed
with a non-zero exit; nothing downstream of a failure is trusted.

Lane 90 incremental refresh: each render step declares its inputs and
outputs in ``DASHBOARD_DEPS``. A lightweight fingerprint cache (mtime +
size of every input) lives at
``/tmp/jvm-ghc-events/dashboard-refresh-cache.json`` (overrideable via
``--cache-file`` for tests; never committed to Git). A step whose input
fingerprint matches the cache and whose outputs all exist on disk is
skipped with ``refresh: [<name>] up-to-date (skipped)``. All dirty
independent steps run in parallel via ``ThreadPoolExecutor``; ``project``
runs last because it aggregates the sibling dashboards. ``--force``
rebuilds everything unconditionally; ``--probe-remotes`` likewise forces
a full rebuild (remote state is an uncacheable input).

Usage::

    python3 scripts/refresh_all_dashboards.py
    python3 scripts/refresh_all_dashboards.py --probe-remotes
    python3 scripts/refresh_all_dashboards.py --check-only
    python3 scripts/refresh_all_dashboards.py --strict-freshness
    python3 scripts/refresh_all_dashboards.py --force --jobs 8
"""

from __future__ import annotations

import argparse
import concurrent.futures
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

# Note [Dashboard dependency map]: every render step declares the exact
# ground-truth inputs it reads plus the renderer/chrome/variant helpers it
# executes, and the HTML/JSON artifacts it must leave on disk. A step is
# skipped only when its input fingerprint matches the cache AND every
# listed output exists. A trailing "/**" input expands to all files under
# that directory. Missing inputs fingerprint as absent, so a file that
# appears later still dirties the step.
DASHBOARD_DEPS: dict[str, dict[str, list[str]]] = {
    "estimation": {
        "inputs": [
            "scripts/render_estimation_dashboard.py",
            "scripts/dashboard_chrome.py",
            "docs/reports/estimate-calibration.json",
            "docs/reports/estimation-calibration.json",
        ],
        "outputs": [
            "docs/reports/estimation-dashboard.html",
            "docs/reports/estimation-dashboard.json",
        ],
    },
    "flagship": {
        "inputs": [
            "scripts/render_flagship_dashboard.py",
            "scripts/dashboard_chrome.py",
            "scripts/compiler_variants.py",
            "docs/reports/flagship-apps-status.json",
        ],
        "outputs": [
            "docs/reports/flagship-dashboard.html",
            "docs/reports/flagship-dashboard.json",
        ],
    },
    "stackage": {
        "inputs": [
            "scripts/render_stackage_dashboard.py",
            "scripts/dashboard_chrome.py",
            "scripts/compiler_variants.py",
            "docs/reports/stackage-matrix-runs.json",
            "docs/reports/stackage-914-conformance.json",
        ],
        "outputs": [
            "docs/reports/stackage-dashboard.html",
            "docs/reports/stackage-dashboard.json",
        ],
    },
    "perf": {
        "inputs": [
            "scripts/perf_dashboard.py",
            "scripts/dashboard_chrome.py",
            "docs/reports/perf-history.json",
        ],
        "outputs": [
            "docs/reports/perf-dashboard.html",
        ],
    },
    "testsuite-pixel": {
        "inputs": [
            "scripts/testsuite_pixel_matrix.py",
            "scripts/dashboard_chrome.py",
            "scripts/compiler_variants.py",
            "docs/testing/testsuite-catalog.json",
            "docs/reports/testsuite-pixel-normal.json",
        ],
        "outputs": [
            "docs/reports/testsuite-pixel-normal.html",
        ],
    },
    "remediation-backlog": {
        "inputs": [
            "scripts/generate_remediation_backlog.py",
            "docs/reports/testsuite-pixel-normal.json",
            "docs/reports/perf-history.json",
        ],
        "outputs": [
            "docs/reports/remediation-backlog.json",
            "docs/reports/REMEDIATION-BACKLOG.md",
        ],
    },
    "ghc-ng-guide": {
        "inputs": [
            "scripts/render_ghc_ng_docs.py",
            "scripts/dashboard_chrome.py",
            "scripts/compiler_variants.py",
            "docs/architecture/ghc-ng-manual/**",
        ],
        "outputs": [
            "docs/reports/ghc-ng-architecture.html",
            "docs/architecture/GHC-NG-TECHNICAL-MANUAL.md",
        ],
    },
    "project": {
        "inputs": [
            "scripts/render_project_dashboard.py",
            "scripts/dashboard_chrome.py",
            "TODO.md",
            "BUILDQUEUE.md",
            "docs/reports/project-tracks.json",
            "docs/reports/estimate-calibration.json",
            "docs/reports/flag-sprawl-registry.json",
            "docs/reports/perf-history.json",
            "docs/reports/testsuite-pixel-normal.json",
        ],
        "outputs": [
            "docs/reports/project-dashboard.html",
            "docs/reports/project-dashboard.json",
        ],
    },
}

# Note [Project aggregates siblings]: the project cockpit embeds the
# sibling dashboards' outputs, so every sibling output is also a project
# input. A rebuilt sibling therefore dirties ``project`` through the
# fingerprint alone; the driver additionally forces ``project`` whenever
# any sibling was rebuilt this run.
_PROJECT_SIBLING_OUTPUTS: list[str] = sorted(
    {out for name, deps in DASHBOARD_DEPS.items()
     if name != "project" for out in deps["outputs"]})
DASHBOARD_DEPS["project"]["inputs"] = (
    DASHBOARD_DEPS["project"]["inputs"] + _PROJECT_SIBLING_OUTPUTS)

# Independent steps: everything except the aggregating ``project`` step,
# which always runs last. Kept in STEPS order for stable output.
INDEPENDENT_STEPS: tuple[str, ...] = tuple(
    name for name, _ in STEPS if name != "project")

DEFAULT_CACHE_FILE = Path("/tmp/jvm-ghc-events/dashboard-refresh-cache.json")
CACHE_VERSION = 1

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


# Note [B3 cached tree expansion]: several ``/**`` inputs can share one
# base directory, and every dirty check re-expands every pattern. One
# per-call walk cache keeps the single ``sorted`` order per base while
# the filesystem is walked at most once per base per call.
def _expand_inputs(repo: Path, patterns: list[str]) -> list[str]:
    """Expand ``DASHBOARD_DEPS`` inputs; trailing ``/**`` means a dir tree."""
    tree_cache: dict[str, list[str]] = {}
    expanded: list[str] = []
    for pattern in patterns:
        if pattern.endswith("/**"):
            base = repo / pattern[:-3]
            base_key = base.as_posix()
            if base_key not in tree_cache:
                found: list[str] = []
                if base.is_dir():
                    for path in sorted(base.rglob("*")):
                        if path.is_file():
                            found.append(path.relative_to(repo).as_posix())
                tree_cache[base_key] = found
            expanded.extend(tree_cache[base_key])
        else:
            expanded.append(pattern)
    return expanded


def _fingerprint_path(path: Path) -> list[int] | None:
    """mtime_ns + size of one file; absent/unstatable files stay ``None``."""
    try:
        stat = path.stat()
    except OSError:
        return None
    return [stat.st_mtime_ns, stat.st_size]


def _step_fingerprint(repo: Path, name: str) -> dict[str, dict[str, object]]:
    """Current fingerprint of a step's inputs (glob-expanded)."""
    inputs = _expand_inputs(repo, DASHBOARD_DEPS[name]["inputs"])
    return {"inputs": {rel: _fingerprint_path(repo / rel) for rel in inputs}}


def _load_cache(cache_file: Path) -> dict:
    """Load the fingerprint cache; corrupt/missing degrades to {} (rebuild)."""
    try:
        raw = cache_file.read_text(encoding="utf-8")
    except OSError:
        return {}
    try:
        data = json.loads(raw)
    except ValueError:
        return {}
    if not isinstance(data, dict) or data.get("version") != CACHE_VERSION:
        return {}
    steps = data.get("steps")
    return steps if isinstance(steps, dict) else {}


def _save_cache(cache_file: Path, steps: dict) -> None:
    """Persist fingerprints atomically; a cache failure never fails refresh."""
    try:
        cache_file.parent.mkdir(parents=True, exist_ok=True)
        tmp = cache_file.with_suffix(cache_file.suffix + ".tmp")
        tmp.write_text(json.dumps(
            {"version": CACHE_VERSION, "steps": steps},
            indent=2, sort_keys=True) + "\n", encoding="utf-8")
        tmp.replace(cache_file)
    except OSError as exc:
        print(f"refresh: warning: cannot write cache {cache_file}: {exc}")


def _is_step_dirty(repo: Path, name: str, cached_steps: dict) -> bool:
    """A step is dirty when its inputs moved or any output is missing."""
    cached = cached_steps.get(name)
    if not isinstance(cached, dict):
        return True
    current = _step_fingerprint(repo, name)
    if current != {"inputs": cached.get("inputs", {})}:
        return True
    for rel in DASHBOARD_DEPS[name]["outputs"]:
        if not (repo / rel).is_file():
            return True
    return False


def _run_gate(repo: Path,
              strict_freshness: bool) -> tuple[int, str, str, list[str]]:
    """Run the fail-closed gate; return (code, stdout, stderr, error lines)."""
    gate_argv = [sys.executable, "scripts/check_all_dashboards.py",
                 "--repo-root", str(repo)]
    if strict_freshness:
        gate_argv.append("--strict-freshness")
    try:
        gate = subprocess.run(gate_argv, cwd=str(repo), capture_output=True,
                              text=True, timeout=300)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return 1, "", f"refresh FAILED: gate did not run: {exc}", []
    gate_errors = [line for line in gate.stdout.splitlines()
                   if line.startswith("- ")]
    return gate.returncode, gate.stdout, gate.stderr, gate_errors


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


def _gate_and_summary(repo: Path, strict_freshness: bool) -> int:
    code, stdout, stderr, gate_errors = _run_gate(repo, strict_freshness)
    if stdout.strip():
        print(stdout.strip())
    if stderr.strip():
        print(stderr.strip(), file=sys.stderr)
    if code != 0 and not stdout.strip() and not stderr.strip():
        print("refresh FAILED: gate reports errors; dashboards untrusted")
        return 1
    print_summary(repo, gate_errors)
    if code != 0:
        print("refresh FAILED: gate reports errors; dashboards untrusted")
        return 1
    print("refresh OK: all 6 dashboards + remediation backlog current")
    return 0


def _run_parallel(repo: Path, jobs: int,
                  plan: list[tuple[str, list[str]]]
                  ) -> dict[str, tuple[int, str]]:
    """Run dirty independent steps concurrently; map name -> (code, tail)."""
    results: dict[str, tuple[int, str]] = {}
    if not plan:
        return results
    with concurrent.futures.ThreadPoolExecutor(
            max_workers=max(1, jobs)) as pool:
        future_to_name = {
            pool.submit(_run_step, repo, argv): name for name, argv in plan}
        for future in concurrent.futures.as_completed(future_to_name):
            name = future_to_name[future]
            try:
                results[name] = future.result()
            except Exception as exc:  # fail closed: a crashed worker is red
                results[name] = (1, f"driver: [{name}]: worker crashed: {exc}")
    return results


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
    parser.add_argument("--force", action="store_true",
                        help="rebuild all dashboards, ignoring the cache")
    parser.add_argument("--jobs", type=int, default=4,
                        help="max concurrent independent renderers "
                             "(default 4)")
    parser.add_argument("--cache-file", default=str(DEFAULT_CACHE_FILE),
                        help="fingerprint cache path (default "
                             f"{DEFAULT_CACHE_FILE}; never committed)")
    args = parser.parse_args(argv)
    if args.jobs is not None and args.jobs < 1:
        parser.error("--jobs must be >= 1")
    repo = Path(args.repo_root).resolve()
    cache_file = Path(args.cache_file)

    if args.check_only:
        return _gate_and_summary(repo, args.strict_freshness)

    # Pre-step: incrementally ingest newly completed remote-queue / lane
    # calibration samples so ``estimate-calibration.json`` stays current
    # and automatically dirties ``estimation`` + ``project`` (Gantt) when
    # new samples land. Skipped in minimal temp-repo test fixtures where
    # the helper script is absent.
    ingest_script = repo / "scripts" / "ingest_calibration_samples.py"
    if ingest_script.is_file():
        code, tail = _run_step(repo, ["scripts/ingest_calibration_samples.py"])
        if tail:
            print(f"refresh: [calibration-ingest] {tail}")
        if code != 0:
            print(f"refresh: [calibration-ingest] warning: exit {code} "
                  "(continuing with existing estimate-calibration.json)")

    steps_by_name = {name: step for name, step in STEPS}
    # Remote state is an uncacheable input: --probe-remotes forces rebuild.
    force_all = bool(args.force or args.probe_remotes)
    cached_steps = _load_cache(cache_file)

    dirty: set[str] = set()
    if force_all:
        dirty = {name for name, _ in STEPS}
    else:
        for name, _ in STEPS:
            if name == "project":
                continue
            if _is_step_dirty(repo, name, cached_steps):
                dirty.add(name)

    plan: list[tuple[str, list[str]]] = []
    for name in INDEPENDENT_STEPS:
        if name in dirty:
            plan.append((name, list(steps_by_name[name])))
        else:
            print(f"refresh: [{name}] up-to-date (skipped)")
    for name, step_argv in plan:
        print(f"refresh: [{name}] {' '.join(step_argv)}")

    results = _run_parallel(repo, args.jobs, plan)
    # Stable STEPS-order reporting of parallel results.
    for name, _ in plan:
        code, tail = results[name]
        if tail:
            print(f"refresh: [{name}]\n{tail}")
    # Note [B3 set-backed failure membership]: ``failures`` stays a sorted
    # list for stable reporting, but the two plan scans below test
    # membership per step. A companion set keeps those tests O(1) while
    # every printed line keeps its sorted order.
    failures = sorted(name for name, _ in plan if results[name][0] != 0)
    failure_set = set(failures)
    if failures:
        for name in (n for n, _ in plan if n in failure_set):
            print(f"refresh FAILED at step {name} "
                  f"(exit {results[name][0]}); stopping fail-closed")
        # Cache only genuinely green steps; failed steps stay dirty.
        for name, _ in plan:
            if name not in failure_set:
                cached_steps[name] = _step_fingerprint(repo, name)
        _save_cache(cache_file, cached_steps)
        return 1

    # Sibling outputs changed on disk exactly when a sibling ran.
    sibling_rebuilt = bool(plan)
    for name, _ in plan:
        cached_steps[name] = _step_fingerprint(repo, name)

    project_argv = list(steps_by_name["project"])
    if args.probe_remotes:
        project_argv.append("--probe-remotes")
    project_dirty = force_all or sibling_rebuilt or _is_step_dirty(
        repo, "project", cached_steps)
    if project_dirty:
        print(f"refresh: [project] {' '.join(project_argv)}")
        code, tail = _run_step(repo, project_argv)
        if tail:
            print(tail)
        if code != 0:
            print(f"refresh FAILED at step project (exit {code}); "
                  f"stopping fail-closed")
            _save_cache(cache_file, cached_steps)
            return 1
        cached_steps["project"] = _step_fingerprint(repo, "project")
    else:
        print("refresh: [project] up-to-date (skipped)")
    _save_cache(cache_file, cached_steps)

    return _gate_and_summary(repo, args.strict_freshness)


if __name__ == "__main__":
    raise SystemExit(main())
