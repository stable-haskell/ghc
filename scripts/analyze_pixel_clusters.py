# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pixel-matrix cluster root-cause analyzer (``testsuite-pixel-normal.json``).

Reads the longitudinal ``(commits x tests x ways x targets)`` run store built
by ``scripts/testsuite_pixel_matrix.py`` and reports, per ``(target, way)``
facet in chronological commit order:

1. **Parity deltas** against the ``stock-ghc-oracle`` baseline
   (``PASS``, ``FAIL``, ``FAIL:COMPILE``, ``FAIL:COMPILE_TIMEOUT``,
   ``BLOCKED``, ``SKIPPED`` counts plus stock-``PASS`` match/regression
   tallies and commit-over-commit deltas).
2. **Actionable clusters**: the remaining stock-``PASS`` -> JVM
   ``FAIL``/``FAIL:COMPILE`` rows of the latest run per facet, grouped by
   suite directory, runner kind (``compile``, ``compile_and_run``,
   ``multimod_compile``, ...) and status transition.  Clusters whose tests
   are all covered by ``--closed-globs`` are reported as closed, the rest
   as genuinely open.

Standard library only.  All output is deterministic: runs sort by
``(timestamp, commit, run_id)``, clusters by ``(-count, key)``, members
alphabetically, JSON with ``sort_keys=True``.

Modes: ``--json <path>`` and ``--markdown <path>`` write reports,
``--summary <path>`` writes the compact JSON summary consumed by
``run_upstream_runtests.py --cluster-report``; ``--check`` runs the
strict schema/parity gate (refuses corrupt stores, empty-outcome runs,
a missing ``stock-ghc-oracle`` baseline, or duplicate/non-deterministic
run IDs) printing a one-line-per-facet summary and writing zero files.
"""

from __future__ import annotations

import argparse
import fnmatch
import json
import sys
from datetime import datetime, timezone
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent
DEFAULT_STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

SCHEMA = 1

# Exact per-cell verdicts the run store may carry.  ``EXPECTED_BROKEN`` /
# ``UNEXPECTED_PASS`` are accepted (the store carries them) but parity
# deltas track the six operational statuses named by the pixel matrix.
ALLOWED_STATUSES = frozenset({
    "PASS", "FAIL", "FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT",
    "BLOCKED", "SKIPPED", "EXPECTED_BROKEN", "UNEXPECTED_PASS",
})
PARITY_STATUSES = ("PASS", "FAIL", "FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT",
                   "BLOCKED", "SKIPPED")
# A stock-PASS row counts as regressed when the JVM run lands here.
REGRESSED = frozenset({"FAIL", "FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT"})


class StoreError(ValueError):
    """A corrupt run store, catalog, or gate violation (fails closed)."""


class MissingBaselineError(StoreError):
    """The store is well-formed but carries no stock-oracle baseline.

    Unlike corruption, this is a missing prerequisite: cluster parity
    needs a ``stock-ghc-oracle`` run to compare against.  Callers that
    can render honestly without clusters (the standalone HTML viewer)
    catch this specifically; every other gate still fails closed.
    """


def _parse_timestamp(value, run_id):
    if not isinstance(value, str) or not value:
        raise StoreError("run %r: missing timestamp" % (run_id,))
    try:
        text = value.strip().replace("Z", "+00:00")
        dt = datetime.fromisoformat(text)
    except (ValueError, OverflowError):
        raise StoreError("run %r: bad timestamp %r" % (run_id, value))
    if dt.tzinfo is None:
        dt = dt.replace(tzinfo=timezone.utc)
    return dt


def load_store(path):
    """Load and strictly validate a pixel-normal run store.

    Raises :class:`StoreError` on corrupt JSON, schema mismatch, missing
    run fields, unknown statuses, bad timestamps, an empty run list, or
    duplicate (non-deterministic) run IDs.
    """
    try:
        raw = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise StoreError("cannot load store %s: %s" % (path, exc))
    if not isinstance(raw, dict):
        raise StoreError("store root must be an object")
    if raw.get("schema") != SCHEMA:
        raise StoreError("unsupported schema %r (want %d)"
                         % (raw.get("schema"), SCHEMA))
    runs = raw.get("runs")
    if not isinstance(runs, list) or not runs:
        raise StoreError("store has no runs")
    seen = set()
    clean = []
    for entry in runs:
        if not isinstance(entry, dict):
            raise StoreError("run entry must be an object")
        for key in ("run_id", "commit", "timestamp", "target", "way",
                    "outcomes"):
            if key not in entry:
                raise StoreError("run %r: missing key %r"
                                 % (entry.get("run_id"), key))
        run_id = entry["run_id"]
        if (not isinstance(run_id, str) or not run_id
                or not isinstance(entry["commit"], str)
                or not isinstance(entry["target"], str)
                or not entry["target"]
                or not isinstance(entry["way"], str)
                or not entry["way"]):
            raise StoreError("run %r: bad run_id/commit/target/way" % (run_id,))
        if run_id in seen:
            raise StoreError("duplicate run_id %r (non-deterministic)" % (run_id,))
        seen.add(run_id)
        outcomes = entry["outcomes"]
        if not isinstance(outcomes, dict):
            raise StoreError("run %r: outcomes must be an object" % (run_id,))
        if not outcomes:
            raise StoreError("run %r: no outcomes (empty shard)" % (run_id,))
        for tid, status in outcomes.items():
            if status not in ALLOWED_STATUSES:
                raise StoreError("run %r test %r: unknown status %r"
                                 % (run_id, tid, status))
        _parse_timestamp(entry["timestamp"], run_id)
        clean.append(entry)
    return {"schema": raw["schema"], "runs": clean}


def load_catalog(path):
    """Load a testsuite catalog; fail closed on corrupt/empty content."""
    try:
        raw = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise StoreError("cannot load catalog %s: %s" % (path, exc))
    tests = raw.get("tests") if isinstance(raw, dict) else None
    if not isinstance(tests, list) or not tests:
        raise StoreError("catalog %s has no tests" % (path,))
    by_id = {}
    for rec in tests:
        if not isinstance(rec, dict) or "id" not in rec:
            raise StoreError("catalog %s: malformed test record" % (path,))
        by_id[rec["id"]] = rec
    if not by_id:
        raise StoreError("catalog %s has no tests" % (path,))
    return by_id


def _run_sort_key(run):
    return (run.get("timestamp", ""), run.get("commit", ""),
            run.get("run_id", ""))


def pick_stock_baseline(runs):
    """Return the earliest ``stock-ghc-oracle`` run (deterministic).

    Raises :class:`MissingBaselineError` (a :class:`StoreError`) when no
    baseline run exists, so callers can tell a missing prerequisite
    apart from a corrupt store.
    """
    stock = [r for r in runs if r["target"] == "stock-ghc-oracle"]
    if not stock:
        raise MissingBaselineError("missing stock-ghc-oracle baseline")
    stock.sort(key=_run_sort_key)
    return stock[0]


def facet_series(runs):
    """Group non-stock runs by ``(target, way)`` in chronological order."""
    groups: dict = {}
    for run in runs:
        if run["target"] == "stock-ghc-oracle":
            continue
        groups.setdefault((run["target"], run["way"]), []).append(run)
    for key in groups:
        groups[key].sort(key=_run_sort_key)
    return dict(sorted(groups.items()))


def _counts(outcomes):
    tallies = {status: 0 for status in PARITY_STATUSES}
    for status in outcomes.values():
        if status in tallies:
            tallies[status] += 1
    return tallies


def compute_parity(stock_outcomes, series):
    """Per-run parity rows against the stock baseline plus prev deltas."""
    stock_pass = {tid for tid, st in stock_outcomes.items() if st == "PASS"}
    rows = []
    prev = None
    for run in series:
        outcomes = run["outcomes"]
        counts = _counts(outcomes)
        matched = sum(1 for tid in stock_pass if outcomes.get(tid) == "PASS")
        regressed = sum(1 for tid in stock_pass
                        if outcomes.get(tid) in REGRESSED)
        blocked = sum(1 for tid in stock_pass
                      if outcomes.get(tid) == "BLOCKED")
        skipped = sum(1 for tid in stock_pass
                      if outcomes.get(tid) == "SKIPPED")
        row = {
            "run_id": run["run_id"],
            "commit": run["commit"],
            "timestamp": run["timestamp"],
            "counts": counts,
            "vs_stock": {
                "stock_pass": len(stock_pass),
                "matched_pass": matched,
                "regressed_fail": regressed,
                "blocked": blocked,
                "skipped": skipped,
            },
        }
        if prev is None:
            row["delta_vs_prev"] = None
        else:
            row["delta_vs_prev"] = {
                key: row["vs_stock"][key] - prev["vs_stock"][key]
                for key in ("matched_pass", "regressed_fail",
                            "blocked", "skipped")
            }
            row["delta_vs_prev"]["pass_delta"] = (
                counts["PASS"] - prev["counts"]["PASS"])
        prev = row
        rows.append(row)
    return {"stock_pass": len(stock_pass), "runs": rows}


def _suite_top(tid):
    suite = tid.partition(":")[0]
    return suite.split("/")[0] if suite else "(unknown)"


def compute_clusters(stock_outcomes, latest, by_id, closed_globs=()):
    """Cluster latest-run stock-PASS regressions by suite/runner/transition."""
    groups: dict = {}
    for tid, status in sorted(latest["outcomes"].items()):
        if stock_outcomes.get(tid) != "PASS":
            continue
        if status not in REGRESSED:
            continue
        rec = (by_id or {}).get(tid, {})
        runner = rec.get("r", "unknown") or "unknown"
        key = (_suite_top(tid), str(runner), "PASS->" + status)
        groups.setdefault(key, []).append(tid)
    clusters = []
    for (suite_top, runner, transition), members in groups.items():
        members = sorted(members)
        closed = [t for t in members
                  if any(fnmatch.fnmatchcase(t, pat) for pat in closed_globs)]
        open_members = [t for t in members if t not in set(closed)]
        clusters.append({
            "target": latest["target"],
            "way": latest["way"],
            "run_id": latest["run_id"],
            "suite_top": suite_top,
            "runner": runner,
            "transition": transition,
            "count": len(members),
            "open_count": len(open_members),
            "closed_count": len(closed),
            "status": "closed" if open_members == [] else "open",
            "members": members,
            "open_members": open_members,
        })
    clusters.sort(key=lambda c: (-c["open_count"], -c["count"],
                                 c["suite_top"], c["runner"],
                                 c["transition"]))
    return clusters


def analyze(store_path, catalog_path=None, closed_globs=()):
    """Full deterministic analysis; returns the JSON-able report dict."""
    store = load_store(store_path)
    by_id = load_catalog(catalog_path) if catalog_path is not None else {}
    stock = pick_stock_baseline(store["runs"])
    series = facet_series(store["runs"])
    parity = []
    clusters = []
    for (target, way), runs in series.items():
        par = compute_parity(stock["outcomes"], runs)
        parity.append({"target": target, "way": way,
                       "commits": len(runs), **par})
        clusters.extend(compute_clusters(stock["outcomes"], runs[-1],
                                         by_id, closed_globs))
    clusters.sort(key=lambda c: (c["target"], c["way"], -c["open_count"],
                                 -c["count"], c["suite_top"], c["runner"],
                                 c["transition"]))
    return {
        "meta": {
            "store": str(store_path),
            "catalog": str(catalog_path) if catalog_path else None,
            "stock_run_id": stock["run_id"],
            "stock_commit": stock["commit"],
            "stock_timestamp": stock["timestamp"],
            "facets": sorted(["%s:%s" % k for k in series]),
        },
        "parity": parity,
        "clusters": clusters,
    }


def summarize(report):
    """Compact JSON-able summary of a full analysis report.

    One row per ``(target, way)`` facet (latest run vs stock plus the
    previous-commit deltas) and one compact row per cluster, in the same
    deterministic order as the full report.  This is the payload
    ``run_upstream_runtests.py --cluster-report`` writes after ingest.
    """
    facets = []
    for facet in report.get("parity", []):
        runs = facet.get("runs") or []
        last = runs[-1] if runs else None
        if last is None:
            continue
        delta = last.get("delta_vs_prev") or {}
        facets.append({
            "target": facet["target"],
            "way": facet["way"],
            "commits": facet.get("commits", len(runs)),
            "stock_pass": last["vs_stock"]["stock_pass"],
            "matched_pass": last["vs_stock"]["matched_pass"],
            "regressed_fail": last["vs_stock"]["regressed_fail"],
            "blocked": last["vs_stock"]["blocked"],
            "skipped": last["vs_stock"]["skipped"],
            "delta_pass": delta.get("pass_delta"),
            "delta_regressed": delta.get("regressed_fail"),
        })
    clusters = [{
        "target": c["target"],
        "way": c["way"],
        "suite_top": c["suite_top"],
        "runner": c["runner"],
        "transition": c["transition"],
        "open_count": c["open_count"],
        "count": c["count"],
        "status": c["status"],
    } for c in report.get("clusters", [])]
    return {
        "meta": report.get("meta", {}),
        "facets": facets,
        "open_cluster_count": sum(1 for c in clusters
                                  if c["status"] == "open"),
        "clusters": clusters,
    }


def render_markdown(report):
    """Render the report as Markdown (deterministic)."""
    out = ["# Pixel Cluster Root-Cause Analysis", ""]
    meta = report["meta"]
    out.append("Stock baseline: `%s` (%s)." % (meta["stock_run_id"],
                                               meta["stock_commit"]))
    out.append("Facets: %s." % (", ".join(meta["facets"]) or "(none)"))
    out.append("")
    for facet in report["parity"]:
        out.append("## Parity: %s / %s" % (facet["target"], facet["way"]))
        out.append("")
        out.append("| commit | timestamp | PASS | FAIL | FAIL:COMPILE | "
                   "FAIL:COMPILE_TIMEOUT | matched | regressed | "
                   "\u0394pass | \u0394regressed |")
        out.append("| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | "
                   "---: | ---: |")
        for row in facet["runs"]:
            d = row["delta_vs_prev"] or {}
            out.append("| `%s` | %s | %d | %d | %d | %d | %d | %d | %s | %s |"
                       % (row["commit"][:12], row["timestamp"],
                          row["counts"]["PASS"], row["counts"]["FAIL"],
                          row["counts"]["FAIL:COMPILE"],
                          row["counts"]["FAIL:COMPILE_TIMEOUT"],
                          row["vs_stock"]["matched_pass"],
                          row["vs_stock"]["regressed_fail"],
                          ("%+d" % d["pass_delta"])
                          if d else "\u2014",
                          ("%+d" % d["regressed_fail"]) if d else "\u2014"))
        out.append("")
    out.append("## Actionable clusters (latest run per facet)")
    out.append("")
    if not report["clusters"]:
        out.append("No open stock-PASS regressions.")
    else:
        out.append("| facet | suite | runner | transition | open/total | "
                   "status |")
        out.append("| --- | --- | --- | --- | ---: | --- |")
        for cl in report["clusters"]:
            out.append("| %s/%s | %s | %s | %s | %d/%d | %s |"
                       % (cl["target"], cl["way"], cl["suite_top"],
                          cl["runner"], cl["transition"], cl["open_count"],
                          cl["count"], cl["status"]))
    out.append("")
    return "\n".join(out)


def _resolve_catalog(args):
    if args.no_catalog:
        return None
    if args.catalog is not None:
        return Path(args.catalog)
    if DEFAULT_CATALOG.exists():
        return DEFAULT_CATALOG
    return None


def build_parser():
    """CLI parser (flags registered in ``flag-sprawl-registry.json``)."""
    ap = argparse.ArgumentParser(
        description="Analyze pixel-matrix clusters vs stock baseline.")
    ap.add_argument("--store", default=str(DEFAULT_STORE),
                    help="pixel-normal run store")
    ap.add_argument("--catalog", default=None,
                    help="testsuite catalog (default: repo catalog if present)")
    ap.add_argument("--no-catalog", action="store_true",
                    help="analyze without runner metadata")
    ap.add_argument("--closed-globs", nargs="*", default=[],
                    help="fnmatch globs for closed-triad test IDs to exclude")
    ap.add_argument("--json", default=None,
                    help="write full report JSON to <path>")
    ap.add_argument("--markdown", default=None,
                    help="write Markdown report to <path>")
    ap.add_argument("--summary", default=None,
                    help="write compact JSON summary to <path>")
    ap.add_argument("--check", action="store_true",
                    help="strict schema/parity gate; writes zero files")
    return ap


def main(argv=None):
    """CLI entry point; returns a process exit code (0 ok, 2 gate fail)."""
    args = build_parser().parse_args(argv)
    if args.check and (args.json or args.markdown or args.summary):
        print("error: --check writes zero files; "
              "drop --json/--markdown/--summary", file=sys.stderr)
        return 2
    try:
        report = analyze(args.store, _resolve_catalog(args),
                         tuple(args.closed_globs or ()))
    except StoreError as exc:
        print("pixel-clusters: error: %s" % exc, file=sys.stderr)
        return 2
    if args.check:
        for facet in report["parity"]:
            last = facet["runs"][-1]
            print("%s/%s commits=%d stock_pass=%d matched=%d regressed=%d" % (
                facet["target"], facet["way"], facet["commits"],
                last["vs_stock"]["stock_pass"], last["vs_stock"]["matched_pass"],
                last["vs_stock"]["regressed_fail"]))
        open_clusters = sum(1 for c in report["clusters"]
                            if c["status"] == "open")
        print("clusters: %d (%d open)" % (len(report["clusters"]),
                                          open_clusters))
        return 0
    if args.json:
        Path(args.json).write_text(
            json.dumps(report, indent=2, sort_keys=True) + "\n",
            encoding="utf-8")
    if args.markdown:
        Path(args.markdown).write_text(render_markdown(report),
                                       encoding="utf-8")
    if args.summary:
        Path(args.summary).write_text(
            json.dumps(summarize(report), indent=2, sort_keys=True) + "\n",
            encoding="utf-8")
    if not args.json and not args.markdown and not args.summary:
        sys.stdout.write(render_markdown(report))
    return 0


if __name__ == "__main__":
    sys.exit(main())
