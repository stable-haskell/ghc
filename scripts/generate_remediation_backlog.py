# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Closed-loop remediation backlog feeder (``P3`` idle-slot queue).

Mines real testsuite comparison data
(``docs/reports/testsuite-pixel-normal.json``) and real performance
history (``docs/reports/perf-history.json``) into a ranked backlog so
idle local ``muse`` slots are filled with high-impact bug/perf fixes
without ever preempting ``P0``/``P1``/``P2`` critical-path work.

Testsuite feed:

* **Regressions** (``P2``): tests ``PASS`` in the previous run of a JVM
  facet that became non-``PASS`` in the latest run of that facet.
* **Gap clusters** (``P3``): tests where ``stock-ghc-oracle`` is ``PASS``
  and the latest ``jvm-temurin`` (``normal`` / ``optasm`` / ``O2``) run is
  non-``PASS``, grouped by ``(testsuite_subdir, failure_status)`` and
  ranked by descending affected-test count (top 20). Tests the upstream
  suite gates off the facet way (catalog ``wl`` ``only_ways`` /
  ``omit_ways``, see Note [Way-gated parity] below) are not gaps on
  that facet: stock GHC itself cannot run them there.

Performance feed (INV-TEST-004: only canonical same-source Temurin warm
suite cells and fast NoFib ratios; the quarantined
``synthetic_kernel_archive`` hand-emitter payloads are never ingested):

* **Wave regressions** (``P2``): canonical warm-suite cells regressing by
  more than 5% versus the previous canonical wave.
* **Remaining >= 2.0x warm cells** (``P3``): ranked by descending ratio.
* **Top NoFib outliers >= 5.0x** (``P3``): top 15, descending ratio.

Standard library only. Output is deterministic: runs sort by
``(timestamp, commit, run_id)``, clusters by ``(-count, subdir,
status, way)``, members alphabetically, JSON with ``sort_keys=True``.
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent
DEFAULT_TESTSUITE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
DEFAULT_PERF = REPO / "docs" / "reports" / "perf-history.json"
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
DEFAULT_JSON_OUT = REPO / "docs" / "reports" / "remediation-backlog.json"
DEFAULT_MD_OUT = REPO / "docs" / "reports" / "REMEDIATION-BACKLOG.md"

SCHEMA_VERSION = 1

STOCK_TARGET = "stock-ghc-oracle"
STOCK_TARGET_CANDIDATES = ("stock", "stock-ghc-oracle")
JVM_TARGET = "jvm-temurin"
JVM_TARGET_CANDIDATES = ("temurin-jar", "jvm-temurin")
CLUSTER_WAYS = ("normal", "optasm", "O2")
MAX_CLUSTERS = 20
MAX_NOFIB_OUTLIERS = 15
WAVE_REGRESSION_PCT = 5.0
SUITE_OUTLIER_RATIO = 2.0
NOFIB_OUTLIER_RATIO = 5.0

_EMOJI_RE = re.compile(
    "[\U0001F000-\U0001FAFF\u2600-\u27BF\u2B00-\u2BFF\uFE0F]"
)

# Note [B3 hoisted slug pattern]
# ``_slug`` runs once per test id, cell id, and benchmark name (thousands
# of calls per backlog build); compiling the ``[^a-z0-9]+`` pattern on
# every call is pure overhead. The module-level pattern keeps the
# emitted slugs byte-identical with O(1) amortized match setup.
_SLUG_RE = re.compile(r"[^a-z0-9]+")

# Note [Checkout-independent provenance]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``generated_from`` used to record the absolute ``--testsuite``/``--perf``
# paths verbatim, so every committed output baked in the generating
# checkout's prefix (``/Users/angerman/...``) and ``--check`` (byte
# comparison against a fresh build) failed on any other checkout
# (observed on remote ``darwin-5``: ``/private/tmp/jvm-ghc-pixel/...``
# vs ``/Users/angerman/...``). Provenance paths now render through
# :func:`_repo_rel` (repo-relative inside this checkout, anchored
# ``docs/reports/<file>`` for any other ``*/docs/reports/<file>``,
# absolute otherwise), and :func:`run_check` normalizes both sides the
# same way, so committed outputs verify anywhere. Never weaken this to
# an exact-absolute comparison again.
_DOCS_REPORTS_RE = re.compile(
    r"[\w\-./+~]*?docs/reports/([\w\-.]+)"
)


def _repo_rel(path: object) -> str:
    """Checkout-independent display form of a provenance path."""
    text = str(path)
    try:
        return str(Path(text).resolve().relative_to(REPO))
    except (OSError, ValueError):
        pass
    parts = Path(text).parts
    if (
        len(parts) >= 3
        and parts[-3] == "docs"
        and parts[-2] == "reports"
    ):
        return "docs/reports/" + parts[-1]
    return text


def _normalize_report_paths(text: str) -> str:
    """Anchor every ``*/docs/reports/<file>`` token to repo-relative."""
    return _DOCS_REPORTS_RE.sub(r"docs/reports/\1", text)


class BacklogError(ValueError):
    """A corrupt input store or a failed gate (fails closed)."""


def _fail(message: str) -> None:
    raise BacklogError(message)


def load_json(path: Path) -> object:
    try:
        return json.loads(Path(path).read_text(encoding="utf-8"))
    except FileNotFoundError:
        _fail(f"missing input file: {path}")
    except OSError as exc:
        _fail(f"cannot read input file {path}: {exc}")
    except ValueError as exc:
        _fail(f"corrupt JSON in {path}: {exc}")
    raise AssertionError("unreachable")  # pragma: no cover


def _slug(text: str) -> str:
    slug = _SLUG_RE.sub("-", str(text).lower()).strip("-")
    return slug or "unknown"


def _subdir_of(tid: str) -> str:
    suite = str(tid).partition(":")[0]
    top = suite.split("/")[0] if suite else ""
    return top or "(unknown)"


def _is_number(value: object) -> bool:
    return (
        isinstance(value, (int, float))
        and not isinstance(value, bool)
        and value == value
        and value not in (float("inf"), float("-inf"))
    )


def _positive_ratio(value: object) -> float | None:
    if not _is_number(value):
        return None
    ratio = float(value)
    return ratio if ratio > 0 else None


def _run_sort_key(run: dict) -> tuple:
    return (
        str(run.get("timestamp", "")),
        str(run.get("commit", "")),
        str(run.get("run_id", "")),
    )


def _validate_store(store: object) -> list[dict]:
    if not isinstance(store, dict) or not isinstance(store.get("runs"), list):
        _fail("testsuite store must be an object with a 'runs' list")
    assert isinstance(store, dict)
    runs: list[dict] = []
    seen_ids: set[str] = set()
    for entry in store["runs"]:
        if not isinstance(entry, dict):
            _fail("testsuite run entry must be an object")
        for key in ("run_id", "target", "way", "outcomes"):
            if key not in entry:
                _fail("testsuite run missing key: " + key)
        run_id = str(entry["run_id"])
        if run_id in seen_ids:
            _fail(f"duplicate run_id in testsuite store: {run_id}")
        seen_ids.add(run_id)
        outcomes = entry["outcomes"]
        if not isinstance(outcomes, dict) or not outcomes:
            _fail(f"run {run_id} has empty or invalid outcomes")
        for tid, status in outcomes.items():
            if not isinstance(status, str) or not status:
                _fail(f"run {run_id} test {tid!r} has invalid status")
        runs.append(entry)
    if not runs:
        _fail("testsuite store carries zero runs")
    return runs


# Note [Way-gated parity]
# ~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``.T`` files gate tests to ways (``only_ways`` / ``omit_ways``,
# recorded per test in the catalog ``wl`` entry, plus the runner-based
# ghci-way confinement the upstream driver enforces). A gated test
# ``SKIPPED`` on a facet whose way excludes it is not a product gap:
# stock GHC run through the upstream driver skips it identically
# (verified live: ``module/mod5`` at ``--way O2`` with stock GHC 9.14
# reports the way as skipped). Without this rule every ``only_ways``
# test the stock-normal baseline passes -- the whole 207-test ``module``
# suite (``setTestOpts(only_ways(['normal']))`` in upstream
# ``testsuite/tests/module/all.T``) -- renders as a ``SKIPPED`` gap
# cluster on every other way, misdirecting idle slots at unevaluatable
# rows. The rule mirrors ``testsuite_pixel_matrix.way_excluded``
# exactly (same ``wl`` fields, same ghci default); the triad asserts
# agreement over the whole committed catalog so the two cannot drift.
# Exclusion needs positive ``wl``/gate evidence: test IDs absent from
# the catalog stay counted (fail closed toward visibility, never away).
_GHCI_WAYS = ("ghci", "ghci-opt")


def _way_excluded_for_facet(test: dict, way: str) -> tuple[bool, str]:
    """True when upstream gates *test* off *way* (never a gap there)."""
    if not isinstance(test, dict):
        return False, ""
    wl = test.get("wl")
    if not isinstance(wl, dict):
        wl = {}
    only, omit = wl.get("only"), wl.get("omit")
    if isinstance(omit, (list, tuple, set, frozenset)) and way in omit:
        return True, "omit_ways"
    if isinstance(only, (list, tuple, set, frozenset)) and way not in only:
        return True, "only_ways"
    runner = test.get("r") or ""
    gates = test.get("g")
    if not isinstance(gates, list):
        gates = []
    if isinstance(runner, str) and (
        runner.startswith("ghci") or "req_interp" in gates
    ):
        if way not in _GHCI_WAYS:
            return True, "ghci-way-only"
    return False, ""


def _load_way_gates(catalog_path: Path) -> dict:
    """Map catalog test id to its catalog record for way gating."""
    try:
        catalog = json.loads(Path(catalog_path).read_text(encoding="utf-8"))
    except OSError as exc:
        _fail(f"catalog unreadable: {catalog_path}: {exc}")
    except ValueError as exc:
        _fail(f"catalog corrupt: {catalog_path}: {exc}")
    if not isinstance(catalog, dict) or not isinstance(
        catalog.get("tests"), list
    ):
        _fail(f"catalog corrupt: {catalog_path}: want tests list")
    gates = {}
    for entry in catalog["tests"]:
        if isinstance(entry, dict) and entry.get("id"):
            gates[str(entry["id"])] = entry
    return gates


def _resolve_jvm_target(runs: list[dict]) -> str:
    present = {r.get("target") for r in runs}
    for cand in JVM_TARGET_CANDIDATES:
        if cand in present:
            return cand
    return JVM_TARGET


def _pick_stock_baseline(runs: list[dict]) -> dict:
    stock = [r for r in runs if r.get("target") in STOCK_TARGET_CANDIDATES]
    if not stock:
        _fail(f"missing {STOCK_TARGET} baseline run")
    stock.sort(key=_run_sort_key)
    return stock[0]


def _facet_series(runs: list[dict]) -> dict[tuple[str, str], list[dict]]:
    groups: dict[tuple[str, str], list[dict]] = {}
    for run in runs:
        if run.get("target") in STOCK_TARGET_CANDIDATES:
            continue
        key = (str(run.get("target")), str(run.get("way")))
        groups.setdefault(key, []).append(run)
    for key in groups:
        groups[key].sort(key=_run_sort_key)
    return dict(sorted(groups.items()))


def _build_testsuite_items(
    store: object, way_gates: dict | None = None
) -> tuple[list[dict], dict]:
    runs = _validate_store(store)
    stock = _pick_stock_baseline(runs)
    jvm_target = _resolve_jvm_target(runs)
    stock_outcomes: dict = stock["outcomes"]
    stock_pass = {
        tid for tid, status in stock_outcomes.items() if status == "PASS"
    }
    facets = _facet_series(runs)
    items: list[dict] = []

    for (target, way), series in facets.items():
        if len(series) < 2:
            continue
        prev, latest = series[-2], series[-1]
        prev_outcomes: dict = prev["outcomes"]
        latest_outcomes: dict = latest["outcomes"]
        for tid in sorted(latest_outcomes):
            if prev_outcomes.get(tid) != "PASS":
                continue
            if latest_outcomes.get(tid) == "PASS":
                continue
            status = str(latest_outcomes.get(tid))
            note = ""
            details = latest.get("details")
            if isinstance(details, dict):
                raw_note = details.get(tid)
                if isinstance(raw_note, str) and raw_note.strip():
                    note = " ".join(raw_note.split())[:500]
            title = f"Testsuite regression: {tid} [{target}/{way}]"
            detail = (
                f"Test {tid} was PASS in {prev['run_id']} "
                f"(commit {prev.get('commit')}) and became "
                f"{status} in {latest['run_id']} "
                f"(commit {latest.get('commit')})."
            )
            if note:
                detail += f" Diagnostic: {note}"
            evidence = {
                "test": tid,
                "facet": f"{target}/{way}",
                "prev_run_id": prev["run_id"],
                "prev_commit": prev.get("commit"),
                "latest_run_id": latest["run_id"],
                "latest_commit": latest.get("commit"),
                "prev_status": "PASS",
                "latest_status": status,
            }
            if note:
                evidence["detail_note"] = note
            items.append(
                {
                    "id": (
                        f"ts-regression-{_slug(target)}-{_slug(way)}"
                        f"-{_slug(tid)}"
                    ),
                    "source": "testsuite",
                    "kind": "regression",
                    "priority": "P2",
                    "queue_role": "regression_alert",
                    "resource_class": "M",
                    "est_min": 30,
                    "impact_score": 95.0,
                    "title": title,
                    "detail": detail,
                    "evidence": evidence,
                }
            )

    gap_groups: dict[tuple[str, str, str], list[str]] = {}
    gates = way_gates or {}
    for way in CLUSTER_WAYS:
        series = facets.get((jvm_target, way))
        if not series:
            continue
        latest = series[-1]
        latest_outcomes = latest["outcomes"]
        for tid in sorted(latest_outcomes):
            if stock_outcomes.get(tid) != "PASS":
                continue
            status = str(latest_outcomes.get(tid))
            if status == "PASS":
                continue
            # Note [Way-gated parity]: a test upstream gates off this
            # facet's way is unevaluatable here (stock skips it too),
            # so it is never a gap on this facet. Unknown test IDs
            # stay counted (no positive gate evidence).
            rec = gates.get(tid)
            if rec is not None and _way_excluded_for_facet(rec, way)[0]:
                continue
            key = (_subdir_of(tid), status, way)
            gap_groups.setdefault(key, []).append(tid)
    ranked = sorted(
        gap_groups.items(), key=lambda kv: (-len(kv[1]), kv[0])
    )[:MAX_CLUSTERS]
    used_slice_ids: set[str] = set()
    for (subdir, status, way), members in ranked:
        members = sorted(members)
        base = f"rem-ts-{_slug(subdir)}-{_slug(status.replace(':', '-'))}"
        candidate = base
        if candidate in used_slice_ids:
            candidate = f"{base}-{_slug(way)}"
        suffix = 2
        while candidate in used_slice_ids:
            candidate = f"{base}-{_slug(way)}-{suffix}"
            suffix += 1
        used_slice_ids.add(candidate)
        count = len(members)
        items.append(
            {
                "id": (
                    f"ts-cluster-{_slug(way)}-{_slug(subdir)}-"
                    f"{_slug(status.replace(':', '-'))}"
                ),
                "source": "testsuite",
                "kind": "cluster",
                "priority": "P3",
                "queue_role": "idle_slot_filler",
                "resource_class": "M",
                "est_min": 30,
                "impact_score": round(min(79.99, 50.0 + count), 2),
                "title": (
                    f"Gap cluster: {subdir} {status} "
                    f"({count} tests, {jvm_target}/{way})"
                ),
                "detail": (
                    f"{count} stock-PASS tests in testsuite subdir "
                    f"{subdir} are {status} on latest "
                    f"{jvm_target}/{way} "
                    f"({facets[(jvm_target, way)][-1]['run_id']})."
                ),
                "evidence": {
                    "testsuite_subdir": subdir,
                    "failure_status": status,
                    "facet": f"{jvm_target}/{way}",
                    "latest_run_id": facets[(jvm_target, way)][-1][
                        "run_id"
                    ],
                    "affected_count": count,
                    "sample_tests": members[:5],
                    "suggested_slice_id": candidate,
                },
            }
        )
    meta = {
        "stock_run_id": stock["run_id"],
        "facets": sorted(f"{t}/{w}" for t, w in facets),
    }
    return items, meta


def _canonical_snapshots(perf: object) -> list[dict]:
    if not isinstance(perf, dict) or not isinstance(
        perf.get("snapshots"), list
    ):
        _fail("perf history must be an object with a 'snapshots' list")
    assert isinstance(perf, dict)
    canonical: list[dict] = []
    for snap in perf["snapshots"]:
        if not isinstance(snap, dict):
            _fail("perf snapshot entry must be an object")
        cells = snap.get("cells")
        nofib = snap.get("nofib_summary")
        benchmarks = (
            nofib.get("benchmarks") if isinstance(nofib, dict) else None
        )
        if (
            not isinstance(cells, dict)
            or not cells
            or not isinstance(benchmarks, dict)
            or not benchmarks
        ):
            continue
        if not any(
            _positive_ratio(v.get("warm_ratio"))
            for v in cells.values()
            if isinstance(v, dict)
        ):
            continue
        canonical.append(snap)
    if not canonical:
        _fail("perf history carries zero canonical waves")
    canonical.sort(
        key=lambda s: (str(s.get("timestamp", "")), str(s.get("id", "")))
    )
    return canonical


def _build_perf_items(perf: object) -> tuple[list[dict], dict]:
    snaps = _canonical_snapshots(perf)
    latest = snaps[-1]
    prev = snaps[-2] if len(snaps) >= 2 else None
    latest_cells: dict = latest.get("cells", {})
    prev_cells: dict = prev.get("cells", {}) if prev else {}
    items: list[dict] = []

    for cell_id in sorted(latest_cells):
        cell = latest_cells[cell_id]
        if not isinstance(cell, dict):
            continue
        ratio = _positive_ratio(cell.get("warm_ratio"))
        if ratio is None:
            continue
        if prev is not None:
            prev_cell = prev_cells.get(cell_id)
            prev_ratio = (
                _positive_ratio(prev_cell.get("warm_ratio"))
                if isinstance(prev_cell, dict)
                else None
            )
            if prev_ratio is not None:
                pct = (ratio - prev_ratio) / prev_ratio * 100.0
                if pct > WAVE_REGRESSION_PCT:
                    items.append(
                        {
                            "id": f"perf-suite-regression-{_slug(cell_id)}",
                            "source": "perf_suite",
                            "kind": "regression",
                            "priority": "P2",
                            "queue_role": "regression_alert",
                            "resource_class": "M",
                            "est_min": 35,
                            "impact_score": round(
                                min(95.0, 80.0 + pct), 2
                            ),
                            "title": (
                                f"Perf wave regression: {cell_id} "
                                f"(+{pct:.1f}% vs prev wave)"
                            ),
                            "detail": (
                                f"Canonical warm cell {cell_id} regressed "
                                f"from {prev_ratio:.3f}x to {ratio:.3f}x "
                                f"(+{pct:.1f}%) between "
                                f"{prev.get('id')} and {latest.get('id')}."
                            ),
                            "evidence": {
                                "cell": cell_id,
                                "prev_snapshot": prev.get("id"),
                                "latest_snapshot": latest.get("id"),
                                "prev_warm_ratio": prev_ratio,
                                "latest_warm_ratio": ratio,
                                "regression_pct": round(pct, 2),
                            },
                        }
                    )
        if ratio >= SUITE_OUTLIER_RATIO:
            items.append(
                {
                    "id": f"perf-suite-outlier-{_slug(cell_id)}",
                    "source": "perf_suite",
                    "kind": "outlier",
                    "priority": "P3",
                    "queue_role": "idle_slot_filler",
                    "resource_class": "M",
                    "est_min": 35,
                    "impact_score": round(min(79.99, 50.0 + ratio), 2),
                    "title": f"Slow warm cell: {cell_id} ({ratio:.2f}x)",
                    "detail": (
                        f"Canonical warm suite cell {cell_id} runs at "
                        f"{ratio:.2f}x native in {latest.get('id')} "
                        f"(threshold {SUITE_OUTLIER_RATIO:.1f}x)."
                    ),
                    "evidence": {
                        "cell": cell_id,
                        "latest_snapshot": latest.get("id"),
                        "warm_ratio": ratio,
                        "native_warm_ms": cell.get("native_warm_ms"),
                        "jvm_warm_ms": cell.get("jvm_warm_ms"),
                    },
                }
            )

    nofib = latest.get("nofib_summary", {})
    benchmarks = nofib.get("benchmarks", {}) if isinstance(
        nofib, dict
    ) else {}
    outliers = []
    for name, entry in benchmarks.items():
        if not isinstance(entry, dict):
            continue
        ratio = _positive_ratio(entry.get("ratio"))
        if ratio is None or ratio < NOFIB_OUTLIER_RATIO:
            continue
        outliers.append((name, entry, ratio))
    outliers.sort(key=lambda t: (-t[2], t[0]))
    for name, entry, ratio in outliers[:MAX_NOFIB_OUTLIERS]:
        items.append(
            {
                "id": f"perf-nofib-outlier-{_slug(name)}",
                "source": "perf_nofib",
                "kind": "outlier",
                "priority": "P3",
                "queue_role": "idle_slot_filler",
                "resource_class": "M",
                "est_min": 35,
                "impact_score": round(min(79.99, 50.0 + ratio / 2.0), 2),
                "title": f"NoFib outlier: {name} ({ratio:.2f}x)",
                "detail": (
                    f"Canonical fast NoFib benchmark {name} runs at "
                    f"{ratio:.2f}x native in {latest.get('id')} "
                    f"(threshold {NOFIB_OUTLIER_RATIO:.1f}x)."
                ),
                "evidence": {
                    "benchmark": name,
                    "latest_snapshot": latest.get("id"),
                    "ratio": ratio,
                    "category": entry.get("category"),
                    "native_ms": entry.get("native_ms"),
                    "jvm_ms": entry.get("jvm_ms"),
                },
            }
        )
    meta = {
        "latest_snapshot": latest.get("id"),
        "prev_snapshot": prev.get("id") if prev else None,
    }
    return items, meta


DELTA_LANDINGS_PASS_FAIL = ("PASS", "FAIL")
TOP_DELTA_SUITES = 5


def compute_remediation_delta(
    prev_outcomes: dict, latest_outcomes: dict
) -> dict:
    """Diff one facet's previous vs latest outcomes (deterministic).

    Classification mirrors
    ``analyze_pixel_clusters.compute_facet_delta`` exactly: ``FIXED``
    is prev non-``PASS`` -> latest ``PASS``; ``REGRESSED`` is prev
    ``PASS`` -> latest non-``PASS``; ``UNBLOCKED`` is prev ``BLOCKED``
    -> latest ``PASS``/``FAIL``; ``TIMEOUT_ELIMINATED`` is prev
    ``FAIL:COMPILE_TIMEOUT`` -> latest ``PASS``/``FAIL``.  A timeout
    that merely flips to ``SKIPPED``/``BLOCKED`` counts as neither
    fixed nor eliminated.  Tests recorded on only one side are ignored.
    """
    if not isinstance(prev_outcomes, dict) or not isinstance(
        latest_outcomes, dict
    ):
        _fail("remediation delta outcomes must be objects")
    fixed: list[str] = []
    regressed: list[str] = []
    unblocked: list[str] = []
    timeout_eliminated: list[str] = []
    for tid in sorted(set(prev_outcomes) & set(latest_outcomes)):
        before = prev_outcomes[tid]
        after = latest_outcomes[tid]
        if before != "PASS" and after == "PASS":
            fixed.append(tid)
        if before == "PASS" and after != "PASS":
            regressed.append(tid)
        if before == "BLOCKED" and after in DELTA_LANDINGS_PASS_FAIL:
            unblocked.append(tid)
        if (
            before == "FAIL:COMPILE_TIMEOUT"
            and after in DELTA_LANDINGS_PASS_FAIL
        ):
            timeout_eliminated.append(tid)
    return {
        "counts": {
            "fixed": len(fixed),
            "regressed": len(regressed),
            "unblocked": len(unblocked),
            "timeout_eliminated": len(timeout_eliminated),
            "net": len(fixed) - len(regressed),
        },
        "fixed": fixed,
        "regressed": regressed,
        "unblocked": unblocked,
        "timeout_eliminated": timeout_eliminated,
        "top_improved_suites": _top_delta_suites(fixed, "fixed"),
        "top_regressed_suites": _top_delta_suites(regressed, "regressed"),
    }


def _top_delta_suites(tids: list[str], key: str) -> list[dict]:
    """Rank suites by delta membership: ``(-count, suite)``, top 5."""
    tallies: dict[str, int] = {}
    # Derive each suite once per id instead of twice (one binding serves
    # the lookup and the store); the tallies are unchanged.
    for tid in tids:
        suite = _subdir_of(tid)
        tallies[suite] = tallies.get(suite, 0) + 1
    ranked = sorted(tallies.items(), key=lambda kv: (-kv[1], kv[0]))
    return [{**{"suite": suite}, **{key: count}}
            for suite, count in ranked[:TOP_DELTA_SUITES]]


def build_remediation_deltas(runs: list[dict]) -> list[dict]:
    """Commit-over-commit delta for every multi-run testsuite facet.

    Facets with fewer than two runs contribute nothing.  Output sorts by
    ``(target, way)``; every list inside is deterministic.
    """
    out: list[dict] = []
    for (target, way), series in _facet_series(runs).items():
        if len(series) < 2:
            continue
        prev, latest = series[-2], series[-1]
        delta = compute_remediation_delta(
            prev["outcomes"], latest["outcomes"]
        )
        out.append(
            {
                "facet": f"{target}/{way}",
                "prev_run_id": prev["run_id"],
                "prev_commit": prev.get("commit"),
                "latest_run_id": latest["run_id"],
                "latest_commit": latest.get("commit"),
                **delta,
            }
        )
    return out


def _sort_items(items: list[dict]) -> list[dict]:
    return sorted(
        items,
        key=lambda it: (
            0 if it["priority"] == "P2" else 1,
            -float(it["impact_score"]),
            str(it["id"]),
        ),
    )


def build_backlog(
    testsuite_path: Path = DEFAULT_TESTSUITE,
    perf_path: Path = DEFAULT_PERF,
    catalog_path: Path | None = None,
) -> dict:
    ts_store = load_json(Path(testsuite_path))
    perf = load_json(Path(perf_path))
    gates = _load_way_gates(Path(catalog_path or DEFAULT_CATALOG))
    ts_items, ts_meta = _build_testsuite_items(ts_store, gates)
    perf_items, perf_meta = _build_perf_items(perf)
    items = _sort_items(ts_items + perf_items)
    deltas = build_remediation_deltas(_validate_store(ts_store))
    ids = [it["id"] for it in items]
    if len(set(ids)) != len(ids):
        _fail("duplicate item IDs generated")
    if not items:
        _fail("backlog derivation is empty; refusing empty output")
    # Note [B3 single-pass summary]
    # The summary used to rescan ``items`` eight times (two priority
    # tallies plus three source plus three kind comprehensions). One pass
    # accumulates every counter; the resulting mapping is identical.
    p2 = 0
    p3 = 0
    by_source = {"testsuite": 0, "perf_suite": 0, "perf_nofib": 0}
    by_kind = {"regression": 0, "cluster": 0, "outlier": 0}
    for it in items:
        if it["priority"] == "P2":
            p2 += 1
        if it["priority"] == "P3":
            p3 += 1
        if it["source"] in by_source:
            by_source[it["source"]] += 1
        if it["kind"] in by_kind:
            by_kind[it["kind"]] += 1
    summary = {
        "total": len(items),
        "p2_regression_alerts": p2,
        "p3_idle_slot_fillers": p3,
        "by_source": by_source,
        "by_kind": by_kind,
    }
    return {
        "schema_version": SCHEMA_VERSION,
        "generated_from": {
            # See Note [Checkout-independent provenance]: never record
            # the raw checkout prefix again.
            "testsuite_store": _repo_rel(testsuite_path),
            "perf_history": _repo_rel(perf_path),
            "stock_run_id": ts_meta["stock_run_id"],
            "facets": ts_meta["facets"],
            "prev_snapshot": perf_meta["prev_snapshot"],
            "latest_snapshot": perf_meta["latest_snapshot"],
        },
        "summary": summary,
        "remediation_delta": deltas,
        "items": items,
    }


def render_json(backlog: dict) -> str:
    return json.dumps(backlog, indent=2, sort_keys=True) + "\n"


def render_markdown(backlog: dict) -> str:
    gen = backlog["generated_from"]
    summary = backlog["summary"]
    lines = [
        "# Remediation Backlog (P3 Idle-Slot Filler Queue)",
        "",
        "Deterministic closed-loop queue mined from real testsuite and",
        "performance data. `P2` rows are regression alerts; `P3` rows are",
        "idle-slot fillers for Tier 2 dispatcher consumption via",
        "`--next-filler N`.",
        "",
        "## Provenance",
        "",
        f"- testsuite store: `{gen['testsuite_store']}`",
        f"- stock baseline: `{gen['stock_run_id']}`",
        f"- facets: {', '.join(gen['facets'])}",
        f"- perf history: `{gen['perf_history']}`",
        f"- prev wave: `{gen['prev_snapshot']}`",
        f"- latest wave: `{gen['latest_snapshot']}`",
        "",
        "## Summary",
        "",
        f"- total items: {summary['total']}",
        f"- P2 regression alerts: {summary['p2_regression_alerts']}",
        f"- P3 idle-slot fillers: {summary['p3_idle_slot_fillers']}",
        "",
        "## Remediation delta (commit-over-commit)",
        "",
        "Exact FIXED (non-PASS -> PASS), REGRESSED (PASS -> non-PASS),",
        "UNBLOCKED (BLOCKED -> PASS/FAIL), and TIMEOUT_ELIMINATED",
        "(FAIL:COMPILE_TIMEOUT -> PASS/FAIL) counts between the latest",
        "two runs of every multi-run testsuite facet, with the top",
        "improved/regressed suites. A timeout flipping to",
        "SKIPPED/BLOCKED counts as neither fixed nor eliminated.",
        "",
        "| facet | prev -> latest | FIXED | REGRESSED | net | "
        "UNBLOCKED | TIMEOUT_ELIMINATED |",
        "| --- | --- | ---: | ---: | ---: | ---: | ---: |",
    ]
    # See Note [B3 single-pass summary]: one walk over the deltas builds
    # both the table rows and the note lines; emitted bytes are unchanged
    # because both lists still follow ``remediation_delta`` order.
    delta_table: list[str] = []
    delta_notes: list[str] = []
    for delta in backlog.get("remediation_delta", []):
        counts = delta["counts"]
        delta_table.append(
            f"| `{delta['facet']}` | `{delta['prev_run_id']}` -> "
            f"`{delta['latest_run_id']}` | {counts['fixed']} | "
            f"{counts['regressed']} | {counts['net']:+d} | "
            f"{counts['unblocked']} | {counts['timeout_eliminated']} |"
        )
        improved = ", ".join(
            f"{row['suite']} ({row['fixed']})"
            for row in delta["top_improved_suites"]
        ) or "(none)"
        regressed = ", ".join(
            f"{row['suite']} ({row['regressed']})"
            for row in delta["top_regressed_suites"]
        ) or "(none)"
        delta_notes.append("")
        delta_notes.append(
            f"- `{delta['facet']}` top improved suites: {improved}; "
            f"top regressed suites: {regressed}."
        )
    lines.extend(delta_table)
    lines.extend(delta_notes)
    lines += [
        "",
        "## Queue (ranked)",
        "",
        "| rank | id | priority | source | kind | impact | est_min | title |",
        "| --- | --- | --- | --- | --- | --- | --- | --- |",
    ]
    for rank, item in enumerate(backlog["items"], start=1):
        lines.append(
            f"| {rank} | `{item['id']}` | {item['priority']} | "
            f"{item['source']} | {item['kind']} | {item['impact_score']} | "
            f"{item['est_min']} | {item['title']} |"
        )
    lines += ["", "## Evidence notes", ""]
    for item in backlog["items"]:
        evidence = json.dumps(item["evidence"], sort_keys=True)
        lines.append(f"- `{item['id']}`: {evidence}")
    lines.append("")
    return "\n".join(lines)


_REQUIRED_ITEM_KEYS = (
    "id",
    "source",
    "kind",
    "priority",
    "queue_role",
    "resource_class",
    "est_min",
    "impact_score",
    "title",
    "detail",
    "evidence",
)


def validate_backlog(backlog: object) -> list[dict]:
    if not isinstance(backlog, dict):
        _fail("backlog root must be an object")
    if backlog.get("schema_version") != SCHEMA_VERSION:
        _fail("backlog schema_version mismatch")
    for key in ("generated_from", "summary", "items"):
        if key not in backlog:
            _fail(f"backlog missing key: {key}")
    items = backlog["items"]
    if not isinstance(items, list) or not items:
        _fail("backlog items must be a non-empty list")
    seen: set[str] = set()
    for item in items:
        if not isinstance(item, dict):
            _fail("backlog item must be an object")
        for key in _REQUIRED_ITEM_KEYS:
            if key not in item:
                _fail(f"backlog item missing key: {key}")
        item_id = str(item["id"])
        if item_id in seen:
            _fail(f"duplicate backlog item id: {item_id}")
        seen.add(item_id)
        if item["source"] not in ("testsuite", "perf_suite", "perf_nofib"):
            _fail(f"bad source for {item_id}")
        if item["kind"] not in ("regression", "cluster", "outlier"):
            _fail(f"bad kind for {item_id}")
        if item["priority"] not in ("P2", "P3"):
            _fail(f"bad priority for {item_id}")
        want_role = (
            "regression_alert" if item["priority"] == "P2"
            else "idle_slot_filler"
        )
        if item["queue_role"] != want_role:
            _fail(f"bad queue_role for {item_id}")
        if item["resource_class"] != "M":
            _fail(f"bad resource_class for {item_id}")
        if not isinstance(item["est_min"], int) or item["est_min"] <= 0:
            _fail(f"bad est_min for {item_id}")
        if not _is_number(item["impact_score"]):
            _fail(f"bad impact_score for {item_id}")
        if not isinstance(item["evidence"], dict):
            _fail(f"bad evidence for {item_id}")
    if items != _sort_items(list(items)):
        _fail("backlog items are not in ranked order")
    return items


def run_check(
    testsuite_path: Path = DEFAULT_TESTSUITE,
    perf_path: Path = DEFAULT_PERF,
    json_path: Path = DEFAULT_JSON_OUT,
    md_path: Path = DEFAULT_MD_OUT,
) -> None:
    try:
        committed_json = Path(json_path).read_text(encoding="utf-8")
        committed_md = Path(md_path).read_text(encoding="utf-8")
    except OSError as exc:
        _fail(f"committed backlog output missing: {exc}")
    try:
        committed = json.loads(committed_json)
    except ValueError as exc:
        _fail(f"committed backlog JSON is corrupt: {exc}")
    validate_backlog(committed)
    # See Note [Checkout-independent provenance]: committed outputs may
    # carry a previous checkout's absolute provenance prefix; normalize
    # both sides to the anchored form before comparing.
    gen = committed.get("generated_from")
    if isinstance(gen, dict):
        for key in ("testsuite_store", "perf_history"):
            if key in gen:
                gen[key] = _normalize_report_paths(str(gen[key]))
    committed_json = render_json(committed)
    committed_md = _normalize_report_paths(committed_md)
    fresh = build_backlog(testsuite_path, perf_path)
    if render_json(fresh) != committed_json:
        _fail("committed remediation-backlog.json differs from fresh build")
    if _normalize_report_paths(render_markdown(fresh)) != committed_md:
        _fail("committed REMEDIATION-BACKLOG.md differs from fresh build")
    for blob, name in ((committed_json, "json"), (committed_md, "md")):
        if _EMOJI_RE.search(blob):
            _fail(f"committed {name} output contains emoji")
    gen = fresh["generated_from"]
    if not gen.get("stock_run_id") or not gen.get("latest_snapshot"):
        _fail("backlog derivation lacks real-repo provenance")
    print(
        f"check ok: {len(fresh['items'])} items "
        f"({fresh['summary']['p2_regression_alerts']} P2 / "
        f"{fresh['summary']['p3_idle_slot_fillers']} P3)"
    )


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Closed-loop P3 remediation backlog feeder."
    )
    parser.add_argument(
        "--testsuite",
        default=str(DEFAULT_TESTSUITE),
        help="testsuite pixel store path",
    )
    parser.add_argument(
        "--perf",
        default=str(DEFAULT_PERF),
        help="performance history path",
    )
    parser.add_argument(
        "--json-out",
        default=str(DEFAULT_JSON_OUT),
        help="backlog JSON output path",
    )
    parser.add_argument(
        "--md-out",
        default=str(DEFAULT_MD_OUT),
        help="backlog Markdown output path",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="verify committed outputs against a fresh build",
    )
    parser.add_argument(
        "--next-filler",
        type=int,
        default=None,
        metavar="N",
        help="print top N P3 idle-slot filler items as compact JSON",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        if args.next_filler is not None:
            if args.next_filler <= 0:
                _fail("--next-filler N must be a positive integer")
            backlog = build_backlog(
                Path(args.testsuite), Path(args.perf)
            )
            fillers = [
                it for it in backlog["items"] if it["priority"] == "P3"
            ][: args.next_filler]
            print(json.dumps(fillers, sort_keys=True))
            return 0
        if args.check:
            run_check(
                Path(args.testsuite),
                Path(args.perf),
                Path(args.json_out),
                Path(args.md_out),
            )
            return 0
        backlog = build_backlog(Path(args.testsuite), Path(args.perf))
        Path(args.json_out).write_text(
            render_json(backlog), encoding="utf-8"
        )
        Path(args.md_out).write_text(
            render_markdown(backlog), encoding="utf-8"
        )
        print(
            f"wrote {args.json_out} and {args.md_out}: "
            f"{len(backlog['items'])} items "
            f"({backlog['summary']['p2_regression_alerts']} P2 / "
            f"{backlog['summary']['p3_idle_slot_fillers']} P3)"
        )
        return 0
    except BacklogError as exc:
        print(f"remediation-backlog: error: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
