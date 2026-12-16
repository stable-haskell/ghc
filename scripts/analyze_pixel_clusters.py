# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pixel-matrix cluster root-cause analyzer (``testsuite-pixel-normal.json``).

Reads the longitudinal ``(commits x tests x ways x targets)`` run store built
by ``scripts/testsuite_pixel_matrix.py`` and reports, per ``(target, way)``
facet in chronological commit order:

1. **Parity deltas** against the stock-oracle baseline
   (``PASS``, ``FAIL``, ``FAIL:COMPILE``, ``FAIL:COMPILE_TIMEOUT``,
   ``BLOCKED``, ``SKIPPED`` counts plus stock-``PASS`` match/regression
   tallies and commit-over-commit deltas).
2. **Actionable clusters**: the remaining stock-``PASS`` -> JVM
   ``FAIL``/``FAIL:COMPILE`` rows of the latest run per facet, grouped by
   suite directory, runner kind (``compile``, ``compile_and_run``,
   ``multimod_compile``, ...) and status transition.  Clusters whose tests
   are all covered by ``--closed-globs`` are reported as closed, the rest
   as genuinely open.
3. **Gated clusters**: the stock-``PASS`` -> ``UNEXPECTED_PASS`` /
   ``EXPECTED_BROKEN`` residual of the latest run per facet, grouped the
   same way.  Gated verdicts are upstream's own expectation machinery at
   work (never functional failures), so they render in their own section
   and never inflate a regression tally.

Standard library only.  All output is deterministic: runs sort by
``(timestamp, commit, run_id)``, clusters by ``(-count, key)``, members
alphabetically, JSON with ``sort_keys=True``.

Modes: ``--json <path>`` and ``--markdown <path>`` write reports,
``--summary <path>`` writes the compact JSON summary consumed by
``run_upstream_runtests.py --cluster-report``; ``--check`` runs the
strict schema/parity gate (refuses corrupt stores, empty-outcome runs,
a missing stock-oracle baseline, or duplicate/non-deterministic
run IDs) printing a one-line-per-facet summary and writing zero files.

``--by-error-sig`` adds commit-over-commit error-signature clustering:
for every ``(target, way)`` facet with at least two runs, tests that
were ``PASS`` in the previous run yet land non-``PASS`` in the latest
run are grouped by normalized diagnostic signature
(see :func:`normalize_error_sig`), suite directory, and runner.  Unlike
stock-gated parity clusters, this surface covers ``SKIPPED``/``BLOCKED``
evaporation and tests the stock oracle never ran (e.g. a swapped GHC
checkout rendering a whole suite ``SKIPPED``), ranked deterministically
by ``(-count, signature, suite, runner)``.

Cross-facet mode: ``--compare-facets BASE=OTHER`` (repeatable) compares
the latest run of two ``(target, way)`` facets written as
``target/way`` pairs, e.g. ``temurin-jar/normal=graal-jar/normal``
for VM/JIT divergences. Unknown facets, malformed specs, and corrupt
stores fail closed.

Remediation-delta mode: ``--delta`` diffs the latest two runs of every
non-stock ``(target, way)`` facet (see :func:`compute_facet_delta`) and
reports exact ``FIXED`` / ``REGRESSED`` / ``UNBLOCKED`` /
``TIMEOUT_ELIMINATED`` counts plus the top improved/regressed suites.
Without ``--delta`` the ``facet_deltas`` report section stays ``[]``.

Cluster-delta mode: ``--cluster-delta`` ranks the same commit-over-commit
step at cluster granularity (see :func:`compute_cluster_deltas`) --
``new_passes`` (regression clusters that land exactly ``PASS``),
``new_regressions`` (fresh stock-``PASS`` -> ``REGRESSED`` clusters), and
``persistent`` clusters that regress on both runs -- each grouped by
``(suite, runner, transition)`` like parity clusters and tagged with an
RTS / codegen / FFI / other family (see :func:`cluster_family`) so the
persistent RTS/codegen/FFI backlog sorts deterministically by
``(-count, suite, runner, transition)``.  Without ``--cluster-delta``
the ``cluster_deltas`` report section stays ``[]``.  JUnit triage input
is parsed fail-closed (see :func:`parse_junit_tallies`): malformed XML,
a wrong root, a nameless testcase, or a zero-testcase file raises
:class:`StoreError` and never yields a partial tally.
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

# Stock-oracle baseline labels: the matrix ingestor canonicalizes the
# legacy ``"stock-ghc-oracle"`` label to ``"stock"`` on ingest (see
# ``STOCK_TARGETS`` in ``scripts/testsuite_pixel_matrix.py``), so both
# spellings identify the baseline here.  Mirrors that registry; a label
# outside this pair is a genuine non-stock facet, never a baseline.
STOCK_TARGETS = ("stock", "stock-ghc-oracle")


def is_stock_target(target) -> bool:
    """True for either stock-oracle label (canonical or legacy)."""
    return target in STOCK_TARGETS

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

# Gated verdicts: the run executed and upstream's own expectation
# machinery classified the outcome (failed as expected, or passed where
# breakage was expected).  They are never functional failures: no
# regression tally, error-signature cluster, or remediation delta may
# fold them into a FAIL bucket (see Note [Gated verdicts are not
# failures]).
GATED_STATUSES = frozenset({"EXPECTED_BROKEN", "UNEXPECTED_PASS"})


# Note [Gated verdicts are not failures]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Fact: on the Wave-1 ``temurin-jar:opt`` lane 363 stock-PASS tests land
# on ``UNEXPECTED_PASS`` (upstream ``runtests.py`` evaluated their ``.T``
# ``expect_broken`` markers in the JVM-lane environment and the tests
# passed anyway -- 283 of them in the ``th`` suite).  Every one of those
# cells executed successfully; none is a compile error, timeout, crash,
# or output mismatch.  (The lane's 6 ``EXPECTED_BROKEN`` cells are not
# stock-PASS -- five are absent from the stock run, one is stock-FAIL --
# so no gated cluster claims them; the tracker only ever groups
# stock-PASS landings.)
# Fact: every regression/error/delta tally below used to key on
# ``PASS`` vs ``non-PASS`` (or on silence about gated landings), so the
# 363 good-news cells either vanished from the taxonomy entirely
# (parity clusters) or risked reading as regressions (commit-over-commit
# error-signature clusters and facet deltas).
# Inference: define the gated pair once here; parity clusters keep
# covering exactly ``REGRESSED`` (functional failures only),
# :func:`compute_gated_clusters` surfaces the gated residual buckets
# with the same cluster shape, and the commit-over-commit surfaces
# below skip gated landings (``SKIPPED``/``BLOCKED`` evaporation stays:
# a test that stops executing is still triage signal, pinned by the
# P2-regressions and cluster-delta triads).

# Tests absent from one side of a cross-facet comparison render as
# NOT_RUN in transition keys so a missing outcome never silently
# equals a recorded one.
MISSING_OUTCOME = "NOT_RUN"


def parse_facet_ref(text, spec):
    """Parse one ``target/way`` facet reference from a compare spec.

    Raises :class:`StoreError` on any malformed reference (missing
    slash, empty target/way, extra slashes) so callers fail closed.
    """
    if not isinstance(text, str):
        raise StoreError("bad --compare-facets %r: facet must be text"
                         % (spec,))
    parts = text.strip().split("/")
    if len(parts) != 2 or not parts[0].strip() or not parts[1].strip():
        raise StoreError("bad --compare-facets %r: want target/way=target/way"
                         % (spec,))
    return (parts[0].strip(), parts[1].strip())


def parse_compare_spec(spec):
    """Parse one ``BASE=OTHER`` compare spec into a facet pair.

    Each side is a ``target/way`` reference (see :func:`parse_facet_ref`).
    Raises :class:`StoreError` on malformed specs.
    """
    if not isinstance(spec, str) or "=" not in spec:
        raise StoreError("bad --compare-facets %r: want target/way=target/way"
                         % (spec,))
    base_text, other_text = spec.split("=", 1)
    base = parse_facet_ref(base_text, spec)
    other = parse_facet_ref(other_text, spec)
    return (base, other)


def normalize_compare_spec(spec):
    """Canonical ``target/way=target/way`` spelling of a compare spec."""
    (base, other) = parse_compare_spec(spec) if isinstance(spec, str) \
        else spec
    return "%s/%s=%s/%s" % (base[0], base[1], other[0], other[1])


def _facet_latest_index(runs):
    """Single-pass O(N) index of latest chronological run per facet."""
    best: dict = {}
    for run in runs:
        key = (run.get("target"), run.get("way"))
        prev = best.get(key)
        if prev is None or _run_sort_key(run) >= _run_sort_key(prev):
            best[key] = run
    return best


def latest_run_for_facet(runs, target, way, spec):
    """Latest chronological run for one facet; fail closed when absent."""
    # Single-pass scan (no full filter + sort per facet lookup).
    best = None
    for r in runs:
        if r.get("target") == target and r.get("way") == way:
            if best is None or _run_sort_key(r) >= _run_sort_key(best):
                best = r
    if best is None:
        raise StoreError("unknown facet %s/%s in --compare-facets %r"
                         % (target, way, spec))
    return best


def _run_identity(run):
    return {"target": run["target"], "way": run["way"],
            "run_id": run["run_id"], "commit": run["commit"],
            "timestamp": run["timestamp"]}


def compute_cross_facet(base_run, other_run):
    """Differential matrix between two facet runs (deterministic).

    ``pass_to_fail`` holds tests that PASS on the base facet yet land in
    ``REGRESSED`` (``FAIL``/``FAIL:COMPILE``/``FAIL:COMPILE_TIMEOUT``) on
    the other facet -- the pure optimization-lowering signal when
    base is a ``normal`` run and other is the matching ``O2`` run.
    ``fail_to_pass`` is the reverse direction; ``diverged`` is every
    test whose recorded status differs (the VM/JIT divergence signal
    for ``temurin-jar`` vs ``graal-jar`` pairs).  ``transitions`` counts
    each ``(base -> other)`` status pair, ordered by
    ``(-count, from, to)``.
    """
    base_out = base_run["outcomes"]
    other_out = other_run["outcomes"]
    pass_to_fail, fail_to_pass, diverged = [], [], []
    transitions: dict = {}
    # Single-pass union computed once (was recomputed for the count below).
    all_tids = set(base_out) | set(other_out)
    get_base = base_out.get
    get_other = other_out.get
    for tid in sorted(all_tids):
        b = get_base(tid, MISSING_OUTCOME)
        o = get_other(tid, MISSING_OUTCOME)
        if b != o:
            diverged.append(tid)
            transitions[(b, o)] = transitions.get((b, o), 0) + 1
        if b == "PASS" and o in REGRESSED:
            pass_to_fail.append(tid)
        if o == "PASS" and b in REGRESSED:
            fail_to_pass.append(tid)
    transition_rows = [{"from": b, "to": o, "count": n}
                       for (b, o), n in sorted(
                           transitions.items(),
                           key=lambda kv: (-kv[1], kv[0][0], kv[0][1]))]
    compared = len(all_tids)
    return {
        "base": _run_identity(base_run),
        "other": _run_identity(other_run),
        "spec": "%s/%s=%s/%s" % (base_run["target"], base_run["way"],
                                 other_run["target"], other_run["way"]),
        "label": "%s/%s vs %s/%s" % (base_run["target"], base_run["way"],
                                     other_run["target"], other_run["way"]),
        "counts": {
            "compared": compared,
            "diverged": len(diverged),
            "identical": compared - len(diverged),
            "pass_to_fail": len(pass_to_fail),
            "fail_to_pass": len(fail_to_pass),
        },
        "transitions": transition_rows,
        "pass_to_fail": pass_to_fail,
        "fail_to_pass": fail_to_pass,
        "diverged": diverged,
    }


def compute_cross_facets(runs, specs):
    """Compare the latest run of each requested facet pair in order.

    *specs* is an iterable of ``BASE=OTHER`` strings (or pre-parsed
    ``((target, way), (target, way))`` pairs).  Unknown facets and
    malformed specs raise :class:`StoreError`.
    """
    out = []
    # Single-pass facet index shared across all specs (was one full
    # filter+sort per spec).
    latest_index = _facet_latest_index(runs) if specs else {}
    for spec in specs or ():
        if isinstance(spec, str):
            pair = parse_compare_spec(spec)
            label = normalize_compare_spec(spec)
        else:
            try:
                (base_ref, other_ref) = spec
                base_ref = (str(base_ref[0]), str(base_ref[1]))
                other_ref = (str(other_ref[0]), str(other_ref[1]))
            except (TypeError, IndexError, ValueError):
                raise StoreError("bad --compare-facets %r: "
                                 "want target/way=target/way" % (spec,))
            if not all(base_ref) or not all(other_ref):
                raise StoreError("bad --compare-facets %r: "
                                 "want target/way=target/way" % (spec,))
            pair = (base_ref, other_ref)
            label = "%s/%s=%s/%s" % (pair[0][0], pair[0][1],
                                     pair[1][0], pair[1][1])
        try:
            base_run = latest_index[(pair[0][0], pair[0][1])]
        except KeyError:
            raise StoreError("unknown facet %s/%s in --compare-facets %r"
                             % (pair[0][0], pair[0][1], label))
        try:
            other_run = latest_index[(pair[1][0], pair[1][1])]
        except KeyError:
            raise StoreError("unknown facet %s/%s in --compare-facets %r"
                             % (pair[1][0], pair[1][1], label))
        out.append(compute_cross_facet(base_run, other_run))
    return out


class StoreError(ValueError):
    """A corrupt run store, catalog, or gate violation (fails closed)."""


class MissingBaselineError(StoreError):
    """The store is well-formed but carries no stock-oracle baseline.

    Unlike corruption, this is a missing prerequisite: cluster parity
    needs a stock-oracle run (canonical ``"stock"`` or legacy
    ``"stock-ghc-oracle"``) to compare against.  Callers that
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
    """Return the earliest stock-oracle run (deterministic).

    Either stock label (canonical ``"stock"`` or legacy
    ``"stock-ghc-oracle"``) identifies the baseline; the earliest run
    by :func:`_run_sort_key` wins across both spellings.

    Raises :class:`MissingBaselineError` (a :class:`StoreError`) when no
    baseline run exists, so callers can tell a missing prerequisite
    apart from a corrupt store.
    """
    stock = [r for r in runs if is_stock_target(r.get("target"))]
    if not stock:
        raise MissingBaselineError("missing stock-oracle baseline")
    stock.sort(key=_run_sort_key)
    return stock[0]


def facet_series(runs):
    """Group non-stock runs by ``(target, way)`` in chronological order."""
    groups: dict = {}
    for run in runs:
        if is_stock_target(run.get("target")):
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
    """Per-run parity rows against the stock baseline plus prev deltas.

    Every stock-``PASS`` cell lands in exactly one ``vs_stock`` bucket
    (see Note [Parity accounts every stock-PASS cell]): ``matched_pass``
    (still ``PASS``), ``regressed_fail`` (``FAIL`` family), ``blocked``,
    ``skipped``, ``expected_broken`` (gated ``EXPECTED_BROKEN``),
    ``unexpected_pass`` (gated ``UNEXPECTED_PASS``), or ``not_run``
    (absent from the facet run).  The gated buckets are reported
    distinctly -- never folded into ``matched_pass`` (no pass
    inflation) nor into ``regressed_fail`` (gates are not regressions)
    -- so the tallies always sum to ``stock_pass``.
    """
    # Note [Parity accounts every stock-PASS cell]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # A stock-PASS test that the facet gates as EXPECTED_BROKEN (or
    # that unexpectedly passes under a gate) used to vanish from every
    # ``vs_stock`` tally: not matched, not regressed, not blocked, not
    # skipped.  On the live store that hid 36 cells per JVM facet
    # (``runtests:temurin-jar:normal`` and its graal/opt/O2 siblings).
    # Facet runs that never covered a stock-PASS test vanished the
    # same way (662 uncovered cells per JVM facet, thousands on partial
    # stock-stable-ghc ways).  Count both distinctly below;
    # :func:`summarize` and :func:`render_markdown` keep reading their
    # existing keys, so default outputs are unchanged for stores
    # without gated or uncovered cells.
    stock_pass = {tid for tid, st in stock_outcomes.items() if st == "PASS"}
    rows = []
    prev = None
    for run in series:
        outcomes = run["outcomes"]
        counts = _counts(outcomes)
        # Single-pass O(N) tally over stock-PASS cells (was 7 passes).
        matched = regressed = blocked = skipped = 0
        expected_broken = unexpected_pass = not_run = 0
        get_outcome = outcomes.get
        for tid in stock_pass:
            status = get_outcome(tid)
            if status == "PASS":
                matched += 1
            elif status is None:
                not_run += 1
            elif status in REGRESSED:
                regressed += 1
            elif status == "BLOCKED":
                blocked += 1
            elif status == "SKIPPED":
                skipped += 1
            elif status == "EXPECTED_BROKEN":
                expected_broken += 1
            elif status == "UNEXPECTED_PASS":
                unexpected_pass += 1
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
                "expected_broken": expected_broken,
                "unexpected_pass": unexpected_pass,
                "not_run": not_run,
            },
        }
        if prev is None:
            row["delta_vs_prev"] = None
        else:
            row["delta_vs_prev"] = {
                key: row["vs_stock"][key] - prev["vs_stock"][key]
                for key in ("matched_pass", "regressed_fail",
                            "blocked", "skipped",
                            "expected_broken", "unexpected_pass",
                            "not_run")
            }
            row["delta_vs_prev"]["pass_delta"] = (
                counts["PASS"] - prev["counts"]["PASS"])
        prev = row
        rows.append(row)
    return {"stock_pass": len(stock_pass), "runs": rows}


def _suite_top(tid):
    suite = tid.partition(":")[0]
    return suite.split("/")[0] if suite else "(unknown)"


def _compile_closed_globs(closed_globs=()):
    """Precompile closed-glob patterns once (single-pass matching).

    Uses :func:`fnmatch.translate` so matching stays byte-identical to
    :func:`fnmatch.fnmatchcase` while avoiding per-member recompilation.
    """
    import re as _re

    compiled = []
    for pat in closed_globs or ():
        try:
            compiled.append(_re.compile(fnmatch.translate(pat)))
        except _re.error:
            continue
    return compiled


def _split_closed_open(members, closed_res):
    """Single-pass partition of *members* into (closed, open_members)."""
    if not closed_res:
        return [], list(members)
    closed: list = []
    closed_set: set = set()
    for tid in members:
        is_closed = False
        for cre in closed_res:
            if cre.match(tid):
                is_closed = True
                break
        if is_closed:
            closed.append(tid)
            closed_set.add(tid)
    open_members = [t for t in members if t not in closed_set]
    return closed, open_members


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
    closed_res = _compile_closed_globs(closed_globs)
    for (suite_top, runner, transition), members in groups.items():
        members = sorted(members)
        closed, open_members = _split_closed_open(members, closed_res)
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


def compute_gated_clusters(stock_outcomes, latest, by_id, closed_globs=()):
    """Cluster latest-run stock-PASS gated verdicts by suite/runner.

    The residual ``UNEXPECTED_PASS`` / ``EXPECTED_BROKEN`` buckets that
    :func:`compute_clusters` deliberately excludes (they are not
    functional failures -- see Note [Gated verdicts are not failures]):
    every stock-``PASS`` cell landing on a gated status groups by
    ``(suite_top, runner, transition)`` with the identical record shape
    and deterministic sort as parity clusters, so the Wave-1 residual
    (363 stock-PASS ``UNEXPECTED_PASS`` on ``temurin-jar:opt``, 364 on
    ``graal-jar:normal``) surfaces on any JUnit/outcomes run instead of
    vanishing from the taxonomy.  Closed-glob accounting mirrors
    :func:`compute_clusters`.
    """
    groups: dict = {}
    for tid, status in sorted(latest["outcomes"].items()):
        if stock_outcomes.get(tid) != "PASS":
            continue
        if status not in GATED_STATUSES:
            continue
        rec = (by_id or {}).get(tid, {})
        runner = rec.get("r", "unknown") or "unknown"
        key = (_suite_top(tid), str(runner), "PASS->" + status)
        groups.setdefault(key, []).append(tid)
    clusters = []
    closed_res = _compile_closed_globs(closed_globs)
    for (suite_top, runner, transition), members in groups.items():
        members = sorted(members)
        closed, open_members = _split_closed_open(members, closed_res)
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


def normalize_error_sig(status):
    """Normalize one run-store verdict to a stable error-signature family.

    Total over every status the run store can carry (see
    ``ALLOWED_STATUSES`` plus the fine-grained ``FAIL:*`` codes the
    matrix runner emits): ``FAIL:COMPILE_TIMEOUT``/``FAIL:RUN_TIMEOUT``/
    bare ``TIMEOUT`` collapse to ``TIMEOUT``; exact ``FAIL:COMPILE`` to
    ``COMPILE``; the golden-mismatch codes keep their names
    (``STDERR_MISMATCH``, ``OUTPUT_MISMATCH``, ``EXIT_CODE_MISMATCH``);
    ``FAIL:RUNTIME`` stays ``RUNTIME``; any other ``FAIL:*`` spellings
    collapse to ``FAIL_OTHER`` (never silently ``FAIL`` -- the family
    keeps them distinguishable); ``BLOCKED:*``/``SKIPPED:*`` collapse to
    their heads; ``PASS``, ``EXPECTED_BROKEN``, and ``UNEXPECTED_PASS``
    pass through.  Non-string or empty inputs map to ``OTHER`` so
    clustering never crashes on a verdict the loader already refused.
    """
    if not isinstance(status, str) or not status:
        return "OTHER"
    if status in ("PASS", "EXPECTED_BROKEN", "UNEXPECTED_PASS"):
        return status
    head, sep, _tail = status.partition(":")
    if head == "SKIPPED":
        return "SKIPPED"
    if head == "BLOCKED":
        return "BLOCKED"
    if status == "FAIL:COMPILE":
        return "COMPILE"
    if "TIMEOUT" in status and (head == "FAIL" or status == "TIMEOUT"):
        return "TIMEOUT"
    if status == "FAIL:STDERR_MISMATCH":
        return "STDERR_MISMATCH"
    if status == "FAIL:OUTPUT_MISMATCH":
        return "OUTPUT_MISMATCH"
    if status == "FAIL:EXIT_CODE_MISMATCH":
        return "EXIT_CODE_MISMATCH"
    if status == "FAIL:RUNTIME":
        return "RUNTIME"
    if head == "FAIL":
        return "FAIL" if not sep else "FAIL_OTHER"
    return "OTHER"


def compute_error_sig_clusters(runs, by_id, closed_globs=()):
    """Cluster commit-over-commit regressions by normalized error signature.

    For every non-stock ``(target, way)`` facet with at least two runs,
    tests that were ``PASS`` in the previous run yet land non-``PASS``
    in the latest run are grouped by ``(error signature, suite, runner,
    transition)`` where the transition keeps the exact latest verdict
    (``PASS->SKIPPED``, ``PASS->FAIL``, ``PASS->FAIL:COMPILE_TIMEOUT``,
    ...).  Single-run facets contribute nothing.  Members sort
    alphabetically; clusters sort by ``(-count, errsig, suite, runner,
    transition, target, way)``; closed-glob handling mirrors
    :func:`compute_clusters`.
    """
    series = facet_series([r for r in runs
                           if not is_stock_target(r.get("target"))])
    clusters = []
    closed_res = _compile_closed_globs(closed_globs)
    for (target, way), facet_runs in series.items():
        if len(facet_runs) < 2:
            continue
        prev, latest = facet_runs[-2], facet_runs[-1]
        prev_out, latest_out = prev["outcomes"], latest["outcomes"]
        groups: dict = {}
        get_prev = prev_out.get
        for tid in sorted(latest_out):
            if get_prev(tid) != "PASS":
                continue
            status = latest_out[tid]
            if status == "PASS":
                continue
            # See Note [Gated verdicts are not failures]: a gated
            # landing passed (or failed-as-expected) under upstream's
            # own expectation -- it carries no error signature worth
            # clustering.  SKIPPED/BLOCKED evaporation stays: a test
            # that stops executing is still triage signal.
            if status in GATED_STATUSES:
                continue
            sig = normalize_error_sig(status)
            rec = (by_id or {}).get(tid, {})
            runner = rec.get("r", "unknown") or "unknown"
            key = (sig, _suite_top(tid), str(runner),
                   "PASS->" + str(status))
            groups.setdefault(key, []).append(tid)
        for (sig, suite_top, runner, transition), members in groups.items():
            members = sorted(members)
            closed, open_members = _split_closed_open(members, closed_res)
            clusters.append({
                "target": target,
                "way": way,
                "run_id": latest["run_id"],
                "prev_run_id": prev["run_id"],
                "latest_run_id": latest["run_id"],
                "errsig": sig,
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
    clusters.sort(key=lambda c: (-c["count"], c["errsig"], c["suite_top"],
                                 c["runner"], c["transition"],
                                 c["target"], c["way"]))
    return clusters


# Commit-over-commit remediation deltas (``--delta``).
#
# For every non-stock ``(target, way)`` facet with at least two runs, the
# latest two runs are diffed test-by-test.  Each count is exact for its
# own predicate:
#   FIXED:              prev non-PASS  -> latest PASS
#   REGRESSED:          prev PASS      -> latest non-PASS
#   UNBLOCKED:          prev BLOCKED   -> latest PASS or FAIL
#   TIMEOUT_ELIMINATED: prev FAIL:COMPILE_TIMEOUT -> latest PASS or FAIL
# ``UNBLOCKED`` and ``TIMEOUT_ELIMINATED`` overlap ``FIXED`` by
# construction when the landing verdict is ``PASS``.  A timeout that
# merely flips to ``SKIPPED``/``BLOCKED`` (or anywhere outside
# ``PASS``/``FAIL``) counts as neither fixed nor eliminated: no
# fabricated fixes.
DELTA_UNBLOCKED_LANDINGS = frozenset({"PASS", "FAIL"})
DELTA_TIMEOUT_LANDINGS = frozenset({"PASS", "FAIL"})
TOP_DELTA_SUITES = 5


def compute_facet_delta(prev, latest):
    """Diff one facet's previous run against its latest run (deterministic).

    *prev* and *latest* must be run records for the same ``(target,
    way)`` facet carrying ``run_id``, ``commit``, and ``outcomes`` maps.
    Mismatched facets or malformed runs raise :class:`StoreError` so
    callers fail closed instead of attributing another facet's fixes.
    Tests absent from one side are ignored (no outcome is invented);
    tests are compared only when recorded on both sides.
    """
    for label, run in (("prev", prev), ("latest", latest)):
        if not isinstance(run, dict):
            raise StoreError("facet delta %s run must be an object" % label)
        for key in ("target", "way", "run_id", "commit", "outcomes"):
            if key not in run:
                raise StoreError("facet delta %s run missing key %r"
                                 % (label, key))
        outcomes = run["outcomes"]
        if not isinstance(outcomes, dict):
            raise StoreError("facet delta %s outcomes must be an object"
                             % label)
    if (prev.get("target"), prev.get("way")) != (latest.get("target"),
                                                 latest.get("way")):
        raise StoreError(
            "facet delta mismatch: %s/%s vs %s/%s (refusing cross-facet "
            "diff)" % (prev.get("target"), prev.get("way"),
                       latest.get("target"), latest.get("way")))
    prev_out, latest_out = prev["outcomes"], latest["outcomes"]
    fixed, regressed, unblocked, timeout_eliminated = [], [], [], []
    for tid in sorted(set(prev_out) & set(latest_out)):
        before, after = prev_out[tid], latest_out[tid]
        if before != "PASS" and after == "PASS":
            fixed.append(tid)
        # See Note [Gated verdicts are not failures]: landing on a
        # gated verdict is good news (or expected breakage), never a
        # regression.  SKIPPED/BLOCKED landings stay regressed: a test
        # that stops executing still needs triage.
        if (before == "PASS" and after != "PASS"
                and after not in GATED_STATUSES):
            regressed.append(tid)
        if before == "BLOCKED" and after in DELTA_UNBLOCKED_LANDINGS:
            unblocked.append(tid)
        if (before == "FAIL:COMPILE_TIMEOUT"
                and after in DELTA_TIMEOUT_LANDINGS):
            timeout_eliminated.append(tid)
    return {
        "target": latest["target"],
        "way": latest["way"],
        "prev_run_id": prev["run_id"],
        "prev_commit": prev["commit"],
        "latest_run_id": latest["run_id"],
        "latest_commit": latest["commit"],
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


def _top_delta_suites(tids, key):
    """Rank suites by delta membership: ``(-count, suite)``, top 5."""
    tallies: dict = {}
    for tid in tids:
        tallies[_suite_top(tid)] = tallies.get(_suite_top(tid), 0) + 1
    ranked = sorted(tallies.items(), key=lambda kv: (-kv[1], kv[0]))
    return [{"suite": suite, key: count}
            for suite, count in ranked[:TOP_DELTA_SUITES]]


def compute_facet_deltas(runs):
    """Commit-over-commit remediation delta for every multi-run facet.

    Facets with fewer than two runs contribute nothing.  Output sorts by
    ``(target, way)``; every list inside is deterministic.
    """
    out = []
    for (_target, _way), facet_runs in facet_series(
            [r for r in runs if isinstance(r, dict)]).items():
        if len(facet_runs) < 2:
            continue
        out.append(compute_facet_delta(facet_runs[-2], facet_runs[-1]))
    return out


# Note [Cluster deltas rank families, not just counts]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Fact: :func:`compute_facet_delta` answers "how many tests moved" per
# facet, but triage needs "which backlog clusters moved": a facet can
# show net zero while a 70-strong ``rts`` cluster persists and a
# 70-strong ``rename`` cluster gets fixed.  Cluster deltas diff the
# same latest-two-runs step at parity-cluster granularity, anchored on
# stock-``PASS`` membership exactly like :func:`compute_clusters`:
# ``new_passes`` are tests regressed (stock-``PASS`` -> ``REGRESSED``)
# on the previous run yet exactly ``PASS`` on the latest run;
# ``new_regressions`` are stock-``PASS`` tests newly ``REGRESSED`` on
# the latest run; ``persistent`` are ``REGRESSED`` on both runs.
# Inference: a fix that merely flips a timeout to ``SKIPPED``/``BLOCKED``
# (or a gated landing) is no ``new_pass`` -- the same no-fabricated-fix
# invariant the remediation deltas pin -- and tests absent from either
# side are ignored, never invented.
# Fact: the live store's heaviest open regression suites are ``rts``,
# ``codeGen``/``cmm``, and ``ffi`` (73/78+17/58 stock-``PASS`` failures
# on ``temurin-jar:normal``), so every cluster row carries a coarse
# :func:`cluster_family` tag (``rts`` / ``codegen`` / ``ffi`` /
# ``other``) and each facet ranks its persistent backlog by family.
# Inference: the mapping below stays deliberately narrow -- an
# unlisted suite maps to ``other`` -- so no cluster ever vanishes
# from the ranking because its suite was not enumerated.
FAMILY_RTS_SUITES = frozenset({"rts", "concurrent", "exceptions"})
FAMILY_CODEGEN_SUITES = frozenset({"codegen", "cmm", "regalloc", "asm"})
FAMILY_FFI_SUITES = frozenset({"ffi"})


def cluster_family(suite_top):
    """Map one suite-top directory to its triage family.

    Returns ``"rts"``, ``"codegen"``, or ``"ffi"`` for the suites in
    ``FAMILY_RTS_SUITES`` / ``FAMILY_CODEGEN_SUITES`` /
    ``FAMILY_FFI_SUITES`` (matched case-insensitively, so ``codeGen``
    lands in ``codegen``); every other suite -- including non-string
    inputs -- maps to ``"other"`` so unlisted suites stay ranked
    instead of dropped (see Note [Cluster deltas rank families, not
    just counts]).
    """
    try:
        name = str(suite_top).casefold()
    except Exception:
        return "other"
    if name in FAMILY_RTS_SUITES:
        return "rts"
    if name in FAMILY_CODEGEN_SUITES:
        return "codegen"
    if name in FAMILY_FFI_SUITES:
        return "ffi"
    return "other"


def _junit_entries(path):
    """``(name, outcome)`` per testcase in one JUnit file, fail-closed.

    Classification is byte-identical to ``pixel_auto_ingest`` /
    ``parse_junit_tallies`` (see there).  Raises :class:`StoreError`
    on unreadable files, malformed XML, a wrong root, a nameless
    testcase, or a zero-testcase file.
    """
    import re as _re
    import xml.etree.ElementTree as _ET

    def _local(tag):
        text = tag if isinstance(tag, str) else ""
        return text.rsplit("}", 1)[-1] if "}" in text else text

    try:
        with open(str(path), "rb") as handle:
            raw = handle.read()
    except OSError as exc:
        raise StoreError("cannot read JUnit XML %s: %s" % (path, exc))
    raw = _re.sub(rb"[\x00-\x08\x0b\x0c\x0e-\x1f]", b"", raw)
    try:
        root = _ET.fromstring(raw)
    except _ET.ParseError as exc:
        raise StoreError("malformed JUnit XML %s: %s" % (path, exc))
    if _local(root.tag) not in ("testsuite", "testsuites"):
        raise StoreError("malformed JUnit XML %s: root is <%s>, want "
                         "<testsuite> or <testsuites>"
                         % (path, _local(root.tag)))
    entries = []
    for testcase in root.iter():
        if _local(testcase.tag) != "testcase":
            continue
        name = testcase.get("name")
        if not name or not name.strip():
            raise StoreError("malformed JUnit XML %s: testcase without "
                             "a name" % (path,))
        outcome = "passed"
        for child in testcase:
            if _local(child.tag) == "skipped":
                outcome = "skipped"
                break
            if _local(child.tag) in ("failure", "error"):
                ftype = (child.get("type") or "").casefold()
                if "unexpected pass" in ftype:
                    outcome = "unexpected_pass"
                    break
                if "unexpected failure" in ftype:
                    outcome = "failed"
                    break
                if "expected fail" in ftype or "fragile" in ftype:
                    outcome = "expected"
                    break
                # First failure/error child wins, mirroring
                # pixel_auto_ingest._testcase_outcome (see there).
                outcome = "failed"
                break
        # Dedupe key mirrors pixel_auto_ingest.merge_shard_junits:
        # (test, way) from ``name(<way>)``, else (name, classname).
        # Deduping by bare name would collapse same-named entries
        # recorded under different ways/classnames into one tally.
        match = _re.match(r"^(?P<test>.+)\((?P<way>[^()]+)\)\s*$", name)
        if match:
            key = (match.group("test"), match.group("way"))
        else:
            key = (name, testcase.get("classname") or "normal")
        entries.append((key, outcome))
    if not entries:
        raise StoreError("empty JUnit XML %s: zero testcases, refusing "
                         "triage tally" % (path,))
    return entries


# FAIL-wins severity for multi-shard dedupe, mirroring
# ``pixel_auto_ingest._MERGE_SEVERITY``: a test recorded in several
# shards counts once, by its most severe landing.
_JUNIT_MERGE_SEVERITY = {"failed": 4, "unexpected_pass": 3, "expected": 2,
                         "passed": 1, "skipped": 0}


def parse_junit_tallies(path):
    """Parse one upstream ``runtests.py`` JUnit file fail-closed.

    Returns the ``pixel_auto_ingest.summarize_junit`` tally shape
    (``testcases`` / ``passed`` / ``failed`` / ``unexpected_pass`` /
    ``skipped`` / ``expected``) with byte-identical classification
    (see :func:`_junit_entries`).  Unreadable files, malformed XML, a
    wrong root, a nameless testcase, or a zero-testcase file raises
    :class:`StoreError` -- never a partial tally -- so triage ranking
    cannot silently misread a truncated ingest artifact.
    """
    tallies = {"testcases": 0, "passed": 0, "failed": 0,
               "unexpected_pass": 0, "skipped": 0, "expected": 0}
    for _name, outcome in _junit_entries(path):
        tallies["testcases"] += 1
        tallies[outcome] += 1
    return tallies


def parse_junit_tallies_multi(paths):
    """Tally repeatable shard JUnits as one merged run, fail-closed.

    Shards process in sorted-path order; duplicate testcase names
    keep the FAIL-wins severity winner (``failed`` >
    ``unexpected_pass`` > ``expected`` > ``passed`` > ``skipped``, ties
    keep the first sorted input), mirroring
    ``pixel_auto_ingest.merge_shard_junits`` so the analyzer tallies
    exactly the population the ingestor stored.  An empty path list,
    or any unreadable/malformed/nameless/empty shard, raises
    :class:`StoreError` -- never a partial tally.
    """
    inputs = [str(p) for p in (paths or [])]
    if not inputs:
        raise StoreError("no shard JUnit files given, refusing "
                         "multi-shard triage tally")
    winners: dict = {}
    for shard in sorted(inputs):
        for name, outcome in _junit_entries(shard):
            rank = _JUNIT_MERGE_SEVERITY[outcome]
            prev = winners.get(name)
            if prev is None or rank > prev[0]:
                winners[name] = (rank, outcome)
    if not winners:
        raise StoreError("%d shard file(s) hold no testcases, refusing "
                         "multi-shard triage tally" % len(inputs))
    tallies = {"testcases": 0, "passed": 0, "failed": 0,
               "unexpected_pass": 0, "skipped": 0, "expected": 0}
    for _rank, outcome in winners.values():
        tallies["testcases"] += 1
        tallies[outcome] += 1
    return tallies


def _cluster_delta_rows(kind, groups, target, way, run_id, by_id,
                       closed_globs):
    """Build ranked cluster rows for one cluster-delta kind."""
    rows = []
    closed_res = _compile_closed_globs(closed_globs)
    for (suite_top, runner, transition), members in groups.items():
        members = sorted(members)
        closed, open_members = _split_closed_open(members, closed_res)
        rows.append({
            "target": target,
            "way": way,
            "run_id": run_id,
            "kind": kind,
            "family": cluster_family(suite_top),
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
    rows.sort(key=lambda c: (-c["open_count"], -c["count"],
                            c["suite_top"], c["runner"], c["transition"]))
    return rows


def _top_cluster_families(tids):
    """Rank persistent-backlog families: ``(-count, family)``."""
    tallies: dict = {}
    for tid in tids:
        family = cluster_family(_suite_top(tid))
        tallies[family] = tallies.get(family, 0) + 1
    return [{"family": family, "persistent": count}
            for family, count in sorted(tallies.items(),
                                       key=lambda kv: (-kv[1], kv[0]))]


def compute_cluster_delta(prev, latest, stock_outcomes, by_id=None,
                          closed_globs=()):
    """Diff one facet's previous run against its latest at cluster detail.

    *prev* and *latest* must be run records for the same ``(target,
    way)`` facet; *stock_outcomes* is the stock-oracle outcome map that
    anchors regression membership (exactly like
    :func:`compute_clusters`).  Mismatched facets or malformed runs
    raise :class:`StoreError` so callers fail closed instead of
    attributing another facet's backlog movement here.

    Returns the facet's ``new_passes`` (previously regressed, now
    exactly ``PASS``), ``new_regressions`` (newly ``REGRESSED``), and
    ``persistent`` (``REGRESSED`` on both runs) test lists (sorted)
    plus the same three groupings as parity-shaped cluster rows ranked
    by ``(-open_count, -count, suite, runner, transition)`` (see
    :func:`_cluster_delta_rows`), each row tagged with its
    :func:`cluster_family`.  Tests absent from either side are ignored;
    ``SKIPPED``/``BLOCKED``/gated landings never count as passes (see
    Note [Cluster deltas rank families, not just counts]).
    """
    for label, run in (("prev", prev), ("latest", latest)):
        if not isinstance(run, dict):
            raise StoreError("cluster delta %s run must be an object"
                             % label)
        for key in ("target", "way", "run_id", "commit", "outcomes"):
            if key not in run:
                raise StoreError("cluster delta %s run missing key %r"
                                 % (label, key))
        outcomes = run["outcomes"]
        if not isinstance(outcomes, dict):
            raise StoreError("cluster delta %s outcomes must be an object"
                             % label)
    if (prev.get("target"), prev.get("way")) != (latest.get("target"),
                                                 latest.get("way")):
        raise StoreError(
            "cluster delta mismatch: %s/%s vs %s/%s (refusing cross-facet "
            "diff)" % (prev.get("target"), prev.get("way"),
                       latest.get("target"), latest.get("way")))
    if not isinstance(stock_outcomes, dict):
        raise StoreError("cluster delta stock outcomes must be an object")
    by_id = by_id or {}
    prev_out, latest_out = prev["outcomes"], latest["outcomes"]

    def regressed(outcomes, tid):
        return (stock_outcomes.get(tid) == "PASS"
                and outcomes.get(tid) in REGRESSED)

    prev_reg = {tid for tid in prev_out if regressed(prev_out, tid)}
    new_passes, new_regressions, persistent = [], [], []
    for tid in sorted(set(prev_out) & set(latest_out)):
        was_reg = tid in prev_reg
        is_reg = regressed(latest_out, tid)
        if was_reg and latest_out[tid] == "PASS":
            new_passes.append(tid)
        if is_reg and not was_reg:
            new_regressions.append(tid)
        if was_reg and is_reg:
            persistent.append(tid)

    def groups_for(tids, outcomes):
        groups: dict = {}
        for tid in tids:
            rec = by_id.get(tid, {})
            runner = rec.get("r", "unknown") or "unknown"
            key = (_suite_top(tid), str(runner),
                   "PASS->" + str(outcomes[tid]))
            groups.setdefault(key, []).append(tid)
        return groups

    new_pass_clusters = _cluster_delta_rows(
        "new_pass", groups_for(new_passes, prev_out),
        latest["target"], latest["way"], latest["run_id"], by_id,
        closed_globs)
    new_regression_clusters = _cluster_delta_rows(
        "new_regression", groups_for(new_regressions, latest_out),
        latest["target"], latest["way"], latest["run_id"], by_id,
        closed_globs)
    persistent_clusters = _cluster_delta_rows(
        "persistent", groups_for(persistent, latest_out),
        latest["target"], latest["way"], latest["run_id"], by_id,
        closed_globs)
    return {
        "target": latest["target"],
        "way": latest["way"],
        "prev_run_id": prev["run_id"],
        "prev_commit": prev["commit"],
        "latest_run_id": latest["run_id"],
        "latest_commit": latest["commit"],
        "counts": {
            "new_passes": len(new_passes),
            "new_regressions": len(new_regressions),
            "persistent": len(persistent),
            "net": len(new_passes) - len(new_regressions),
        },
        "new_passes": new_passes,
        "new_regressions": new_regressions,
        "persistent": persistent,
        "new_pass_clusters": new_pass_clusters,
        "new_regression_clusters": new_regression_clusters,
        "persistent_clusters": persistent_clusters,
        "top_new_pass_suites": _top_delta_suites(new_passes, "new_passes"),
        "top_new_regression_suites": _top_delta_suites(new_regressions,
                                                     "new_regressions"),
        "top_persistent_families": _top_cluster_families(persistent),
        "top_persistent_suites": _top_delta_suites(persistent,
                                                  "persistent"),
    }


def compute_cluster_deltas(runs, stock_outcomes, by_id=None,
                           closed_globs=()):
    """Cluster-delta ranking for every multi-run non-stock facet.

    Facets with fewer than two runs contribute nothing.  Output sorts
    by ``(target, way)``; every member list and cluster ranking inside
    is deterministic (see :func:`compute_cluster_delta`).
    """
    out = []
    series = facet_series([r for r in runs
                           if isinstance(r, dict)
                           and not is_stock_target(r.get("target"))])
    for (_target, _way), facet_runs in series.items():
        if len(facet_runs) < 2:
            continue
        out.append(compute_cluster_delta(facet_runs[-2], facet_runs[-1],
                                         stock_outcomes, by_id,
                                         closed_globs))
    return out


def analyze(store_path, catalog_path=None, closed_globs=(),
            compare_facets=(), by_error_sig=False, include_delta=False,
            include_cluster_delta=False):
    """Full deterministic analysis; returns the JSON-able report dict.

    *compare_facets* is an iterable of ``BASE=OTHER`` facet-pair specs
    (see :func:`parse_compare_spec`); unknown facets or malformed specs
    raise :class:`StoreError`.  *by_error_sig* enables commit-over-commit
    error-signature clustering (see :func:`compute_error_sig_clusters`);
    without it ``error_sig_clusters`` stays ``[]`` and every default
    output is byte-identical to earlier releases.  *include_delta*
    (``--delta``) enables commit-over-commit remediation deltas (see
    :func:`compute_facet_delta`); without it ``facet_deltas`` stays
    ``[]``.  *include_cluster_delta* (``--cluster-delta``) enables
    cluster-delta ranking (see :func:`compute_cluster_deltas`);
    without it ``cluster_deltas`` stays ``[]``.
    """
    store = load_store(store_path)
    by_id = load_catalog(catalog_path) if catalog_path is not None else {}
    return analyze_runs(
        store["runs"], by_id, store_path=store_path,
        catalog_path=catalog_path, closed_globs=closed_globs,
        compare_facets=compare_facets, by_error_sig=by_error_sig,
        include_delta=include_delta,
        include_cluster_delta=include_cluster_delta,
    )


def analyze_runs(runs, by_id, *, store_path, catalog_path=None,
                 closed_globs=(), compare_facets=(),
                 by_error_sig=False, include_delta=False,
                 include_cluster_delta=False):
    """Full analysis over already-loaded runs (no file rescan).

    :func:`analyze` loads the store/catalog files once, then delegates
    here; the ``--summary`` auto path reuses the same loaded runs for
    both the explicit and canonical reports instead of rereading the
    store JSON from disk.
    """
    runs = list(runs)
    by_id = by_id or {}
    stock = pick_stock_baseline(runs)
    series = facet_series(runs)
    cross_facets = compute_cross_facets(runs, compare_facets)
    parity = []
    clusters = []
    gated_clusters = []
    # Note [Facet loop keeps the full run store]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The per-facet list must not reuse the name ``runs``: that would
    # shadow the full-store ``runs`` list, and the trailing
    # error-signature/delta calls below would then see only the last
    # sorted facet instead of every facet.
    for (target, way), facet_runs in series.items():
        par = compute_parity(stock["outcomes"], facet_runs)
        parity.append({"target": target, "way": way,
                       "commits": len(facet_runs), **par})
        clusters.extend(compute_clusters(stock["outcomes"], facet_runs[-1],
                                         by_id, closed_globs))
        gated_clusters.extend(compute_gated_clusters(
            stock["outcomes"], facet_runs[-1], by_id, closed_globs))
    clusters.sort(key=lambda c: (c["target"], c["way"], -c["open_count"],
                                 -c["count"], c["suite_top"], c["runner"],
                                 c["transition"]))
    gated_clusters.sort(key=lambda c: (c["target"], c["way"],
                                       -c["open_count"], -c["count"],
                                       c["suite_top"], c["runner"],
                                       c["transition"]))
    if by_error_sig:
        # See Note [Facet loop keeps the full run store]: ``runs`` here
        # is the full store, not one facet's list.
        error_sig_clusters = compute_error_sig_clusters(
            runs, by_id, closed_globs)
    else:
        error_sig_clusters = []
    return {
        "meta": {
            "store": str(store_path),
            "catalog": str(catalog_path) if catalog_path else None,
            "stock_run_id": stock["run_id"],
            "stock_commit": stock["commit"],
            "stock_timestamp": stock["timestamp"],
            "facets": sorted(["%s:%s" % k for k in series]),
            "compare_facets": [c["spec"] for c in cross_facets],
            "by_error_sig": bool(by_error_sig),
            "include_delta": bool(include_delta),
            "include_cluster_delta": bool(include_cluster_delta),
        },
        "parity": parity,
        "clusters": clusters,
        "gated_clusters": gated_clusters,
        "cross_facets": cross_facets,
        "error_sig_clusters": error_sig_clusters,
        # See Note [Facet loop keeps the full run store].
        "facet_deltas": (compute_facet_deltas(runs)
                         if include_delta else []),
        "cluster_deltas": (compute_cluster_deltas(
            runs, stock["outcomes"], by_id, closed_globs)
            if include_cluster_delta else []),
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
        # See Note [Gated verdicts are not failures]: the compact
        # summary used to drop the gated residual buckets, so the
        # Wave-1 UNEXPECTED_PASS cells vanished from the
        # ``--cluster-report`` payload.  The three gated counts (plus
        # their commit-over-commit deltas) are additive keys: older
        # readers ignore them, and stores without gated cells read 0.
        facets.append({
            "target": facet["target"],
            "way": facet["way"],
            "commits": facet.get("commits", len(runs)),
            "stock_pass": last["vs_stock"]["stock_pass"],
            "matched_pass": last["vs_stock"]["matched_pass"],
            "regressed_fail": last["vs_stock"]["regressed_fail"],
            "blocked": last["vs_stock"]["blocked"],
            "skipped": last["vs_stock"]["skipped"],
            "expected_broken": last["vs_stock"]["expected_broken"],
            "unexpected_pass": last["vs_stock"]["unexpected_pass"],
            "not_run": last["vs_stock"]["not_run"],
            "delta_pass": delta.get("pass_delta"),
            "delta_regressed": delta.get("regressed_fail"),
            "delta_expected_broken": delta.get("expected_broken"),
            "delta_unexpected_pass": delta.get("unexpected_pass"),
            "delta_not_run": delta.get("not_run"),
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
    gated_clusters = [{
        "target": c["target"],
        "way": c["way"],
        "suite_top": c["suite_top"],
        "runner": c["runner"],
        "transition": c["transition"],
        "open_count": c["open_count"],
        "count": c["count"],
        "status": c["status"],
    } for c in report.get("gated_clusters", [])]
    cross = [{
        "spec": c["spec"],
        "label": c["label"],
        "base_run_id": c["base"]["run_id"],
        "other_run_id": c["other"]["run_id"],
        "compared": c["counts"]["compared"],
        "diverged": c["counts"]["diverged"],
        "pass_to_fail": c["counts"]["pass_to_fail"],
        "fail_to_pass": c["counts"]["fail_to_pass"],
    } for c in report.get("cross_facets", [])]
    errsig = [{
        "target": c["target"],
        "way": c["way"],
        "prev_run_id": c["prev_run_id"],
        "latest_run_id": c["latest_run_id"],
        "errsig": c["errsig"],
        "suite_top": c["suite_top"],
        "runner": c["runner"],
        "transition": c["transition"],
        "count": c["count"],
        "open_count": c["open_count"],
        "status": c["status"],
    } for c in report.get("error_sig_clusters", [])]
    deltas = [{
        "target": d["target"],
        "way": d["way"],
        "prev_run_id": d["prev_run_id"],
        "latest_run_id": d["latest_run_id"],
        "fixed": d["counts"]["fixed"],
        "regressed": d["counts"]["regressed"],
        "unblocked": d["counts"]["unblocked"],
        "timeout_eliminated": d["counts"]["timeout_eliminated"],
        "net": d["counts"]["net"],
        "top_improved_suites": d["top_improved_suites"],
        "top_regressed_suites": d["top_regressed_suites"],
    } for d in report.get("facet_deltas", [])]
    cluster_deltas = [{
        "target": d["target"],
        "way": d["way"],
        "prev_run_id": d["prev_run_id"],
        "latest_run_id": d["latest_run_id"],
        "new_passes": d["counts"]["new_passes"],
        "new_regressions": d["counts"]["new_regressions"],
        "persistent": d["counts"]["persistent"],
        "net": d["counts"]["net"],
        "top_persistent_families": d["top_persistent_families"],
        "top_new_regression_suites": d["top_new_regression_suites"],
        "top_persistent_suites": d["top_persistent_suites"],
    } for d in report.get("cluster_deltas", [])]
    return {
        "meta": report.get("meta", {}),
        "facets": facets,
        "open_cluster_count": sum(1 for c in clusters
                                  if c["status"] == "open"),
        "clusters": clusters,
        "open_gated_cluster_count": sum(1 for c in gated_clusters
                                        if c["status"] == "open"),
        "gated_clusters": gated_clusters,
        "cross_facets": cross,
        "error_sig_clusters": errsig,
        "facet_deltas": deltas,
        "cluster_deltas": cluster_deltas,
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
    # See Note [Gated verdicts are not failures]: the gated residual
    # renders in its own section, never folded into the actionable
    # (functional-failure) clusters above.
    if report.get("gated_clusters"):
        out.append("## Gated clusters (stock-PASS under upstream "
                   "expectation, latest run per facet)")
        out.append("")
        out.append("| facet | suite | runner | transition | open/total | "
                   "status |")
        out.append("| --- | --- | --- | --- | ---: | --- |")
        for cl in report["gated_clusters"]:
            out.append("| %s/%s | %s | %s | %s | %d/%d | %s |"
                       % (cl["target"], cl["way"], cl["suite_top"],
                          cl["runner"], cl["transition"], cl["open_count"],
                          cl["count"], cl["status"]))
        out.append("")
    if report.get("error_sig_clusters"):
        out.append("## Error-signature clusters "
                   "(prev PASS -> latest, per facet)")
        out.append("")
        out.append("| facet | signature | suite | runner | transition | "
                   "open/total | status |")
        out.append("| --- | --- | --- | --- | --- | ---: | --- |")
        for cl in report["error_sig_clusters"]:
            out.append("| %s/%s | %s | %s | %s | %s | %d/%d | %s |"
                       % (cl["target"], cl["way"], cl["errsig"],
                          cl["suite_top"], cl["runner"], cl["transition"],
                          cl["open_count"], cl["count"], cl["status"]))
        out.append("")
    if report.get("facet_deltas"):
        out.append("## Remediation deltas (commit-over-commit, per facet)")
        out.append("")
        out.append("| facet | prev -> latest | FIXED | REGRESSED | net | "
                   "UNBLOCKED | TIMEOUT_ELIMINATED |")
        out.append("| --- | --- | ---: | ---: | ---: | ---: | ---: |")
        for delta in report["facet_deltas"]:
            counts = delta["counts"]
            out.append("| %s/%s | %s -> %s | %d | %d | %+d | %d | %d |"
                       % (delta["target"], delta["way"],
                          delta["prev_run_id"], delta["latest_run_id"],
                          counts["fixed"], counts["regressed"],
                          counts["net"], counts["unblocked"],
                          counts["timeout_eliminated"]))
        out.append("")
        for delta in report["facet_deltas"]:
            improved = ", ".join(
                "%s (%d)" % (row["suite"], row["fixed"])
                for row in delta["top_improved_suites"]) or "(none)"
            regressed = ", ".join(
                "%s (%d)" % (row["suite"], row["regressed"])
                for row in delta["top_regressed_suites"]) or "(none)"
            out.append("Top improved suites %s/%s: %s."
                       % (delta["target"], delta["way"], improved))
            out.append("Top regressed suites %s/%s: %s."
                       % (delta["target"], delta["way"], regressed))
        out.append("")
    if report.get("cluster_deltas"):
        out.append("## Cluster deltas (commit-over-commit, per facet)")
        out.append("")
        out.append("| facet | prev -> latest | new passes | new regressions | "
                   "persistent | net | top persistent families |")
        out.append("| --- | --- | ---: | ---: | ---: | ---: | --- |")
        for delta in report["cluster_deltas"]:
            counts = delta["counts"]
            families = ", ".join(
                "%s (%d)" % (row["family"], row["persistent"])
                for row in delta["top_persistent_families"]) or "(none)"
            out.append("| %s/%s | %s -> %s | %d | %d | %d | %+d | %s |"
                       % (delta["target"], delta["way"],
                          delta["prev_run_id"], delta["latest_run_id"],
                          counts["new_passes"], counts["new_regressions"],
                          counts["persistent"], counts["net"], families))
        out.append("")
        for delta in report["cluster_deltas"]:
            for kind in ("new_pass_clusters", "new_regression_clusters",
                         "persistent_clusters"):
                for cl in delta[kind]:
                    out.append("%s %s/%s [%s] %s %s %s: %d/%d %s." % (
                        kind, cl["target"], cl["way"], cl["family"],
                        cl["suite_top"], cl["runner"], cl["transition"],
                        cl["open_count"], cl["count"], cl["status"]))
        out.append("")
    for cross in report.get("cross_facets", []):
        out.append("## Cross-facet: %s" % cross["label"])
        out.append("")
        counts = cross["counts"]
        out.append("Base run `%s`, other run `%s`; "
                   "compared %d, diverged %d, identical %d." % (
                       cross["base"]["run_id"], cross["other"]["run_id"],
                       counts["compared"], counts["diverged"],
                       counts["identical"]))
        out.append("PASS(base)->FAIL*(other): %d; "
                   "FAIL*(base)->PASS(other): %d." % (
                       counts["pass_to_fail"], counts["fail_to_pass"]))
        out.append("")
        if cross["transitions"]:
            out.append("| base | other | count |")
            out.append("| --- | --- | ---: |")
            for tr in cross["transitions"][:8]:
                out.append("| %s | %s | %d |"
                           % (tr["from"], tr["to"], tr["count"]))
            out.append("")
        if cross["pass_to_fail"]:
            shown = ", ".join("`%s`" % t
                              for t in cross["pass_to_fail"][:12])
            more = ("" if len(cross["pass_to_fail"]) <= 12
                    else " (+%d more)"
                    % (len(cross["pass_to_fail"]) - 12))
            out.append("Regressions (PASS->FAIL*): %s%s" % (shown, more))
            out.append("")
        elif not cross["diverged"]:
            out.append("No divergences: facets agree on every compared test.")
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


# Canonical cross-facet pairs for the auto-summary.  The first entry is
# the canonical jar VM/JIT divergence pair and mirrors
# ``testsuite_pixel_matrix.CANONICAL_CROSS_SPECS`` without importing it
# (this module stays import-light for the viewer).  The ``jvm-temurin``
# / ``jvm-graal`` entries are the retired custom-runner spellings those
# canonical targets alias; they stay resolvable so archived legacy
# stores keep their auto-summary (see the lane-67 note beside
# ``testsuite_pixel_matrix.CANONICAL_CROSS_SPECS``).
CANONICAL_COMPARE_SPECS = (
    "temurin-jar/normal=graal-jar/normal",
    "jvm-temurin/normal=jvm-temurin/O2",
    "jvm-temurin/normal=jvm-graal/normal",
)


def default_compare_specs(runs):
    """Present canonical ``BASE=OTHER`` specs for an auto-summary.

    Returns the subset of :data:`CANONICAL_COMPARE_SPECS` whose facets
    both hold at least one run in *runs*; missing facets are skipped
    (never fail closed) so a store carrying only legacy facets still
    gets its diff and a store without any paired facet gets none.
    Malformed canonical specs are never emitted (they are constants
    validated here).
    """
    have = {(r.get("target"), r.get("way")) for r in runs
            if isinstance(r, dict)}
    present = []
    for spec in CANONICAL_COMPARE_SPECS:
        try:
            pair = parse_compare_spec(spec)
        except StoreError:
            continue
        if pair[0] in have and pair[1] in have:
            present.append(spec)
    return present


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
    ap.add_argument("--compare-facets", action="append", default=None,
                    metavar="BASE=OTHER",
                    help="cross-facet differential matrix for one "
                    "target/way=target/way pair (repeatable), e.g. "
                    "temurin-jar/normal=graal-jar/normal; unknown facets or "
                    "malformed specs fail closed")
    ap.add_argument("--by-error-sig", action="store_true",
                    help="cluster commit-over-commit regressions "
                    "(prev PASS -> latest non-PASS per facet) by "
                    "normalized diagnostic signature, suite, and runner; "
                    "covers SKIPPED/BLOCKED evaporation and non-stock "
                    "tests the parity clusters miss")
    ap.add_argument("--delta", action="store_true",
                    help="report commit-over-commit remediation deltas "
                    "(FIXED / REGRESSED / UNBLOCKED / TIMEOUT_ELIMINATED "
                    "counts plus top improved/regressed suites) for the "
                    "latest two runs of every multi-run facet")
    ap.add_argument("--cluster-delta", action="store_true",
                    help="rank commit-over-commit cluster deltas "
                    "(new passes / new regressions / persistent "
                    "RTS/codegen/FFI clusters with family tags) for the "
                    "latest two runs of every multi-run facet")
    ap.add_argument("--json", default=None,
                    help="write full report JSON to <path>")
    ap.add_argument("--markdown", default=None,
                    help="write Markdown report to <path>")
    ap.add_argument("--summary", default=None,
                    help="write compact JSON summary to <path> (when no "
                    "explicit --compare-facets is given, the present "
                    "canonical pairs auto-fill the summary cross-facet "
                    "matrix; --json/--markdown/stdout stay explicit-only)")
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
    requested = tuple(args.compare_facets or ())
    catalog_path = _resolve_catalog(args)
    closed = tuple(args.closed_globs or ())
    try:
        # Single-pass file reads: the store/catalog JSON is loaded once
        # and reused for both the explicit report and the auto-summary.
        store = load_store(args.store)
        by_id = load_catalog(catalog_path) if catalog_path is not None else {}
        report = analyze_runs(
            store["runs"], by_id, store_path=args.store,
            catalog_path=catalog_path, closed_globs=closed,
            compare_facets=requested, by_error_sig=args.by_error_sig,
            include_delta=args.delta,
            include_cluster_delta=args.cluster_delta)
    except StoreError as exc:
        print("pixel-clusters: error: %s" % exc, file=sys.stderr)
        return 2
    # Auto-summary wiring: a bare ``--summary`` carries the present
    # canonical cross-facet diffs so the compact payload always names
    # the -O2/VM divergences without requiring an explicit repeat of
    # the canonical pair.  Explicit requests still fail closed on
    # unknown facets; --json/--markdown/--check/stdout keep the
    # legacy explicit-only shape.
    summary_report = report
    if args.summary and not requested:
        try:
            auto = default_compare_specs(store["runs"])
        except StoreError as exc:
            print("pixel-clusters: error: %s" % exc, file=sys.stderr)
            return 2
        if auto:
            try:
                summary_report = analyze_runs(
                    store["runs"], by_id, store_path=args.store,
                    catalog_path=catalog_path, closed_globs=closed,
                    compare_facets=tuple(auto),
                    by_error_sig=args.by_error_sig,
                    include_delta=args.delta,
                    include_cluster_delta=args.cluster_delta)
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
        if report.get("error_sig_clusters"):
            print("error-sig clusters: %d" % (
                len(report["error_sig_clusters"],)))
            for cl in report["error_sig_clusters"][:5]:
                print("error-sig %s/%s %s %s %s %d" % (
                    cl["target"], cl["way"], cl["errsig"],
                    cl["suite_top"], cl["transition"], cl["count"]))
        for cross in report.get("cross_facets", []):
            print("compare %s: compared=%d diverged=%d pass_to_fail=%d "
                  "fail_to_pass=%d" % (
                      cross["label"], cross["counts"]["compared"],
                      cross["counts"]["diverged"],
                      cross["counts"]["pass_to_fail"],
                      cross["counts"]["fail_to_pass"]))
        for delta in report.get("facet_deltas", []):
            print("delta %s/%s fixed=%d regressed=%d net=%+d unblocked=%d "
                  "timeout_eliminated=%d" % (
                      delta["target"], delta["way"],
                      delta["counts"]["fixed"],
                      delta["counts"]["regressed"],
                      delta["counts"]["net"],
                      delta["counts"]["unblocked"],
                      delta["counts"]["timeout_eliminated"]))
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
            json.dumps(summarize(summary_report), indent=2, sort_keys=True)
            + "\n",
            encoding="utf-8")
    if not args.json and not args.markdown and not args.summary:
        sys.stdout.write(render_markdown(report))
    return 0


if __name__ == "__main__":
    sys.exit(main())
